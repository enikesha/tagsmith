;;; MPEG-1, 2 and 2.5 audio, layers I-III: frames that each start with a sync word. The first frame tells
;;; the stream's format; a Xing/Info (with LAME's extension) or VBRI header in it tells its length.
;;; Without one, a few places tell whether the bit rate stays the same. If so, the size tells the length;
;;; if not, the time of all frames is added up, for which the whole stream is read.
(in-package #:tagsmith)

(defparameter +mpeg-bit-rates+
  ;; kbit/s by bit-rate index: MPEG-1 layers I, II, III; MPEG-2/2.5 layer I; layers II and III
  (make-array '(5 16) :initial-contents
              '((0 32 64 96 128 160 192 224 256 288 320 352 384 416 448 0)
                (0 32 48 56 64 80 96 112 128 160 192 224 256 320 384 0)
                (0 32 40 48 56 64 80 96 112 128 160 192 224 256 320 0)
                (0 32 48 56 64 80 96 112 128 144 160 176 192 224 256 0)
                (0 8 16 24 32 40 48 56 64 80 96 112 128 144 160 0))))

(defparameter +mpeg-sample-rates+
  ;; Hz by sample-rate index, for MPEG-1, 2 and 2.5
  #(#(11025 12000 8000) nil #(22050 24000 16000) #(44100 48000 32000)))

(defstruct (mpeg-frame (:conc-name mpeg-))
  "The header of one MPEG audio frame. VERSION is 1, 2 or 25 (for 2.5)."
  (offset 0 :type index)
  (version 1 :type (member 1 2 25))
  (layer 3 :type (integer 1 3))
  (bit-rate 0 :type index)              ; bit/s
  (sample-rate 0 :type index)
  (channels 2 :type (integer 1 2))
  (padding 0 :type bit)
  (length 0 :type index)
  (samples 0 :type index))

(defun parse-mpeg-frame (octets offset file-offset)
  "The frame whose header is at OFFSET in OCTETS (FILE-OFFSET in the file), or NIL when that isn't
a valid header."
  (declare (type octets octets) (type index offset))
  (when (<= (+ offset 4) (length octets))
    (let ((header (u32be octets offset)))
      (when (= (ldb (byte 11 21) header) #x7FF)
        (let ((version-bits (ldb (byte 2 19) header))
              (layer-bits (ldb (byte 2 17) header))
              (rate-index (ldb (byte 4 12) header))
              (sample-index (ldb (byte 2 10) header)))
          (unless (or (= version-bits 1) (= layer-bits 0) (= rate-index 0) (= rate-index 15)
                      (= sample-index 3))
            (let* ((version (case version-bits (3 1) (2 2) (0 25)))
                   (layer (- 4 layer-bits))
                   (table (if (= version 1) (1- layer) (if (= layer 1) 3 4)))
                   (bit-rate (* 1000 (aref +mpeg-bit-rates+ table rate-index)))
                   (sample-rate (svref (svref +mpeg-sample-rates+ version-bits) sample-index))
                   (padding (ldb (byte 1 9) header))
                   (samples (cond ((= layer 1) 384)
                                  ((or (= layer 2) (= version 1)) 1152)
                                  (t 576)))
                   (length (if (= layer 1)
                               (* 4 (+ (floor (* 12 bit-rate) sample-rate) padding))
                               (+ (floor (* (/ samples 8) bit-rate) sample-rate) padding))))
              (make-mpeg-frame :offset file-offset :version version :layer layer :bit-rate bit-rate
                               :sample-rate sample-rate
                               :channels (if (= (ldb (byte 2 6) header) 3) 1 2)
                               :padding padding :length length :samples samples))))))))

(defun same-stream-p (a b)
  (and (= (mpeg-version a) (mpeg-version b))
       (= (mpeg-layer a) (mpeg-layer b))
       (= (mpeg-sample-rate a) (mpeg-sample-rate b))))

(defparameter *mpeg-sync-search* (* 256 1024)
  "How far past where the audio should start to look for its first frame.")

(defun scan-mpeg-frames (octets start end)
  "The first frame in OCTETS (read from START in the file) that the next frame confirms; a single
frame at START (after optional zero padding) reaching END needs no confirmation."
  (declare (type octets octets) (type index start end))
  (loop with all-zero-prefix = t
        for i of-type index from 0 below (max 0 (- (length octets) 3))
        do (when (and (= (aref octets i) #xFF) (= (logand (aref octets (1+ i)) #xE0) #xE0))
             (let ((frame (parse-mpeg-frame octets i (+ start i))))
               (when (and frame (plusp (mpeg-length frame)))
                 (let* ((next-index (+ i (mpeg-length frame)))
                        (next (parse-mpeg-frame octets next-index (+ start next-index))))
                   (when (or (and next (same-stream-p frame next))
                             (and all-zero-prefix (>= (+ start next-index) end)))
                     (return frame))))))
           (when (and all-zero-prefix (not (zerop (aref octets i))))
             (setf all-zero-prefix nil))))

(defun find-first-mpeg-frame (source start end)
  "The first confirmed frame at or after START, and the octets read from START, as two values; NIL
when none starts within *MPEG-SYNC-SEARCH*. Usually the frame is right at START, so a few kilobytes are
read first, and the rest of the search only when they don't hold it."
  (let ((limit (min end (+ start *mpeg-sync-search*))))
    (loop for window in (list (* 8 1024) (- limit start))
          for octets = (read-octets source start (min window (- limit start)) :partial t)
          for frame = (scan-mpeg-frames octets start end)
          when frame return (values frame octets)
          while (< (length octets) (- limit start)))))

;;; The VBR headers of the first frame

(defun side-info-length (frame)
  (if (= (mpeg-version frame) 1)
      (if (= (mpeg-channels frame) 1) 17 32)
      (if (= (mpeg-channels frame) 1) 9 17)))

(defstruct (vbr-header (:conc-name vbr-))
  (frames nil) (bytes nil) (cbr-p nil) (encoder nil) (delay nil) (padding nil)
  (quality nil)                         ; Xing's 0-100 scale
  (method nil))                         ; LAME's VBR method: 1 CBR, 2 ABR, 3-6 VBR, 8 CBR and 9 ABR two-pass

(defun read-xing (octets offset)
  "The Xing or Info header at OFFSET in OCTETS, with LAME's extension after it, or NIL."
  (when (or (octets-equal-p octets offset "Xing") (octets-equal-p octets offset "Info"))
    (let* ((flags (u32be octets (+ offset 4)))
           (at (+ offset 8))
           (header (make-vbr-header :cbr-p (octets-equal-p octets offset "Info"))))
      (flet ((field () (when (<= (+ at 4) (length octets)) (prog1 (u32be octets at) (incf at 4)))))
        (when (logtest flags 1) (setf (vbr-frames header) (field)))
        (when (logtest flags 2) (setf (vbr-bytes header) (field)))
        (when (logtest flags 4) (incf at 100))
        (when (logtest flags 8) (setf (vbr-quality header) (field))))
      ;; LAME's tag: a nine-character encoder version, and 21 octets after it with the encoder delay
      ;; and padding (12 bits each) at 12
      (when (and (<= (+ at 36) (length octets))
                 (or (octets-equal-p octets at "LAME") (octets-equal-p octets at "Lavf")
                     (octets-equal-p octets at "Lavc") (octets-equal-p octets at "GOGO")))
        (setf (vbr-encoder header) (trim-text (latin-1-text octets at (+ at 9)))
              (vbr-method header) (ldb (byte 4 0) (u8 octets (+ at 9))))
        (let ((delay-padding (u24be octets (+ at 21))))
          (setf (vbr-delay header) (ldb (byte 12 12) delay-padding)
                (vbr-padding header) (ldb (byte 12 0) delay-padding))))
      header)))

(defun read-vbri (octets offset)
  "Fraunhofer's VBRI header at OFFSET in OCTETS, or NIL."
  (when (and (octets-equal-p octets offset "VBRI") (<= (+ offset 18) (length octets)))
    (make-vbr-header :bytes (u32be octets (+ offset 10)) :frames (u32be octets (+ offset 14)))))

;;; A stream without such a header

(defconstant +mpeg-probe-size+ (* 8 1024) "How much is read at a place to see the bit rate there: some frames.")
(defconstant +mpeg-timing-window+ (* 256 1024) "How much is read at a time to go through all frames.")

(defun bit-rate-stays-p (octets at frame)
  "Whether all frames that follow each other in OCTETS from the one at AT on have the bit rate of FRAME."
  (loop for next = (parse-mpeg-frame octets at at)
        while (and next (same-stream-p frame next))
        always (= (mpeg-bit-rate next) (mpeg-bit-rate frame))
        do (incf at (mpeg-length next))))

(defun constant-bit-rate-p (source start end frame octets)
  "Whether the stream from FRAME to END has one bit rate, by its beginning, OCTETS read from START, and three places further on.
A file often begins with silence, so its first frame alone says little."
  (let ((first (mpeg-offset frame)))
    (and (bit-rate-stays-p octets (- first start) frame)
         (or (<= end (+ start (length octets)))
             (loop for part in '(1/4 1/2 3/4)
                   for at = (+ first (floor (* part (- end first))))
                   for there = (read-octets source at (min +mpeg-probe-size+ (- end at)) :partial t)
                   for found = (scan-mpeg-frames there at end)
                   always (or (null found) (not (same-stream-p frame found))
                              (bit-rate-stays-p there (- (mpeg-offset found) at) frame)))))))

(defun time-mpeg-frames (source frame end)
  "How many seconds the whole frames from FRAME to END last, and whether they differ in bit rate. What lies between frames and
is none is stepped over."
  (let ((at (mpeg-offset frame)) (last frame) (seconds 0) (varies nil)
        (start 0) (octets (make-array 0 :element-type '(unsigned-byte 8))))
    (declare (type index at start) (type octets octets))
    (flet ((read-from (offset length)
             (setf start offset
                   octets (read-octets source offset (min length (- end offset)) :partial t))))
      (loop while (<= (+ at 4) end)
            do (when (> (+ at 4) (+ start (length octets)))
                 (read-from at +mpeg-timing-window+))
               (let ((here (parse-mpeg-frame octets (- at start) at)))
                 (cond ((and here (same-stream-p last here))
                        (when (> (+ at (mpeg-length here)) end) (return))
                        (incf seconds (/ (mpeg-samples here) (mpeg-sample-rate here)))
                        (unless (= (mpeg-bit-rate here) (mpeg-bit-rate frame)) (setf varies t))
                        (incf at (mpeg-length here)))
                       (t
                        (read-from at +mpeg-probe-size+)
                        (let ((next (scan-mpeg-frames octets start end)))
                          (cond (next (setf at (mpeg-offset next) last next))
                                ((>= (+ start (length octets)) end) (return))
                                ;; A frame near the end of these octets had none after it that would confirm it
                                (t (incf at (floor +mpeg-probe-size+ 2))))))))))
    (values seconds varies)))

(defun read-mpeg-from-frame (source start end file frame octets)
  "Populates FILE from the already-located first MPEG FRAME and initial OCTETS read from START in SOURCE."
  (let* ((at (- (mpeg-offset frame) start))
         (vbr (or (read-xing octets (+ at 4 (side-info-length frame)))
                  (read-vbri octets (+ at 36))))
         (sample-rate (mpeg-sample-rate frame))
         (stream-length (- end (mpeg-offset frame))))
    (setf (audio-file-container file) :mpeg
          (audio-file-codec file) (ecase (mpeg-layer frame) (3 :mp3) (2 :mp2) (1 :mp1))
          (audio-file-sample-rate file) sample-rate
          (audio-file-channels file) (mpeg-channels frame))
    (cond ((and vbr (vbr-frames vbr) (plusp (vbr-frames vbr)))
           ;; The header frame counts in some encoders' tallies and not in others'; it holds no audio
           (let* ((duration (/ (* (vbr-frames vbr) (mpeg-samples frame)) sample-rate))
                  (bytes (or (vbr-bytes vbr) stream-length)))
             (setf (audio-file-duration file) duration
                   (audio-file-vbr-p file) (not (vbr-cbr-p vbr))
                   (audio-file-bit-rate file) (if (plusp duration)
                                                  (round (* 8 bytes) duration)
                                                  (mpeg-bit-rate frame)))))
          ((constant-bit-rate-p source start end frame octets)
           (setf (audio-file-bit-rate file) (mpeg-bit-rate frame)
                 (audio-file-duration file) (/ (* 8 (max 0 stream-length)) (mpeg-bit-rate frame))))
          (t
           (multiple-value-bind (duration varies) (time-mpeg-frames source frame end)
             (setf (audio-file-duration file) duration
                   (audio-file-vbr-p file) varies
                   (audio-file-bit-rate file) (if (plusp duration)
                                                  (round (* 8 stream-length) duration)
                                                  (mpeg-bit-rate frame))))))
    (when (and vbr (vbr-encoder vbr))
      (setf (audio-file-encoder file) (vbr-encoder vbr)))
    ;; LAME writes 100 - 10V - q as the quality of a -V encoding
    (when (and vbr (vbr-quality vbr) (member (vbr-method vbr) '(3 4 5 6)) (<= (vbr-quality vbr) 100))
      (setf (audio-file-vbr-quality file) (floor (- 100 (vbr-quality vbr)) 10)))
    file))

(defun read-mpeg (source start end file)
  "Reads the MPEG audio stream between START and END into FILE. NIL when no stream begins there."
  (multiple-value-bind (frame octets) (find-first-mpeg-frame source start end)
    (when frame
      (read-mpeg-from-frame source start end file frame octets))))

(defstruct mpeg-id3-update
  start end tags changes pictures pictures-supplied-p upgrade-p original prepared data new-start)

(defun mpeg-id3-position (position updates stream-start delta)
  (if (>= position stream-start)
      (+ position delta)
      (loop for update in updates
            when (= position (mpeg-id3-update-start update))
              return (mpeg-id3-update-new-start update)
            when (= position (mpeg-id3-update-end update))
              return (+ (mpeg-id3-update-new-start update) (length (mpeg-id3-update-data update))))))

(defun plan-mpeg-tag-update (source stream-start patch
                             &optional pictures pictures-supplied-p upgrade-id3v2)
  (let ((updates nil))
    (loop for (offset . end) in (leading-id3v2-ranges source stream-start)
          do (let* ((version (check-ordinary-id3v2-layout source end offset))
                    (upgrade-p (and upgrade-id3v2 (< version 4))))
               (multiple-value-bind (changes tags) (id3v2-patch-changes source offset patch :ordinary t)
                 (push (make-mpeg-id3-update :start offset :end end :tags tags
                                             :changes changes :upgrade-p upgrade-p)
                       updates))))
    (when (and (zerop stream-start) (octets-equal-p (read-octets source 0 3) 0 "ID3"))
      (malformed "Invalid leading ID3v2 header"))
    (setf updates (nreverse updates))
    (multiple-value-bind (replacements trailer-satisfied)
        (plan-trailing-tag-updates source stream-start patch
                                   :pictures nil
                                   :pictures-supplied-p pictures-supplied-p)
      (let ((additions
              (loop for (key . values) in patch
                    when (and values
                              (not (member key trailer-satisfied :test #'equal))
                              (not (some (lambda (update)
                                           (or (assoc key (mpeg-id3-update-tags update) :test #'equal)
                                               (assoc key (mpeg-id3-update-changes update) :test #'equal)))
                                         updates)))
                      collect (cons key values))))
        (when pictures-supplied-p
          (if updates
              (let* ((first-u (first updates))
                     (rest-u (rest updates))
                     (first-ok (id3v2-tag-pictures-match-p source (mpeg-id3-update-start first-u) pictures))
                     (rest-ok (every (lambda (u)
                                       (id3v2-tag-pictures-match-p source (mpeg-id3-update-start u) nil))
                                     rest-u)))
                (unless (and first-ok rest-ok)
                  (unless first-ok
                    (setf (mpeg-id3-update-pictures first-u) pictures
                          (mpeg-id3-update-pictures-supplied-p first-u) t))
                  (dolist (u rest-u)
                    (unless (id3v2-tag-pictures-match-p source (mpeg-id3-update-start u) nil)
                      (setf (mpeg-id3-update-pictures u) nil
                            (mpeg-id3-update-pictures-supplied-p u) t)))))
              (when pictures
                (push (make-mpeg-id3-update :start 0 :end 0 :pictures pictures :pictures-supplied-p t)
                      updates))))
        (when additions
          (unless updates (push (make-mpeg-id3-update :start 0 :end 0) updates))
          (setf (mpeg-id3-update-changes (first updates))
                (append (mpeg-id3-update-changes (first updates)) additions))))
      (when (some (lambda (u) (or (mpeg-id3-update-changes u)
                                  (mpeg-id3-update-pictures-supplied-p u)
                                  (mpeg-id3-update-upgrade-p u)))
                  updates)
        (let ((new-start 0))
          (dolist (update updates)
            (let* ((start (mpeg-id3-update-start update))
                   (end (mpeg-id3-update-end update))
                   (changes (mpeg-id3-update-changes update))
                   (pics (mpeg-id3-update-pictures update))
                   (pics-p (mpeg-id3-update-pictures-supplied-p update))
                   (upgrade-p (mpeg-id3-update-upgrade-p update))
                   (original (read-octets source start (- end start)))
                   (data (cond ((and (null changes) (not pics-p) (not upgrade-p)) (copy-seq original))
                               ((= start end) (new-ordinary-id3v24-tag changes (when pics-p pics)))
                               (t (edit-id3v2 source start changes
                                              :ordinary t
                                              :pictures pics
                                              :pictures-supplied-p pics-p
                                              :upgrade-id3v2 upgrade-p)))))
              (setf (mpeg-id3-update-original update) original
                    (mpeg-id3-update-prepared update) data
                    (mpeg-id3-update-data update) data
                    (mpeg-id3-update-new-start update) new-start)
              (incf new-start (length data))))
          (loop
            (setf new-start 0)
            (dolist (update updates)
              (setf (mpeg-id3-update-new-start update) new-start)
              (incf new-start (length (mpeg-id3-update-data update))))
            (let* ((delta (- new-start stream-start))
                   (results
                     (loop for update in updates
                           for end = (mpeg-id3-update-end update)
                           for previous = (mpeg-id3-update-data update)
                           for data = (mpeg-id3-update-prepared update)
                           for end-delta = (- (+ (mpeg-id3-update-new-start update) (length previous)) end)
                           collect
                           (if (= (mpeg-id3-update-start update) end)
                               data
                               (pad-id3v2-tag
                                (relocate-ordinary-id3v2-offsets
                                 data stream-start (source-size source) delta
                                 :tag-end end :tag-end-delta end-delta
                                 :map-position (lambda (position) (mpeg-id3-position position updates stream-start delta)))
                                (length previous)))))
                   (stable (loop for update in updates for data in results
                                 always (= (length data) (length (mpeg-id3-update-data update))))))
              (loop for update in updates for data in results
                    do (setf (mpeg-id3-update-data update) data))
              (when stable (return))))
          (dolist (update updates)
            (unless (equalp (mpeg-id3-update-data update) (mpeg-id3-update-original update))
              (push (source-replacement (mpeg-id3-update-start update) (mpeg-id3-update-end update)
                                        (list (mpeg-id3-update-data update)))
                    replacements)))))
      (plan-source-replacements source replacements))))
