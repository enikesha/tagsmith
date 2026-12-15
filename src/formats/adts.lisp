;;; Raw AAC in ADTS (Audio Data Transport Stream, ISO/IEC 13818-7 / 14496-3).
;;; Each frame carries a 7-byte header (or 9 bytes when protection_absent = 0) starting with the
;;; 12-bit syncword 0xFFF and 2-bit layer 00, which never collides with MPEG Layers I-III.
;;; Tags follow MPEG conventions: leading ID3v2 (including stacked) and trailing APE / ID3v1.
(in-package #:tagsmith)

(defparameter +adts-sample-rates+
  #(96000 88200 64000 48000 44100 32000 24000 22050 16000 12000 11025 8000 7350)
  "Sampling frequencies in Hz indexed by the 4-bit ADTS sampling_frequency_index (0..12).")

(defstruct (adts-frame (:conc-name adts-))
  "The fixed and variable header fields of one ADTS AAC frame."
  (offset 0 :type index)
  (mpeg-version 0 :type (member 0 1))   ; 0 = MPEG-4, 1 = MPEG-2
  (protection-absent 1 :type bit)       ; 1 = 7-byte header, 0 = 9-byte header with CRC
  (profile 0 :type (integer 0 3))
  (sample-rate 0 :type index)
  (channel-config 0 :type (integer 0 7))
  (channels nil :type (or null (integer 1 8)))
  (length 0 :type index)
  (buffer-fullness 0 :type (integer 0 2047))
  (blocks 1 :type (integer 1 4)))

(defun parse-adts-frame (octets offset file-offset)
  "The ADTS frame header at OFFSET in OCTETS (FILE-OFFSET in the file), or NIL if invalid."
  (declare (type octets octets) (type index offset))
  (when (<= (+ offset 7) (length octets))
    (let ((b0 (aref octets offset))
          (b1 (aref octets (+ offset 1))))
      ;; 12-bit syncword 0xFFF and 2-bit layer 00
      (when (and (= b0 #xff) (= (logand b1 #xf6) #xf0))
        (let* ((mpeg-version (ldb (byte 1 3) b1))
               (protection-absent (ldb (byte 1 0) b1))
               (header-length (if (= protection-absent 1) 7 9))
               (b2 (aref octets (+ offset 2)))
               (b3 (aref octets (+ offset 3)))
               (b4 (aref octets (+ offset 4)))
               (b5 (aref octets (+ offset 5)))
               (b6 (aref octets (+ offset 6)))
               (profile (ldb (byte 2 6) b2))
               (freq-index (ldb (byte 4 2) b2))
               (channel-config (logior (ash (ldb (byte 1 0) b2) 2)
                                       (ldb (byte 2 6) b3)))
               (frame-length (logior (ash (ldb (byte 2 0) b3) 11)
                                     (ash b4 3)
                                     (ldb (byte 3 5) b5)))
               (buffer-fullness (logior (ash (ldb (byte 5 0) b5) 6)
                                        (ldb (byte 6 2) b6)))
               (blocks (1+ (ldb (byte 2 0) b6))))
          (when (and (< freq-index 13)
                     (not (and (= mpeg-version 1) (= profile 3)))
                     (>= frame-length header-length))
            (make-adts-frame
             :offset file-offset
             :mpeg-version mpeg-version
             :protection-absent protection-absent
             :profile profile
             :sample-rate (svref +adts-sample-rates+ freq-index)
             :channel-config channel-config
             :channels (cond ((= channel-config 0) nil)
                             ((= channel-config 7) 8)
                             (t channel-config))
             :length frame-length
             :buffer-fullness buffer-fullness
             :blocks blocks)))))))

(defun same-adts-stream-p (a b)
  (and (= (adts-mpeg-version a) (adts-mpeg-version b))
       (= (adts-profile a) (adts-profile b))
       (= (adts-sample-rate a) (adts-sample-rate b))
       (= (adts-channel-config a) (adts-channel-config b))))

(defun read-adts-frame-at (source octets start pos end)
  (when (<= (+ pos 7) end)
    (let ((rel (- pos start)))
      (if (and (<= 0 rel) (<= (+ rel 7) (length octets)))
          (parse-adts-frame octets rel pos)
          (parse-adts-frame (read-octets source pos 7) 0 pos)))))

(defun scan-adts-frames (source octets start end)
  "The first confirmed ADTS frame in OCTETS (read from START in SOURCE, stream ending at END).
A single frame at START (after optional zero padding) reaching END exactly needs no second frame;
otherwise requires consecutive matching frames (up to 3 when stream continues past frame 2)."
  (declare (type octets octets) (type index start end))
  (loop with all-zero-prefix = t
        for i of-type index from 0 below (max 0 (- (length octets) 6))
        do (when (and (= (aref octets i) #xff)
                      (= (logand (aref octets (1+ i)) #xf6) #xf0))
             (let ((frame (parse-adts-frame octets i (+ start i))))
               (when frame
                 (let ((pos1 (+ start i (adts-length frame))))
                   (cond
                     ((and all-zero-prefix (= pos1 end))
                      (return frame))
                     ((< pos1 end)
                      (let ((frame2 (read-adts-frame-at source octets start pos1 end)))
                        (when (and frame2 (same-adts-stream-p frame frame2))
                          (let ((pos2 (+ pos1 (adts-length frame2))))
                            (cond
                              ((= pos2 end)
                               (return frame))
                              ((< pos2 end)
                               (let ((frame3 (read-adts-frame-at source octets start pos2 end)))
                                 (when (and frame3 (same-adts-stream-p frame frame3)
                                            (<= (+ pos2 (adts-length frame3)) end))
                                   (return frame))))))))))))))
           (when (and all-zero-prefix (not (zerop (aref octets i))))
             (setf all-zero-prefix nil))))

(defparameter *adts-sample-frame-limit* 256
  "Maximum number of ADTS frames walked to measure average bit rate and duration.")

(defun read-adts-from-frame (source end file first-frame)
  "Populates FILE from FIRST-FRAME of an ADTS stream ending at END."
  (let* ((start-offset (adts-offset first-frame))
         (sample-rate (adts-sample-rate first-frame))
         (pos start-offset)
         (total-bytes 0)
         (total-samples 0)
         (min-len (adts-length first-frame))
         (max-len (adts-length first-frame))
         (vbr-fullness (= (adts-buffer-fullness first-frame) #x7ff)))
    (loop for count below *adts-sample-frame-limit*
          for frame = first-frame then (and (<= (+ pos 7) end)
                                            (parse-adts-frame (read-octets source pos 7) 0 pos))
          while (and frame (same-adts-stream-p first-frame frame)
                     (<= (+ pos (adts-length frame)) end))
          do (let ((len (adts-length frame)))
               (incf total-bytes len)
               (incf total-samples (* 1024 (adts-blocks frame)))
               (incf pos len)
               (when (< len min-len) (setf min-len len))
               (when (> len max-len) (setf max-len len))
               (when (= (adts-buffer-fullness frame) #x7ff)
                 (setf vbr-fullness t))))
    (let ((stream-bytes (- end start-offset)))
      (setf (audio-file-container file) :adts
            (audio-file-codec file) :aac
            (audio-file-lossless-p file) nil
            (audio-file-sample-rate file) sample-rate
            (audio-file-channels file) (adts-channels first-frame)
            (audio-file-vbr-p file) (or vbr-fullness (/= min-len max-len)))
      (when (and (plusp total-samples) (plusp total-bytes) (plusp sample-rate))
        (setf (audio-file-bit-rate file) (round (* 8 total-bytes sample-rate) total-samples)
              (audio-file-duration file)
              (if (= pos end)
                  (/ total-samples sample-rate)
                  (/ (* total-samples stream-bytes) (* total-bytes sample-rate))))))
    file))

(defun validate-adts-write-layout (source stream-start)
  (let ((audio-end (nth-value 3 (read-trailing-tags source))))
    (check-no-other-trailer source stream-start audio-end)
    (unless (< stream-start audio-end)
      (malformed "ADTS file has no audio stream"))
    (let* ((limit (min audio-end (+ stream-start *mpeg-sync-search*)))
           (window (min (* 8 1024) (- limit stream-start)))
           (octets (read-octets source stream-start window :partial t))
           (frame (or (scan-adts-frames source octets stream-start audio-end)
                      (and (< (length octets) (- limit stream-start))
                           (scan-adts-frames source
                                             (read-octets source stream-start (- limit stream-start) :partial t)
                                             stream-start audio-end)))))
      (unless (and frame (<= (+ (adts-offset frame) (adts-length frame)) audio-end))
        (malformed "Invalid ADTS audio stream")))))

(defun plan-adts-tag-update (source stream-start patch
                             &optional pictures pictures-supplied-p upgrade-id3v2)
  (validate-adts-write-layout source stream-start)
  (plan-mpeg-tag-update source stream-start patch pictures pictures-supplied-p upgrade-id3v2))
