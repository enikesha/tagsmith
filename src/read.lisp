;;; READ-AUDIO-FILE: what format a file is, by its first octets after any ID3v2 tag, never by its name.
(in-package #:tagsmith)

(defun read-mpeg-or-adts-format (source start file)
  "Reads an MPEG audio or raw ADTS AAC stream at START into FILE, with the tags at the end of the file.
Answers those tags and their pictures, or NIL when no stream starts there."
  (multiple-value-bind (ape ape-pictures id3v1 end) (read-trailing-tags source)
    (when (< start end)
      (let* ((limit (min end (+ start *mpeg-sync-search*)))
             (initial-len (min (* 8 1024) (- limit start)))
             (initial (read-octets source start initial-len :partial t))
             (mpeg-frame (scan-mpeg-frames initial start end))
             (adts-frame (unless (and mpeg-frame (= (mpeg-offset mpeg-frame) start))
                           (scan-adts-frames source initial start end))))
        (when (and (null mpeg-frame) (null adts-frame) (< (length initial) (- limit start)))
          (let ((full (read-octets source start (- limit start) :partial t)))
            (setf initial full
                  mpeg-frame (scan-mpeg-frames full start end)
                  adts-frame (unless (and mpeg-frame (= (mpeg-offset mpeg-frame) start))
                               (scan-adts-frames source full start end)))))
        (cond
          ((and adts-frame
                (or (null mpeg-frame) (< (adts-offset adts-frame) (mpeg-offset mpeg-frame))))
           (when (read-adts-from-frame source end file adts-frame)
             (values nil nil ape id3v1 ape-pictures)))
          (mpeg-frame
           (when (read-mpeg-from-frame source start end file mpeg-frame initial)
             (values nil nil ape id3v1 ape-pictures))))))))

(defparameter +non-mpeg-stream-magics+
  '("tBaK" "OFR " "ajkg")
  "Unsupported audio stream signatures that may appear at offset 0 or after an ID3v2 tag.")

(defparameter +non-mpeg-file-magics+
  (list #(#x89 #x50 #x4e #x47)          ; PNG
        #(#xff #xd8 #xff)               ; JPEG
        #(#x50 #x4b #x03 #x04)          ; ZIP
        #(#x37 #x7a #xbc #xaf)          ; 7z
        #(#x7f #x45 #x4c #x46)          ; ELF
        #(#x1f #x8b)                    ; gzip
        #(#xfd #x37 #x7a #x58 #x5a #x00) ; xz
        "RF64" "BW64" "RIFF" "FORM" "FRM8" "MThd" ".RMF" ".snd"
        "%PDF" "GIF8" "Rar!" "BZh" "SQLite format 3")
  "Unsupported container/binary signatures at offset 0 that must not fall through to MPEG scanning.")

(defun magic-prefix-p (magic prefix)
  (if (stringp prefix)
      (octets-equal-p magic 0 prefix)
      (and (<= (length prefix) (length magic))
           (loop for i below (length prefix)
                 always (= (aref magic i) (aref prefix i))))))

(defun non-mpeg-container-p (magic start)
  (or (some (lambda (prefix) (magic-prefix-p magic prefix)) +non-mpeg-stream-magics+)
      (and (zerop start)
           (some (lambda (prefix) (magic-prefix-p magic prefix)) +non-mpeg-file-magics+))))

(defun read-format (source start file)
  "Reads the stream at START (after any ID3v2 tag) into FILE by its format. Answers its tags and
pictures. FILE's container stays NIL when SOURCE is of no format known here."
  (let ((magic (read-octets source start 16 :partial t)))
    (flet ((magic-p (offset string) (octets-equal-p magic offset string)))
      (cond ((magic-p 0 "fLaC") (read-flac source start file))
            ((magic-p 0 "MAC ") (read-monkeys-audio source start file))
            ((magic-p 0 "wvpk") (read-wavpack source start file))
            ((or (magic-p 0 "MPCK") (magic-p 0 "MP+")) (read-musepack source start file))
            ((magic-p 0 "TTA1") (read-tta source start file))
            ((some (lambda (prefix) (magic-prefix-p magic prefix)) +non-mpeg-stream-magics+) nil)
            ;; Only the formats above follow an ID3v2 tag; the rest start the file
            ((plusp start) (read-mpeg-or-adts-format source start file))
            ((magic-p 4 "ftyp") (read-mp4 source file))
            ((magic-p 0 "OggS") (read-ogg source file))
            ((and (or (magic-p 0 "RIFF") (magic-p 0 "RF64") (magic-p 0 "BW64"))
                  (magic-p 8 "WAVE"))
             (read-wav source file))
            ((and (magic-p 0 "FORM") (or (magic-p 8 "AIFF") (magic-p 8 "AIFC"))) (read-aiff source file))
            ((magic-p 0 "caff") (read-caf source file))
            ((guid-at-p magic 0 +asf-header+) (read-asf source file))
            ((and (>= (length magic) 4)
                  (= (aref magic 0) #x1a)
                  (= (aref magic 1) #x45)
                  (= (aref magic 2) #xdf)
                  (= (aref magic 3) #xa3))
             (read-matroska source file))
            ((magic-p 0 "DSD ") (read-dsf source file))
            ((and (magic-p 0 "FRM8") (magic-p 12 "DSD ")) (read-dff source file))
            ((non-mpeg-container-p magic start) nil)
            (t (read-mpeg-or-adts-format source start file))))))

(defmacro with-audio-read-errors ((path) &body body)
  `(handler-bind ((malformed-file (lambda (condition)
                                    (unless (malformed-file-path condition)
                                      (setf (malformed-file-path condition) ,path))))
                  ;; Whatever else goes wrong in a parser (an index past the octets a short file gave
                  ;; it) is the file contradicting its format
                  (error (lambda (condition)
                           (unless (typep condition '(or tagsmith-error file-error stream-error))
                             (error 'malformed-file :path ,path :reason (princ-to-string condition))))))
     ,@body))

(defun read-audio-source (source path)
  (let ((file (make-audio-file :path path)))
    (multiple-value-bind (id3v2 id3v2-pictures audio-start id3v2-chapters id3v2-versions)
        (read-id3v2-chain source 0)
      (multiple-value-bind (tags pictures ape id3v1 ape-pictures)
          (read-format source (or audio-start 0) file)
        (when (audio-file-container file)
          (setf (audio-file-tags file)
                (if (member (audio-file-container file) '(:wavpack :ape :mpc))
                    (merge-tag-sets tags ape id3v2 id3v1)
                    (merge-tag-sets tags id3v2 ape id3v1))
                (audio-file-pictures file) (append id3v2-pictures pictures ape-pictures))
          (when id3v2-versions
            (setf (audio-file-id3v2-versions file)
                  (append id3v2-versions (audio-file-id3v2-versions file))))
          (when (and (null (audio-file-chapters file)) id3v2-chapters)
            (setf (audio-file-chapters file) id3v2-chapters))
          (values file (or audio-start 0)))))))

(defun materialize-pictures (source file)
  "Load offset-backed picture octets into PICTURE-DATA so FILE is self-contained after SOURCE closes."
  (dolist (pic (audio-file-pictures file))
    (unless (picture-data pic)
      (setf (picture-data pic)
            (read-octets source (picture-offset pic) (picture-size pic))))))

(defun coerce-read-octets (vector)
  "Coerce VECTOR to a simple (unsigned-byte 8) octet vector, signaling TYPE-ERROR if invalid."
  (cond ((typep vector 'octets) vector)
        ((and (vectorp vector)
              (every (lambda (b) (and (integerp b) (<= 0 b 255))) vector))
         (coerce vector 'octets))
        (t (error 'type-error :datum vector :expected-type 'octets))))

(defun read-audio-file (path)
  "The audio file at PATH: an AUDIO-FILE with its properties, tags and pictures, or NIL when the file is
of no audio format known here. Signals MALFORMED-FILE for a file of a known format that contradicts it,
and FILE-ERROR for one that can't be read; no other error escapes."
  (with-audio-read-errors (path)
    (with-source (source path)
      (values (read-audio-source source path)))))

(defun read-audio-octets (octets &key (start 0) end (load-pictures t))
  "Read an audio file directly from octet vector OCTETS (between START and END).
Returns an AUDIO-FILE with PATH NIL, or NIL if unrecognized. When LOAD-PICTURES is true (default),
embedded picture payloads are loaded into PICTURE-DATA so READ-PICTURE-DATA works without a path."
  (let* ((vec (coerce-read-octets octets))
         (len (length vec))
         (stop (or end len)))
    (unless (and (integerp start) (integerp stop) (<= 0 start stop len))
      (error 'simple-tagsmith-error
             :format-control "Invalid slice bounds start=~S end=~S for vector of length ~D"
             :format-arguments (list start stop len)))
    (let* ((slice-len (- stop start))
           (source (make-source nil slice-len
                                :range-reader (lambda (s offset length)
                                                (declare (ignore s))
                                                (subseq vec (+ start offset) (+ start offset length))))))
      (when (and (zerop start) (= stop len))
        (setf (source-window source) vec
              (source-window-start source) 0
              (source-window-length source) len))
      (with-audio-read-errors (nil)
        (let ((file (read-audio-source source nil)))
          (when (and file load-pictures)
            (materialize-pictures source file))
          file)))))

(defun read-stream-into-octets (stream)
  "Drain binary input STREAM into a single octet vector."
  (let ((chunks nil)
        (total 0)
        (buf-size (* 64 1024)))
    (loop
      (let* ((buf (make-array buf-size :element-type '(unsigned-byte 8)))
             (n (read-sequence buf stream)))
        (when (zerop n) (return))
        (push (if (= n buf-size) buf (subseq buf 0 n)) chunks)
        (incf total n)))
    (let ((out (make-array total :element-type '(unsigned-byte 8)))
          (pos 0))
      (dolist (chunk (nreverse chunks) out)
        (replace out chunk :start1 pos)
        (incf pos (length chunk))))))

(defun read-audio-stream (stream &key (load-pictures t))
  "Read an audio file from binary input STREAM (element-type (unsigned-byte 8)).
Uses direct seeking without buffering the whole stream when STREAM is a seekable file stream at
position 0 with a known length; otherwise reads the stream into memory. Returns an AUDIO-FILE with
PATH NIL, or NIL if unrecognized."
  (let ((direct-length (ignore-errors
                         (let ((pos (file-position stream))
                               (len (file-length stream)))
                           (when (and (eql pos 0) (integerp len) (>= len 0)
                                      (file-position stream 0))
                             len)))))
    (if direct-length
        (let ((source (make-source stream direct-length :range-reader #'read-stream-range)))
          (with-audio-read-errors (nil)
            (let ((file (read-audio-source source nil)))
              (when (and file load-pictures)
                (materialize-pictures source file))
              file)))
        (read-audio-octets (read-stream-into-octets stream) :load-pictures load-pictures))))
