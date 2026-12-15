;;; Monkey's Audio (.ape): "MAC ", then a header whose layout changed at version 3.98. Tags are an APE
;;; tag (and perhaps ID3v1) at the end.
(in-package #:tagsmith)

(defun read-monkeys-audio (source start file)
  "Reads the Monkey's Audio stream at START into FILE. Answers its properties and pictures."
  (let* ((head (read-octets source start 76 :partial t))
         (version (u16le head 4)))
    (multiple-value-bind (channels rate bits frames final-blocks blocks-per-frame)
        (if (>= version 3980)
            ;; A descriptor, then the header at the offset it gives
            (let ((header (read-octets source (+ start (u32le head 8)) 24)))
              (values (u16le header 18) (u32le header 20) (u16le header 16)
                      (u32le header 12) (u32le header 8) (u32le header 4)))
            (let ((compression (u16le head 6))
                  (flags (u16le head 8)))
              (values (u16le head 10) (u32le head 12)
                      (cond ((logtest flags 1) 8) ((logtest flags 8) 24) (t 16))
                      (u32le head 24) (u32le head 28)
                      (cond ((>= version 3950) (* 73728 4))
                            ((or (>= version 3900) (and (>= version 3800) (= compression 4000))) 73728)
                            (t 9216)))))
      (setf (audio-file-container file) :ape
            (audio-file-codec file) :ape
            (audio-file-lossless-p file) t
            (audio-file-channels file) channels
            (audio-file-sample-rate file) rate
            (audio-file-bits-per-sample file) bits)
      (multiple-value-bind (ape pictures id3v1 end) (read-trailing-tags source)
        (when (and (plusp rate) (plusp frames))
          (let ((duration (/ (+ (* (1- frames) blocks-per-frame) final-blocks) rate)))
            (setf (audio-file-duration file) duration)
            (when (plusp duration)
              (setf (audio-file-bit-rate file) (round (* 8 (- end start)) duration)))))
        (values nil nil ape id3v1 pictures)))))

(defun monkeys-audio-stream-end (source start end)
  "Where the stream from START ends by its descriptor, or NIL before version 3.98, whose header doesn't
tell. Signals MALFORMED-FILE when the stream passes END."
  (flet ((need (count)
           (when (> count (- end start)) (malformed "Truncated Monkey's Audio stream"))))
    (need 32)
    (let* ((head (read-octets source start 32))
           (version (u16le head 4)))
      (if (>= version 3980)
          (progn
            (need 52)
            (let* ((sizes (read-octets source (+ start 8) 28))
                   (length (+ (loop for offset from 0 below 28 by 4 unless (= offset 20) sum (u32le sizes offset))
                              (ash (u32le sizes 20) 32))))
              (unless (and (>= (u32le sizes 0) 52) (>= (u32le sizes 4) 24))
                (malformed "Invalid Monkey's Audio descriptor"))
              (need length)
              (+ start length)))
          ;; The seek table has where each frame starts; the last must start within the stream
          (let* ((flags (u16le head 8))
                 (frames (u32le head 24))
                 (elements-at (if (logbitp 2 flags) 36 32))
                 (elements (if (logbitp 4 flags)
                               (progn (need (+ elements-at 4))
                                      (u32le (read-octets source (+ start elements-at) 4) 0))
                               frames))
                 (table (+ elements-at (if (logbitp 4 flags) 4 0) (if (logbitp 5 flags) 0 (u32le head 16))))
                 (table-end (+ table (* 4 elements))))
            (need table-end)
            (unless (<= 1 frames elements) (malformed "Invalid Monkey's Audio frame count"))
            (unless (< (1- table-end)
                       (u32le (read-octets source (+ start table (* 4 (1- frames))) 4) 0)
                       (- end start (u32le head 20)))
              (malformed "Truncated Monkey's Audio stream"))
            nil)))))
