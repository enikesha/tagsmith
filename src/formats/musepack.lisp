;;; Musepack: stream version 7 ("MP+", a fixed header) and 8 ("MPCK", packets with a stream header).
;;; Tags are an APE tag (and perhaps ID3v1) at the end.
(in-package #:tagsmith)

(defparameter +musepack-sample-rates+ #(44100 48000 37800 32000))

(defun musepack-varint (octets offset)
  "SV8's variable-length integer at OFFSET (seven bits an octet, high bit set on all but the last), and
the offset after it."
  (loop with value = 0
        for i from offset below (min (length octets) (+ offset 9))
        for octet = (u8 octets i)
        do (setf value (logior (ash value 7) (logand octet #x7f)))
        unless (logbitp 7 octet) return (values value (1+ i))
        finally (return (values value i))))

(defun read-musepack-sv8 (source start)
  "The sample count, sample rate and channels of an SV8 stream's SH packet."
  (let ((octets (read-octets source start 4096 :partial t)))
    (loop with offset = 4
          while (< (+ offset 2) (length octets))
          do (multiple-value-bind (size after) (musepack-varint octets (+ offset 2))
               (when (octets-equal-p octets offset "SH")
                 ;; CRC, version, then the sample count and beginning silence
                 (multiple-value-bind (samples at) (musepack-varint octets (+ after 5))
                   (multiple-value-bind (silence at) (musepack-varint octets at)
                     (when (< (1+ at) (length octets))
                       (return (values (- samples silence)
                                       (svref +musepack-sample-rates+ (ldb (byte 3 5) (u8 octets at)))
                                       (1+ (ldb (byte 4 4) (u8 octets (1+ at))))))))))
               (when (< size 3) (return nil))
               (incf offset size)))))

(defun read-musepack (source start file)
  "Reads the Musepack stream at START into FILE. Answers its properties and pictures."
  (multiple-value-bind (samples rate channels)
      (if (octets-equal-p (read-octets source start 4) 0 "MPCK")
          (read-musepack-sv8 source start)
          (let ((header (read-octets source start 12)))
            (values (* 1152 (u32le header 4))
                    (svref +musepack-sample-rates+ (ldb (byte 2 16) (u32le header 8)))
                    2)))
    (setf (audio-file-container file) :mpc
          (audio-file-codec file) :musepack
          (audio-file-sample-rate file) rate
          (audio-file-channels file) channels)
    (multiple-value-bind (ape pictures id3v1 end) (read-trailing-tags source)
      (when (and samples rate (plusp rate))
        (let ((duration (/ samples rate)))
          (setf (audio-file-duration file) duration)
          (when (plusp duration)
            (setf (audio-file-bit-rate file) (round (* 8 (- end start)) duration)))))
      (values nil nil ape id3v1 pictures))))

(defun musepack-stream-end (source start end)
  "Where the stream from START ends: after SV8's end packet, or NIL for SV7, whose header doesn't tell.
Signals MALFORMED-FILE when the stream passes END."
  (let ((head (read-octets source start 4)))
    (cond ((octets-equal-p head 0 "MPCK")
           (loop with offset = (+ start 4)
                 do (let ((packet (read-octets source offset (min 12 (max 0 (- end offset))))))
                      (multiple-value-bind (size header-size) (musepack-varint packet (min 2 (length packet)))
                        (unless (and (> (length packet) 2) (<= header-size size (- end offset))
                                     (not (logbitp 7 (u8 packet (1- header-size)))))
                          (malformed "Invalid or truncated Musepack packet at ~D" offset))
                        (incf offset size)
                        (when (octets-equal-p packet 0 "SE") (return offset))))))
          ((/= 7 (ldb (byte 4 0) (u8 head 3)))
           (unsupported-update "Musepack stream version is not qualified for writing"))
          ((< (- end start) 28) (malformed "Truncated Musepack stream"))
          (t nil))))
