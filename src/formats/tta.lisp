;;; TrueAudio (TTA1) lossless audio streams: a 22-byte little-endian header with IEEE CRC-32,
;;; followed by a 32-bit frame-length seek table with its own CRC-32 and the encoded frames.
;;; Tags follow ID3 conventions: leading ID3v2 (including stacked) and trailing APE / ID3v1.
(in-package #:tagsmith)

(defconstant +tta1-header-size+ 22)

(defun parse-tta1-header (header)
  "Validate a 22-byte TTA1 header and return (values format channels bits sample-rate data-length)."
  (unless (and (>= (length header) +tta1-header-size+)
               (octets-equal-p header 0 "TTA1"))
    (malformed "Invalid TTA1 header signature"))
  (let ((audio-format (u16le header 4))
        (channels (u16le header 6))
        (bits (u16le header 8))
        (sample-rate (u32le header 10))
        (data-length (u32le header 14))
        (header-crc (u32le header 18)))
    (unless (and (member audio-format '(1 2 3))
                 (plusp channels)
                 (plusp bits)
                 (plusp sample-rate))
      (malformed "Invalid TTA1 header parameters"))
    (unless (= header-crc (crc32-ieee header 0 18))
      (malformed "Invalid TTA1 header CRC-32"))
    (values audio-format channels bits sample-rate data-length)))

(defun read-tta (source start file)
  "Reads a TrueAudio (TTA1) stream starting at START into FILE, along with trailing APE/ID3v1 tags."
  (multiple-value-bind (ape ape-pictures id3v1 audio-end) (read-trailing-tags source)
    (when (< audio-end (+ start +tta1-header-size+))
      (malformed "Truncated TTA1 header"))
    (multiple-value-bind (audio-format channels bits sample-rate data-length)
        (parse-tta1-header (read-octets source start +tta1-header-size+))
      (declare (ignore audio-format))
      (let ((audio-bytes (- audio-end start)))
        (setf (audio-file-container file) :tta
              (audio-file-codec file) :tta
              (audio-file-lossless-p file) t
              (audio-file-channels file) channels
              (audio-file-bits-per-sample file) bits
              (audio-file-sample-rate file) sample-rate
              (audio-file-duration file) (/ data-length sample-rate))
        (when (plusp data-length)
          (setf (audio-file-bit-rate file) (round (* 8 audio-bytes sample-rate) data-length)))
        (values nil nil ape id3v1 ape-pictures)))))

(defun validate-tta-write-layout (source stream-start)
  "Strictly validate TTA1 header, seek-table CRC-32, and exact audio-frame boundary before staging."
  (let ((audio-end (nth-value 3 (read-trailing-tags source))))
    (check-no-other-trailer source stream-start audio-end)
    (when (< audio-end (+ stream-start +tta1-header-size+))
      (malformed "Truncated TTA1 header"))
    (multiple-value-bind (audio-format channels bits sample-rate data-length)
        (parse-tta1-header (read-octets source stream-start +tta1-header-size+))
      (declare (ignore channels bits))
      (when (= audio-format 2)
        (unsupported-update "Encrypted TrueAudio (TTA1) files are not supported"))
      (let* ((frame-samples (floor (* sample-rate 256) 245))
             (total-frames (if (zerop data-length) 0 (ceiling data-length frame-samples)))
             (seek-table-size (* 4 total-frames))
             (seek-table-start (+ stream-start +tta1-header-size+))
             (frames-start (+ seek-table-start seek-table-size 4)))
        (when (> frames-start audio-end)
          (malformed "Truncated TTA1 seek table"))
        (let ((seek-bytes (read-octets source seek-table-start (+ seek-table-size 4))))
          (unless (= (u32le seek-bytes seek-table-size) (crc32-ieee seek-bytes 0 seek-table-size))
            (malformed "Invalid TTA1 seek table CRC-32"))
          (let* ((frames-total (loop for i below total-frames
                                     sum (u32le seek-bytes (* 4 i))))
                 (stream-end (+ frames-start frames-total)))
            (when (> stream-end audio-end)
              (malformed "Truncated TTA1 audio frames"))
            (when (< stream-end audio-end)
              (unsupported-update "Unrecognized data lies between TTA1 audio and its trailing tags"))))))))

(defun plan-tta-tag-update (source stream-start patch
                            &optional pictures pictures-supplied-p upgrade-id3v2)
  (validate-tta-write-layout source stream-start)
  (plan-mpeg-tag-update source stream-start patch pictures pictures-supplied-p upgrade-id3v2))
