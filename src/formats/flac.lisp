;;; FLAC (RFC 9639): "fLaC", then metadata blocks, STREAMINFO first, then the frames.
(in-package #:tagsmith)

(defconstant +flac-block-limit+ #xffffff)
(defconstant +flac-block-streaminfo+ 0)
(defconstant +flac-block-vorbis-comment+ 4)
(defconstant +flac-block-cuesheet+ 5)
(defconstant +flac-block-picture+ 6)

(defun read-flac-cuesheet (octets sample-rate duration)
  "Parse an RFC 9639 FLAC CUESHEET metadata block body into CHAPTER structs."
  (when (and (>= (length octets) 396) sample-rate (plusp sample-rate))
    (let* ((len (length octets))
           (num-tracks (u8 octets 395))
           (off 396)
           (tracks nil)
           (lead-out-samples nil))
      (dotimes (i num-tracks)
        (when (> (+ off 36) len) (return))
        (let* ((sample-offset (u64be octets off))
               (track-num (u8 octets (+ off 8)))
               (num-indices (u8 octets (+ off 35)))
               (next-off (+ off 36 (* 12 num-indices))))
          (when (> next-off len) (return))
          (if (or (= track-num 170) (= track-num 255))
              (setf lead-out-samples sample-offset)
              (push sample-offset tracks))
          (setf off next-off)))
      (setf tracks (nreverse tracks))
      (loop for (start . rest) on tracks
            for next-samples = (or (first rest) lead-out-samples)
            collect (make-chapter
                     :title nil
                     :start-time (/ start sample-rate)
                     :end-time (cond (next-samples (/ next-samples sample-rate))
                                     ((and duration (>= duration (/ start sample-rate))) duration)
                                     (t nil)))))))

(defun read-flac-streaminfo (octets start file)
  "Sets FILE's audio properties from the STREAMINFO block body at START in OCTETS."
  (let* ((packed (u64be octets (+ start 10)))
         (sample-rate (ldb (byte 20 44) packed))
         (channels (1+ (ldb (byte 3 41) packed)))
         (bits (1+ (ldb (byte 5 36) packed)))
         (samples (ldb (byte 36 0) packed)))
    (when (zerop sample-rate)
      (malformed "a STREAMINFO with a sample rate of 0"))
    (setf (audio-file-codec file) :flac
          (audio-file-lossless-p file) t
          (audio-file-sample-rate file) sample-rate
          (audio-file-channels file) channels
          (audio-file-bits-per-sample file) bits)
    (when (and (plusp sample-rate) (plusp samples))
      (setf (audio-file-duration file) (/ samples sample-rate)))))

(defun read-flac-blocks (source offset file)
  "Reads the metadata blocks after the \"fLaC\" at OFFSET into FILE. Answers the Vorbis comment's
properties and where the frames begin."
  (let ((tags '()) (pictures '()))
    (loop for header-offset = (+ offset 4) then (+ header-offset 4 length)
          for header = (read-octets source header-offset 4)
          for type = (ldb (byte 7 0) (u8 header 0))
          for length = (u24be header 1)
          do (cond ((= type +flac-block-streaminfo+)
                    (when (< length 34) (malformed "a STREAMINFO block of ~D octets" length))
                    (read-flac-streaminfo (read-octets source (+ header-offset 4) 34) 0 file))
                   ((= type +flac-block-vorbis-comment+)
                    (let ((body (read-octets source (+ header-offset 4) length)))
                      (multiple-value-bind (comment-tags vendor comment-pictures) (read-vorbis-comment body 0 length)
                        (setf tags comment-tags
                              (audio-file-encoder file) vendor)
                        (dolist (picture comment-pictures) (push picture pictures)))))
                   ((= type +flac-block-cuesheet+)
                    (when (and (null (audio-file-chapters file)) (>= length 396))
                      (let* ((body (read-octets source (+ header-offset 4) length))
                             (chaps (read-flac-cuesheet body
                                                        (audio-file-sample-rate file)
                                                        (audio-file-duration file))))
                        (when chaps (setf (audio-file-chapters file) chaps)))))
                   ((= type +flac-block-picture+)
                    (let ((picture (read-flac-picture-block source (+ header-offset 4) length)))
                      (when picture (push picture pictures)))))
          until (logbitp 7 (u8 header 0))
          finally (return (values tags (nreverse pictures) (+ header-offset 4 length))))))

(defun read-flac (source offset file)
  "Reads the FLAC stream at OFFSET (after any ID3v2 tag) into FILE. Answers its properties and pictures."
  (setf (audio-file-container file) :flac)
  (multiple-value-bind (tags pictures frames-start) (read-flac-blocks source offset file)
    (let ((duration (audio-file-duration file)))
      (multiple-value-bind (ape ape-pictures id3v1 audio-end) (read-trailing-tags source)
        (when (and duration (plusp duration))
          (setf (audio-file-bit-rate file)
                (round (* 8 (- audio-end frames-start)) duration)))
        (values tags pictures ape id3v1 ape-pictures)))))
