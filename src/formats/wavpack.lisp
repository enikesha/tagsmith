;;; WavPack: blocks that each start with a 32-octet "wvpk" header; the first tells the stream's format
;;; and length. Tags are an APE tag (and perhaps ID3v1) at the end.
(in-package #:tagsmith)

(defparameter +wavpack-sample-rates+
  #(6000 8000 9600 11025 12000 16000 22050 24000 32000 44100 48000 64000 88200 96000 192000))

(defconstant +wavpack-id-channel-info+ #x0d)
(defconstant +wavpack-id-sample-rate+ #x27)

(defun wavpack-metadata (octets start end)
  "The metadata sub-blocks of a block from START to END, as (id content-start content-end) lists."
  (loop with offset = start
        while (<= (+ offset 2) end)
        collect (let* ((id (u8 octets offset))
                       (large (logbitp 7 id))
                       (header (if large 4 2))
                       (words (if large
                                  (logior (u8 octets (+ offset 1)) (ash (u16le octets (+ offset 2)) 8))
                                  (u8 octets (+ offset 1))))
                       (size (- (* 2 words) (if (logbitp 6 id) 1 0)))
                       (content (+ offset header)))
                  (setf offset (+ content (* 2 words)))
                  (list (ldb (byte 6 0) id) content (min end (+ content size))))))

(defun read-wavpack (source start file)
  "Reads the WavPack stream at START into FILE. Answers its properties and pictures."
  (let* ((head (read-octets source start 32))
         (block-size (+ 8 (u32le head 4)))
         (block (read-octets source start (min block-size (* 64 1024)) :partial t))
         (flags (u32le head 24))
         (total (u32le head 12))
         (rate-index (ldb (byte 4 23) flags))
         (rate (and (< rate-index 15) (svref +wavpack-sample-rates+ rate-index)))
         (channels (if (logbitp 2 flags) 1 2))
         (dsd (logbitp 31 flags)))
    (loop for (id content content-end) in (wavpack-metadata block 32 (length block))
          do (cond ((and (= id +wavpack-id-channel-info+) (> content-end content))
                    (setf channels (u8 block content)))
                   ((and (= id +wavpack-id-sample-rate+) (>= (- content-end content) 3))
                    (setf rate (u24le block content)))))
    (setf (audio-file-container file) :wavpack
          (audio-file-codec file) (if dsd :dsd :wavpack)
          (audio-file-lossless-p file) (not (logbitp 3 flags)) ; the hybrid flag: lossy unless a correction file
          (audio-file-channels file) channels
          (audio-file-sample-rate file) (and rate (if dsd (* rate 8) rate))
          (audio-file-bits-per-sample file) (if dsd 1 (- (* 8 (1+ (ldb (byte 2 0) flags)))
                                                         (ldb (byte 5 13) flags))))
    (multiple-value-bind (ape pictures id3v1 end) (read-trailing-tags source)
      (when (and rate (plusp rate) (/= total #xFFFFFFFF))
        (let ((duration (/ total rate)))
          (setf (audio-file-duration file) duration)
          (when (plusp duration)
            (setf (audio-file-bit-rate file) (round (* 8 (- end start)) duration)))))
      (values nil nil ape id3v1 pictures))))

(defun wavpack-stream-end (source start end)
  "Where the run of WavPack blocks from START ends. Signals MALFORMED-FILE for one that passes END."
  (let ((header (make-array 32 :element-type '(unsigned-byte 8))))
    (loop with offset = start
          while (<= (+ offset 32) end)
          do (source-octets-into source offset header 32)
             (let ((size (+ 8 (u32le header 4))))
               (unless (octets-equal-p header 0 "wvpk") (return offset))
               (unless (and (>= size 32) (evenp size) (<= #x402 (u16le header 8) #x410))
                 (malformed "Invalid WavPack block header at ~D" offset))
               (when (> size (- end offset)) (malformed "Truncated WavPack block at ~D" offset))
               (incf offset size))
          finally (return offset))))
