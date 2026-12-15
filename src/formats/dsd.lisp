;;; DSD audio: Sony's DSF (little-endian chunks, an ID3v2 tag at the offset its header gives) and
;;; Philips' DSDIFF (.dff, big-endian IFF with 64-bit sizes).
(in-package #:tagsmith)

(defun read-dsf (source file)
  "Reads a DSF file into FILE. Answers its properties and pictures."
  (let* ((head (read-octets source 0 80))
         (metadata (u64le head 20))
         (channels (u32le head 52))
         (rate (u32le head 56))
         (samples (u64le head 64)))
    (unless (octets-equal-p head 28 "fmt ") (malformed "a DSF file without a fmt chunk"))
    (setf (audio-file-container file) :dsf
          (audio-file-codec file) :dsd
          (audio-file-lossless-p file) t
          (audio-file-channels file) channels
          (audio-file-sample-rate file) rate
          (audio-file-bits-per-sample file) 1
          (audio-file-bit-rate file) (* rate channels))
    (when (plusp rate) (setf (audio-file-duration file) (/ samples rate)))
    (if (and (plusp metadata) (< metadata (source-size source)))
        (multiple-value-bind (tags pictures end chapters versions) (read-id3v2-chain source metadata)
          (declare (ignore end))
          (when chapters (setf (audio-file-chapters file) chapters))
          (when versions (setf (audio-file-id3v2-versions file) versions))
          (values tags pictures))
        (values '() '()))))

(defun dff-chunks (source start end)
  "The chunks of a DSDIFF container from START to END."
  (loop with offset = start
        while (<= (+ offset 12) end)
        collect (let* ((header (read-octets source offset 12))
                       (size (u64be header 4))
                       (content (+ offset 12))
                       (content-end (min end (+ content size))))
                  (setf offset (+ content-end (logand size 1)))
                  (make-chunk (latin-1-text header 0 4) content content-end))))

(defun read-dff (source file)
  "Reads a DSDIFF file into FILE. Answers its properties and pictures."
  (let* ((chunks (dff-chunks source 16 (source-size source)))
         (prop (find-chunk "PROP" chunks))
         (sound (and prop (dff-chunks source (+ (chunk-start prop) 4) (chunk-end prop))))
         (fs (find-chunk "FS  " sound))
         (chnl (find-chunk "CHNL" sound))
         (data (or (find-chunk "DSD " chunks) (find-chunk "DST " chunks)))
         (rate (and fs (u32be (read-octets source (chunk-start fs) 4) 0)))
         (channels (and chnl (u16be (read-octets source (chunk-start chnl) 2) 0))))
    (setf (audio-file-container file) :dff
          (audio-file-codec file) :dsd
          (audio-file-lossless-p file) t
          (audio-file-channels file) channels
          (audio-file-sample-rate file) rate
          (audio-file-bits-per-sample file) 1)
    (when (and rate channels (plusp rate) (plusp channels))
      (setf (audio-file-bit-rate file) (* rate channels))
      (when (and data (string= (chunk-id data) "DSD "))
        (setf (audio-file-duration file) (/ (* 8 (chunk-size data)) channels rate))))
    (multiple-value-bind (tags pictures chapters versions) (chunk-id3v2 source chunks)
      (when chapters (setf (audio-file-chapters file) chapters))
      (when versions (setf (audio-file-id3v2-versions file) versions))
      (values tags pictures))))
