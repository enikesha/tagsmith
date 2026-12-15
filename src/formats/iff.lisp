;;; Chunked containers: RIFF WAVE (little-endian) and IFF AIFF/AIFC (big-endian). Each is a four-octet
;;; id, a size, and content padded to an even length.
(in-package #:tagsmith)

(defstruct (chunk (:constructor make-chunk (id start end)))
  "A chunk: its four-character ID, and where its content STARTs and ENDs."
  (id "" :type string)
  (start 0 :type index)
  (end 0 :type index))

(defun chunk-size (chunk) (- (chunk-end chunk) (chunk-start chunk)))

(defun iff-chunks (source start end endian)
  "The chunks from START to END; the last one is cut at END when the file is shorter than it says (a
recording that never finished its header)."
  (loop with offset = start
        while (<= (+ offset 8) end)
        collect (let* ((header (read-octets source offset 8))
                       (size (if (eq endian :little) (u32le header 4) (u32be header 4)))
                       (content (+ offset 8))
                       (content-end (min end (+ content size))))
                  (setf offset (+ content-end (logand size 1)))
                  (make-chunk (latin-1-text header 0 4) content content-end))))

(defun find-chunk (id chunks)
  (find id chunks :key #'chunk-id :test #'string=))

(defun chunk-id3v2 (source chunks)
  "Merge ID3v2 tags from every ID3 chunk, with earlier chunks taking priority per property."
  (let ((tags nil) (pictures nil) (chapters nil) (versions nil))
    (dolist (chunk chunks)
      (when (member (chunk-id chunk) '("ID3 " "id3 ") :test #'equal)
        (multiple-value-bind (found artwork end found-chapters found-versions)
            (read-id3v2-chain source (chunk-start chunk) (chunk-end chunk))
          (declare (ignore end))
          (setf tags (merge-tag-sets tags found)
                pictures (append pictures artwork)
                versions (nconc versions found-versions))
          (when (and (null chapters) found-chapters)
            (setf chapters found-chapters)))))
    (values tags pictures chapters versions)))

;;; WAV (RIFF WAVE, RF64 WAVE, BW64 WAVE)

(defstruct (ds64-info (:conc-name ds64-))
  "64-bit size fields parsed from an RF64/BW64 ds64 chunk."
  (riff-size 0 :type index)
  (data-size 0 :type index)
  (sample-count 0 :type index)
  (table-length 0 :type index)
  (table '() :type list))

(defun parse-ds64-body (octets)
  "Parse the body of an RF64/BW64 ds64 chunk."
  (when (< (length octets) 28)
    (malformed "Truncated RF64/BW64 ds64 chunk"))
  (let* ((riff-size (u64le octets 0))
         (data-size (u64le octets 8))
         (sample-count (u64le octets 16))
         (table-length (u32le octets 24))
         (needed (+ 28 (* 12 table-length))))
    (when (> needed (length octets))
      (malformed "Truncated RF64/BW64 ds64 size table"))
    (let ((table (loop for i below table-length
                       for at = (+ 28 (* 12 i))
                       collect (cons (latin-1-text octets at (+ at 4))
                                     (u64le octets (+ at 4))))))
      (make-ds64-info :riff-size riff-size
                      :data-size data-size
                      :sample-count sample-count
                      :table-length table-length
                      :table table))))

(defun resolve-rf64-chunk-size (id size32 ds64 remaining-table)
  "Resolve SIZE32 for chunk ID using DS64 when SIZE32 is #xFFFFFFFF.
Returns (values actual-size updated-table extended-p)."
  (cond
    ((/= size32 #xffffffff)
     (values size32 remaining-table nil))
    ((string= id "ds64")
     (malformed "RF64/BW64 ds64 chunk cannot use 0xFFFFFFFF extended size"))
    ((string= id "data")
     (values (ds64-data-size ds64) remaining-table t))
    (t
     (let ((entry (assoc id remaining-table :test #'string=)))
       (unless entry
         (malformed "Missing ds64 size table entry for chunk ~S" id))
       (values (cdr entry) (remove entry remaining-table :count 1 :test #'eq) t)))))

(defun read-rf64-ds64 (source)
  "Read and validate the mandatory leading ds64 chunk at offset 12 of an RF64/BW64 file."
  (when (< (source-size source) 20)
    (malformed "RF64/BW64 WAVE file without a ds64 chunk"))
  (let* ((header (read-octets source 12 8))
         (id (latin-1-text header 0 4))
         (size (u32le header 4)))
    (unless (string= id "ds64")
      (malformed "RF64/BW64 WAVE file must start with a ds64 chunk"))
    (when (or (< size 28) (= size #xffffffff) (> (+ 20 size) (source-size source)))
      (malformed "Invalid or truncated RF64/BW64 ds64 chunk"))
    (parse-ds64-body (read-octets source 20 size))))

(defun rf64-chunks (source start end ds64)
  "Walk RF64/BW64 chunks from START to END, resolving 0xFFFFFFFF sizes via DS64."
  (loop with offset = start
        with table = (ds64-table ds64)
        while (<= (+ offset 8) end)
        collect (let* ((header (read-octets source offset 8))
                       (id (latin-1-text header 0 4))
                       (size32 (u32le header 4)))
                  (multiple-value-bind (size next-table)
                      (resolve-rf64-chunk-size id size32 ds64 table)
                    (setf table next-table)
                    (let* ((content (+ offset 8))
                           (content-end (min end (+ content size))))
                      (setf offset (+ content-end (logand size 1)))
                      (make-chunk id content content-end))))))

(defun read-riff-info (source list-chunk)
  "The properties of a LIST chunk of type INFO."
  (let ((tags '()))
    (dolist (chunk (iff-chunks source (+ (chunk-start list-chunk) 4) (chunk-end list-chunk) :little))
      (let ((key (cdr (assoc (chunk-id chunk) +riff-info-keys+ :test #'string=))))
        (when key
          (let ((octets (read-octets source (chunk-start chunk) (chunk-size chunk))))
            (setf tags (add-tag tags key (trim-text (decode-8-bit-text octets 0 (text-end octets 0 (length octets)
                                                                                         :latin-1)))))))))
    (finish-tags tags)))

(defun read-wav (source file)
  "Reads a RIFF, RF64, or BW64 WAVE file into FILE. Answers its properties and pictures."
  (let* ((head (read-octets source 0 12 :partial t))
         (rf64-p (or (octets-equal-p head 0 "RF64") (octets-equal-p head 0 "BW64")))
         (chunks (if rf64-p
                     (rf64-chunks source 12 (source-size source) (read-rf64-ds64 source))
                     (iff-chunks source 12 (source-size source) :little)))
         (fmt (find-chunk "fmt " chunks))
         (data (find-chunk "data" chunks)))
    (unless (and fmt (>= (chunk-size fmt) 16)) (malformed "a WAVE file without a fmt chunk"))
    (let* ((octets (read-octets source (chunk-start fmt) (min 40 (chunk-size fmt))))
           (tag (u16le octets 0))
           (format (if (and (= tag #xFFFE) (>= (length octets) 26)) (u16le octets 24) tag))
           (byte-rate (u32le octets 8))
           (bits (u16le octets 14)))
      (setf (audio-file-container file) :wav
            (audio-file-codec file) (case format ((1 3) :pcm) (#x55 :mp3) (#x50 :mp2) (#xFF :aac)
                                      (t (intern (format nil "WAVE-~4,'0X" format) :keyword)))
            (audio-file-lossless-p file) (and (member format '(1 3)) t)
            (audio-file-channels file) (u16le octets 2)
            (audio-file-sample-rate file) (u32le octets 4)
            (audio-file-bits-per-sample file) (and (member format '(1 3)) (plusp bits) bits)
            (audio-file-bit-rate file) (* 8 byte-rate))
      (when (and data (plusp byte-rate))
        (setf (audio-file-duration file) (/ (chunk-size data) byte-rate))))
    (multiple-value-bind (id3v2 pictures chapters versions) (chunk-id3v2 source chunks)
      (when chapters (setf (audio-file-chapters file) chapters))
      (when versions (setf (audio-file-id3v2-versions file) versions))
      (let ((tags nil))
        (dolist (chunk chunks)
          (when (and (string= (chunk-id chunk) "LIST") (>= (chunk-size chunk) 4)
                     (octets-equal-p (read-octets source (chunk-start chunk) 4) 0 "INFO"))
            (setf tags (merge-tag-sets tags (read-riff-info source chunk)))))
        (values (merge-tag-sets tags id3v2) pictures)))))

;;; AIFF

(defun extended-float (octets offset)
  "The 80-bit IEEE 754 extended-precision number at OFFSET (AIFF's sample rate), as a rational."
  (let ((exponent (ldb (byte 15 0) (u16be octets offset)))
        (mantissa (u64be octets (+ offset 2))))
    (if (zerop mantissa) 0 (* mantissa (expt 2 (- exponent 16383 63))))))

(defun read-aiff (source file)
  "Reads an AIFF or AIFF-C file into FILE. Answers its properties and pictures."
  (let* ((chunks (iff-chunks source 12 (source-size source) :big))
         (comm (find-chunk "COMM" chunks)))
    (unless (and comm (>= (chunk-size comm) 18)) (malformed "an AIFF file without a COMM chunk"))
    (let* ((octets (read-octets source (chunk-start comm) (min 22 (chunk-size comm))))
           (channels (u16be octets 0))
           (frames (u32be octets 2))
           (bits (u16be octets 6))
           (rate (round (extended-float octets 8)))
           (compression (if (>= (length octets) 22) (latin-1-text octets 18 22) "NONE"))
           (pcm (member compression '("NONE" "sowt" "twos" "raw " "in24" "in32" "fl32" "fl64")
                        :test #'string=)))
      (setf (audio-file-container file) :aiff
            (audio-file-codec file) (if pcm :pcm (intern (string-upcase (string-trim " " compression)) :keyword))
            (audio-file-lossless-p file) (and pcm t)
            (audio-file-channels file) channels
            (audio-file-sample-rate file) rate
            (audio-file-bits-per-sample file) (and pcm (plusp bits) bits))
      (when (plusp rate)
        (setf (audio-file-duration file) (/ frames rate))
        (when pcm (setf (audio-file-bit-rate file) (* rate channels bits)))))
    (multiple-value-bind (id3v2 pictures chapters versions) (chunk-id3v2 source chunks)
      (when chapters (setf (audio-file-chapters file) chapters))
      (when versions (setf (audio-file-id3v2-versions file) versions))
      (let ((tags '()))
        (dolist (chunk chunks)
          (let ((key (cdr (assoc (chunk-id chunk) +aiff-text-keys+ :test #'equal))))
            (when key
              (let ((text (trim-text (decode-8-bit-text
                                     (read-octets source (chunk-start chunk) (chunk-size chunk))
                                     0 (chunk-size chunk)))))
                (when (plusp (length text))
                  (setf tags (merge-tag-sets tags (list (list key text)))))))))
        (values (merge-tag-sets tags id3v2) pictures)))))
