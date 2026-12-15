(in-package #:tagsmith)

(defstruct ogg-comment-location
  serial codec
  bos-offset id-packet
  first-offset first-index first-data last-offset last-index last-data packet
  flac-extra-packets flac-meta-last-offset flac-meta-last-index flac-meta-last-data
  flac-pictures (flac-picture-count 0))

(defstruct ogg-comment-scan
  location pieces (number 0) (flac-more-meta-p nil))

(defstruct ogg-write-stream
  sequence pending-p ended-p)

(defun check-ogg-page-sequence (buf pos streams)
  (declare (type octets buf) (type index pos))
  (let* ((serial (u32le buf (+ pos 14)))
         (sequence (u32le buf (+ pos 18)))
         (flags (aref buf (+ pos 5)))
         (segments (aref buf (+ pos 26)))
         (stream (gethash serial streams)))
    (when (and stream (not (ogg-write-stream-ended-p stream)) (logbitp 1 flags))
      (malformed "Unexpected BOS inside an Ogg logical stream"))
    (when (or (null stream) (ogg-write-stream-ended-p stream))
      (unless (and (logbitp 1 flags) (zerop sequence) (not (logbitp 0 flags)))
        (malformed "Ogg logical stream must start with a BOS page"))
      (setf stream (make-ogg-write-stream :sequence #xffffffff)
            (gethash serial streams) stream))
    (unless (= sequence (logand #xffffffff (1+ (ogg-write-stream-sequence stream))))
      (malformed "Discontinuous Ogg page sequence"))
    (unless (eq (logbitp 0 flags) (not (null (ogg-write-stream-pending-p stream))))
      (malformed "Inconsistent Ogg continuation flag"))
    (when (plusp segments)
      (setf (ogg-write-stream-pending-p stream) (= 255 (aref buf (+ pos 26 segments)))))
    (when (and (logbitp 2 flags) (ogg-write-stream-pending-p stream))
      (malformed "Ogg stream ends in a partial packet"))
    (setf (ogg-write-stream-sequence stream) sequence
          (ogg-write-stream-ended-p stream) (logbitp 2 flags))))

(defun locate-ogg-comments (source)
  (let* ((file-size (source-size source))
         (buf-cap (min file-size (* 128 1024)))
         (buf (make-array buf-cap :element-type '(unsigned-byte 8)))
         (buf-start 0)
         (buf-end 0)
         (scans (make-hash-table))
         (streams (make-hash-table))
         (locations nil)
         (offset 0))
    (declare (type octets buf) (type index file-size buf-cap buf-start buf-end offset))
    (flet ((ensure-bytes (at needed)
             (when (> (+ at needed) file-size)
               (malformed "needs ~D octets at ~D, but the file ends at ~D" needed at file-size))
             (when (or (< at buf-start) (> (+ at needed) buf-end))
               (let ((len (min buf-cap (- file-size at))))
                 (source-octets-into source at buf len)
                 (setf buf-start at buf-end (+ at len))))
             (- at buf-start)))
      (loop while (< offset file-size)
            do (let* ((pos (ensure-bytes offset +ogg-page-header-size+))
                      (flags (aref buf (+ pos 5)))
                      (segments (aref buf (+ pos 26))))
                 (unless (and (octets-equal-p buf pos "OggS")
                              (zerop (aref buf (+ pos 4)))
                              (zerop (logand flags #xf8)))
                   (malformed "Invalid Ogg page header at ~D" offset))
                 (setf pos (ensure-bytes offset (+ +ogg-page-header-size+ segments)))
                 (let* ((data-size (ogg-lacing-sum buf (+ pos +ogg-page-header-size+) segments))
                        (page-size (+ +ogg-page-header-size+ segments data-size)))
                   (setf pos (ensure-bytes offset page-size))
                   (unless (= (u32le buf (+ pos 22)) (ogg-crc buf pos (+ pos page-size)))
                     (malformed "Invalid Ogg checksum at ~D" offset))
                   (let ((serial (u32le buf (+ pos 14))))
                     (check-ogg-page-sequence buf pos streams)
                     (when (logbitp 1 flags)
                       (setf (gethash serial scans)
                             (make-ogg-comment-scan
                              :location (make-ogg-comment-location :serial serial :bos-offset offset))))
                     (let* ((scan (gethash serial scans))
                            (location (ogg-comment-scan-location scan)))
                       (when (or (< (ogg-comment-scan-number scan) 2)
                                 (ogg-comment-scan-flac-more-meta-p scan))
                         (let ((data (+ +ogg-page-header-size+ segments)))
                           (loop for index below segments
                                 for size = (aref buf (+ pos +ogg-page-header-size+ index))
                                 while (or (< (ogg-comment-scan-number scan) 2)
                                           (ogg-comment-scan-flac-more-meta-p scan))
                                 do (when (and (= (ogg-comment-scan-number scan) 1)
                                               (null (ogg-comment-location-first-offset location)))
                                      (setf (ogg-comment-location-first-offset location) offset
                                            (ogg-comment-location-first-index location) index
                                            (ogg-comment-location-first-data location) data))
                                    (push (subseq buf (+ pos data) (+ pos data size))
                                          (ogg-comment-scan-pieces scan))
                                    (incf data size)
                                    (when (< size 255)
                                      (let ((packet (concatenate-octets (nreverse (ogg-comment-scan-pieces scan)))))
                                        (setf (ogg-comment-scan-pieces scan) nil)
                                        (cond
                                          ((zerop (ogg-comment-scan-number scan))
                                           (setf (ogg-comment-location-id-packet location) packet
                                                 (ogg-comment-location-codec location) (ogg-identification-codec packet)))
                                          ((= (ogg-comment-scan-number scan) 1)
                                           (when (ogg-comment-location-codec location)
                                             (setf (ogg-comment-location-last-offset location) offset
                                                   (ogg-comment-location-last-index location) (1+ index)
                                                   (ogg-comment-location-last-data location) data
                                                   (ogg-comment-location-packet location) packet
                                                   (ogg-comment-location-flac-meta-last-offset location) offset
                                                   (ogg-comment-location-flac-meta-last-index location) (1+ index)
                                                   (ogg-comment-location-flac-meta-last-data location) data)
                                             (when (and (eq (ogg-comment-location-codec location) :flac)
                                                        (>= (length packet) 4)
                                                        (not (logbitp 7 (aref packet 0))))
                                               (setf (ogg-comment-scan-flac-more-meta-p scan) t))
                                             (push location locations)))
                                          (t
                                           ;; Extra Ogg FLAC metadata packet (packet 2..K)
                                           (when (< (length packet) 4)
                                             (malformed "Truncated Ogg FLAC metadata packet"))
                                           (let ((block-type (logand #x7f (aref packet 0))))
                                             (push packet (ogg-comment-location-flac-extra-packets location))
                                             (when (= block-type 6)
                                               (incf (ogg-comment-location-flac-picture-count location))
                                               (let ((pic (read-flac-picture packet 4
                                                                             (min (length packet) (+ 4 (u24be packet 1)))
                                                                             nil)))
                                                 (when pic
                                                   (push pic (ogg-comment-location-flac-pictures location)))))
                                             (setf (ogg-comment-location-flac-meta-last-offset location) offset
                                                   (ogg-comment-location-flac-meta-last-index location) (1+ index)
                                                   (ogg-comment-location-flac-meta-last-data location) data)
                                             (when (logbitp 7 (aref packet 0))
                                               (setf (ogg-comment-scan-flac-more-meta-p scan) nil))))))
                                      (incf (ogg-comment-scan-number scan))))))
                       (when (and (logbitp 2 flags)
                                  (ogg-comment-location-codec location)
                                  (null (ogg-comment-location-packet location)))
                         (malformed "Ogg stream has no complete comment packet"))))
                   (incf offset page-size)))))
    (maphash (lambda (serial stream)
               (declare (ignore serial))
               (unless (ogg-write-stream-ended-p stream)
                 (malformed "Ogg logical stream has no EOS page")))
             streams)
    (unless locations (malformed "Ogg file has no recognized comment packet"))
    (dolist (location locations)
      (setf (ogg-comment-location-flac-extra-packets location)
            (nreverse (ogg-comment-location-flac-extra-packets location))
            (ogg-comment-location-flac-pictures location)
            (nreverse (ogg-comment-location-flac-pictures location))))
    (nreverse locations)))

(defun locate-ogg-comment (source)
  (first (locate-ogg-comments source)))

(defun edit-ogg-comment-packet (codec packet changes)
  (let ((start (ecase codec (:vorbis 7) (:opus 8) (:flac 4) (:speex 0))))
    (unless (and (>= (length packet) start)
                 (case codec
                   (:vorbis (and (= (aref packet 0) 3) (octets-equal-p packet 1 "vorbis")))
                   (:opus (octets-equal-p packet 0 "OpusTags"))
                   (:flac (and (= (logand (aref packet 0) #x7f) 4)
                               (= (u24be packet 1) (- (length packet) 4))))
                   (:speex t)))
      (malformed "Invalid ~A comment packet" codec))
    (let* ((fields-end (nth-value 1 (walk-vorbis-fields packet nil start)))
           (suffix (subseq packet fields-end))
           (edited (edit-vorbis-comment packet changes
                                        (if (eq codec :flac) +flac-block-limit+ #xffffffff)
                                        :start start :end fields-end))
           (prefix (subseq packet 0 start)))
      (when (and (eq codec :vorbis)
                 (or (zerop (length suffix)) (not (logbitp 0 (aref suffix 0)))))
        (malformed "Missing Vorbis comment framing bit"))
      (when (eq codec :flac)
        (when (plusp (length suffix)) (malformed "Trailing bytes in Ogg FLAC comments"))
        (store-u24be prefix 1 (length edited)))
      (concatenate 'octets prefix edited suffix))))

(defun plan-ogg-stream-replacements (source serial start-offset last added emit-fn)
  "Walk validated Ogg pages from START-OFFSET, replacing SERIAL's pages through LAST via EMIT-FN,
and renumbering subsequent pages of SERIAL only when ADDED differs from the removed page count."
  (let* ((file-size (source-size source))
         (buf-cap (min file-size (* 64 1024)))
         (buf (make-array buf-cap :element-type '(unsigned-byte 8)))
         (buf-start 0)
         (buf-end 0)
         (replacements nil)
         (removed 0)
         (offset start-offset))
    (declare (type octets buf) (type index file-size buf-cap buf-start buf-end offset))
    (loop while (< offset file-size)
          do (let* ((remaining (- file-size offset))
                    (need (min remaining (+ +ogg-page-header-size+ 255))))
               (when (or (< offset buf-start) (> (+ offset need) buf-end))
                 (let ((len (min buf-cap remaining)))
                   (source-octets-into source offset buf len)
                   (setf buf-start offset buf-end (+ offset len))))
               (let* ((pos (- offset buf-start))
                      (flags (aref buf (+ pos 5)))
                      (page-serial (u32le buf (+ pos 14)))
                      (segments (aref buf (+ pos 26)))
                      (end (+ offset +ogg-page-header-size+ segments
                              (ogg-lacing-sum buf (+ pos +ogg-page-header-size+) segments))))
                 (when (= serial page-serial)
                   (cond
                     ((<= offset last)
                      (incf removed)
                      (push (source-replacement offset end (funcall emit-fn offset)) replacements)
                      (when (and (= offset last) (= added removed))
                        (return)))
                     ((/= added removed)
                      (let ((sequence (logand #xffffffff (+ (u32le buf (+ pos 18)) (- added removed)))))
                        (push (source-replacement
                               offset end
                               (list (source-edit offset end
                                                  (lambda (bytes) (ogg-page-with-sequence bytes sequence)))))
                              replacements))))
                   (when (logbitp 2 flags) (return)))
                 (setf offset end))))
    replacements))

(defun plan-ogg-comment-update (source location packet)
  (let* ((serial (ogg-comment-location-serial location))
         (first (ogg-comment-location-first-offset location))
         (last (ogg-comment-location-last-offset location))
         (first-page (read-ogg-page source first))
         (last-page (if (= first last) first-page (read-ogg-page source last)))
         (first-index (ogg-comment-location-first-index location))
         (last-index (ogg-comment-location-last-index location))
         (suffix-laces (subseq (ogg-page-laces last-page) last-index))
         (sequence (u32le first-page 18))
         (prefix (when (plusp first-index)
                   (make-ogg-page serial sequence (logand (aref first-page 5) 3) 0
                                  (subseq (ogg-page-laces first-page) 0 first-index)
                                  (subseq first-page (+ 27 (aref first-page 26))
                                          (ogg-comment-location-first-data location)))))
         (pages (ogg-packet-pages packet serial (+ sequence (if prefix 1 0))
                                  :bos (and (null prefix) (logbitp 1 (aref first-page 5)))
                                  :eos (and (zerop (length suffix-laces))
                                            (logbitp 2 (aref last-page 5)))))
         (suffix (when (plusp (length suffix-laces))
                   (make-ogg-page serial (+ sequence (if prefix 1 0) (length pages))
                                  (logand (aref last-page 5) 4) (u64le last-page 6)
                                  suffix-laces (subseq last-page (ogg-comment-location-last-data location)))))
         (added (+ (if prefix 1 0) (length pages) (if suffix 1 0))))
    (plan-ogg-stream-replacements
     source serial first last added
     (lambda (offset)
       (append (when (= offset first)
                 (append (when prefix (list prefix)) pages))
               (when (and (= offset last) suffix) (list suffix)))))))

(defun ogg-comment-picture-state (packet start end)
  (let ((raw-count 0))
    (walk-vorbis-fields
     packet
     (lambda (offset next)
       (let ((equals (position #x3d packet :start (+ offset 4) :end next)))
         (when (and equals (string= "METADATA_BLOCK_PICTURE"
                                    (vorbis-field-key packet (+ offset 4) equals)))
           (incf raw-count))))
     start end)
    (multiple-value-bind (tags vendor pictures) (read-vorbis-comment packet start end)
      (declare (ignore tags vendor))
      (values pictures raw-count))))

(defun ogg-stream-pictures-satisfied-p (location start end target-pictures)
  (let ((codec (ogg-comment-location-codec location))
        (packet (ogg-comment-location-packet location)))
    (multiple-value-bind (comment-pics comment-raw-count)
        (ogg-comment-picture-state packet start end)
      (let ((comment-ok (and (= comment-raw-count (length comment-pics))
                             (pictures-match-p nil comment-pics target-pictures))))
        (if (eq codec :flac)
            (let* ((flac-count (ogg-comment-location-flac-picture-count location))
                   (flac-pics (ogg-comment-location-flac-pictures location))
                   (flac-ok (and (= flac-count (length flac-pics))
                                 (pictures-match-p nil flac-pics target-pictures))))
              (or (and (zerop flac-count) comment-ok)
                  (and (zerop comment-raw-count) flac-ok)))
            comment-ok)))))

(defun plan-ogg-flac-metadata-update (source location new-comment-packet)
  "Rewrite an Ogg FLAC logical stream's metadata packets (BOS packet 0, edited Vorbis comment packet 1,
and surviving non-PICTURE metadata packets), updating packet 0's header-packet count and last-block
flags, and renumbering subsequent pages of the same serial."
  (let* ((serial (ogg-comment-location-serial location))
         (bos (ogg-comment-location-bos-offset location))
         (last (ogg-comment-location-flac-meta-last-offset location))
         (last-page (read-ogg-page source last))
         (last-index (ogg-comment-location-flac-meta-last-index location))
         (suffix-laces (subseq (ogg-page-laces last-page) last-index))
         (kept-extra (loop for pkt in (ogg-comment-location-flac-extra-packets location)
                           unless (= 6 (logand #x7f (aref pkt 0)))
                             collect (copy-seq pkt)))
         (meta-packets (cons (copy-seq new-comment-packet) kept-extra))
         (id-packet (copy-seq (ogg-comment-location-id-packet location))))
    ;; Update last-block flag (#x80) across metadata packets 1..M
    (loop for (pkt . more) on meta-packets
          do (setf (aref pkt 0)
                   (if more
                       (logand (aref pkt 0) #x7f)
                       (logior (aref pkt 0) #x80))))
    ;; Update 16-bit header-packet count in packet 0 (bytes 7..8) when declared nonzero
    (when (plusp (u16be id-packet 7))
      (let ((count (length meta-packets)))
        (when (> count #xffff)
          (unsupported-update "Ogg FLAC metadata packet count exceeds 16-bit limit" "PICTURE"))
        (setf (aref id-packet 7) (ldb (byte 8 8) count)
              (aref id-packet 8) (ldb (byte 8 0) count))))
    (let* ((bos-pages (ogg-packet-pages id-packet serial 0 :bos t :eos nil))
           (seq (length bos-pages))
           (meta-pages nil))
      (loop for (pkt . more) on meta-packets
            do (let* ((eos-p (and (null more)
                                  (zerop (length suffix-laces))
                                  (logbitp 2 (aref last-page 5))))
                      (pages (ogg-packet-pages pkt serial seq :bos nil :eos eos-p)))
                 (incf seq (length pages))
                 (setf meta-pages (nconc meta-pages pages))))
      (let* ((first (ogg-comment-location-first-offset location))
             (suffix (when (plusp (length suffix-laces))
                       (make-ogg-page serial seq
                                      (logand (aref last-page 5) 4) (u64le last-page 6)
                                      suffix-laces
                                      (subseq last-page (ogg-comment-location-flac-meta-last-data location)))))
             (added (+ (length bos-pages) (length meta-pages) (if suffix 1 0))))
        (plan-ogg-stream-replacements
         source serial bos last added
         (lambda (offset)
           (append (when (= offset bos) bos-pages)
                   (when (= offset first) meta-pages)
                   (when (and (= offset last) suffix) (list suffix)))))))))

(defun plan-ogg-tag-update (source patch &optional pictures pictures-supplied-p)
  (let ((replacements nil)
        (encoded-pictures (when (and pictures-supplied-p pictures)
                            (mapcar (lambda (pic) (encode-base64 (encode-flac-picture pic)))
                                    pictures))))
    (loop for location in (locate-ogg-comments source)
          for first-p = t then nil
          do (let* ((codec (ogg-comment-location-codec location))
                    (packet (ogg-comment-location-packet location))
                    (start (ecase codec (:vorbis 7) (:opus 8) (:flac 4) (:speex 0)))
                    (end (nth-value 1 (walk-vorbis-fields packet nil start)))
                    (target-pics (when first-p pictures))
                    (pics-needed-p (and pictures-supplied-p
                                        (not (ogg-stream-pictures-satisfied-p location start end target-pics))))
                    (strip-flac-pics-p (and pics-needed-p
                                            (eq codec :flac)
                                            (plusp (ogg-comment-location-flac-picture-count location))))
                    (effective-patch
                      (if pics-needed-p
                          (append patch
                                  (list (cons "METADATA_BLOCK_PICTURE"
                                              (when first-p encoded-pictures))))
                          patch))
                    (changes (vorbis-property-changes packet effective-patch start end)))
               (cond
                 (strip-flac-pics-p
                  (let ((edited (if changes
                                    (edit-ogg-comment-packet codec packet changes)
                                    packet)))
                    (setf replacements
                          (nconc (plan-ogg-flac-metadata-update source location edited) replacements))))
                 (changes
                  (let ((edited (edit-ogg-comment-packet codec packet changes)))
                    (setf replacements
                          (nconc (plan-ogg-comment-update source location edited) replacements)))))))
    (plan-source-replacements source replacements)))
