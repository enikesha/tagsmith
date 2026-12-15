;;; Container-level writing for RIFF WAVE and IFF AIFF / AIFF-C.
(in-package #:tagsmith)

(defun iff-container-size-bytes (total-size endian)
  (let ((body-size (- total-size 8)))
    (when (> body-size #xffffffff)
      (unsupported-update "Updated file exceeds 32-bit RIFF/FORM size limit"))
    (let ((out (make-array 4 :element-type '(unsigned-byte 8))))
      (if (eq endian :little)
          (store-u32le out 0 body-size)
          (store-u32be out 0 body-size)))))

(defun finalize-iff-replacements (source replacements endian)
  (when replacements
    (let ((delta (loop for replacement in replacements
                       sum (- (update-segments-length (source-replacement-segments replacement))
                              (- (source-replacement-end replacement)
                                 (source-replacement-start replacement))))))
      (push (source-replacement 4 8 (list (iff-container-size-bytes (+ (source-size source) delta) endian)))
            replacements)
      (plan-source-replacements source replacements))))

(defun iff-id3-chunk-p (chunk)
  (member (iff-raw-chunk-id chunk) '("ID3 " "id3 ") :test #'equal))

(defun apply-iff-id3-replacements (id3-chunks region-results created declared-end endian replacements)
  (let ((used-created nil))
    (loop for chunk in id3-chunks
          for result in region-results
          for start = (iff-raw-chunk-header-start chunk)
          for next = (iff-raw-chunk-next chunk)
          do (cond
               ((and created (not used-created) (= (iff-raw-chunk-start chunk) (iff-raw-chunk-end chunk)))
                (setf used-created t)
                (push (source-replacement start next
                                          (list (iff-chunk-bytes (iff-raw-chunk-id chunk) created endian)))
                      replacements))
               (result
                (push (source-replacement start next
                                          (when (plusp (length result))
                                            (list (iff-chunk-bytes (iff-raw-chunk-id chunk) result endian))))
                      replacements))))
    (when (and created (not used-created))
      (push (source-replacement declared-end declared-end
                                (list (iff-chunk-bytes "ID3 " created endian)))
            replacements))
    replacements))

;;; WAV (RIFF, RF64, and BW64 WAVE)

(defun riff-info-list-chunk-p (source chunk)
  (and (string= (iff-raw-chunk-id chunk) "LIST")
       (>= (- (iff-raw-chunk-end chunk) (iff-raw-chunk-start chunk)) 4)
       (octets-equal-p (read-octets source (iff-raw-chunk-start chunk) 4) 0 "INFO")))

(defun strict-rf64-chunks (source start end ds64)
  "Walk RF64/BW64 chunks from START to END strictly, resolving 0xFFFFFFFF sizes via DS64."
  (let ((offset start)
        (table (ds64-table ds64))
        (chunks nil))
    (loop while (< offset end)
          do (unless (<= (+ offset 8) end)
               (malformed "Truncated RF64/BW64 chunk header at ~D" offset))
             (let* ((header (read-octets source offset 8))
                    (id (latin-1-text header 0 4))
                    (size32 (u32le header 4)))
               (multiple-value-bind (size next-table extended-p)
                   (resolve-rf64-chunk-size id size32 ds64 table)
                 (setf table next-table)
                 (let* ((content (+ offset 8))
                        (content-end (+ content size))
                        (next (+ content-end (logand size 1))))
                   (when (> content-end end)
                     (malformed "Truncated RF64/BW64 chunk ~S at ~D" id offset))
                   (when (> next end)
                     (malformed "Missing even-byte pad on RF64/BW64 chunk ~S at ~D" id offset))
                   (push (make-iff-raw-chunk id offset content content-end next extended-p) chunks)
                   (setf offset next)))))
    (nreverse chunks)))

(defun finalize-wav-replacements (source replacements ds64-chunk)
  (when replacements
    (if ds64-chunk
        (let* ((delta (loop for replacement in replacements
                            sum (- (update-segments-length (source-replacement-segments replacement))
                                   (- (source-replacement-end replacement)
                                      (source-replacement-start replacement)))))
               (body-size (- (+ (source-size source) delta) 8)))
          (when (> body-size #xffffffffffffffff)
            (unsupported-update "Updated file exceeds 64-bit RF64/BW64 size limit"))
          (let ((out (make-array 8 :element-type '(unsigned-byte 8))))
            (store-u64le out 0 body-size)
            (push (source-replacement (iff-raw-chunk-start ds64-chunk)
                                      (+ (iff-raw-chunk-start ds64-chunk) 8)
                                      (list out))
                  replacements)
            (plan-source-replacements source replacements)))
        (finalize-iff-replacements source replacements :little))))

(defun validate-wav-write-layout (source file)
  (declare (ignore file))
  (let* ((header (read-octets source 0 12))
         (rf64-p (or (octets-equal-p header 0 "RF64") (octets-equal-p header 0 "BW64"))))
    (unless (and (or rf64-p (octets-equal-p header 0 "RIFF"))
                 (octets-equal-p header 8 "WAVE"))
      (malformed "Invalid RIFF/RF64/BW64 WAVE header"))
    (multiple-value-bind (chunks declared-end ds64-chunk)
        (if rf64-p
            (progn
              (unless (= (u32le header 4) #xffffffff)
                (malformed "RF64/BW64 header must specify 0xFFFFFFFF 32-bit size"))
              (let* ((ds64 (read-rf64-ds64 source))
                     (end (+ 8 (ds64-riff-size ds64))))
                (when (> end (source-size source))
                  (malformed "Truncated RF64/BW64 WAVE file"))
                (when (< end (source-size source))
                  (malformed "Unexpected trailing bytes after RF64/BW64 WAVE container"))
                (let ((chunks (strict-rf64-chunks source 12 end ds64)))
                  (values chunks end (first chunks)))))
            (let ((end (+ 8 (u32le header 4))))
              (when (> end (source-size source))
                (malformed "Truncated RIFF WAVE file"))
              (when (< end (source-size source))
                (malformed "Unexpected trailing bytes after RIFF WAVE container"))
              (values (strict-iff-chunks source 12 end :little) end nil)))
      (let ((fmt (find "fmt " chunks :key #'iff-raw-chunk-id :test #'string=))
            (data (find "data" chunks :key #'iff-raw-chunk-id :test #'string=)))
        (unless (and fmt (>= (- (iff-raw-chunk-end fmt) (iff-raw-chunk-start fmt)) 16))
          (malformed "WAVE file is missing a valid fmt chunk"))
        (let ((tag (u16le (read-octets source (iff-raw-chunk-start fmt) 2) 0)))
          (when (and (= tag #xfffe)
                     (< (- (iff-raw-chunk-end fmt) (iff-raw-chunk-start fmt)) 40))
            (malformed "Truncated WAVE_FORMAT_EXTENSIBLE fmt chunk")))
        (unless data
          (malformed "WAVE file is missing a data chunk"))
        (dolist (chunk chunks)
          (when (and (iff-raw-chunk-extended-size-p chunk)
                     (or (iff-id3-chunk-p chunk) (riff-info-list-chunk-p source chunk)))
            (unsupported-update "RF64/BW64 metadata chunk exceeds 32-bit size limit")))
        (values chunks declared-end ds64-chunk)))))

(defun plan-wav-tag-update (source file patch
                            &optional pictures pictures-supplied-p upgrade-id3v2)
  (multiple-value-bind (chunks declared-end ds64-chunk) (validate-wav-write-layout source file)
    (let* ((info-entries (loop for chunk in chunks
                               when (riff-info-list-chunk-p source chunk)
                                 collect (cons chunk (parse-strict-riff-info source chunk))))
           (id3-chunks (remove-if-not #'iff-id3-chunk-p chunks))
           (info-patch (loop for entry in patch
                             collect (if (and (cdr entry) (riff-info-representable-p (car entry) (cdr entry)))
                                         entry
                                         (list (car entry)))))
           (info-additions nil)
           (id3-additions nil)
           (replacements nil))
      (dolist (entry patch)
        (let* ((key (car entry))
               (values (cdr entry))
               (in-info (some (lambda (pair) (riff-info-has-key-p (cdr pair) key)) info-entries))
               (representable (and values (riff-info-representable-p key values))))
          (when values
            (cond
              ((and in-info representable))
              ((and (not in-info) info-entries (null id3-chunks) representable)
               (push entry info-additions))
              (t
               (push entry id3-additions))))))
      (setf info-additions (nreverse info-additions)
            id3-additions (nreverse id3-additions))
      (multiple-value-bind (region-results created-id3)
          (plan-ordinary-id3v2-regions
           source
           (mapcar (lambda (chunk) (cons (iff-raw-chunk-start chunk) (iff-raw-chunk-end chunk))) id3-chunks)
           patch
           :additions id3-additions
           :pictures pictures
           :pictures-supplied-p pictures-supplied-p
           :upgrade-id3v2 upgrade-id3v2)
        (loop for (chunk . records) in info-entries
              for first-p = t then nil
              do (multiple-value-bind (changed-p bytes)
                     (edit-riff-info-chunk source records info-patch (when first-p info-additions))
                   (when changed-p
                     (push (source-replacement (iff-raw-chunk-header-start chunk)
                                               (iff-raw-chunk-next chunk)
                                               (when bytes (list bytes)))
                           replacements))))
        (setf replacements
              (apply-iff-id3-replacements id3-chunks region-results created-id3 declared-end :little replacements))
        (finalize-wav-replacements source replacements ds64-chunk)))))

;;; AIFF / AIFC (IFF FORM)

(defun validate-aiff-write-layout (source file)
  (declare (ignore file))
  (let* ((header (read-octets source 0 12))
         (aifc-p (octets-equal-p header 8 "AIFC"))
         (declared-end (+ 8 (u32be header 4))))
    (unless (and (octets-equal-p header 0 "FORM")
                 (or (octets-equal-p header 8 "AIFF") aifc-p))
      (malformed "Invalid IFF AIFF header"))
    (when (> declared-end (source-size source))
      (malformed "Truncated AIFF file"))
    (when (< declared-end (source-size source))
      (malformed "Unexpected trailing bytes after AIFF container"))
    (let* ((chunks (strict-iff-chunks source 12 declared-end :big))
           (comm (find "COMM" chunks :key #'iff-raw-chunk-id :test #'string=))
           (ssnd (find "SSND" chunks :key #'iff-raw-chunk-id :test #'string=)))
      (unless (and comm (>= (- (iff-raw-chunk-end comm) (iff-raw-chunk-start comm)) (if aifc-p 22 18)))
        (malformed "AIFF file is missing a valid COMM chunk"))
      (let ((frames (u32be (read-octets source (+ (iff-raw-chunk-start comm) 2) 4) 0)))
        (when (and (plusp frames) (null ssnd))
          (malformed "AIFF file with audio frames is missing an SSND chunk")))
      (when ssnd
        (let ((ssnd-size (- (iff-raw-chunk-end ssnd) (iff-raw-chunk-start ssnd))))
          (when (< ssnd-size 8)
            (malformed "Truncated AIFF SSND chunk"))
          (when (> (u32be (read-octets source (iff-raw-chunk-start ssnd) 4) 0) (- ssnd-size 8))
            (malformed "AIFF SSND offset exceeds chunk size"))))
      (values chunks declared-end))))

(defun plan-aiff-tag-update (source file patch
                             &optional pictures pictures-supplied-p upgrade-id3v2)
  (multiple-value-bind (chunks declared-end) (validate-aiff-write-layout source file)
    (let* ((native-entries
             (loop for chunk in chunks
                   for key = (cdr (assoc (iff-raw-chunk-id chunk) +aiff-text-keys+ :test #'string=))
                   when key
                     collect (list chunk key
                                   (decode-aiff-text-value
                                    (read-octets source (iff-raw-chunk-start chunk)
                                                 (- (iff-raw-chunk-end chunk) (iff-raw-chunk-start chunk)))))))
           (id3-chunks (remove-if-not #'iff-id3-chunk-p chunks))
           (id3-additions nil)
           (replacements nil))
      (dolist (entry patch)
        (let* ((key (car entry))
               (values (cdr entry))
               (matches (remove key native-entries :key #'second :test-not #'equal))
               (representable (and values (aiff-text-representable-p key values))))
          (cond
            ((null values)
             (dolist (match matches)
               (let ((chunk (first match)))
                 (push (source-replacement (iff-raw-chunk-header-start chunk)
                                           (iff-raw-chunk-next chunk) nil)
                       replacements))))
            ((and matches representable)
             (unless (and (= (length matches) 1)
                          (equal (third (first matches)) (first values)))
               (let ((first-chunk (first (first matches)))
                     (chunk-id (car (rassoc key +aiff-text-keys+ :test #'string=))))
                 (push (source-replacement (iff-raw-chunk-header-start first-chunk)
                                           (iff-raw-chunk-next first-chunk)
                                           (list (encode-aiff-text-chunk chunk-id (first values))))
                       replacements)
                 (dolist (dup (rest matches))
                   (let ((chunk (first dup)))
                     (push (source-replacement (iff-raw-chunk-header-start chunk)
                                               (iff-raw-chunk-next chunk) nil)
                           replacements))))))
            (t
             (dolist (match matches)
               (let ((chunk (first match)))
                 (push (source-replacement (iff-raw-chunk-header-start chunk)
                                           (iff-raw-chunk-next chunk) nil)
                       replacements)))
             (push entry id3-additions)))))
      (setf id3-additions (nreverse id3-additions))
      (multiple-value-bind (region-results created-id3)
          (plan-ordinary-id3v2-regions
           source
           (mapcar (lambda (chunk) (cons (iff-raw-chunk-start chunk) (iff-raw-chunk-end chunk))) id3-chunks)
           patch
           :additions id3-additions
           :pictures pictures
           :pictures-supplied-p pictures-supplied-p
           :upgrade-id3v2 upgrade-id3v2)
        (setf replacements
              (apply-iff-id3-replacements id3-chunks region-results created-id3 declared-end :big replacements))
        (finalize-iff-replacements source replacements :big)))))
