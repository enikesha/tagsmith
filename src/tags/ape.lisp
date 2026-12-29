;;; APEv1 and APEv2 tags: items of UTF-8 text (or binary data) by key, with a 32-octet footer that ends
;;; them. Monkey's Audio, WavPack and Musepack keep their tags this way; some MP3s carry one too.
(in-package #:tagsmith)

(defconstant +ape-footer-size+ 32)

(defparameter +ape-keys+
  '(("TRACK" . "TRACKNUMBER") ("YEAR" . "DATE") ("DISC" . "DISCNUMBER") ("MIXARTIST" . "REMIXER"))
  "APE item keys that name a property differently from its key.")

(defparameter +ape-picture-types+
  '((0 . "Cover Art (Other)")
    (1 . "Cover Art (Icon)")
    (2 . "Cover Art (Other Icon)")
    (3 . "Cover Art (Front)")
    (4 . "Cover Art (Back)")
    (5 . "Cover Art (Leaflet)")
    (6 . "Cover Art (Media)")
    (7 . "Cover Art (Lead Artist)")
    (8 . "Cover Art (Artist)")
    (9 . "Cover Art (Conductor)")
    (10 . "Cover Art (Band)")
    (11 . "Cover Art (Composer)")
    (12 . "Cover Art (Lyricist)")
    (13 . "Cover Art (Recording Location)")
    (14 . "Cover Art (During Recording)")
    (15 . "Cover Art (During Performance)")
    (16 . "Cover Art (Video Capture)")
    (17 . "Cover Art (Fish)")
    (18 . "Cover Art (Illustration)")
    (19 . "Cover Art (Band Logotype)")
    (20 . "Cover Art (Publisher Logotype)"))
  "Standard APEv2 binary item keys corresponding to ID3v2 picture types 0..20.")

(defun ape-picture-key-p (key)
  (and (stringp key) (not (null (search "COVER ART" (string-upcase key))))))

(defun ape-picture-type-for-key (key)
  (let ((entry (rassoc key +ape-picture-types+ :test #'string-equal)))
    (if entry
        (car entry)
        (let ((upper (string-upcase key)))
          (cond ((search "FRONT" upper) 3)
                ((search "BACK" upper) 4)
                (t 0))))))

(defun ape-picture-key-for-type (type)
  (cdr (assoc type +ape-picture-types+)))

(defun mime-type-from-filename (name)
  "Infer an image MIME type from a filename extension, or NIL."
  (when (and (stringp name) (plusp (length name)))
    (let ((dot (position #\. name :from-end t)))
      (when dot
        (let ((ext (string-downcase (subseq name (1+ dot)))))
          (cond ((or (string= ext "jpg") (string= ext "jpeg")) "image/jpeg")
                ((string= ext "png") "image/png")
                ((string= ext "gif") "image/gif")
                ((string= ext "bmp") "image/bmp")
                ((string= ext "webp") "image/webp")))))))

(defun ape-key (key)
  (let ((upper (described-key key)))
    (or (cdr (assoc upper +ape-keys+ :test #'string=)) upper)))

(defun ape-item-key (key)
  "The APE item key to store the property KEY under, or NIL when no item key reads back as KEY."
  (let ((item-key (or (car (rassoc key +ape-keys+ :test #'string=)) key)))
    (and (<= 2 (length item-key) 255)
         (every (lambda (c) (<= 32 (char-code c) 126)) item-key)
         (not (member item-key '("ID3" "TAG" "OGGS" "MP+") :test #'string=))
         (string= key (ape-key item-key))
         item-key)))

(defun ape-version-holds-p (version values)
  "Whether a tag of VERSION can hold VALUES exactly: APEv1 items are single ASCII texts."
  (or (= version 2000)
      (and (= 1 (length values))
           (every (lambda (c) (< (char-code c) 128)) (first values)))))

(defun ape-text-item (prefix values)
  "An item of VALUES. PREFIX is its value size (set here), flags, key and the NUL after the key."
  (let ((value (concatenate-octets
                (loop for (value . more) on values
                      collect (encode-utf-8 value)
                      when more collect (vector 0))))
        (prefix (copy-seq prefix)))
    (store-u32le prefix 0 (length value))
    (concatenate 'octets prefix value)))

(defun new-ape-text-item (item-key values)
  (ape-text-item (concatenate 'octets (make-array 8 :initial-element 0) (encode-utf-8 item-key) #(0)) values))

(defun validate-ape-pictures (pictures)
  "Validate PICTURES for strict round-trip storage in an APEv2 tag."
  (let ((seen-types (make-hash-table)))
    (dolist (pic pictures)
      (let* ((type (picture-type pic))
             (key (ape-picture-key-for-type type))
             (desc (or (picture-description pic) ""))
             (mime (picture-mime-type pic))
             (data (picture-data pic))
             (detected (or (infer-picture-mime-type data) (mime-type-from-filename desc))))
        (unless key
          (unsupported-update "Picture type has no APEv2 cover art mapping" "PICTURE"))
        (when (gethash type seen-types)
          (unsupported-update "APEv2 cannot store multiple pictures of the same type" "PICTURE"))
        (setf (gethash type seen-types) t)
        (unless (equal detected mime)
          (unsupported-update
           "APEv2 cannot round-trip this picture MIME type without a matching image header or filename extension"
           "PICTURE"))))))

(defun new-ape-picture-item (picture)
  (let* ((item-key (ape-picture-key-for-type (picture-type picture)))
         (desc (or (picture-description picture) ""))
         (desc-bytes (or (encode-utf-8 desc)
                         (unsupported-update "Picture description must be valid Unicode text" "PICTURE")))
         (value (concatenate-octets (list desc-bytes #(0) (picture-data picture))))
         (key-bytes (encode-utf-8 item-key))
         (header (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
    (when (> (length value) #xffffffff)
      (unsupported-update "APE picture item exceeds 32-bit size limit" "PICTURE"))
    (store-u32le header 0 (length value))
    (store-u32le header 4 2) ; binary item flag (bits 1..2 = 1)
    (concatenate-octets (list header key-bytes #(0) value))))

(defun ape-tag-with-items (header items footer)
  "The tag of ITEMS between HEADER (NIL when it has none) and FOOTER, which are given its size and count."
  (let* ((data (concatenate-octets items))
         (size (+ +ape-footer-size+ (length data))))
    (unless (<= size #xffffffff) (unsupported-update "APE tag exceeds its size limit"))
    (dolist (end (remove nil (list header footer)))
      (store-u32le end 12 size)
      (store-u32le end 16 (length items)))
    (concatenate-octets (remove nil (list header data footer)))))

(defun new-ape-tag (entries &optional pictures)
  "An APEv2 tag, with a header, of the properties ENTRIES and optional PICTURES.
Each property key must have an APE-ITEM-KEY; PICTURES must pass VALIDATE-APE-PICTURES."
  (when pictures (validate-ape-pictures pictures))
  (flet ((end (flags)
           (let ((end (make-array +ape-footer-size+ :element-type '(unsigned-byte 8) :initial-element 0)))
             (replace end (encode-utf-8 "APETAGEX"))
             (store-u32le end 8 2000)
             (store-u32le end 20 flags))))
    (ape-tag-with-items (end #xa0000000)
                        (append (loop for (key . values) in entries
                                      collect (new-ape-text-item (ape-item-key key) values))
                                (mapcar #'new-ape-picture-item pictures))
                        (end #x80000000))))

(defun ape-footer-at-p (octets offset)
  (octets-equal-p octets offset "APETAGEX"))

(defun ape-tag-start (octets offset)
  "Where the tag whose footer is at OFFSET in OCTETS begins (in OCTETS' terms, so perhaps before them),
counting its header when it has one."
  (let ((size (u32le octets (+ offset 12)))
        (flags (u32le octets (+ offset 20))))
    (- (+ offset +ape-footer-size+) size (if (logtest flags #x80000000) +ape-footer-size+ 0))))

(defun ape-item-value-end (start size flags key end last-p)
  "Where the value of SIZE at START ends, of the item FLAGS and KEY in a tag whose items end at END; or
NIL if that is past END. Some taggers give the cover they write last a size of one octet too many."
  (let ((value-end (+ start size)))
    (cond ((<= value-end end) value-end)
          ((and last-p (= value-end (1+ end)) (= 1 (ldb (byte 2 1) flags)) (ape-picture-key-p key)) end))))

(defun edit-ape-properties (source footer-offset patch
                            &key additions pictures (pictures-supplied-p nil))
  "Edits the properties PATCH names in the APE tag whose footer is at FOOTER-OFFSET, and appends those of
ADDITIONS (entries of PATCH) that it has no item for and can hold. When PICTURES-SUPPLIED-P is true,
replaces binary Cover Art items with PICTURES (APEv2 only). Answers the new tag, or NIL when nothing
changes; where the old one starts; the keys it then holds as PATCH asks; and whether PICTURES were
satisfied by this APE tag."
  (let* ((footer (read-octets source footer-offset 32))
         (size (u32le footer 12))
         (count (u32le footer 16))
         (version (u32le footer 8))
         (header-p (and (= version 2000) (logbitp 31 (u32le footer 20))))
         (start (progn
                  (unless (<= 32 size (+ footer-offset 32)) (malformed "Invalid APE tag size"))
                  (- (+ footer-offset 32) size)))
         (tag-start (- start (if header-p 32 0)))
         (header (when header-p
                   (when (minusp tag-start) (malformed "Invalid APE header offset"))
                   (read-octets source tag-start 32)))
         (body (read-octets source start (- size 32)))
         (records nil)
         (non-picture-keys nil)
         (opaque-keys nil)
         (satisfied nil)
         (existing-pictures nil)
         (picture-readonly-p nil)
         (pictures-satisfied-p (or (not pictures-supplied-p) (null pictures)))
         (pictures-change-p nil)
         (offset 0)
         (changed nil))
    (unless (member version '(1000 2000))
      (unsupported-update "Unknown APE tag version"))
    (when (and header
               (not (and (ape-footer-at-p header 0)
                         (= (u32le header 8) version)
                         (or (= (u32le header 12) size)
                             (and (= version 2000)
                                  (= (u32le header 12) +ape-footer-size+)
                                  (logbitp 29 (u32le header 20))))
                         (= (u32le header 16) count))))
      (malformed "APE header and footer disagree"))
    (when (and pictures-supplied-p (= version 2000))
      (setf pictures-satisfied-p t)
      (multiple-value-bind (ignored-tags found-pics) (read-ape-tag source footer-offset)
        (declare (ignore ignored-tags))
        (setf existing-pictures found-pics))
      (unless (pictures-match-p source existing-pictures pictures)
        (when pictures (validate-ape-pictures pictures))
        (setf pictures-change-p t)))
    (dotimes (index count)
      ;; Some taggers count more items than they write. None is missing if the last ends where the footer begins
      (when (and (plusp index) (= offset (length body))) (return))
      (unless (<= (+ offset 9) (length body)) (malformed "Truncated APE item header"))
      (let* ((length (u32le body offset))
             (flags (if (= version 1000) 0 (u32le body (+ offset 4))))
             (key-end (position 0 body :start (+ offset 8)))
             (value-start (and key-end (1+ key-end)))
             (item-key (and key-end (latin-1-text body (+ offset 8) key-end)))
             (end (and value-start (ape-item-value-end value-start length flags item-key (length body)
                                                       (= index (1- count))))))
        (unless end (malformed "Truncated APE item"))
        (store-u32le body offset (- end value-start))
        (let* ((key (ape-key item-key))
               (kind (ldb (byte 2 1) flags))
               (text-p (zerop kind))
               (picture-item-p (and (= kind 1) (ape-picture-key-p item-key)))
               (entry (and text-p (assoc key patch :test #'equal)))
               (values (and entry (ape-version-holds-p version (cdr entry)) (cdr entry)))
               (old (and entry (decode-texts body value-start end :utf-8))))
          (unless text-p (push (string-upcase item-key) opaque-keys))
          (unless picture-item-p (push (string-upcase item-key) non-picture-keys))
          (when values (pushnew key satisfied :test #'equal))
          (cond
            ((and pictures-change-p picture-item-p)
             (when (or (logbitp 0 flags) (logbitp 0 (u32le footer 20)))
               (setf picture-readonly-p t))
             (setf changed t))
            ((and entry (or (null values) (not (equal old values))))
             (when (and (= version 2000) (or (logbitp 0 flags) (logbitp 0 (u32le footer 20))))
               (unsupported-update "APE tag or item is read-only" key))
             (setf changed t)
             (when values
               (push (ape-text-item (subseq body offset value-start) values) records)))
            (t
             (push (subseq body offset end) records))))
        (setf offset end)))
    (unless (= offset (length body)) (malformed "Unexpected bytes after APE items"))
    (when pictures-change-p
      (when (or picture-readonly-p (and (= version 2000) (logbitp 0 (u32le footer 20))))
        (unsupported-update "APE tag or item is read-only" "PICTURE"))
      (dolist (pic pictures)
        (let ((item-key (ape-picture-key-for-type (picture-type pic))))
          (when (member (string-upcase item-key) non-picture-keys :test #'equal)
            (unsupported-update "An existing non-picture APE item uses this cover art key" "PICTURE"))
          (push (new-ape-picture-item pic) records)
          (setf changed t))))
    (loop for (key . values) in additions
          for item-key = (ape-item-key key)
          when (and item-key (ape-version-holds-p version values)
                    (not (member key satisfied :test #'equal)))
            do (when (and (= version 2000) (logbitp 0 (u32le footer 20)))
                 (unsupported-update "APE tag is read-only" key))
               (when (member item-key opaque-keys :test #'equal)
                 (unsupported-update "An APE item that is not text has this key" key))
               (push (new-ape-text-item item-key values) records)
               (push key satisfied)
               (setf changed t))
    (values (when changed (ape-tag-with-items header (nreverse records) footer))
            tag-start satisfied pictures-satisfied-p)))

(defun read-ape-tag (source footer-offset)
  "The properties and pictures of the APE tag whose footer is at FOOTER-OFFSET in SOURCE, as two values."
  (let* ((footer (read-octets source footer-offset +ape-footer-size+))
         (size (u32le footer 12))
         (count (u32le footer 16))
         (items-start (- (+ footer-offset +ape-footer-size+) size)))
    (when (or (< size +ape-footer-size+) (minusp items-start))
      (malformed "an APE tag of ~D octets ending at ~D" size (+ footer-offset +ape-footer-size+)))
    (let* ((items (read-octets source items-start (- size +ape-footer-size+)))
           (end (length items))
           (offset 0)
           (texts '())
           (pictures '()))
      (loop for index below count
            while (< (+ offset 8) end)
            do (let* ((value-size (u32le items offset))
                      (flags (if (= (u32le footer 8) 1000) 0 (u32le items (+ offset 4))))
                      (key-start (+ offset 8))
                      (key-end (or (position 0 items :start key-start :end end) end))
                      (key (latin-1-text items key-start key-end))
                      (value-start (1+ key-end))
                      (value-end (or (ape-item-value-end value-start value-size flags key end
                                                         (= index (1- count)))
                                     (return))))
                 (case (ldb (byte 2 1) flags)
                   (0 (push (cons (string-upcase key) (decode-texts items value-start value-end :utf-8))
                            texts))
                   (1 (when (ape-picture-key-p key)
                        ;; A file name/description, a NUL, then the picture
                        (let* ((nul (position 0 items :start value-start :end value-end))
                               (prefix (if nul (decode-text items value-start nul :utf-8) ""))
                               (data-start (if nul (1+ nul) value-start))
                               (canonical-p (rassoc key +ape-picture-types+ :test #'string-equal))
                               (mime (or (infer-picture-mime-type items data-start value-end)
                                         (mime-type-from-filename prefix))))
                          (push (make-picture :type (ape-picture-type-for-key key)
                                              :mime-type mime
                                              :description (if canonical-p prefix key)
                                              :offset (+ items-start data-start)
                                              :size (- value-end data-start))
                                pictures)))))
                 (setf offset value-end)))
      ;; In the order of their keys, as TagLib keeps them, so that where two items come to one property
      ;; (DATE, and YEAR read as DATE) the same one comes first
      (let ((tags '()))
        (loop for (key . values) in (stable-sort (nreverse texts) #'string< :key #'car)
              do (setf tags (apply #'add-tag tags (ape-key key) values)))
        (values (finish-tags tags) (nreverse pictures))))))
