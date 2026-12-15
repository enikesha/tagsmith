(in-package #:tagsmith)

(defparameter +mp4-item-keys+
  (let ((table (make-hash-table :test 'equal)))
    (loop for (type key) on
          '("©nam" "TITLE" "©ART" "ARTIST" "©alb" "ALBUM" "©cmt" "COMMENT" "©gen" "GENRE"
            "©day" "DATE" "©wrt" "COMPOSER" "©grp" "GROUPING" "aART" "ALBUMARTIST" "cpil" "COMPILATION"
            "tmpo" "BPM" "cprt" "COPYRIGHT" "©lyr" "LYRICS" "©too" "ENCODEDBY" "soal" "ALBUMSORT"
            "soaa" "ALBUMARTISTSORT" "soar" "ARTISTSORT" "sonm" "TITLESORT" "soco" "COMPOSERSORT"
            "©wrk" "WORK" "©mvn" "MOVEMENTNAME" "©mvi" "MOVEMENTNUMBER" "©mvc" "MOVEMENTCOUNT"
            "pgap" "GAPLESSPLAYBACK" "tvsh" "SHOWNAME" "sosn" "SHOWSORT" "©pub" "LABEL")
          by #'cddr
          ;; The © of the atom types is the octet #xA9, which Latin-1 reads as that character
          do (setf (gethash type table) key))
    table)
  "The property each ilst item type holds.")

(defparameter +mp4-write-properties+
  '(("TITLE" "©nam" :text) ("ARTIST" "©ART" :text) ("ALBUM" "©alb" :text)
    ("ALBUMARTIST" "aART" :text) ("COMMENT" "©cmt" :text) ("GENRE" "©gen" :text)
    ("DATE" "©day" :text) ("COMPOSER" "©wrt" :text) ("GROUPING" "©grp" :text)
    ("COPYRIGHT" "cprt" :text) ("LYRICS" "©lyr" :text) ("ENCODEDBY" "©too" :text)
    ("ALBUMSORT" "soal" :text) ("ALBUMARTISTSORT" "soaa" :text)
    ("ARTISTSORT" "soar" :text) ("TITLESORT" "sonm" :text)
    ("COMPOSERSORT" "soco" :text) ("WORK" "©wrk" :text) ("MOVEMENTNAME" "©mvn" :text)
    ("SHOWNAME" "tvsh" :text) ("SHOWSORT" "sosn" :text) ("LABEL" "©pub" :text)
    ("BPM" "tmpo" :integer 2) ("MOVEMENTNUMBER" "©mvi" :integer 2)
    ("MOVEMENTCOUNT" "©mvc" :integer 2) ("COMPILATION" "cpil" :boolean 1)
    ("GAPLESSPLAYBACK" "pgap" :boolean 1) ("TRACKNUMBER" "trkn" :pair 8)
    ("DISCNUMBER" "disk" :pair 6)))

(defparameter +mp4-freeform-write-names+
  '(("MUSICBRAINZ_TRACKID" . "MusicBrainz Track Id")
    ("MUSICBRAINZ_ARTISTID" . "MusicBrainz Artist Id")
    ("MUSICBRAINZ_ALBUMID" . "MusicBrainz Album Id")
    ("MUSICBRAINZ_ALBUMARTISTID" . "MusicBrainz Album Artist Id")
    ("MUSICBRAINZ_RELEASEGROUPID" . "MusicBrainz Release Group Id")
    ("MUSICBRAINZ_RELEASETRACKID" . "MusicBrainz Release Track Id")
    ("MUSICBRAINZ_WORKID" . "MusicBrainz Work Id")))

(defun mp4-text-item-key (type mean name)
  (if (string= type "----")
      (and name (if (or (null mean) (string= mean "com.apple.iTunes"))
                    (described-key name)
                    (format nil "~:@(~A:~A~)" mean name)))
      (gethash type +mp4-item-keys+)))

(defun mp4-item-key (source item)
  (multiple-value-bind (data mean name) (item-data source item)
    (let* ((type (atom-type item))
           (key (cond ((string= type "trkn") "TRACKNUMBER")
                      ((string= type "disk") "DISCNUMBER")
                      ((string= type "gnre") "GENRE")
                      (t (mp4-text-item-key type mean name)))))
      (unless (and key (null data)
                   (some (lambda (child)
                           (not (member (atom-type child) '("mean" "name") :test #'equal)))
                         (strict-child-atoms source item)))
        key))))

(defun item-data (source item)
  "The data atoms of an ilst ITEM, as (type-indicator start end) of their values, and for a \"----\"
item its mean and name as second and third values."
  (let ((data '()) (mean nil) (name nil))
    (dolist (child (child-atoms source item))
      (let ((type (atom-type child)))
        (cond ((string= type "data")
               (when (>= (atom-content-size child) 8)
                 (let ((head (read-octets source (atom-content-start child) 4)))
                   (push (list (ldb (byte 24 0) (u32be head 0))
                               (+ (atom-content-start child) 8)
                               (atom-end child))
                         data))))
              ((or (string= type "mean") (string= type "name"))
               (when (>= (atom-content-size child) 4)
                 (let ((text (decode-text (read-octets source (+ (atom-content-start child) 4)
                                                       (- (atom-content-size child) 4))
                                          0 (- (atom-content-size child) 4) :utf-8)))
                   (if (string= type "mean") (setf mean text) (setf name text))))))))
    (values (nreverse data) mean name)))

(defun read-ilst (source ilst)
  "The properties and pictures of an ilst atom."
  (let ((tags '()) (pictures '()))
    (dolist (item (child-atoms source ilst))
      (multiple-value-bind (data mean name) (item-data source item)
        (let* ((type (atom-type item))
               (key (mp4-text-item-key type mean name)))
          (dolist (datum data)
            (destructuring-bind (indicator start end) datum
              (cond ((string= type "covr")
                     (push (make-picture :type 3 :offset start :size (- end start)
                                         :mime-type (case indicator
                                                      (12 "image/gif")
                                                      (13 "image/jpeg")
                                                      (14 "image/png")
                                                      (27 "image/bmp")))
                           pictures))
                    ((or (string= type "trkn") (string= type "disk"))
                     (when (>= (- end start) 6)
                       (let* ((octets (read-octets source start 6))
                              (number (u16be octets 2))
                              (total (u16be octets 4)))
                         (when (or (plusp number) (plusp total))
                           (setf tags (add-tag tags (if (string= type "trkn") "TRACKNUMBER" "DISCNUMBER")
                                               (if (plusp total)
                                                   (format nil "~D/~D" number total)
                                                   (princ-to-string number))))))))
                    ((string= type "gnre")
                     (when (>= (- end start) 2)
                       (setf tags (add-tag tags "GENRE"
                                           (genre-name (1- (u16be (read-octets source start 2) 0)))))))
                    ((and key (member indicator '(1 2)))
                     (setf tags (add-tag tags key (decode-text (read-octets source start (- end start))
                                                               0 (- end start)
                                                               (if (= indicator 1) :utf-8 :utf-16be)))))
                    ((and key (member indicator '(0 21)) (<= 1 (- end start) 8))
                     ;; An integer: tmpo, cpil, pgap and the like
                     (let ((octets (read-octets source start (- end start))))
                       (setf tags (add-tag tags key
                                           (princ-to-string
                                            (loop with n = 0 for o across octets
                                                  do (setf n (logior (ash n 8) o)) finally (return n)))))))))))))
    (values (finish-tags tags) (nreverse pictures))))

(defun validate-mp4-item (source item)
  (when (or (member (atom-type item) '("----" "covr" "trkn" "disk" "gnre") :test #'equal)
            (gethash (atom-type item) +mp4-item-keys+))
    (let ((children (strict-child-atoms source item)))
      (dolist (child children)
        (let ((minimum (cond ((equal (atom-type child) "data") 8)
                             ((member (atom-type child) '("mean" "name") :test #'equal) 4)
                             (t 0))))
          (when (< (atom-content-size child) minimum)
            (malformed "Truncated MP4 ~A field" (atom-type child)))))
      (when (equal (atom-type item) "----")
        (dolist (type '("mean" "name"))
          (when (> (count type children :key #'atom-type :test #'equal) 1)
            (unsupported-update "Ambiguous MP4 free-form identifier")))))))

(defun mp4-canonical-number (value limit key)
  (unless (and (plusp (length value))
               (every (lambda (c) (find c "0123456789")) value)
               (or (= (length value) 1) (char/= (char value 0) #\0)))
    (unsupported-update "MP4 numeric values must use canonical unsigned decimal" key))
  (let ((number (parse-integer value)))
    (when (> number limit) (unsupported-update "MP4 numeric value is out of range" key))
    number))

(defun mp4-property-payload (key value)
  (let* ((spec (assoc key +mp4-write-properties+ :test #'equal))
         (kind (third spec))
         (width (fourth spec)))
    (case kind
      (:pair
       (let* ((slash (position #\/ value))
              (number (mp4-canonical-number (subseq value 0 slash) #xffff key))
              (total (if slash (mp4-canonical-number (subseq value (1+ slash)) #xffff key) 0))
              (out (make-array width :element-type '(unsigned-byte 8) :initial-element 0)))
         (unless (and (or (plusp number) (plusp total))
                      (or (null slash) (plusp total)))
           (unsupported-update "MP4 position cannot round-trip exactly" key))
         (setf (aref out 2) (ldb (byte 8 8) number)
               (aref out 3) (ldb (byte 8 0) number)
               (aref out 4) (ldb (byte 8 8) total)
               (aref out 5) (ldb (byte 8 0) total))
         (values out 0)))
      ((:integer :boolean)
       (let* ((number (mp4-canonical-number value (if (eq kind :boolean) 1 #xffff) key))
              (width (if (and (eq kind :integer) (> number #x7fff)) 4 width))
              (out (make-array width :element-type '(unsigned-byte 8) :initial-element 0)))
         (dotimes (i width)
           (setf (aref out i) (ldb (byte 8 (* 8 (- width i 1))) number)))
         (values out 21)))
      (otherwise
       (let ((out (encode-utf-8 value)))
         (unless (and out (string= value (decode-text out 0 (length out) :utf-8)))
           (unsupported-update "MP4 text cannot round-trip exactly" key))
         (values out 1))))))

(defun validate-mp4-property-values (key values)
  (when (and (cdr values)
             (eq :boolean (third (assoc key +mp4-write-properties+ :test #'equal))))
    (unsupported-update "MP4 boolean properties require a single value or deletion" key))
  (dolist (value values) (mp4-property-payload key value)))

(defun mp4-data-segments (key values locales)
  (loop for locale in locales
        append (loop for value in values
                     append (multiple-value-bind (payload indicator) (mp4-property-payload key value)
                              (let ((prefix (make-array 8 :element-type '(unsigned-byte 8)
                                                         :initial-element 0)))
                                (store-u32be prefix 0 indicator)
                                (store-u32be prefix 4 locale)
                                (mp4-atom-segments "data" (list prefix payload)))))))

(defun mp4-new-item-segments (key values)
  (let* ((spec (assoc key +mp4-write-properties+ :test #'equal))
         (type (or (second spec) "----"))
         (identity nil))
    (unless spec
      (let* ((colon (position #\: key))
             (mean (if colon (subseq key 0 colon) "com.apple.iTunes"))
             (name (if colon (subseq key (1+ colon))
                       (or (cdr (assoc key +mp4-freeform-write-names+ :test #'equal)) key))))
        (unless (and (plusp (length mean)) (plusp (length name))
                     (equal key (mp4-text-item-key "----" mean name)))
          (unsupported-update "MP4 free-form key cannot round-trip" key))
        (setf identity
              (append (mp4-atom-segments "mean" (list (make-array 4 :element-type '(unsigned-byte 8)
                                                                 :initial-element 0)
                                                    (encode-utf-8 mean)))
                      (mp4-atom-segments "name" (list (make-array 4 :element-type '(unsigned-byte 8)
                                                                 :initial-element 0)
                                                    (encode-utf-8 name)))))))
    (mp4-atom-segments type (append identity (mp4-data-segments key values '(0))))))

(defun mp4-item-satisfied-p (source item entry)
  (and (cdr entry)
       (multiple-value-bind (data mean name) (item-data source item)
         (declare (ignore mean name))
         (and data (every (lambda (datum) (< (second datum) (third datum))) data)))
       (equal (cdr entry)
              (cdr (assoc (car entry)
                          (read-ilst source (make-atom "" (atom-start item) 0 (atom-end item)))
                          :test #'equal)))))

(defun edit-mp4-item (source item entry)
  (let* ((key (car entry))
         (children (strict-child-atoms source item))
         (locales nil))
    (dolist (child children)
      (when (equal (atom-type child) "data")
        (let ((prefix (read-octets source (atom-content-start child) 8)))
          (unless (zerop (aref prefix 0))
            (unsupported-update "Unsupported MP4 data version" key))
          (pushnew (u32be prefix 4) locales :test #'eql))))
    (let ((drop-identity (and (null (cdr entry)) (equal (atom-type item) "----")
                              (every (lambda (child)
                                       (member (atom-type child) '("data" "mean" "name") :test #'equal))
                                     children)))
          (data (unless (equal (atom-type item) "gnre")
                  (mp4-data-segments key (cdr entry) (or (nreverse locales) '(0)))))
          (body nil)
          (written nil))
      (dolist (child children)
        (if (equal (atom-type child) "data")
            (unless written
              (setf body (nconc body data) written t))
            (unless drop-identity
              (setf body (nconc body (mp4-source-atom-segments source child))))))
      (unless written (setf body (nconc body data)))
      (append
       (when (or body (and (cdr entry) (not (equal (atom-type item) "gnre"))))
         (mp4-atom-segments (atom-type item) body (= (atom-header-size item) 16)))
       (when (and (cdr entry) (equal (atom-type item) "gnre"))
         (mp4-new-item-segments key (cdr entry)))))))

(defun mp4-picture-indicator (picture)
  "Validate PICTURE for strict round-trip storage in an MP4 covr atom and return its data type indicator."
  (unless (= (picture-type picture) 3)
    (unsupported-update "MP4 covr atoms only support front cover pictures (type 3)" "PICTURE"))
  (when (plusp (length (or (picture-description picture) "")))
    (unsupported-update "MP4 covr atoms do not support picture descriptions" "PICTURE"))
  (let ((mime (picture-mime-type picture)))
    (cond ((string= mime "image/gif") 12)
          ((string= mime "image/jpeg") 13)
          ((string= mime "image/png") 14)
          ((string= mime "image/bmp") 27)
          (t (unsupported-update "MP4 covr atoms only support JPEG, PNG, BMP, and GIF images" "PICTURE")))))

(defun mp4-covr-item-segments (pictures)
  (when pictures
    (mp4-atom-segments
     "covr"
     (loop for pic in pictures
           for indicator = (mp4-picture-indicator pic)
           append (let ((prefix (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
                    (store-u32be prefix 0 indicator)
                    (mp4-atom-segments "data" (list prefix (picture-data pic))))))))

(defun mp4-ilst-pictures-state (source ilst)
  "Return (values pictures clean-p) for covr atoms inside ILST."
  (let ((pictures nil)
        (clean-p t))
    (dolist (item (strict-child-atoms source ilst))
      (when (equal (atom-type item) "covr")
        (let ((children (strict-child-atoms source item))
              (data-count 0))
          (dolist (child children)
            (if (equal (atom-type child) "data")
                (let* ((head (read-octets source (atom-content-start child) 4))
                       (indicator (ldb (byte 24 0) (u32be head 0)))
                       (start (+ (atom-content-start child) 8))
                       (end (atom-end child))
                       (mime (case indicator
                               (12 "image/gif")
                               (13 "image/jpeg")
                               (14 "image/png")
                               (27 "image/bmp"))))
                  (incf data-count)
                  (unless mime (setf clean-p nil))
                  (push (make-picture :type 3 :offset start :size (- end start) :mime-type mime)
                        pictures))
                (setf clean-p nil)))
          (when (zerop data-count)
            (setf clean-p nil)))))
    (values (nreverse pictures) clean-p)))

(defun mp4-ilst-pictures-satisfied-p (source ilst desired)
  (multiple-value-bind (existing clean-p) (mp4-ilst-pictures-state source ilst)
    (and clean-p (pictures-match-p source existing desired))))

(defun edit-mp4-ilst (source ilst patch additions &key pictures (pictures-supplied-p nil))
  (let ((segments nil)
        (changed nil)
        (edit-pics-p (and pictures-supplied-p
                          (not (mp4-ilst-pictures-satisfied-p source ilst pictures))))
        (emitted-pics nil))
    (dolist (item (strict-child-atoms source ilst))
      (validate-mp4-item source item)
      (let* ((type (atom-type item))
             (key (mp4-item-key source item))
             (entry (assoc key patch :test #'equal)))
        (cond
          ((and edit-pics-p (equal type "covr"))
           (setf changed t)
           (unless emitted-pics
             (setf emitted-pics t
                   segments (nconc segments (mp4-covr-item-segments pictures)))))
          ((and entry (not (mp4-item-satisfied-p source item entry)))
           (setf changed t
                 segments (nconc segments (edit-mp4-item source item entry))))
          ((not (mp4-padding-atom-p item))
           (setf segments (nconc segments (mp4-source-atom-segments source item
                                                                   (or additions edit-pics-p))))))))
    (dolist (entry additions)
      (setf changed t
            segments (nconc segments (mp4-new-item-segments (car entry) (cdr entry)))))
    (when (and edit-pics-p (not emitted-pics) pictures)
      (setf changed t
            segments (nconc segments (mp4-covr-item-segments pictures))))
    (values (if changed
                (mp4-atom-segments "ilst" (mp4-balance-padding segments (atom-content-size ilst))
                                   (= (atom-header-size ilst) 16))
                (list (source-range (atom-start ilst) (atom-end ilst))))
            changed)))


