;;; Tag-family encodings, mappings, and strict record parsing/editing for ASF metadata objects:
;;; Content Description, Extended Content Description, Metadata, and Metadata Library.
(in-package #:tagsmith)

(defun guid (string)
  "The sixteen octets of the GUID STRING (\"75B22630-668E-11CF-A6D9-00AA0062CE6C\") as ASF stores them:
the first three fields little-endian."
  (let* ((hex (remove #\- string))
         (octets (make-array 16 :element-type '(unsigned-byte 8))))
    (flet ((field (start length little)
             (loop for i below length
                   for octet = (parse-integer hex :start (* 2 (+ start i)) :end (* 2 (+ start i 1)) :radix 16)
                   do (setf (aref octets (if little (+ start (- length i 1)) (+ start i))) octet))))
      (field 0 4 t) (field 4 2 t) (field 6 2 t) (field 8 8 nil))
    octets))

(defun guid-at-p (octets offset guid)
  (and (<= (+ offset 16) (length octets))
       (not (mismatch octets guid :start1 offset :end1 (+ offset 16)))))

(defparameter +asf-content-description+ (guid "75B22633-668E-11CF-A6D9-00AA0062CE6C"))
(defparameter +asf-extended-content-description+ (guid "D2D0A440-E307-11D2-97F0-00A0C95EA850"))
(defparameter +asf-metadata+ (guid "C5F8CBEA-5BAF-4877-8467-AA8C44FA4CCA"))
(defparameter +asf-metadata-library+ (guid "44231C94-9498-49D1-A141-1D134E457054"))

(defparameter +asf-keys+
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name key) on
          '("WM/AlbumTitle" "ALBUM" "WM/AlbumArtist" "ALBUMARTIST" "WM/Composer" "COMPOSER"
            "WM/Writer" "LYRICIST" "WM/Genre" "GENRE" "WM/Year" "DATE" "WM/OriginalReleaseYear" "ORIGINALDATE"
            "WM/TrackNumber" "TRACKNUMBER" "WM/PartOfSet" "DISCNUMBER" "WM/Publisher" "LABEL"
            "WM/BeatsPerMinute" "BPM" "WM/Mood" "MOOD" "WM/ISRC" "ISRC" "WM/Lyrics" "LYRICS"
            "WM/Media" "MEDIA" "WM/Conductor" "CONDUCTOR" "WM/ModifiedBy" "REMIXER"
            "WM/EncodedBy" "ENCODEDBY" "WM/EncodingSettings" "ENCODING" "WM/AlbumSortOrder" "ALBUMSORT"
            "WM/AlbumArtistSortOrder" "ALBUMARTISTSORT" "WM/ArtistSortOrder" "ARTISTSORT"
            "WM/TitleSortOrder" "TITLESORT" "WM/Script" "SCRIPT" "WM/Language" "LANGUAGE"
            "WM/SubTitle" "SUBTITLE" "WM/SetSubTitle" "DISCSUBTITLE" "WM/ContentGroupDescription" "WORK"
            "WM/Barcode" "BARCODE" "WM/CatalogNo" "CATALOGNUMBER" "WM/Copyright" "COPYRIGHT")
          by #'cddr
          do (setf (gethash name table) key))
    table)
  "The properties of WM/ attributes. Others (\"MusicBrainz/Album Id\") name their property themselves.")

(defun asf-key (name)
  (or (gethash name +asf-keys+)
      ;; The content description object's fields, which some writers repeat as attributes
      (cdr (assoc name '(("Title" . "TITLE") ("Author" . "ARTIST") ("Copyright" . "COPYRIGHT")
                         ("Description" . "COMMENT"))
                  :test #'string=))
      (and (not (string= name "WM/" :end1 (min 3 (length name))))
           (described-key (substitute #\Space #\/ name)))))

(defun utf-16le-text (octets start end)
  (string-right-trim (list +nul-character+) (decode-text octets start end :utf-16le)))

(defun read-asf-picture (octets start end file-offset)
  "The picture of a WM/Picture attribute's value from START to END."
  (when (<= (+ start 5) end)
    (let* ((type (u8 octets start))
           (mime-start (+ start 5))
           (mime-end (text-end octets mime-start end :utf-16le))
           (description-start (+ mime-end 2))
           (description-end (text-end octets (min end description-start) end :utf-16le))
           (data-start (min end (+ description-end 2))))
      (make-picture :type type
                    :mime-type (utf-16le-text octets mime-start mime-end)
                    :description (utf-16le-text octets (min end description-start) description-end)
                    :offset (+ file-offset (- data-start start))
                    :size (min (u32le octets (1+ start)) (- end data-start))))))

;;; Writer mappings and UTF-16LE encoding

(defparameter +asf-content-description-slots+
  '(("TITLE" . 0) ("ARTIST" . 1) ("COPYRIGHT" . 2) ("COMMENT" . 3))
  "The four writable slots of ASF Content Description Object; slot 4 (Rating) is preserved untouched.")

(defparameter +asf-write-keys+
  (let ((table (make-hash-table :test 'equal)))
    (loop for (key name) on
          '("ALBUM" "WM/AlbumTitle"
            "ALBUMARTIST" "WM/AlbumArtist"
            "COMPOSER" "WM/Composer"
            "LYRICIST" "WM/Writer"
            "GENRE" "WM/Genre"
            "DATE" "WM/Year"
            "ORIGINALDATE" "WM/OriginalReleaseYear"
            "TRACKNUMBER" "WM/TrackNumber"
            "DISCNUMBER" "WM/PartOfSet"
            "LABEL" "WM/Publisher"
            "BPM" "WM/BeatsPerMinute"
            "MOOD" "WM/Mood"
            "ISRC" "WM/ISRC"
            "LYRICS" "WM/Lyrics"
            "MEDIA" "WM/Media"
            "CONDUCTOR" "WM/Conductor"
            "REMIXER" "WM/ModifiedBy"
            "ENCODEDBY" "WM/EncodedBy"
            "ENCODING" "WM/EncodingSettings"
            "ALBUMSORT" "WM/AlbumSortOrder"
            "ALBUMARTISTSORT" "WM/AlbumArtistSortOrder"
            "ARTISTSORT" "WM/ArtistSortOrder"
            "TITLESORT" "WM/TitleSortOrder"
            "SCRIPT" "WM/Script"
            "LANGUAGE" "WM/Language"
            "SUBTITLE" "WM/SubTitle"
            "DISCSUBTITLE" "WM/SetSubTitle"
            "WORK" "WM/ContentGroupDescription"
            "BARCODE" "WM/Barcode"
            "CATALOGNUMBER" "WM/CatalogNo"
            "MUSICBRAINZ_ALBUMID" "MusicBrainz/Album Id"
            "MUSICBRAINZ_ARTISTID" "MusicBrainz/Artist Id"
            "MUSICBRAINZ_ALBUMARTISTID" "MusicBrainz/Album Artist Id"
            "RELEASECOUNTRY" "MusicBrainz/Album Release Country"
            "RELEASESTATUS" "MusicBrainz/Album Status"
            "RELEASETYPE" "MusicBrainz/Album Type"
            "MUSICBRAINZ_RELEASEGROUPID" "MusicBrainz/Release Group Id"
            "MUSICBRAINZ_RELEASETRACKID" "MusicBrainz/Release Track Id"
            "MUSICBRAINZ_TRACKID" "MusicBrainz/Track Id"
            "MUSICBRAINZ_WORKID" "MusicBrainz/Work Id"
            "ACOUSTID_ID" "Acoustid/Id"
            "ACOUSTID_FINGERPRINT" "Acoustid/Fingerprint"
            "MUSICIP_PUID" "MusicIP/PUID")
          by #'cddr
          do (setf (gethash key table) name))
    table)
  "Canonical ASF attribute names for writing non-Content-Description properties.")

(defun asf-content-description-slot (key)
  (cdr (assoc key +asf-content-description-slots+ :test #'string=)))

(defun encode-asf-utf-16le (text &key key max-bytes)
  "Encode TEXT as BOM-less, NUL-terminated UTF-16LE octets for ASF.
Rejects invalid scalars, embedded NUL, Unicode noncharacters, and values exceeding MAX-BYTES."
  (let ((units nil))
    (loop with offset = 0
          while (< offset (length text))
          do (multiple-value-bind (code next) (string-scalar text offset)
               (unless (and code (plusp code))
                 (unsupported-update "ASF text must be valid Unicode without NUL" key))
               (when (unicode-noncharacter-p code)
                 (unsupported-update "ASF UTF-16 cannot round-trip Unicode noncharacters" key))
               (setf offset next)
               (if (< code #x10000)
                   (push code units)
                   (let ((value (- code #x10000)))
                     (push (+ #xd800 (ash value -10)) units)
                     (push (+ #xdc00 (logand value #x3ff)) units)))))
    (push 0 units)
    (let ((byte-length (* 2 (length units))))
      (when (and max-bytes (> byte-length max-bytes))
        (unsupported-update "ASF field exceeds format length limit" key))
      (let ((out (make-array byte-length :element-type '(unsigned-byte 8))))
        (loop for unit in (nreverse units) for at from 0 by 2
              do (store-u16le out at unit))
        out))))

(defun asf-write-attribute-name (key)
  "Return the canonical ASF attribute name for non-Content-Description KEY, or signal UNSUPPORTED-TAG-UPDATE."
  (or (gethash key +asf-write-keys+)
      (progn
        (when (and (>= (length key) 3) (string= key "WM/" :end1 3))
          (unsupported-update "Custom ASF keys cannot start with WM/" key))
        (when (find #\/ key)
          (unsupported-update "Custom ASF keys cannot contain '/'" key))
        (unless (and (writable-tag-value-p key)
                     (string= (asf-key key) key))
          (unsupported-update "ASF property key cannot round-trip" key))
        ;; Verify key encodes as valid UTF-16LE within u16le attribute-name length
        (encode-asf-utf-16le key :key key :max-bytes 65534)
        key)))

(defun validate-asf-patch-entry (key values)
  "Validate one ASF patch entry before planning or staging.
Returns NIL for deletions, or a plist describing the encoded target representation."
  (when values
    (if (asf-content-description-slot key)
        (progn
          (when (> (length values) 1)
            (unsupported-update "ASF Content Description fields support a single value only" key))
          (list :kind :content-description
                :slot (asf-content-description-slot key)
                :encoded (encode-asf-utf-16le (first values) :key key :max-bytes 65534)))
        (let* ((name (asf-write-attribute-name key))
               (name-bytes (encode-asf-utf-16le name :key key :max-bytes 65534))
               (encoded-values (mapcar (lambda (v) (encode-asf-utf-16le v :key key :max-bytes #xffffffff))
                                       values))
               (ecd-p (and (= (length encoded-values) 1)
                           (<= (length (first encoded-values)) 65534))))
          (list :kind (if ecd-p :ecd :metadata-library)
                :name name
                :name-bytes name-bytes
                :values encoded-values)))))

(defun encode-asf-picture (picture)
  "Encode PICTURE as an ASF WM/Picture binary attribute payload."
  (let* ((type (picture-type picture))
         (mime-bytes (encode-asf-utf-16le (picture-mime-type picture) :key "PICTURE" :max-bytes #xffffffff))
         (desc-bytes (encode-asf-utf-16le (or (picture-description picture) "") :key "PICTURE" :max-bytes #xffffffff))
         (data (picture-data picture))
         (size (+ 5 (length mime-bytes) (length desc-bytes) (length data))))
    (when (> size #xffffffff)
      (unsupported-update "ASF WM/Picture payload exceeds 32-bit size limit" "PICTURE"))
    (let ((header (make-array 5 :element-type '(unsigned-byte 8))))
      (setf (aref header 0) type)
      (store-u32le header 1 (length data))
      (concatenate-octets (list header mime-bytes desc-bytes data)))))

(defun validate-asf-pictures (pictures)
  "Validate and encode PICTURES for ASF WM/Picture storage.
Returns NIL for deletions, or a target spec plist targeting :ecd or :metadata-library."
  (when pictures
    (let* ((name-bytes (encode-asf-utf-16le "WM/Picture" :key "PICTURE" :max-bytes 65534))
           (payloads (mapcar #'encode-asf-picture pictures))
           (ecd-p (and (= (length payloads) 1)
                       (<= (length (first payloads)) 65535))))
      (list :kind (if ecd-p :ecd :metadata-library)
            :type 1
            :name "WM/Picture"
            :name-bytes name-bytes
            :values payloads))))

;;; Strict raw parsing of the four ASF metadata objects

(defstruct asf-cd-object
  "Strictly parsed ASF Content Description Object."
  start end
  ;; Vector of 5 (field-start . field-end) ranges in SOURCE
  ranges
  ;; Vector of 4 decoded strings (or NIL when field length is 0) for TITLE/ARTIST/COPYRIGHT/COMMENT
  values)

(defstruct asf-attr-record
  "Strictly parsed Extended Content Description, Metadata, or Metadata Library record."
  start end
  key
  value)

(defstruct asf-attr-object
  "Strictly parsed ASF attribute container (:ecd, :metadata, or :metadata-library)."
  kind start end records)

(defun decode-asf-le-uint (octets)
  (loop with n = 0
        for i from (1- (length octets)) downto 0
        do (setf n (logior (ash n 8) (aref octets i)))
        finally (return (princ-to-string n))))

(defun parse-strict-asf-content-description (source obj-start obj-end)
  (let ((content (+ obj-start 24)))
    (when (< (- obj-end content) 10)
      (malformed "Truncated ASF Content Description Object"))
    (let* ((lens-bytes (read-octets source content 10))
           (lengths (loop for i below 5 collect (u16le lens-bytes (* 2 i))))
           (offset (+ content 10))
           (ranges (make-array 5))
           (values (make-array 4 :initial-element nil)))
      (unless (= (+ offset (reduce #'+ lengths)) obj-end)
        (malformed "ASF Content Description field lengths do not match object size"))
      (loop for i below 5
            for len in lengths
            do (let ((field-end (+ offset len)))
                 (setf (aref ranges i) (cons offset field-end))
                 (when (and (< i 4) (plusp len))
                   (setf (aref values i)
                         (utf-16le-text (read-octets source offset len) 0 len)))
                 (setf offset field-end)))
      (make-asf-cd-object :start obj-start :end obj-end :ranges ranges :values values))))

(defun parse-strict-asf-ecd (source obj-start obj-end)
  (let ((content (+ obj-start 24)))
    (when (< (- obj-end content) 2)
      (malformed "Truncated ASF Extended Content Description Object"))
    (let ((count (u16le (read-octets source content 2) 0))
          (offset (+ content 2))
          (records nil))
      (loop repeat count
            do (when (> (+ offset 2) obj-end)
                 (malformed "Truncated ASF Extended Content Description descriptor"))
               (let* ((rec-start offset)
                      (name-len (u16le (read-octets source offset 2) 0))
                      (name-start (+ offset 2))
                      (name-end (+ name-start name-len)))
                 (when (> (+ name-end 4) obj-end)
                   (malformed "Truncated ASF Extended Content Description name"))
                 (let* ((meta (read-octets source name-end 4))
                        (type (u16le meta 0))
                        (val-len (u16le meta 2))
                        (val-start (+ name-end 4))
                        (val-end (+ val-start val-len)))
                   (when (> val-end obj-end)
                     (malformed "Truncated ASF Extended Content Description value"))
                   (let* ((name (utf-16le-text (read-octets source name-start name-len) 0 name-len))
                          (pic-p (and (string= name "WM/Picture") (= type 1)))
                          (mapped (asf-key name))
                          (text-p (and mapped (= type 0)))
                          (num-p (and mapped (member type '(2 3 4 5)) (<= 1 val-len 8)))
                          (key (cond (pic-p :picture)
                                     ((or text-p num-p) mapped)
                                     (t nil)))
                          (value (cond
                                   (pic-p (read-asf-picture (read-octets source val-start val-len)
                                                            0 val-len val-start))
                                   (text-p (utf-16le-text (read-octets source val-start val-len) 0 val-len))
                                   (num-p (decode-asf-le-uint (read-octets source val-start val-len)))
                                   (t nil))))
                     (push (make-asf-attr-record :start rec-start :end val-end :key key :value value)
                           records)
                     (setf offset val-end)))))
      (unless (= offset obj-end)
        (malformed "Trailing bytes in ASF Extended Content Description Object"))
      (make-asf-attr-object :kind :ecd :start obj-start :end obj-end :records (nreverse records)))))

(defun parse-strict-asf-metadata (source obj-start obj-end kind)
  (let ((content (+ obj-start 24)))
    (when (< (- obj-end content) 2)
      (malformed "Truncated ASF Metadata Object"))
    (let ((count (u16le (read-octets source content 2) 0))
          (offset (+ content 2))
          (records nil))
      (loop repeat count
            do (when (> (+ offset 12) obj-end)
                 (malformed "Truncated ASF Metadata record header"))
               (let* ((rec-start offset)
                      (hdr (read-octets source offset 12))
                      (name-len (u16le hdr 4))
                      (type (u16le hdr 6))
                      (val-len (u32le hdr 8))
                      (name-start (+ offset 12))
                      (val-start (+ name-start name-len))
                      (val-end (+ val-start val-len)))
                 (when (> val-end obj-end)
                   (malformed "Truncated ASF Metadata record body"))
                 (let* ((name (utf-16le-text (read-octets source name-start name-len) 0 name-len))
                        (pic-p (and (string= name "WM/Picture") (= type 1)))
                        (mapped (asf-key name))
                        (text-p (and mapped (= type 0)))
                        (num-p (and mapped (member type '(2 3 4 5)) (<= 1 val-len 8)))
                        (key (cond (pic-p :picture)
                                   ((or text-p num-p) mapped)
                                   (t nil)))
                        (value (cond
                                 (pic-p (read-asf-picture (read-octets source val-start val-len)
                                                          0 val-len val-start))
                                 (text-p (utf-16le-text (read-octets source val-start val-len) 0 val-len))
                                 (num-p (decode-asf-le-uint (read-octets source val-start val-len)))
                                 (t nil))))
                   (push (make-asf-attr-record :start rec-start :end val-end :key key :value value)
                         records)
                   (setf offset val-end))))
      (unless (= offset obj-end)
        (malformed "Trailing bytes in ASF Metadata Object"))
      (make-asf-attr-object :kind kind :start obj-start :end obj-end :records (nreverse records)))))

;;; Property-wide satisfaction check across all ASF metadata objects

(defun asf-metadata-object-key-values (meta-obj key)
  "Returns (values present-p raw-value-list) for KEY inside META-OBJ."
  (etypecase meta-obj
    (asf-cd-object
     (let ((slot (asf-content-description-slot key)))
       (if slot
           (let ((val (aref (asf-cd-object-values meta-obj) slot)))
             (if val
                 (values t (list val))
                 (values nil nil)))
           (values nil nil))))
    (asf-attr-object
     (let ((matches (loop for rec in (asf-attr-object-records meta-obj)
                          when (equal (asf-attr-record-key rec) key)
                            collect (asf-attr-record-value rec))))
       (if matches
           (values t matches)
           (values nil nil))))))

(defun asf-key-satisfied-p (meta-objects key values)
  "Whether KEY is already satisfied across EVERY metadata object in META-OBJECTS."
  (let ((found-any nil))
    (dolist (obj meta-objects)
      (multiple-value-bind (present-p obj-values) (asf-metadata-object-key-values obj key)
        (when present-p
          (setf found-any t)
          (when (or (null values) (not (equal obj-values values)))
            (return-from asf-key-satisfied-p nil)))))
    (if (null values)
        (not found-any)
        found-any)))

(defun asf-pictures-satisfied-p (source meta-objects desired-pictures)
  "Whether WM/Picture records across META-OBJECTS already match DESIRED-PICTURES cleanly."
  (let ((found nil)
        (clean-p t))
    (dolist (obj meta-objects)
      (when (typep obj 'asf-attr-object)
        (dolist (rec (asf-attr-object-records obj))
          (when (eq (asf-attr-record-key rec) :picture)
            (let ((pic (asf-attr-record-value rec)))
              (if pic
                  (push pic found)
                  (setf clean-p nil)))))))
    (and clean-p (pictures-match-p source (nreverse found) desired-pictures))))

;;; Object encoders returning lists of segments (octets or source-range)

(defun asf-object-header-bytes (guid total-size)
  (let ((hdr (make-array 24 :element-type '(unsigned-byte 8))))
    (replace hdr guid :start1 0)
    (store-u64le hdr 16 total-size)
    hdr))

(defun wrap-asf-object-segments (guid body-segments)
  (let ((total (+ 24 (update-segments-length body-segments))))
    (cons (asf-object-header-bytes guid total) body-segments)))

(defun asf-ecd-item-bytes (name-bytes value-bytes &optional (type 0))
  (let ((hdr1 (make-array 2 :element-type '(unsigned-byte 8)))
        (hdr2 (make-array 4 :element-type '(unsigned-byte 8))))
    (store-u16le hdr1 0 (length name-bytes))
    (store-u16le hdr2 0 type)
    (store-u16le hdr2 2 (length value-bytes))
    (concatenate-octets (list hdr1 name-bytes hdr2 value-bytes))))

(defun asf-mlo-item-bytes (name-bytes value-bytes &optional (type 0))
  (let ((hdr (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; lang=0, stream=0, name-len, type, data-len
    (store-u16le hdr 4 (length name-bytes))
    (store-u16le hdr 6 type)
    (store-u32le hdr 8 (length value-bytes))
    (concatenate-octets (list hdr name-bytes value-bytes))))

(defun build-asf-cd-segments (cd-obj cd-targets primary-p)
  "Build segments for a Content Description Object, or NIL if all 5 fields are empty.
CD-OBJ may be NIL when creating a brand-new Content Description Object."
  (let ((len-bytes (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0))
        (body-segments nil)
        (nonempty nil))
    (loop for i below 5
          for key = (car (rassoc i +asf-content-description-slots+))
          do (multiple-value-bind (encoded targeted-p)
                 (and key (gethash key cd-targets))
               (cond
                 ((and targeted-p primary-p encoded)
                  (setf nonempty t)
                  (store-u16le len-bytes (* 2 i) (length encoded))
                  (push encoded body-segments))
                 (targeted-p
                  ;; Deleted or cleared on secondary CD object
                  (store-u16le len-bytes (* 2 i) 0))
                 (cd-obj
                  (let* ((range (aref (asf-cd-object-ranges cd-obj) i))
                         (len (- (cdr range) (car range))))
                    (store-u16le len-bytes (* 2 i) len)
                    (when (plusp len)
                      (setf nonempty t)
                      (push (source-range (car range) (cdr range)) body-segments))))
                 (t
                  (store-u16le len-bytes (* 2 i) 0)))))
    (when nonempty
      (wrap-asf-object-segments +asf-content-description+
                                (cons len-bytes (nreverse body-segments))))))

(defun build-asf-attr-object-segments (attr-obj all-changed-keys owner-targets primary-p kind)
  "Build segments for an ECD, Metadata, or Metadata Library object, or NIL if 0 records remain.
ATTR-OBJ may be NIL when creating a new ECD or Metadata Library object."
  (let ((guid (ecase kind
                (:ecd +asf-extended-content-description+)
                (:metadata +asf-metadata+)
                (:metadata-library +asf-metadata-library+)))
        (emitted (make-hash-table :test 'equal))
        (record-segments nil)
        (record-count 0))
    (flet ((emit-target (key spec)
             (unless (gethash key emitted)
               (setf (gethash key emitted) t)
               (let ((name-bytes (getf spec :name-bytes))
                     (type (or (getf spec :type) 0)))
                 (dolist (val-bytes (getf spec :values))
                   (push (if (eq kind :ecd)
                             (asf-ecd-item-bytes name-bytes val-bytes type)
                             (asf-mlo-item-bytes name-bytes val-bytes type))
                         record-segments)
                   (incf record-count))))))
      (when attr-obj
        (dolist (rec (asf-attr-object-records attr-obj))
          (let ((key (asf-attr-record-key rec)))
            (cond
              ((not (and key (gethash key all-changed-keys)))
               (push (source-range (asf-attr-record-start rec) (asf-attr-record-end rec))
                     record-segments)
               (incf record-count))
              ((and primary-p owner-targets (assoc key owner-targets :test #'equal))
               (emit-target key (cdr (assoc key owner-targets :test #'equal))))))))
      (when (and primary-p owner-targets)
        (dolist (pair owner-targets)
          (emit-target (car pair) (cdr pair))))
      (when (> record-count #xffff)
        (unsupported-update "ASF metadata object exceeds 65535-record limit"))
      (when (plusp record-count)
        (let ((count-bytes (make-array 2 :element-type '(unsigned-byte 8))))
          (store-u16le count-bytes 0 record-count)
          (wrap-asf-object-segments guid (cons count-bytes (nreverse record-segments))))))))
