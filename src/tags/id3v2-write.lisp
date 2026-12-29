(in-package #:tagsmith)

(defun synchronise-id3v2 (bytes)
  (let ((out (make-array (+ (length bytes) (count #xff bytes))
                         :element-type '(unsigned-byte 8)))
        (at 0))
    (loop for byte across bytes
          do (setf (aref out at) byte)
             (incf at)
             (when (= byte #xff)
               (setf (aref out at) 0)
               (incf at)))
    out))

(defun id3v2-frame-bytes (version id content)
  (let ((header (make-array (if (= version 2) 6 10)
                            :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace header (map 'octets #'char-code id))
    (case version
      (2 (when (> (length content) #xffffff)
           (if (<= (length content) #xfffffff)
               (id3v2-version-unsupported "ID3v2.2 frame exceeds its size limit")
               (unsupported-update "ID3v2.2 frame exceeds its size limit")))
         (store-u24be header 3 (length content)))
      (3 (when (> (length content) #xffffffff)
           (unsupported-update "ID3v2.3 frame exceeds its size limit"))
         (store-u32be header 4 (length content)))
      (4 (when (> (length content) #xfffffff)
           (unsupported-update "ID3v2.4 frame exceeds its size limit"))
         (store-synchsafe header 4 (length content))))
    (concatenate 'octets header content)))

(defun check-id3v2-utf16-texts (version texts &optional key)
  (when (< version 4)
    (dolist (text texts)
      (loop with offset = 0
            while (< offset (length text))
            do (multiple-value-bind (code next) (string-scalar text offset)
                 (when (and code (unicode-noncharacter-p code))
                   (id3v2-version-unsupported
                    "Unicode noncharacters cannot round-trip through the existing UTF-16 reader"
                    key))
                 (setf offset next))))))

(defun id3v2-text-frame (version id texts &optional key)
  (check-id3v2-utf16-texts version texts key)
  (let* ((encoding (if (= version 4) 3 1))
         (encode (if (= encoding 3) #'encode-utf-8 #'encode-utf-16le))
         (separator (make-array (if (= encoding 3) 1 2)
                                :element-type '(unsigned-byte 8) :initial-element 0))
         (parts (loop for value in texts append (list (funcall encode value) separator))))
    (id3v2-frame-bytes version id (apply #'concatenate 'octets (vector encoding) parts))))

(defun id3v2-ascii-language (language)
  (if (and (stringp language) (= (length language) 3)
           (every (lambda (character) (or (char<= #\a character #\z) (char<= #\A character #\Z)))
                  language))
      language
      "XXX"))

(defun id3v2-latin1-p (text)
  (every (lambda (character) (< (char-code character) 256)) text))

(defun id3v2-described-language-frame (version id value &key (language "XXX") (description "") key)
  (check-id3v2-utf16-texts version (list description value) key)
  (let* ((encoding (if (= version 4) 3 1))
         (encode (if (= encoding 3) #'encode-utf-8 #'encode-utf-16le))
         (separator (make-array (if (= encoding 3) 1 2)
                                :element-type '(unsigned-byte 8) :initial-element 0))
         (lang (map 'octets #'char-code (id3v2-ascii-language language))))
    (id3v2-frame-bytes
     version id
     (concatenate-octets (list (vector encoding) lang (funcall encode description) separator
                               (funcall encode value))))))

(defun id3v2-comment-frame (version value &key (language "XXX") (description "") key)
  (id3v2-described-language-frame version (if (= version 2) "COM" "COMM") value
                                  :language language :description description :key key))

(defun id3v2-lyrics-frame (version value &key (language "XXX") (description "") key)
  (id3v2-described-language-frame version (if (= version 2) "ULT" "USLT") value
                                  :language language :description description :key key))

(defun id3v2-url-frame (version id value key)
  (unless (id3v2-latin1-p value)
    (unsupported-update "ID3v2 URL values must be ISO-8859-1" key))
  (id3v2-frame-bytes version id (map 'octets #'char-code value)))

(defun id3v2-wxxx-frame (version value key)
  (unless (id3v2-latin1-p value)
    (unsupported-update "ID3v2 URL values must be ISO-8859-1" key))
  (id3v2-frame-bytes version (if (= version 2) "WXX" "WXXX")
                     (concatenate 'octets #(0 0) (map 'octets #'char-code value))))

(defun id3v22-picture-format (mime)
  (cond ((string= mime "image/jpeg") "JPG")
        ((string= mime "image/png") "PNG")
        ((string= mime "image/gif") "GIF")
        ((string= mime "image/bmp") "BMP")
        (t (id3v2-version-unsupported
            "ID3v2.2 PIC frames only support JPEG, PNG, GIF, and BMP images"
            "PICTURE"))))

(defun id3v2-picture-frame (version picture)
  "Encode PICTURE as an ID3v2 APIC (v2.3/v2.4) or PIC (v2.2) frame."
  (let* ((mime (picture-mime-type picture))
         (desc (or (picture-description picture) ""))
         (type (picture-type picture))
         (data (picture-data picture)))
    (check-id3v2-utf16-texts version (list desc) "PICTURE")
    (let* ((latin1-p (id3v2-latin1-p desc))
           (encoding (cond (latin1-p 0) ((= version 4) 3) (t 1)))
           (desc-bytes (case encoding
                         (0 (map 'octets #'char-code desc))
                         (3 (encode-utf-8 desc))
                         (t (encode-utf-16le desc))))
           (terminator (if (= encoding 1) #(0 0) #(0)))
           (mime-part (if (= version 2)
                          (map 'octets #'char-code (id3v22-picture-format mime))
                          (concatenate 'octets (map 'octets #'char-code mime) #(0))))
           (content (concatenate-octets
                     (list (vector encoding) mime-part (vector type) desc-bytes terminator data))))
      (id3v2-frame-bytes version (if (= version 2) "PIC" "APIC") content))))

(defun writable-id3v2-body (raw version flags)
  "The body of a tag from RAW, the octets after its header, as ID3V2-BODY has it, and without the frames that can't be carried
over if *DROP-UNUSABLE-ID3V2-FRAMES* says so. With them the tag is refused."
  (let ((body (id3v2-body raw version flags)))
    (if *drop-unusable-id3v2-frames*
        (without-unusable-id3v2-frames body version flags)
        body)))

(defun id3v2-tag-pictures (source offset)
  "Return (values pictures raw-picture-count) for the ID3v2 tag at OFFSET in SOURCE."
  (let* ((header (read-octets source offset 10))
         (version (aref header 3))
         (flags (aref header 5))
         (raw (read-octets source (+ offset 10) (synchsafe-u32 header 6)))
         (body (writable-id3v2-body raw version flags))
         (frames (id3v2-frames body version flags nil))
         (pictures nil)
         (raw-count 0))
    (dolist (frame frames)
      (when (string= (id3v2-frame-id frame) "APIC")
        (incf raw-count)
        (let ((pic (frame-picture frame version)))
          (when pic (push pic pictures)))))
    (values (nreverse pictures) raw-count)))

(defun id3v2-tag-pictures-match-p (source offset desired)
  (multiple-value-bind (existing raw-count) (id3v2-tag-pictures source offset)
    (and (= raw-count (length existing))
         (pictures-match-p source existing desired))))

(defun id3v2-property-frame (version key values &key (comment-language "XXX"))
  (unless (and (writable-tag-value-p key) (string= key (described-key key)))
    (unsupported-update "Key cannot round-trip in an ID3v2 description" key))
  (when (and (string= key "COMMENT") (= (length values) 1))
    (return-from id3v2-property-frame
      (id3v2-comment-frame version (first values) :language comment-language :key key)))
  (let* ((standard (loop for id being the hash-keys of +id3v2-frame-keys+ using (hash-value property)
                         when (and (string= property key) (char= (char id 0) #\T)
                                   (not (member key '("DATE" "ORIGINALDATE" "GENRE") :test #'string=)))
                           return id))
         (id (if (= version 2)
                 (or (and standard
                          (loop for old being the hash-keys of +id3v22-frame-ids+ using (hash-value new)
                                when (string= new standard) return old))
                     "TXX")
                 (or standard "TXXX"))))
    (id3v2-text-frame version id
                     (if (member id '("TXX" "TXXX") :test #'string=) (cons key values) values)
                     key)))

(defparameter +id3v2-ordinary-text-frames+
  '(("TITLE" . "TIT2") ("ARTIST" . "TPE1") ("ALBUM" . "TALB") ("ALBUMARTIST" . "TPE2")
    ("TRACKNUMBER" . "TRCK") ("DISCNUMBER" . "TPOS") ("GENRE" . "TCON")
    ("BPM" . "TBPM") ("COMPOSER" . "TCOM") ("COPYRIGHT" . "TCOP")
    ("PLAYLISTDELAY" . "TDLY") ("ENCODEDBY" . "TENC") ("LYRICIST" . "TEXT")
    ("FILETYPE" . "TFLT") ("WORK" . "TIT1") ("SUBTITLE" . "TIT3")
    ("INITIALKEY" . "TKEY") ("LANGUAGE" . "TLAN") ("LENGTH" . "TLEN")
    ("MEDIA" . "TMED") ("ORIGINALALBUM" . "TOAL") ("ORIGINALFILENAME" . "TOFN")
    ("ORIGINALLYRICIST" . "TOLY") ("ORIGINALARTIST" . "TOPE") ("OWNER" . "TOWN")
    ("CONDUCTOR" . "TPE3") ("REMIXER" . "TPE4") ("LABEL" . "TPUB")
    ("RADIOSTATION" . "TRSN") ("RADIOSTATIONOWNER" . "TRSO")
    ("ALBUMSORT" . "TSOA") ("COMPOSERSORT" . "TSOC") ("ARTISTSORT" . "TSOP")
    ("TITLESORT" . "TSOT") ("ALBUMARTISTSORT" . "TSO2") ("ISRC" . "TSRC")
    ("ENCODING" . "TSSE") ("COMPILATION" . "TCMP")
    ("GROUPING" . "GRP1") ("MOVEMENTNAME" . "MVNM") ("MOVEMENTNUMBER" . "MVIN")))

(defparameter +id3v24-only-text-frames+
  '(("ENCODINGTIME" . "TDEN") ("RELEASEDATE" . "TDRL") ("TAGGINGDATE" . "TDTG")
    ("MOOD" . "TMOO") ("PRODUCEDNOTICE" . "TPRO") ("DISCSUBTITLE" . "TSST")))

(defparameter +id3v2-url-frames+
  '(("ARTISTWEBPAGE" . "WOAR") ("COPYRIGHTURL" . "WCOP") ("FILEWEBPAGE" . "WOAF")
    ("AUDIOSOURCEWEBPAGE" . "WOAS") ("RADIOSTATIONWEBPAGE" . "WORS")
    ("PAYMENTWEBPAGE" . "WPAY") ("PUBLISHERWEBPAGE" . "WPUB")))

(defun id3v2-ordinary-frame-id (version id &optional key)
  (if (= version 2)
      (or (loop for old being the hash-keys of +id3v22-frame-ids+ using (hash-value new)
                when (and (string= new id) (not (member old +id3v22-apple-frame-ids+ :test #'string=)))
                  return old)
          (id3v2-version-unsupported "No qualified ID3v2.2 frame mapping" key))
      id))

(defun id3v2-involved-role (key)
  (car (rassoc key +involved-people-keys+ :test #'string=)))

(defun id3v2-performer-role (key)
  (when (id3v2-prefix-p "PERFORMER:" key)
    (subseq key 10)))

(defun id3v2-described-suffix (prefix key)
  (when (id3v2-prefix-p prefix key)
    (subseq key (length prefix))))

(defun check-id3v2-roundtrip-suffix (suffix key kind)
  (unless (and (plusp (length suffix))
               (writable-tag-value-p suffix)
               (string= suffix (string-upcase suffix)))
    (unsupported-update (format nil "ID3v2 ~A suffix cannot round-trip" kind) key)))

(defparameter +id3v2-musicbrainz-descriptions+
  '(("MUSICBRAINZ_ARTISTID" . "MusicBrainz Artist Id")
    ("MUSICBRAINZ_ALBUMID" . "MusicBrainz Album Id")
    ("MUSICBRAINZ_ALBUMARTISTID" . "MusicBrainz Album Artist Id")
    ("MUSICBRAINZ_RELEASEGROUPID" . "MusicBrainz Release Group Id")
    ("MUSICBRAINZ_RELEASETRACKID" . "MusicBrainz Release Track Id")
    ("MUSICBRAINZ_WORKID" . "MusicBrainz Work Id")
    ("MUSICBRAINZ COMPOSER ID" . "MusicBrainz Composer Id")
    ("MUSICBRAINZ DISC ID" . "MusicBrainz Disc Id")
    ("MUSICBRAINZ ORIGINAL ALBUM ID" . "MusicBrainz Original Album Id")
    ("MUSICBRAINZ ORIGINAL ARTIST ID" . "MusicBrainz Original Artist Id")
    ("MUSICBRAINZ TRM ID" . "MusicBrainz TRM Id")
    ("RELEASECOUNTRY" . "MusicBrainz Album Release Country")
    ("RELEASESTATUS" . "MusicBrainz Album Status")
    ("RELEASETYPE" . "MusicBrainz Album Type")
    ("ACOUSTID_ID" . "Acoustid Id")
    ("ACOUSTID_FINGERPRINT" . "Acoustid Fingerprint")
    ("MUSICIP_PUID" . "MusicIP PUID")))

(defun id3v2-prefix-p (prefix string)
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun id3v2-dedicated-property-p (key)
  (or (string= key "URL")
      (string= key "COMMENT")
      (string= key "LYRICS")
      (string= key "MUSICBRAINZ_TRACKID")
      (id3v2-prefix-p "COMMENT:" key)
      (id3v2-prefix-p "LYRICS:" key)
      (id3v2-prefix-p "PERFORMER:" key)
      (rassoc key +involved-people-keys+ :test #'string=)
      (loop for property being the hash-values of +id3v2-frame-keys+
            thereis (string= property key))))

(defun id3v2-musicbrainz-ufid (version key values)
  (unless (and (= (length values) 1) (<= (length (first values)) 64)
               (every (lambda (character) (< (char-code character) 128)) (first values)))
    (unsupported-update "MusicBrainz UFID requires one ASCII identifier of at most 64 bytes" key))
  (id3v2-frame-bytes version (id3v2-ordinary-frame-id version "UFID")
                     (concatenate 'octets (map 'octets #'char-code +id3v2-musicbrainz-owner+)
                                  #(0) (map 'octets #'char-code (first values)))))

(defun id3v2-date-text-p (text version)
  (let ((length (length text)))
    (and (member length (if (< version 4) '(4 10) '(4 7 10 13 16 19)))
         (loop for index below length
               for character = (char text index)
               for separator = (cdr (assoc index '((4 . #\-) (7 . #\-) (10 . #\T) (13 . #\:) (16 . #\:))))
               always (if separator (char= character separator) (char<= #\0 character #\9)))
         (loop for (end low high) in '((7 1 12) (10 1 31) (13 0 23) (16 0 59) (19 0 59))
               always (or (< length end) (<= low (parse-integer text :start (- end 2) :end end) high))))))

(defun id3v2-day-month (date)
  (when (>= (length date) 10)
    (concatenate 'string (subseq date 8 10) (subseq date 5 7))))

(defun id3v2-ordinary-property-frames (version key values
                                       &key (comment-language "XXX") (description nil))
  (cond
    ;; WOAR (ARTISTWEBPAGE) supports multiple frames across v2.2, v2.3, and v2.4
    ((string= key "ARTISTWEBPAGE")
     (let ((id (id3v2-ordinary-frame-id version "WOAR" key)))
       (mapcar (lambda (value) (id3v2-url-frame version id value key)) values)))
    ;; Other standard W*** URL frames: single Latin-1 URL
    ((assoc key +id3v2-url-frames+ :test #'equal)
     (when (rest values)
       (unsupported-update "This ID3v2 URL frame holds a single URL value" key))
     (unless (id3v2-latin1-p (first values))
       (unsupported-update "ID3v2 URL values must be ISO-8859-1" key))
     (let ((id (id3v2-ordinary-frame-id version (cdr (assoc key +id3v2-url-frames+ :test #'equal)) key)))
       (list (id3v2-url-frame version id (first values) key))))
    ;; WXXX (URL): single Latin-1 URL
    ((string= key "URL")
     (when (rest values)
       (unsupported-update "ID3v2 WXXX holds a single URL value" key))
     (list (id3v2-wxxx-frame version (first values) key)))
    ;; COMM (COMMENT and COMMENT:*)
    ((or (string= key "COMMENT") (id3v2-prefix-p "COMMENT:" key))
     (when (rest values)
       (unsupported-update "ID3v2 COMM holds a single comment value" key))
     (let ((suffix (id3v2-described-suffix "COMMENT:" key)))
       (when suffix (check-id3v2-roundtrip-suffix suffix key "comment description"))
       (list (id3v2-comment-frame version (first values)
                                  :language comment-language
                                  :description (or description suffix "")
                                  :key key))))
    ;; USLT (LYRICS and LYRICS:*)
    ((or (string= key "LYRICS") (id3v2-prefix-p "LYRICS:" key))
     (when (rest values)
       (unsupported-update "ID3v2 USLT holds a single lyrics value" key))
     (let ((suffix (id3v2-described-suffix "LYRICS:" key)))
       (when suffix (check-id3v2-roundtrip-suffix suffix key "lyrics description"))
       (list (id3v2-lyrics-frame version (first values)
                                 :language comment-language
                                 :description (or description suffix "")
                                 :key key))))
    ;; UFID (MUSICBRAINZ_TRACKID): single ASCII identifier <= 64 bytes in all versions
    ((string= key "MUSICBRAINZ_TRACKID")
     (list (id3v2-musicbrainz-ufid version key values)))
    ;; DATE
    ((string= key "DATE")
     (unless (every (lambda (value) (id3v2-date-text-p value 4)) values)
       (unsupported-update "Date cannot round-trip in this ID3v2 version" key))
     (when (and (< version 4) (rest values))
       (id3v2-version-unsupported
        "This ID3v2 version has no qualified representation for these ordered values" key))
     (unless (every (lambda (value) (id3v2-date-text-p value version)) values)
       (id3v2-version-unsupported "Date cannot round-trip in this ID3v2 version" key))
     (if (= version 4)
         (list (id3v2-text-frame version "TDRC" values key))
         (let ((value (first values)))
           (cons (id3v2-text-frame version (id3v2-ordinary-frame-id version "TYER" key)
                                   (list (subseq value 0 4)) key)
                 (let ((day-month (id3v2-day-month value)))
                   (when day-month
                     (list (id3v2-text-frame version (id3v2-ordinary-frame-id version "TDAT" key)
                                             (list day-month) key))))))))
    ;; ORIGINALDATE
    ((string= key "ORIGINALDATE")
     (if (= version 4)
         (progn
           (unless (every (lambda (value) (id3v2-date-text-p value 4)) values)
             (unsupported-update "Original date cannot round-trip in ID3v2.4" key))
           (list (id3v2-text-frame version "TDOR" values key)))
         (progn
           (unless (every (lambda (value) (id3v2-date-text-p value 4)) values)
             (unsupported-update "ID3v2.2/v2.3 TORY requires a 4-digit year" key))
           (when (rest values)
             (id3v2-version-unsupported
              "This ID3v2 version has no qualified representation for these ordered values" key))
           (let ((value (first values)))
             (unless (and (= (length value) 4) (every #'digit-char-p value))
               (id3v2-version-unsupported "ID3v2.2/v2.3 TORY requires a 4-digit year" key))
             (list (id3v2-text-frame version (id3v2-ordinary-frame-id version "TORY" key)
                                     (list value) key))))))
    ;; ID3v2.4-only text frames
    ((assoc key +id3v24-only-text-frames+ :test #'equal)
     (let ((id (cdr (assoc key +id3v24-only-text-frames+ :test #'equal))))
       (when (member id '("TDEN" "TDRL" "TDTG") :test #'string=)
         (unless (every (lambda (value) (id3v2-date-text-p value 4)) values)
           (unsupported-update "Timestamp cannot round-trip in ID3v2.4" key)))
       (unless (= version 4)
         (id3v2-version-unsupported "This ID3v2 frame requires ID3v2.4" key))
       (list (id3v2-text-frame version id values key))))
    ;; Standard ordinary text frames
    ((assoc key +id3v2-ordinary-text-frames+ :test #'equal)
     (let ((id (cdr (assoc key +id3v2-ordinary-text-frames+ :test #'equal))))
       (when (and (string= key "GENRE")
                  (some (lambda (value) (not (equal value (genre-text value)))) values))
         (unsupported-update "Genre would be interpreted as an ID3v2 genre reference" key))
       (when (and (< version 4) (rest values))
         (id3v2-version-unsupported
          "This ID3v2 version has no qualified representation for these ordered values" key))
       (list (id3v2-text-frame version (id3v2-ordinary-frame-id version id key) values key))))
    ;; MusicBrainz/AcoustID/MusicIP TXXX descriptions
    ((assoc key +id3v2-musicbrainz-descriptions+ :test #'equal)
     (when (and (< version 4) (rest values))
       (id3v2-version-unsupported
        "This ID3v2 version has no qualified representation for these ordered values" key))
     (list (id3v2-text-frame version (id3v2-ordinary-frame-id version "TXXX" key)
                             (cons (cdr (assoc key +id3v2-musicbrainz-descriptions+ :test #'equal)) values)
                             key)))
    ((id3v2-dedicated-property-p key)
     (unsupported-update "No qualified ordinary ID3v2 frame for this key" key))
    ((not (and (writable-tag-value-p key) (string= key (described-key key))))
     (unsupported-update "Key cannot round-trip in an ID3v2 description" key))
    (t
     (when (and (< version 4) (rest values))
       (id3v2-version-unsupported
        "This ID3v2 version has no qualified representation for these ordered values" key))
     (list (id3v2-text-frame version (id3v2-ordinary-frame-id version "TXXX" key) (cons key values) key)))))

(defun build-ordinary-id3v2-frames (version entries &key described-langs described-descs
                                                      tipl-pairs tmcl-pairs tmcl-roles)
  (let ((frames '())
        (out-tipl (copy-list tipl-pairs))
        (out-tmcl (copy-list tmcl-pairs)))
    (dolist (entry entries)
      (let* ((key (car entry))
             (values (cdr entry))
             (involved-role (and values (id3v2-involved-role key)))
             (performer-role (and values (id3v2-performer-role key))))
        (cond
          ((null values))
          (involved-role
           (dolist (value values)
             (setf out-tipl (append out-tipl (list involved-role value)))))
          (performer-role
           (check-id3v2-roundtrip-suffix performer-role key "performer role")
           (unless (= version 4)
             (id3v2-version-unsupported "ID3v2 TMCL requires ID3v2.4" key))
           (let* ((existing (and tmcl-roles (gethash key tmcl-roles)))
                  (out-role (if (and existing (null (rest existing)))
                                (first existing)
                                performer-role)))
             (dolist (value values)
               (setf out-tmcl (append out-tmcl (list out-role value))))))
          (t
           (let* ((langs (and described-langs (gethash key described-langs)))
                  (lang (if (and langs (null (rest langs))) (first langs) "XXX"))
                  (descs (and described-descs (gethash key described-descs)))
                  (desc (when (and descs (null (rest descs))) (first descs))))
             (dolist (fr (id3v2-ordinary-property-frames version key values
                                                         :comment-language lang
                                                         :description desc))
               (push fr frames)))))))
    (when out-tipl
      (push (id3v2-text-frame version (case version (2 "IPL") (3 "IPLS") (t "TIPL")) out-tipl) frames))
    (when out-tmcl
      (push (id3v2-text-frame version "TMCL" out-tmcl) frames))
    (nreverse frames)))

(defun id3v2-extended-header-size (body version flags)
  (if (or (< version 3) (not (logbitp 6 flags)))
      0
      (progn
        (unless (>= (length body) 4) (malformed "Short ID3v2 extended header"))
        (let ((size (if (= version 3) (+ 4 (u32be body 0)) (synchsafe-u32 body 0))))
          (unless (<= (if (= version 3) 10 6) size (length body))
            (malformed "Invalid ID3v2 extended header size"))
          (case version
            (3
             (unless (and (zerop (logand (u16be body 4) #x7fff))
                          (= size (if (logbitp 7 (aref body 4)) 14 10)))
               (malformed "Invalid ID3v2.3 extended flags or CRC size")))
            (4
             (unless (and (not (logtest (u32be body 0) #x80808080))
                          (= (aref body 4) 1) (zerop (logand (aref body 5) #x8f)))
               (malformed "Invalid ID3v2.4 extended flags"))
             (let ((at 6))
               (loop for bit from 6 downto 4
                     when (logbitp bit (aref body 5))
                       do (let ((length (case bit (6 0) (5 5) (4 1))))
                            (unless (and (< at size) (= (aref body at) length)
                                         (<= (+ at 1 length) size))
                              (malformed "Invalid ID3v2.4 extended field"))
                            (when (and (= bit 5)
                                       (or (> (aref body (1+ at)) 15)
                                           (loop for index from (1+ at) below (+ at 6)
                                                 thereis (logbitp 7 (aref body index)))))
                              (malformed "Invalid ID3v2.4 CRC"))
                            (incf at (1+ length))))
               (unless (= at size) (malformed "Unexpected ID3v2.4 extended header bytes")))))
          size))))

;;; What an older, longer tag has left behind the frames of the one written over it

(defun whole-id3v2-frames-end (body start version)
  "Where the frames that begin at START of BODY end, if there are some, all whole and without flags, and only zeros after them."
  (let ((at start) (size (length body)))
    (loop while (and (< at size) (plusp (aref body at)))
          do (unless (and (<= (+ at 10) size) (frame-id-p body at 4) (zerop (aref body (+ at 8))) (zerop (aref body (+ at 9))))
               (return-from whole-id3v2-frames-end nil))
             (let ((frame-size (if (= version 3) (u32be body (+ at 4)) (id3v24-frame-size body at size))))
               (setf at (+ at 10 frame-size))
               (when (or (zerop frame-size) (> at size)) (return-from whole-id3v2-frames-end nil))))
    (and (> at start) (loop for i from at below size always (zerop (aref body i))) at)))

(defun overwritten-id3v2-frames-p (body start at version)
  "Whether what is in BODY from AT on, where its frames from START end with a zero, is the rest of an older tag and says nothing
that they don't: the end of one frame, and then whole ones, each a program's private one (PRIV) or a text that is among the
tag's own too. Anything else may be worth keeping: frames after a gap, a picture, or the sound itself, if the tag's size is wrong."
  (let ((rest (position-if #'plusp body :start at)))
    (when (and rest (>= version 3))
      (let* ((first (loop for first from (1+ rest) to (min (+ rest +longest-cut-id3v2-frame+) (1- (length body)))
                          when (and (plusp (aref body first)) (whole-id3v2-frames-end body first version)) return first))
             (own (id3v2-frames (subseq body start at) version 0 nil)))
        (and first
             (not (whole-id3v2-frames-end body rest version))
             (loop for frame in (id3v2-frames (subseq body first (whole-id3v2-frames-end body first version)) version 0 nil)
                   for id = (id3v2-frame-id frame)
                   always (or (string= id "PRIV")
                              (and (char= (char id 0) #\T)
                                   (find-if (lambda (other)
                                              (and (string= id (id3v2-frame-id other)) (equal (frame-texts frame) (frame-texts other))))
                                            own)
                                   t))))))))

(defun check-id3v2-padding (body start at version)
  "Refuses the tag unless there is nothing in BODY from AT on, where its frames from START end with a zero."
  (unless (or (every #'zerop (subseq body at))
              (and *drop-overwritten-id3v2-frames* (overwritten-id3v2-frames-p body start at version)))
    (malformed "Nonzero bytes after ID3v2 padding")))

(defun check-ordinary-id3v2-layout (source end &optional (offset 0))
  (let* ((header (read-octets source offset +id3v2-header-size+))
         (version (aref header 3))
         (flags (aref header 5))
         (size (synchsafe-u32 header 6))
         (footer-p (and (= version 4) (logbitp 4 flags)))
         (body-end (+ offset +id3v2-header-size+ size)))
    (unless (member version '(2 3 4)) (unsupported-update "ID3v2 tag version is not qualified for writes"))
    (unless (zerop (logand flags (case version (2 #x3f) (3 #x1f) (t #x0f))))
      (malformed "Reserved ID3v2 tag flags are set"))
    (unless (= end (+ body-end (if footer-p +id3v2-header-size+ 0)))
      (malformed "ID3v2 tag boundary does not match its header"))
    (when (and (= version 2) (logbitp 6 flags))
      (unsupported-update "ID3v2.2 whole-tag compression is not yet qualified"))
    (when footer-p
      (let ((footer (read-octets source body-end +id3v2-header-size+)))
        (unless (and (octets-equal-p footer 0 "3DI")
                     (equalp (subseq footer 3) (subseq header 3)))
          (malformed "ID3v2.4 footer does not match the header"))))
    (let* ((raw (read-octets source (+ offset +id3v2-header-size+) size))
           (body (writable-id3v2-body raw version flags))
           (size (length body))
           (extended (id3v2-extended-header-size body version flags))
           (header-length (if (= version 2) 6 10))
           (id-length (if (= version 2) 3 4)))
      (loop with at = extended
            while (< at size)
            do (when (zerop (aref body at))
                 (when footer-p (malformed "Padding before an ID3v2.4 footer"))
                 (check-id3v2-padding body extended at version)
                 (return))
               (unless (and (<= (+ at header-length) size) (frame-id-p body at id-length))
                 (malformed "Malformed ID3v2 frame header"))
               (let* ((status (if (= version 2) 0 (aref body (+ at 8))))
                      (format-flags (if (= version 2) 0 (aref body (+ at 9))))
                      (frame-size (case version (2 (u24be body (+ at 3))) (3 (u32be body (+ at 4)))
                                        (t (id3v24-frame-size body at size))))
                      (next (+ at header-length frame-size)))
                 (unless (and (zerop (logand status (if (= version 3) #x1f #x8f)))
                              (zerop (logand format-flags (if (= version 3) #x1f #xb0))))
                   (malformed "Reserved ID3v2 frame flags are set"))
                 (when (> next size) (malformed "Truncated ID3v2 frame"))
                 (when (logtest format-flags (if (= version 3) #x40 #x04))
                   (unsupported-update "Encrypted ID3v2 frames are not qualified for writes"))
                 (decode-id3v2-frame (latin-1-text body at (+ at id-length)) body version
                                    format-flags (+ at header-length) next nil)
                 (when (> (+ at header-length (if (< version 4) (if (logbitp 5 format-flags) 1 0)
                                       (+ (if (logbitp 6 format-flags) 1 0)
                                          (if (logbitp 0 format-flags) 4 0)))) next)
                   (malformed "Truncated ID3v2 frame format data"))
                 (setf at next))))
    version))

(defun id3v2-frame-with-content (bytes version content)
  (let* ((flags (if (= version 2) 0 (aref bytes 9)))
         (compressed (and (>= version 3) (logbitp (if (= version 3) 7 3) flags)))
         (unsync (and (= version 4) (logbitp 1 flags)))
         (old (if unsync (unsynchronise bytes 10 (length bytes)) (subseq bytes (if (= version 2) 6 10))))
         (data (if compressed (deflate-zlib content) content))
         (size (length content)))
    (setf data
          (case version
            (3 (concatenate-octets
                (list (if compressed (let ((field (make-array 4 :element-type '(unsigned-byte 8))))
                                       (store-u32be field 0 size)) #())
                      (if (logbitp 5 flags) (subseq old (if compressed 4 0) (if compressed 5 1)) #())
                      data)))
            (4 (concatenate-octets
                (list (if (logbitp 6 flags) (subseq old 0 1) #())
                      (if (logbitp 0 flags) (let ((field (make-array 4 :element-type '(unsigned-byte 8))))
                                             (store-synchsafe field 0 size)) #())
                      data)))
            (t data)))
    (when unsync (setf data (synchronise-id3v2 data)))
    (let ((frame (id3v2-frame-bytes version (latin-1-text bytes 0 (if (= version 2) 3 4)) data)))
      (when (>= version 3)
        (setf (aref frame 8) (aref bytes 8) (aref frame 9) flags))
      frame)))

(defun relocate-id3v2-frame-offsets (bytes version old-start old-end delta
                                    &key (tag-end old-start) (tag-end-delta delta)
                                      (map-position (lambda (position) (+ position delta))))
  (labels ((after-id (data at)
             (let ((zero (position 0 data :start at)))
               (unless zero (malformed "Unterminated ID3v2 chapter identifier"))
               (1+ zero)))
           (relocate (data at &optional unknown-p)
             (let ((old (u32be data at)))
               (unless (and unknown-p (= old #xffffffff))
                 (unless (<= old-start old old-end)
                   (malformed "ID3v2 seek offset is outside the preserved data"))
                 (unless (<= 0 (+ old delta) (if unknown-p #xfffffffe #xffffffff))
                   (unsupported-update "Relocated ID3v2 seek offset exceeds its field"))
                 (store-u32be data at (+ old delta)))))
           (relocate-next-tag (data at)
             (let* ((old-target (+ tag-end (u32be data at)))
                    (new-target (and (<= old-target old-end) (funcall map-position old-target)))
                    (distance (and new-target (- new-target (+ tag-end tag-end-delta)))))
               (unless (and distance (<= 0 distance #xffffffff))
                 (malformed "ID3v2 next-tag offset does not identify a preserved position"))
               (store-u32be data at distance)))
           (walk (bytes)
             (let ((header-length (if (= version 2) 6 10))
                   (id-length (if (= version 2) 3 4))
                   (at 0) (parts nil))
               (loop while (< at (length bytes))
                     do (when (zerop (aref bytes at))
                          (unless (loop for index from at below (length bytes) always (zerop (aref bytes index)))
                            (malformed "Nonzero bytes after ID3v2 padding"))
                          (push (subseq bytes at) parts)
                          (return))
                        (unless (and (<= (+ at header-length) (length bytes)) (frame-id-p bytes at id-length))
                          (malformed "Malformed embedded ID3v2 frame"))
                        (let* ((raw-id (latin-1-text bytes at (+ at id-length)))
                               (id (if (= version 2) (gethash raw-id +id3v22-frame-ids+ raw-id) raw-id))
                               (size (case version (2 (u24be bytes (+ at 3))) (3 (u32be bytes (+ at 4)))
                                           (t (id3v24-frame-size bytes at (length bytes)))))
                               (end (+ at header-length size))
                               (flags (if (= version 2) 0 (aref bytes (+ at 9)))))
                          (unless (<= end (length bytes)) (malformed "Truncated embedded ID3v2 frame"))
                          (unless (and (or (= version 2)
                                           (zerop (logand (aref bytes (+ at 8)) (if (= version 3) #x1f #x8f))))
                                       (zerop (logand flags (if (= version 3) #x1f #xb0))))
                            (malformed "Reserved embedded ID3v2 frame flags are set"))
                          (when (and (>= version 3) (logbitp (if (= version 3) 6 2) flags))
                            (unsupported-update "Encrypted embedded ID3v2 frames are not qualified"))
                          (let* ((frame (decode-id3v2-frame id bytes version flags (+ at header-length) end nil))
                                 (raw (subseq bytes at end)))
                            (if (member id '("SEEK" "RBUF" "ASPI" "CHAP" "CTOC") :test #'equal)
                                (let* ((data (subseq (id3v2-frame-octets frame) (id3v2-frame-start frame)
                                                     (id3v2-frame-end frame)))
                                       (before (copy-seq data))
                                       (size (length data))
                                       (nested nil))
                                  (cond
                                    ((string= id "SEEK")
                                     (unless (= size 4) (malformed "Malformed ID3v2 seek frame"))
                                     (relocate-next-tag data 0))
                                    ((string= id "RBUF")
                                     (unless (member size '(4 8)) (malformed "Malformed ID3v2 recommended buffer frame"))
                                     (when (= size 8) (relocate-next-tag data 4)))
                                    ((string= id "ASPI")
                                     (unless (and (>= size 11) (member (aref data 10) '(8 16))
                                                  (= size (+ 11 (* (u16be data 8) (/ (aref data 10) 8)))))
                                       (malformed "Malformed ID3v2 audio seek point index"))
                                     (when (> (+ (u32be data 0) (u32be data 4)) old-end)
                                       (malformed "ID3v2 indexed data extends beyond the source"))
                                     (relocate data 0))
                                    ((string= id "CHAP")
                                     (let ((fields (after-id data 0)))
                                       (unless (<= (+ fields 16) size) (malformed "Truncated ID3v2 chapter"))
                                       (relocate data (+ fields 8) t)
                                       (relocate data (+ fields 12) t)
                                       (setf nested (+ fields 16))))
                                    ((string= id "CTOC")
                                     (let ((fields (after-id data 0)))
                                       (unless (<= (+ fields 2) size) (malformed "Truncated ID3v2 table of contents"))
                                       (unless (zerop (logand (aref data fields) #xfc))
                                         (malformed "Reserved ID3v2 table of contents flags are set"))
                                       (setf nested (+ fields 2))
                                       (dotimes (index (aref data (1+ fields)))
                                         (setf nested (after-id data nested))))))
                                  (when nested
                                    (setf data (concatenate 'octets (subseq data 0 nested) (walk (subseq data nested)))))
                                  (push (if (equalp data before) raw (id3v2-frame-with-content raw version data)) parts))
                                (push raw parts)))
                          (setf at end)))
               (concatenate-octets (nreverse parts)))))
    (walk bytes)))

(defun relocate-ordinary-id3v2-offsets (tag old-start old-end delta &rest options)
  (when (zerop (length tag)) (return-from relocate-ordinary-id3v2-offsets tag))
  (let* ((header (subseq tag 0 10))
         (version (aref header 3))
         (flags (aref header 5))
         (raw (subseq tag 10 (+ 10 (synchsafe-u32 header 6))))
         (body (writable-id3v2-body raw version flags))
         (extended (id3v2-extended-header-size body version flags))
         (before (subseq body extended))
         (after (apply #'relocate-id3v2-frame-offsets before version old-start old-end delta options)))
    (if (equalp before after) tag (finish-id3v2-tag header (subseq body 0 extended) after))))

(defun id3v2-tag-with-body (header body &optional footer-p)
  (when (> (length body) #xfffffff)
    (unsupported-update "ID3v2 tag exceeds its size limit"))
  (store-synchsafe header 6 (length body))
  (let ((footer (when footer-p (copy-seq header))))
    (when footer (replace footer #(51 68 73)))
    (concatenate 'octets header body (or footer #()))))

(defun new-ordinary-id3v24-tag (changes &optional pictures)
  (let ((header (make-array +id3v2-header-size+ :element-type '(unsigned-byte 8)
                            :initial-contents '(73 68 51 4 0 0 0 0 0 0))))
    (id3v2-tag-with-body
     header
     (concatenate-octets
      (append (build-ordinary-id3v2-frames 4 changes)
              (mapcar (lambda (pic) (id3v2-picture-frame 4 pic)) pictures))))))

(defun id3v2-property-keys (frame)
  (let* ((id (id3v2-frame-id frame))
         (standard (gethash id +id3v2-frame-keys+)))
    (cond
      (standard (list standard))
      ((member id '("TDAT" "TIME") :test #'equal) (list "DATE"))
      ((string= id "TXXX")
       (let ((description (frame-described-text frame)))
         (when description (list (described-key description)))))
      ((string= id "WXXX") (list "URL"))
      ((member id '("COMM" "USLT") :test #'equal)
       (let ((description (frame-described-text frame :language t))
             (base (if (string= id "COMM") "COMMENT" "LYRICS")))
         (when description
           (list (if (zerop (length description)) base
                     (concatenate 'string base ":" (string-upcase description)))))))
      ((string= id "UFID")
       (when (string= (frame-owner-data frame) +id3v2-musicbrainz-owner+)
         (list "MUSICBRAINZ_TRACKID")))
      ((member id '("TIPL" "TMCL") :test #'equal)
       (loop for texts on (frame-texts frame) by #'cddr
             for role = (first texts)
             for key = (if (string= id "TMCL")
                           (concatenate 'string "PERFORMER:" (string-upcase role))
                           (cdr (assoc (string-upcase role) +involved-people-keys+ :test #'equal)))
             when key collect key)))))

(defun id3v2-raw-property-keys (body version flags)
  (let* ((start (if (and (>= version 3) (logbitp 6 flags))
                    (progn
                      (unless (>= (length body) 4) (malformed "Short ID3v2 extended header"))
                      (if (= version 3) (+ 4 (u32be body 0)) (synchsafe-u32 body 0)))
                    0))
         (at start)
         (header-length (if (= version 2) 6 10))
         (id-length (if (= version 2) 3 4))
         (keys nil))
    (when (> at (length body)) (malformed "Truncated ID3v2 extended header"))
    (loop while (< at (length body))
          do (when (zerop (aref body at))
               (check-id3v2-padding body start at version)
               (return))
             (unless (and (<= (+ at header-length) (length body)) (frame-id-p body at id-length))
               (malformed "Malformed ID3v2 frame header"))
             (let* ((raw-id (latin-1-text body at (+ at id-length)))
                    (id (if (= version 2) (gethash raw-id +id3v22-frame-ids+ raw-id) raw-id))
                    (key (or (gethash id +id3v2-frame-keys+)
                             (and (member id '("TDAT" "TIME") :test #'equal) "DATE")))
                    (size (case version
                            (2 (u24be body (+ at 3)))
                            (3 (u32be body (+ at 4)))
                            (t (id3v24-frame-size body at (length body)))))
                    (end (+ at header-length size)))
               (when (> end (length body)) (malformed "Truncated ID3v2 frame"))
               (decode-id3v2-frame id body version
                                  (if (= version 2) 0 (aref body (+ at 9)))
                                  (+ at header-length) end nil)
               (when key (push key keys))
               (when (and (>= version 3)
                          (member id '("TXXX" "COMM" "USLT" "TIPL" "IPLS" "TMCL" "UFID") :test #'equal)
                          (logtest (aref body (+ at 9)) (if (= version 3) #x40 #x04)))
                 (unsupported-update "Cannot identify properties in encrypted described ID3 frames"))
               (setf at end)))
    keys))

(defun stale-id3v2-date-component-p (frame date)
  (let ((id (id3v2-frame-id frame)))
    (cond
      ((string= id "TYER")
       (not (and (>= (length date) 4)
                 (equal (frame-texts frame) (list (subseq date 0 4))))))
      ((string= id "TDAT")
       (let ((day-month (id3v2-day-month date)))
         (not (and day-month (equal (frame-texts frame) (list day-month))))))
      ((string= id "TIME") t))))

(defun id3v2-chain-ranges (source start end)
  "The (start . end) of each ID3v2 tag from START to END, which the last must reach."
  (loop with offset = start
        while (< offset end)
        collect (let ((next (nth-value 2 (read-id3v2 source offset))))
                  (unless (and next (<= next end))
                    (malformed "Invalid ID3v2 tag boundary"))
                  (prog1 (cons offset next) (setf offset next)))))

(defun leading-id3v2-ranges (source end)
  "The (start . end) of each ID3v2 tag from the start of SOURCE to END, which the last must reach."
  (id3v2-chain-ranges source 0 end))

(defun id3v2-tag-version (source offset)
  "Read the ID3v2 major version byte from the tag header at OFFSET in SOURCE."
  (aref (read-octets source offset 4) 3))

(defun id3v2-v24-frame-bytes (id payload &key (status 0) group compressed raw-compressed)
  "Encode an ID3v2.4 frame with ID, decoded PAYLOAD, optional v2.4 STATUS byte, GROUP byte,
and COMPRESSED flag (reusing RAW-COMPRESSED zlib bytes when PAYLOAD was not modified)."
  (let* ((format-flags (logior (if group #x40 0) (if compressed #x09 0)))
         (body-parts nil))
    (when group
      (push (vector group) body-parts))
    (if compressed
        (progn
          (when (> (length payload) #xfffffff)
            (unsupported-update "Decompressed ID3v2 frame exceeds ID3v2.4 size limit"))
          (let ((dli (make-array 4 :element-type '(unsigned-byte 8))))
            (store-synchsafe dli 0 (length payload))
            (push dli body-parts))
          (push (or raw-compressed (deflate-zlib payload)) body-parts))
        (push payload body-parts))
    (let ((frame (id3v2-frame-bytes 4 id (concatenate-octets (nreverse body-parts)))))
      (setf (aref frame 8) status
            (aref frame 9) format-flags)
      frame)))

(defun upgrade-id3v2-extended-header (ext version)
  "Convert an ID3v2.2/v2.3 extended header EXT to ID3v2.4. Returns (values new-ext has-ext-p)."
  (cond
    ((or (< version 3) (zerop (length ext)))
     (values #() nil))
    ((= version 3)
     (unless (>= (length ext) 10)
       (malformed "Short ID3v2.3 extended header"))
     (if (logbitp 7 (aref ext 4))
         (values (make-array 12 :element-type '(unsigned-byte 8)
                                :initial-contents '(0 0 0 12 1 #x20 5 0 0 0 0 0))
                 t)
         (values #() nil)))
    (t (values ext t))))

(defun upgrade-id3v2-pic-payload (payload)
  "Convert an ID3v2.2 PIC frame payload to an ID3v2.4 APIC frame payload."
  (when (< (length payload) 5)
    (malformed "Truncated ID3v2.2 PIC frame"))
  (let ((encoding (aref payload 0)))
    (unless (id3v2-encoding encoding)
      (unsupported-update "Unsupported ID3v2.2 PIC text encoding" "PICTURE"))
    (let* ((fmt (string-upcase (latin-1-text payload 1 4)))
           (mime (cond ((string= fmt "JPG") "image/jpeg")
                       ((string= fmt "PNG") "image/png")
                       ((string= fmt "GIF") "image/gif")
                       ((string= fmt "BMP") "image/bmp")
                       ((string= fmt "-->") "-->")
                       (t (unsupported-update
                           (format nil "ID3v2.2 PIC image format ~S cannot be upgraded to ID3v2.4" fmt)
                           "PICTURE")))))
      (concatenate-octets (list (vector encoding)
                                (map 'octets #'char-code mime)
                                #(0)
                                (subseq payload 4))))))

(defparameter +id3v22-obsolete-frames+ '("EQU" "RVA" "LNK" "TRD" "TSI"))
(defparameter +id3v23-obsolete-frames+ '("EQUA" "RVAD" "TRDA" "TSIZ"))

(defun id3v2-upgrade-target-id (raw-id source-version)
  "Map a raw v2.2 (3-char) or v2.3 (4-char) frame ID to its v2.4 ID, or :DROP for obsolete
non-upgradable frames when *DROP-OBSOLETE-ID3V2-FRAMES* is true, and for unknown v2.2 ones when
*DROP-UNUSABLE-ID3V2-FRAMES* is; refuses incompatible frames."
  (ecase source-version
    (2
     (cond
       ((string= raw-id "CRM")
        (unsupported-update "Encrypted ID3v2.2 CRM frame cannot be upgraded to ID3v2.4"))
       ((member raw-id +id3v22-obsolete-frames+ :test #'string=)
        (if *drop-obsolete-id3v2-frames*
            :drop
            (unsupported-update (format nil "ID3v2.2 frame ~A cannot be upgraded losslessly to ID3v2.4" raw-id))))
       (t
        (or (gethash raw-id +id3v22-frame-ids+)
            (and *drop-unusable-id3v2-frames* :drop)
            (unsupported-update (format nil "Unknown ID3v2.2 frame ~A cannot be upgraded to ID3v2.4" raw-id))))))
    (3
     (cond
       ((member raw-id +id3v23-obsolete-frames+ :test #'string=)
        (if *drop-obsolete-id3v2-frames*
            :drop
            (unsupported-update (format nil "ID3v2.3 frame ~A cannot be upgraded losslessly to ID3v2.4" raw-id))))
       ((string= raw-id "IPLS") "TIPL")
       (t raw-id)))))

(defstruct id3v2-parsed-upgrade-frame
  target-id status group compressed-p payload raw-compressed frame)

(defun parse-id3v2-frame-for-upgrade (bytes source-version)
  (let* ((id-length (if (= source-version 2) 3 4))
         (header-length (if (= source-version 2) 6 10))
         (raw-id (latin-1-text bytes 0 id-length))
         (status (if (= source-version 2) 0 (aref bytes 8)))
         (format-flags (if (= source-version 2) 0 (aref bytes 9))))
    (when (= source-version 3)
      (unless (and (zerop (logand status #x1f))
                   (zerop (logand format-flags #x1f)))
        (malformed "Reserved ID3v2 frame flags are set"))
      (when (logbitp 6 format-flags)
        (unsupported-update "Encrypted ID3v2 frames cannot be upgraded to ID3v2.4")))
    (let ((target-id (id3v2-upgrade-target-id raw-id source-version)))
      (when (eq target-id :drop)
        (return-from parse-id3v2-frame-for-upgrade nil))
      (let* ((compressed-p (and (= source-version 3) (logbitp 7 format-flags)))
             (group-p (and (= source-version 3) (logbitp 5 format-flags)))
             (prefix (+ header-length (if compressed-p 4 0)))
             (group (when group-p
                      (when (>= prefix (length bytes))
                        (malformed "Truncated ID3v2 frame format data"))
                      (aref bytes prefix)))
             (raw-compressed (when compressed-p
                               (let ((data-start (+ prefix (if group-p 1 0))))
                                 (when (> data-start (length bytes))
                                   (malformed "Truncated ID3v2 frame format data"))
                                 (subseq bytes data-start))))
             (frame (decode-id3v2-frame target-id bytes source-version format-flags
                                        header-length (length bytes) nil))
             (payload (subseq (id3v2-frame-octets frame)
                              (id3v2-frame-start frame)
                              (id3v2-frame-end frame))))
        (make-id3v2-parsed-upgrade-frame
         :target-id target-id
         :status (if (= source-version 3) (ash status -1) 0)
         :group group
         :compressed-p compressed-p
         :payload payload
         :raw-compressed raw-compressed
         :frame frame)))))

(defun upgrade-id3v2-chap-payload (payload source-version)
  (let ((id-end (position 0 payload)))
    (unless (and id-end (<= (+ id-end 17) (length payload)))
      (malformed "Truncated ID3v2 chapter"))
    (let ((sub-start (+ id-end 17)))
      (if (< sub-start (length payload))
          (concatenate 'octets
                       (subseq payload 0 sub-start)
                       (upgrade-id3v2-subframes (subseq payload sub-start) source-version))
          payload))))

(defun upgrade-id3v2-ctoc-payload (payload source-version)
  (let ((id-end (position 0 payload)))
    (unless (and id-end (<= (+ id-end 3) (length payload)))
      (malformed "Truncated ID3v2 table of contents"))
    (unless (zerop (logand (aref payload (1+ id-end)) #xfc))
      (malformed "Reserved ID3v2 table of contents flags are set"))
    (let ((count (aref payload (+ id-end 2)))
          (off (+ id-end 3)))
      (dotimes (i count)
        (let ((nul (and (< off (length payload)) (position 0 payload :start off))))
          (unless nul (malformed "Unterminated ID3v2 chapter identifier"))
          (setf off (1+ nul))))
      (if (< off (length payload))
          (concatenate 'octets
                       (subseq payload 0 off)
                       (upgrade-id3v2-subframes (subseq payload off) source-version))
          payload))))

(defun upgrade-id3v2-subframes (bytes source-version)
  (let ((header-length (if (= source-version 2) 6 10))
        (id-length (if (= source-version 2) 3 4))
        (at 0)
        (raw-frames nil)
        (padding nil))
    (loop while (< at (length bytes))
          do (when (zerop (aref bytes at))
               (unless (loop for i from at below (length bytes) always (zerop (aref bytes i)))
                 (malformed "Nonzero bytes after ID3v2 padding"))
               (setf padding (subseq bytes at))
               (return))
             (unless (and (<= (+ at header-length) (length bytes))
                          (frame-id-p bytes at id-length))
               (malformed "Malformed embedded ID3v2 frame"))
             (let* ((size (if (= source-version 2)
                              (u24be bytes (+ at 3))
                              (u32be bytes (+ at 4))))
                    (end (+ at header-length size)))
               (when (> end (length bytes))
                 (malformed "Truncated embedded ID3v2 frame"))
               (push (subseq bytes at end) raw-frames)
               (setf at end)))
    (let ((upgraded (upgrade-id3v2-frame-list-to-v24 (nreverse raw-frames) source-version)))
      (concatenate-octets (if padding (append upgraded (list padding)) upgraded)))))

(defun upgrade-id3v2-legacy-date-frame (tyer-entry tdat-entry time-entry)
  "Combine parsed TYER, optional TDAT, and optional TIME upgrade entries into one v2.4 TDRC frame."
  (let* ((entries (remove nil (list tyer-entry tdat-entry time-entry)))
         (status (id3v2-parsed-upgrade-frame-status tyer-entry))
         (group (id3v2-parsed-upgrade-frame-group tyer-entry)))
    (dolist (e (rest entries))
      (unless (and (= (id3v2-parsed-upgrade-frame-status e) status)
                   (eql (id3v2-parsed-upgrade-frame-group e) group))
        (unsupported-update
         "Legacy date frames with conflicting flags or group IDs cannot be merged into TDRC"
         "DATE")))
    (flet ((single-text (entry label)
             (let ((texts (frame-texts (id3v2-parsed-upgrade-frame-frame entry))))
               (unless (and texts (null (rest texts)) (plusp (length (first texts))))
                 (unsupported-update
                  (format nil "Invalid ID3v2 ~A date cannot be upgraded to TDRC" label)
                  "DATE"))
               (first texts))))
      (let* ((year (single-text tyer-entry "TYER"))
             (tdrc
               (cond
                 ((null tdat-entry)
                  (unless (id3v2-date-text-p year 4)
                    (unsupported-update "Invalid ID3v2 TYER date cannot be upgraded to TDRC" "DATE"))
                  year)
                 (t
                  (let ((day-month (single-text tdat-entry "TDAT")))
                    (unless (and (= (length year) 4) (every #'digit-char-p year)
                                 (= (length day-month) 4) (every #'digit-char-p day-month))
                      (unsupported-update "Invalid ID3v2 TYER/TDAT date cannot be upgraded to TDRC" "DATE"))
                    (let ((base (format nil "~A-~A-~A"
                                        year (subseq day-month 2 4) (subseq day-month 0 2))))
                      (unless (id3v2-date-text-p base 4)
                        (unsupported-update "Invalid ID3v2 TYER/TDAT date cannot be upgraded to TDRC" "DATE"))
                      (if time-entry
                          (let ((hhmm (single-text time-entry "TIME")))
                            (unless (and (= (length hhmm) 4) (every #'digit-char-p hhmm))
                              (unsupported-update "Invalid ID3v2 TIME cannot be upgraded to TDRC" "DATE"))
                            (let ((full (format nil "~AT~A:~A"
                                                base (subseq hhmm 0 2) (subseq hhmm 2 4))))
                              (unless (id3v2-date-text-p full 4)
                                (unsupported-update "Invalid ID3v2 TIME cannot be upgraded to TDRC" "DATE"))
                              full))
                          base)))))))
        (id3v2-v24-frame-bytes "TDRC"
                               (concatenate 'octets #(3) (encode-utf-8 tdrc) #(0))
                               :status status
                               :group group)))))

(defun date-in-text (text)
  "The first date in TEXT that ID3v2.4 can hold, as long as it is right, or NIL: 1993 of \"1993 [1994]\" and of \"1993-13\"."
  (flet ((digit-at-p (index) (and (< -1 index (length text)) (char<= #\0 (char text index) #\9))))
    (loop for start from 0 to (- (length text) 4)
          when (and (find (char text start) "12") (not (digit-at-p (1- start))))
            do (loop for length in '(19 16 13 10 7 4)
                     for end = (+ start length)
                     when (and (<= end (length text))
                               (or (= length 4) (not (digit-at-p end)))
                               (id3v2-date-text-p (subseq text start end) 4))
                       do (return-from date-in-text (subseq text start end))))))

(defun best-effort-date (texts-of new-id old-id &optional day-id time-id)
  "One date out of an older tag's frames, or NIL if none of them says one. TEXTS-OF answers the texts of the frames of an id,
the last first, as the last counts in READ-ID3V2-TAGS. OLD-ID is what tags of these versions have nearly always; it wins over
NEW-ID, ID3v2.4's own frame that programs have put beside it, unless that one only says the same date more exactly. DAY-ID
(DDMM) and TIME-ID (HHMM) go with a year of OLD-ID, as far as they are right. A date that ID3v2.4 can hold but that is
none, as 0000, stays when there is no other: an upgrade that isn't asked for best effort keeps it too."
  (flet ((date (id) (some #'date-in-text (funcall texts-of id)))
         (with-digits (date id format)
           ;; DATE with the two pairs of digits that a frame ID has, or DATE alone
           (or (loop for text in (funcall texts-of id)
                     for longer = (when (and (= (length text) 4) (every #'digit-char-p text))
                                    (format nil format date (subseq text 0 2) (subseq text 2)))
                     when (and longer (id3v2-date-text-p longer 4)) return longer)
               date)))
    (let ((old (date old-id)) (new (date new-id)))
      (when (and old day-id (= (length old) 4)) (setf old (with-digits old day-id "~A-~*~A-~2:*~A")))
      (when (and old time-id (= (length old) 10)) (setf old (with-digits old time-id "~AT~A:~A")))
      (if (and old new (> (length new) (length old)) (string= old new :end2 (length old)))
          new
          (or old new
              (find-if (lambda (text) (id3v2-date-text-p text 4)) (append (funcall texts-of old-id) (funcall texts-of new-id))))))))

(defun make-dates-one-each (parsed)
  "PARSED, the frames of an older tag parsed for an upgrade, with one right frame of ID3v2.4 for the date and one for the
original date, each in place of the first frame about it; none if there is no telling."
  (dolist (ids '(("TDRC" "TYER" "TDAT" "TIME") ("TDOR" "TORY")) parsed)
    (flet ((of-id (id)
             (remove id parsed :key #'id3v2-parsed-upgrade-frame-target-id :test-not #'string=)))
      (let ((first (find-if (lambda (entry) (member (id3v2-parsed-upgrade-frame-target-id entry) ids :test #'string=)) parsed)))
        (when first
          (let ((date (apply #'best-effort-date
                             (lambda (id) (loop for entry in (reverse (of-id id))
                                                append (frame-texts (id3v2-parsed-upgrade-frame-frame entry))))
                             ids)))
            (setf parsed
                  (loop for entry in parsed
                        if (not (member (id3v2-parsed-upgrade-frame-target-id entry) ids :test #'string=)) collect entry
                          else if (and date (eq entry first))
                                 collect (make-id3v2-parsed-upgrade-frame
                                          :target-id (first ids)
                                          :status (id3v2-parsed-upgrade-frame-status entry)
                                          :group (id3v2-parsed-upgrade-frame-group entry)
                                          :payload (concatenate 'octets #(3) (encode-utf-8 date) #(0)))))))))))

(defun parse-id3v2-frames-for-upgrade (raw-frames source-version)
  (let ((parsed (remove nil (mapcar (lambda (raw) (parse-id3v2-frame-for-upgrade raw source-version)) raw-frames))))
    (if *best-effort-dates* (make-dates-one-each parsed) parsed)))

(defun upgrade-id3v2-frame-list-to-v24 (raw-frames source-version)
  "Upgrade RAW-FRAMES (a list of complete raw frame byte vectors from SOURCE-VERSION 2 or 3)
to a list of ID3v2.4 frame byte vectors, preserving untouched frames and order."
  (let ((parsed (parse-id3v2-frames-for-upgrade raw-frames source-version))
        (tyer-list nil) (tdat-list nil) (time-list nil) (tdrc-list nil)
        (tory-list nil) (tdor-list nil))
    (dolist (p parsed)
      (let ((id (id3v2-parsed-upgrade-frame-target-id p)))
        (cond ((string= id "TYER") (push p tyer-list))
              ((string= id "TDAT") (push p tdat-list))
              ((string= id "TIME") (push p time-list))
              ((string= id "TDRC") (push p tdrc-list))
              ((string= id "TORY") (push p tory-list))
              ((string= id "TDOR") (push p tdor-list)))))
    (let ((merged-tdrc nil))
      (when (or tyer-list tdat-list time-list)
        (when tdrc-list
          (unsupported-update "Conflicting legacy date frames and TDRC cannot be upgraded losslessly" "DATE"))
        (unless tyer-list
          (unsupported-update "Orphan ID3v2 TDAT/TIME frame without TYER cannot be upgraded to TDRC" "DATE"))
        (when (or (rest tyer-list) (rest tdat-list) (rest time-list))
          (unsupported-update "Duplicate legacy date frames cannot be upgraded losslessly to TDRC" "DATE"))
        (when (and time-list (null tdat-list))
          (unsupported-update "ID3v2 TIME frame without TDAT cannot be upgraded to TDRC" "DATE"))
        (setf merged-tdrc (upgrade-id3v2-legacy-date-frame
                           (first tyer-list) (first tdat-list) (first time-list))))
      (when tory-list
        (when tdor-list
          (unsupported-update "Conflicting TORY and TDOR frames cannot be upgraded losslessly" "ORIGINALDATE"))
        (when (rest tory-list)
          (unsupported-update "Duplicate TORY frames cannot be upgraded losslessly to TDOR" "ORIGINALDATE")))
      (let ((out nil))
        (dolist (p parsed)
          (let* ((id (id3v2-parsed-upgrade-frame-target-id p))
                 (status (id3v2-parsed-upgrade-frame-status p))
                 (group (id3v2-parsed-upgrade-frame-group p))
                 (compressed-p (id3v2-parsed-upgrade-frame-compressed-p p))
                 (payload (id3v2-parsed-upgrade-frame-payload p))
                 (raw-compressed (id3v2-parsed-upgrade-frame-raw-compressed p)))
            (cond
              ((string= id "TYER")
               (push merged-tdrc out))
              ((or (string= id "TDAT") (string= id "TIME"))
               nil)
              ((string= id "TORY")
               (unless (and (plusp (length payload)) (id3v2-encoding (aref payload 0)))
                 (unsupported-update "Unsupported ID3v2 TORY text encoding" "ORIGINALDATE"))
               (push (id3v2-v24-frame-bytes "TDOR" payload
                                            :status status :group group
                                            :compressed compressed-p
                                            :raw-compressed raw-compressed)
                     out))
              ((and (= source-version 2) (string= id "APIC"))
               (push (id3v2-v24-frame-bytes "APIC" (upgrade-id3v2-pic-payload payload)
                                            :status status :group group)
                     out))
              ((string= id "CHAP")
               (let* ((new-payload (upgrade-id3v2-chap-payload payload source-version))
                      (modified-p (not (equalp new-payload payload))))
                 (push (id3v2-v24-frame-bytes "CHAP" new-payload
                                              :status status :group group
                                              :compressed compressed-p
                                              :raw-compressed (unless modified-p raw-compressed))
                       out)))
              ((string= id "CTOC")
               (let* ((new-payload (upgrade-id3v2-ctoc-payload payload source-version))
                      (modified-p (not (equalp new-payload payload))))
                 (push (id3v2-v24-frame-bytes "CTOC" new-payload
                                              :status status :group group
                                              :compressed compressed-p
                                              :raw-compressed (unless modified-p raw-compressed))
                       out)))
              (t
               (push (id3v2-v24-frame-bytes id payload
                                            :status status :group group
                                            :compressed compressed-p
                                            :raw-compressed raw-compressed)
                     out)))))
        (nreverse out)))))

(defun check-no-id3v2-concrete-offsets (tag)
  "Refuse if upgraded ID3v2.4 TAG contains concrete byte offsets (SEEK, 8-byte RBUF, ASPI,
or CHAP with start/end byte offsets other than #xFFFFFFFF)."
  (when (zerop (length tag)) (return-from check-no-id3v2-concrete-offsets nil))
  (let* ((header (subseq tag 0 10))
         (version (aref header 3))
         (flags (aref header 5))
         (body (subseq tag 10 (+ 10 (synchsafe-u32 header 6))))
         (extended (id3v2-extended-header-size body version flags)))
    (labels ((walk (bytes)
               (let ((at 0))
                 (loop while (< at (length bytes))
                       do (when (zerop (aref bytes at)) (return))
                          (let* ((id (latin-1-text bytes at (+ at 4)))
                                 (size (id3v24-frame-size bytes at (length bytes)))
                                 (end (+ at 10 size))
                                 (fflags (aref bytes (+ at 9))))
                            (when (member id '("SEEK" "RBUF" "ASPI" "CHAP" "CTOC") :test #'string=)
                              (let* ((frame (decode-id3v2-frame id bytes 4 fflags (+ at 10) end nil))
                                     (data (subseq (id3v2-frame-octets frame)
                                                   (id3v2-frame-start frame)
                                                   (id3v2-frame-end frame))))
                                (cond
                                  ((string= id "SEEK")
                                   (unsupported-update "Cannot relocate ID3v2 SEEK offset in this container"))
                                  ((and (string= id "RBUF") (= (length data) 8))
                                   (unsupported-update "Cannot relocate ID3v2 RBUF offset in this container"))
                                  ((string= id "ASPI")
                                   (unsupported-update "Cannot relocate ID3v2 ASPI offset in this container"))
                                  ((string= id "CHAP")
                                   (let ((nul (position 0 data)))
                                     (when (and nul (<= (+ nul 17) (length data)))
                                       (unless (and (= (u32be data (+ nul 9)) #xffffffff)
                                                    (= (u32be data (+ nul 13)) #xffffffff))
                                         (unsupported-update "Cannot relocate ID3v2 CHAP byte offset in this container"))
                                       (when (< (+ nul 17) (length data))
                                         (walk (subseq data (+ nul 17)))))))
                                  ((string= id "CTOC")
                                   (let ((nul (position 0 data)))
                                     (when (and nul (<= (+ nul 3) (length data)))
                                       (let ((count (aref data (+ nul 2)))
                                             (off (+ nul 3)))
                                         (dotimes (i count)
                                           (let ((next (and (< off (length data))
                                                            (position 0 data :start off))))
                                             (unless next (return))
                                             (setf off (1+ next))))
                                         (when (< off (length data))
                                           (walk (subseq data off))))))))))
                            (setf at end))))))
      (walk (subseq body extended)))))

(defun plan-ordinary-id3v2-regions (source regions patch
                                    &key additions pictures pictures-supplied-p upgrade-id3v2)
  "Validate every ID3v2 tag in REGIONS (a list of (start . end) pairs), apply PATCH across all tags,
and place ADDITIONS into the first existing tag or a newly created ID3v2.4 tag. When PICTURES-SUPPLIED-P
is true, place PICTURES in the first existing tag (or a new ID3v2.4 tag) and clear APIC/PIC from others.
When UPGRADE-ID3V2 is true, upgrade any existing ID3v2.2/v2.3 tags to ID3v2.4.
Returns two values: a list parallel to REGIONS where each element is NIL (unchanged) or the new octets
(#() when emptied), and a newly created ID3v2.4 tag (or NIL)."
  (let ((parsed-regions
          (loop for (rstart . rend) in regions
                collect (loop for (start . end) in (id3v2-chain-ranges source rstart rend)
                              for version = (check-ordinary-id3v2-layout source end start)
                              for upgrade-p = (and upgrade-id3v2 (< version 4))
                              collect (multiple-value-bind (changes tags)
                                          (id3v2-patch-changes source start patch :ordinary t)
                                        (list start end changes tags nil nil upgrade-p)))))
        (all-tags nil)
        (created nil))
    (dolist (region parsed-regions)
      (dolist (tag region) (push tag all-tags)))
    (setf all-tags (nreverse all-tags))
    (let ((needed
            (loop for entry in additions
                  for key = (car entry)
                  when (and (cdr entry)
                            (not (some (lambda (tag)
                                         (or (assoc key (fourth tag) :test #'equal)
                                             (assoc key (third tag) :test #'equal)))
                                       all-tags)))
                    collect entry)))
      (when (and pictures-supplied-p all-tags)
        (let* ((first-tag (first all-tags))
               (rest-tags (rest all-tags))
               (first-ok (id3v2-tag-pictures-match-p source (first first-tag) pictures))
               (rest-ok (every (lambda (tag) (id3v2-tag-pictures-match-p source (first tag) nil))
                               rest-tags)))
          (unless (and first-ok rest-ok)
            (unless first-ok
              (setf (fifth first-tag) pictures
                    (sixth first-tag) t))
            (dolist (tag rest-tags)
              (unless (id3v2-tag-pictures-match-p source (first tag) nil)
                (setf (fifth tag) nil
                      (sixth tag) t))))))
      (if all-tags
          (when needed
            (setf (third (first all-tags))
                  (append (third (first all-tags)) needed)))
          (when (or needed (and pictures-supplied-p pictures))
            (setf created (new-ordinary-id3v24-tag needed (when pictures-supplied-p pictures))))))
    (values
     (loop for region in parsed-regions
           collect (when (some (lambda (tag) (or (third tag) (sixth tag) (seventh tag))) region)
                     (concatenate-octets
                      (loop for (start end changes nil tag-pics tag-pics-p upgrade-p) in region
                            collect (if (or changes tag-pics-p upgrade-p)
                                        (edit-id3v2 source start changes
                                                    :ordinary t
                                                    :pictures tag-pics
                                                    :pictures-supplied-p tag-pics-p
                                                    :upgrade-id3v2 upgrade-p)
                                        (read-octets source start (- end start)))))))
     created)))

(defun id3v2-patch-changes (source offset patch &key ordinary)
  (let* ((header (read-octets source offset 10))
         (version (aref header 3))
         (flags (aref header 5))
         (raw (read-octets source (+ offset 10) (synchsafe-u32 header 6)))
         (body (writable-id3v2-body raw version flags))
         (frames (id3v2-frames body version flags nil))
         (keys (append (id3v2-raw-property-keys body version flags)
                       (mapcan #'id3v2-property-keys frames)))
         (candidates (remove-if-not (lambda (entry) (member (car entry) keys :test #'equal)) patch)))
    (unless (<= 2 version 4) (unsupported-update "Unknown ID3v2 tag version"))
    (let* ((tags (read-id3v2-tags frames version))
           (changes (property-patch-changes tags candidates keys))
           (date (and ordinary (assoc "DATE" candidates :test #'equal))))
      (dolist (entry candidates)
        (when (and (cdr entry) (not (member entry changes))
                   (some (lambda (frame)
                           (and (not (member (id3v2-frame-id frame) '("TYER" "TDAT" "TIME") :test #'equal))
                                (member (car entry) (id3v2-property-keys frame) :test #'equal)
                                (not (assoc (car entry) (read-id3v2-tags (list frame) version) :test #'equal))))
                         frames))
          (push entry changes)))
      (when (and (cdr date) (not (member date changes))
                 (some (lambda (frame) (stale-id3v2-date-component-p frame (second date))) frames))
        (push date changes))
      (values changes tags))))

(defun remaining-id3v2-people (frame version changed)
  (let* ((id (id3v2-frame-id frame))
         (texts
           (loop for (role name) on (frame-texts frame) by #'cddr
                 for key = (if (string= id "TMCL")
                               (concatenate 'string "PERFORMER:" (string-upcase role))
                               (cdr (assoc (string-upcase role) +involved-people-keys+ :test #'string=)))
                 unless (and key (nth-value 1 (gethash key changed)))
                   append (list role name))))
    (when texts
      (id3v2-text-frame version (case version (2 "IPL") (3 "IPLS") (t id)) texts))))

(defstruct id3v24-write-facts
  (count 0) (all-unsynchronised-p t) (text-length 0) (has-picture-p nil))

(defun inspect-id3v24-write-frames (bytes)
  (let ((facts (make-id3v24-write-facts)))
    (loop with at = 0
          while (< at (length bytes))
          do (when (zerop (aref bytes at)) (return))
             (let ((size (id3v24-frame-size bytes at (length bytes))))
               (incf (id3v24-write-facts-count facts))
               (unless (logbitp 1 (aref bytes (+ at 9)))
                 (setf (id3v24-write-facts-all-unsynchronised-p facts) nil))
               (cond
                 ((octets-equal-p bytes at "APIC")
                  (setf (id3v24-write-facts-has-picture-p facts) t))
                 ((or (= (aref bytes at) (char-code #\T))
                      (octets-equal-p bytes at "COMM")
                      (octets-equal-p bytes at "USLT"))
                  (let* ((frame (first (id3v2-frames (subseq bytes at (+ at 10 size)) 4 0 nil)))
                         (id (and frame (id3v2-frame-id frame)))
                         (texts (cond
                                  ((and id (char= (char id 0) #\T)) (frame-texts frame))
                                  ((member id '("COMM" "USLT") :test #'equal)
                                   (multiple-value-bind (description values)
                                       (frame-described-text frame :language t)
                                     (when description (cons description values)))))))
                    (when texts
                      (let ((length (loop for text in texts
                                          sum (loop with offset = 0 while (< offset (length text))
                                                    do (setf offset (nth-value 1 (string-scalar text offset)))
                                                    count t))))
                        (setf (id3v24-write-facts-text-length facts)
                              (max length (id3v24-write-facts-text-length facts))))))))
               (incf at (+ 10 size))))
    facts))

(defun relax-id3v24-restrictions (extended frames facts footer-p)
  (when (logbitp 4 (aref extended 5))
    (let ((at 6))
      (loop for bit from 6 downto 5
            when (logbitp bit (aref extended 5))
              do (when (>= at (length extended)) (malformed "Short ID3v2.4 extended field"))
                 (incf at (1+ (aref extended at))))
      (unless (and (< (1+ at) (length extended)) (= (aref extended at) 1))
        (malformed "Invalid ID3v2.4 restriction field"))
      (let* ((restriction (aref extended (1+ at)))
             (total (+ 10 (length extended) (length frames) (if footer-p 10 0)))
             (size-code (loop for code from (ldb (byte 2 6) restriction) downto 0
                              when (and (<= total (aref #(1048576 131072 40960 4096) code))
                                        (<= (id3v24-write-facts-count facts) (aref #(128 64 32 32) code)))
                                return code))
             (text-code (loop for code from (ldb (byte 2 3) restriction) downto 0
                              for limit = (aref #(nil 1024 128 30) code)
                              when (or (null limit) (<= (id3v24-write-facts-text-length facts) limit))
                                return code
                              finally (return 0))))
        (if size-code
            (progn
              (setf (ldb (byte 2 6) (aref extended (1+ at))) size-code
                    (ldb (byte 2 3) (aref extended (1+ at))) text-code)
              (when (id3v24-write-facts-has-picture-p facts)
                (setf (ldb (byte 3 0) (aref extended (1+ at))) 0)))
            (progn
              (setf extended (concatenate-octets (list (subseq extended 0 at) (subseq extended (+ at 2)))))
              (setf (aref extended 5) (logand (aref extended 5) (lognot #x10)))
              (store-synchsafe extended 0 (length extended)))))))
  extended)

(defun edit-id3v2 (source offset changes &key ordinary pictures (pictures-supplied-p nil)
                                           (upgrade-id3v2 nil))
  (let* ((header (read-octets source offset 10))
         (version (aref header 3))
         (flags (aref header 5))
         (raw (read-octets source (+ offset 10) (synchsafe-u32 header 6))))
    (unless (<= 2 version 4)
      (return-from edit-id3v2
        (read-octets source offset (+ 10 (length raw) (if (logbitp 4 flags) 10 0)))))
    (let* ((upgrading-p (and upgrade-id3v2 (< version 4)))
           (target-version (if upgrading-p 4 version))
           (body (writable-id3v2-body raw version flags))
           (extended (if (and (>= version 3) (logbitp 6 flags))
                         (if (= version 3) (+ 4 (u32be body 0)) (synchsafe-u32 body 0))
                         0))
           (at extended)
           (kept '())
           (rebuilt-kept '())
           (described-langs (make-hash-table :test 'equal))
           (described-descs (make-hash-table :test 'equal))
           (tipl-pairs '())
           (tmcl-pairs '())
           (tmcl-roles (make-hash-table :test 'equal))
           (tipl-touched (and ordinary (some (lambda (e) (and (cdr e) (id3v2-involved-role (car e)))) changes)))
           (tmcl-touched (and ordinary (some (lambda (e) (and (cdr e) (id3v2-performer-role (car e)))) changes)))
           (replacement (make-hash-table :test 'equal))
           (changed (make-hash-table :test 'equal))
           (id-length (if (= version 2) 3 4))
           (header-length (if (= version 2) 6 10)))
      (when (> extended (length body)) (malformed "Truncated ID3v2 extended header"))
      (dolist (entry changes) (setf (gethash (car entry) changed) (cdr entry)))
      (loop while (< at (length body))
            do (when (zerop (aref body at))
                 (check-id3v2-padding body extended at version)
                 (return))
               (unless (and (<= (+ at header-length) (length body))
                            (frame-id-p body at id-length))
                 (malformed "Malformed ID3v2 frame header"))
               (let* ((size (case version
                              (2 (u24be body (+ at 3)))
                              (3 (u32be body (+ at 4)))
                              (t (id3v24-frame-size body at (length body)))))
                      (end (+ at header-length size)))
                 (when (> end (length body)) (malformed "Truncated ID3v2 frame"))
                 (let* ((bytes (subseq body at end))
                        (frames (id3v2-frames bytes version 0 nil))
                        (tags (read-id3v2-tags frames version))
                        (id (and frames (id3v2-frame-id (first frames))))
                        (raw-id (latin-1-text bytes 0 id-length))
                        (mapped-id (if (= version 2) (gethash raw-id +id3v22-frame-ids+ raw-id) raw-id))
                        (keys (append (and frames (id3v2-property-keys (first frames)))
                                      (list (gethash mapped-id +id3v2-frame-keys+))))
                        (remove-p (some (lambda (key) (nth-value 1 (gethash key changed))) keys)))
                   (cond
                     ((and pictures-supplied-p (string= mapped-id "APIC"))
                      nil)
                     ((and ordinary (string= id "TIPL") (or remove-p tipl-touched))
                      (loop for (role name) on (frame-texts (first frames)) by #'cddr
                            for k = (cdr (assoc (string-upcase role) +involved-people-keys+ :test #'string=))
                            when (and name (not (and k (nth-value 1 (gethash k changed)))))
                              do (setf tipl-pairs (append tipl-pairs (list role name)))))
                     ((and ordinary (string= id "TMCL") (or remove-p tmcl-touched))
                      (loop for (role name) on (frame-texts (first frames)) by #'cddr
                            for k = (concatenate 'string "PERFORMER:" (string-upcase role))
                            do (if (nth-value 1 (gethash k changed))
                                   (pushnew role (gethash k tmcl-roles) :test #'string=)
                                   (when name
                                     (setf tmcl-pairs (append tmcl-pairs (list role name)))))))
                     ((and remove-p (member id '("TIPL" "TMCL") :test #'string=))
                      (let ((remaining (remaining-id3v2-people (first frames) target-version changed)))
                        (when remaining (push remaining rebuilt-kept))))
                     (remove-p
                      (when (member id '("COMM" "USLT") :test #'equal)
                        (let* ((frame (first frames))
                               (start (id3v2-frame-start frame))
                               (base (if (string= id "COMM") "COMMENT" "LYRICS"))
                               (desc (frame-described-text frame :language t))
                               (k (and desc (if (zerop (length desc))
                                                base
                                                (concatenate 'string base ":" (string-upcase desc))))))
                          (when (and k (nth-value 1 (gethash k changed)))
                            (when (<= (+ start 4) (id3v2-frame-end frame))
                              (let ((lang (latin-1-text (id3v2-frame-octets frame) (1+ start) (+ start 4))))
                                (pushnew (id3v2-ascii-language lang) (gethash k described-langs) :test #'string=)))
                            (when (plusp (length desc))
                              (pushnew desc (gethash k described-descs) :test #'string=)))))
                      (dolist (entry tags)
                        (unless (nth-value 1 (gethash (car entry) changed))
                          (setf (gethash (car entry) replacement) (cdr entry)))))
                     (t (push bytes kept))))
                 (setf at end)))
      (dolist (entry changes) (setf (gethash (car entry) replacement) (cdr entry)))
      (let* ((entries (loop for key being the hash-keys of replacement using (hash-value values)
                            when values collect (cons key values)))
             (comment-langs (gethash "COMMENT" described-langs))
             (comment-language (if (and comment-langs (null (rest comment-langs)))
                                   (first comment-langs) "XXX"))
             (new-frames (append
                          (if ordinary
                              (build-ordinary-id3v2-frames target-version entries
                                                           :described-langs described-langs
                                                           :described-descs described-descs
                                                           :tipl-pairs tipl-pairs
                                                           :tmcl-pairs tmcl-pairs
                                                           :tmcl-roles tmcl-roles)
                              (loop for (key . values) in entries
                                    collect (id3v2-property-frame target-version key values
                                                                  :comment-language comment-language)))
                          (when pictures-supplied-p
                            (mapcar (lambda (pic) (id3v2-picture-frame target-version pic)) pictures))))
             (kept-frames (if upgrading-p
                              (upgrade-id3v2-frame-list-to-v24 (nreverse kept) version)
                              (nreverse kept)))
             (frames (concatenate-octets (append kept-frames (nreverse rebuilt-kept) new-frames)))
             (ext (subseq body 0 extended))
             (out-header (if upgrading-p
                             (let ((h (copy-seq header)))
                               (setf (aref h 3) 4
                                     (aref h 4) 0
                                     (aref h 5) (logand (aref h 5) #x20))
                               h)
                             header))
             (out-ext (if upgrading-p
                          (multiple-value-bind (new-ext has-ext-p)
                              (upgrade-id3v2-extended-header ext version)
                            (when has-ext-p
                              (setf (aref out-header 5) (logior (aref out-header 5) #x40)))
                            new-ext)
                          ext)))
        (when (and ordinary (zerop (length frames))) (return-from edit-id3v2 frames))
        (finish-id3v2-tag out-header out-ext frames)))))

(defun id3v2-frames-end (bytes version)
  (loop with at = 0
        while (< at (length bytes))
        do (when (zerop (aref bytes at)) (return at))
           (incf at (+ (if (= version 2) 6 10)
                       (case version (2 (u24be bytes (+ at 3)))
                             (3 (u32be bytes (+ at 4)))
                             (t (id3v24-frame-size bytes at (length bytes))))))
        finally (return at)))

(defun pad-id3v2-tag (tag minimum)
  (when (>= (length tag) minimum) (return-from pad-id3v2-tag tag))
  (let* ((header (subseq tag 0 10))
         (version (aref header 3))
         (flags (aref header 5))
         (raw (subseq tag 10 (+ 10 (synchsafe-u32 header 6))))
         (body (if (and (< version 4) (logbitp 7 flags)) (unsynchronise raw 0 (length raw)) raw))
         (extended (id3v2-extended-header-size body version flags))
         (ext (subseq body 0 extended))
         (frames (subseq body extended)))
    (when (and (= version 4) (logbitp 4 flags))
      (unsupported-update "A footer-bearing tag cannot contain padding"))
    (loop while (< (length tag) minimum)
          do (setf frames (concatenate 'octets frames
                                      (make-array (- minimum (length tag)) :element-type '(unsigned-byte 8)
                                                  :initial-element 0))
                   tag (finish-id3v2-tag (copy-seq header) (copy-seq ext) frames)))
    tag))

(defun finish-id3v2-tag (header ext frames)
  (let* ((version (aref header 3))
         (flags (aref header 5))
         (extended (length ext))
         (unsync (and (< version 4) (logbitp 7 flags))))
        (when (= version 4)
          (let ((facts (inspect-id3v24-write-frames frames)))
            (unless (and (plusp (id3v24-write-facts-count facts))
                         (id3v24-write-facts-all-unsynchronised-p facts))
              (setf (aref header 5) (logand (aref header 5) (lognot #x80))))
            (when (plusp extended)
              (unless (>= extended 6) (malformed "Short ID3v2.4 extended header"))
              (setf ext (relax-id3v24-restrictions ext frames facts (logbitp 4 flags))))))
        (when (plusp extended)
          (case version
            (3
             (unless (>= extended 10) (malformed "Short ID3v2.3 extended header"))
             (let ((end (id3v2-frames-end frames version)))
               (store-u32be ext 6 (- (length frames) end))
               (when (logbitp 7 (aref ext 4))
                 (unless (>= extended 14) (malformed "Missing ID3v2.3 CRC"))
                 (store-u32be ext 10 (crc32-ieee (subseq frames 0 end))))))
            (4
             (unless (>= extended 6) (malformed "Short ID3v2.4 extended header"))
             (let ((at 6))
               (loop for bit from 6 downto 4
                     when (logbitp bit (aref ext 5))
                       do (when (>= at extended) (malformed "Short ID3v2.4 extended field"))
                          (let ((size (aref ext at)))
                            (when (> (+ at 1 size) extended) (malformed "Short ID3v2.4 extended field"))
                            (when (= bit 5)
                              (unless (= size 5) (malformed "Invalid ID3v2.4 CRC length"))
                              (store-synchsafe ext (1+ at) (crc32-ieee frames) 5))
                            (incf at (1+ size))))))))
        (let* ((body (concatenate 'octets ext frames))
               (body (if unsync (synchronise-id3v2 body) body)))
          (id3v2-tag-with-body header body (and (= version 4) (logbitp 4 flags))))))
