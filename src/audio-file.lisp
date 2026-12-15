;;; What READ-AUDIO-FILE answers: the file's audio properties, its tags as a property map, and where
;;; its pictures are.
(in-package #:tagsmith)

(defstruct (audio-file (:constructor make-audio-file (&key path container)))
  "One audio file as its headers describe it. Properties a format doesn't have are NIL: there is no
bit depth in an MP3. DURATION is in seconds, BIT-RATE in bits per second. VBR-QUALITY is LAME's -V
setting (0 best, 9 smallest) of an MP3 encoded so."
  (path nil)
  (container nil :type (or null keyword))
  (codec nil :type (or null keyword))
  (lossless-p nil)
  (sample-rate nil :type (or null index))
  (channels nil :type (or null index))
  (bits-per-sample nil :type (or null index))
  (duration nil :type (or null real))
  (bit-rate nil :type (or null index))
  (vbr-p nil)
  (vbr-quality nil :type (or null (integer 0 10)))
  (encoder nil :type (or null string))
  (tags '() :type list)
  (pictures '() :type list)
  (chapters '() :type list)
  (id3v2-versions '() :type list))

;;; Tags are an alist from property keys (TagLib's names: "TITLE", "ALBUMARTIST", "MUSICBRAINZ_ALBUMID")
;;; to their values, a list of strings in the order the file gives them.

(defun tag-values (file key)
  "Every value FILE's tags give the property KEY, in order."
  (cdr (assoc key (audio-file-tags file) :test #'string=)))

(defun tag (file key)
  "The first value FILE's tags give the property KEY, or NIL."
  (first (tag-values file key)))

(defun parse-position (text)
  "The number and total of a position like \"3/12\", \"3\" or \" 03 \": two integers or NILs."
  (when text
    (let* ((slash (position #\/ text))
           (number (parse-integer text :end slash :junk-allowed t))
           (total (and slash (parse-integer text :start (1+ slash) :junk-allowed t))))
      (values number total))))

(defun track-number (file)
  (values (parse-position (tag file "TRACKNUMBER"))))

(defun track-total (file)
  (or (nth-value 1 (parse-position (tag file "TRACKNUMBER")))
      (values (parse-position (or (tag file "TRACKTOTAL") (tag file "TOTALTRACKS"))))))

(defun disc-number (file)
  (values (parse-position (tag file "DISCNUMBER"))))

(defun disc-total (file)
  (or (nth-value 1 (parse-position (tag file "DISCNUMBER")))
      (values (parse-position (or (tag file "DISCTOTAL") (tag file "TOTALDISCS"))))))

;;; Pictures are described, not read: a scan rarely wants their octets.

(defstruct (picture (:constructor %make-picture (&key type mime-type description offset size data)))
  "An embedded picture. Its octets are SIZE long at OFFSET in the file, unless the tag stores them
encoded (as ID3v2 unsynchronisation does), when DATA holds them already decoded."
  (type nil)
  (mime-type nil :type (or null string))
  (description nil :type (or null string))
  (offset nil :type (or null index))
  (size 0 :type index)
  (data nil :type (or null octets)))

(defun make-picture (&key (type 3) mime-type description offset (size nil size-supplied-p) data)
  "Construct a PICTURE record. TYPE defaults to 3 (front cover). DATA, when given, may be an
octet vector or any vector of (unsigned-byte 8) values; SIZE defaults to its length."
  (let ((bytes (cond ((null data) nil)
                     ((typep data 'octets) data)
                     ((and (vectorp data)
                           (every (lambda (b) (and (integerp b) (<= 0 b 255))) data))
                      (coerce data 'octets))
                     (t (error 'type-error :datum data :expected-type 'octets)))))
    (%make-picture :type type
                   :mime-type mime-type
                   :description description
                   :offset offset
                   :size (if size-supplied-p size (if bytes (length bytes) 0))
                   :data bytes)))

(defun picture-octets (source picture)
  "The decoded image octets of PICTURE from SOURCE (or its in-memory DATA)."
  (or (picture-data picture)
      (read-octets source (picture-offset picture) (picture-size picture))))

(define-condition simple-tagsmith-error (tagsmith-error simple-error) ())

(defstruct (chapter (:constructor make-chapter (&key title start-time end-time)))
  "One chapter marker in an audio file. START-TIME and END-TIME are in seconds (real or NIL)."
  (title nil :type (or null string))
  (start-time 0 :type real)
  (end-time nil :type (or null real)))

(defun read-picture-data (file picture)
  "The octets of PICTURE, one of FILE's."
  (or (picture-data picture)
      (let ((path (audio-file-path file)))
        (unless path
          (error 'simple-tagsmith-error
                 :format-control "Picture data was not loaded and this audio-file has no backing path"))
        (with-source (source path)
          (read-octets source (picture-offset picture) (picture-size picture))))))
