(in-package #:tagsmith)

(define-condition tag-update-error (tagsmith-error)
  ((path :initarg :path :reader tag-update-error-path)
   (reason :initarg :reason :reader tag-update-error-reason)
   (key :initarg :key :initform nil :reader tag-update-error-key))
  (:report (lambda (c stream)
             (format stream "~A: ~@[~S: ~]~A" (tag-update-error-path c)
                     (tag-update-error-key c) (tag-update-error-reason c)))))

(define-condition unsupported-tag-update (tag-update-error) ())
(define-condition tag-update-conflict (tag-update-error) ())
(define-condition tag-update-publication-error (tag-update-error file-error)
  ((candidate :initarg :candidate :reader tag-update-publication-candidate))
  (:report (lambda (c stream)
             (format stream "~A: ~A~@[. Staged replacement: ~A~]" (tag-update-error-path c)
                     (tag-update-error-reason c) (tag-update-publication-candidate c)))))

(defvar *tag-update-path*)

(defun unsupported-update (reason &optional key)
  (error 'unsupported-tag-update :path *tag-update-path* :reason reason :key key))

(defvar *id3v2-version-upgrade-retry* nil)
(defvar *drop-obsolete-id3v2-frames* nil)
(defvar *best-effort-dates* nil)
(defvar *drop-overwritten-id3v2-frames* nil)
(defvar *drop-unusable-id3v2-frames* nil)

(defun id3v2-version-unsupported (reason &optional key)
  (when *id3v2-version-upgrade-retry*
    (funcall *id3v2-version-upgrade-retry*))
  (unsupported-update reason key))

(defun check-upgrade-id3v2-option (upgrade-id3v2)
  (unless (member upgrade-id3v2 '(nil t :if-needed))
    (unsupported-update "Invalid :upgrade-id3v2 option; expected NIL, T, or :IF-NEEDED")))

(defun check-drop-obsolete-id3v2-frames-option (drop-obsolete)
  (unless (member drop-obsolete '(nil t))
    (unsupported-update "Invalid :drop-obsolete-id3v2-frames option; expected NIL or T")))

(defun check-best-effort-dates-option (best-effort)
  (unless (member best-effort '(nil t))
    (unsupported-update "Invalid :best-effort-dates option; expected NIL or T")))

(defun check-drop-overwritten-id3v2-frames-option (drop-overwritten)
  (unless (member drop-overwritten '(nil t))
    (unsupported-update "Invalid :drop-overwritten-id3v2-frames option; expected NIL or T")))

(defun check-drop-unusable-id3v2-frames-option (drop-unusable)
  (unless (member drop-unusable '(nil t))
    (unsupported-update "Invalid :drop-unusable-id3v2-frames option; expected NIL or T")))

(defun update-conflict (reason &optional key)
  (error 'tag-update-conflict :path *tag-update-path* :reason reason :key key))

(defun proper-list-p (object)
  (handler-case (not (null (list-length object)))
    (type-error () nil)))

(defun writable-tag-value-p (value)
  (and (stringp value) (plusp (length value))
       (loop with offset = 0
             while (< offset (length value))
             always (multiple-value-bind (code next) (string-scalar value offset)
                      (setf offset next)
                      (and code (plusp code))))))

(defun writable-description-p (value)
  (or (null value)
      (and (stringp value)
           (loop with offset = 0
                 while (< offset (length value))
                 always (multiple-value-bind (code next) (string-scalar value offset)
                          (setf offset next)
                          (and code (plusp code)))))))

(defun writable-mime-type-p (value)
  (and (stringp value)
       (plusp (length value))
       (every (lambda (c) (<= #x21 (char-code c) #x7e)) value)))

(defun normalize-write-pictures (pictures)
  "Validate and normalize PICTURES for writing. Returns a list of PICTURE structs with
integer TYPE in 0..20, validated MIME-TYPE string, validated DESCRIPTION string, and nonempty DATA."
  (unless (proper-list-p pictures)
    (unsupported-update "Pictures must be a proper list of PICTURE structs" "PICTURE"))
  (loop for pic in pictures
        collect
        (progn
          (unless (picture-p pic)
            (unsupported-update "Each picture entry must be a PICTURE struct" "PICTURE"))
          (let* ((data (picture-data pic))
                 (raw-type (picture-type pic))
                 (type (if (null raw-type) 3 raw-type))
                 (raw-mime (picture-mime-type pic))
                 (raw-desc (picture-description pic)))
            (unless (and (typep data 'octets) (plusp (length data)))
              (unsupported-update
               "Picture must have nonempty :data octets; use READ-PICTURE-DATA for existing pictures"
               "PICTURE"))
            (unless (and (integerp type) (<= 0 type 20))
              (unsupported-update "Picture type must be an integer between 0 and 20" "PICTURE"))
            (unless (writable-description-p raw-desc)
              (unsupported-update "Picture description must be valid Unicode text without NUL" "PICTURE"))
            (let ((mime (if (or (null raw-mime) (and (stringp raw-mime) (zerop (length raw-mime))))
                            (or (infer-picture-mime-type data)
                                (unsupported-update
                                 "Picture MIME type could not be inferred; specify :mime-type explicitly"
                                 "PICTURE"))
                            raw-mime)))
              (unless (writable-mime-type-p mime)
                (unsupported-update "Picture MIME type must be nonempty printable ASCII without spaces"
                                    "PICTURE"))
              (%make-picture :type type
                             :mime-type mime
                             :description (or raw-desc "")
                             :offset nil
                             :size (length data)
                             :data data))))))

(defun picture-matches-p (source existing desired &key ignore-mime-p ignore-description-p)
  (and (= (or (picture-type existing) 0) (picture-type desired))
       (or ignore-mime-p (equal (picture-mime-type existing) (picture-mime-type desired)))
       (or ignore-description-p
           (equal (or (picture-description existing) "")
                  (or (picture-description desired) "")))
       (= (picture-size existing) (picture-size desired))
       (equalp (picture-octets source existing) (picture-data desired))))

(defun pictures-match-p (source existing-list desired-list &key ignore-mime-p ignore-description-p)
  (and (= (length existing-list) (length desired-list))
       (every (lambda (existing desired)
                (picture-matches-p source existing desired
                                   :ignore-mime-p ignore-mime-p
                                   :ignore-description-p ignore-description-p))
              existing-list desired-list)))

(defun check-tag-patch (patch)
  (unless (proper-list-p patch)
    (unsupported-update "A tag patch must be a proper alist"))
  (let ((keys (make-hash-table :test 'equal)))
    (dolist (entry patch)
      (unless (and (consp entry) (stringp (car entry)) (plusp (length (car entry))))
        (unsupported-update "A patch entry must start with a nonempty string key"))
      (let ((key (car entry)) (values (cdr entry)) (seen (make-hash-table :test 'equal)))
        (unless (string= key (string-upcase key))
          (unsupported-update "Patch keys must be uppercase property names" key))
        (when (gethash key keys)
          (unsupported-update "Duplicate key in tag patch" key))
        (setf (gethash key keys) t)
        (unless (proper-list-p values)
          (unsupported-update "The replacement values must be a proper list" key))
        (dolist (value values)
          (unless (writable-tag-value-p value)
            (unsupported-update "A tag value must be nonempty Unicode text without NUL" key))
          (when (gethash value seen)
            (unsupported-update "Duplicate value in tag patch" key))
          (setf (gethash value seen) t))))))

(defun property-patch-changes (tags patch &optional stored-keys)
  (remove-if
   (lambda (entry)
     (let ((old (assoc (car entry) tags :test #'equal)))
       (and (equal (cdr entry) (cdr old))
            (or (cdr entry)
                (not (member (car entry) stored-keys :test #'equal))))))
   patch))

(defstruct (source-range (:constructor source-range (start end)))
  start end)

(defstruct (source-edit (:constructor source-edit (start end transform)))
  start end transform)

(defstruct (source-replacement (:constructor source-replacement (start end segments)))
  start end segments)

(defun update-segments-length (segments)
  "The length of byte and source-range segments, excluding runtime transforms."
  (loop for segment in segments
        sum (etypecase segment
              (octets (length segment))
              (source-range (- (source-range-end segment) (source-range-start segment))))))

(defun plan-source-replacements (source replacements)
  (when replacements
    (let ((offset 0) (segments nil))
      (dolist (replacement
               (sort replacements
                     (lambda (a b)
                       (or (< (source-replacement-start a) (source-replacement-start b))
                           (and (= (source-replacement-start a) (source-replacement-start b))
                                (< (source-replacement-end a) (source-replacement-end b)))))))
        (let ((start (source-replacement-start replacement))
              (end (source-replacement-end replacement)))
          (unless (<= offset start end (source-size source))
            (malformed "Overlapping or invalid metadata replacements"))
          (when (< offset start) (push (source-range offset start) segments))
          (dolist (segment (source-replacement-segments replacement)) (push segment segments))
          (setf offset end)))
      (when (< offset (source-size source))
        (push (source-range offset (source-size source)) segments))
      (nreverse segments))))

