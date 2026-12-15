;;; ID3v1 and v1.1: the fixed 128 octets at a file's end.
(in-package #:tagsmith)

(defconstant +id3v1-size+ 128)

(defun id3v1-at-p (octets offset)
  (octets-equal-p octets offset "TAG"))

(defun read-id3v1-tags (octets offset)
  "The properties of the ID3v1 tag at OFFSET in OCTETS."
  (flet ((field (start length)
           (trim-text (latin-1-text octets (+ offset start) (+ offset start length)))))
    (let ((tags '())
          ;; v1.1: a NUL at comment octet 28 makes octet 29 the track number
          (track (and (zerop (u8 octets (+ offset 125))) (plusp (u8 octets (+ offset 126)))
                      (u8 octets (+ offset 126)))))
      (setf tags (add-tag tags "TITLE" (field 3 30))
            tags (add-tag tags "ARTIST" (field 33 30))
            tags (add-tag tags "ALBUM" (field 63 30))
            tags (add-tag tags "DATE" (field 93 4))
            tags (add-tag tags "COMMENT" (field 97 (if track 28 30)))
            tags (add-tag tags "TRACKNUMBER" (and track (princ-to-string track)))
            tags (add-tag tags "GENRE" (genre-name (u8 octets (+ offset 127)))))
      (finish-tags tags))))

(defparameter +id3v1-fields+
  '(("TITLE" 3 30) ("ARTIST" 33 30) ("ALBUM" 63 30) ("DATE" 93 4)))

(defun edit-id3v1 (body patch)
  (let* ((out (copy-seq body))
         (old-track-p (and (zerop (aref body 125)) (plusp (aref body 126))))
         (track-entry (assoc "TRACKNUMBER" patch :test #'equal))
         (track-value (and (= (length (cdr track-entry)) 1) (second track-entry)))
         (number (and track-value (ignore-errors (parse-integer track-value))))
         (number (and number (<= 1 number 255)
                      (string= track-value (princ-to-string number)) number))
         (track-p (if track-entry number old-track-p)))
    (dolist (entry patch)
      (let* ((key (car entry))
             (values (cdr entry))
             (value (and (= (length values) 1) (first values)))
             (field (assoc key +id3v1-fields+ :test #'equal)))
        (cond
          ((or field (string= key "COMMENT"))
           (let* ((start (if field (second field) 97))
                  (length (if field (third field) (if track-p 28 30)))
                  (encoded (and value (<= (length value) length)
                                (every (lambda (c) (< (char-code c) 256)) value)
                                (string= value (trim-text value))
                                (map 'octets #'char-code value))))
             (fill out 0 :start start :end (+ start length))
             (when encoded (replace out encoded :start1 start))))
          ((string= key "GENRE")
           (setf (aref out 127) (or (and value (position value +genres+ :test #'string=)) 255))))))
    (when track-entry
      (cond (number
             (unless (or old-track-p (assoc "COMMENT" patch :test #'equal)
                         (and (zerop (aref body 125)) (zerop (aref body 126))))
               (unsupported-update "ID3v1 track cannot be added without overwriting COMMENT" "TRACKNUMBER"))
             (setf (aref out 125) 0 (aref out 126) number))
            ((and old-track-p (not (assoc "COMMENT" patch :test #'equal)))
             (fill out 0 :start 125 :end 127))))
    out))
