;;; The property vocabulary every tag format is read into: TagLib's keys ("TITLE", "ALBUMARTIST",
;;; "MUSICBRAINZ_ALBUMID"), so that an ID3v2 frame, an MP4 atom, a Vorbis comment and an APE item that
;;; mean the same thing come out under the same key.
(in-package #:tagsmith)

(defparameter +described-keys+
  (let ((table (make-hash-table :test 'equal)))
    (loop for (description key) in
          '(("MUSICBRAINZ ALBUM ID" "MUSICBRAINZ_ALBUMID")
            ("MUSICBRAINZ ARTIST ID" "MUSICBRAINZ_ARTISTID")
            ("MUSICBRAINZ ALBUM ARTIST ID" "MUSICBRAINZ_ALBUMARTISTID")
            ("MUSICBRAINZ ALBUM RELEASE COUNTRY" "RELEASECOUNTRY")
            ("MUSICBRAINZ ALBUM STATUS" "RELEASESTATUS")
            ("MUSICBRAINZ ALBUM TYPE" "RELEASETYPE")
            ("MUSICBRAINZ RELEASE GROUP ID" "MUSICBRAINZ_RELEASEGROUPID")
            ("MUSICBRAINZ RELEASE TRACK ID" "MUSICBRAINZ_RELEASETRACKID")
            ("MUSICBRAINZ TRACK ID" "MUSICBRAINZ_TRACKID")
            ("MUSICBRAINZ WORK ID" "MUSICBRAINZ_WORKID")
            ("ACOUSTID ID" "ACOUSTID_ID")
            ("ACOUSTID FINGERPRINT" "ACOUSTID_FINGERPRINT")
            ("MUSICIP PUID" "MUSICIP_PUID"))
          do (setf (gethash description table) key))
    table)
  "MusicBrainz description mappings for ID3v2 TXXX, MP4 free-form names, APE, and ASF.
Vorbis field names do not use this table. Other descriptions, such as \"ALBUM ARTIST\", stay distinct.")

(defun described-key (description)
  "The property key of a free-form DESCRIPTION: its own text, upper-cased, unless that names a
property under another key."
  (let ((upper (string-upcase (string-trim (list #\Space +nul-character+) description))))
    (gethash upper +described-keys+ upper)))

;;; A tag is read into a TAGS list: an alist from key to values, collected newest first and put in
;;; order by FINISH-TAGS.

(defun add-tag (tags key &rest values)
  "TAGS with VALUES added under KEY, after the ones it has. Empty values are left out, and so are values
KEY has already: a format that says the same thing twice (ASF's title, in two objects) says it once."
  (let ((values (remove-duplicates (remove-if (lambda (v) (or (null v) (zerop (length v)))) values)
                                   :test #'string= :from-end t)))
    (if (or (null values) (null key) (zerop (length key)))
        tags
        (let ((entry (assoc key tags :test #'string=)))
          (if entry
              (progn (setf (cdr entry) (append (cdr entry)
                                               (remove-if (lambda (v) (member v (cdr entry) :test #'string=))
                                                          values)))
                     tags)
              (acons key values tags))))))

(defun finish-tags (tags)
  "TAGS in the order their keys first appeared."
  (reverse tags))

(defun merge-tag-sets (&rest tag-lists)
  "Merge all keys, taking each key's complete value list from its first nonempty occurrence."
  (let ((seen (make-hash-table :test 'equal))
        (tags nil))
    (dolist (set tag-lists)
      (dolist (entry set)
        (when (and (cdr entry) (not (gethash (car entry) seen)))
          (setf (gethash (car entry) seen) t)
          (push (cons (car entry) (copy-list (cdr entry))) tags))))
    (nreverse tags)))
