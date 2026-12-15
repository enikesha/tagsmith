;;; The tags appended to a file's end: an APE tag, then an ID3v1 tag after it, as taggers order them.
;;; MPEG, Monkey's Audio, WavPack and Musepack files all may end this way.
(in-package #:tagsmith)

(defun read-trailing-tags (source)
  "What tags end SOURCE: the APE tag's properties and pictures, the ID3v1 tag's properties, and where
the audio before them ends, as four values."
  (let ((size (source-size source))
        (ape '()) (ape-pictures '()) (id3v1 '()))
    (multiple-value-bind (tail tail-start) (read-tail source (+ +id3v1-size+ +ape-footer-size+))
      (let ((end size))
        (when (and (>= (length tail) +id3v1-size+) (id3v1-at-p tail (- (length tail) +id3v1-size+)))
          (setf id3v1 (read-id3v1-tags tail (- (length tail) +id3v1-size+))
                end (- size +id3v1-size+)))
        (let ((footer (- end +ape-footer-size+ tail-start)))
          (when (and (>= footer 0) (ape-footer-at-p tail footer))
            (multiple-value-setq (ape ape-pictures) (read-ape-tag source (- end +ape-footer-size+)))
            (setf end (+ tail-start (ape-tag-start tail footer)))))
        (values ape ape-pictures id3v1 end)))))

(defun check-no-other-trailer (source start end)
  "Refuses an update when the audio from START to END ends with a tag READ-TRAILING-TAGS doesn't read."
  (flet ((magic-p (distance magic)
           (and (<= start (- end distance))
                (octets-equal-p (read-octets source (- end distance) (length magic)) 0 magic))))
    (when (or (magic-p +ape-footer-size+ "APETAGEX") (magic-p +id3v1-size+ "TAG")
              (magic-p 9 "LYRICS200") (magic-p 9 "LYRICSEND"))
      (unsupported-update "Another tag lies between the audio and its trailing tags"))))

(defun plan-trailing-tag-updates (source audio-start patch
                                  &key additions pictures (pictures-supplied-p nil) (create-pictures-p nil))
  "The replacements that edit the properties PATCH names in the APE and ID3v1 tags ending SOURCE, the
keys those tags then hold as PATCH asks, and whether PICTURES were satisfied by the APE tag.
ADDITIONS, entries of PATCH, are given to the APE tag (a new one if need be) unless ID3v1 holds them."
  (let* ((size (source-size source))
         (v1-offset (- size +id3v1-size+))
         (v1 (and (>= v1-offset audio-start)
                  (let ((body (read-octets source v1-offset +id3v1-size+)))
                    (and (id3v1-at-p body 0) body))))
         (trailer-end (if v1 v1-offset size))
         (footer-offset (- trailer-end +ape-footer-size+))
         (v1-after nil)
         (v1-satisfied nil)
         (ape-satisfied nil)
         (pictures-satisfied-p (or (not pictures-supplied-p) (null pictures)))
         (replacements nil))
    (when v1
      (let* ((tags (read-id3v1-tags v1 0))
             (changes (loop for (key . values) in patch
                            for field = (assoc key tags :test #'equal)
                            when (and field (not (equal values (cdr field))))
                              collect (cons key values)))
             (edited (and changes (edit-id3v1 v1 changes))))
        (setf v1-after (if edited
                           (progn
                             (push (source-replacement v1-offset size (list edited)) replacements)
                             (read-id3v1-tags edited 0))
                           tags))))
    (setf v1-satisfied (loop for (key . values) in patch
                             when (and values (equal values (cdr (assoc key v1-after :test #'equal))))
                               collect key)
          additions (remove-if (lambda (entry) (member (car entry) v1-satisfied :test #'equal)) additions))
    (if (and (>= footer-offset audio-start)
             (ape-footer-at-p (read-octets source footer-offset +ape-footer-size+) 0))
        (multiple-value-bind (edited start satisfied pics-ok)
            (edit-ape-properties source footer-offset patch
                                 :additions additions
                                 :pictures pictures
                                 :pictures-supplied-p pictures-supplied-p)
          (unless (>= start audio-start) (malformed "APE trailer overlaps leading metadata"))
          (when edited (push (source-replacement start trailer-end (list edited)) replacements))
          (setf ape-satisfied satisfied
                pictures-satisfied-p pics-ok))
        (let ((entries (remove-if-not #'ape-item-key additions :key #'car))
              (new-pics (when (and pictures-supplied-p create-pictures-p) pictures)))
          (when (or entries new-pics)
            (push (source-replacement trailer-end trailer-end (list (new-ape-tag entries new-pics)))
                  replacements)
            (setf ape-satisfied (mapcar #'car entries))
            (when new-pics (setf pictures-satisfied-p t)))))
    (values replacements (append ape-satisfied v1-satisfied) pictures-satisfied-p)))
