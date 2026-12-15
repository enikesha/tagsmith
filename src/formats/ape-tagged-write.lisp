;;; Writing the formats whose own tag is an APE trailer: WavPack, Monkey's Audio and Musepack. ID3v2 tags
;;; may precede the stream and an ID3v1 tag may follow the trailer.
(in-package #:tagsmith)

(defun ape-tagged-stream-end (container source start end)
  (ecase container
    (:wavpack (wavpack-stream-end source start end))
    (:ape (monkeys-audio-stream-end source start end))
    (:mpc (musepack-stream-end source start end))))

(defun check-ape-tagged-layout (source stream-start container)
  "Refuses a file unless its stream reaches its trailing tags with nothing unaccounted for between."
  (let* ((audio-end (nth-value 3 (read-trailing-tags source)))
         (stream-end (ape-tagged-stream-end container source stream-start audio-end)))
    (check-no-other-trailer source stream-start audio-end)
    (when (and stream-end (/= stream-end audio-end))
      (unsupported-update "Unrecognized data lies between the audio and its trailing tags"))))

(defun plan-ape-tagged-update (source stream-start file patch
                               &optional pictures pictures-supplied-p upgrade-id3v2)
  "Edits PATCH's properties in every tag. Those set are stored in the APE tag too, unless a tag already
holds them; a leading ID3v2 tag takes what the APE tag can't hold. When PICTURES-SUPPLIED-P is true,
updates APEv2 artwork (or leading ID3v2 when the file has an APEv1 tag) and clears stale copies."
  (check-ape-tagged-layout source stream-start (audio-file-container file))
  (let ((leading (loop for (start . end) in (leading-id3v2-ranges source stream-start)
                       for version = (id3v2-tag-version source start)
                       for upgrade-p = (and upgrade-id3v2 (< version 4))
                       do (when upgrade-p (check-ordinary-id3v2-layout source end start))
                       collect (multiple-value-bind (changes tags) (id3v2-patch-changes source start patch)
                                 (list start end changes tags nil nil upgrade-p)))))
    (multiple-value-bind (replacements satisfied pics-satisfied-p)
        (plan-trailing-tag-updates
         source stream-start patch
         :additions (remove-if (lambda (entry)
                                 (or (null (cdr entry))
                                     (loop for (nil nil nil tags) in leading
                                             thereis (equal (cdr entry) (cdr (assoc (car entry) tags :test #'equal))))))
                               patch)
         :pictures pictures
         :pictures-supplied-p pictures-supplied-p
         :create-pictures-p t)
      (loop for entry in patch
            for (key . values) = entry
            unless (or (null values) (member key satisfied :test #'equal)
                       (loop for (nil nil changes tags) in leading
                               thereis (or (assoc key changes :test #'equal)
                                           (equal values (cdr (assoc key tags :test #'equal))))))
              do (unless leading
                   (unsupported-update (if (ape-item-key key)
                                           "The file's APEv1 tag holds only single ASCII values"
                                           "Key cannot round-trip in an APE item")
                                       key))
                 (push entry (third (first leading))))
      (when pictures-supplied-p
        (cond
          ((not pics-satisfied-p)
           ;; Existing APEv1 tag cannot store binary artwork; use leading ID3v2 if present
           (unless leading
             (unsupported-update "APEv1 tags cannot store embedded artwork" "PICTURE"))
           (let* ((first-tag (first leading))
                  (rest-tags (rest leading))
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
          (t
           ;; APEv2 holds the pictures (or pictures deleted); clear any stale leading ID3v2 pictures
           (dolist (tag leading)
             (unless (id3v2-tag-pictures-match-p source (first tag) nil)
               (setf (fifth tag) nil
                     (sixth tag) t))))))
      (loop for (start end changes nil tag-pics tag-pics-p upgrade-p) in leading
            when (or changes tag-pics-p upgrade-p)
              do (let ((updated (edit-id3v2 source start changes
                                            :pictures tag-pics
                                            :pictures-supplied-p tag-pics-p
                                            :upgrade-id3v2 upgrade-p)))
                   (when (and upgrade-p (/= (length updated) (- end start)))
                     (check-no-id3v2-concrete-offsets updated))
                   (push (source-replacement start end (list updated))
                         replacements)))
      (plan-source-replacements source replacements))))
