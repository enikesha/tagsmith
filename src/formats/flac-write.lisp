(in-package #:tagsmith)

(defstruct flac-write-layout
  last-offset last-type frames-start comment-offset comment blocks pictures)

(defun check-flac-picture-layout (source start end)
  (flet ((skip-string (offset)
           (when (> (+ offset 4) end)
             (malformed "Truncated FLAC PICTURE string length"))
           (+ offset 4 (u32be (read-octets source offset 4) 0))))
    (let* ((mime-end (skip-string (+ start 4)))
           (description-end (skip-string mime-end))
           (payload (+ description-end 20)))
      (unless (and (<= payload end)
                   (= (+ payload (u32be (read-octets source (- payload 4) 4) 0)) end))
        (malformed "FLAC PICTURE data does not fit its block")))))

(defun validate-flac-write-layout (source stream-start)
  (unless (octets-equal-p (read-octets source stream-start 4 :partial t) 0 "fLaC")
    (malformed "Missing native FLAC stream marker"))
  (let ((layout (make-flac-write-layout))
        (blocks nil)
        (pictures nil)
        (samples nil))
    (loop for offset = (+ stream-start 4) then end
          for header = (read-octets source offset 4)
          for type = (logand #x7f (aref header 0))
          for length = (u24be header 1)
          for start = (+ offset 4)
          for end = (+ start length)
          do (when (> end (source-size source))
               (malformed "FLAC metadata block at ~D ends beyond the file" offset))
             (push (list type offset end) blocks)
             (cond
               ((= type +flac-block-streaminfo+)
                (unless (= length 34)
                  (malformed "A FLAC STREAMINFO block must be exactly 34 bytes"))
                (when samples (malformed "Multiple FLAC STREAMINFO blocks"))
                (setf samples (ldb (byte 36 0) (u64be (read-octets source (+ start 10) 8) 0))))
               ((= type +flac-block-vorbis-comment+)
                (when (flac-write-layout-comment-offset layout)
                  (malformed "Multiple FLAC Vorbis comment blocks"))
                (let ((body (read-octets source start length)))
                  (unless (= (nth-value 1 (walk-vorbis-fields body)) length)
                    (malformed "Unexpected bytes after the FLAC Vorbis comment fields"))
                  (setf (flac-write-layout-comment-offset layout) offset
                        (flac-write-layout-comment layout) body)))
               ((= type +flac-block-picture+)
                (check-flac-picture-layout source start end)
                (let ((pic (read-flac-picture-block source start length)))
                  (unless pic (malformed "Unreadable FLAC PICTURE block"))
                  (push pic pictures)))
               ((= type 127) (malformed "Forbidden FLAC block type 127")))
          when (logbitp 7 (aref header 0))
            do (unless samples (malformed "FLAC without a STREAMINFO block"))
               (let ((audio-end (nth-value 3 (read-trailing-tags source))))
                 (unless (or (and (= end audio-end) (zerop samples))
                             (and (<= (+ end 2) audio-end)
                                  (let ((sync (u16be (read-octets source end 2) 0)))
                                    (= (logand sync #xfffe) #xfff8))))
                   (malformed "FLAC metadata does not end at a frame boundary")))
               (setf (flac-write-layout-last-offset layout) offset
                     (flac-write-layout-last-type layout) type
                     (flac-write-layout-frames-start layout) end
                     (flac-write-layout-blocks layout)
                     ;; Some writers put a picture before STREAMINFO, which has to come first: a rewrite puts it there
                     (stable-sort (nreverse blocks) #'> :key (lambda (block)
                                                               (if (= (first block) +flac-block-streaminfo+) 1 0)))
                     (flac-write-layout-pictures layout) (nreverse pictures))
               (return layout))))

(defun flac-block-header-for-length (type length last-p)
  (let ((header (make-array 4 :element-type '(unsigned-byte 8))))
    (setf (aref header 0) (logior type (if last-p #x80 0)))
    (store-u24be header 1 length)))

(defun flac-block-header (type body last-p)
  (flac-block-header-for-length type (length body) last-p))

(defun flac-comment-has-key-p (body key)
  (let ((found nil))
    (when body
      (walk-vorbis-fields
       body
       (lambda (offset next)
         (let ((equals (position #x3d body :start (+ offset 4) :end next)))
           (when (and equals (string= key (vorbis-field-key body (+ offset 4) equals)))
             (setf found t))))))
    found))

(defun build-flac-metadata-segments (layout new-comment-body new-picture-bodies pictures-changed-p)
  (let ((entries nil)
        (inserted-pictures nil))
    (dolist (block (flac-write-layout-blocks layout))
      (destructuring-bind (type offset end) block
        (cond
          ((and (= type +flac-block-vorbis-comment+) new-comment-body)
           (push (cons +flac-block-vorbis-comment+ new-comment-body) entries))
          ((and (= type +flac-block-picture+) pictures-changed-p)
           (unless inserted-pictures
             (setf inserted-pictures t)
             (dolist (body new-picture-bodies)
               (push (cons +flac-block-picture+ body) entries))))
          (t
           (push (cons type (source-range (+ offset 4) end)) entries)))))
    (when (and new-comment-body (null (flac-write-layout-comment-offset layout)))
      (push (cons +flac-block-vorbis-comment+ new-comment-body) entries))
    (when (and pictures-changed-p (not inserted-pictures) new-picture-bodies)
      (dolist (body new-picture-bodies)
        (push (cons +flac-block-picture+ body) entries)))
    (setf entries (nreverse entries))
    (loop for (entry . more) on entries
          for type = (car entry)
          for payload = (cdr entry)
          for length = (etypecase payload
                         (octets (length payload))
                         (source-range (- (source-range-end payload) (source-range-start payload))))
          collect (flac-block-header-for-length type length (null more))
          collect payload)))

(defun plan-flac-tag-update (source stream-start file patch
                             &optional pictures pictures-supplied-p upgrade-id3v2)
  (let* ((layout (validate-flac-write-layout source stream-start))
         (old (flac-write-layout-comment layout))
         (native-tags (and old (read-vorbis-comment old 0 (length old))))
         (replacements nil)
         (primary-id3-p (and (null native-tags) (plusp stream-start) (read-id3v2 source 0)))
         (pictures-changed-p nil)
         (new-picture-bodies nil))
    (when pictures-supplied-p
      (unless (pictures-match-p source (flac-write-layout-pictures layout) pictures)
        (setf new-picture-bodies
              (mapcar (lambda (pic) (encode-flac-picture pic :limit +flac-block-limit+)) pictures)
              pictures-changed-p t)))
    (loop for (offset . end) in (leading-id3v2-ranges source stream-start)
          do (let* ((version (id3v2-tag-version source offset))
                    (upgrade-p (and upgrade-id3v2 (< version 4)))
                    (changes (progn
                               (when upgrade-p (check-ordinary-id3v2-layout source end offset))
                               (id3v2-patch-changes source offset patch)))
                    (clear-id3-pics-p
                      (and pictures-supplied-p
                           (not (id3v2-tag-pictures-match-p source offset nil)))))
               (when (zerop offset)
                 (setf changes
                       (append changes
                               (remove-if (lambda (entry)
                                            (or (null (cdr entry))
                                                (and (not primary-id3-p) (vorbis-writable-key-p (car entry)))
                                                (and (assoc (car entry) (audio-file-tags file) :test #'equal)
                                                     (or (vorbis-writable-key-p (car entry))
                                                         (equal (cdr entry)
                                                                (cdr (assoc (car entry) (audio-file-tags file)
                                                                            :test #'equal)))))
                                                (assoc (car entry) changes :test #'equal)))
                                          patch))))
               (when (or changes clear-id3-pics-p upgrade-p)
                 (let ((updated (edit-id3v2 source offset changes
                                            :pictures nil
                                            :pictures-supplied-p clear-id3-pics-p
                                            :upgrade-id3v2 upgrade-p)))
                   (when (and upgrade-p (/= (length updated) (- end offset)))
                     (check-no-id3v2-concrete-offsets updated))
                   (push (source-replacement offset end (list updated))
                         replacements)))))
    (let* ((native-patch
             (append
              (loop for entry in patch
                    append (if (and (cdr entry) (not (vorbis-writable-key-p (car entry))))
                               (progn
                                 (unless (plusp stream-start)
                                   (unsupported-update "Key cannot round-trip in a Vorbis comment" (car entry)))
                                 (unless (equal (cdr entry) (cdr (assoc (car entry) native-tags :test #'equal)))
                                   (list (list (car entry)))))
                               (list entry)))
              (when (and pictures-supplied-p (flac-comment-has-key-p old "METADATA_BLOCK_PICTURE"))
                (list (list "METADATA_BLOCK_PICTURE")))))
           (changes (and old (vorbis-property-changes old native-patch 0 (length old) t))))
      (unless primary-id3-p
        (setf changes
              (append changes
                      (remove-if (lambda (entry)
                                   (or (null (cdr entry))
                                       (equal (cdr entry)
                                              (cdr (assoc (car entry) (audio-file-tags file) :test #'equal)))
                                       (assoc (car entry) changes :test #'equal)))
                                 native-patch))))
      (setf changes (remove-if-not (lambda (entry) (assoc (car entry) changes :test #'equal)) native-patch))
      (when (or changes pictures-changed-p)
        (let* ((new-comment-body (when changes (edit-vorbis-comment old changes +flac-block-limit+)))
               (segments (build-flac-metadata-segments layout new-comment-body
                                                       new-picture-bodies pictures-changed-p)))
          (push (source-replacement (+ stream-start 4)
                                    (flac-write-layout-frames-start layout)
                                    segments)
                replacements))))
    (plan-source-replacements
     source
     (nconc replacements
            (plan-trailing-tag-updates source (flac-write-layout-frames-start layout) patch
                                       :pictures nil
                                       :pictures-supplied-p pictures-supplied-p)))))
