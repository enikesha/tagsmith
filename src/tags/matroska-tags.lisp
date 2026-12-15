;;; Matroska / WebM tag and attachment encoding: Tags (0x1254C367), SimpleTag (0x67C8),
;;; Targets (0x63C0), Info.Title (0x7BA9), and Attachments (0x1941A469) / AttachedFile (0x61A7).
(in-package #:tagsmith)

;;; Key mappings between Matroska TagName and canonical TagLib property names

(defparameter +matroska-read-key-aliases+
  '(("ALBUM_ARTIST" . "ALBUMARTIST")
    ("PART_NUMBER" . "TRACKNUMBER")
    ("TOTAL_PARTS" . "TRACKTOTAL")
    ("DISC" . "DISCNUMBER")
    ("DISC_NUMBER" . "DISCNUMBER")
    ("TOTAL_DISCS" . "DISCTOTAL")
    ("DATE_RELEASED" . "DATE")
    ("DATE_RECORDED" . "ORIGINALDATE")
    ("PUBLISHER" . "LABEL")
    ("CATALOG_NUMBER" . "CATALOGNUMBER")
    ("ENCODED_BY" . "ENCODEDBY")
    ("MIXED_BY" . "MIXER")
    ("REMIXED_BY" . "REMIXER"))
  "Matroska flat TagName aliases mapped to canonical TagLib property keys.")

(defparameter +matroska-write-key-names+
  '(("ALBUMARTIST" . "ALBUM_ARTIST")
    ("TRACKNUMBER" . "PART_NUMBER")
    ("TRACKTOTAL" . "TOTAL_PARTS")
    ("DATE" . "DATE_RELEASED")
    ("ORIGINALDATE" . "DATE_RECORDED")
    ("LABEL" . "PUBLISHER")
    ("CATALOGNUMBER" . "CATALOG_NUMBER")
    ("ENCODEDBY" . "ENCODED_BY")
    ("MIXER" . "MIXED_BY")
    ("REMIXER" . "REMIXED_BY"))
  "Canonical Matroska TagName emitted for standard TagLib property keys.")

(defun matroska-tag-name-to-key (name &key album-target-p has-album-p has-album-artist-p
                                        has-disc-number-p has-disc-total-p)
  "Map a Matroska SimpleTag TagName to its canonical TagLib property key."
  (let* ((trimmed (string-trim (list #\Space +nul-character+) name))
         (upper (string-upcase trimmed)))
    (when (plusp (length upper))
      (cond
        ((and album-target-p (string= upper "TITLE") (not has-album-p)) "ALBUM")
        ((and album-target-p (string= upper "ARTIST") (not has-album-artist-p)) "ALBUMARTIST")
        ((and album-target-p (string= upper "PART_NUMBER") (not has-disc-number-p)) "DISCNUMBER")
        ((and album-target-p (string= upper "TOTAL_PARTS") (not has-disc-total-p)) "DISCTOTAL")
        (t
         (let ((alias (cdr (assoc upper +matroska-read-key-aliases+ :test #'string=))))
           (or alias (described-key upper))))))))

(defun matroska-key-to-tag-name (key &key album-target-p)
  "Return the Matroska TagName used to store canonical KEY, or signal UNSUPPORTED-TAG-UPDATE
if KEY cannot round-trip cleanly."
  (let ((mapped (cond
                  ((and album-target-p (string= key "ALBUM")) "TITLE")
                  ((and album-target-p (string= key "ALBUMARTIST")) "ARTIST")
                  ((and album-target-p (string= key "DISCNUMBER")) "PART_NUMBER")
                  ((and album-target-p (string= key "DISCTOTAL")) "TOTAL_PARTS")
                  (t (cdr (assoc key +matroska-write-key-names+ :test #'string=))))))
    (if mapped
        mapped
        (progn
          (unless (and (writable-tag-value-p key)
                       (string= key (string-trim (list #\Space +nul-character+) key))
                       (string= key (matroska-tag-name-to-key key)))
            (unsupported-update "Key cannot round-trip cleanly as a Matroska TagName" key))
          key))))

;;; Parsed Matroska Tags structures

(defstruct mkv-simple-tag
  raw-octets
  name
  value
  has-string-p
  has-binary-p
  has-nested-p)

(defstruct mkv-tag-entry
  raw-octets
  uid-scoped-p
  track-uids
  target-type-value
  target-type
  targets-raw
  other-children-raw
  simple-tags)

(defun mkv-tag-recognized-global-p (entry)
  "Whether ENTRY is a global (non-UID-scoped) Tag element participating in file-level properties."
  (and (not (mkv-tag-entry-uid-scoped-p entry))
       (member (mkv-tag-entry-target-type-value entry) '(nil 30 50))))

(defun mkv-tag-album-target-p (entry has-track-level-p)
  "Whether ENTRY uses Matroska hierarchical TargetTypeValue=50 (Album) semantics."
  (and (eql (mkv-tag-entry-target-type-value entry) 50)
       (or has-track-level-p
           (and (mkv-tag-entry-target-type entry)
                (string-equal (mkv-tag-entry-target-type entry) "ALBUM")))))

(defun mkv-tag-sibling-flags (entry)
  "Return (values has-album has-album-artist has-disc-number has-disc-total) for ENTRY's SimpleTags."
  (let (has-album has-aa has-dn has-dt)
    (dolist (st (mkv-tag-entry-simple-tags entry))
      (when (and (mkv-simple-tag-has-string-p st) (mkv-simple-tag-name st))
        (let ((upper (string-upcase (string-trim (list #\Space +nul-character+)
                                                 (mkv-simple-tag-name st)))))
          (cond ((string= upper "ALBUM") (setf has-album t))
                ((member upper '("ALBUM_ARTIST" "ALBUMARTIST") :test #'string=) (setf has-aa t))
                ((member upper '("DISCNUMBER" "DISC" "DISC_NUMBER") :test #'string=) (setf has-dn t))
                ((member upper '("DISCTOTAL" "TOTAL_DISCS") :test #'string=) (setf has-dt t))))))
    (values has-album has-aa has-dn has-dt)))

(defun parse-mkv-simple-tag (octets elem &key strict)
  (let ((name nil) (value nil) (has-string nil) (has-binary nil) (has-nested nil))
    (dolist (child (ebml-child-elements-octets octets
                                               (ebml-element-data-start elem)
                                               (ebml-element-end elem)
                                               :strict strict))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (cond ((= id +mkv-id-tag-name+)
               (setf name (ebml-string octets ds de :utf-8)))
              ((= id +mkv-id-tag-string+)
               (setf value (ebml-string octets ds de :utf-8)
                     has-string t))
              ((= id +mkv-id-tag-binary+)
               (setf has-binary t))
              ((= id +mkv-id-simple-tag+)
               (setf has-nested t)))))
    (make-mkv-simple-tag
     :raw-octets (subseq octets (ebml-element-start elem) (ebml-element-end elem))
     :name name
     :value value
     :has-string-p has-string
     :has-binary-p has-binary
     :has-nested-p has-nested)))

(defun parse-mkv-targets (octets elem &key strict)
  "Parse a Targets (0x63C0) element. Returns (values uid-scoped-p track-uids target-type-value target-type)."
  (let ((uid-scoped nil) (track-uids nil) (ttv nil) (tt nil))
    (dolist (child (ebml-child-elements-octets octets
                                               (ebml-element-data-start elem)
                                               (ebml-element-end elem)
                                               :strict strict))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (cond ((= id +mkv-id-target-type-value+)
               (setf ttv (ebml-uint octets ds de)))
              ((= id +mkv-id-target-type+)
               (setf tt (ebml-string octets ds de :latin-1)))
              ((= id +mkv-id-tag-track-uid+)
               (let ((uid (ebml-uint octets ds de)))
                 (when (plusp uid)
                   (setf uid-scoped t)
                   (push uid track-uids))))
              ((member id (list +mkv-id-tag-edition-uid+
                                +mkv-id-tag-chapter-uid+
                                +mkv-id-tag-attachment-uid+))
               (when (plusp (ebml-uint octets ds de))
                 (setf uid-scoped t))))))
    (values uid-scoped (nreverse track-uids) ttv tt)))

(defun parse-mkv-tag-entry (octets elem &key strict)
  (let ((uid-scoped nil) (track-uids nil) (ttv nil) (tt nil)
        (targets-raw nil) (other-raw nil) (simple-tags nil))
    (dolist (child (ebml-child-elements-octets octets
                                               (ebml-element-data-start elem)
                                               (ebml-element-end elem)
                                               :strict strict))
      (let ((id (ebml-element-id child)))
        (cond ((= id +ebml-id-crc32+) nil)
              ((= id +mkv-id-targets+)
               (multiple-value-bind (scoped uids val type)
                   (parse-mkv-targets octets child :strict strict)
                 (setf uid-scoped (or uid-scoped scoped)
                       track-uids (append track-uids uids)
                       ttv val
                       tt type
                       targets-raw (subseq octets (ebml-element-start child) (ebml-element-end child)))))
              ((= id +mkv-id-simple-tag+)
               (push (parse-mkv-simple-tag octets child :strict strict) simple-tags))
              (t
               (push (subseq octets (ebml-element-start child) (ebml-element-end child)) other-raw)))))
    (make-mkv-tag-entry
     :raw-octets (subseq octets (ebml-element-start elem) (ebml-element-end elem))
     :uid-scoped-p uid-scoped
     :track-uids track-uids
     :target-type-value ttv
     :target-type tt
     :targets-raw targets-raw
     :other-children-raw (nreverse other-raw)
     :simple-tags (nreverse simple-tags))))

(defun parse-mkv-tags-element (octets start end &key strict)
  "Parse a Tags (0x1254C367) element body OCTETS[START..END).
Returns (values entries had-crc-p)."
  (let ((had-crc nil) (entries nil))
    (dolist (child (ebml-child-elements-octets octets start end :strict strict))
      (let ((id (ebml-element-id child)))
        (cond ((= id +ebml-id-crc32+) (setf had-crc t))
              ((= id +mkv-id-tag+)
               (push (parse-mkv-tag-entry octets child :strict strict) entries))
              ((= id +ebml-id-void+) nil)
              (strict
               (unsupported-update "Unrecognized child element inside Matroska Tags")))))
    (values (nreverse entries) had-crc)))

(defun mkv-tag-entries-have-track-level-p (all-entries)
  (some (lambda (entry)
          (and (not (mkv-tag-entry-uid-scoped-p entry))
               (eql (mkv-tag-entry-target-type-value entry) 30)))
        all-entries))

(defun mkv-simple-tag-key (st entry has-track-level-p)
  "Canonical property key for SimpleTag ST inside ENTRY, or NIL if non-text/unmapped."
  (when (and (mkv-simple-tag-has-string-p st) (mkv-simple-tag-name st))
    (let ((album-p (mkv-tag-album-target-p entry has-track-level-p)))
      (multiple-value-bind (has-album has-aa has-dn has-dt)
          (if album-p (mkv-tag-sibling-flags entry) (values nil nil nil nil))
        (matroska-tag-name-to-key (mkv-simple-tag-name st)
                                  :album-target-p album-p
                                  :has-album-p has-album
                                  :has-album-artist-p has-aa
                                  :has-disc-number-p has-dn
                                  :has-disc-total-p has-dt)))))

(defun mkv-entry-to-tag-alist (entry has-track-level-p)
  "Decode one recognized global Tag entry into a TagLib tag alist."
  (let ((tags nil))
    (dolist (st (mkv-tag-entry-simple-tags entry))
      (let ((key (mkv-simple-tag-key st entry has-track-level-p)))
        (when key
          (setf tags (add-tag tags key (mkv-simple-tag-value st))))))
    (finish-tags tags)))

(defun merge-mkv-tag-entries (all-entries info-title)
  "Merge all global Tag entries in file order, followed by Info.Title at lower priority."
  (let ((has-track-level-p (mkv-tag-entries-have-track-level-p all-entries))
        (sets nil))
    (dolist (entry all-entries)
      (when (mkv-tag-recognized-global-p entry)
        (let ((alist (mkv-entry-to-tag-alist entry has-track-level-p)))
          (when alist (push alist sets)))))
    (when (and info-title (plusp (length info-title)))
      (push (list (list "TITLE" info-title)) sets))
    (apply #'merge-tag-sets (nreverse sets))))

(defun extract-mkv-track-stats (all-entries audio-track-uid)
  "Extract optional (values encoder bps) from UID-scoped tags targeting AUDIO-TRACK-UID."
  (when (and audio-track-uid (plusp audio-track-uid))
    (let ((encoder nil) (bps nil))
      (dolist (entry all-entries)
        (when (member audio-track-uid (mkv-tag-entry-track-uids entry))
          (dolist (st (mkv-tag-entry-simple-tags entry))
            (when (and (mkv-simple-tag-has-string-p st)
                       (mkv-simple-tag-name st)
                       (mkv-simple-tag-value st)
                       (plusp (length (mkv-simple-tag-value st))))
              (let ((name (string-upcase (mkv-simple-tag-name st))))
                (cond ((and (null encoder) (string= name "ENCODER"))
                       (setf encoder (mkv-simple-tag-value st)))
                      ((and (null bps)
                            (or (string= name "BPS")
                                (and (>= (length name) 4)
                                     (string= name "BPS-" :end1 4))))
                       (let ((parsed (parse-integer (mkv-simple-tag-value st) :junk-allowed t)))
                         (when (and parsed (plusp parsed))
                           (setf bps parsed))))))))))
      (values encoder bps))))

;;; Encoding SimpleTag / Tag / Tags

(defun encode-mkv-simple-tag (name value &key (max-size-width 8))
  (let ((name-bytes (encode-utf-8 name))
        (val-bytes (encode-utf-8 value)))
    (unless (and name-bytes val-bytes)
      (unsupported-update "Tag text is not valid UTF-8" name))
    (ebml-encode-element
     +mkv-id-simple-tag+
     (list (ebml-encode-element +mkv-id-tag-name+ name-bytes :max-size-width max-size-width)
           (ebml-encode-element +mkv-id-tag-string+ val-bytes :max-size-width max-size-width))
     :max-size-width max-size-width)))

(defun encode-mkv-tag-entry (targets-raw other-children-raw simple-tag-octets-list
                             &key (max-size-width 8))
  (let ((parts nil))
    (push (or targets-raw
              (ebml-encode-element +mkv-id-targets+ nil :max-size-width max-size-width))
          parts)
    (dolist (o other-children-raw) (push o parts))
    (dolist (st simple-tag-octets-list) (push st parts))
    (ebml-encode-element +mkv-id-tag+ (nreverse parts) :max-size-width max-size-width)))

(defun encode-mkv-tags-element (tag-octets-list &key (max-size-width 8) (with-crc-p t))
  (ebml-encode-element +mkv-id-tags+ tag-octets-list
                       :max-size-width max-size-width
                       :with-crc-p with-crc-p))

;;; Property-wide tag update planner across all Tags blocks and Info.Title

(defun mkv-entry-key-raw-values (entry key has-track-level-p)
  "Return (values values matched-count) for all SimpleTags in ENTRY mapping to KEY."
  (let ((vals nil) (count 0))
    (dolist (st (mkv-tag-entry-simple-tags entry))
      (when (equal (mkv-simple-tag-key st entry has-track-level-p) key)
        (incf count)
        (push (mkv-simple-tag-value st) vals)))
    (values (nreverse vals) count)))

(defun mkv-tags-patch-satisfied-p (tags-blocks info-title patch)
  "Return T when every entry in PATCH is already exact across all global Tags and Info.Title."
  (let* ((all-entries (loop for block in tags-blocks append (cdr block)))
         (has-track-level-p (mkv-tag-entries-have-track-level-p all-entries))
         (global-entries (remove-if-not #'mkv-tag-recognized-global-p all-entries)))
    (every
     (lambda (patch-entry)
       (let ((key (car patch-entry))
             (desired (cdr patch-entry)))
         (let ((holders nil))
           (dolist (entry global-entries)
             (multiple-value-bind (vals count)
                 (mkv-entry-key-raw-values entry key has-track-level-p)
               (when (plusp count)
                 (push (list entry vals count) holders))))
           (setf holders (nreverse holders))
           (if (string= key "TITLE")
               (cond
                 ((null desired)
                  (and (null info-title) (null holders)))
                 ((= (length desired) 1)
                  (let ((want (first desired)))
                    (and (or (null info-title) (string= info-title want))
                         (cond
                           ((null holders)
                            (and info-title (string= info-title want)))
                           ((= (length holders) 1)
                            (let ((vals (second (first holders)))
                                  (cnt (third (first holders))))
                              (and (= cnt 1) (equal vals desired))))
                           (t nil)))))
                 (t
                  (and (null info-title)
                       (= (length holders) 1)
                       (= (third (first holders)) (length desired))
                       (equal (second (first holders)) desired))))
               (if (null desired)
                   (null holders)
                   (and (= (length holders) 1)
                        (= (third (first holders)) (length desired))
                        (equal (second (first holders)) desired)))))))
     patch)))

(defun apply-mkv-tags-patch (tags-blocks info-title patch &key (max-size-width 8))
  "Apply PATCH across TAGS-BLOCKS (list of (block-id . list-of-mkv-tag-entry)) and INFO-TITLE.
Returns (values changed-p new-info-title info-title-changed-p rebuilt-blocks new-tail-tags-octets)
where REBUILT-BLOCKS is an alist of (block-id . (or nil new-tags-element-body-entries-octets))
for blocks that changed (NIL means delete/void the block), and NEW-TAIL-TAGS-OCTETS is non-NIL
only when no existing Tags block existed and new tags must be created."
  ;; Validate all non-empty replacement keys first so any refusal happens before staging.
  (dolist (entry patch)
    (when (cdr entry)
      (matroska-key-to-tag-name (car entry))))
  (when (or (null patch) (mkv-tags-patch-satisfied-p tags-blocks info-title patch))
    (return-from apply-mkv-tags-patch (values nil info-title nil nil nil)))
  (let* ((all-entries (loop for block in tags-blocks append (cdr block)))
         (has-track-level-p (mkv-tag-entries-have-track-level-p all-entries))
         ;; Track mutable state per block: each entry becomes (cons entry simple-tags-list-or-octets)
         (title-patch (assoc "TITLE" patch :test #'string=))
         (new-info-title info-title)
         (info-title-changed nil)
         ;; Determine if TITLE will be handled purely by Info.Title (single value when Info.Title
         ;; exists and no SimpleTag holds TITLE) or also in Tags.
         (title-in-tags-p
           (and title-patch
                (some (lambda (entry)
                        (and (mkv-tag-recognized-global-p entry)
                             (plusp (nth-value 1 (mkv-entry-key-raw-values entry "TITLE" has-track-level-p)))))
                      all-entries)))
         (tags-patch nil))
    ;; Handle Info.Title policy for TITLE
    (when title-patch
      (let ((desired (cdr title-patch)))
        (cond
          ((null desired)
           (when info-title
             (setf new-info-title nil info-title-changed t))
           (push title-patch tags-patch))
          ((= (length desired) 1)
           (let ((want (first desired)))
             (if info-title
                 (progn
                   (unless (string= info-title want)
                     (setf new-info-title want info-title-changed t))
                   ;; Update Tags only if TITLE already existed in Tags
                   (when title-in-tags-p
                     (push title-patch tags-patch)))
                 ;; No Info.Title: write TITLE to Tags
                 (push title-patch tags-patch))))
          (t
           ;; Multi-value TITLE: remove Info.Title (cannot hold multiple values) and store all in Tags
           (when info-title
             (setf new-info-title nil info-title-changed t))
           (push title-patch tags-patch)))))
    ;; Add all non-TITLE patch entries to tags-patch
    (dolist (entry patch)
      (unless (string= (car entry) "TITLE")
        (push entry tags-patch)))
    (setf tags-patch (nreverse tags-patch))

    ;; Choose the owner (block-index, entry-index) for each non-empty key in tags-patch
    (let* ((num-blocks (length tags-blocks))
           ;; Convert each block's entries into mutable records:
           ;; (list orig-entry changed-p items) where items are (:orig st) or (:new octets)
           (block-states
             (loop for (bid . entries) in tags-blocks
                   collect (list bid
                                 nil ; block-changed-p
                                 (loop for entry in entries
                                       collect (list entry
                                                     nil ; entry-changed-p
                                                     (mapcar (lambda (st) (list :orig st))
                                                             (mkv-tag-entry-simple-tags entry)))))))
           ;; Find primary flat global entry (target-type-value NIL or 30) to receive newly added keys
           (primary-flat-ref nil)
           (new-flat-items nil))
      (block find-primary
        (dolist (bs block-states)
          (dolist (es (third bs))
            (let ((entry (first es)))
              (when (and (mkv-tag-recognized-global-p entry)
                         (not (mkv-tag-album-target-p entry has-track-level-p)))
                (setf primary-flat-ref (cons bs es))
                (return-from find-primary))))))

      ;; Process each key in tags-patch across all global entries
      (dolist (pe tags-patch)
        (let* ((key (car pe))
               (desired (cdr pe))
               (owner-es nil))
          ;; Locate first global entry that already holds KEY (for non-empty replacement)
          (when desired
            (block find-owner
              (dolist (bs block-states)
                (dolist (es (third bs))
                  (let ((entry (first es)))
                    (when (and (mkv-tag-recognized-global-p entry)
                               (plusp (nth-value 1 (mkv-entry-key-raw-values entry key has-track-level-p))))
                      (setf owner-es es)
                      (return-from find-owner))))))
            ;; Otherwise assign to primary flat entry (if one exists)
            (when (and (null owner-es) primary-flat-ref)
              (setf owner-es (cdr primary-flat-ref))))

          ;; Mutate all global entries
          (dolist (bs block-states)
            (dolist (es (third bs))
              (let ((entry (first es)))
                (when (mkv-tag-recognized-global-p entry)
                  (let* ((is-owner (eq es owner-es))
                         (album-p (mkv-tag-album-target-p entry has-track-level-p))
                         (inserted nil)
                         (changed nil)
                         (new-items nil))
                    (dolist (item (third es))
                      (if (and (eq (first item) :orig)
                               (equal (mkv-simple-tag-key (second item) entry has-track-level-p) key))
                          (progn
                            (setf changed t)
                            (when (and is-owner desired (not inserted))
                              (let ((tag-name (matroska-key-to-tag-name key :album-target-p album-p)))
                                (dolist (v desired)
                                  (push (list :new (encode-mkv-simple-tag tag-name v
                                                                          :max-size-width max-size-width))
                                        new-items)))
                              (setf inserted t)))
                          (push item new-items)))
                    (when (and is-owner desired (not inserted))
                      (let ((tag-name (matroska-key-to-tag-name key :album-target-p album-p)))
                        (dolist (v desired)
                          (push (list :new (encode-mkv-simple-tag tag-name v
                                                                  :max-size-width max-size-width))
                                new-items)))
                      (setf changed t))
                    (when changed
                      (setf (second bs) t
                            (second es) t
                            (third es) (nreverse new-items))))))))

          ;; If adding a new key and there was no flat global Tag entry anywhere in the file,
          ;; accumulate into a new flat Tag entry.
          (when (and desired (null owner-es))
            (let ((tag-name (matroska-key-to-tag-name key :album-target-p nil)))
              (dolist (v desired)
                (push (encode-mkv-simple-tag tag-name v :max-size-width max-size-width)
                      new-flat-items))))))

      ;; Rebuild changed blocks and handle any newly created flat Tag entry
      (let ((rebuilt-blocks nil)
            (new-tail-tags nil))
        (setf new-flat-items (nreverse new-flat-items))
        ;; If new-flat-items exist and there is at least one existing Tags block, attach the new Tag
        ;; to the first Tags block; otherwise build a brand-new tail Tags block.
        (when (and new-flat-items (plusp num-blocks))
          (setf (second (first block-states)) t))
        (loop for bs in block-states
              for idx from 0
              when (second bs)
                do (let ((tag-octets nil))
                     (dolist (es (third bs))
                       (let ((orig (first es))
                             (es-changed (second es))
                             (items (third es)))
                         (if (not es-changed)
                             (push (mkv-tag-entry-raw-octets orig) tag-octets)
                             ;; Drop global Tag only when it has no remaining SimpleTags and no other children
                             (when (or items (mkv-tag-entry-other-children-raw orig))
                               (push (encode-mkv-tag-entry
                                      (mkv-tag-entry-targets-raw orig)
                                      (mkv-tag-entry-other-children-raw orig)
                                      (mapcar (lambda (it)
                                                (if (eq (first it) :orig)
                                                    (mkv-simple-tag-raw-octets (second it))
                                                    (second it)))
                                              items)
                                      :max-size-width max-size-width)
                                     tag-octets)))))
                     (when (and (= idx 0) new-flat-items)
                       (push (encode-mkv-tag-entry nil nil new-flat-items
                                                   :max-size-width max-size-width)
                             tag-octets))
                     (setf tag-octets (nreverse tag-octets))
                     (push (cons (first bs) tag-octets) rebuilt-blocks)))
        (when (and new-flat-items (zerop num-blocks))
          (setf new-tail-tags
                (list (encode-mkv-tag-entry nil nil new-flat-items
                                            :max-size-width max-size-width))))
        (values (or info-title-changed rebuilt-blocks new-tail-tags)
                new-info-title
                info-title-changed
                (nreverse rebuilt-blocks)
                new-tail-tags)))))

;;; Attachments (0x1941A469) -> AttachedFile (0x61A7) cover art mapping

(defparameter +mkv-picture-type-stems+
  '((0 . "other")
    (1 . "icon")
    (2 . "other_icon")
    (3 . "cover")
    (4 . "back")
    (5 . "leaflet")
    (6 . "media")
    (7 . "lead_artist")
    (8 . "artist")
    (9 . "conductor")
    (10 . "band")
    (11 . "composer")
    (12 . "lyricist")
    (13 . "recording_location")
    (14 . "during_recording")
    (15 . "during_performance")
    (16 . "screen_capture")
    (17 . "bright_colored_fish")
    (18 . "illustration")
    (19 . "band_logo")
    (20 . "publisher_logo"))
  "Canonical Matroska attachment filename stems for ID3v2 picture types 0..20.")

(defun mkv-stem-starts-with-p (stem prefix)
  (and (>= (length stem) (length prefix))
       (string-equal stem prefix :end1 (length prefix))
       (or (= (length stem) (length prefix))
           (char= (char stem (length prefix)) #\_))))

(defun mkv-picture-type-from-filename (filename)
  "Map a Matroska attachment FileName to an ID3v2 picture type integer 0..20."
  (if (or (null filename) (zerop (length filename)))
      0
      (let* ((dot (position #\. filename :from-end t))
             (stem (string-downcase (if dot (subseq filename 0 dot) filename))))
        (cond
          ;; Check compound/specific names before shorter prefixes
          ((or (string= stem "cover_back") (string= stem "back_cover")
               (mkv-stem-starts-with-p stem "back"))
           4)
          ((or (string= stem "cover_land") (string= stem "small_cover")
               (string= stem "small_cover_land")
               (mkv-stem-starts-with-p stem "cover"))
           3)
          ((mkv-stem-starts-with-p stem "other_icon") 2)
          ((mkv-stem-starts-with-p stem "icon") 1)
          ((mkv-stem-starts-with-p stem "leaflet") 5)
          ((or (mkv-stem-starts-with-p stem "media")
               (string= stem "cd") (string= stem "disc"))
           6)
          ((mkv-stem-starts-with-p stem "lead_artist") 7)
          ((mkv-stem-starts-with-p stem "artist") 8)
          ((mkv-stem-starts-with-p stem "conductor") 9)
          ((mkv-stem-starts-with-p stem "band_logo") 19)
          ((mkv-stem-starts-with-p stem "band") 10)
          ((mkv-stem-starts-with-p stem "composer") 11)
          ((mkv-stem-starts-with-p stem "lyricist") 12)
          ((mkv-stem-starts-with-p stem "recording_location") 13)
          ((mkv-stem-starts-with-p stem "during_recording") 14)
          ((mkv-stem-starts-with-p stem "during_performance") 15)
          ((mkv-stem-starts-with-p stem "screen_capture") 16)
          ((mkv-stem-starts-with-p stem "bright_colored_fish") 17)
          ((mkv-stem-starts-with-p stem "illustration") 18)
          ((mkv-stem-starts-with-p stem "publisher_logo") 20)
          (t 0)))))

(defun mkv-image-mime-p (mime)
  (and (stringp mime)
       (>= (length mime) 6)
       (string-equal mime "image/" :end1 6)))

(defun mkv-extension-for-mime (mime)
  (let ((lower (string-downcase mime)))
    (cond ((or (string= lower "image/jpeg") (string= lower "image/jpg")) ".jpg")
          ((string= lower "image/png") ".png")
          ((string= lower "image/gif") ".gif")
          ((string= lower "image/bmp") ".bmp")
          ((string= lower "image/webp") ".webp")
          (t ".img"))))

(defstruct mkv-attachment
  start
  end
  file-name
  media-type
  description
  uid
  data-offset
  data-size
  image-p)

(defun parse-mkv-attachments-source (source data-start data-end &key (max-id-width 4) (max-size-width 8) strict)
  "Scan an Attachments (0x1941A469) element directly from SOURCE without copying FileData into memory.
Returns (values attachments had-crc-p)."
  (let ((offset data-start) (attachments nil) (had-crc nil))
    (loop while (< offset data-end)
          do (let ((child (ebml-read-header-source source offset data-end
                                                   :max-id-width max-id-width
                                                   :max-size-width max-size-width)))
               (when (ebml-element-unknown-p child)
                 (malformed "Unknown-size child inside Matroska Attachments"))
               (when (> (ebml-element-end child) data-end)
                 (malformed "Child extends past Matroska Attachments"))
               (let ((id (ebml-element-id child)))
                 (cond
                   ((= id +ebml-id-crc32+) (setf had-crc t))
                   ((= id +ebml-id-void+) nil)
                   ((= id +mkv-id-attached-file+)
                    (let ((af-off (ebml-element-data-start child))
                          (af-end (ebml-element-end child))
                          (fname nil) (mime nil) (desc nil) (uid nil)
                          (d-off nil) (d-size 0))
                      (loop while (< af-off af-end)
                            do (let ((sub (ebml-read-header-source source af-off af-end
                                                                   :max-id-width max-id-width
                                                                   :max-size-width max-size-width)))
                                 (when (ebml-element-unknown-p sub)
                                   (malformed "Unknown-size child inside AttachedFile"))
                                 (when (> (ebml-element-end sub) af-end)
                                   (malformed "Child extends past AttachedFile"))
                                 (let ((sid (ebml-element-id sub))
                                       (sds (ebml-element-data-start sub))
                                       (sde (ebml-element-end sub)))
                                   (cond
                                     ((= sid +mkv-id-file-data+)
                                      (setf d-off sds d-size (- sde sds)))
                                     ((= sid +mkv-id-file-name+)
                                      (let ((b (read-octets source sds (- sde sds))))
                                        (setf fname (ebml-string b 0 (length b) :utf-8))))
                                     ((= sid +mkv-id-file-media-type+)
                                      (let ((b (read-octets source sds (- sde sds))))
                                        (setf mime (ebml-string b 0 (length b) :latin-1))))
                                     ((= sid +mkv-id-file-description+)
                                      (let ((b (read-octets source sds (- sde sds))))
                                        (setf desc (ebml-string b 0 (length b) :utf-8))))
                                     ((= sid +mkv-id-file-uid+)
                                      (let ((b (read-octets source sds (- sde sds))))
                                        (setf uid (ebml-uint b 0 (length b)))))))
                                 (setf af-off (ebml-element-end sub))))
                      (push (make-mkv-attachment
                             :start (ebml-element-start child)
                             :end (ebml-element-end child)
                             :file-name fname
                             :media-type mime
                             :description desc
                             :uid uid
                             :data-offset d-off
                             :data-size d-size
                             :image-p (and (mkv-image-mime-p mime)
                                           d-off
                                           (plusp d-size)))
                            attachments)))
                   (strict
                    (unsupported-update "Unrecognized child element inside Matroska Attachments"))))
               (setf offset (ebml-element-end child))))
    (values (nreverse attachments) had-crc)))

(defun mkv-attachment-to-picture (att)
  (%make-picture :type (mkv-picture-type-from-filename (mkv-attachment-file-name att))
                 :mime-type (mkv-attachment-media-type att)
                 :description (let ((d (mkv-attachment-description att)))
                                (and d (plusp (length d)) d))
                 :offset (mkv-attachment-data-offset att)
                 :size (mkv-attachment-data-size att)))

(defun mkv-generate-file-uid (index filename mime data used-uids)
  "Generate a deterministic non-zero 64-bit FileUID not colliding with USED-UIDS."
  (let* ((seed-octets (concatenate-octets
                       (list (ebml-encode-uint (1+ index) 4)
                             (encode-utf-8 filename)
                             (encode-utf-8 mime)
                             (subseq data 0 (min 256 (length data))))))
         (lo (crc32-ieee seed-octets))
         (prefix (make-array 3 :element-type '(unsigned-byte 8)
                             :initial-contents '(#x4d #x4b #x56)))
         (hi (crc32-ieee (concatenate-octets (list prefix seed-octets))))
         (uid (logior (ash (if (zerop hi) 1 hi) 32) lo)))
    (loop while (or (zerop uid) (member uid used-uids :test #'=))
          do (setf uid (logand (1+ uid) #xffffffffffffffff))
             (when (zerop uid) (setf uid 1)))
    uid))

(defun encode-mkv-attached-file (pic filename uid &key (max-size-width 8))
  (let* ((mime (picture-mime-type pic))
         (desc (picture-description pic))
         (data (picture-data pic))
         (parts nil))
    (when (and desc (plusp (length desc)))
      (let ((desc-bytes (encode-utf-8 desc)))
        (unless desc-bytes (unsupported-update "Picture description is not valid UTF-8" "PICTURE"))
        (push (ebml-encode-element +mkv-id-file-description+ desc-bytes :max-size-width max-size-width)
              parts)))
    (push (ebml-encode-element +mkv-id-file-name+ (encode-utf-8 filename) :max-size-width max-size-width)
          parts)
    (push (ebml-encode-element +mkv-id-file-media-type+ (encode-utf-8 mime) :max-size-width max-size-width)
          parts)
    (push (ebml-encode-element +mkv-id-file-data+ data :max-size-width max-size-width)
          parts)
    (push (ebml-encode-element +mkv-id-file-uid+ (ebml-encode-uint uid 8) :max-size-width max-size-width)
          parts)
    (ebml-encode-element +mkv-id-attached-file+ (nreverse parts) :max-size-width max-size-width)))

(defun build-mkv-picture-attached-files (pictures used-uids &key (max-size-width 8))
  "Validate and encode PICTURES as a list of AttachedFile octet vectors."
  (let ((type-counts (make-hash-table :test 'eql))
        (uids (copy-list used-uids))
        (out nil))
    (loop for pic in pictures
          for index from 0
          do (let ((mime (picture-mime-type pic))
                   (type (picture-type pic)))
               (unless (mkv-image-mime-p mime)
                 (unsupported-update
                  "Matroska embedded artwork requires an image/* MIME type"
                  "PICTURE"))
               (let* ((stem (or (cdr (assoc type +mkv-picture-type-stems+)) "other"))
                      (count (incf (gethash type type-counts 0)))
                      (ext (mkv-extension-for-mime mime))
                      (filename (if (= count 1)
                                    (concatenate 'string stem ext)
                                    (format nil "~A_~D~A" stem count ext)))
                      (uid (mkv-generate-file-uid index filename mime (picture-data pic) uids)))
                 (push uid uids)
                 (push (encode-mkv-attached-file pic filename uid :max-size-width max-size-width) out))))
    (nreverse out)))
