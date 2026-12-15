;;; Container-level writing for ASF (WMA1, WMA2, WMA Pro, WMA Lossless, and WMA Voice): strict
;;; layout validation, Header Extension and Header padding reuse or resizing, and File Properties
;;; File Size updates.
(in-package #:tagsmith)

(defparameter +asf-data+ (guid "75B22636-668E-11CF-A6D9-00AA0062CE6C"))
(defparameter +asf-padding+ (guid "1806D474-CADF-4509-A4BA-9AABCB96AAE8"))
(defparameter +asf-header-ext-reserved1+ (guid "ABD3D211-A9BA-11CF-8EE6-00C00C205365"))

(defparameter +asf-index-guids+
  (list (guid "33000890-E5B1-11CF-89F4-00A0C90349CB") ; Simple Index
        (guid "D6E229D3-35DA-11D1-9034-00A0C90349BE") ; Index
        (guid "FEB103F8-12AD-4C64-840F-2A1D2F7AD48C") ; Media Object Index
        (guid "3CB73FD0-0C4A-4803-953D-EDF7B6228F0C")) ; Timecode Index
  "Top-level ASF index objects permitted after Data Object (all use packet/Data-relative offsets).")

(defparameter +asf-drm-guids+
  (list (guid "2211B3FB-BD23-11D2-B4B7-00A0C955FC6E") ; Content Encryption
        (guid "298AE614-2622-4C17-B935-DAE07EE9289C") ; Extended Content Encryption
        (guid "2211B3FC-BD23-11D2-B4B7-00A0C955FC6E") ; Digital Signature
        (guid "43058533-6981-49E6-9B74-AD12CB86D58C")) ; Advanced Content Encryption
  "ASF protection, encryption, and digital signature objects that keep a file read-only.")

(defun asf-guid-member-p (octets offset guids)
  (some (lambda (g) (guid-at-p octets offset g)) guids))

(defstruct asf-raw-object
  "A strictly validated ASF object inside Header or Header Extension."
  kind start end parsed)

(defstruct asf-header-ext-parsed
  "Strictly parsed Header Extension Object."
  start end reserved1 reserved2 children)

(defstruct asf-write-layout
  "Strictly validated ASF file layout."
  header-size
  children
  file-properties
  meta-objects)

(defun parse-strict-asf-header-extension (source obj-start obj-end)
  (when (< (- obj-end obj-start) 46)
    (malformed "Truncated ASF Header Extension Object"))
  (let* ((ext-hdr (read-octets source (+ obj-start 24) 22))
         (reserved1 (subseq ext-hdr 0 16))
         (reserved2 (u16le ext-hdr 16))
         (data-size (u32le ext-hdr 18))
         (data-start (+ obj-start 46))
         (data-end (+ data-start data-size)))
    (unless (= data-end obj-end)
      (malformed "ASF Header Extension data size does not match object size"))
    (let ((offset data-start)
          (children nil)
          (meta-objects nil))
      (loop while (< offset data-end)
            do (when (> (+ offset 24) data-end)
                 (malformed "Truncated sub-object inside ASF Header Extension"))
               (let* ((hdr (read-octets source offset 24))
                      (size (u64le hdr 16))
                      (sub-end (+ offset size)))
                 (when (or (< size 24) (> sub-end data-end))
                   (malformed "Invalid sub-object size inside ASF Header Extension"))
                 (when (asf-guid-member-p hdr 0 +asf-drm-guids+)
                   (unsupported-update "Encrypted or protected ASF files are not supported"))
                 (cond
                   ((guid-at-p hdr 0 +asf-metadata+)
                    (let ((parsed (parse-strict-asf-metadata source offset sub-end :metadata)))
                      (push parsed meta-objects)
                      (push (make-asf-raw-object :kind :metadata :start offset :end sub-end :parsed parsed)
                            children)))
                   ((guid-at-p hdr 0 +asf-metadata-library+)
                    (let ((parsed (parse-strict-asf-metadata source offset sub-end :metadata-library)))
                      (push parsed meta-objects)
                      (push (make-asf-raw-object :kind :metadata-library :start offset :end sub-end :parsed parsed)
                            children)))
                   ((guid-at-p hdr 0 +asf-padding+)
                    (push (make-asf-raw-object :kind :padding :start offset :end sub-end) children))
                   (t
                    (push (make-asf-raw-object :kind :other :start offset :end sub-end) children)))
                 (setf offset sub-end)))
      (values (make-asf-header-ext-parsed :start obj-start :end obj-end
                                          :reserved1 reserved1 :reserved2 reserved2
                                          :children (nreverse children))
              (nreverse meta-objects)))))

(defun validate-asf-file-properties (source obj-start obj-end)
  (unless (= (- obj-end obj-start) 104)
    (malformed "Invalid ASF File Properties Object size"))
  (let* ((body (read-octets source (+ obj-start 24) 80))
         (flags (u32le body 64)))
    (when (logbitp 0 flags)
      (unsupported-update "Broadcast/live ASF files are not supported"))))

(defun validate-asf-stream-properties (source obj-start obj-end)
  (let ((content (+ obj-start 24)))
    (when (< (- obj-end content) 70)
      (malformed "Truncated ASF Stream Properties Object"))
    (let* ((head (read-octets source content 56))
           (ts-len (u32le head 40))
           (ec-len (u32le head 44))
           (flags (u16le head 48))
           (codec (u16le head 54)))
      (unless (guid-at-p head 0 +asf-audio-media+)
        (unsupported-update "Only audio-only ASF files are supported"))
      (when (logbitp 15 flags)
        (unsupported-update "Encrypted ASF streams are not supported"))
      (when (> (+ content 54 ts-len ec-len) obj-end)
        (malformed "Truncated ASF Stream Properties type-specific data"))
      (unless (member codec '(#x0160 #x0161 #x0162 #x0163 #x000a))
        (unsupported-update (format nil "ASF audio codec #x~4,'0X is not supported for writing" codec))))))

(defun validate-asf-post-header (source header-size)
  (let ((total (source-size source))
        (offset header-size)
        (seen-data nil))
    (when (>= offset total)
      (malformed "ASF file is missing a Data Object"))
    (loop while (< offset total)
          do (when (> (+ offset 24) total)
               (malformed "Truncated top-level ASF object"))
             (let* ((hdr (read-octets source offset 24))
                    (size (u64le hdr 16))
                    (next (+ offset size)))
               (when (or (< size 24) (> next total))
                 (malformed "Invalid top-level ASF object size"))
               (cond
                 ((guid-at-p hdr 0 +asf-data+)
                  (when seen-data
                    (unsupported-update "Multiple ASF Data Objects are not supported"))
                  (when (< size 50)
                    (malformed "Truncated ASF Data Object"))
                  (setf seen-data t))
                 ((not seen-data)
                  (malformed "ASF Data Object must immediately follow Header Object"))
                 ((asf-guid-member-p hdr 0 +asf-index-guids+))
                 (t
                  (unsupported-update "Unrecognized top-level ASF object after Data Object")))
               (setf offset next)))
    (unless seen-data
      (malformed "ASF file is missing a Data Object"))))

(defun parse-strict-asf-layout (source)
  (let ((total (source-size source)))
    (when (< total 30)
      (malformed "Truncated ASF Header Object"))
    (let* ((head (read-octets source 0 30))
           (header-size (u64le head 16))
           (count (u32le head 24))
           (r1 (u8 head 28))
           (r2 (u8 head 29)))
      (unless (guid-at-p head 0 +asf-header+)
        (malformed "Invalid ASF Header Object GUID"))
      (unless (and (= r1 1) (= r2 2))
        (malformed "Invalid ASF Header Object reserved bytes"))
      (when (or (< header-size 30) (> header-size total))
        (malformed "Invalid ASF Header Object size"))
      (let ((offset 30)
            (children nil)
            (meta-objects nil)
            (file-props nil)
            (stream-count 0))
        (loop repeat count
              do (when (> (+ offset 24) header-size)
                   (malformed "Truncated child object inside ASF Header"))
                 (let* ((hdr (read-octets source offset 24))
                        (size (u64le hdr 16))
                        (child-end (+ offset size)))
                   (when (or (< size 24) (> child-end header-size))
                     (malformed "Invalid child object size inside ASF Header"))
                   (when (asf-guid-member-p hdr 0 +asf-drm-guids+)
                     (unsupported-update "Encrypted or protected ASF files are not supported"))
                   (cond
                     ((guid-at-p hdr 0 +asf-file-properties+)
                      (when file-props
                        (malformed "Duplicate ASF File Properties Object"))
                      (validate-asf-file-properties source offset child-end)
                      (let ((obj (make-asf-raw-object :kind :file-properties :start offset :end child-end)))
                        (setf file-props obj)
                        (push obj children)))
                     ((guid-at-p hdr 0 +asf-stream-properties+)
                      (incf stream-count)
                      (when (> stream-count 1)
                        (unsupported-update "Multi-stream ASF files are not supported"))
                      (validate-asf-stream-properties source offset child-end)
                      (push (make-asf-raw-object :kind :stream-properties :start offset :end child-end) children))
                     ((guid-at-p hdr 0 +asf-content-description+)
                      (let ((parsed (parse-strict-asf-content-description source offset child-end)))
                        (push parsed meta-objects)
                        (push (make-asf-raw-object :kind :content-description :start offset :end child-end
                                                   :parsed parsed)
                              children)))
                     ((guid-at-p hdr 0 +asf-extended-content-description+)
                      (let ((parsed (parse-strict-asf-ecd source offset child-end)))
                        (push parsed meta-objects)
                        (push (make-asf-raw-object :kind :ecd :start offset :end child-end :parsed parsed)
                              children)))
                     ((guid-at-p hdr 0 +asf-header-extension+)
                      (multiple-value-bind (ext-parsed ext-metas)
                          (parse-strict-asf-header-extension source offset child-end)
                        (dolist (m ext-metas) (push m meta-objects))
                        (push (make-asf-raw-object :kind :header-extension :start offset :end child-end
                                                   :parsed ext-parsed)
                              children)))
                     ((guid-at-p hdr 0 +asf-padding+)
                      (push (make-asf-raw-object :kind :padding :start offset :end child-end) children))
                     (t
                      (push (make-asf-raw-object :kind :other :start offset :end child-end) children)))
                   (setf offset child-end)))
        (unless (= offset header-size)
          (malformed "ASF Header Object child count does not match Header size"))
        (unless file-props
          (malformed "ASF file is missing a File Properties Object"))
        (unless (= stream-count 1)
          (malformed "ASF file is missing a Stream Properties Object"))
        (validate-asf-post-header source header-size)
        (make-asf-write-layout :header-size header-size
                               :children (nreverse children)
                               :file-properties file-props
                               :meta-objects (nreverse meta-objects))))))

;;; Padding adjustment and container assembly

(defun asf-padding-bytes (total-size)
  "Build a zero-filled ASF Padding Object of exact TOTAL-SIZE (>= 24) octets."
  (let ((out (make-array total-size :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace out +asf-padding+ :start1 0)
    (store-u64le out 16 total-size)
    out))

(defun adjust-asf-padding-entries (entries old-total-size header-overhead)
  "ENTRIES is a list of (:padding orig-size) or (:segments seg-list) items.
If a :padding entry exists (last one is adjusted), keep the container at OLD-TOTAL-SIZE when
the delta fits in that padding (or shrinks within max(P, 4096)); otherwise drop that padding
object (or keep P on huge shrinkage). Returns (values final-segment-lists count total-size)."
  (let* ((last-pad-index (position :padding entries :key #'first :from-end t)))
    (if (null last-pad-index)
        (let* ((seg-lists (mapcar #'second entries))
               (size (+ header-overhead (loop for s in seg-lists sum (update-segments-length s)))))
          (values seg-lists (length seg-lists) size))
        (let* ((pad-size (second (nth last-pad-index entries)))
               (non-pad-size
                 (loop for entry in entries
                       for i from 0
                       unless (= i last-pad-index)
                         sum (if (eq (first entry) :padding)
                                 (second entry)
                                 (update-segments-length (second entry)))))
               (target-pad (- old-total-size header-overhead non-pad-size))
               (new-pad-size
                 (cond
                   ((= target-pad 0) 0)
                   ((and (>= target-pad 24) (<= target-pad (max pad-size 4096))) target-pad)
                   ((> target-pad (max pad-size 4096)) pad-size)
                   (t 0)))
               (seg-lists nil))
          (loop for entry in entries
                for i from 0
                do (cond
                     ((= i last-pad-index)
                      (when (plusp new-pad-size)
                        (push (list (asf-padding-bytes new-pad-size)) seg-lists)))
                     ((eq (first entry) :padding)
                      (push (list (asf-padding-bytes (second entry))) seg-lists))
                     (t
                      (push (second entry) seg-lists))))
          (setf seg-lists (nreverse seg-lists))
          (let ((total (+ header-overhead (loop for s in seg-lists sum (update-segments-length s)))))
            (values seg-lists (length seg-lists) total))))))

(defun build-asf-header-extension-segments (reserved1 reserved2 sub-seg-lists)
  (let* ((data-size (loop for s in sub-seg-lists sum (update-segments-length s)))
         (total-size (+ 46 data-size)))
    (when (> data-size #xffffffff)
      (unsupported-update "ASF Header Extension exceeds 32-bit data size limit"))
    (let ((hdr (make-array 46 :element-type '(unsigned-byte 8))))
      (replace hdr +asf-header-extension+ :start1 0)
      (store-u64le hdr 16 total-size)
      (replace hdr reserved1 :start1 24)
      (store-u16le hdr 40 reserved2)
      (store-u32le hdr 42 data-size)
      (cons hdr (loop for segs in sub-seg-lists append segs)))))

(defun asf-header-ext-needs-edit-p (ext-parsed all-changed-keys create-mlo-p)
  (or create-mlo-p
      (some (lambda (child)
              (and (member (asf-raw-object-kind child) '(:metadata :metadata-library))
                   (some (lambda (rec)
                           (and (asf-attr-record-key rec)
                                (gethash (asf-attr-record-key rec) all-changed-keys)))
                         (asf-attr-object-records (asf-raw-object-parsed child)))))
            (asf-header-ext-parsed-children ext-parsed))))

(defun rebuild-asf-header-extension (ext-parsed all-changed-keys mlo-targets primary-mlo-used-p)
  "Rebuild a Header Extension Object, returning (values segments primary-mlo-used-p)."
  (let* ((has-mlo-child (some (lambda (c) (eq (asf-raw-object-kind c) :metadata-library))
                              (asf-header-ext-parsed-children ext-parsed)))
         (create-mlo-here (and mlo-targets (not primary-mlo-used-p) (not has-mlo-child))))
    (unless (or (asf-header-ext-needs-edit-p ext-parsed all-changed-keys create-mlo-here)
                (and mlo-targets (not primary-mlo-used-p) has-mlo-child))
      (return-from rebuild-asf-header-extension
        (values (list (source-range (asf-header-ext-parsed-start ext-parsed)
                                    (asf-header-ext-parsed-end ext-parsed)))
                primary-mlo-used-p)))
    (let ((entries nil)
          (used primary-mlo-used-p))
      (dolist (child (asf-header-ext-parsed-children ext-parsed))
        (case (asf-raw-object-kind child)
          (:metadata
           (let ((segs (build-asf-attr-object-segments
                        (asf-raw-object-parsed child) all-changed-keys nil nil :metadata)))
             (when segs (push (list :segments segs) entries))))
          (:metadata-library
           (let* ((is-primary (not used))
                  (segs (build-asf-attr-object-segments
                         (asf-raw-object-parsed child) all-changed-keys
                         (when is-primary mlo-targets) is-primary :metadata-library)))
             (when is-primary (setf used t))
             (when segs (push (list :segments segs) entries))))
          (:padding
           (push (list :padding (- (asf-raw-object-end child) (asf-raw-object-start child)))
                 entries))
          (otherwise
           (push (list :segments (list (source-range (asf-raw-object-start child)
                                                     (asf-raw-object-end child))))
                 entries))))
      (when (and mlo-targets (not used))
        (setf used t)
        (let ((segs (build-asf-attr-object-segments nil all-changed-keys mlo-targets t :metadata-library)))
          (when segs (push (list :segments segs) entries))))
      (multiple-value-bind (sub-seg-lists count total)
          (adjust-asf-padding-entries (nreverse entries)
                                      (- (asf-header-ext-parsed-end ext-parsed)
                                         (asf-header-ext-parsed-start ext-parsed))
                                      46)
        (declare (ignore count total))
        (values (build-asf-header-extension-segments
                 (asf-header-ext-parsed-reserved1 ext-parsed)
                 (asf-header-ext-parsed-reserved2 ext-parsed)
                 sub-seg-lists)
                used)))))

(defun patched-asf-file-properties (source fp-obj new-total-size)
  (let ((bytes (copy-seq (read-octets source (asf-raw-object-start fp-obj) 104))))
    (store-u64le bytes (+ 24 16) new-total-size)
    bytes))

(defun plan-asf-tag-update (source file patch &optional pictures pictures-supplied-p)
  (declare (ignore file))
  ;; Validate patch keys, values, and pictures before layout work so unsupported edits refuse cleanly
  (let ((validated (loop for entry in patch
                         collect (cons entry (validate-asf-patch-entry (car entry) (cdr entry)))))
        (pic-spec (when pictures-supplied-p (validate-asf-pictures pictures))))
    (let* ((layout (parse-strict-asf-layout source))
           (meta-objects (asf-write-layout-meta-objects layout))
           (changed (remove-if (lambda (pair)
                                 (asf-key-satisfied-p meta-objects (caar pair) (cdar pair)))
                               validated))
           (pics-changed-p (and pictures-supplied-p
                                (not (asf-pictures-satisfied-p source meta-objects pictures)))))
      (unless (or changed pics-changed-p)
        (return-from plan-asf-tag-update nil))
      (let ((all-changed-keys (make-hash-table :test 'equal))
            (cd-targets (make-hash-table :test 'equal))
            (cd-has-nonempty nil)
            (ecd-targets nil)
            (mlo-targets nil))
        (dolist (pair changed)
          (let* ((entry (car pair))
                 (key (car entry))
                 (spec (cdr pair)))
            (setf (gethash key all-changed-keys) t)
            (cond
              ((null spec)
               (when (asf-content-description-slot key)
                 (setf (gethash key cd-targets) nil)))
              ((eq (getf spec :kind) :content-description)
               (setf (gethash key cd-targets) (getf spec :encoded)
                     cd-has-nonempty t))
              ((eq (getf spec :kind) :ecd)
               (push (cons key spec) ecd-targets))
              ((eq (getf spec :kind) :metadata-library)
               (push (cons key spec) mlo-targets)))))
        (when pics-changed-p
          (setf (gethash :picture all-changed-keys) t)
          (when pic-spec
            (if (eq (getf pic-spec :kind) :ecd)
                (push (cons :picture pic-spec) ecd-targets)
                (push (cons :picture pic-spec) mlo-targets))))
        (setf ecd-targets (nreverse ecd-targets)
              mlo-targets (nreverse mlo-targets))
        (let ((entries nil)
              (cd-used nil)
              (ecd-used nil)
              (mlo-used nil)
              (fp-marker (gensym "FP")))
          (dolist (child (asf-write-layout-children layout))
            (case (asf-raw-object-kind child)
              (:file-properties
               (push (list :segments (list fp-marker)) entries))
              (:content-description
               (let* ((is-primary (not cd-used))
                      (segs (build-asf-cd-segments (asf-raw-object-parsed child) cd-targets is-primary)))
                 (when is-primary (setf cd-used t))
                 (when segs (push (list :segments segs) entries))))
              (:ecd
               (let* ((is-primary (not ecd-used))
                      (segs (build-asf-attr-object-segments
                             (asf-raw-object-parsed child) all-changed-keys
                             (when is-primary ecd-targets) is-primary :ecd)))
                 (when is-primary (setf ecd-used t))
                 (when segs (push (list :segments segs) entries))))
              (:header-extension
               (multiple-value-bind (segs new-mlo-used)
                   (rebuild-asf-header-extension (asf-raw-object-parsed child)
                                                 all-changed-keys mlo-targets mlo-used)
                 (setf mlo-used new-mlo-used)
                 (push (list :segments segs) entries)))
              (:padding
               (push (list :padding (- (asf-raw-object-end child) (asf-raw-object-start child)))
                     entries))
              (otherwise
               (push (list :segments (list (source-range (asf-raw-object-start child)
                                                         (asf-raw-object-end child))))
                     entries))))
          ;; Create missing metadata objects if needed (inserted before trailing padding)
          (let ((additions nil))
            (when (and cd-has-nonempty (not cd-used))
              (let ((segs (build-asf-cd-segments nil cd-targets t)))
                (when segs (push (list :segments segs) additions))))
            (when (and ecd-targets (not ecd-used))
              (let ((segs (build-asf-attr-object-segments nil all-changed-keys ecd-targets t :ecd)))
                (when segs (push (list :segments segs) additions))))
            (when (and mlo-targets (not mlo-used))
              (let ((mlo-segs (build-asf-attr-object-segments nil all-changed-keys mlo-targets t :metadata-library)))
                (when mlo-segs
                  (push (list :segments (build-asf-header-extension-segments
                                         +asf-header-ext-reserved1+ 6 (list mlo-segs)))
                        additions))))
            (setf entries (nreverse entries))
            (when additions
              (setf additions (nreverse additions))
              (let ((last-pad (position :padding entries :key #'first :from-end t)))
                (if last-pad
                    (setf entries (append (subseq entries 0 last-pad) additions (subseq entries last-pad)))
                    (setf entries (append entries additions))))))
          ;; Replace fp-marker temporarily with a 104-byte source-range for sizing, then patch FileSize
          (let* ((fp-obj (asf-write-layout-file-properties layout))
                 (sized-entries
                   (mapcar (lambda (entry)
                             (if (and (eq (first entry) :segments) (eq (first (second entry)) fp-marker))
                                 (list :segments (list (source-range (asf-raw-object-start fp-obj)
                                                                     (asf-raw-object-end fp-obj))))
                                 entry))
                           entries)))
            (multiple-value-bind (child-seg-lists child-count new-header-size)
                (adjust-asf-padding-entries sized-entries (asf-write-layout-header-size layout) 30)
              (let* ((old-header-size (asf-write-layout-header-size layout))
                     (new-total-size (+ new-header-size (- (source-size source) old-header-size)))
                     (patched-fp (patched-asf-file-properties source fp-obj new-total-size))
                     (hdr-prefix (make-array 30 :element-type '(unsigned-byte 8))))
                (replace hdr-prefix +asf-header+ :start1 0)
                (store-u64le hdr-prefix 16 new-header-size)
                (store-u32le hdr-prefix 24 child-count)
                (setf (aref hdr-prefix 28) 1
                      (aref hdr-prefix 29) 2)
                (let ((fp-start (asf-raw-object-start fp-obj))
                      (fp-end (asf-raw-object-end fp-obj))
                      (out (list hdr-prefix)))
                  (dolist (segs child-seg-lists)
                    (dolist (seg segs)
                      (if (and (typep seg 'source-range)
                               (= (source-range-start seg) fp-start)
                               (= (source-range-end seg) fp-end))
                          (push patched-fp out)
                          (push seg out))))
                  (push (source-range old-header-size (source-size source)) out)
                  (nreverse out))))))))))
