;;; Matroska (.mka, .mkv) and WebM (.webm) container writer.
;;; Supports zero-shift in-place/Void/tail updates when Clusters do not move, and exact
;;; fixed-point Segment shifting with SeekHead and Cues (CueClusterPosition / CueRefCluster)
;;; relocation when SeekHead or Info must grow. Streams Cluster payloads via SOURCE-RANGE.
(in-package #:tagsmith)

;;; Strict Info parser/rebuilder for writing

(defun parse-mkv-info-for-write (octets start end)
  "Strictly parse Info body OCTETS[START..END).
Returns (values title preserved-children-octets title-insert-index had-crc-p)."
  (let ((had-crc nil)
        (title nil)
        (title-count 0)
        (title-insert-index nil)
        (other-children nil))
    (dolist (child (ebml-child-elements-octets octets start end :strict t))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (cond
          ((= id +ebml-id-crc32+)
           (setf had-crc t))
          ((= id +mkv-id-title+)
           (incf title-count)
           (unless title-insert-index
             (setf title-insert-index (length other-children)))
           (unless title
             (let ((s (ebml-string octets ds de :utf-8)))
               (when (plusp (length s)) (setf title s)))))
          (t
           (push (subseq octets (ebml-element-start child) de) other-children)))))
    (values title
            (nreverse other-children)
            (or title-insert-index (length other-children))
            had-crc
            (> title-count 1))))

(defun build-mkv-info-body (preserved-children insert-index new-title &key (max-size-width 8))
  "Build Info child octets list with NEW-TITLE (or omitted if NIL) at INSERT-INDEX."
  (let ((title-el (when new-title
                    (let ((bytes (encode-utf-8 new-title)))
                      (unless bytes
                        (unsupported-update "TITLE is not valid UTF-8" "TITLE"))
                      (ebml-encode-element +mkv-id-title+ bytes :max-size-width max-size-width))))
        (out nil)
        (idx 0))
    (dolist (child preserved-children)
      (when (and title-el (= idx insert-index))
        (push title-el out))
      (push child out)
      (incf idx))
    (when (and title-el (>= insert-index idx))
      (push title-el out))
    (nreverse out)))

;;; SeekHead builder

(defun encode-mkv-seek-head-body (entries &key (max-size-width 8))
  "Encode SeekHead body from list of (element-id . segment-relative-position)."
  (loop for (eid . pos) in entries
        collect (ebml-encode-element
                 +mkv-id-seek+
                 (list (ebml-encode-element +mkv-id-seek-id+ (ebml-encode-id eid)
                                            :max-size-width max-size-width)
                       (ebml-encode-element +mkv-id-seek-position+ (ebml-encode-uint pos 1)
                                            :max-size-width max-size-width))
                 :max-size-width max-size-width)))

;;; Streaming CRC-32 helpers for Segment-level and Cluster-level CRC-32 recomputation

(defun ebml-make-crc32-from-value (crc)
  "Build a 6-byte EBML CRC-32 element (0xBF 0x84 <u32le>) from integer CRC."
  (let ((out (make-array 6 :element-type '(unsigned-byte 8))))
    (setf (aref out 0) +ebml-id-crc32+
          (aref out 1) #x84)
    (store-u32le out 2 crc)
    out))

(defun crc32-ieee-update-segments (source segments)
  "Compute the IEEE CRC-32 across SEGMENTS (octets and source-range objects) in bounded chunks."
  (let ((crc #xffffffff)
        (chunk-size (* 256 1024)))
    (dolist (seg segments)
      (etypecase seg
        (octets
         (setf crc (crc32-ieee-update crc seg 0 (length seg))))
        (source-range
         (loop with end = (source-range-end seg)
               for offset from (source-range-start seg) below end by chunk-size
               for len = (min chunk-size (- end offset))
               do (let ((buf (read-octets source offset len)))
                    (setf crc (crc32-ieee-update crc buf 0 (length buf))))))))
    (logxor crc #xffffffff)))

(defun plan-subrange-replacements (start end replacements)
  "Apply REPLACEMENTS falling within [START..END) to produce ordered octets/source-range segments."
  (let ((relevant (sort (remove-if-not (lambda (r)
                                         (and (>= (source-replacement-start r) start)
                                              (<= (source-replacement-end r) end)))
                                       (copy-list replacements))
                        #'< :key #'source-replacement-start))
        (cursor start)
        (segments nil))
    (dolist (r relevant)
      (let ((rs (source-replacement-start r))
            (re (source-replacement-end r)))
        (when (< cursor rs)
          (push (source-range cursor rs) segments))
        (dolist (seg (source-replacement-segments r))
          (push seg segments))
        (setf cursor re)))
    (when (< cursor end)
      (push (source-range cursor end) segments))
    (nreverse segments)))

;;; Cluster header inspection and Position / PrevSize / CRC-32 relocation (for Mode 2 shifting)

(defstruct mkv-cluster-meta
  element
  had-crc-p
  has-position-p
  has-prev-size-p
  leading-children
  blocks-start
  tail-len)

(defun inspect-mkv-cluster-header (source cluster max-id-width max-size-width)
  "Inspect leading non-block metadata elements of CLUSTER without reading its block payload."
  (let* ((ds (ebml-element-data-start cluster))
         (de (ebml-element-end cluster))
         (off ds)
         (had-crc nil)
         (has-pos nil)
         (has-prev nil)
         (children nil))
    (loop while (< off de)
          do (let ((el (ebml-read-header-source source off de
                                                :max-id-width max-id-width
                                                :max-size-width max-size-width)))
               (when (or (ebml-element-unknown-p el) (> (ebml-element-end el) de))
                 (malformed "Truncated or unknown-size child element in Matroska Cluster"))
               (let ((id (ebml-element-id el))
                     (el-end (ebml-element-end el)))
                 ;; Stop at the first block/data element
                 (when (member id '(#xA3 #xA0 #xAF))
                   (return))
                 (cond
                   ((= id +ebml-id-crc32+)
                    (unless (and (= off ds) (= (- el-end (ebml-element-data-start el)) 4))
                      (malformed "Invalid CRC-32 element in Matroska Cluster"))
                    (setf had-crc t))
                   (t
                    (when (= id +mkv-id-cluster-position+) (setf has-pos t))
                    (when (= id +mkv-id-cluster-prev-size+) (setf has-prev t))
                    (push (cons id (read-octets source off (- el-end off))) children)))
                 (setf off el-end))))
    (make-mkv-cluster-meta
     :element cluster
     :had-crc-p had-crc
     :has-position-p has-pos
     :has-prev-size-p has-prev
     :leading-children (nreverse children)
     :blocks-start off
     :tail-len (- de off))))

(defun build-mkv-cluster-prefix (meta new-pos new-prev-size max-size-width)
  "Build updated leading children octets and full Cluster header for META.
Returns (values total-cluster-size id-and-size-octets leading-after-crc-octets)."
  (let ((parts nil))
    (dolist (child (mkv-cluster-meta-leading-children meta))
      (let ((id (car child))
            (raw (cdr child)))
        (cond
          ((and (= id +mkv-id-cluster-position+) new-pos)
           (push (ebml-encode-element +mkv-id-cluster-position+
                                      (ebml-encode-uint new-pos 1)
                                      :max-size-width max-size-width)
                 parts))
          ((and (= id +mkv-id-cluster-prev-size+) new-prev-size)
           (push (ebml-encode-element +mkv-id-cluster-prev-size+
                                      (ebml-encode-uint new-prev-size 1)
                                      :max-size-width max-size-width)
                 parts))
          (t
           (push raw parts)))))
    (let* ((leading-after-crc (concatenate-octets (nreverse parts)))
           (crc-len (if (mkv-cluster-meta-had-crc-p meta) 6 0))
           (body-size (+ crc-len (length leading-after-crc) (mkv-cluster-meta-tail-len meta)))
           (id-octets (ebml-encode-id +mkv-id-cluster+))
           (size-octets (ebml-encode-size body-size :min-width 1 :max-width max-size-width))
           (header-octets (concatenate-octets (list id-octets size-octets))))
      (values (+ (length header-octets) body-size)
              header-octets
              leading-after-crc))))

;;; Strict Cues parser & relocator (for Mode 2 shifting)

(defun relocate-mkv-cue-reference (octets start end pos-map max-size-width)
  (let ((parts nil))
    (dolist (child (ebml-child-elements-octets octets start end :strict t))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (if (= id +mkv-id-cue-ref-cluster+)
            (let* ((old-pos (ebml-uint octets ds de))
                   (new-pos (gethash old-pos pos-map)))
              (unless new-pos
                (unsupported-update "CueRefCluster points to an unrecognized Segment offset"))
              (push (ebml-encode-element +mkv-id-cue-ref-cluster+
                                         (ebml-encode-uint new-pos 1)
                                         :max-size-width max-size-width)
                    parts))
            (push (subseq octets (ebml-element-start child) de) parts))))
    (ebml-encode-element +mkv-id-cue-reference+ (nreverse parts) :max-size-width max-size-width)))

(defun relocate-mkv-cue-track-positions (octets start end pos-map max-size-width)
  (let ((parts nil))
    (dolist (child (ebml-child-elements-octets octets start end :strict t))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (cond
          ((= id +mkv-id-cue-cluster-position+)
           (let* ((old-pos (ebml-uint octets ds de))
                  (new-pos (gethash old-pos pos-map)))
             (unless new-pos
               (unsupported-update "CueClusterPosition points to an unrecognized Cluster offset"))
             (push (ebml-encode-element +mkv-id-cue-cluster-position+
                                        (ebml-encode-uint new-pos 1)
                                        :max-size-width max-size-width)
                   parts)))
          ((= id +mkv-id-cue-reference+)
           (push (relocate-mkv-cue-reference octets ds de pos-map max-size-width) parts))
          (t
           (push (subseq octets (ebml-element-start child) de) parts)))))
    (ebml-encode-element +mkv-id-cue-track-positions+ (nreverse parts) :max-size-width max-size-width)))

(defun relocate-mkv-cue-point (octets start end pos-map max-size-width)
  (let ((parts nil))
    (dolist (child (ebml-child-elements-octets octets start end :strict t))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (if (= id +mkv-id-cue-track-positions+)
            (push (relocate-mkv-cue-track-positions octets ds de pos-map max-size-width) parts)
            (push (subseq octets (ebml-element-start child) de) parts))))
    (ebml-encode-element +mkv-id-cue-point+ (nreverse parts) :max-size-width max-size-width)))

(defun relocate-mkv-cues (cues-octets pos-map max-size-width)
  "Strictly parse and relocate all CueClusterPosition / CueRefCluster values in CUES-OCTETS
using POS-MAP (hash-table old-seg-pos -> new-seg-pos). Returns full encoded Cues element octets."
  (let ((had-crc nil)
        (parts nil))
    (dolist (child (ebml-child-elements-octets cues-octets 0 (length cues-octets) :strict t))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (cond
          ((= id +ebml-id-crc32+) (setf had-crc t))
          ((= id +mkv-id-cue-point+)
           (push (relocate-mkv-cue-point cues-octets ds de pos-map max-size-width) parts))
          ((= id +ebml-id-void+) nil)
          (t
           (push (subseq cues-octets (ebml-element-start child) de) parts)))))
    (ebml-encode-element +mkv-id-cues+ (nreverse parts)
                         :max-size-width max-size-width
                         :with-crc-p had-crc)))

;;; Strict Segment structural scan for writing

(defun scan-mkv-segment-strict (source segment max-id-width max-size-width)
  "Walk every top-level element of SEGMENT strictly without reading Cluster bodies into memory.
Returns the ordered list of top-level EBML-ELEMENTs."
  (let ((offset (ebml-element-data-start segment))
        (seg-end (ebml-element-end segment))
        (elems nil))
    (loop while (< offset seg-end)
          do (let ((el (ebml-read-header-source source offset seg-end
                                                :max-id-width max-id-width
                                                :max-size-width max-size-width)))
               (when (ebml-element-unknown-p el)
                 (unsupported-update "Cannot write Matroska/WebM file with unknown-size Segment element"))
               (when (> (ebml-element-end el) seg-end)
                 (malformed "Top-level element extends past Matroska Segment"))
               (when (= (ebml-element-id el) +ebml-id-crc32+)
                 (unless (and (= offset (ebml-element-data-start segment))
                              (= (- (ebml-element-end el) (ebml-element-data-start el)) 4))
                   (unsupported-update "Matroska Segment CRC-32 must be a 4-byte first child element")))
               (push el elems)
               (setf offset (ebml-element-end el))))
    (nreverse elems)))

(defun validate-mkv-trailing-after-segment (source seg-end max-id-width max-size-width)
  "Ensure only optional Void padding follows SEGMENT."
  (let ((limit (source-size source))
        (offset seg-end))
    (loop while (< offset limit)
          do (let ((el (ebml-read-header-source source offset limit
                                                :max-id-width max-id-width
                                                :max-size-width max-size-width)))
               (unless (and (= (ebml-element-id el) +ebml-id-void+)
                            (not (ebml-element-unknown-p el))
                            (<= (ebml-element-end el) limit))
                 (unsupported-update "Multiple Matroska Segments or trailing data after Segment are not supported"))
               (setf offset (ebml-element-end el))))))

;;; Slot helper: find contiguous Void padding immediately following an element

(defun mkv-slot-end (elem top-elems)
  "Return the end offset of ELEM plus any immediately following contiguous Void elements."
  (let ((end (ebml-element-end elem)))
    (dolist (other top-elems)
      (when (and (= (ebml-element-start other) end)
                 (= (ebml-element-id other) +ebml-id-void+))
        (setf end (ebml-element-end other))))
    end))

;;; Mode 1: Zero-shift writer (Clusters and Cues remain at exact original offsets)

(defun try-mkv-zero-shift-plan (source segment top-elems max-size-width
                                info-elem info-new-body info-had-crc
                                elem-updates tail-additions)
  "Attempt a zero-shift layout where no Cluster or Cues element moves.
ELEM-UPDATES is an alist of (elem . (or :delete (cons body-octets-list had-crc-p))).
TAIL-ADDITIONS is a list of (element-id body-octets-list had-crc-p).
Returns a replacement segment list on success, or NIL if Mode 2 shifting is required."
  (let* ((seg-start (ebml-element-start segment))
         (seg-data (ebml-element-data-start segment))
         (seg-end (ebml-element-end segment))
         ;; Anchor end = end of the last non-Void, non-Tags, non-Attachments, non-secondary-SeekHead element
         (primary-sh (find +mkv-id-seek-head+ top-elems :key #'ebml-element-id))
         (first-cluster (find +mkv-id-cluster+ top-elems :key #'ebml-element-id))
         (primary-sh-pre-cluster
           (and primary-sh
                (or (null first-cluster)
                    (< (ebml-element-start primary-sh) (ebml-element-start first-cluster)))))
         (anchor-end seg-data)
         (replacements nil)
         (tail-queue (copy-list tail-additions))
         ;; Track final positions of SeekHead-indexed elements: list of (id . seg-pos)
         (final-indexed nil)
         (seek-head-needs-update (not (null tail-additions)))
         (claimed-void-starts (make-hash-table :test 'eql)))
    ;; Determine anchor-end: end of last element that cannot be trimmed at tail
    (dolist (el top-elems)
      (let ((id (ebml-element-id el)))
        (unless (or (= id +ebml-id-void+)
                    (= id +mkv-id-tags+)
                    (= id +mkv-id-attachments+)
                    (and (= id +mkv-id-seek-head+) (not (eq el primary-sh))))
          (setf anchor-end (max anchor-end (ebml-element-end el))))))
    ;; Also keep unchanged Tags/Attachments before anchor-end in place, and unchanged ones after anchor-end
    ;; only if nothing moves to tail; if anything after anchor-end is modified/deleted or tail-queue is
    ;; non-empty, we rewrite the tail region [anchor-end .. seg-end) cleanly.
    (let ((rewrite-tail-p (or (not (null tail-queue))
                              (some (lambda (u) (>= (ebml-element-start (car u)) anchor-end))
                                    elem-updates))))
      ;; Handle Info update first
      (when info-new-body
        (let* ((slot-start (ebml-element-start info-elem))
               (slot-end (min anchor-end (mkv-slot-end info-elem top-elems)))
               (padded (ebml-pad-element-to-slot +mkv-id-info+ info-new-body (- slot-end slot-start)
                                                 :max-size-width max-size-width
                                                 :with-crc-p info-had-crc)))
          (unless padded
            (return-from try-mkv-zero-shift-plan nil))
          (push (source-replacement slot-start slot-end (list padded)) replacements)
          (dolist (other top-elems)
            (when (and (= (ebml-element-id other) +ebml-id-void+)
                       (>= (ebml-element-start other) (ebml-element-end info-elem))
                       (<= (ebml-element-end other) slot-end))
              (setf (gethash (ebml-element-start other) claimed-void-starts) t)))))

      ;; Handle every element in elem-updates BEFORE anchor-end
      (dolist (u elem-updates)
        (let ((el (car u))
              (action (cdr u)))
          (when (< (ebml-element-start el) anchor-end)
            (let ((st (ebml-element-start el))
                  (en (ebml-element-end el))
                  (id (ebml-element-id el)))
              (cond
                ((eq action :delete)
                 (push (source-replacement st en (list (ebml-make-void (- en st) max-size-width)))
                       replacements)
                 (setf seek-head-needs-update t))
                (t
                 (let* ((body (car action))
                        (crc-p (cdr action))
                        (slot-end (min anchor-end (mkv-slot-end el top-elems)))
                        (padded (ebml-pad-element-to-slot id body (- slot-end st)
                                                          :max-size-width max-size-width
                                                          :with-crc-p crc-p)))
                   (if padded
                       (progn
                         (push (source-replacement st slot-end (list padded)) replacements)
                         (dolist (other top-elems)
                           (when (and (= (ebml-element-id other) +ebml-id-void+)
                                      (>= (ebml-element-start other) en)
                                      (<= (ebml-element-end other) slot-end))
                             (setf (gethash (ebml-element-start other) claimed-void-starts) t))))
                       (progn
                         ;; Does not fit pre-anchor: void old slot and relocate to tail!
                         (push (source-replacement st en (list (ebml-make-void (- en st) max-size-width)))
                               replacements)
                         (setf tail-queue (append tail-queue (list (list id body crc-p)))
                               rewrite-tail-p t
                               seek-head-needs-update t))))))))))

      ;; Handle secondary SeekHeads before anchor-end if SeekHead needs update
      (when seek-head-needs-update
        (dolist (el top-elems)
          (when (and (= (ebml-element-id el) +mkv-id-seek-head+)
                     (not (eq el primary-sh))
                     (< (ebml-element-start el) anchor-end))
            (let ((st (ebml-element-start el))
                  (en (ebml-element-end el)))
              (push (source-replacement st en (list (ebml-make-void (- en st) max-size-width)))
                    replacements)))))

      ;; Collect surviving elements in tail region [anchor-end .. seg-end) if rewriting tail
      (let ((tail-segments nil)
            (tail-pos (- anchor-end seg-data)))
        (when rewrite-tail-p
          (setf seek-head-needs-update t)
          ;; Keep unchanged Tags/Attachments that were already in the tail region, and apply
          ;; updates to modified ones in the tail region.
          (dolist (el top-elems)
            (when (>= (ebml-element-start el) anchor-end)
              (let* ((id (ebml-element-id el))
                     (upd (assoc el elem-updates :test #'eq)))
                (cond
                  ((or (= id +ebml-id-void+) (= id +mkv-id-seek-head+))
                   nil)
                  (upd
                   (unless (eq (cdr upd) :delete)
                     (let* ((body (car (cdr upd)))
                            (crc-p (cdr (cdr upd)))
                            (octets (ebml-encode-element id body
                                                         :max-size-width max-size-width
                                                         :with-crc-p crc-p)))
                       (push (cons id tail-pos) final-indexed)
                       (incf tail-pos (length octets))
                       (push octets tail-segments))))
                  ((member id (list +mkv-id-tags+ +mkv-id-attachments+))
                   (let ((st (ebml-element-start el))
                         (en (ebml-element-end el)))
                     (push (cons id tail-pos) final-indexed)
                     (incf tail-pos (- en st))
                     (push (source-range st en) tail-segments)))))))
          ;; Append newly relocated/created tail elements
          (dolist (item tail-queue)
            (destructuring-bind (id body crc-p) item
              (let ((octets (ebml-encode-element id body
                                                 :max-size-width max-size-width
                                                 :with-crc-p crc-p)))
                (push (cons id tail-pos) final-indexed)
                (incf tail-pos (length octets))
                (push octets tail-segments))))
          (setf tail-segments (nreverse tail-segments))
          (push (source-replacement anchor-end seg-end tail-segments) replacements))

        ;; Build full SeekHead entry list if SeekHead needs updating
        (when seek-head-needs-update
          (unless primary-sh-pre-cluster
            ;; No pre-Cluster SeekHead to update -> Mode 2 will create one!
            (return-from try-mkv-zero-shift-plan nil))
          (let ((entries nil))
            ;; Pre-anchor surviving elements
            (dolist (el top-elems)
              (when (< (ebml-element-start el) anchor-end)
                (let ((id (ebml-element-id el))
                      (upd (assoc el elem-updates :test #'eq)))
                  (unless (or (= id +ebml-id-void+)
                              (= id +ebml-id-crc32+)
                              (= id +mkv-id-cluster+)
                              (= id +mkv-id-seek-head+)
                              (and upd (or (eq (cdr upd) :delete)
                                           ;; Relocated to tail (replacement was a Void)
                                           (find-if (lambda (r)
                                                      (and (= (source-replacement-start r)
                                                              (ebml-element-start el))
                                                           (= (aref (first (source-replacement-segments r)) 0)
                                                              +ebml-id-void+)))
                                                    replacements))))
                    (push (cons id (- (ebml-element-start el) seg-data)) entries)))))
            ;; Post-anchor surviving elements
            (if rewrite-tail-p
                (dolist (ti (nreverse final-indexed)) (push ti entries))
                (dolist (el top-elems)
                  (when (>= (ebml-element-start el) anchor-end)
                    (let ((id (ebml-element-id el)))
                      (unless (or (= id +ebml-id-void+) (= id +mkv-id-seek-head+))
                        (push (cons id (- (ebml-element-start el) seg-data)) entries))))))
            (setf entries (nreverse entries))
            ;; Try fitting SeekHead into primary-sh + adjacent unclaimed Void
            (let* ((sh-start (ebml-element-start primary-sh))
                   (sh-slot-end (min anchor-end (mkv-slot-end primary-sh top-elems)))
                   ;; Check primary SeekHead didn't have Void already claimed by Info
                   (sh-end sh-slot-end)
                   (sh-body (encode-mkv-seek-head-body entries :max-size-width max-size-width))
                   (padded (ebml-pad-element-to-slot +mkv-id-seek-head+ sh-body (- sh-end sh-start)
                                                     :max-size-width max-size-width
                                                     :with-crc-p t)))
              (unless padded
                (return-from try-mkv-zero-shift-plan nil))
              (push (source-replacement sh-start sh-end (list padded)) replacements))))

        ;; Recompute Segment-level CRC-32 if present as the first child of Segment
        (let ((seg-crc (and top-elems
                            (= (ebml-element-id (first top-elems)) +ebml-id-crc32+)
                            (first top-elems))))
          (when seg-crc
            (let* ((crc-end (ebml-element-end seg-crc))
                   (post-crc-segments (plan-subrange-replacements crc-end seg-end replacements))
                   (crc-val (crc32-ieee-update-segments source post-crc-segments)))
              (push (source-replacement seg-data crc-end
                                        (list (ebml-make-crc32-from-value crc-val)))
                    replacements))))

        ;; Update Segment size VINT if Segment body size changed
        (let* ((new-seg-size (if rewrite-tail-p tail-pos (- seg-end seg-data)))
               (old-seg-size (- seg-end seg-data)))
          (when (/= new-seg-size old-seg-size)
            (let* ((id-end (+ seg-start (ebml-element-id-width segment)))
                   (new-size-octets (ebml-encode-size
                                     new-seg-size
                                     :min-width (ebml-element-size-width segment)
                                     :max-width max-size-width)))
              (push (source-replacement id-end seg-data (list new-size-octets)) replacements))))

        (plan-source-replacements source replacements)))))

;;; Mode 2: Full-Shift writer with exact fixed-point SeekHead, Cluster.Position/PrevSize,
;;; Cues, and Segment CRC-32 relocation

(defun build-mkv-shift-plan (source segment top-elems max-id-width max-size-width
                             info-elem info-new-body info-had-crc
                             elem-updates tail-additions)
  "Rebuild Segment with exact fixed-point SeekHead + 64-byte Void reserve, updated Info/Tags/
Attachments, streamed Cluster payloads (relocating Cluster.Position/PrevSize/CRC-32 when present),
relocated Cues, and recomputed Segment-level CRC-32 when present."
  (let* ((seg-start (ebml-element-start segment))
         (seg-data (ebml-element-data-start segment))
         (seg-end (ebml-element-end segment))
         (seg-had-crc (and top-elems (= (ebml-element-id (first top-elems)) +ebml-id-crc32+)))
         (seg-crc-len (if seg-had-crc 6 0))
         (cluster-meta-map (make-hash-table :test 'eq))
         (cues-raw-map (make-hash-table :test 'eq))
         (pre-items nil)
         (cluster-and-post nil)
         (post-cues-meta nil))
    ;; Inspect leading Cluster headers (for Position/PrevSize/CRC-32) and pre-read Cues raw bodies
    (dolist (el top-elems)
      (cond
        ((= (ebml-element-id el) +mkv-id-cluster+)
         (setf (gethash el cluster-meta-map)
               (inspect-mkv-cluster-header source el max-id-width max-size-width)))
        ((= (ebml-element-id el) +mkv-id-cues+)
         (let ((ds (ebml-element-data-start el))
               (de (ebml-element-end el)))
           (setf (gethash el cues-raw-map) (read-octets source ds (- de ds)))))))

    ;; Partition Segment elements
    (let ((seen-cluster nil))
      (dolist (el top-elems)
        (let ((id (ebml-element-id el))
              (upd (assoc el elem-updates :test #'eq)))
          (cond
            ((or (= id +ebml-id-void+) (= id +ebml-id-crc32+) (= id +mkv-id-seek-head+))
             nil)
            ((eq el info-elem)
             (if info-new-body
                 (push (list :octets +mkv-id-info+
                             (ebml-encode-element +mkv-id-info+ info-new-body
                                                  :max-size-width max-size-width
                                                  :with-crc-p info-had-crc)
                             el)
                       pre-items)
                 (push (list :range +mkv-id-info+
                             (ebml-element-start el) (ebml-element-end el) el)
                       pre-items)))
            ((or (= id +mkv-id-tags+) (= id +mkv-id-attachments+))
             (cond
               ((and upd (eq (cdr upd) :delete)) nil)
               (upd
                (let* ((body (car (cdr upd)))
                       (crc-p (cdr (cdr upd)))
                       (octets (ebml-encode-element id body
                                                    :max-size-width max-size-width
                                                    :with-crc-p crc-p)))
                  (push (list :octets id octets el) post-cues-meta)))
               (t
                (push (list :range id (ebml-element-start el) (ebml-element-end el) el)
                      post-cues-meta))))
            ((= id +mkv-id-cluster+)
             (setf seen-cluster t)
             (push (list :cluster +mkv-id-cluster+
                         (ebml-element-start el) (ebml-element-end el) el)
                   cluster-and-post))
            ((= id +mkv-id-cues+)
             (push (list :cues +mkv-id-cues+ el) cluster-and-post))
            (seen-cluster
             (push (list :range id (ebml-element-start el) (ebml-element-end el) el)
                   cluster-and-post))
            (t
             (push (list :range id (ebml-element-start el) (ebml-element-end el) el)
                   pre-items))))))
    (dolist (item tail-additions)
      (destructuring-bind (id body crc-p) item
        (let ((octets (ebml-encode-element id body
                                           :max-size-width max-size-width
                                           :with-crc-p crc-p)))
          (push (list :octets id octets nil) post-cues-meta))))
    (setf pre-items (nreverse pre-items)
          cluster-and-post (nreverse cluster-and-post)
          post-cues-meta (nreverse post-cues-meta))

    ;; Fixed-point iteration over SeekHead size, Cluster.Position/PrevSize sizes, and Cues sizes
    (let* ((void-reserve (ebml-make-void 64 max-size-width))
           (void-len (length void-reserve))
           (sh-size 128)
           (cues-sizes (make-hash-table :test 'eq))
           (cues-encoded (make-hash-table :test 'eq))
           (cluster-sizes (make-hash-table :test 'eq))
           (cluster-rebuilt (make-hash-table :test 'eq))
           (final-sh nil)
           (final-body-size nil))
      (dolist (item cluster-and-post)
        (case (first item)
          (:cues
           (let ((el (third item)))
             (setf (gethash el cues-sizes) (- (ebml-element-end el) (ebml-element-start el)))))
          (:cluster
           (let ((el (fifth item)))
             (setf (gethash el cluster-sizes) (- (fourth item) (third item)))))))

      (loop for iter from 1 to 12
            do (let ((pos (+ seg-crc-len sh-size void-len))
                     (pos-map (make-hash-table :test 'eql))
                     (seek-entries nil)
                     (cues-changed nil)
                     (clusters-changed nil)
                     (prev-cluster-size nil)
                     (prev-cluster-resized nil))
                 ;; Lay out pre-items
                 (dolist (item pre-items)
                   (let ((id (second item))
                         (len (if (eq (first item) :octets)
                                  (length (third item))
                                  (- (fourth item) (third item)))))
                     (push (cons id pos) seek-entries)
                     (incf pos len)))
                 ;; Lay out Clusters and Cues
                 (dolist (item cluster-and-post)
                   (case (first item)
                     (:cluster
                      (let* ((st (third item))
                             (en (fourth item))
                             (el (fifth item))
                             (orig-len (- en st))
                             (meta (gethash el cluster-meta-map))
                             (needs-rewrite (or (mkv-cluster-meta-has-position-p meta)
                                                (and (mkv-cluster-meta-has-prev-size-p meta)
                                                     prev-cluster-resized))))
                        (setf (gethash (- st seg-data) pos-map) pos)
                        (if needs-rewrite
                            (multiple-value-bind (new-len header-octets leading-after-crc)
                                (build-mkv-cluster-prefix
                                 meta
                                 (when (mkv-cluster-meta-has-position-p meta) pos)
                                 (when (and (mkv-cluster-meta-has-prev-size-p meta)
                                            prev-cluster-resized)
                                   prev-cluster-size)
                                 max-size-width)
                              (setf (gethash el cluster-rebuilt)
                                    (list header-octets leading-after-crc))
                              (when (/= new-len (gethash el cluster-sizes))
                                (setf (gethash el cluster-sizes) new-len
                                      clusters-changed t))
                              (setf prev-cluster-size new-len
                                    prev-cluster-resized (/= new-len orig-len))
                              (incf pos new-len))
                            (progn
                              (remhash el cluster-rebuilt)
                              (setf prev-cluster-size orig-len
                                    prev-cluster-resized nil)
                              (incf pos orig-len)))))
                     (:cues
                      (let ((el (third item)))
                        (push (cons +mkv-id-cues+ pos) seek-entries)
                        (incf pos (gethash el cues-sizes))))
                     (:range
                      (let ((id (second item))
                            (st (third item))
                            (en (fourth item)))
                        (push (cons id pos) seek-entries)
                        (incf pos (- en st))))))
                 ;; Rebuild every Cues element with exact pos-map
                 (dolist (item cluster-and-post)
                   (when (eq (first item) :cues)
                     (let* ((el (third item))
                            (rebuilt (relocate-mkv-cues (gethash el cues-raw-map) pos-map max-size-width)))
                       (setf (gethash el cues-encoded) rebuilt)
                       (when (/= (length rebuilt) (gethash el cues-sizes))
                         (setf (gethash el cues-sizes) (length rebuilt)
                               cues-changed t)))))
                 ;; Lay out post-cues metadata (Attachments, Tags)
                 (dolist (item post-cues-meta)
                   (let ((id (second item))
                         (len (if (eq (first item) :octets)
                                  (length (third item))
                                  (- (fourth item) (third item)))))
                     (push (cons id pos) seek-entries)
                     (incf pos len)))
                 ;; Encode SeekHead with exact positions
                 (let* ((sh-body (encode-mkv-seek-head-body (nreverse seek-entries)
                                                            :max-size-width max-size-width))
                        (sh-octets (ebml-encode-element +mkv-id-seek-head+ sh-body
                                                        :max-size-width max-size-width
                                                        :with-crc-p t)))
                   (if (and (= (length sh-octets) sh-size)
                            (not cues-changed)
                            (not clusters-changed))
                       (progn
                         (setf final-sh sh-octets
                               final-body-size pos)
                         (return))
                       (setf sh-size (length sh-octets)))))
            finally (unsupported-update "Matroska Segment fixed-point layout did not converge"))

      ;; Assemble Segment body after optional Segment-level CRC-32
      (let ((body-after-crc nil))
        (push final-sh body-after-crc)
        (push void-reserve body-after-crc)
        (dolist (item pre-items)
          (if (eq (first item) :octets)
              (push (third item) body-after-crc)
              (push (source-range (third item) (fourth item)) body-after-crc)))
        (dolist (item cluster-and-post)
          (case (first item)
            (:cluster
             (let* ((st (third item))
                    (en (fourth item))
                    (el (fifth item))
                    (rebuilt (gethash el cluster-rebuilt)))
               (if rebuilt
                   (let* ((meta (gethash el cluster-meta-map))
                          (header-octets (first rebuilt))
                          (leading-after-crc (second rebuilt))
                          (tail-range (source-range (mkv-cluster-meta-blocks-start meta) en)))
                     (push header-octets body-after-crc)
                     (when (mkv-cluster-meta-had-crc-p meta)
                       (let ((crc-val (crc32-ieee-update-segments
                                       source
                                       (list leading-after-crc tail-range))))
                         (push (ebml-make-crc32-from-value crc-val) body-after-crc)))
                     (push leading-after-crc body-after-crc)
                     (push tail-range body-after-crc))
                   (push (source-range st en) body-after-crc))))
            (:range
             (push (source-range (third item) (fourth item)) body-after-crc))
            (:cues
             (push (gethash (third item) cues-encoded) body-after-crc))))
        (dolist (item post-cues-meta)
          (if (eq (first item) :octets)
              (push (third item) body-after-crc)
              (push (source-range (third item) (fourth item)) body-after-crc)))
        (setf body-after-crc (nreverse body-after-crc))

        ;; Assemble final streamed replacement segments
        (let ((segments nil))
          (when (plusp seg-start)
            (push (source-range 0 seg-start) segments))
          (push (ebml-encode-id +mkv-id-segment+) segments)
          (push (ebml-encode-size final-body-size
                                  :min-width (ebml-element-size-width segment)
                                  :max-width max-size-width)
                segments)
          (when seg-had-crc
            (let ((crc-val (crc32-ieee-update-segments source body-after-crc)))
              (push (ebml-make-crc32-from-value crc-val) segments)))
          (dolist (seg body-after-crc)
            (push seg segments))
          (when (< seg-end (source-size source))
            (push (source-range seg-end (source-size source)) segments))
          (nreverse segments))))))

;;; Main Matroska / WebM writer entry point

(defun plan-matroska-tag-update (source file patch &optional pictures pictures-supplied-p)
  (declare (ignore file))
  (multiple-value-bind (container max-id-width max-size-width header-end)
      (parse-ebml-header source)
    (unless container
      (unsupported-update "Not a Matroska or WebM file"))
    (when (and pictures-supplied-p pictures (eq container :webm))
      (unsupported-update "WebM does not support embedded picture attachments" "PICTURE"))
    (let ((segment (find-mkv-segment source header-end max-id-width max-size-width)))
      (unless segment
        (malformed "No Segment element in Matroska/WebM file"))
      (when (ebml-element-unknown-p segment)
        (unsupported-update "Cannot write unknown-size (streaming) Matroska/WebM Segment"))
      (validate-mkv-trailing-after-segment source (ebml-element-end segment) max-id-width max-size-width)
      (let* ((top-elems (scan-mkv-segment-strict source segment max-id-width max-size-width))
             (info-elems (remove-if-not (lambda (el) (= (ebml-element-id el) +mkv-id-info+)) top-elems))
             (tracks-elems (remove-if-not (lambda (el) (= (ebml-element-id el) +mkv-id-tracks+)) top-elems))
             (tags-elems (remove-if-not (lambda (el) (= (ebml-element-id el) +mkv-id-tags+)) top-elems))
             (att-elems (remove-if-not (lambda (el) (= (ebml-element-id el) +mkv-id-attachments+)) top-elems)))
        (unless (= (length info-elems) 1)
          (unsupported-update "Matroska/WebM writing requires exactly one Segment Info element"))
        (unless (>= (length tracks-elems) 1)
          (unsupported-update "Matroska/WebM writing requires a Tracks element"))
        (let* ((info-elem (first info-elems))
               (info-octets (read-octets source
                                         (ebml-element-data-start info-elem)
                                         (- (ebml-element-end info-elem)
                                            (ebml-element-data-start info-elem)))))
          (multiple-value-bind (info-title info-preserved info-insert-idx info-had-crc info-dup-title)
              (parse-mkv-info-for-write info-octets 0 (length info-octets))
            ;; Parse all Tags elements strictly
            (let ((tags-blocks nil)
                  (tags-crc-map (make-hash-table :test 'eq)))
              (dolist (te tags-elems)
                (let* ((ds (ebml-element-data-start te))
                       (len (- (ebml-element-end te) ds))
                       (octets (read-octets source ds len)))
                  (multiple-value-bind (entries had-crc)
                      (parse-mkv-tags-element octets 0 len :strict t)
                    (push (cons te entries) tags-blocks)
                    (setf (gethash te tags-crc-map) had-crc))))
              (setf tags-blocks (nreverse tags-blocks))

              ;; Parse all Attachments elements strictly (without copying FileData)
              (let ((att-blocks nil)
                    (att-crc-map (make-hash-table :test 'eq))
                    (existing-image-pics nil)
                    (image-att-block-count 0)
                    (non-image-uids nil))
                (dolist (ae att-elems)
                  (multiple-value-bind (atts had-crc)
                      (parse-mkv-attachments-source source
                                                    (ebml-element-data-start ae)
                                                    (ebml-element-end ae)
                                                    :max-id-width max-id-width
                                                    :max-size-width max-size-width
                                                    :strict t)
                    (push (cons ae atts) att-blocks)
                    (setf (gethash ae att-crc-map) had-crc)
                    (let ((had-img nil))
                      (dolist (att atts)
                        (if (mkv-attachment-image-p att)
                            (progn
                              (setf had-img t)
                              (push (mkv-attachment-to-picture att) existing-image-pics))
                            (when (mkv-attachment-uid att)
                              (push (mkv-attachment-uid att) non-image-uids))))
                      (when had-img (incf image-att-block-count)))))
                (setf att-blocks (nreverse att-blocks)
                      existing-image-pics (nreverse existing-image-pics))

                ;; Plan text tag edits
                (multiple-value-bind (tags-changed new-info-title info-title-changed
                                      rebuilt-tag-blocks new-tail-tags)
                    (apply-mkv-tags-patch tags-blocks info-title patch
                                          :max-size-width max-size-width)
                  ;; If Info had duplicate Title elements and TITLE is targeted, force Info rebuild
                  (when (and info-dup-title (assoc "TITLE" patch :test #'string=))
                    (setf tags-changed t info-title-changed t))

                  ;; Plan picture edits
                  (let ((pics-changed nil)
                        (new-pic-attached-files nil))
                    (when pictures-supplied-p
                      ;; Validate image MIME types before deciding no-op
                      (dolist (p pictures)
                        (unless (mkv-image-mime-p (picture-mime-type p))
                          (unsupported-update
                           "Matroska embedded artwork requires an image/* MIME type"
                           "PICTURE")))
                      (let ((already-ok
                              (if (null pictures)
                                  (null existing-image-pics)
                                  (and (<= image-att-block-count 1)
                                       (pictures-match-p source existing-image-pics pictures)))))
                        (unless already-ok
                          (setf pics-changed t)
                          (when pictures
                            (setf new-pic-attached-files
                                  (build-mkv-picture-attached-files pictures non-image-uids
                                                                    :max-size-width max-size-width))))))

                    ;; Byte-for-byte no-op if nothing changed
                    (unless (or tags-changed pics-changed)
                      (return-from plan-matroska-tag-update nil))

                    ;; Collect element updates and tail additions
                    (let ((elem-updates nil)
                          (tail-additions nil)
                          (info-new-body (when info-title-changed
                                           (build-mkv-info-body info-preserved info-insert-idx
                                                                new-info-title
                                                                :max-size-width max-size-width))))
                      ;; Tags element updates
                      (dolist (rb rebuilt-tag-blocks)
                        (let ((te (car rb))
                              (tag-octets (cdr rb)))
                          (if (null tag-octets)
                              (push (cons te :delete) elem-updates)
                              (push (cons te (cons tag-octets (or (gethash te tags-crc-map) t)))
                                    elem-updates))))
                      (when new-tail-tags
                        (push (list +mkv-id-tags+ new-tail-tags t) tail-additions))

                      ;; Attachments element updates
                      (when pics-changed
                        (if (null att-blocks)
                            (when new-pic-attached-files
                              (push (list +mkv-id-attachments+ new-pic-attached-files t) tail-additions))
                            (loop for (ae . atts) in att-blocks
                                  for idx from 0
                                  do (let* ((non-img-octets
                                              (loop for att in atts
                                                    unless (mkv-attachment-image-p att)
                                                      collect (read-octets source
                                                                           (mkv-attachment-start att)
                                                                           (- (mkv-attachment-end att)
                                                                              (mkv-attachment-start att)))))
                                            (body (if (= idx 0)
                                                      (append non-img-octets new-pic-attached-files)
                                                      non-img-octets))
                                            (had-img (some #'mkv-attachment-image-p atts)))
                                       (when (or (= idx 0) had-img)
                                         (if (null body)
                                             (push (cons ae :delete) elem-updates)
                                             (push (cons ae (cons body (or (gethash ae att-crc-map) t)))
                                                   elem-updates)))))))

                      (setf elem-updates (nreverse elem-updates)
                            tail-additions (nreverse tail-additions))

                      ;; Try Mode 1 (zero-shift) first; fall back to Mode 2 (full shift + Cues relocation)
                      (or (try-mkv-zero-shift-plan source segment top-elems max-size-width
                                                   info-elem info-new-body info-had-crc
                                                   elem-updates tail-additions)
                          (build-mkv-shift-plan source segment top-elems max-id-width max-size-width
                                                info-elem info-new-body info-had-crc
                                                elem-updates tail-additions)))))))))))))
