(in-package #:tagsmith)

(defstruct mp4-write-node
  atom children segments changed-p)

(defstruct mp4-track-layout
  trak mdia minf stbl table count)

(defun mp4-required-child (source parent type)
  (let ((matches (remove type (strict-child-atoms source parent) :key #'atom-type :test-not #'equal)))
    (unless (= (length matches) 1)
      (malformed "Expected exactly one MP4 ~A atom" type))
    (first matches)))

(defparameter +mp4-safe-top-atoms+
  '("ftyp" "moov" "mdat" "free" "skip" "wide" "pdin" "sidx" "ssix" "styp" "prft" "moof" "mfra"))

(defparameter +mp4-safe-moov-atoms+
  '("mvhd" "trak" "udta" "meta" "iods" "mvex" "free" "skip" "cprt"))

(defparameter +mp4-safe-mvex-atoms+
  '("mehd" "trex" "leva" "free" "skip"))

(defparameter +mp4-safe-trak-atoms+
  '("tkhd" "edts" "mdia" "udta" "meta" "tref" "load" "tapt" "free" "skip"))

(defparameter +mp4-safe-mdia-atoms+
  '("mdhd" "hdlr" "minf" "elng" "free" "skip"))

(defparameter +mp4-safe-minf-atoms+
  '("smhd" "vmhd" "nmhd" "gmhd" "sthd" "hmhd" "dinf" "stbl" "hdlr" "free" "skip"))

(defparameter +mp4-safe-stbl-atoms+
  '("stsd" "stts" "ctts" "cslg" "stsc" "stsz" "stz2" "stco" "co64"
    "stss" "stsh" "padb" "stdp" "sdtp" "sbgp" "sgpd" "subs" "free" "skip"))

(defparameter +mp4-safe-moof-atoms+
  '("mfhd" "traf" "free" "skip"))

(defparameter +mp4-safe-traf-atoms+
  '("tfhd" "tfdt" "trun" "sdtp" "sbgp" "sgpd" "subs" "free" "skip"))

(defparameter +mp4-safe-mfra-atoms+
  '("tfra" "mfro" "free" "skip"))

(defparameter +mp4-unsafe-meta-atoms+
  '("iloc" "idat" "dinf" "iinf" "iref" "iprp" "pitm"))

(defparameter +mp4-encrypted-entry-types+
  '("enca" "encv" "encu" "encs" "enct" "encf" "drms" "drmi"))

(defun mp4-track-handler-type (source mdia)
  (let ((hdlr (find "hdlr" (strict-child-atoms source mdia) :key #'atom-type :test #'equal)))
    (when (and hdlr (>= (atom-content-size hdlr) 12))
      (latin-1-text (read-octets source (atom-content-start hdlr) 12) 8 12))))

(defun mp4-non-itunes-meta-p (source atom)
  "Whether META is a non-iTunes metadata box (such as QuickTime mdta with a keys box) that must
be preserved untouched rather than edited as an iTunes mdir ilst."
  (when (equal (atom-type atom) "meta")
    (let* ((children (strict-child-atoms source atom))
           (hdlr (find "hdlr" children :key #'atom-type :test #'equal))
           (handler (when (and hdlr (>= (atom-content-size hdlr) 12))
                      (latin-1-text (read-octets source (atom-content-start hdlr) 12) 8 12))))
      (or (and handler (not (equal handler "mdir")))
          (not (null (find "keys" children :key #'atom-type :test #'equal)))))))

(defun validate-mp4-track (source trak media)
  (let* ((mdia (mp4-required-child source trak "mdia"))
         (handler (mp4-track-handler-type source mdia))
         (minf (mp4-required-child source mdia "minf"))
         (dinf (mp4-required-child source minf "dinf"))
         (dref (mp4-required-child source dinf "dref"))
         (stbl (mp4-required-child source minf "stbl"))
         (stsd (mp4-required-child source stbl "stsd")))
    (dolist (full (list dref stsd))
      (unless (and (>= (atom-content-size full) 8)
                   (zerop (u32be (read-octets source (atom-content-start full) 4) 0)))
        (malformed "Invalid MP4 ~A full-box prefix" (atom-type full))))
    (let* ((ref-count (u32be (read-octets source (+ (atom-content-start dref) 4) 4) 0))
           (references (strict-child-atoms source dref :skip 8))
           (entry-count (u32be (read-octets source (+ (atom-content-start stsd) 4) 4) 0))
           (entries (strict-child-atoms source stsd :skip 8)))
      (unless (and (plusp ref-count)
                   (= (length references) ref-count)
                   (every (lambda (ref)
                            (and (member (atom-type ref) '("url " "alis") :test #'equal)
                                 (= (atom-content-size ref) 4)
                                 (= 1 (u32be (read-octets source (atom-content-start ref) 4) 0))))
                          references))
        (unsupported-update "External or ambiguous MP4 data references are not supported"))
      (unless (and (plusp entry-count) (= (length entries) entry-count))
        (malformed "Invalid MP4 stsd sample-description count"))
      (dolist (entry entries)
        (when (member (atom-type entry) +mp4-encrypted-entry-types+ :test #'equal)
          (unsupported-update "Encrypted MP4 sample descriptions are not supported"))
        (cond
          ((equal handler "soun")
           (unless (>= (atom-content-size entry) 28)
             (unsupported-update "Unsupported MP4 audio sample-entry layout"))
           (let* ((head (read-octets source (atom-content-start entry) 10))
                  (ref-idx (u16be head 6))
                  (version (u16be head 8))
                  (skip (case version (0 28) (1 44) (2 64) (t nil))))
             (unless (and (<= 1 ref-idx ref-count) skip (>= (atom-content-size entry) skip))
               (unsupported-update "Unsupported MP4 audio sample-entry layout"))
             (when (find "sinf" (strict-child-atoms source entry :skip skip)
                         :key #'atom-type :test #'equal)
               (unsupported-update "Encrypted MP4 sample descriptions are not supported"))))
          ((equal handler "vide")
           (when (>= (atom-content-size entry) 78)
             (when (find "sinf" (strict-child-atoms source entry :skip 78)
                         :key #'atom-type :test #'equal)
               (unsupported-update "Encrypted MP4 sample descriptions are not supported")))))))
    (let ((offsets (remove-if-not
                    (lambda (atom) (member (atom-type atom) '("stco" "co64") :test #'equal))
                    (strict-child-atoms source stbl))))
      (unless (= (length offsets) 1)
        (malformed "MP4 track requires one chunk-offset table"))
      (let* ((atom (first offsets))
             (start (atom-content-start atom))
             (width (if (equal (atom-type atom) "stco") 4 8)))
        (unless (>= (atom-content-size atom) 8) (malformed "Truncated MP4 chunk-offset table"))
        (let* ((head (read-octets source start 8))
               (count (u32be head 4)))
          (unless (and (zerop (u32be head 0))
                       (= (atom-content-size atom) (+ 8 (* width count))))
            (malformed "Invalid MP4 chunk-offset table size"))
          (when (and (plusp count) (null media))
            (malformed "MP4 requires media data for chunk offsets"))
          (loop with index = 0
                while (< index count)
                do (let* ((batch (min 16384 (- count index)))
                          (chunk (read-octets source (+ start 8 (* index width)) (* batch width))))
                     (dotimes (i batch)
                       (let ((offset (if (= width 4)
                                         (u32be chunk (* i 4))
                                         (u64be chunk (* i 8)))))
                         (unless (some (lambda (mdat)
                                         (<= (atom-content-start mdat) offset (1- (atom-end mdat))))
                                       media)
                           (malformed "MP4 chunk offset lies outside media data"))))
                     (incf index batch)))
          (make-mp4-track-layout :trak trak :mdia mdia :minf minf :stbl stbl
                                 :table atom :count count))))))

(defun validate-mp4-audio-layout (source moov top file)
  (declare (ignore file))
  (let* ((children (strict-child-atoms source moov))
         (tracks (remove "trak" children :key #'atom-type :test-not #'equal))
         (media (remove "mdat" top :key #'atom-type :test-not #'equal))
         (fragmented-p
           (or (not (null (find "mvex" children :key #'atom-type :test #'equal)))
               (some (lambda (atom)
                       (member (atom-type atom) '("moof" "mfra" "sidx" "ssix" "styp" "prft")
                               :test #'equal))
                     top))))
    (when (or (find "pssh" children :key #'atom-type :test #'equal)
              (find "pssh" top :key #'atom-type :test #'equal))
      (unsupported-update "Encrypted MP4 layouts are not supported"))
    (unless (and tracks (some (lambda (trak) (sound-track-p source trak)) tracks))
      (unsupported-update "MP4 writing requires at least one audio track"))
    (unless media
      (malformed "MP4 requires media data"))
    (let ((layouts (mapcar (lambda (trak) (validate-mp4-track source trak media)) tracks)))
      (values layouts fragmented-p))))

(defun validate-mp4-allowed-children (atoms allowed context)
  (dolist (atom atoms)
    (unless (member (atom-type atom) allowed :test #'equal)
      (unsupported-update
       (format nil "MP4 edit would move media past unsupported ~A atom ~A"
               context (atom-type atom))))))

(defun validate-mp4-meta-no-offsets (source container)
  (let ((is-meta (equal (atom-type container) "meta")))
    (dolist (child (strict-child-atoms source container))
      (let ((type (atom-type child)))
        (when (and is-meta (member type +mp4-unsafe-meta-atoms+ :test #'equal))
          (unsupported-update
           (format nil "MP4 edit would move media past offset-bearing meta atom ~A" type)))
        (when (member type '("meta" "udta") :test #'equal)
          (validate-mp4-meta-no-offsets source child))))))

(defun validate-mp4-shiftable-layout (source top moov track-layouts)
  (validate-mp4-allowed-children top +mp4-safe-top-atoms+ "top-level")
  (let ((moov-children (strict-child-atoms source moov)))
    (validate-mp4-allowed-children moov-children +mp4-safe-moov-atoms+ "moov")
    (dolist (child moov-children)
      (cond ((member (atom-type child) '("udta" "meta") :test #'equal)
             (validate-mp4-meta-no-offsets source child))
            ((equal (atom-type child) "mvex")
             (validate-mp4-allowed-children (strict-child-atoms source child)
                                            +mp4-safe-mvex-atoms+ "mvex"))))
    (dolist (layout track-layouts)
      (let* ((trak (mp4-track-layout-trak layout))
             (mdia (mp4-track-layout-mdia layout))
             (minf (mp4-track-layout-minf layout))
             (stbl (mp4-track-layout-stbl layout))
             (trak-children (strict-child-atoms source trak))
             (mdia-children (strict-child-atoms source mdia))
             (minf-children (strict-child-atoms source minf))
             (stbl-children (strict-child-atoms source stbl)))
        (validate-mp4-allowed-children trak-children +mp4-safe-trak-atoms+ "trak")
        (validate-mp4-allowed-children mdia-children +mp4-safe-mdia-atoms+ "mdia")
        (validate-mp4-allowed-children minf-children +mp4-safe-minf-atoms+ "minf")
        (validate-mp4-allowed-children stbl-children +mp4-safe-stbl-atoms+ "stbl")
        (dolist (child trak-children)
          (cond ((member (atom-type child) '("udta" "meta") :test #'equal)
                 (validate-mp4-meta-no-offsets source child))
                ((equal (atom-type child) "edts")
                 (validate-mp4-allowed-children (strict-child-atoms source child)
                                                '("elst" "free" "skip") "edts"))))
        (dolist (child minf-children)
          (when (equal (atom-type child) "dinf")
            (validate-mp4-allowed-children (strict-child-atoms source child)
                                           '("dref" "free" "skip") "dinf")))))))

(defun plan-mp4-fragment-offset-updates (source top end delta)
  "Validate fragmented/indexed top-level boxes (sidx, ssix, moof, mfra) and return any
SOURCE-REPLACEMENTs needed to keep their absolute file offsets valid after shifting by DELTA."
  (let ((replacements nil))
    (dolist (atom top)
      (let ((type (atom-type atom)))
        (cond
          ((member type '("sidx" "ssix") :test #'equal)
           (when (< (atom-start atom) end)
             (unsupported-update
              (format nil "MP4 edit would move media past pre-moov ~A atom" type))))
          ((equal type "moof")
           (let ((moof-children (strict-child-atoms source atom)))
             (validate-mp4-allowed-children moof-children +mp4-safe-moof-atoms+ "moof")
             (dolist (child moof-children)
               (when (equal (atom-type child) "traf")
                 (let ((traf-children (strict-child-atoms source child)))
                   (validate-mp4-allowed-children traf-children +mp4-safe-traf-atoms+ "traf")
                   (dolist (tchild traf-children)
                     (when (equal (atom-type tchild) "tfhd")
                       (unless (>= (atom-content-size tchild) 8)
                         (malformed "Truncated MP4 tfhd atom"))
                       (let* ((start (atom-content-start tchild))
                              (head (read-octets source start 4))
                              (flags (u24be head 1)))
                         (when (logbitp 0 flags)
                           (unless (>= (atom-content-size tchild) 16)
                             (malformed "Truncated MP4 tfhd base_data_offset"))
                           (let ((bdo (u64be (read-octets source (+ start 8) 8) 0)))
                             (unless (<= bdo (source-size source))
                               (malformed "MP4 tfhd base_data_offset exceeds file size"))
                             (when (>= bdo end)
                               (let ((updated (+ bdo delta))
                                     (out (make-array 8 :element-type '(unsigned-byte 8))))
                                 (unless (<= 0 updated #xffffffffffffffff)
                                   (unsupported-update "Relocated MP4 tfhd base_data_offset exceeds 64-bit limit"))
                                 (store-u64be out 0 updated)
                                 (push (source-replacement (+ start 8) (+ start 16) (list out))
                                       replacements)))))))))))))
          ((equal type "mfra")
           (let ((mfra-children (strict-child-atoms source atom)))
             (validate-mp4-allowed-children mfra-children +mp4-safe-mfra-atoms+ "mfra")
             (dolist (child mfra-children)
               (when (equal (atom-type child) "tfra")
                 (let ((size (atom-content-size child))
                       (start (atom-content-start child)))
                   (unless (>= size 16)
                     (malformed "Truncated MP4 tfra atom"))
                   (let* ((body (read-octets source start size))
                          (version (u8 body 0))
                          (lengths (u32be body 8))
                          (count (u32be body 12)))
                     (unless (member version '(0 1))
                       (unsupported-update "Unsupported MP4 tfra version"))
                     (let* ((w (if (= version 1) 8 4))
                            (tail (+ (1+ (ldb (byte 2 4) lengths))
                                     (1+ (ldb (byte 2 2) lengths))
                                     (1+ (ldb (byte 2 0) lengths))))
                            (entry-width (+ w w tail))
                            (limit (if (= version 1) #xffffffffffffffff #xffffffff))
                            (changed nil))
                       (unless (= size (+ 16 (* count entry-width)))
                         (malformed "Invalid MP4 tfra entry table size"))
                       (dotimes (i count)
                         (let* ((off-pos (+ 16 (* i entry-width) w))
                                (moof-off (if (= version 1) (u64be body off-pos) (u32be body off-pos))))
                           (when (>= moof-off end)
                             (let ((updated (+ moof-off delta)))
                               (unless (<= 0 updated limit)
                                 (unsupported-update "Relocated MP4 tfra offset exceeds table limit"))
                               (if (= version 1)
                                   (store-u64be body off-pos updated)
                                   (store-u32be body off-pos updated))
                               (setf changed t)))))
                       (when changed
                         (push (source-replacement start (+ start size) (list body))
                               replacements))))))))))))
    replacements))

(defun mp4-max-shifted-chunk-offset (source table count end)
  (let ((start (atom-content-start table))
        (width (if (equal (atom-type table) "co64") 8 4))
        (maximum nil))
    (loop with index = 0
          while (< index count)
          do (let* ((batch (min 16384 (- count index)))
                    (chunk (read-octets source (+ start 8 (* index width)) (* batch width))))
               (dotimes (i batch)
                 (let ((offset (if (= width 4) (u32be chunk (* i 4)) (u64be chunk (* i 8)))))
                   (when (and (>= offset end) (or (null maximum) (> offset maximum)))
                     (setf maximum offset))))
               (incf index batch)))
    maximum))

(defun mp4-chunk-table-length (table count use-co64)
  (mp4-atom-total-size (+ 8 (* (if use-co64 8 4) count)) (= (atom-header-size table) 16)))

(defun mp4-chunk-table-segments (source table count delta use-co64 end)
  (let* ((start (atom-content-start table))
         (in-width (if (equal (atom-type table) "co64") 8 4))
         (out-width (if use-co64 8 4))
         (out-type (if use-co64 "co64" "stco"))
         (limit (if use-co64 #xffffffffffffffff #xffffffff))
         (body (make-array (+ 8 (* out-width count)) :element-type '(unsigned-byte 8)
                                                     :initial-element 0)))
    (store-u32be body 4 count)
    (loop with index = 0
          while (< index count)
          do (let* ((batch (min 16384 (- count index)))
                    (chunk (read-octets source (+ start 8 (* index in-width)) (* batch in-width))))
               (dotimes (i batch)
                 (let* ((offset (if (= in-width 4) (u32be chunk (* i 4)) (u64be chunk (* i 8))))
                        (updated (if (>= offset end) (+ offset delta) offset))
                        (out-at (+ 8 (* (+ index i) out-width))))
                   (unless (<= 0 updated limit)
                     (unsupported-update "MP4 chunk offset exceeds table representation limit"))
                   (if use-co64
                       (store-u64be body out-at updated)
                       (store-u32be body out-at updated))))
               (incf index batch)))
    (mp4-atom-segments out-type (list body) (= (atom-header-size table) 16))))

(defun mp4-replace-child-length (source parent target replacement-length)
  (mp4-atom-total-size
   (loop for child in (strict-child-atoms source parent)
         sum (if (and (= (atom-start child) (atom-start target))
                      (= (atom-end child) (atom-end target)))
                 replacement-length
                 (mp4-source-atom-length source child t)))
   (= (atom-header-size parent) 16)))

(defun mp4-replace-child-segments (source parent target replacement-segments)
  (mp4-atom-segments
   (atom-type parent)
   (loop for child in (strict-child-atoms source parent)
         if (and (= (atom-start child) (atom-start target))
                 (= (atom-end child) (atom-end target)))
           append replacement-segments
         else
           append (mp4-source-atom-segments source child t))
   (= (atom-header-size parent) 16)))

(defun mp4-mdia-offset-length (source mdia minf stbl table count use-co64)
  (let* ((table-len (mp4-chunk-table-length table count use-co64))
         (stbl-len (mp4-replace-child-length source stbl table table-len))
         (minf-len (mp4-replace-child-length source minf stbl stbl-len)))
    (mp4-replace-child-length source mdia minf minf-len)))

(defun mp4-mdia-offset-segments (source mdia minf stbl table count delta use-co64 end)
  (let* ((table-segs (mp4-chunk-table-segments source table count delta use-co64 end))
         (stbl-segs (mp4-replace-child-segments source stbl table table-segs))
         (minf-segs (mp4-replace-child-segments source minf stbl stbl-segs)))
    (mp4-replace-child-segments source mdia minf minf-segs)))

(defun mp4-measure-node-with-overrides (source node overrides)
  (let* ((atom (mp4-write-node-atom node))
         (body-len
           (loop for child in (mp4-write-node-children node)
                 unless (mp4-padding-atom-p (mp4-write-node-atom child))
                   sum (let ((override (assoc child overrides :test #'eq)))
                         (cond (override (cdr override))
                               ((mp4-write-node-changed-p child)
                                (update-segments-length (mp4-write-node-segments child)))
                               (t (mp4-source-atom-length source (mp4-write-node-atom child) t))))))
         (needed (- (atom-content-size atom) body-len))
         (balanced (if (>= needed 8) (atom-content-size atom) body-len)))
    (mp4-atom-total-size balanced (= (atom-header-size atom) 16))))

(defun mp4-build-node-with-overrides (source node overrides)
  (let* ((atom (mp4-write-node-atom node))
         (body
           (loop for child in (mp4-write-node-children node)
                 unless (mp4-padding-atom-p (mp4-write-node-atom child))
                   append (let ((override (assoc child overrides :test #'eq)))
                            (cond (override (cdr override))
                                  ((mp4-write-node-changed-p child)
                                   (mp4-write-node-segments child))
                                  (t (mp4-source-atom-segments source (mp4-write-node-atom child) t)))))))
    (mp4-atom-segments (atom-type atom)
                       (mp4-balance-padding body (atom-content-size atom))
                       (= (atom-header-size atom) 16))))

(defun mp4-find-child-node (node target-atom)
  (find-if (lambda (child)
             (let ((atom (mp4-write-node-atom child)))
               (and (= (atom-start atom) (atom-start target-atom))
                    (= (atom-end atom) (atom-end target-atom)))))
           (mp4-write-node-children node)))

(defun mp4-shift-movie-segments (source top tree moov track-layouts start end)
  (validate-mp4-shiftable-layout source top moov track-layouts)
  (let* ((old-span (- end start))
         (shift-entries
           (loop for layout in track-layouts
                 for max-shifted = (mp4-max-shifted-chunk-offset
                                    source (mp4-track-layout-table layout)
                                    (mp4-track-layout-count layout) end)
                 when max-shifted
                   collect (let* ((trak-node (mp4-find-child-node tree (mp4-track-layout-trak layout)))
                                  (mdia-node (mp4-find-child-node trak-node (mp4-track-layout-mdia layout))))
                             (list layout trak-node mdia-node max-shifted
                                   (equal (atom-type (mp4-track-layout-table layout)) "co64"))))))
    (unless shift-entries
      (return-from mp4-shift-movie-segments (values nil nil)))
    (flet ((measure-moov ()
             (let ((trak-overrides
                     (loop for (layout trak-node mdia-node nil use-co64) in shift-entries
                           for mdia-len = (mp4-mdia-offset-length
                                           source
                                           (mp4-track-layout-mdia layout)
                                           (mp4-track-layout-minf layout)
                                           (mp4-track-layout-stbl layout)
                                           (mp4-track-layout-table layout)
                                           (mp4-track-layout-count layout)
                                           use-co64)
                           for trak-len = (mp4-measure-node-with-overrides
                                           source trak-node (list (cons mdia-node mdia-len)))
                           collect (cons trak-node trak-len))))
               (mp4-measure-node-with-overrides source tree trak-overrides))))
      (let (expected-len delta)
        (loop
          (setf expected-len (measure-moov)
                delta (- expected-len old-span))
          (let ((promoted nil))
            (dolist (entry shift-entries)
              (let ((max-shifted (fourth entry))
                    (use-co64 (fifth entry)))
                (when (and (not use-co64) (> (+ max-shifted delta) #xffffffff))
                  (setf (fifth entry) t
                        promoted t))))
            (unless promoted (return))))
        (dolist (entry shift-entries)
          (when (> (+ (fourth entry) delta) #xffffffffffffffff)
            (unsupported-update "MP4 chunk offset exceeds 64-bit limit")))
        (let* ((trak-overrides
                 (loop for (layout trak-node mdia-node nil use-co64) in shift-entries
                       for mdia-segs = (mp4-mdia-offset-segments
                                        source
                                        (mp4-track-layout-mdia layout)
                                        (mp4-track-layout-minf layout)
                                        (mp4-track-layout-stbl layout)
                                        (mp4-track-layout-table layout)
                                        (mp4-track-layout-count layout)
                                        delta use-co64 end)
                       for trak-segs = (mp4-build-node-with-overrides
                                        source trak-node (list (cons mdia-node mdia-segs)))
                       collect (cons trak-node trak-segs)))
               (moov-segs (mp4-build-node-with-overrides source tree trak-overrides)))
          (unless (= (update-segments-length moov-segs) expected-len)
            (error "Internal MP4 shifted movie length mismatch: expected ~D, got ~D"
                   expected-len (update-segments-length moov-segs)))
          (values moov-segs delta))))))

(defun mp4-write-tree (source atom)
  (let ((node (make-mp4-write-node :atom atom)))
    (cond ((equal (atom-type atom) "ilst")
           (dolist (item (strict-child-atoms source atom)) (validate-mp4-item source item)))
          ((mp4-non-itunes-meta-p source atom)
           nil)
          ((member (atom-type atom) '("moov" "trak" "udta" "meta") :test #'equal)
           (setf (mp4-write-node-children node)
                 (mapcar (lambda (child) (mp4-write-tree source child))
                         (strict-child-atoms source atom)))))
    node))

(defun mp4-write-regions (node)
  (if (equal (atom-type (mp4-write-node-atom node)) "ilst")
      (list node)
      (loop for child in (mp4-write-node-children node) append (mp4-write-regions child))))

(defun render-mp4-write-node (source node)
  (let* ((atom (mp4-write-node-atom node))
         (children (mp4-write-node-children node))
         (changed (mp4-write-node-changed-p node)))
    (unless (mp4-write-node-segments node)
      (let* ((child-segments (mapcar (lambda (child) (render-mp4-write-node source child)) children))
             (changed (or changed (some #'mp4-write-node-changed-p children))))
        (when changed
          (setf child-segments
                (loop for child in children for segments in child-segments
                      for original = (mp4-write-node-atom child)
                      collect (if (mp4-write-node-changed-p child) segments
                                  (mp4-source-atom-segments source original t)))))
        (setf (mp4-write-node-changed-p node) changed)
        (setf (mp4-write-node-segments node)
              (if (not changed)
                  (list (source-range (atom-start atom) (atom-end atom)))
                  (let* ((prefix (when (full-box-meta-p source atom)
                                   (list (source-range (atom-content-start atom)
                                                       (+ (atom-content-start atom) 4)))))
                         (body (append prefix
                                       (loop for child in children for segments in child-segments
                                             unless (mp4-padding-atom-p (mp4-write-node-atom child))
                                               append segments))))
                    (mp4-atom-segments
                     (atom-type atom) (mp4-balance-padding body (atom-content-size atom))
                     (= (atom-header-size atom) 16)))))))
    (mp4-write-node-segments node)))

(defun mp4-new-metadata-segments (entries &optional pictures)
  (mp4-atom-segments
   "udta"
   (mp4-atom-segments
    "meta"
    (append (list (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
            (mp4-atom-segments "hdlr"
                               (list (concatenate-octets
                                      (list (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
                                            (map 'octets #'char-code "mdir")
                                            (make-array 13 :element-type '(unsigned-byte 8) :initial-element 0)))))
            (mp4-atom-segments "ilst"
                               (append (loop for (key . values) in entries
                                             append (mp4-new-item-segments key values))
                                       (mp4-covr-item-segments pictures)))))))

(defparameter +mp4-top-atoms+
  '("ftyp" "styp" "pdin" "moov" "moof" "mfra" "mdat" "free" "skip" "wide" "uuid" "udta" "meta" "sidx" "ssix" "emsg" "prft")
  "The atoms that a file is made of. One of them that doesn't fit is a file cut off.")

(defun mp4-top-atoms (source)
  "The atoms SOURCE is made of. What some programs leave behind the last one, once the movie and its media are there, whole, and
which is no atom, isn't among them: it stays as it is."
  (let ((size (source-size source)) (offset 0) (atoms '()))
    (loop while (< offset size)
          do (let ((atom (read-atom source offset size)))
               (cond (atom (push atom atoms) (setf offset (atom-end atom)))
                     ((and (find "moov" atoms :key #'atom-type :test #'equal)
                           (find "mdat" atoms :key #'atom-type :test #'equal)
                           (not (and (<= (+ offset 8) size)
                                     (member (latin-1-text (read-octets source (+ offset 4) 4) 0 4) +mp4-top-atoms+
                                             :test #'equal))))
                      (return))
                     (t (malformed "Invalid atom boundary at ~D" offset)))))
    (nreverse atoms)))

(defun plan-mp4-tag-update (source file patch &optional pictures pictures-supplied-p)
  (let* ((top (mp4-top-atoms source))
         (movies (remove "moov" top :key #'atom-type :test-not #'equal)))
    (unless (= (length movies) 1) (unsupported-update "MP4 requires exactly one movie"))
    (let* ((moov (first movies))
           (tree (mp4-write-tree source moov))
           (regions (mp4-write-regions tree))
           (stored-keys (loop for region in regions
                              append (loop for item in (strict-child-atoms source (mp4-write-node-atom region))
                                           collect (mp4-item-key source item))))
           (additions (remove-if (lambda (entry) (or (null (cdr entry))
                                                     (member (car entry) stored-keys :test #'equal)))
                                 patch)))
      (multiple-value-bind (track-layouts fragmented-p)
          (validate-mp4-audio-layout source moov top file)
        (dolist (entry patch)
          (validate-mp4-property-values (car entry) (cdr entry)))
        (when pictures-supplied-p
          (dolist (pic pictures) (mp4-picture-indicator pic)))
        (let ((pictures-ok
                (or (not pictures-supplied-p)
                    (if regions
                        (and (mp4-ilst-pictures-satisfied-p source (mp4-write-node-atom (first regions)) pictures)
                             (every (lambda (r) (mp4-ilst-pictures-satisfied-p source (mp4-write-node-atom r) nil))
                                    (rest regions)))
                        (null pictures)))))
          (dolist (region regions)
            (let ((primary-p (eq region (first regions))))
              (multiple-value-bind (segments changed)
                  (edit-mp4-ilst source (mp4-write-node-atom region) patch
                                 (when primary-p additions)
                                 :pictures (when primary-p pictures)
                                 :pictures-supplied-p (and pictures-supplied-p (not pictures-ok)))
                (setf (mp4-write-node-segments region) segments
                      (mp4-write-node-changed-p region) changed)))))
        (when (and (null regions) (or additions (and pictures-supplied-p pictures)))
          (let* ((segments (mp4-new-metadata-segments additions (when pictures-supplied-p pictures)))
                 (placeholder (make-atom "udta" (atom-end moov) 8 (+ (atom-end moov) 8))))
            (setf (mp4-write-node-children tree)
                  (append (mp4-write-node-children tree)
                          (list (make-mp4-write-node :atom placeholder :segments segments :changed-p t))))))
        (let ((segments (render-mp4-write-node source tree)))
          (when (mp4-write-node-changed-p tree)
            (let ((start (atom-start moov))
                  (end (atom-end moov))
                  (extra-replacements nil))
              (unless (or (= end (source-size source))
                          (= (update-segments-length segments) (- end start)))
                (let* ((index (position moov top))
                       (before (loop for at downfrom (1- index) to 0
                                     for atom = (nth at top)
                                     while (mp4-padding-atom-p atom)
                                     collect atom))
                       (after (loop for atom in (nthcdr (1+ index) top)
                                    while (mp4-padding-atom-p atom)
                                    collect atom)))
                  (when before (setf start (atom-start (car (last before)))))
                  (when after (setf end (atom-end (car (last after)))))
                  (setf segments (mp4-balance-padding segments (- end start)))
                  (unless (or (= end (source-size source))
                              (= (update-segments-length segments) (- end start)))
                    (multiple-value-bind (shifted delta)
                        (mp4-shift-movie-segments source top tree moov track-layouts start end)
                      (when shifted
                        (setf segments shifted))
                      (let ((final-delta (or delta (- (update-segments-length segments) (- end start)))))
                        (when (and fragmented-p (not (zerop final-delta)))
                          (setf extra-replacements
                                (plan-mp4-fragment-offset-updates source top end final-delta))))))))
              (plan-source-replacements source (cons (source-replacement start end segments)
                                                     extra-replacements)))))))))
