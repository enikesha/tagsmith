;;; Matroska (.mka, .mkv) and WebM (.webm) container reader.
;;; Reads EBML header, Segment, SeekHead, Info, Tracks, Tags, and Attachments without buffering
;;; Cluster media payloads.
(in-package #:tagsmith)

(defparameter +mkv-codec-map+
  '(("A_OPUS"           :opus     nil)
    ("A_VORBIS"         :vorbis   nil)
    ("A_FLAC"           :flac     t)
    ("A_AAC"            :aac      nil)
    ("A_MPEG/L3"        :mp3      nil)
    ("A_MPEG/L2"        :mp2      nil)
    ("A_MPEG/L1"        :mp1      nil)
    ("A_ALAC"           :alac     t)
    ("A_PCM/INT/LIT"    :pcm      t)
    ("A_PCM/INT/BIG"    :pcm      t)
    ("A_PCM/FLOAT/IEEE" :pcm      t)
    ("A_AC3"            :ac3      nil)
    ("A_EAC3"           :eac3     nil)
    ("A_DTS"            :dts      nil)
    ("A_WAVPACK4"       :wavpack  t)
    ("A_TTA1"           :tta      t)
    ("A_TRUEHD"         :truehd   t)
    ("A_MLP"            :mlp      t))
  "Matroska audio CodecID mappings to (codec lossless-p).")

(defun mkv-codec-info (codec-id codec-private)
  "Map a Matroska CodecID string (and optional CodecPrivate) to (values codec lossless-p)."
  (when codec-id
    (let ((exact (assoc codec-id +mkv-codec-map+ :test #'string=)))
      (cond
        (exact (values (second exact) (third exact)))
        ((and (>= (length codec-id) 6) (string= codec-id "A_AAC/" :end1 6))
         (values :aac nil))
        ((and (>= (length codec-id) 6) (string= codec-id "A_DTS/" :end1 6))
         (values :dts nil))
        ((and (string= codec-id "A_MS/ACM") codec-private (>= (length codec-private) 2))
         (let* ((raw-tag (u16le codec-private 0))
                (format (if (and (= raw-tag #xfffe) (>= (length codec-private) 26))
                            (u16le codec-private 24)
                            raw-tag)))
           (values (case format
                     ((1 3) :pcm)
                     (#x55 :mp3)
                     (#x50 :mp2)
                     (#xff :aac)
                     (#x160 :wma1)
                     (#x161 :wma2)
                     (#x162 :wma-pro)
                     (#x163 :wma-lossless)
                     (#x2000 :ac3)
                     (t (intern (format nil "WAVE-~4,'0X" format) :keyword)))
                   (and (member format '(1 3 #x163)) t))))
        (t (values nil nil))))))

(defun mkv-codec-private-bits-per-sample (codec codec-private)
  "Fallback bits-per-sample from CodecPrivate for FLAC STREAMINFO or ALAC magic cookie."
  (when codec-private
    (case codec
      (:flac
       ;; CodecPrivate begins with "fLaC" + 4-byte metadata block header + 34-byte STREAMINFO
       (when (and (>= (length codec-private) 42)
                  (octets-equal-p codec-private 0 "fLaC")
                  (= (logand (aref codec-private 4) #x7f) 0))
         (let ((bits (1+ (logior (ash (logand (aref codec-private 20) 1) 4)
                                 (ash (aref codec-private 21) -4)))))
           (when (plusp bits) bits))))
      (:alac
       ;; ALAC specific config is 24 bytes (optionally preceded by 12-byte full-box header "alac")
       (let ((base (cond ((and (>= (length codec-private) 36)
                               (octets-equal-p codec-private 4 "alac"))
                          12)
                         ((>= (length codec-private) 24) 0))))
         (when base
           (let ((bits (aref codec-private (+ base 5))))
             (when (plusp bits) bits))))))))

(defun parse-ebml-header (source)
  "Parse the EBML header at offset 0 of SOURCE.
Returns (values container max-id-width max-size-width header-end) where CONTAINER is :MATROSKA,
:WEBM, or NIL for other EBML DocTypes."
  (let* ((limit (source-size source))
         (head (ebml-read-header-source source 0 limit)))
    (unless (and head (= (ebml-element-id head) +ebml-id-ebml+))
      (return-from parse-ebml-header nil))
    (when (or (ebml-element-unknown-p head) (> (ebml-element-end head) limit))
      (malformed "Truncated or unknown-size EBML header"))
    (let* ((body-len (- (ebml-element-end head) (ebml-element-data-start head)))
           (octets (read-octets source (ebml-element-data-start head) body-len))
           (max-id-width 4)
           (max-size-width 8)
           (doc-type "matroska"))
      (dolist (child (ebml-child-elements-octets octets 0 body-len :strict t))
        (let ((id (ebml-element-id child))
              (ds (ebml-element-data-start child))
              (de (ebml-element-end child)))
          (cond ((= id +ebml-id-max-id-length+)
                 (setf max-id-width (ebml-uint octets ds de)))
                ((= id +ebml-id-max-size-length+)
                 (setf max-size-width (ebml-uint octets ds de)))
                ((= id +ebml-id-doc-type+)
                 (setf doc-type (ebml-string octets ds de :latin-1))))))
      (unless (and (<= 1 max-id-width 4) (<= 1 max-size-width 8))
        (malformed "Unsupported EBMLMaxIDLength or EBMLMaxSizeLength"))
      (let ((container (cond ((string= doc-type "matroska") :matroska)
                             ((string= doc-type "webm") :webm)
                             (t nil))))
        (values container max-id-width max-size-width (ebml-element-end head))))))

(defun find-mkv-segment (source start max-id-width max-size-width)
  "Find the first Segment (0x18538067) element at or after START (skipping Void elements)."
  (let ((limit (source-size source))
        (offset start))
    (loop while (< offset limit)
          do (let ((el (ebml-read-header-source source offset limit
                                                :max-id-width max-id-width
                                                :max-size-width max-size-width)))
               (cond
                 ((= (ebml-element-id el) +mkv-id-segment+)
                  (when (and (not (ebml-element-unknown-p el))
                             (> (ebml-element-end el) limit))
                    (malformed "Matroska Segment extends past end of file"))
                  (return el))
                 ((= (ebml-element-id el) +ebml-id-void+)
                  (when (or (ebml-element-unknown-p el) (> (ebml-element-end el) limit))
                    (malformed "Truncated Void element before Matroska Segment"))
                  (setf offset (ebml-element-end el)))
                 (t (malformed "Unexpected top-level element before Matroska Segment")))))))

(defun parse-mkv-seek-head (octets start end &key strict)
  "Parse SeekHead body OCTETS[START..END). Returns list of (seek-id . seek-position)."
  (let ((seeks nil))
    (dolist (child (ebml-child-elements-octets octets start end :strict strict))
      (let ((id (ebml-element-id child)))
        (cond
          ((= id +ebml-id-crc32+) nil)
          ((= id +ebml-id-void+) nil)
          ((= id +mkv-id-seek+)
           (let ((seek-id nil) (seek-pos nil))
             (dolist (sub (ebml-child-elements-octets octets
                                                      (ebml-element-data-start child)
                                                      (ebml-element-end child)
                                                      :strict strict))
               (let ((sid (ebml-element-id sub))
                     (sds (ebml-element-data-start sub))
                     (sde (ebml-element-end sub)))
                 (cond ((= sid +mkv-id-seek-id+)
                        (when (<= 1 (- sde sds) 4)
                          (setf seek-id (ebml-uint octets sds sde))))
                       ((= sid +mkv-id-seek-position+)
                        (setf seek-pos (ebml-uint octets sds sde))))))
             (when (and seek-id seek-pos)
               (push (cons seek-id seek-pos) seeks))))
          (strict (unsupported-update "Unrecognized child element inside Matroska SeekHead")))))
    (nreverse seeks)))

(defun parse-mkv-info (octets start end &key strict)
  "Parse Info (0x1549A966) body OCTETS[START..END).
Returns (values duration-seconds title writing-app timestamp-scale)."
  (let ((timestamp-scale 1000000)
        (raw-duration nil)
        (title nil)
        (writing-app nil)
        (muxing-app nil))
    (dolist (child (ebml-child-elements-octets octets start end :strict strict))
      (let ((id (ebml-element-id child))
            (ds (ebml-element-data-start child))
            (de (ebml-element-end child)))
        (cond ((= id +mkv-id-timestamp-scale+)
               (let ((v (ebml-uint octets ds de)))
                 (when (plusp v) (setf timestamp-scale v))))
              ((= id +mkv-id-duration+)
               (setf raw-duration (ebml-float octets ds de)))
              ((= id +mkv-id-title+)
               (setf title (ebml-string octets ds de :utf-8)))
              ((= id +mkv-id-writing-app+)
               (setf writing-app (ebml-string octets ds de :utf-8)))
              ((= id +mkv-id-muxing-app+)
               (setf muxing-app (ebml-string octets ds de :utf-8))))))
    (let ((duration (when (and raw-duration (> raw-duration 0.0d0))
                      (/ (* raw-duration timestamp-scale) 1.0d9))))
      (values duration
              (and title (plusp (length title)) title)
              (or (and writing-app (plusp (length writing-app)) writing-app)
                  (and muxing-app (plusp (length muxing-app)) muxing-app))
              timestamp-scale))))

(defstruct mkv-audio-track
  number
  uid
  codec-id
  codec
  lossless-p
  sample-rate
  channels
  bits-per-sample)

(defun parse-mkv-tracks (octets start end)
  "Parse Tracks (0x1654AE6B) body OCTETS[START..END).
Returns (values first-audio-track has-video-p)."
  (let ((first-audio nil)
        (has-video nil))
    (dolist (child (ebml-child-elements-octets octets start end))
      (when (= (ebml-element-id child) +mkv-id-track-entry+)
        (let ((track-num nil) (track-uid nil) (track-type nil)
              (codec-id nil) (codec-private nil)
              (sample-rate 8000.0d0) (output-sample-rate nil)
              (channels 1) (bit-depth nil))
          (dolist (sub (ebml-child-elements-octets octets
                                                   (ebml-element-data-start child)
                                                   (ebml-element-end child)))
            (let ((sid (ebml-element-id sub))
                  (sds (ebml-element-data-start sub))
                  (sde (ebml-element-end sub)))
              (cond ((= sid +mkv-id-track-number+)
                     (setf track-num (ebml-uint octets sds sde)))
                    ((= sid +mkv-id-track-uid+)
                     (setf track-uid (ebml-uint octets sds sde)))
                    ((= sid +mkv-id-track-type+)
                     (setf track-type (ebml-uint octets sds sde)))
                    ((= sid +mkv-id-codec-id+)
                     (setf codec-id (ebml-string octets sds sde :latin-1)))
                    ((= sid +mkv-id-codec-private+)
                     (setf codec-private (subseq octets sds sde)))
                    ((= sid +mkv-id-audio+)
                     (dolist (a (ebml-child-elements-octets octets sds sde))
                       (let ((aid (ebml-element-id a))
                             (ads (ebml-element-data-start a))
                             (ade (ebml-element-end a)))
                         (cond ((= aid +mkv-id-sampling-frequency+)
                                (let ((v (ebml-float octets ads ade)))
                                  (when (and v (> v 0.0d0)) (setf sample-rate v))))
                               ((= aid +mkv-id-output-sampling-frequency+)
                                (let ((v (ebml-float octets ads ade)))
                                  (when (and v (> v 0.0d0)) (setf output-sample-rate v))))
                               ((= aid +mkv-id-channels+)
                                (let ((v (ebml-uint octets ads ade)))
                                  (when (plusp v) (setf channels v))))
                               ((= aid +mkv-id-bit-depth+)
                                (let ((v (ebml-uint octets ads ade)))
                                  (when (plusp v) (setf bit-depth v)))))))))))
          (cond
            ((eql track-type 1) (setf has-video t))
            ((and (eql track-type 2) (null first-audio))
             (multiple-value-bind (codec lossless-p) (mkv-codec-info codec-id codec-private)
               (let* ((eff-rate (round (or output-sample-rate sample-rate)))
                      (eff-bits (when lossless-p
                                  (or bit-depth
                                      (mkv-codec-private-bits-per-sample codec codec-private)))))
                 (setf first-audio
                       (make-mkv-audio-track
                        :number track-num
                        :uid track-uid
                        :codec-id codec-id
                        :codec codec
                        :lossless-p lossless-p
                        :sample-rate (and (plusp eff-rate) eff-rate)
                        :channels channels
                        :bits-per-sample eff-bits)))))))))
    (values first-audio has-video)))

(defun parse-mkv-chapters (octets start end)
  "Parse Matroska Chapters (0x1043A770) body OCTETS[START..END) into CHAPTER structs.
Prefers the default EditionEntry (EditionFlagDefault=1), or the first EditionEntry with chapters."
  (let ((editions nil))
    (dolist (child (ebml-child-elements-octets octets start end))
      (when (= (ebml-element-id child) +mkv-id-edition-entry+)
        (let ((default-p nil)
              (chaps nil))
          (labels ((collect-atom (ds de)
                     (let ((start-ns nil)
                           (end-ns nil)
                           (title nil)
                           (nested nil))
                       (dolist (sub (ebml-child-elements-octets octets ds de))
                         (let ((sid (ebml-element-id sub))
                               (sds (ebml-element-data-start sub))
                               (sde (ebml-element-end sub)))
                           (cond
                             ((= sid +mkv-id-chapter-time-start+)
                              (setf start-ns (ebml-uint octets sds sde)))
                             ((= sid +mkv-id-chapter-time-end+)
                              (setf end-ns (ebml-uint octets sds sde)))
                             ((and (= sid +mkv-id-chapter-display+) (null title))
                              (dolist (d (ebml-child-elements-octets octets sds sde))
                                (when (and (= (ebml-element-id d) +mkv-id-chap-string+) (null title))
                                  (let ((s (ebml-string octets
                                                        (ebml-element-data-start d)
                                                        (ebml-element-end d) :utf-8)))
                                    (when (plusp (length s)) (setf title s))))))
                             ((= sid +mkv-id-chapter-atom+)
                              (push (cons sds sde) nested)))))
                       (when start-ns
                         (push (make-chapter :title title
                                             :start-time (/ start-ns 1000000000)
                                             :end-time (when end-ns (/ end-ns 1000000000)))
                               chaps))
                       (dolist (n (nreverse nested))
                         (collect-atom (car n) (cdr n))))))
            (dolist (sub (ebml-child-elements-octets octets
                                                     (ebml-element-data-start child)
                                                     (ebml-element-end child)))
              (let ((sid (ebml-element-id sub))
                    (sds (ebml-element-data-start sub))
                    (sde (ebml-element-end sub)))
                (cond
                  ((= sid +mkv-id-edition-flag-default+)
                   (setf default-p (plusp (ebml-uint octets sds sde))))
                  ((= sid +mkv-id-chapter-atom+)
                   (collect-atom sds sde))))))
          (when chaps
            (push (cons default-p (nreverse chaps)) editions)))))
    (setf editions (nreverse editions))
    (cdr (or (find-if #'car editions) (first editions)))))

(defun scan-mkv-segment-for-read (source segment max-id-width max-size-width)
  "Locate Info, Tracks, Tags, Attachments, Chapters, and Cluster bounds inside SEGMENT for fast reading.
Scans leading elements before the first Cluster, follows SeekHead pointers (including chained
SeekHeads), and falls back to linear skipping over Clusters when no SeekHead is present."
  (let* ((seg-data (ebml-element-data-start segment))
         (seg-end (ebml-element-end segment))
         (visited (make-hash-table :test 'eql))
         (seek-heads nil)
         (info-elem nil)
         (tracks-elem nil)
         (chapters-elem nil)
         (tags-elems nil)
         (att-elems nil)
         (first-cluster-start nil)
         (cues-start nil))
    (labels ((record-elem (el)
               (let ((st (ebml-element-start el))
                     (id (ebml-element-id el)))
                 (unless (gethash st visited)
                   (setf (gethash st visited) t)
                   (cond
                     ((= id +mkv-id-seek-head+) (push el seek-heads))
                     ((= id +mkv-id-info+) (unless info-elem (setf info-elem el)))
                     ((= id +mkv-id-tracks+) (unless tracks-elem (setf tracks-elem el)))
                     ((= id +mkv-id-chapters+) (unless chapters-elem (setf chapters-elem el)))
                     ((= id +mkv-id-tags+) (push el tags-elems))
                     ((= id +mkv-id-attachments+) (push el att-elems))
                     ((= id +mkv-id-cues+) (unless cues-start (setf cues-start st)))))))
             (process-seek-head (sh)
               (when (and (not (ebml-element-unknown-p sh)) (<= (ebml-element-end sh) seg-end))
                 (let* ((ds (ebml-element-data-start sh))
                        (len (- (ebml-element-end sh) ds))
                        (octets (read-octets source ds len)))
                   (dolist (entry (parse-mkv-seek-head octets 0 len))
                     (let* ((want-id (car entry))
                            (abs-pos (+ seg-data (cdr entry))))
                       (when (and (member want-id (list +mkv-id-seek-head+ +mkv-id-info+
                                                        +mkv-id-tracks+ +mkv-id-chapters+
                                                        +mkv-id-tags+ +mkv-id-attachments+
                                                        +mkv-id-cues+))
                                  (<= seg-data abs-pos)
                                  (< abs-pos seg-end)
                                  (not (gethash abs-pos visited)))
                         (let ((target (handler-case
                                           (ebml-read-header-source source abs-pos seg-end
                                                                    :max-id-width max-id-width
                                                                    :max-size-width max-size-width)
                                         (malformed-file () nil))))
                           (when (and target
                                      (= (ebml-element-id target) want-id)
                                      (not (ebml-element-unknown-p target))
                                      (<= (ebml-element-end target) seg-end))
                             (record-elem target)
                             (when (= want-id +mkv-id-seek-head+)
                               (process-seek-head target)))))))))))
      ;; Pass 1: linear scan before the first Cluster
      (let ((offset seg-data))
        (loop while (< offset seg-end)
              do (let ((el (ebml-read-header-source source offset seg-end
                                                    :max-id-width max-id-width
                                                    :max-size-width max-size-width)))
                   (when (= (ebml-element-id el) +mkv-id-cluster+)
                     (setf first-cluster-start offset)
                     (return))
                   (when (or (ebml-element-unknown-p el) (> (ebml-element-end el) seg-end))
                     (malformed "Truncated or unknown-size header element in Matroska Segment"))
                   (record-elem el)
                   (setf offset (ebml-element-end el)))))
      ;; Pass 2: follow SeekHead pointers (handles post-Cluster Tags, Attachments, Chapters, Cues, Info, Tracks)
      (dolist (sh (nreverse (copy-list seek-heads)))
        (process-seek-head sh))
      ;; Pass 3: if no SeekHead was present, continue scanning past Clusters by skipping Cluster bodies
      (when (and (null seek-heads) first-cluster-start)
        (let ((offset first-cluster-start))
          (loop while (< offset seg-end)
                do (let ((el (ebml-read-header-source source offset seg-end
                                                      :max-id-width max-id-width
                                                      :max-size-width max-size-width)))
                     (when (or (ebml-element-unknown-p el) (> (ebml-element-end el) seg-end))
                       (return))
                     (record-elem el)
                     (setf offset (ebml-element-end el)))))))
    (values info-elem
            tracks-elem
            (sort tags-elems #'< :key #'ebml-element-start)
            (sort att-elems #'< :key #'ebml-element-start)
            first-cluster-start
            cues-start
            chapters-elem)))

(defun read-matroska (source file)
  "Read a Matroska or WebM file into FILE. Returns (values tags pictures)."
  (multiple-value-bind (container max-id-width max-size-width header-end)
      (parse-ebml-header source)
    (unless container
      (return-from read-matroska nil))
    (let ((segment (find-mkv-segment source header-end max-id-width max-size-width)))
      (unless segment
        (malformed "No Segment element in Matroska/WebM file"))
      (setf (audio-file-container file) container)
      (multiple-value-bind (info-elem tracks-elem tags-elems att-elems
                            first-cluster-start cues-start chapters-elem)
          (scan-mkv-segment-for-read source segment max-id-width max-size-width)
        (let ((duration nil) (info-title nil) (writing-app nil)
              (audio-track nil) (has-video nil)
              (all-tag-entries nil) (pictures nil))
          (when chapters-elem
            (let* ((ds (ebml-element-data-start chapters-elem))
                   (len (- (ebml-element-end chapters-elem) ds))
                   (octets (read-octets source ds len))
                   (chaps (parse-mkv-chapters octets 0 len)))
              (when chaps (setf (audio-file-chapters file) chaps))))
          (when info-elem
            (let* ((ds (ebml-element-data-start info-elem))
                   (len (- (ebml-element-end info-elem) ds))
                   (octets (read-octets source ds len)))
              (multiple-value-setq (duration info-title writing-app)
                (parse-mkv-info octets 0 len))))
          (when tracks-elem
            (let* ((ds (ebml-element-data-start tracks-elem))
                   (len (- (ebml-element-end tracks-elem) ds))
                   (octets (read-octets source ds len)))
              (multiple-value-setq (audio-track has-video)
                (parse-mkv-tracks octets 0 len))))
          (dolist (te tags-elems)
            (let* ((ds (ebml-element-data-start te))
                   (len (- (ebml-element-end te) ds))
                   (octets (read-octets source ds len)))
              (setf all-tag-entries
                    (nconc all-tag-entries (parse-mkv-tags-element octets 0 len)))))
          (dolist (ae att-elems)
            (dolist (att (parse-mkv-attachments-source
                          source
                          (ebml-element-data-start ae)
                          (ebml-element-end ae)
                          :max-id-width max-id-width
                          :max-size-width max-size-width))
              (when (mkv-attachment-image-p att)
                (push (mkv-attachment-to-picture att) pictures))))
          (setf pictures (nreverse pictures))
          ;; Populate audio properties
          (when duration
            (setf (audio-file-duration file) duration))
          (when audio-track
            (setf (audio-file-codec file) (mkv-audio-track-codec audio-track)
                  (audio-file-lossless-p file) (mkv-audio-track-lossless-p audio-track)
                  (audio-file-sample-rate file) (mkv-audio-track-sample-rate audio-track)
                  (audio-file-channels file) (mkv-audio-track-channels audio-track)
                  (audio-file-bits-per-sample file) (mkv-audio-track-bits-per-sample audio-track)))
          (let ((tags (merge-mkv-tag-entries all-tag-entries info-title)))
            (multiple-value-bind (track-encoder track-bps)
                (extract-mkv-track-stats all-tag-entries
                                         (and audio-track (mkv-audio-track-uid audio-track)))
              (let ((enc (or track-encoder
                             (first (cdr (assoc "ENCODEDBY" tags :test #'string=)))
                             writing-app)))
                (when enc (setf (audio-file-encoder file) enc)))
              (cond
                (track-bps
                 (setf (audio-file-bit-rate file) track-bps))
                ((and duration (plusp duration) (not has-video))
                 (let* ((seg-end (ebml-element-end segment))
                        (payload-bytes (if first-cluster-start
                                           (max 0 (- (or (and cues-start (> cues-start first-cluster-start) cues-start)
                                                         seg-end)
                                                     first-cluster-start))
                                           (source-size source))))
                   (when (plusp payload-bytes)
                     (setf (audio-file-bit-rate file) (round (* 8 payload-bytes) duration)))))))
            (values tags pictures)))))))
