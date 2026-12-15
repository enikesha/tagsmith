;;; Matroska (.mka/.mkv) and WebM (.webm) reader and writer tests: EBML primitives, codecs,
;;; property-wide text tags, Info.Title interactions, hierarchical TargetTypeValue, embedded
;;; artwork, non-image attachment preservation, Mode 1 zero-shift and Mode 2 SeekHead/Cues
;;; relocation, CRC-32 validation, refusals, no-ops, and failure/publication safety.
(in-package #:tagsmith/tests)
(in-suite tagsmith)

;;; Synthetic Matroska/WebM builders & raw container inspectors

(defun mkv-test-el (id body &key (size-width 1) with-crc-p)
  (tagsmith::ebml-encode-element id body :size-width size-width :with-crc-p with-crc-p))

(defun mkv-test-uint (id value &optional (min-width 1))
  (mkv-test-el id (tagsmith::ebml-encode-uint value min-width)))

(defun mkv-test-str (id text)
  (mkv-test-el id (tagsmith::encode-utf-8 text)))

(defun mkv-test-ebml-header (&optional (doc-type "matroska"))
  (mkv-test-el tagsmith::+ebml-id-ebml+
               (list (mkv-test-uint tagsmith::+ebml-id-version+ 1)
                     (mkv-test-uint tagsmith::+ebml-id-read-version+ 1)
                     (mkv-test-uint tagsmith::+ebml-id-max-id-length+ 4)
                     (mkv-test-uint tagsmith::+ebml-id-max-size-length+ 8)
                     (mkv-test-str tagsmith::+ebml-id-doc-type+ doc-type)
                     (mkv-test-uint tagsmith::+ebml-id-doc-type-version+ 4)
                     (mkv-test-uint tagsmith::+ebml-id-doc-type-read-version+ 2))))

(defun mkv-test-f64-octets (value)
  ;; Exact IEEE-754 big-endian binary64 patterns for common test constants
  (ecase value
    (1000 (octets #x40 #x8f #x40 #x00 #x00 #x00 #x00 #x00))   ; 1000.0
    (44100 (octets #x40 #xe5 #x88 #x80 #x00 #x00 #x00 #x00))  ; 44100.0
    (48000 (octets #x40 #xe7 #x70 #x00 #x00 #x00 #x00 #x00))  ; 48000.0
    (96000 (octets #x40 #xf7 #x70 #x00 #x00 #x00 #x00 #x00)))) ; 96000.0

(defun mkv-test-info (&key title (duration-key 1000) (timestamp-scale 1000000)
                        (writing-app "TestMuxer") with-crc-p extra)
  (let ((parts (list (mkv-test-uint tagsmith::+mkv-id-timestamp-scale+ timestamp-scale)
                     (mkv-test-el tagsmith::+mkv-id-duration+ (mkv-test-f64-octets duration-key))
                     (mkv-test-str tagsmith::+mkv-id-writing-app+ writing-app))))
    (when title
      (setf parts (append parts (list (mkv-test-str tagsmith::+mkv-id-title+ title)))))
    (when extra
      (setf parts (append parts extra)))
    (mkv-test-el tagsmith::+mkv-id-info+ parts :with-crc-p with-crc-p)))

(defun mkv-test-audio-track (&key (number 1) (uid 42) (codec-id "A_OPUS")
                               (rate-key 48000) output-rate-key (channels 2) bit-depth codec-private)
  (let ((audio-parts (list (mkv-test-el tagsmith::+mkv-id-sampling-frequency+ (mkv-test-f64-octets rate-key))
                           (mkv-test-uint tagsmith::+mkv-id-channels+ channels))))
    (when output-rate-key
      (setf audio-parts
            (append audio-parts
                    (list (mkv-test-el tagsmith::+mkv-id-output-sampling-frequency+
                                       (mkv-test-f64-octets output-rate-key))))))
    (when bit-depth
      (setf audio-parts
            (append audio-parts (list (mkv-test-uint tagsmith::+mkv-id-bit-depth+ bit-depth)))))
    (let ((track-parts (list (mkv-test-uint tagsmith::+mkv-id-track-number+ number)
                             (mkv-test-uint tagsmith::+mkv-id-track-uid+ uid 8)
                             (mkv-test-uint tagsmith::+mkv-id-track-type+ 2)
                             (mkv-test-str tagsmith::+mkv-id-codec-id+ codec-id)
                             (mkv-test-el tagsmith::+mkv-id-audio+ audio-parts))))
      (when codec-private
        (setf track-parts
              (append track-parts (list (mkv-test-el tagsmith::+mkv-id-codec-private+ codec-private)))))
      (mkv-test-el tagsmith::+mkv-id-track-entry+ track-parts))))

(defun mkv-test-video-track (&key (number 2) (uid 99))
  (mkv-test-el tagsmith::+mkv-id-track-entry+
               (list (mkv-test-uint tagsmith::+mkv-id-track-number+ number)
                     (mkv-test-uint tagsmith::+mkv-id-track-uid+ uid 8)
                     (mkv-test-uint tagsmith::+mkv-id-track-type+ 1)
                     (mkv-test-str tagsmith::+mkv-id-codec-id+ "V_VP9"))))

(defun mkv-test-cluster (timestamp payload-octets &key position)
  (let ((parts (list (mkv-test-uint tagsmith::+mkv-id-cluster-timestamp+ timestamp))))
    (when position
      (setf parts (append parts (list (mkv-test-uint tagsmith::+mkv-id-cluster-position+ position)))))
    (setf parts (append parts (list (mkv-test-el #xA3 payload-octets))))
    (mkv-test-el tagsmith::+mkv-id-cluster+ parts)))

(defun mkv-test-simple-tag (name value &key language extra)
  (let ((parts (list (mkv-test-str tagsmith::+mkv-id-tag-name+ name)
                     (mkv-test-str tagsmith::+mkv-id-tag-string+ value))))
    (when language
      (setf parts (append parts (list (mkv-test-str tagsmith::+mkv-id-tag-language+ language)))))
    (when extra
      (setf parts (append parts extra)))
    (mkv-test-el tagsmith::+mkv-id-simple-tag+ parts)))

(defun mkv-test-tag (simple-tags &key target-type-value target-type track-uid)
  (let ((tparts nil))
    (when target-type-value
      (push (mkv-test-uint tagsmith::+mkv-id-target-type-value+ target-type-value) tparts))
    (when target-type
      (push (mkv-test-str tagsmith::+mkv-id-target-type+ target-type) tparts))
    (when track-uid
      (push (mkv-test-uint tagsmith::+mkv-id-tag-track-uid+ track-uid 8) tparts))
    (mkv-test-el tagsmith::+mkv-id-tag+
                 (cons (mkv-test-el tagsmith::+mkv-id-targets+ (nreverse tparts))
                       simple-tags))))

(defun mkv-test-cues (entries &key with-crc-p)
  "Build Cues from ENTRIES of (time track cluster-pos &optional ref-cluster-pos)."
  (mkv-test-el
   tagsmith::+mkv-id-cues+
   (loop for entry in entries
         collect (destructuring-bind (time track pos &optional ref-pos) entry
                   (let ((tp (list (mkv-test-uint tagsmith::+mkv-id-cue-track+ track)
                                   (mkv-test-uint tagsmith::+mkv-id-cue-cluster-position+ pos))))
                     (when ref-pos
                       (setf tp (append tp (list (mkv-test-el tagsmith::+mkv-id-cue-reference+
                                                              (list (mkv-test-uint #x96 time)
                                                                    (mkv-test-uint tagsmith::+mkv-id-cue-ref-cluster+
                                                                                   ref-pos)))))))
                     (mkv-test-el tagsmith::+mkv-id-cue-point+
                                  (list (mkv-test-uint tagsmith::+mkv-id-cue-time+ time)
                                        (mkv-test-el tagsmith::+mkv-id-cue-track-positions+ tp))))))
   :with-crc-p with-crc-p))

(defun mkv-test-segment-elements (bytes)
  "Inspect raw Matroska/WebM BYTES. Returns (values seg-data-start top-elements) where each element
is (list id start data-start end)."
  (let* ((ebml (tagsmith::ebml-parse-element-octets bytes 0 (length bytes)))
         (seg (tagsmith::ebml-parse-element-octets bytes (tagsmith::ebml-element-end ebml) (length bytes)))
         (seg-data (tagsmith::ebml-element-data-start seg))
         (seg-end (tagsmith::ebml-element-end seg))
         (children (tagsmith::ebml-child-elements-octets bytes seg-data seg-end :strict t)))
    (values seg-data
            (mapcar (lambda (el)
                      (list (tagsmith::ebml-element-id el)
                            (tagsmith::ebml-element-start el)
                            (tagsmith::ebml-element-data-start el)
                            (tagsmith::ebml-element-end el)))
                    children))))

(defun mkv-test-cluster-payloads (bytes)
  (multiple-value-bind (seg-data elems) (mkv-test-segment-elements bytes)
    (declare (ignore seg-data))
    (loop for (id st nil en) in elems
          when (= id tagsmith::+mkv-id-cluster+)
            collect (subseq bytes st en))))

(defun mkv-test-verify-structure (bytes)
  "Verify every CRC-32, every SeekHead pointer, and every Cues CueClusterPosition/CueRefCluster."
  (multiple-value-bind (seg-data elems) (mkv-test-segment-elements bytes)
    (let ((by-rel (make-hash-table :test 'eql))
          (cluster-rels (make-hash-table :test 'eql)))
      (dolist (e elems)
        (destructuring-bind (id st ds en) e
          (let ((rel (- st seg-data)))
            (setf (gethash rel by-rel) id)
            (when (= id tagsmith::+mkv-id-cluster+)
              (setf (gethash rel cluster-rels) t))
            (when (member id (list tagsmith::+mkv-id-seek-head+ tagsmith::+mkv-id-info+
                                   tagsmith::+mkv-id-tracks+ tagsmith::+mkv-id-tags+
                                   tagsmith::+mkv-id-attachments+ tagsmith::+mkv-id-cues+))
              (multiple-value-bind (had-crc valid) (tagsmith::ebml-verify-crc32 bytes ds en)
                (when had-crc
                  (is-true valid "Valid CRC-32 on element 0x~X" id)))))))
      ;; Verify every SeekHead entry points to the exact element ID at seg-data + pos
      (dolist (e elems)
        (destructuring-bind (id st ds en) e
          (declare (ignore st))
          (when (= id tagsmith::+mkv-id-seek-head+)
            (dolist (seek (tagsmith::parse-mkv-seek-head bytes ds en :strict t))
              (is (eql (car seek) (gethash (cdr seek) by-rel))
                  "SeekHead entry 0x~X at +~D matches actual element" (car seek) (cdr seek))))))
      ;; Verify every CueClusterPosition and CueRefCluster points to an actual Cluster start
      (dolist (e elems)
        (destructuring-bind (id st ds en) e
          (declare (ignore st))
          (when (= id tagsmith::+mkv-id-cues+)
            (dolist (cp (tagsmith::ebml-child-elements-octets bytes ds en :strict t))
              (when (= (tagsmith::ebml-element-id cp) tagsmith::+mkv-id-cue-point+)
                (dolist (sub (tagsmith::ebml-child-elements-octets
                              bytes (tagsmith::ebml-element-data-start cp) (tagsmith::ebml-element-end cp) :strict t))
                  (when (= (tagsmith::ebml-element-id sub) tagsmith::+mkv-id-cue-track-positions+)
                    (dolist (tp (tagsmith::ebml-child-elements-octets
                                 bytes (tagsmith::ebml-element-data-start sub) (tagsmith::ebml-element-end sub) :strict t))
                      (let ((tid (tagsmith::ebml-element-id tp))
                            (tds (tagsmith::ebml-element-data-start tp))
                            (tde (tagsmith::ebml-element-end tp)))
                        (cond
                          ((= tid tagsmith::+mkv-id-cue-cluster-position+)
                           (let ((pos (tagsmith::ebml-uint bytes tds tde)))
                             (is-true (gethash pos cluster-rels)
                                      "CueClusterPosition +~D lands on Cluster" pos)))
                          ((= tid tagsmith::+mkv-id-cue-reference+)
                           (dolist (rc (tagsmith::ebml-child-elements-octets bytes tds tde :strict t))
                             (when (= (tagsmith::ebml-element-id rc) tagsmith::+mkv-id-cue-ref-cluster+)
                               (let ((rpos (tagsmith::ebml-uint bytes
                                                              (tagsmith::ebml-element-data-start rc)
                                                              (tagsmith::ebml-element-end rc))))
                                 (is-true (gethash rpos cluster-rels)
                                          "CueRefCluster +~D lands on Cluster" rpos))))))))))))))))))

;;; 1. EBML primitive tests

(test ebml-vint-float-void-and-crc
  ;; Element ID round-trip across 1..4 octets
  (dolist (id (list #xEC #xBF #x4282 #x2AD7B1 #x1A45DFA3 #x18538067))
    (let ((enc (tagsmith::ebml-encode-id id)))
      (multiple-value-bind (dec next width) (tagsmith::ebml-read-id enc 0 (length enc))
        (is (= id dec))
        (is (= (length enc) next))
        (is (= (length enc) width)))))
  ;; Size VINT round-trip across all widths + non-shortest widths
  (dolist (sz (list 0 1 126 127 128 16382 16383 16384 2097150 2097151 #x100000000))
    (let ((enc (tagsmith::ebml-encode-size sz)))
      (multiple-value-bind (dec next width unk) (tagsmith::ebml-read-size enc 0 (length enc))
        (is (= sz dec))
        (is (= (length enc) next))
        (is (= (length enc) width))
        (is (null unk)))))
  ;; Non-shortest 8-byte size VINT
  (let ((wide (tagsmith::ebml-encode-size 42 :min-width 8)))
    (is (= 8 (length wide)))
    (multiple-value-bind (dec next width unk) (tagsmith::ebml-read-size wide 0 8)
      (is (= 42 dec)) (is (= 8 next)) (is (= 8 width)) (is (null unk))))
  ;; Unknown-size sentinel detection (1-byte 0xFF and 8-byte 0x01FFFFFFFFFFFFFF)
  (multiple-value-bind (dec next width unk) (tagsmith::ebml-read-size (octets #xff) 0 1)
    (is (null dec)) (is (= 1 next)) (is (= 1 width)) (is-true unk))
  (multiple-value-bind (dec next width unk)
      (tagsmith::ebml-read-size (octets #x01 #xff #xff #xff #xff #xff #xff #xff) 0 8)
    (is (null dec)) (is (= 8 next)) (is (= 8 width)) (is-true unk))
  ;; Portable IEEE-754 binary32 & binary64 decoding
  (is (< (abs (- 48000.0d0 (tagsmith::ebml-float (octets #x47 #x3b #x80 #x00) 0 4))) 0.001d0))
  (is (< (abs (- 44100.0d0 (tagsmith::ebml-float (mkv-test-f64-octets 44100) 0 8))) 0.001d0))
  (is (= 0.0d0 (tagsmith::ebml-float (octets) 0 0)))
  (is (null (tagsmith::ebml-float (octets #x7f #x80 #x00 #x00) 0 4))) ; +Inf
  (is (null (tagsmith::ebml-float (octets #x7f #xf8 #x00 #x00 #x00 #x00 #x00 #x00) 0 8))) ; NaN
  ;; Void sizes across 1->2 byte VINT boundary
  (dolist (sz '(2 3 128 129 130 500))
    (let ((v (tagsmith::ebml-make-void sz)))
      (is (= sz (length v)))
      (let ((el (tagsmith::ebml-parse-element-octets v 0 sz)))
        (is (= tagsmith::+ebml-id-void+ (tagsmith::ebml-element-id el)))
        (is (= sz (tagsmith::ebml-element-end el))))))
  ;; Pad-to-slot handles gap=0, gap=1 (VINT widen!), gap=2, gap=50, and overflow=NIL
  (let* ((body (tagsmith::encode-utf-8 "Hello"))
         (base-len (length (tagsmith::ebml-encode-element tagsmith::+mkv-id-title+ body))))
    (is (null (tagsmith::ebml-pad-element-to-slot tagsmith::+mkv-id-title+ body (1- base-len))))
    (dolist (gap '(0 1 2 3 50))
      (let ((slot (tagsmith::ebml-pad-element-to-slot tagsmith::+mkv-id-title+ body (+ base-len gap))))
        (is (= (+ base-len gap) (length slot)))
        (let ((children (tagsmith::ebml-child-elements-octets slot 0 (length slot) :strict t)))
          (is (= tagsmith::+mkv-id-title+ (tagsmith::ebml-element-id (first children))))
          (is (equal "Hello" (tagsmith::ebml-string slot
                                                  (tagsmith::ebml-element-data-start (first children))
                                                  (tagsmith::ebml-element-end (first children)))))))))
  ;; CRC-32 element round-trip
  (let* ((el (tagsmith::ebml-encode-element tagsmith::+mkv-id-info+
                                          (list (mkv-test-uint tagsmith::+mkv-id-timestamp-scale+ 1000000))
                                          :with-crc-p t))
         (parsed (tagsmith::ebml-parse-element-octets el 0 (length el))))
    (multiple-value-bind (had valid)
        (tagsmith::ebml-verify-crc32 el (tagsmith::ebml-element-data-start parsed)
                                   (tagsmith::ebml-element-end parsed))
      (is-true had)
      (is-true valid))))

;;; 2. Reader codec coverage, multi-track, SeekHead-less, chained SeekHead, unknown-size Segment

(test matroska-reader-codecs-and-layouts
  ;; Multiple audio CodecIDs + OutputSamplingFrequency
  (let ((cases '(("A_VORBIS" :vorbis nil nil nil)
                 ("A_AAC/MPEG4/LC" :aac nil nil nil)
                 ("A_MPEG/L3" :mp3 nil nil nil)
                 ("A_MPEG/L2" :mp2 nil nil nil)
                 ("A_MPEG/L1" :mp1 nil nil nil)
                 ("A_ALAC" :alac t 24 nil)
                 ("A_PCM/INT/LIT" :pcm t 24 nil)
                 ("A_PCM/FLOAT/IEEE" :pcm t 32 nil)
                 ("A_AC3" :ac3 nil nil nil)
                 ("A_EAC3" :eac3 nil nil nil)
                 ("A_DTS" :dts nil nil nil)
                 ("A_WAVPACK4" :wavpack t 24 nil)
                 ("A_TTA1" :tta t 16 nil)
                 ("A_TRUEHD" :truehd t 24 nil))))
    (dolist (c cases)
      (destructuring-bind (cid codec lossless bits extra-priv) c
        (let* ((seg (mkv-test-el tagsmith::+mkv-id-segment+
                                 (list (mkv-test-info :title "Codec Test")
                                       (mkv-test-el tagsmith::+mkv-id-tracks+
                                                    (list (mkv-test-audio-track
                                                           :codec-id cid
                                                           :rate-key 44100
                                                           :output-rate-key (if (eq codec :aac) 96000 nil)
                                                           :bit-depth (or bits 16)
                                                           :codec-private extra-priv)))
                                       (mkv-test-cluster 0 (octets 1 2 3 4)))))
               (bytes (octets (mkv-test-ebml-header "matroska") seg)))
          (with-temporary-file (path bytes :type "mka")
            (let ((f (read-audio-file path)))
              (is (eq :matroska (tagsmith:audio-file-container f)))
              (is (eq codec (tagsmith:audio-file-codec f)) "CodecID ~A" cid)
              (is (eq lossless (and (tagsmith:audio-file-lossless-p f) t)) "Lossless ~A" cid)
              (is (= (if (eq codec :aac) 96000 44100) (tagsmith:audio-file-sample-rate f)))
              (is (eql bits (tagsmith:audio-file-bits-per-sample f)) "Bits ~A" cid)))))))

  ;; A_MS/ACM PCM + multi-track video+audio + SeekHead-less tail Tags + unknown-size Segment
  (let* ((wav-priv (make-array 18 :element-type '(unsigned-byte 8) :initial-element 0))
         (_ (setf (aref wav-priv 0) 1)) ; WAVE_FORMAT_PCM
         (tracks (mkv-test-el tagsmith::+mkv-id-tracks+
                              (list (mkv-test-video-track :number 1 :uid 10)
                                    (mkv-test-audio-track :number 2 :uid 20
                                                          :codec-id "A_MS/ACM"
                                                          :rate-key 48000 :channels 2 :bit-depth 16
                                                          :codec-private wav-priv))))
         (tags (mkv-test-el tagsmith::+mkv-id-tags+
                            (list (mkv-test-tag (list (mkv-test-simple-tag "ARTIST" "Tail Artist")))
                                  (mkv-test-tag (list (mkv-test-simple-tag "ENCODER" "CustomEnc")
                                                      (mkv-test-simple-tag "BPS" "256000"))
                                                :track-uid 20))))
         (seg-body (octets (mkv-test-info :title "MultiTrack")
                           tracks
                           (mkv-test-cluster 0 (octets 10 20 30))
                           tags))
         (bytes (octets (mkv-test-ebml-header "matroska")
                        (tagsmith::ebml-encode-id tagsmith::+mkv-id-segment+)
                        (octets #x01 #xff #xff #xff #xff #xff #xff #xff)
                        seg-body)))
    (declare (ignore _))
    (with-temporary-file (path bytes :type "mkv")
      (let ((f (read-audio-file path)))
        (is (eq :matroska (tagsmith:audio-file-container f)))
        (is (eq :pcm (tagsmith:audio-file-codec f)))
        (is-true (tagsmith:audio-file-lossless-p f))
        (is (= 16 (tagsmith:audio-file-bits-per-sample f)))
        (is (= 256000 (tagsmith:audio-file-bit-rate f)))
        (is (equal "CustomEnc" (tagsmith:audio-file-encoder f)))
        (is (equal "MultiTrack" (tag f "TITLE")))
        (is (equal "Tail Artist" (tag f "ARTIST")))
        ;; UID-scoped track stats must NOT pollute audio-file-tags
        (is (null (tag f "BPS")))
        (is (null (tag f "ENCODER"))))))

  ;; Non-Matroska EBML DocType returns NIL (not malformed, not misdetected as MPEG)
  (let ((bytes (octets (mkv-test-ebml-header "otherdoc") (octets 0 1 2 3 4 5))))
    (with-temporary-file (path bytes :type "ebml")
      (is (null (read-audio-file path))))))

;;; 3. Text tag writing: add/replace/remove, Unicode, multi-value, distinct keys, no-op, preservation

(test matroska-and-webm-text-tag-round-trip
  (dolist (spec '(("matroska-opus.mka" "mka")
                  ("matroska-flac.mka" "mka")
                  ("webm-opus.webm" "webm")))
    (destructuring-bind (fixture-name ext) spec
      (with-temporary-file (path (file-octets (fixture fixture-name)) :type ext)
        (let* ((orig-bytes (file-octets path))
               (orig-clusters (mkv-test-cluster-payloads orig-bytes))
               (orig-file (read-audio-file path))
               (patch '(("TITLE" "Ñew Tïtle 🎵")
                        ("ARTIST" "Artist One" "Artist Two")
                        ("ALBUMARTIST" "Canonical AA")
                        ("ALBUM ARTIST" "Spaced AA")
                        ("GENRE" "Ambient" "Electronic")
                        ("TRACKNUMBER" "4/10")
                        ("TRACKTOTAL" "10")
                        ("DISCNUMBER" "2")
                        ("DISCTOTAL" "3")
                        ("DATE" "2026-12-15")
                        ("ORIGINALDATE" "1994")
                        ("LABEL" "Warp")
                        ("CATALOGNUMBER" "WARPCD21")
                        ("ENCODEDBY" "Tagsmith")
                        ("COMMENT" "Line 1")
                        ("MUSICBRAINZ_ALBUMID" "12345678-1234-1234-1234-123456789abc")
                        ("CUSTOM_FIELD" "Custom One" "Custom Two"))))
          ;; Update tags
          (multiple-value-bind (updated changed-p) (tagsmith:update-tags path patch)
            (is-true changed-p "~A changed" fixture-name)
            (let ((new-bytes (file-octets path)))
              (mkv-test-verify-structure new-bytes)
              (is (equalp orig-clusters (mkv-test-cluster-payloads new-bytes))
                  "~A clusters byte-identical" fixture-name))
            (dolist (entry patch)
              (is (equal (cdr entry) (tagsmith:tag-values updated (car entry)))
                  "~A key ~A" fixture-name (car entry)))
            (is (equal "Älbum" (tag updated "ALBUM")))
            (is (= (length (tagsmith:audio-file-pictures orig-file))
                   (length (tagsmith:audio-file-pictures updated))))
            (is (equal (tagsmith:audio-file-encoder orig-file)
                       (tagsmith:audio-file-encoder updated)))
            (let ((reread (read-audio-file path)))
              (is (equal (tagsmith:audio-file-tags updated) (tagsmith:audio-file-tags reread)))))

          ;; Satisfied re-application is a true no-op (never stages or renames)
          (let ((before (file-octets path))
                (staged-p nil))
            (let ((tagsmith::*tag-update-checkpoint*
                    (lambda (stage candidate)
                      (declare (ignore stage candidate))
                      (setf staged-p t))))
              (multiple-value-bind (snap changed-p) (tagsmith:update-tags path patch)
                (is (null changed-p) "~A satisfied no-op" fixture-name)
                (is (null staged-p) "~A no-op did not stage" fixture-name)
                (is (equalp before (file-octets path)))
                (is (equal "Ñew Tïtle 🎵" (tag snap "TITLE"))))))

          ;; Multi-value TITLE clears Info.Title and stores ordered SimpleTags
          (multiple-value-bind (multi changed-p)
              (tagsmith:update-tags path '(("TITLE" "Title A" "Title B")))
            (is-true changed-p)
            (is (equal '("Title A" "Title B") (tagsmith:tag-values multi "TITLE")))
            (mkv-test-verify-structure (file-octets path))
            (is (equalp orig-clusters (mkv-test-cluster-payloads (file-octets path)))))

          ;; Large 80 KB comment growth forces tail relocation (Mode 1 zero-shift on FFmpeg fixtures!)
          (let ((big (make-string 80000 :initial-element #\X)))
            (multiple-value-bind (grown changed-p)
                (tagsmith:update-tags path `(("COMMENT" ,big)))
              (is-true changed-p)
              (is (equal big (tag grown "COMMENT")))
              (let ((grown-bytes (file-octets path)))
                (mkv-test-verify-structure grown-bytes)
                (is (equalp orig-clusters (mkv-test-cluster-payloads grown-bytes))))))

          ;; Delete every edited key + ALBUM, leaving only untouched ENCODER
          (let ((deletes (cons '("ALBUM") (mapcar (lambda (e) (list (car e))) patch))))
            (multiple-value-bind (cleaned changed-p) (tagsmith:update-tags path deletes)
              (is-true changed-p)
              (is (null (tag cleaned "TITLE")))
              (is (null (tag cleaned "ARTIST")))
              (is (null (tag cleaned "ALBUM")))
              (is (null (tag cleaned "COMMENT")))
              (is (equal "Lavf62.12.101" (tag cleaned "ENCODER")))
              (mkv-test-verify-structure (file-octets path))
              (is (equalp orig-clusters (mkv-test-cluster-payloads (file-octets path)))))))))))

;;; 4. Property-wide contract across Info.Title, multiple Tags blocks, hierarchical TargetTypeValue,
;;;    binary/nested SimpleTags, and non-image attachments

(test matroska-property-wide-multi-storage-and-preservation
  ;; Case A: Tags has TITLE="Current", Info.Title has "Old", Tag2 has TITLE="Stale" + ARTIST="Keep"
  (let* ((info (mkv-test-info :title "Old" :with-crc-p t))
         (tracks (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track))))
         (binary-st (mkv-test-el tagsmith::+mkv-id-simple-tag+
                                 (list (mkv-test-str tagsmith::+mkv-id-tag-name+ "OPAQUE_BIN")
                                       (mkv-test-el tagsmith::+mkv-id-tag-binary+ (octets #xde #xad #xbe #xef)))))
         (nested-st (mkv-test-simple-tag "SORTED_TAG" "KeepMe"
                                         :language "jpn"
                                         :extra (list (mkv-test-simple-tag "SORT_WITH" "SortKey"))))
         (tag1 (mkv-test-tag (list (mkv-test-simple-tag "TITLE" "Current")
                                   (mkv-test-simple-tag "ARTIST" "One")
                                   (mkv-test-simple-tag "ARTIST" "Two")
                                   binary-st
                                   nested-st)))
         (tag2 (mkv-test-tag (list (mkv-test-simple-tag "TITLE" "Stale")
                                   (mkv-test-simple-tag "ARTIST" "Hidden")
                                   (mkv-test-simple-tag "ALBUM" "KeepAlbum"))))
         (tags1 (mkv-test-el tagsmith::+mkv-id-tags+ (list tag1) :with-crc-p t))
         (tags2 (mkv-test-el tagsmith::+mkv-id-tags+ (list tag2) :with-crc-p t))
         (cluster (mkv-test-cluster 0 (octets 1 2 3 4 5 6)))
         (seg (mkv-test-el tagsmith::+mkv-id-segment+ (list info tracks tags1 cluster tags2)))
         (bytes (octets (mkv-test-ebml-header "matroska") seg)))
    (with-temporary-file (path bytes :type "mka")
      (let ((f (read-audio-file path)))
        (is (equal '("Current") (tagsmith:tag-values f "TITLE")))
        (is (equal '("One" "Two") (tagsmith:tag-values f "ARTIST")))
        (is (equal '("KeepAlbum") (tagsmith:tag-values f "ALBUM")))
        (is (null (tag f "OPAQUE_BIN"))))

      ;; Setting TITLE="Current" MUST NOT be a no-op because Info.Title="Old" and Tag2 TITLE="Stale"!
      (multiple-value-bind (f1 changed-p) (tagsmith:update-tags path '(("TITLE" "Current")))
        (is-true changed-p "Stale Info.Title and Tag2 TITLE must not be a no-op")
        (is (equal '("Current") (tagsmith:tag-values f1 "TITLE")))
        (is (equal '("One" "Two") (tagsmith:tag-values f1 "ARTIST")))
        (is (equal '("KeepAlbum") (tagsmith:tag-values f1 "ALBUM")))
        (mkv-test-verify-structure (file-octets path)))

      ;; Now re-applying TITLE="Current" IS a no-op!
      (multiple-value-bind (f2 changed-p) (tagsmith:update-tags path '(("TITLE" "Current")))
        (is (null changed-p))
        (is (equal '("Current") (tagsmith:tag-values f2 "TITLE"))))

      ;; Deleting TITLE removes BOTH Tags TITLE and Info.Title, preserving ARTIST, ALBUM, binary, nested!
      (multiple-value-bind (f3 changed-p) (tagsmith:update-tags path '(("TITLE")))
        (is-true changed-p)
        (is (null (tag f3 "TITLE")))
        (is (equal '("One" "Two") (tagsmith:tag-values f3 "ARTIST")))
        (is (equal '("KeepAlbum") (tagsmith:tag-values f3 "ALBUM")))
        (is (equal '("KeepMe") (tagsmith:tag-values f3 "SORTED_TAG")))
        (let ((raw (file-octets path)))
          (is-true (search (octets #xde #xad #xbe #xef) raw))
          (is-true (tagsmith::search-octets "SORT_WITH" raw))
          (is-true (tagsmith::search-octets "jpn" raw))))

      ;; Deleting ARTIST removes both Tag1 ("One" "Two") and Tag2 ("Hidden"), preserving Tag2 ALBUM!
      (multiple-value-bind (f4 changed-p) (tagsmith:update-tags path '(("ARTIST")))
        (is-true changed-p)
        (is (null (tag f4 "ARTIST")))
        (is (equal '("KeepAlbum") (tagsmith:tag-values f4 "ALBUM")))
        (mkv-test-verify-structure (file-octets path)))))

  ;; Case B: Hierarchical TargetTypeValue=50 (Album) + TargetTypeValue=30 (Track)
  (let* ((album-tag (mkv-test-tag (list (mkv-test-simple-tag "TITLE" "Album Name")
                                        (mkv-test-simple-tag "ARTIST" "Album Artist")
                                        (mkv-test-simple-tag "PART_NUMBER" "2")
                                        (mkv-test-simple-tag "TOTAL_PARTS" "3"))
                                  :target-type-value 50 :target-type "ALBUM"))
         (track-tag (mkv-test-tag (list (mkv-test-simple-tag "TITLE" "Track Name")
                                        (mkv-test-simple-tag "ARTIST" "Track Artist")
                                        (mkv-test-simple-tag "PART_NUMBER" "5")
                                        (mkv-test-simple-tag "TOTAL_PARTS" "12"))
                                  :target-type-value 30 :target-type "TRACK"))
         (collection-tag (mkv-test-tag (list (mkv-test-simple-tag "TITLE" "Box Set"))
                                       :target-type-value 70 :target-type "COLLECTION"))
         (seg (mkv-test-el tagsmith::+mkv-id-segment+
                           (list (mkv-test-info)
                                 (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track)))
                                 (mkv-test-el tagsmith::+mkv-id-tags+ (list album-tag track-tag collection-tag))
                                 (mkv-test-cluster 0 (octets 9 8 7)))))
         (bytes (octets (mkv-test-ebml-header "matroska") seg)))
    (with-temporary-file (path bytes :type "mka")
      (let ((f (read-audio-file path)))
        (is (equal "Track Name" (tag f "TITLE")))
        (is (equal "Track Artist" (tag f "ARTIST")))
        (is (equal "Album Name" (tag f "ALBUM")))
        (is (equal "Album Artist" (tag f "ALBUMARTIST")))
        (is (= 5 (tagsmith:track-number f)))
        (is (= 12 (tagsmith:track-total f)))
        (is (= 2 (tagsmith:disc-number f)))
        (is (= 3 (tagsmith:disc-total f))))
      (multiple-value-bind (f2 changed-p)
          (tagsmith:update-tags path '(("ALBUM" "Updated Album") ("TITLE" "Updated Track")))
        (is-true changed-p)
        (is (equal "Updated Album" (tag f2 "ALBUM")))
        (is (equal "Updated Track" (tag f2 "TITLE")))
        (is (equal "Album Artist" (tag f2 "ALBUMARTIST")))
        (is (equal "Track Artist" (tag f2 "ARTIST")))
        (is-true (tagsmith::search-octets "Box Set" (file-octets path)))
        (mkv-test-verify-structure (file-octets path))))))

;;; 5. Mode 2 full-shift layout: SeekHead-less + Cues + CueRefCluster, front-Cues, growing Info.Title

(test matroska-mode2-shift-and-cues-relocation
  ;; SeekHead-less multi-Cluster Matroska file with Cues referencing both Clusters + CueRefCluster
  (let* ((info (mkv-test-info :title "Short" :with-crc-p t))
         (tracks (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track)) :with-crc-p t))
         (cl1 (mkv-test-cluster 0 (make-array 40 :element-type '(unsigned-byte 8) :initial-element #x11)))
         (cl2 (mkv-test-cluster 500 (make-array 50 :element-type '(unsigned-byte 8) :initial-element #x22)))
         (cl1-pos (+ (length info) (length tracks)))
         (cl2-pos (+ cl1-pos (length cl1)))
         (cues (mkv-test-cues (list (list 0 1 cl1-pos)
                                    (list 500 1 cl2-pos cl1-pos))
                              :with-crc-p t))
         (seg (mkv-test-el tagsmith::+mkv-id-segment+ (list info tracks cl1 cl2 cues)))
         (bytes (octets (mkv-test-ebml-header "matroska") seg)))
    (with-temporary-file (path bytes :type "mka")
      (let ((long-title (make-string 200 :initial-element #\T)))
        (multiple-value-bind (f changed-p)
            (tagsmith:update-tags path `(("TITLE" ,long-title) ("ARTIST" "Shifted Artist")))
          (is-true changed-p)
          (is (equal long-title (tag f "TITLE")))
          (is (equal "Shifted Artist" (tag f "ARTIST")))
          (let ((new-bytes (file-octets path)))
            (mkv-test-verify-structure new-bytes)
            (is (equalp (list cl1 cl2) (mkv-test-cluster-payloads new-bytes))))))))

  ;; Front-Cues layout (Cues before Clusters) shifted by growing Info.Title
  (let* ((info (mkv-test-info :title "A"))
         (tracks (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track))))
         (cl1 (mkv-test-cluster 0 (octets #xaa #xbb #xcc)))
         (cues-est (mkv-test-cues (list (list 0 1 (+ (length info) (length tracks) 32)))))
         (cl1-pos (+ (length info) (length tracks) (length cues-est)))
         (cues (mkv-test-cues (list (list 0 1 cl1-pos))))
         (cues (if (= (length cues) (length cues-est))
                   cues
                   (mkv-test-cues (list (list 0 1 (+ (length info) (length tracks) (length cues)))))))
         (seg (mkv-test-el tagsmith::+mkv-id-segment+ (list info tracks cues cl1)))
         (bytes (octets (mkv-test-ebml-header "matroska") seg)))
    (with-temporary-file (path bytes :type "mka")
      (multiple-value-bind (f changed-p)
          (tagsmith:update-tags path '(("TITLE" "Much Longer Front-Cues Title") ("GENRE" "Jazz")))
        (is-true changed-p)
        (is (equal "Much Longer Front-Cues Title" (tag f "TITLE")))
        (is (equal "Jazz" (tag f "GENRE")))
        (let ((new-bytes (file-octets path)))
          (mkv-test-verify-structure new-bytes)
          (is (equalp (list cl1) (mkv-test-cluster-payloads new-bytes))))))))

;;; 6. Embedded artwork writing (Matroska + non-image preservation + WebM refusal)

(test matroska-artwork-writing-and-webm-refusal
  (let* ((png (octets #x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a
                      (make-array 24 :element-type '(unsigned-byte 8) :initial-element #x42)))
         (jpg (octets #xff #xd8 #xff #xe0
                      (make-array 20 :element-type '(unsigned-byte 8) :initial-element #x77)))
         (webp (octets "RIFF" #x10 #x00 #x00 #x00 "WEBP"
                       (make-array 12 :element-type '(unsigned-byte 8) :initial-element #x99)))
         (pic1 (tagsmith:make-picture :data png :type 3 :description "Front Cover"))
         (pic2 (tagsmith:make-picture :data jpg :type 3 :description "Second Front"))
         (pic3 (tagsmith:make-picture :data webp :type 4 :description "Back Cover"))
         (pic4 (tagsmith:make-picture :data png :type 6 :description "Disc")))
    ;; Add multiple pictures (including duplicate type 3) to matroska-flac.mka
    (with-temporary-file (path (file-octets (fixture "matroska-flac.mka")) :type "mka")
      (let ((orig-clusters (mkv-test-cluster-payloads (file-octets path))))
        (multiple-value-bind (f changed-p)
            (tagsmith:update-pictures path (list pic1 pic2 pic3 pic4))
          (is-true changed-p)
          (is (= 4 (length (tagsmith:audio-file-pictures f))))
          (let ((pics (tagsmith:audio-file-pictures f)))
            (is (equal '(3 3 4 6) (mapcar #'tagsmith:picture-type pics)))
            (is (equal '("image/png" "image/jpeg" "image/webp" "image/png")
                       (mapcar #'tagsmith:picture-mime-type pics)))
            (is (equal '("Front Cover" "Second Front" "Back Cover" "Disc")
                       (mapcar #'tagsmith:picture-description pics)))
            (is (equalp png (tagsmith:read-picture-data f (first pics))))
            (is (equalp jpg (tagsmith:read-picture-data f (second pics))))
            (is (equalp webp (tagsmith:read-picture-data f (third pics)))))
          (mkv-test-verify-structure (file-octets path))
          (is (equalp orig-clusters (mkv-test-cluster-payloads (file-octets path)))))

        ;; Satisfied re-application is a true no-op
        (let ((before (file-octets path))
              (staged-p nil))
          (let ((tagsmith::*tag-update-checkpoint*
                  (lambda (stage candidate)
                    (declare (ignore stage candidate))
                    (setf staged-p t))))
            (multiple-value-bind (f changed-p)
                (tagsmith:update-pictures path (list pic1 pic2 pic3 pic4))
              (declare (ignore f))
              (is (null changed-p))
              (is (null staged-p))
              (is (equalp before (file-octets path))))))

        ;; Combined update-tags + :pictures replaces both in one atomic replacement
        (multiple-value-bind (f changed-p)
            (tagsmith:update-tags path '(("TITLE" "With One Cover")) :pictures (list pic3))
          (is-true changed-p)
          (is (equal "With One Cover" (tag f "TITLE")))
          (is (= 1 (length (tagsmith:audio-file-pictures f))))
          (is (= 4 (tagsmith:picture-type (first (tagsmith:audio-file-pictures f)))))
          (is (equalp webp (tagsmith:read-picture-data f (first (tagsmith:audio-file-pictures f))))))

        ;; Delete all pictures
        (multiple-value-bind (f changed-p) (tagsmith:update-pictures path nil)
          (is-true changed-p)
          (is (null (tagsmith:audio-file-pictures f)))
          (is (equal "With One Cover" (tag f "TITLE")))
          (mkv-test-verify-structure (file-octets path))
          (is (equalp orig-clusters (mkv-test-cluster-payloads (file-octets path)))))))

    ;; Non-image AttachedFile (font/ttf) must be preserved byte-for-byte when editing or deleting pictures!
    (let* ((font-data (octets #x00 #x01 #x00 #x00 #x46 #x4f #x4e #x54 #x99 #x88))
           (font-att (mkv-test-el tagsmith::+mkv-id-attached-file+
                                  (list (mkv-test-str tagsmith::+mkv-id-file-name+ "SubFont.ttf")
                                        (mkv-test-str tagsmith::+mkv-id-file-media-type+ "font/ttf")
                                        (mkv-test-el tagsmith::+mkv-id-file-data+ font-data)
                                        (mkv-test-uint tagsmith::+mkv-id-file-uid+ 777777 8))))
           (img-att (tagsmith::encode-mkv-attached-file
                     (first (tagsmith::normalize-write-pictures (list pic1))) "cover.png" 888888))
           (atts (mkv-test-el tagsmith::+mkv-id-attachments+ (list font-att img-att) :with-crc-p t))
           (seg (mkv-test-el tagsmith::+mkv-id-segment+
                             (list (mkv-test-info :title "WithFont")
                                   (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track)))
                                   atts
                                   (mkv-test-cluster 0 (octets 1 2 3)))))
           (bytes (octets (mkv-test-ebml-header "matroska") seg)))
      (with-temporary-file (path bytes :type "mka")
        (let ((f (read-audio-file path)))
          (is (= 1 (length (tagsmith:audio-file-pictures f)))))
        (multiple-value-bind (f changed-p) (tagsmith:update-pictures path nil)
          (is-true changed-p)
          (is (null (tagsmith:audio-file-pictures f)))
          (let ((raw (file-octets path)))
            (mkv-test-verify-structure raw)
            (is-true (tagsmith::search-octets "SubFont.ttf" raw))
            (is-true (search font-data raw))))
        (multiple-value-bind (f changed-p) (tagsmith:update-pictures path (list pic3))
          (is-true changed-p)
          (is (= 1 (length (tagsmith:audio-file-pictures f))))
          (let ((raw (file-octets path)))
            (mkv-test-verify-structure raw)
            (is-true (tagsmith::search-octets "SubFont.ttf" raw))
            (is-true (search font-data raw))))))

    ;; WebM refuses non-empty :pictures without modifying source; NIL is a no-op
    (with-temporary-file (path (file-octets (fixture "webm-opus.webm")) :type "webm")
      (let ((before (file-octets path)))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list pic1)))
        (is (equalp before (file-octets path)))
        (multiple-value-bind (f changed-p) (tagsmith:update-pictures path nil)
          (declare (ignore f))
          (is (null changed-p))
          (is (equalp before (file-octets path))))))

    ;; Non-image MIME type refused before staging
    (with-temporary-file (path (file-octets (fixture "matroska-opus.mka")) :type "mka")
      (let ((before (file-octets path))
            (bad-pic (tagsmith:make-picture :data png :mime-type "application/pdf")))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list bad-pic)))
        (is (equalp before (file-octets path)))))))

;;; 7. Refusals, malformed layouts, stale-source conflicts, and staging/publication safety

(test matroska-refusals-and-failure-safety
  ;; Non-round-trippable alias keys and multi-key patch containing one bad key publish nothing
  (with-temporary-file (path (file-octets (fixture "matroska-opus.mka")) :type "mka")
    (let ((before (file-octets path)))
      (dolist (bad-key '("PART_NUMBER" "ALBUM_ARTIST" "DATE_RELEASED" "PUBLISHER" " TITLE "))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-tags path `(("TITLE" "Valid") (,bad-key "Value"))))
        (is (equalp before (file-octets path))))))

  ;; Unknown-size Segment refused cleanly
  (let* ((seg-body (octets (mkv-test-info :title "Stream")
                           (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track)))
                           (mkv-test-cluster 0 (octets 1 2 3))))
         (bytes (octets (mkv-test-ebml-header "matroska")
                        (tagsmith::ebml-encode-id tagsmith::+mkv-id-segment+)
                        (octets #x01 #xff #xff #xff #xff #xff #xff #xff)
                        seg-body)))
    (with-temporary-file (path bytes :type "mka")
      (signals tagsmith:unsupported-tag-update
        (tagsmith:update-tags path '(("TITLE" "New"))))
      (is (equalp bytes (file-octets path)))))

  ;; Trailing garbage after Segment refused cleanly
  (let* ((seg (mkv-test-el tagsmith::+mkv-id-segment+
                           (list (mkv-test-info :title "Clean")
                                 (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track)))
                                 (mkv-test-cluster 0 (octets 1 2 3)))))
         (bytes (octets (mkv-test-ebml-header "matroska") seg (octets #x42 #x42 #x42 #x42))))
    (with-temporary-file (path bytes :type "mka")
      (signals tagsmith:unsupported-tag-update
        (tagsmith:update-tags path '(("TITLE" "New"))))
      (is (equalp bytes (file-octets path)))))

  ;; Cluster containing Position (0xA7), PrevSize (0xAB), and Cluster CRC-32 relocated cleanly on Mode 2 shift
  (let* ((info (mkv-test-info :title "S"))
         (tracks (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track))))
         (pos1 (+ (length info) (length tracks)))
         (blk1 (mkv-test-el #xA3 (octets #x81 0 0 #x80 11 22 33 44)))
         (blk2 (mkv-test-el #xA3 (octets #x81 0 1 #x80 55 66 77 88)))
         (cl1 (mkv-test-el tagsmith::+mkv-id-cluster+
                           (list (mkv-test-uint tagsmith::+mkv-id-cluster-timestamp+ 0)
                                 (mkv-test-uint tagsmith::+mkv-id-cluster-position+ pos1)
                                 blk1)
                           :with-crc-p t))
         (pos2 (+ pos1 (length cl1)))
         (cl2 (mkv-test-el tagsmith::+mkv-id-cluster+
                           (list (mkv-test-uint tagsmith::+mkv-id-cluster-timestamp+ 1000)
                                 (mkv-test-uint tagsmith::+mkv-id-cluster-position+ pos2)
                                 (mkv-test-uint tagsmith::+mkv-id-cluster-prev-size+ (length cl1))
                                 blk2)
                           :with-crc-p t))
         (cues (mkv-test-cues (list (list 0 1 pos1) (list 1000 1 pos2)) :with-crc-p t))
         (seg (mkv-test-el tagsmith::+mkv-id-segment+ (list info tracks cl1 cl2 cues)))
         (bytes (octets (mkv-test-ebml-header "matroska") seg)))
    (with-temporary-file (path bytes :type "mka")
      (let ((big-title (make-string 300 :initial-element #\A)))
        (multiple-value-bind (f changed)
            (tagsmith:update-tags path `(("TITLE" ,big-title) ("ARTIST" "Shifted")))
          (is-true changed)
          (is (equal big-title (tag f "TITLE")))
          (is (equal "Shifted" (tag f "ARTIST")))
          (let* ((raw (file-octets path))
                 (_ (mkv-test-verify-structure raw))
                 (ebml (tagsmith::ebml-parse-element-octets raw 0 (length raw)))
                 (seg-el (tagsmith::ebml-parse-element-octets raw (tagsmith::ebml-element-end ebml) (length raw)))
                 (seg-data (tagsmith::ebml-element-data-start seg-el))
                 (top (tagsmith::ebml-child-elements-octets raw seg-data (tagsmith::ebml-element-end seg-el) :strict t))
                 (new-cls (remove-if-not (lambda (e) (= (tagsmith::ebml-element-id e) tagsmith::+mkv-id-cluster+)) top)))
            (declare (ignore _))
            (is (= 2 (length new-cls)))
            (let* ((nc1 (first new-cls))
                   (nc2 (second new-cls))
                   (nc1-pos (- (tagsmith::ebml-element-start nc1) seg-data))
                   (nc2-pos (- (tagsmith::ebml-element-start nc2) seg-data))
                   (nc1-len (- (tagsmith::ebml-element-end nc1) (tagsmith::ebml-element-start nc1))))
              ;; Verify Cluster CRC-32s
              (multiple-value-bind (had valid)
                  (tagsmith::ebml-verify-crc32 raw (tagsmith::ebml-element-data-start nc1) (tagsmith::ebml-element-end nc1))
                (is-true had) (is-true valid))
              (multiple-value-bind (had valid)
                  (tagsmith::ebml-verify-crc32 raw (tagsmith::ebml-element-data-start nc2) (tagsmith::ebml-element-end nc2))
                (is-true had) (is-true valid))
              ;; Verify Cluster.Position and PrevSize and untouched SimpleBlocks
              (let ((c1-kids (tagsmith::ebml-child-elements-octets raw (tagsmith::ebml-element-data-start nc1) (tagsmith::ebml-element-end nc1) :strict t))
                    (c2-kids (tagsmith::ebml-child-elements-octets raw (tagsmith::ebml-element-data-start nc2) (tagsmith::ebml-element-end nc2) :strict t)))
                (let ((p1 (find tagsmith::+mkv-id-cluster-position+ c1-kids :key #'tagsmith::ebml-element-id))
                      (p2 (find tagsmith::+mkv-id-cluster-position+ c2-kids :key #'tagsmith::ebml-element-id))
                      (ps2 (find tagsmith::+mkv-id-cluster-prev-size+ c2-kids :key #'tagsmith::ebml-element-id))
                      (b1 (find #xA3 c1-kids :key #'tagsmith::ebml-element-id))
                      (b2 (find #xA3 c2-kids :key #'tagsmith::ebml-element-id)))
                  (is (= nc1-pos (tagsmith::ebml-uint raw (tagsmith::ebml-element-data-start p1) (tagsmith::ebml-element-end p1))))
                  (is (= nc2-pos (tagsmith::ebml-uint raw (tagsmith::ebml-element-data-start p2) (tagsmith::ebml-element-end p2))))
                  (is (= nc1-len (tagsmith::ebml-uint raw (tagsmith::ebml-element-data-start ps2) (tagsmith::ebml-element-end ps2))))
                  (is (equalp blk1 (subseq raw (tagsmith::ebml-element-start b1) (tagsmith::ebml-element-end b1))))
                  (is (equalp blk2 (subseq raw (tagsmith::ebml-element-start b2) (tagsmith::ebml-element-end b2))))))))))))

  ;; Segment-level CRC-32 recomputed accurately in both Mode 1 (zero-shift) and Mode 2 (full-shift)
  (let* ((info (mkv-test-info :title "SegCRC"))
         (tracks (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track))))
         (cl (mkv-test-cluster 0 (octets 9 8 7 6)))
         ;; Mode 2 (no SeekHead) with Segment-level CRC-32
         (seg-m2 (mkv-test-el tagsmith::+mkv-id-segment+ (list info tracks cl) :with-crc-p t))
         (bytes-m2 (octets (mkv-test-ebml-header "matroska") seg-m2)))
    (with-temporary-file (path bytes-m2 :type "mka")
      ;; First edit triggers Mode 2 (builds SeekHead + Void reserve, recomputes Segment CRC-32)
      (multiple-value-bind (f changed)
          (tagsmith:update-tags path '(("TITLE" "SegCRC Mode2") ("ARTIST" "CRC Artist")))
        (is-true changed)
        (is (equal "SegCRC Mode2" (tag f "TITLE")))
        (is (equal "CRC Artist" (tag f "ARTIST")))
        (let* ((raw (file-octets path))
               (_ (mkv-test-verify-structure raw))
               (ebml (tagsmith::ebml-parse-element-octets raw 0 (length raw)))
               (seg-el (tagsmith::ebml-parse-element-octets raw (tagsmith::ebml-element-end ebml) (length raw))))
          (declare (ignore _))
          (multiple-value-bind (had valid)
              (tagsmith::ebml-verify-crc32 raw (tagsmith::ebml-element-data-start seg-el) (tagsmith::ebml-element-end seg-el))
            (is-true had "Mode 2 preserved Segment CRC-32")
            (is-true valid "Mode 2 Segment CRC-32 valid"))))
      ;; Second edit grows COMMENT at tail via Mode 1 zero-shift and recomputes Segment CRC-32
      (let ((big (make-string 2000 :initial-element #\Z)))
        (multiple-value-bind (f changed)
            (tagsmith:update-tags path `(("COMMENT" ,big)))
          (is-true changed)
          (is (equal big (tag f "COMMENT")))
          (let* ((raw (file-octets path))
                 (_ (mkv-test-verify-structure raw))
                 (ebml (tagsmith::ebml-parse-element-octets raw 0 (length raw)))
                 (seg-el (tagsmith::ebml-parse-element-octets raw (tagsmith::ebml-element-end ebml) (length raw))))
            (declare (ignore _))
            (multiple-value-bind (had valid)
                (tagsmith::ebml-verify-crc32 raw (tagsmith::ebml-element-data-start seg-el) (tagsmith::ebml-element-end seg-el))
              (is-true had "Mode 1 preserved Segment CRC-32")
              (is-true valid "Mode 1 Segment CRC-32 valid")))))))

  ;; Misplaced Segment-level CRC-32 (not first child) is refused before staging
  (let* ((info (mkv-test-info :title "BadCRC"))
         (tracks (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track))))
         (bad-crc (tagsmith::ebml-make-crc32-from-value 0))
         (cl (mkv-test-cluster 0 (octets 1 2 3)))
         (seg (mkv-test-el tagsmith::+mkv-id-segment+ (list info bad-crc tracks cl)))
         (bytes (octets (mkv-test-ebml-header "matroska") seg)))
    (with-temporary-file (path bytes :type "mka")
      (signals tagsmith:unsupported-tag-update
        (tagsmith:update-tags path '(("TITLE" "Should Fail"))))
      (is (equalp bytes (file-octets path)))))

  ;; Stale-source conflict, staging failure, and publication failure
  (dolist (spec '(("matroska-opus.mka" "mka") ("webm-opus.webm" "webm")))
    (destructuring-bind (name ext) spec
      (with-temporary-file (path (file-octets (fixture name)) :type ext)
        (let ((before (file-octets path)))
          ;; Staging copy failure leaves original intact
          (let ((tagsmith::*tag-update-checkpoint*
                  (lambda (stage temp)
                    (declare (ignore temp))
                    (when (eq stage :copy) (error "injected copy failure")))))
            (signals error
              (tagsmith:update-tags path '(("TITLE" "Staging Fail"))))
            (is (equalp before (file-octets path))))

          ;; Stale-source conflict via :rename checkpoint leaves mutated target and cleans candidate
          (let ((candidate nil))
            (let ((tagsmith::*tag-update-checkpoint*
                    (lambda (stage temp)
                      (when (eq stage :rename)
                        (setf candidate temp)
                        (with-open-file (s path :direction :output :if-exists :append
                                           :element-type '(unsigned-byte 8))
                          (write-byte 42 s))))))
              (signals tagsmith:tag-update-conflict
                (tagsmith:update-tags path '(("TITLE" "Conflict Test")))))
            (is (equalp (octets before 42) (file-octets path)))
            (is (and candidate (not (probe-file candidate)))))

          ;; Restore original and test publication failure (candidate preserved!)
          (with-open-file (out path :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
            (write-sequence before out))
          (let ((candidate nil))
            (unwind-protect
                 (let ((tagsmith::*tag-update-checkpoint*
                         (lambda (stage temp)
                           (when (eq stage :publish)
                             (error 'file-error :pathname temp)))))
                   (handler-case
                       (progn
                         (tagsmith:update-tags path '(("TITLE" "Publish Fail")))
                         (fail "Expected tag-update-publication-error"))
                     (tagsmith:tag-update-publication-error (c)
                       (setf candidate (tagsmith:tag-update-publication-candidate c))
                       (is-true (and candidate (probe-file candidate)))
                       (is (equal "Publish Fail" (tag (read-audio-file candidate) "TITLE"))))))
              (when (and candidate (probe-file candidate))
                (delete-file candidate)))
            (is (equalp before (file-octets path)))))))))
