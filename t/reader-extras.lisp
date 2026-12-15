;;; Tests for in-memory/stream reading (read-audio-octets, read-audio-stream) and chapter reading
;;; (ID3v2 CHAP/CTOC, MP4 tref/chap and chpl, Matroska Chapters, FLAC CUESHEET).
(in-package #:tagsmith/tests)
(in-suite tagsmith)

;;; 1. In-memory octet-vector and stream reading

(test read-audio-octets-all-fixtures-and-slices
  (dolist (entry +fixtures+)
    (let* ((name (first entry))
           (path (fixture name))
           (from-file (read-audio-file path))
           (bytes (file-octets path))
           (from-octets (tagsmith:read-audio-octets bytes)))
      (is (tagsmith:audio-file-p from-octets) "~A: read-audio-octets" name)
      (is (null (tagsmith:audio-file-path from-octets)) "~A: path is nil" name)
      (is (eq (tagsmith:audio-file-container from-file) (tagsmith:audio-file-container from-octets)))
      (is (eq (tagsmith:audio-file-codec from-file) (tagsmith:audio-file-codec from-octets)))
      (is (eql (tagsmith:audio-file-sample-rate from-file) (tagsmith:audio-file-sample-rate from-octets)))
      (is (eql (tagsmith:audio-file-channels from-file) (tagsmith:audio-file-channels from-octets)))
      (is (eql (tagsmith:audio-file-bits-per-sample from-file) (tagsmith:audio-file-bits-per-sample from-octets)))
      (is (eql (tagsmith:audio-file-duration from-file) (tagsmith:audio-file-duration from-octets)))
      (is (eql (tagsmith:audio-file-bit-rate from-file) (tagsmith:audio-file-bit-rate from-octets)))
      (is (equal (tagsmith:audio-file-encoder from-file) (tagsmith:audio-file-encoder from-octets)))
      (is (equal (tagsmith:audio-file-tags from-file) (tagsmith:audio-file-tags from-octets)))
      (is (= (length (tagsmith:audio-file-pictures from-file))
             (length (tagsmith:audio-file-pictures from-octets))))
      (loop for fp in (tagsmith:audio-file-pictures from-file)
            for op in (tagsmith:audio-file-pictures from-octets)
            do (is (equalp (tagsmith:read-picture-data from-file fp)
                           (tagsmith:read-picture-data from-octets op))
                   "~A: picture bytes match" name))))

  ;; Slice reading with :start and :end surrounded by junk bytes
  (let* ((raw (file-octets (fixture "flac-cover.flac")))
         (padded (octets #(1 2 3 4 5 6 7) raw #(9 8 7 6)))
         (file (tagsmith:read-audio-octets padded :start 7 :end (+ 7 (length raw)))))
    (is (eq :flac (tagsmith:audio-file-container file)))
    (is (equal "Tïtle" (tag file "TITLE")))
    (is (= 1 (length (tagsmith:audio-file-pictures file))))
    (is (equalp #(137 80 78 71)
                (subseq (tagsmith:read-picture-data file (first (tagsmith:audio-file-pictures file))) 0 4))))

  ;; General byte vector coercion
  (let* ((raw (file-octets (fixture "vorbis.ogg")))
         (gen (coerce raw 'simple-vector))
         (file (tagsmith:read-audio-octets gen)))
    (is (eq :ogg (tagsmith:audio-file-container file)))
    (is (equal "Tïtle" (tag file "TITLE"))))

  ;; :load-pictures nil leaves picture-data nil and signals tagsmith-error on read-picture-data
  (let* ((raw (file-octets (fixture "flac-cover.flac")))
         (file (tagsmith:read-audio-octets raw :load-pictures nil))
         (pic (first (tagsmith:audio-file-pictures file))))
    (is (= 1 (length (tagsmith:audio-file-pictures file))))
    (signals tagsmith:tagsmith-error
      (tagsmith:read-picture-data file pic)))

  ;; Unrecognized octets return NIL; malformed octets signal malformed-file with path NIL
  (is (null (tagsmith:read-audio-octets (octets "not audio data at all"))))
  (handler-case
      (progn
        (tagsmith:read-audio-octets (octets "fLaC" #(0 0 0 10 0 0)))
        (fail "Expected malformed-file"))
    (tagsmith:malformed-file (c)
      (is (null (tagsmith:malformed-file-path c)))))

  ;; Invalid slice bounds and invalid input types signal errors
  (signals tagsmith:tagsmith-error
    (tagsmith:read-audio-octets (octets 1 2 3) :start 2 :end 1))
  (signals type-error
    (tagsmith:read-audio-octets "not a byte vector")))

(test read-audio-stream-seekable-and-in-memory
  ;; Seekable file stream (pictures remain readable after stream closes)
  (let ((file (with-open-file (in (fixture "mp3-cover.mp3") :element-type '(unsigned-byte 8))
                (tagsmith:read-audio-stream in))))
    (is (eq :mpeg (tagsmith:audio-file-container file)))
    (is (null (tagsmith:audio-file-path file)))
    (is (equal "Tïtle" (tag file "TITLE")))
    (is (= 1 (length (tagsmith:audio-file-pictures file))))
    (is (equalp #(137 80 78 71)
                (subseq (tagsmith:read-picture-data file (first (tagsmith:audio-file-pictures file))) 0 4))))

  ;; Non-seekable / Gray stream (flexi-streams in-memory input stream)
  (let* ((raw (file-octets (fixture "matroska-opus.mka")))
         (stream (flexi-streams:make-in-memory-input-stream raw))
         (file (tagsmith:read-audio-stream stream)))
    (is (eq :matroska (tagsmith:audio-file-container file)))
    (is (equal "Tïtle" (tag file "TITLE")))
    (is (= 1 (length (tagsmith:audio-file-pictures file))))
    (is (equalp #(137 80 78 71)
                (subseq (tagsmith:read-picture-data file (first (tagsmith:audio-file-pictures file))) 0 4))))

  ;; File stream starting at a non-zero offset (falls back to draining remainder)
  (let* ((raw (file-octets (fixture "caf-pcm.caf")))
         (prefixed (octets #(10 20 30 40 50) raw)))
    (with-temporary-file (path prefixed :type "bin")
      (let ((file (with-open-file (in path :element-type '(unsigned-byte 8))
                    (file-position in 5)
                    (tagsmith:read-audio-stream in))))
        (is (eq :caf (tagsmith:audio-file-container file)))
        (is (equal "Tïtle" (tag file "TITLE")))))))

;;; 2. Chapter metadata reading

(defun make-id3v2-chap-frame (version elem-id start-ms end-ms &optional title)
  (let ((sub (when title (frame version "TIT2" (text-frame 3 title)))))
    (frame version "CHAP"
           (octets elem-id 0
                   (u32 start-ms) (u32 end-ms)
                   #xff #xff #xff #xff #xff #xff #xff #xff
                   (or sub (octets))))))

(defun make-id3v2-ctoc-frame (version elem-id child-ids &key (top-level t) (ordered t))
  (let ((flags (logior (if top-level 2 0) (if ordered 1 0))))
    (frame version "CTOC"
           (apply #'octets elem-id 0 flags (length child-ids)
                  (loop for cid in child-ids collect (octets cid 0))))))

(test chapters-id3v2-chap-and-ctoc
  ;; Out-of-order CHAP frames ordered by top-level CTOC, plus open-ended #xFFFFFFFF end-time
  (let* ((chap2 (make-id3v2-chap-frame 4 "chp2" 1500 #xffffffff "Finälé"))
         (chap1 (make-id3v2-chap-frame 4 "chp1" 0 1500 "Intro"))
         (ctoc (make-id3v2-ctoc-frame 4 "toc1" '("chp1" "chp2")))
         (tag (id3v2-tag 4 (list chap2 ctoc chap1)))
         (mp3 (octets tag (audio)))
         (file (tagsmith:read-audio-octets mp3))
         (chaps (tagsmith:audio-file-chapters file)))
    (is (= 2 (length chaps)))
    (is-true (tagsmith:chapter-p (first chaps)))
    (is (equal "Intro" (tagsmith:chapter-title (first chaps))))
    (is (= 0 (tagsmith:chapter-start-time (first chaps))))
    (is (= 3/2 (tagsmith:chapter-end-time (first chaps))))
    (is (equal "Finälé" (tagsmith:chapter-title (second chaps))))
    (is (= 3/2 (tagsmith:chapter-start-time (second chaps))))
    (is (null (tagsmith:chapter-end-time (second chaps)))))

  ;; Without CTOC, CHAP frames are sorted by start-time; also works inside CAF 'id3 ' chunk
  (let* ((chap-b (make-id3v2-chap-frame 4 "b" 2000 4000 "Second"))
         (chap-a (make-id3v2-chap-frame 4 "a" 500 2000 "First"))
         (tag (id3v2-tag 4 (list chap-b chap-a)))
         (caf (make-synthetic-caf :extra-chunks (list (tagsmith::caf-chunk-bytes "id3 " tag))))
         (file (tagsmith:read-audio-octets caf))
         (chaps (tagsmith:audio-file-chapters file)))
    (is (= 2 (length chaps)))
    (is (equal '("First" "Second") (mapcar #'tagsmith:chapter-title chaps)))
    (is (equal '(1/2 2) (mapcar #'tagsmith:chapter-start-time chaps)))
    (is (equal '(2 4) (mapcar #'tagsmith:chapter-end-time chaps)))))

(test chapters-mp4-chpl-and-quicktime-track
  ;; Case 1: Nero moov/udta/chpl (version 1) injected into aac.m4a
  (let* ((orig (file-octets (fixture "aac.m4a")))
         (moov-pos (tagsmith::search-octets "moov" orig))
         (moov-start (- moov-pos 4))
         (moov-size (tagsmith::u32be orig moov-start))
         (moov-end (+ moov-start moov-size))
         (chpl-body (octets 1 0 0 0 0 0 0 0 2
                            ;; Chapter 1: 0s, "Opening"
                            0 0 0 0 0 0 0 0 7 "Opening"
                            ;; Chapter 2: 0.5s = 5,000,000 * 100ns = #x004C4B40, "Part II"
                            0 0 0 0 0 #x4C #x4B #x40 7 "Part II"))
         (chpl-atom (octets (u32 (+ 8 (length chpl-body))) "chpl" chpl-body))
         (udta-atom (octets (u32 (+ 8 (length chpl-atom))) "udta" chpl-atom))
         (new-moov (octets (u32 (+ moov-size (length udta-atom)))
                           (subseq orig (+ moov-start 4) moov-end)
                           udta-atom))
         (patched (octets (subseq orig 0 moov-start) new-moov (subseq orig moov-end)))
         (file (tagsmith:read-audio-octets patched))
         (chaps (tagsmith:audio-file-chapters file)))
    (is (= 2 (length chaps)))
    (is (equal "Opening" (tagsmith:chapter-title (first chaps))))
    (is (= 0 (tagsmith:chapter-start-time (first chaps))))
    (is (= 1/2 (tagsmith:chapter-end-time (first chaps))))
    (is (equal "Part II" (tagsmith:chapter-title (second chaps))))
    (is (= 1/2 (tagsmith:chapter-start-time (second chaps))))
    (is (eql (tagsmith:audio-file-duration file) (tagsmith:chapter-end-time (second chaps)))))

  ;; Case 2: QuickTime tref/chap chapter text track (UTF-8 + UTF-16BE BOM samples)
  (let* ((s1 (octets 0 5 "Intro"))
         (s2-utf16 (octets #xFE #xFF 0 (char-code #\C) 0 (char-code #\h) 0 (char-code #\2)))
         (s2 (octets 0 (length s2-utf16) s2-utf16))
         (ftyp (octets (u32 20) "ftyp" "M4B " (u32 0) "M4B "))
         ;; Place mdat right after ftyp so offsets are fixed and simple
         (mdat-start (length ftyp))
         (s1-off (+ mdat-start 8))
         (s2-off (+ s1-off (length s1)))
         (mdat (octets (u32 (+ 8 (length s1) (length s2))) "mdat" s1 s2))
         ;; Sound track (track_ID = 1) with tref/chap pointing to track_ID = 2
         (tkhd1 (octets (u32 92) "tkhd" 0 0 0 1 (zeros 8) (u32 1) (zeros 68)))
         (tref1 (octets (u32 20) "tref" (u32 12) "chap" (u32 2)))
         (mdhd1 (octets (u32 32) "mdhd" 0 0 0 0 (zeros 8) (u32 44100) (u32 44100) (zeros 4)))
         (hdlr1 (octets (u32 33) "hdlr" 0 0 0 0 (zeros 4) "soun" (zeros 12) 0))
         (mdia1 (octets (u32 (+ 8 (length mdhd1) (length hdlr1))) "mdia" mdhd1 hdlr1))
         (trak1 (octets (u32 (+ 8 (length tkhd1) (length tref1) (length mdia1))) "trak" tkhd1 tref1 mdia1))
         ;; Chapter text track (track_ID = 2)
         (tkhd2 (octets (u32 92) "tkhd" 0 0 0 1 (zeros 8) (u32 2) (zeros 68)))
         (mdhd2 (octets (u32 32) "mdhd" 0 0 0 0 (zeros 8) (u32 1000) (u32 1000) (zeros 4)))
         (hdlr2 (octets (u32 33) "hdlr" 0 0 0 0 (zeros 4) "text" (zeros 12) 0))
         (stts2 (octets (u32 32) "stts" 0 0 0 0 (u32 2) (u32 1) (u32 400) (u32 1) (u32 600)))
         (stsz2 (octets (u32 28) "stsz" 0 0 0 0 (u32 0) (u32 2) (u32 (length s1)) (u32 (length s2))))
         (stsc2 (octets (u32 28) "stsc" 0 0 0 0 (u32 1) (u32 1) (u32 1) (u32 1)))
         (stco2 (octets (u32 24) "stco" 0 0 0 0 (u32 2) (u32 s1-off) (u32 s2-off)))
         (stbl2 (octets (u32 (+ 8 (length stts2) (length stsz2) (length stsc2) (length stco2)))
                        "stbl" stts2 stsz2 stsc2 stco2))
         (minf2 (octets (u32 (+ 8 (length stbl2))) "minf" stbl2))
         (mdia2 (octets (u32 (+ 8 (length mdhd2) (length hdlr2) (length minf2))) "mdia" mdhd2 hdlr2 minf2))
         (trak2 (octets (u32 (+ 8 (length tkhd2) (length mdia2))) "trak" tkhd2 mdia2))
         (moov (octets (u32 (+ 8 (length trak1) (length trak2))) "moov" trak1 trak2))
         (mp4 (octets ftyp mdat moov))
         (file (tagsmith:read-audio-octets mp4))
         (chaps (tagsmith:audio-file-chapters file)))
    (is (= 2 (length chaps)))
    (is (equal '("Intro" "Ch2") (mapcar #'tagsmith:chapter-title chaps)))
    (is (equal '(0 2/5) (mapcar #'tagsmith:chapter-start-time chaps)))
    (is (equal '(2/5 1) (mapcar #'tagsmith:chapter-end-time chaps)))))

(test chapters-matroska-editions-and-atoms
  ;; Two EditionEntries: second has EditionFlagDefault=1 and must be preferred
  (let* ((ed1 (mkv-test-el tagsmith::+mkv-id-edition-entry+
                           (list (mkv-test-el tagsmith::+mkv-id-chapter-atom+
                                              (list (mkv-test-uint tagsmith::+mkv-id-chapter-time-start+ 0)
                                                    (mkv-test-el tagsmith::+mkv-id-chapter-display+
                                                                 (list (mkv-test-str tagsmith::+mkv-id-chap-string+ "Alt"))))))))
         (ed2 (mkv-test-el tagsmith::+mkv-id-edition-entry+
                           (list (mkv-test-uint tagsmith::+mkv-id-edition-flag-default+ 1)
                                 (mkv-test-el tagsmith::+mkv-id-chapter-atom+
                                              (list (mkv-test-uint tagsmith::+mkv-id-chapter-time-start+ 0)
                                                    (mkv-test-uint tagsmith::+mkv-id-chapter-time-end+ 500000000)
                                                    (mkv-test-el tagsmith::+mkv-id-chapter-display+
                                                                 (list (mkv-test-str tagsmith::+mkv-id-chap-string+ "Ch 1")))))
                                 (mkv-test-el tagsmith::+mkv-id-chapter-atom+
                                              (list (mkv-test-uint tagsmith::+mkv-id-chapter-time-start+ 500000000)
                                                    (mkv-test-uint tagsmith::+mkv-id-chapter-time-end+ 1250000000)
                                                    (mkv-test-el tagsmith::+mkv-id-chapter-display+
                                                                 (list (mkv-test-str tagsmith::+mkv-id-chap-string+ "Ch 2"))))))))
         (chapters-el (mkv-test-el tagsmith::+mkv-id-chapters+ (list ed1 ed2)))
         (seg (mkv-test-el tagsmith::+mkv-id-segment+
                           (list (mkv-test-info :title "Chapters MKV")
                                 (mkv-test-el tagsmith::+mkv-id-tracks+ (list (mkv-test-audio-track)))
                                 chapters-el
                                 (mkv-test-cluster 0 (octets 1 2 3 4)))))
         (bytes (octets (mkv-test-ebml-header "matroska") seg))
         (file (tagsmith:read-audio-octets bytes))
         (chaps (tagsmith:audio-file-chapters file)))
    (is (= 2 (length chaps)))
    (is (equal '("Ch 1" "Ch 2") (mapcar #'tagsmith:chapter-title chaps)))
    (is (equal '(0 1/2) (mapcar #'tagsmith:chapter-start-time chaps)))
    (is (equal '(1/2 5/4) (mapcar #'tagsmith:chapter-end-time chaps)))))

(test chapters-flac-cuesheet
  ;; Build a valid FLAC CUESHEET block (type 5) with 2 tracks + CD-DA lead-out (track 170)
  (let* ((orig (file-octets (fixture "flac-16-44.flac")))
         ;; STREAMINFO is bytes 4..42 (4-byte header + 34-byte body)
         (streaminfo-body (subseq orig 8 42))
         (cuesheet-body
           (let ((track1 (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0))
                 (idx1 (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0))
                 (track2 (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0))
                 (leadout (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0)))
             ;; Track 1: sample 0, number 1, 1 index point
             (tagsmith::store-u64be track1 0 0)
             (setf (aref track1 8) 1
                   (aref track1 35) 1)
             (setf (aref idx1 8) 1)
             ;; Track 2: sample 22050 (0.5s at 44100 Hz), number 2, 0 index points
             (tagsmith::store-u64be track2 0 22050)
             (setf (aref track2 8) 2)
             ;; Lead-out: sample 44100 (1.0s), track number 170
             (tagsmith::store-u64be leadout 0 44100)
             (setf (aref leadout 8) 170)
             (octets (zeros 128) (zeros 8) #x80 (zeros 258) 3
                     track1 idx1 track2 leadout)))
         (cs-len (length cuesheet-body))
         (flac (octets "fLaC"
                       ;; STREAMINFO (not last)
                       0 0 0 34 streaminfo-body
                       ;; CUESHEET (last block: #x80 | 5 = #x85)
                       #x85 (ldb (byte 8 16) cs-len) (ldb (byte 8 8) cs-len) (ldb (byte 8 0) cs-len)
                       cuesheet-body))
         (file (tagsmith:read-audio-octets flac))
         (chaps (tagsmith:audio-file-chapters file)))
    (is (eq :flac (tagsmith:audio-file-container file)))
    (is (= 2 (length chaps)))
    (is (equal '(nil nil) (mapcar #'tagsmith:chapter-title chaps)))
    (is (equal '(0 1/2) (mapcar #'tagsmith:chapter-start-time chaps)))
    (is (equal '(1/2 1) (mapcar #'tagsmith:chapter-end-time chaps)))))
