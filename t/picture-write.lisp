(in-package #:tagsmith/tests)

(in-suite tagsmith)

(defun test-jpeg-bytes (&optional (payload #(1 2 3 4)))
  (octets #xff #xd8 #xff #xe0 0 16 "JFIF" 0 1 1 0 0 1 0 1 0 0 payload #xff #xd9))

(defun test-png-bytes (&optional (payload #(5 6 7 8)))
  (octets #x89 #x50 #x4e #x47 #x0d #x0a #x1a #x0a payload))

(defun test-gif-bytes (&optional (payload #(9 10 11)))
  (octets "GIF89a" 1 0 1 0 0 0 0 payload #x3b))

(defun test-bmp-bytes (&optional (payload #(12 13 14 15)))
  (octets "BM" 26 0 0 0 0 0 0 0 26 0 0 0 payload))

(defun test-webp-bytes (&optional (payload #(16 17 18 19)))
  (octets "RIFF" 16 0 0 0 "WEBP" "VP8 " payload))

(defun assert-pictures-equal (file expected-specs)
  "Check that FILE's audio-file-pictures match EXPECTED-SPECS: list of (type mime desc bytes)."
  (let ((actual (tagsmith:audio-file-pictures file)))
    (is (= (length expected-specs) (length actual)))
    (loop for pic in actual
          for (type mime desc bytes) in expected-specs
          do (is (= type (tagsmith:picture-type pic)))
             (is (equal mime (tagsmith:picture-mime-type pic)))
             (is (equal (or desc "") (or (tagsmith:picture-description pic) "")))
             (is (= (length bytes) (tagsmith:picture-size pic)))
             (is (equalp bytes (tagsmith:read-picture-data file pic))))))

;;; 1. Shared picture API and strict validation

(test picture-write-api-validation
  (let* ((jpeg (test-jpeg-bytes))
         (png (test-png-bytes))
         (gif (test-gif-bytes))
         (bmp (test-bmp-bytes))
         (webp (test-webp-bytes))
         (pic (tagsmith:make-picture :data jpeg)))
    (is (tagsmith:picture-p pic))
    (is (= 3 (tagsmith:picture-type pic)))
    (is (= (length jpeg) (tagsmith:picture-size pic)))
    (is (equal "image/jpeg" (tagsmith::infer-picture-mime-type jpeg)))
    (is (equal "image/png" (tagsmith::infer-picture-mime-type png)))
    (is (equal "image/gif" (tagsmith::infer-picture-mime-type gif)))
    (is (equal "image/bmp" (tagsmith::infer-picture-mime-type bmp)))
    (is (equal "image/webp" (tagsmith::infer-picture-mime-type webp)))
    (is (null (tagsmith::infer-picture-mime-type (octets 1 2 3 4))))
    ;; Vector-to-octets coercion in make-picture
    (let ((coerced (tagsmith:make-picture :data (vector #xff #xd8 #xff #xd9))))
      (is (typep (tagsmith::picture-data coerced) 'tagsmith::octets))
      (is (= 4 (tagsmith:picture-size coerced))))
    (with-temporary-file (path (file-octets (fixture "flac-16-44.flac")) :type "flac")
      (let ((original (file-octets path)))
        ;; Non-list, non-picture, empty data, missing data, bad type, NUL description, uninferrable MIME
        (signals tagsmith:unsupported-tag-update (tagsmith:update-pictures path :not-a-list))
        (signals tagsmith:unsupported-tag-update (tagsmith:update-pictures path (list "not-a-picture")))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data (octets)))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :mime-type "image/jpeg"))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 21))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type -1))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg
                                                                  :description (format nil "a~Cb" (code-char 0))))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data (octets 1 2 3 4)))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :mime-type "image/ jpeg"))))
        ;; Conflicting METADATA_BLOCK_PICTURE in patch + :pictures
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-tags path '(("METADATA_BLOCK_PICTURE" "AAAA"))
                              :pictures (list (tagsmith:make-picture :data jpeg))))
        ;; None of the refusals altered the source file
        (is (equalp original (file-octets path)))))))

;;; 2. Native FLAC artwork writing & multi-storage clearing

(test picture-write-flac
  (let ((jpeg (test-jpeg-bytes #(10 20 30)))
        (png (test-png-bytes #(40 50 60 70)))
        (webp (test-webp-bytes #(80 90))))
    ;; Add multiple pictures, no-op, replace, combined text+picture, and delete
    (with-temporary-file (path (file-octets (fixture "flac-16-44.flac")) :type "flac")
      (let* ((before (read-audio-file path))
             (orig-tags (tagsmith:audio-file-tags before))
             (orig-frames (multiple-value-bind (blocks frames) (split-test-flac (file-octets path))
                            (declare (ignore blocks)) frames))
             (p1 (tagsmith:make-picture :data jpeg :type 3 :description "Front — 表紙"))
             (p2 (tagsmith:make-picture :data png :type 4 :description "Back")))
        (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path (list p1 p2))
          (is-true changed1)
          (is (equal orig-tags (tagsmith:audio-file-tags f1)))
          (assert-pictures-equal f1 `((3 "image/jpeg" "Front — 表紙" ,jpeg)
                                      (4 "image/png" "Back" ,png)))
          ;; Encoded FLAC audio frames untouched
          (multiple-value-bind (blocks frames) (split-test-flac (file-octets path))
            (is (equalp orig-frames frames))
            (is (= 2 (count 6 blocks :key #'car)))))
        ;; Re-applying identical pictures is a byte-for-byte no-op (does not stage)
        (let ((saved (file-octets path))
              (tagsmith::*tag-update-checkpoint*
                (lambda (&rest _) (declare (ignore _)) (error "Satisfied picture edit staged a file"))))
          (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path (list p1 p2))
            (is-false changed2)
            (is (equalp saved (file-octets path)))
            (assert-pictures-equal f2 `((3 "image/jpeg" "Front — 表紙" ,jpeg)
                                        (4 "image/png" "Back" ,png)))))
        ;; Combined atomic text + picture edit
        (multiple-value-bind (f3 changed3)
            (tagsmith:update-tags path '(("TITLE" "Atomic Cover"))
                                :pictures (list (tagsmith:make-picture :data webp :type 6 :description "Disc")))
          (is-true changed3)
          (is (equal "Atomic Cover" (tag f3 "TITLE")))
          (assert-pictures-equal f3 `((6 "image/webp" "Disc" ,webp))))
        ;; Omitting :pictures in update-tags leaves artwork untouched
        (multiple-value-bind (f4 changed4) (tagsmith:update-tags path '(("ARTIST" "Still Covered")))
          (is-true changed4)
          (is (equal "Still Covered" (tag f4 "ARTIST")))
          (assert-pictures-equal f4 `((6 "image/webp" "Disc" ,webp))))
        ;; Delete all artwork
        (multiple-value-bind (f5 changed5) (tagsmith:update-pictures path nil)
          (is-true changed5)
          (is (null (tagsmith:audio-file-pictures f5)))
          (is (equal "Atomic Cover" (tag f5 "TITLE")))
          (is (equal "Still Covered" (tag f5 "ARTIST"))))))
    ;; Multi-storage FLAC: native PICTURE + Vorbis METADATA_BLOCK_PICTURE + leading ID3v2 APIC + trailing APEv2
    (multiple-value-bind (blocks frames) (split-test-flac (file-octets (fixture "flac-cover.flac")))
      (let* ((stale-vpic (tagsmith::encode-base64
                          (tagsmith::encode-flac-picture
                           (tagsmith::%make-picture :type 3 :mime-type "image/png" :description "Vorbis"
                                                  :size (length png) :data png))))
             (vcomment (test-vorbis-bytes "vendor"
                                          "TITLE=Keep Native"
                                          (concatenate 'string "METADATA_BLOCK_PICTURE=" stale-vpic)))
             (new-blocks (mapcar (lambda (b) (if (= (car b) 4) (cons 4 vcomment) b)) blocks))
             (id3 (id3v2-tag 4 (list (frame 4 "TPE1" (text-frame 3 "Keep ID3"))
                                     (frame 4 "APIC" (octets 0 "image/jpeg" 0 3 "Old ID3" 0 jpeg)))))
             (ape-items (list (tagsmith::new-ape-text-item "ALBUM" '("Keep APE"))
                              (tagsmith::new-ape-picture-item
                               (tagsmith::%make-picture :type 3 :mime-type "image/jpeg" :description ""
                                                      :size (length jpeg) :data jpeg))))
             (ape-tag (tagsmith::ape-tag-with-items
                       (let ((h (zeros 32)))
                         (replace h (tagsmith::encode-utf-8 "APETAGEX"))
                         (tagsmith::store-u32le h 8 2000)
                         (tagsmith::store-u32le h 20 #xa0000000))
                       ape-items
                       (let ((f (zeros 32)))
                         (replace f (tagsmith::encode-utf-8 "APETAGEX"))
                         (tagsmith::store-u32le f 8 2000)
                         (tagsmith::store-u32le f 20 #x80000000))))
             (mixed (octets id3 (test-flac-bytes new-blocks frames) ape-tag)))
        (with-temporary-file (path mixed :type "flac")
          (let ((before (read-audio-file path)))
            (is (= 4 (length (tagsmith:audio-file-pictures before)))))
          ;; Replace all 4 across all storages with one fresh PNG
          (multiple-value-bind (f1 changed1)
              (tagsmith:update-pictures path (list (tagsmith:make-picture :data png :type 3 :description "Clean")))
            (is-true changed1)
            (assert-pictures-equal f1 `((3 "image/png" "Clean" ,png)))
            ;; All unrelated text properties from native, ID3v2, and APEv2 are preserved!
            (is (equal "Keep Native" (tag f1 "TITLE")))
            (is (equal "Keep ID3" (tag f1 "ARTIST")))
            (is (equal "Keep APE" (tag f1 "ALBUM")))
            (is (null (tag f1 "METADATA_BLOCK_PICTURE"))))
          ;; Delete all removes every picture while preserving all text tags
          (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path nil)
            (is-true changed2)
            (is (null (tagsmith:audio-file-pictures f2)))
            (is (equal "Keep Native" (tag f2 "TITLE")))
            (is (equal "Keep ID3" (tag f2 "ARTIST")))
            (is (equal "Keep APE" (tag f2 "ALBUM")))))))))

;;; 3. Ogg (Vorbis, Opus, Speex, Ogg FLAC including native block-type-6 and chained)

(test picture-write-ogg
  (let ((jpeg (test-jpeg-bytes #(11 22 33 44)))
        (png (test-png-bytes #(55 66 77 88))))
    ;; Vorbis, Opus, Speex, plain Ogg FLAC
    (dolist (spec '(("vorbis.ogg" "ogg")
                    ("opus.opus" "opus")
                    ("speex.spx" "spx")
                    ("flac.oga" "oga")))
      (destructuring-bind (name ext) spec
        (with-temporary-file (path (file-octets (fixture name)) :type ext)
          (let* ((before (read-audio-file path))
                 (orig-title (tag before "TITLE"))
                 (p1 (tagsmith:make-picture :data jpeg :type 3 :description "Front"))
                 (p2 (tagsmith:make-picture :data png :type 4 :description "Back — 裏")))
            (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path (list p1 p2))
              (is-true changed1 "~A add pictures" name)
              (is (equal orig-title (tag f1 "TITLE")) "~A title preserved" name)
              (assert-pictures-equal f1 `((3 "image/jpeg" "Front" ,jpeg)
                                          (4 "image/png" "Back — 裏" ,png))))
            ;; No-op re-apply
            (let ((saved (file-octets path)))
              (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path (list p1 p2))
                (is-false changed2 "~A no-op" name)
                (is (equalp saved (file-octets path)))
                (assert-pictures-equal f2 `((3 "image/jpeg" "Front" ,jpeg)
                                            (4 "image/png" "Back — 裏" ,png)))))
            ;; Combined text + picture delete
            (multiple-value-bind (f3 changed3)
                (tagsmith:update-tags path '(("TITLE" "Updated Ogg")) :pictures nil)
              (is-true changed3 "~A combined delete" name)
              (is (equal "Updated Ogg" (tag f3 "TITLE")))
              (is (null (tagsmith:audio-file-pictures f3)))
              (is (null (tag f3 "METADATA_BLOCK_PICTURE"))))))))
    ;; Ogg FLAC with existing native FLAC block-type-6 PICTURE packet (flac-cover.oga)
    (with-temporary-file (path (file-octets (fixture "flac-cover.oga")) :type "oga")
      (let* ((before (read-audio-file path))
             (orig-pic (first (tagsmith:audio-file-pictures before)))
             (orig-data (tagsmith:read-picture-data before orig-pic))
             (orig-bytes (file-octets path)))
        (is (= 1 (length (tagsmith:audio-file-pictures before))))
        ;; Re-applying the exact existing picture is a byte-for-byte no-op
        (multiple-value-bind (f0 changed0)
            (tagsmith:update-pictures path
                                    (list (tagsmith:make-picture :type (tagsmith:picture-type orig-pic)
                                                               :mime-type (tagsmith:picture-mime-type orig-pic)
                                                               :description (tagsmith:picture-description orig-pic)
                                                               :data orig-data)))
          (is-false changed0)
          (is (equalp orig-bytes (file-octets path)))
          (is (= 1 (length (tagsmith:audio-file-pictures f0)))))
        ;; Replacing strips old block-type-6 packet and stores new picture cleanly
        (multiple-value-bind (f1 changed1)
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3 :description "New OggFLAC")))
          (is-true changed1)
          (assert-pictures-equal f1 `((3 "image/jpeg" "New OggFLAC" ,jpeg)))
          (is (equal (tag before "TITLE") (tag f1 "TITLE"))))
        ;; Deleting removes all artwork
        (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path nil)
          (is-true changed2)
          (is (null (tagsmith:audio-file-pictures f2))))))
    ;; Chained Ogg: picture in chain 2 is cleared when updating pictures
    (with-temporary-file (c1 (file-octets (fixture "vorbis.ogg")) :type "ogg")
      (with-temporary-file (c2 (file-octets (fixture "vorbis.ogg")) :type "ogg")
        (tagsmith:update-pictures c2 (list (tagsmith:make-picture :data png :type 3 :description "Chain 2")))
        (let ((chained (octets (file-octets c1) (file-octets c2))))
          (with-temporary-file (path chained :type "ogg")
            (is (= 1 (length (tagsmith:audio-file-pictures (read-audio-file path)))))
            ;; Replace puts picture in stream 0 and clears chain 2
            (multiple-value-bind (f1 changed1)
                (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3 :description "Chain 1")))
              (is-true changed1)
              (assert-pictures-equal f1 `((3 "image/jpeg" "Chain 1" ,jpeg))))
            ;; Delete clears all chains
            (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path nil)
              (is-true changed2)
              (is (null (tagsmith:audio-file-pictures f2))))))))))

;;; 4. MPEG & ID3v2 (v2.2, v2.3, v2.4, stacked tags, trailing APEv2, MP2)

(test picture-write-mpeg-and-id3v2
  (let ((jpeg (test-jpeg-bytes #(1 3 5 7)))
        (png (test-png-bytes #(2 4 6 8)))
        (gif (test-gif-bytes #(9 10)))
        (bmp (test-bmp-bytes #(11 12)))
        (webp (test-webp-bytes #(13 14))))
    ;; Bare MP3 (creates ID3v2.4), v2.3 MP3 (Unicode UTF-16 desc), v2.4 MP3, MP2
    (dolist (spec '(("mp3-mono-bare.mp3" "mp3")
                    ("mp3-cbr-id3v23.mp3" "mp3")
                    ("mp3-vbr-id3v24.mp3" "mp3")
                    ("mp2.mp2" "mp2")))
      (destructuring-bind (name ext) spec
        (with-temporary-file (path (file-octets (fixture name)) :type ext)
          (let* ((before (read-audio-file path))
                 (orig-tags (tagsmith:audio-file-tags before))
                 (p1 (tagsmith:make-picture :data jpeg :type 3 :description "Cover — 表紙"))
                 (p2 (tagsmith:make-picture :data png :type 4 :description "Back")))
            (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path (list p1 p2))
              (is-true changed1 "~A add" name)
              (is (equal orig-tags (tagsmith:audio-file-tags f1)))
              (assert-pictures-equal f1 `((3 "image/jpeg" "Cover — 表紙" ,jpeg)
                                          (4 "image/png" "Back" ,png))))
            (let ((saved (file-octets path)))
              (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path (list p1 p2))
                (is-false changed2 "~A no-op" name)
                (is (equalp saved (file-octets path)))
                (assert-pictures-equal f2 `((3 "image/jpeg" "Cover — 表紙" ,jpeg)
                                            (4 "image/png" "Back" ,png)))))
            (multiple-value-bind (f3 changed3) (tagsmith:update-pictures path nil)
              (is-true changed3 "~A remove" name)
              (is (null (tagsmith:audio-file-pictures f3)))
              (is (equal orig-tags (tagsmith:audio-file-tags f3))))))))
    ;; ID3v2.2 PIC: JPEG, PNG, GIF, BMP round-trip; WebP and noncharacters refused before staging
    (let* ((bare (file-octets (fixture "mp3-mono-bare.mp3")))
           (v22 (id3v2-tag 2 (list (frame 2 "TT2" (text-frame 0 "V22 Title")))))
           (bytes (octets v22 bare)))
      (with-temporary-file (path bytes :type "mp3")
        (let ((p-gif (tagsmith:make-picture :data gif :type 3 :description "GIF"))
              (p-bmp (tagsmith:make-picture :data bmp :type 4 :description "BMP")))
          (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path (list p-gif p-bmp))
            (is-true changed1)
            (is (equal "V22 Title" (tag f1 "TITLE")))
            (assert-pictures-equal f1 `((3 "image/gif" "GIF" ,gif)
                                        (4 "image/bmp" "BMP" ,bmp)))))
        (let ((saved (file-octets path)))
          (signals tagsmith:unsupported-tag-update
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data webp :type 3))))
          (signals tagsmith:unsupported-tag-update
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg
                                                                    :description (string (code-char #xfdd0))))))
          (is (equalp saved (file-octets path))))))
    ;; Stacked leading ID3v2 + trailing APEv2 Cover Art: clears secondary ID3v2 and APEv2
    (let* ((bare (file-octets (fixture "mp3-mono-bare.mp3")))
           (tag1 (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 3 "Keep1"))
                                    (frame 4 "APIC" (octets 0 "image/jpeg" 0 3 "Tag1" 0 jpeg)))))
           (tag2 (id3v2-tag 3 (list (frame 3 "TPE1" (text-frame 0 "Keep2"))
                                    (frame 3 "APIC" (octets 0 "image/png" 0 4 "Tag2" 0 png)))))
           (ape (tagsmith::new-ape-tag '(("ALBUM" "KeepAPE"))
                                     (list (tagsmith::%make-picture :type 3 :mime-type "image/jpeg"
                                                                  :description "" :size (length jpeg) :data jpeg))))
           (mixed (octets tag1 tag2 bare ape)))
      (with-temporary-file (path mixed :type "mp3")
        (is (= 3 (length (tagsmith:audio-file-pictures (read-audio-file path)))))
        (multiple-value-bind (f1 changed1)
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data png :type 3 :description "Single")))
          (is-true changed1)
          (assert-pictures-equal f1 `((3 "image/png" "Single" ,png)))
          (is (equal "Keep1" (tag f1 "TITLE")))
          (is (equal "Keep2" (tag f1 "ARTIST")))
          (is (equal "KeepAPE" (tag f1 "ALBUM"))))))))

;;; 5. Chunked & DSD formats (WAV, AIFF, DSF, DFF including DST+DSTI)

(test picture-write-chunked-and-dsd
  (let ((jpeg (test-jpeg-bytes #(21 22 23)))
        (png (test-png-bytes #(24 25 26 27))))
    ;; WAV (INFO-only fixture): adds ID3 chunk while keeping LIST INFO untouched
    (with-temporary-file (path (file-octets (fixture "pcm-24.wav")) :type "wav")
      (let* ((before (read-audio-file path))
             (orig-tags (tagsmith:audio-file-tags before))
             (p1 (tagsmith:make-picture :data jpeg :type 3 :description "WAV Cover")))
        (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path (list p1))
          (is-true changed1)
          (is (equal orig-tags (tagsmith:audio-file-tags f1)))
          (assert-pictures-equal f1 `((3 "image/jpeg" "WAV Cover" ,jpeg))))
        (let ((saved (file-octets path)))
          (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path (list p1))
            (declare (ignore f2))
            (is-false changed2)
            (is (equalp saved (file-octets path)))))
        (multiple-value-bind (f3 changed3) (tagsmith:update-pictures path nil)
          (is-true changed3)
          (is (null (tagsmith:audio-file-pictures f3)))
          (is (equal orig-tags (tagsmith:audio-file-tags f3))))))
    ;; AIFF fixture: adds ID3 chunk while preserving native text chunks
    (with-temporary-file (path (file-octets (fixture "pcm-16.aiff")) :type "aiff")
      (let* ((before (read-audio-file path))
             (orig-tags (tagsmith:audio-file-tags before)))
        (multiple-value-bind (f1 changed1)
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data png :type 3 :description "AIFF Cover")))
          (is-true changed1)
          (is (equal orig-tags (tagsmith:audio-file-tags f1)))
          (assert-pictures-equal f1 `((3 "image/png" "AIFF Cover" ,png))))
        (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path nil)
          (is-true changed2)
          (is (null (tagsmith:audio-file-pictures f2)))
          (is (equal orig-tags (tagsmith:audio-file-tags f2))))))
    ;; DSF (tagless -> appends ID3v2.4 & updates pointer; delete -> resets pointer to 0)
    (with-temporary-file (path (test-dsf-bytes) :type "dsf")
      (multiple-value-bind (f1 changed1)
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3 :description "DSF")))
        (is-true changed1)
        (assert-pictures-equal f1 `((3 "image/jpeg" "DSF" ,jpeg)))
        (let ((bytes (file-octets path)))
          (is (= (length bytes) (tagsmith::u64le bytes 12)))
          (is (plusp (tagsmith::u64le bytes 20)))))
      (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path nil)
        (is-true changed2)
        (is (null (tagsmith:audio-file-pictures f2)))
        (let ((bytes (file-octets path)))
          (is (= (length bytes) (tagsmith::u64le bytes 12)))
          (is (zerop (tagsmith::u64le bytes 20))))))
    ;; DFF (DST-compressed with pre-DST ID3 chunk and DSTI relocation)
    (let* ((old-id3 (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 3 "DST Track")))))
           (fver (test-dff-chunk "FVER" (u32 #x01050000)))
           (prop (test-dff-chunk "PROP"
                                 (octets "SND "
                                         (test-dff-chunk "FS  " (u32 2822400))
                                         (test-dff-chunk "CHNL" (octets (u16be 2) "SLFTSRGT"))
                                         (test-dff-chunk "CMPR" (octets "DST " 4 "test")))))
           (id3-chunk (test-dff-chunk "ID3 " old-id3))
           (dst-body (octets (test-dff-chunk "FRTE" (octets (u32 1) (u16be 75)))
                             (test-dff-chunk "DSTF" (zeros 32))))
           (dst-chunk (test-dff-chunk "DST " dst-body))
           ;; File header is 16 bytes ("FRM8" + 8-byte size + "DSD "), then fver, prop, id3-chunk, dst-chunk
           (dst-content-start (+ 16 (length fver) (length prop) (length id3-chunk) 12))
           (dsti-chunk (test-dff-chunk "DSTI" (octets (u32 0) (u32 dst-content-start) (u32 16))))
           (dff (test-dff-bytes (list fver prop id3-chunk dst-chunk dsti-chunk))))
      (with-temporary-file (path dff :type "dff")
        (let* ((big-png (test-png-bytes (make-array 512 :element-type '(unsigned-byte 8) :initial-element 77))))
          (multiple-value-bind (f1 changed1)
              (tagsmith:update-pictures path (list (tagsmith:make-picture :data big-png :type 3 :description "DST Cover")))
            (is-true changed1)
            (is (equal "DST Track" (tag f1 "TITLE")))
            (assert-pictures-equal f1 `((3 "image/png" "DST Cover" ,big-png)))
            ;; Subsequent edit validates relocated DSTI offsets cleanly
            (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path nil)
              (is-true changed2)
              (is (null (tagsmith:audio-file-pictures f2))))))))))

;;; 6. MP4 / M4A artwork writing, strict round-trip refusals, and fast-start shifting

(test picture-write-mp4
  (let ((jpeg (test-jpeg-bytes #(31 32 33)))
        (png (test-png-bytes #(34 35 36)))
        (gif (test-gif-bytes #(37 38)))
        (bmp (test-bmp-bytes #(39 40)))
        (webp (test-webp-bytes #(41 42))))
    ;; Add all 4 supported MIME types (JPEG, PNG, GIF, BMP), no-op, large fast-start shift, delete
    (dolist (name '("aac.m4a" "alac.m4a" "aac-cover.m4a"))
      (with-temporary-file (path (file-octets (fixture name)) :type "m4a")
        (let* ((before (read-audio-file path))
               (orig-title (tag before "TITLE"))
               (pics (list (tagsmith:make-picture :data jpeg)
                           (tagsmith:make-picture :data png)
                           (tagsmith:make-picture :data gif)
                           (tagsmith:make-picture :data bmp))))
          (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path pics)
            (is-true changed1 "~A add 4 covers" name)
            (is (equal orig-title (tag f1 "TITLE")))
            (assert-pictures-equal f1 `((3 "image/jpeg" "" ,jpeg)
                                        (3 "image/png" "" ,png)
                                        (3 "image/gif" "" ,gif)
                                        (3 "image/bmp" "" ,bmp))))
          (let ((saved (file-octets path)))
            (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path pics)
              (declare (ignore f2))
              (is-false changed2 "~A no-op" name)
              (is (equalp saved (file-octets path)))))
          ;; Large 32 KiB cover forcing fast-start moov shift + stco offset rewrite
          (let ((big-jpeg (test-jpeg-bytes (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 42))))
            (multiple-value-bind (f3 changed3)
                (tagsmith:update-tags path '(("TITLE" "Big Cover"))
                                    :pictures (list (tagsmith:make-picture :data big-jpeg)))
              (is-true changed3 "~A large cover shift" name)
              (is (equal "Big Cover" (tag f3 "TITLE")))
              (assert-pictures-equal f3 `((3 "image/jpeg" "" ,big-jpeg)))))
          ;; Delete all covers
          (multiple-value-bind (f4 changed4) (tagsmith:update-pictures path nil)
            (is-true changed4 "~A delete" name)
            (is (null (tagsmith:audio-file-pictures f4)))))))
    ;; Strict round-trip refusals on MP4 (source untouched!)
    (with-temporary-file (path (file-octets (fixture "aac.m4a")) :type "m4a")
      (let ((original (file-octets path)))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 4))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :description "Front"))))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-pictures path (list (tagsmith:make-picture :data webp))))
        ;; Combined text + invalid picture refuses atomically (text not committed!)
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-tags path '(("TITLE" "Must Not Commit"))
                              :pictures (list (tagsmith:make-picture :data jpeg :type 4))))
        (is (equalp original (file-octets path)))))))

;;; 7. APEv2 artwork writing (WavPack, Musepack, Monkey's Audio, APEv1, read-only, strict checks)

(test picture-write-ape
  (let ((jpeg (test-jpeg-bytes #(51 52 53)))
        (png (test-png-bytes #(54 55 56)))
        (gif (test-gif-bytes #(57 58))))
    (dolist (spec '(("wavpack.wv" "wv") ("musepack.mpc" "mpc")))
      (destructuring-bind (name ext) spec
        (with-temporary-file (path (file-octets (fixture name)) :type ext)
          (let* ((before (read-audio-file path))
                 (orig-title (tag before "TITLE"))
                 (p1 (tagsmith:make-picture :data jpeg :type 3 :description ""))
                 (p2 (tagsmith:make-picture :data png :type 4 :description "Back sleeve"))
                 (p3 (tagsmith:make-picture :data gif :type 8 :description "Artist photo")))
            (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path (list p1 p2 p3))
              (is-true changed1 "~A add" name)
              (is (equal orig-title (tag f1 "TITLE")))
              (assert-pictures-equal f1 `((3 "image/jpeg" "" ,jpeg)
                                          (4 "image/png" "Back sleeve" ,png)
                                          (8 "image/gif" "Artist photo" ,gif))))
            (let ((saved (file-octets path)))
              (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path (list p1 p2 p3))
                (declare (ignore f2))
                (is-false changed2 "~A no-op" name)
                (is (equalp saved (file-octets path)))))
            ;; Strict refusals: duplicate picture type, uninferrable MIME without matching magic/extension
            (let ((saved (file-octets path)))
              (signals tagsmith:unsupported-tag-update
                (tagsmith:update-pictures path (list p1 (tagsmith:make-picture :data png :type 3))))
              (signals tagsmith:unsupported-tag-update
                (tagsmith:update-pictures path (list (tagsmith:make-picture :data (octets 1 2 3 4)
                                                                        :mime-type "image/tiff"
                                                                        :type 3))))
              (is (equalp saved (file-octets path))))
            ;; Delete all
            (multiple-value-bind (f3 changed3) (tagsmith:update-pictures path nil)
              (is-true changed3 "~A remove" name)
              (is (null (tagsmith:audio-file-pictures f3)))
              (is (equal orig-title (tag f3 "TITLE"))))))))
    ;; APEv1-only WavPack refuses nonempty pictures; APEv1 + leading ID3v2 stores in leading ID3v2
    (let* ((wv-audio (subseq (file-octets (fixture "wavpack.wv")) 0
                             (with-temporary-file (tmp (file-octets (fixture "wavpack.wv")) :type "wv")
                               (tagsmith::with-source (s tmp) (nth-value 3 (tagsmith::read-trailing-tags s))))))
           (ape1-item (tagsmith::new-ape-text-item "TITLE" '("APEv1 Track")))
           (ape1-footer (let ((f (zeros 32)))
                          (replace f (tagsmith::encode-utf-8 "APETAGEX"))
                          (tagsmith::store-u32le f 8 1000)
                          (tagsmith::store-u32le f 12 (+ 32 (length ape1-item)))
                          (tagsmith::store-u32le f 16 1)
                          f))
           (ape1-only (octets wv-audio ape1-item ape1-footer))
           (ape1-with-id3 (octets (id3v2-tag 4 (list (frame 4 "TPE1" (text-frame 3 "ID3 Artist"))))
                                  ape1-only)))
      (with-temporary-file (path ape1-only :type "wv")
        (let ((original (file-octets path)))
          (signals tagsmith:unsupported-tag-update
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3))))
          (is (equalp original (file-octets path)))))
      (with-temporary-file (path ape1-with-id3 :type "wv")
        (multiple-value-bind (f1 changed1)
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3 :description "Fallback")))
          (is-true changed1)
          (is (equal "APEv1 Track" (tag f1 "TITLE")))
          (is (equal "ID3 Artist" (tag f1 "ARTIST")))
          (assert-pictures-equal f1 `((3 "image/jpeg" "Fallback" ,jpeg))))
        (let ((saved (file-octets path)))
          (multiple-value-bind (f2 changed2)
              (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3 :description "Fallback")))
            (declare (ignore f2))
            (is-false changed2)
            (is (equalp saved (file-octets path)))))))
    ;; Leading ID3v2 APIC + APEv2: updating pictures stores in APEv2 and clears leading ID3v2 APIC
    (let* ((id3 (id3v2-tag 4 (list (frame 4 "TCOM" (text-frame 3 "Keep ID3 Composer"))
                                   (frame 4 "APIC" (octets 0 "image/png" 0 4 "Stale ID3" 0 png)))))
           (mixed (octets id3 (file-octets (fixture "wavpack.wv")))))
      (with-temporary-file (path mixed :type "wv")
        (multiple-value-bind (f1 changed1)
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3 :description "APE Only")))
          (is-true changed1)
          (is (equal "Keep ID3 Composer" (tag f1 "COMPOSER")))
          (assert-pictures-equal f1 `((3 "image/jpeg" "APE Only" ,jpeg))))))
    ;; Synthetic Monkey's Audio (MAC ) and read-only APEv2 refusal
    (let ((mac (monkeys-test-audio)))
      (with-temporary-file (path mac :type "ape")
        (multiple-value-bind (f1 changed1)
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg :type 3 :description "MAC Cover")))
          (is-true changed1)
          (assert-pictures-equal f1 `((3 "image/jpeg" "MAC Cover" ,jpeg))))
        ;; Mark the APEv2 tag read-only (flag bit 0) and verify picture edit refuses without staging
        (let ((bytes (copy-seq (file-octets path))))
          (setf (aref bytes (- (length bytes) 12)) (logior 1 (aref bytes (- (length bytes) 12))))
          (with-temporary-file (ro-path bytes :type "ape")
            (let ((original (file-octets ro-path)))
              (signals tagsmith:unsupported-tag-update
                (tagsmith:update-pictures ro-path nil))
              (is (equalp original (file-octets ro-path))))))))))

;;; 8. ASF / WMA artwork writing (ECD <=64 KiB, Metadata Library >64 KiB & multi-picture)

(test picture-write-asf
  (let ((jpeg (test-jpeg-bytes #(61 62 63)))
        (png (test-png-bytes #(64 65 66)))
        (large-jpeg (test-jpeg-bytes (make-array 70000 :element-type '(unsigned-byte 8) :initial-element 99))))
    (with-temporary-file (path (file-octets (fixture "wma.wma")) :type "wma")
      (let* ((before (read-audio-file path))
             (orig-tags (tagsmith:audio-file-tags before))
             (p-small (tagsmith:make-picture :data jpeg :type 3 :description "Small ECD"))
             (p-large (tagsmith:make-picture :data large-jpeg :type 3 :description "Large MLO"))
             (p-back (tagsmith:make-picture :data png :type 4 :description "Back — 裏")))
        ;; Single small picture (<=65535 bytes -> ECD)
        (multiple-value-bind (f1 changed1) (tagsmith:update-pictures path (list p-small))
          (is-true changed1)
          (is (equal orig-tags (tagsmith:audio-file-tags f1)))
          (assert-pictures-equal f1 `((3 "image/jpeg" "Small ECD" ,jpeg))))
        ;; No-op re-apply
        (let ((saved (file-octets path)))
          (multiple-value-bind (f2 changed2) (tagsmith:update-pictures path (list p-small))
            (declare (ignore f2))
            (is-false changed2)
            (is (equalp saved (file-octets path)))))
        ;; Replace with >64 KiB picture (moves from ECD to Metadata Library)
        (multiple-value-bind (f3 changed3) (tagsmith:update-pictures path (list p-large))
          (is-true changed3)
          (assert-pictures-equal f3 `((3 "image/jpeg" "Large MLO" ,large-jpeg))))
        ;; Replace with 2 pictures + combined text update
        (multiple-value-bind (f4 changed4)
            (tagsmith:update-tags path '(("TITLE" "WMA Multi Cover"))
                                :pictures (list p-small p-back))
          (is-true changed4)
          (is (equal "WMA Multi Cover" (tag f4 "TITLE")))
          (assert-pictures-equal f4 `((3 "image/jpeg" "Small ECD" ,jpeg)
                                      (4 "image/png" "Back — 裏" ,png))))
        ;; Strict Unicode noncharacter refusal in description before staging
        (let ((saved (file-octets path)))
          (signals tagsmith:unsupported-tag-update
            (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg
                                                                    :description (string (code-char #xfdd0))))))
          (is (equalp saved (file-octets path))))
        ;; Delete all pictures
        (multiple-value-bind (f5 changed5) (tagsmith:update-pictures path nil)
          (is-true changed5)
          (is (null (tagsmith:audio-file-pictures f5)))
          (is (equal "WMA Multi Cover" (tag f5 "TITLE"))))))))

;;; 9. Staging / publication failure safety for update-pictures

(test picture-write-failure-safety
  (let ((jpeg (test-jpeg-bytes #(71 72 73))))
    (with-temporary-file (path (file-octets (fixture "flac-16-44.flac")) :type "flac")
      (let ((original (file-octets path)))
        ;; Pre-publication failure during copy leaves original untouched
        (let ((tagsmith::*tag-update-checkpoint*
                (lambda (stage &rest _)
                  (declare (ignore _))
                  (when (eq stage :copy) (error "Injected copy error")))))
          (signals error (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg)))))
        (is (equalp original (file-octets path)))
        ;; Publication failure signals tag-update-publication-error and preserves candidate
        (let ((candidate nil))
          (unwind-protect
               (let ((tagsmith::*tag-update-checkpoint*
                       (lambda (stage &rest _)
                         (declare (ignore _))
                         (when (eq stage :publish)
                           (error 'file-error :pathname path)))))
                 (handler-case
                     (progn (tagsmith:update-pictures path (list (tagsmith:make-picture :data jpeg)))
                            (fail "Expected tag-update-publication-error"))
                   (tagsmith:tag-update-publication-error (c)
                     (setf candidate (tagsmith:tag-update-publication-candidate c))
                     (is-true (and candidate (probe-file candidate))))))
            (when (and candidate (probe-file candidate))
              (delete-file candidate))))
        (is (equalp original (file-octets path)))))))
