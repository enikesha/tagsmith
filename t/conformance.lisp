(in-package #:tagsmith/tests)
(in-suite tagsmith)

(defun conformance-flac (fields)
  (multiple-value-bind (blocks frames) (split-test-flac (file-octets (fixture "flac-16-44.flac")))
    (test-flac-bytes (append (remove 4 blocks :key #'car)
                             (list (cons 4 (apply #'test-vorbis-bytes "v" fields)))) frames)))

(defun conformance-id3-flac (frames &key (flags 0) (extended #()))
  (multiple-value-bind (blocks audio) (split-test-flac (file-octets (fixture "flac-16-44.flac")))
    (let ((body (apply #'octets extended frames)))
      (octets "ID3" 4 0 flags (synchsafe (length body)) body
              (test-flac-bytes (remove 4 blocks :key #'car) audio)))))

(defun conformance-picture ()
  (cdr (assoc 6 (nth-value 0 (split-test-flac (file-octets (fixture "flac-cover.flac")))))))

(defun conformance-picture-field ()
  "METADATA_BLOCK_PICTURE=AAAAAAAAAAlpbWFnZS9wbmcAAAAAAAAAEAAAABAAAAAYAAAAAAAAAGWJUE5HDQoaCgAAAA1JSERSAAAAEAAAABAIAgAAAJCRaDYAAAAJcEhZcwAAAAEAAAABAE8lxNYAAAAXSURBVHicY/zHQBpgIVH9qIZRDUNIAwBrDwE8kuREFQAAAABJRU5ErkJggg==")

(defun conformance-id3-restriction (bytes)
  (when (logbitp 6 (aref bytes 5))
    (loop with at = 16
          for bit from 6 downto 4
          when (logbitp bit (aref bytes 15))
            do (when (= bit 4) (return (aref bytes (1+ at))))
               (incf at (1+ (aref bytes at))))))

(defun conformance-asf-object (id body)
  (octets (tagsmith::guid id) (u64le (+ 24 (length body))) body))

(defun conformance-asf-record (name type value &optional (language 0) (stream 0))
  (let ((name (subseq (encoded 1 name) 2)))
    (octets (u16le language) (u16le stream) (u16le (length name)) (u16le type)
            (u32le (length value)) name value)))

(defun conformance-asf-extension (objects)
  (let ((data (apply #'octets objects)))
    (conformance-asf-object "5FBF03B5-A92E-11CF-8EE3-00C00C205365"
                            (octets (tagsmith::guid "ABD3D211-A9BA-11CF-8EE6-00C00C205365")
                                    (u16le 6) (u32le (length data)) data))))

(defun conformance-asf (objects)
  (let* ((original (file-octets (fixture "wma.wma")))
         (end (tagsmith::u64le original 16))
         (extension-id (tagsmith::guid "5FBF03B5-A92E-11CF-8EE3-00C00C205365"))
         (records (loop with at = 30
                        while (< at end)
                        collect (let ((size (tagsmith::u64le original (+ at 16))))
                                  (prog1
                                      (if (equalp extension-id (subseq original at (+ at 16)))
                                          (conformance-asf-extension (cons (subseq original (+ at 46) (+ at size)) objects))
                                          (subseq original at (+ at size)))
                                    (incf at size)))))
         (header (copy-seq (subseq original 0 30)))
         (body (apply #'octets records))
         (bytes (octets header body (subseq original end))))
    (replace bytes (u64le (+ 30 (length body))) :start1 16)
    (replace bytes (u64le (length bytes)) :start1 70)
    bytes))

(test reader-per-property-storage-priority
  (let* ((first (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 3 "ID3 first"))
                                  (frame 4 "TPE1" (text-frame 3 "One" "Two")))))
         (second (id3v2-tag 3 (list (frame 3 "TIT2" (text-frame 1 "ID3 second"))
                                   (frame 3 "TCOM" (text-frame 1 "Stacked composer")))))
         (items (octets (ape-item "Title" "APE title") (ape-item "Album" "APE album")))
         (ape (octets items (ape-footer (length items) 2)))
         (v1 (octets "TAG" (pad "V1 title" 30) (pad "V1 artist" 30) (pad "V1 album" 30)
                     "2001" (pad "" 30) 255)))
    (with-temporary-file (path (octets first second (audio) ape v1) :type "mp3")
      (let ((file (read-audio-file path)))
        (is (equal "ID3 first" (tag file "TITLE")))
        (is (equal '("One" "Two") (tag-values file "ARTIST")))
        (is (equal "Stacked composer" (tag file "COMPOSER")))
        (is (equal "APE album" (tag file "ALBUM")))
        (is (equal "2001" (tag file "DATE")))))
    (multiple-value-bind (blocks audio) (split-test-flac (file-octets (fixture "flac-16-44.flac")))
      (dolist (native (list (test-vorbis-bytes "v" "TITLE=Native") (test-vorbis-bytes "v")))
        (with-temporary-file
            (path (octets first second
                           (test-flac-bytes
                            (append (remove 4 blocks :key #'car) (list (cons 4 native)))
                            (octets audio ape v1))) :type "flac")
          (let ((file (read-audio-file path)))
            (is (equal (if (tagsmith::read-vorbis-comment native 0 (length native)) "Native" "ID3 first")
                       (tag file "TITLE")))
            (is (equal '("One" "Two") (tag-values file "ARTIST")))
            (is (equal "Stacked composer" (tag file "COMPOSER")))
            (is (equal "APE album" (tag file "ALBUM")))
            (is (equal "2001" (tag file "DATE")))))))))

(test reader-ape-container-storage-priority
  (let* ((id3 (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 3 "ID3 title"))
                                (frame 4 "TPE1" (text-frame 3 "ID3 artist")))))
         (items (ape-item "Title" "APE title"))
         (ape (octets items (ape-footer (length items) 1)))
         (v1 (octets "TAG" (pad "V1 title" 30) (pad "V1 artist" 30) (pad "V1 album" 30)
                     "2001" (pad "" 30) 255))
         (monkey (make-array 76 :element-type '(unsigned-byte 8) :initial-element 0))
         (musepack (octets "MP+" 7 (u32le 40) (u32le 0)))
         (wavpack (tagsmith::with-source (source (fixture "wavpack.wv"))
                    (subseq (file-octets (fixture "wavpack.wv")) 0
                            (nth-value 3 (tagsmith::read-trailing-tags source))))))
    (replace monkey (octets "MAC " (u16le 3980)) :start1 0)
    (replace monkey (u32le 52) :start1 8)
    (replace monkey (u32le 73728) :start1 56)
    (replace monkey (u32le 44100) :start1 60)
    (replace monkey (u32le 1) :start1 64)
    (replace monkey (octets (u16le 16) (u16le 2) (u32le 44100)) :start1 68)
    (dolist (body (list wavpack monkey musepack))
      (with-temporary-file (path (octets id3 body ape v1))
        (let ((file (read-audio-file path)))
          (is (equal "APE title" (tag file "TITLE")))
          (is (equal "ID3 artist" (tag file "ARTIST")))
          (is (equal "V1 album" (tag file "ALBUM")))
          (is (equal "2001" (tag file "DATE"))))))))

(test reader-dsd-storage-priority
  (let* ((first (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 3 "First")))))
         (second (id3v2-tag 4 (list (frame 4 "TPE1" (text-frame 3 "Second artist")))))
         (dsf (make-array 80 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace dsf (octets "DSD ") :start1 0)
    (replace dsf (u64le 80) :start1 20)
    (replace dsf (octets "fmt ") :start1 28)
    (replace dsf (octets (u32le 2) (u32le 2822400)) :start1 52)
    (replace dsf (u64le 2822400) :start1 64)
    (with-temporary-file (path (octets dsf first second) :type "dsf")
      (let ((file (read-audio-file path)))
        (is (equal "First" (tag file "TITLE")))
        (is (equal "Second artist" (tag file "ARTIST")))))
    (flet ((dff-chunk (id body)
             (octets id (u32 0) (u32 (length body)) body (if (oddp (length body)) (octets 0) (octets)))))
      (let* ((prop (dff-chunk "PROP"
                              (octets "SND "
                                      (dff-chunk "FS  " (u32 2822400))
                                      (dff-chunk "CHNL" (octets 0 2 "SLFTSRGT")))))
             (body (octets "DSD " prop (dff-chunk "ID3 " first) (dff-chunk "ID3 " second))))
        (with-temporary-file (path (octets "FRM8" (u32 0) (u32 (length body)) body) :type "dff")
          (let ((file (read-audio-file path)))
            (is (equal "First" (tag file "TITLE")))
            (is (equal "Second artist" (tag file "ARTIST")))))))))

(test reader-chunk-storage-priority
  (flet ((riff (id bytes) (octets id (u32le (length bytes)) bytes
                                 (if (oddp (length bytes)) (octets 0) (octets))))
         (aiff (id bytes) (octets id (u32 (length bytes)) bytes
                                 (if (oddp (length bytes)) (octets 0) (octets)))))
    (let* ((original (file-octets (fixture "pcm-24.wav")))
           (first (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 3 "ID3 title")))))
           (second (id3v2-tag 4 (list (frame 4 "TCOM" (text-frame 3 "Second composer")))))
           (info (riff "LIST" (octets "INFO" (riff "IART" (octets "INFO artist" 0)))))
           (bytes (octets original (riff "ID3 " first) (riff "id3 " second) info)))
      (replace bytes (u32le (- (length bytes) 8)) :start1 4)
      (with-temporary-file (path bytes :type "wav")
        (let ((file (read-audio-file path)))
          (is (equal "Tïtle" (tag file "TITLE")))
          (is (equal "Ärtist" (tag file "ARTIST")))
          (is (equal "Second composer" (tag file "COMPOSER"))))))
    (let* ((original (file-octets (fixture "pcm-16.aiff")))
           (tag (id3v2-tag 4 (list (frame 4 "TPE1" (text-frame 3 "ID3 artist")))))
           (bytes (octets original (aiff "ID3 " tag) (aiff "ANNO" (octets "Native comment")))))
      (replace bytes (u32 (- (length bytes) 8)) :start1 4)
      (with-temporary-file (path bytes :type "aiff")
        (let ((file (read-audio-file path)))
          (is (equal "Tïtle" (tag file "TITLE")))
          (is (equal "ID3 artist" (tag file "ARTIST")))
          (is (equal "Native comment" (tag file "COMMENT"))))))))

(test reader-mp4-metadata-regions
  (let ((original (file-octets (fixture "aac.m4a"))))
    (flet ((test-atom (type data) (octets (u32 (+ 8 (length data))) type data)))
      (let* ((data (test-atom "data" (octets (u32 1) (u32 0) "Second composer")))
             (item (test-atom (octets 169 119 114 116) data))
             (ilst (test-atom "ilst" item))
             (metadata (test-atom "udta" (test-atom "meta" (octets (u32 0) ilst)))))
        (tagsmith::with-source (source (fixture "aac.m4a"))
          (let* ((top (tagsmith::make-atom "" 0 0 (length original)))
                 (moov (find "moov" (tagsmith::child-atoms source top) :key #'tagsmith::atom-type :test #'equal))
                 (start (tagsmith::atom-start moov))
                 (end (tagsmith::atom-end moov))
                 (bytes (octets (subseq original 0 end) metadata (subseq original end))))
            (replace bytes (u32 (+ (- end start) (length metadata))) :start1 start)
            (with-temporary-file (path bytes :type "m4a")
              (let ((file (read-audio-file path)))
                (is (equal "Tïtle" (tag file "TITLE")))
                (is (equal "Second composer" (tag file "COMPOSER")))))))))))

(test reader-asf-region-priority
  (let* ((first (conformance-asf-object "C5F8CBEA-5BAF-4877-8467-AA8C44FA4CCA"
                                       (octets (u16le 1) (conformance-asf-record
                                                         "WM/Composer" 0 (subseq (encoded 1 "First") 2)))))
         (second (conformance-asf-object "44231C94-9498-49D1-A141-1D134E457054"
                                        (octets (u16le 2)
                                                (conformance-asf-record "WM/Composer" 0
                                                                        (subseq (encoded 1 "Second") 2))
                                                (conformance-asf-record "WM/Lyrics" 0
                                                                        (subseq (encoded 1 "Lyrics") 2))))))
    (with-temporary-file (path (conformance-asf (list first second)) :type "wma")
      (let ((file (read-audio-file path)))
        (is (equal '("First") (tag-values file "COMPOSER")))
        (is (equal "Lyrics" (tag file "LYRICS")))))))

(test reader-ogg-stream-property-priority
  (let* ((packets (mapcar #'cdr (test-ogg-packets (file-octets (fixture "flac.oga")))))
         (first (copy-list packets))
         (later (copy-list packets)))
    (setf (second first) (let ((body (test-vorbis-bytes "v" "TITLE=First")))
                          (octets 132 (subseq (u32 (length body)) 1) body))
          (second later) (let ((body (test-vorbis-bytes "v" "TITLE=Later" "COMPOSER=Later composer")))
                          (octets 132 (subseq (u32 (length body)) 1) body)))
    (with-temporary-file (path (octets (repack-test-ogg first :serial 71)
                                       (repack-test-ogg later :serial 71)) :type "ogg")
      (let ((file (read-audio-file path)))
        (is (equal "First" (tag file "TITLE")))
        (is (equal "Later composer" (tag file "COMPOSER")))
        (is (= 1 (tagsmith:audio-file-duration file)))))))

(test vorbis-field-identity-and-preservation
  (let* ((fields '("TITLE=plain" " TITLE=leading" "TITLE =trailing"
                   "MUSICBRAINZ ALBUM ID=spaced" "MUSICBRAINZ_ALBUMID=underscore" "odd-field"))
         (bytes (conformance-flac fields)))
    (with-write-copy (path bytes)
      (let ((file (read-audio-file path)))
        (is (equal '("plain") (tag-values file "TITLE")))
        (is (equal "leading" (tag file " TITLE")))
        (is (equal "trailing" (tag file "TITLE ")))
        (is (equal '("underscore") (tag-values file "MUSICBRAINZ_ALBUMID")))
        (is (equal "spaced" (tag file "MUSICBRAINZ ALBUM ID"))))
      (let ((file (tagsmith:update-tags path '(("TITLE" "Changed") (" NEW " "New")
                                            ("MUSICBRAINZ_ALBUMID" "New ID")))))
        (is (equal "leading" (tag file " TITLE")))
        (is (equal "trailing" (tag file "TITLE ")))
        (is (equal "spaced" (tag file "MUSICBRAINZ ALBUM ID")))
        (is (equal "New" (tag file " NEW ")))
        (is (equal "New ID" (tag file "MUSICBRAINZ_ALBUMID"))))
      (let ((body (cdr (assoc 4 (nth-value 0 (split-test-flac (file-octets path)))))))
        (dolist (field (cdr fields))
          (unless (string= field "MUSICBRAINZ_ALBUMID=underscore")
            (is (not (null (search (octets field) body :test #'=))))))))))

(test id3v24-writer-frame-boundaries
  (dolist (patch '((("TITLE" "A"))
                   (("TITLE" "A longer replacement"))
                   (("TITLE"))
                   (("TITLE") ("X=Y"))))
    (with-write-copy
        (path (conformance-id3-flac
               (list (frame 4 "TXXX" (described-frame 3 "X=Y" "Keep"))
                     (frame 4 "TIT2" (text-frame 3 "Before")))))
      (multiple-value-bind (file changed) (tagsmith:update-tags path patch)
        (is (eq t changed))
        (dolist (snapshot (list file (read-audio-file path)))
          (is (equal (cdr (assoc "TITLE" patch :test #'string=))
                     (tag-values snapshot "TITLE")))
          (is (equal (if (assoc "X=Y" patch :test #'string=) nil '("Keep"))
                     (tag-values snapshot "X=Y"))))))))

(test id3v24-writer-unsynchronisation-declaration
  (let ((frames (list (frame 4 "TXXX" (described-frame 0 "X=Y" "Keep"))
                      (frame 4 "TIT2" (text-frame 0 "Before")))))
    (dolist (frame frames) (setf (aref frame 9) 2))
    (with-write-copy (path (conformance-id3-flac frames :flags #x80))
      (let ((file (tagsmith:update-tags path '(("TITLE" "Changed 🎵") ("GENRE" "Ambient" "Electronic")))))
        (is (equal "Changed 🎵" (tag file "TITLE")))
        (is (equal "Keep" (tag file "X=Y"))))
      (is (not (logbitp 7 (aref (file-octets path) 5)))))))

(test id3v24-writer-restrictions-remain-truthful
  (dolist (size '(5 5000 1100000))
    (let ((frames (list (frame 4 "TXXX" (described-frame 3 "X=Y" "Keep"))
                        (frame 4 "TIT2" (text-frame 3 "Before")))))
      (with-write-copy (path (conformance-id3-flac frames :flags #x40
                                  :extended (octets (synchsafe 8) 1 #x10 1 #xdc)))
        (let ((file (tagsmith:update-tags path (list (list "TITLE" (make-string size :initial-element #\x))))))
          (is (= size (length (tag file "TITLE"))))
          (is (equal "Keep" (tag file "X=Y"))))
        (let* ((bytes (file-octets path))
               (restriction (conformance-id3-restriction bytes))
               (tag-size (+ 10 (tagsmith::synchsafe-u32 bytes 6))))
          (when (= size 5) (is (eql #xdc restriction)))
          (when restriction
            (is (<= tag-size (aref #(1048576 131072 40960 4096) (ldb (byte 2 6) restriction))))
            (let ((limit (aref #(nil 1024 128 30) (ldb (byte 2 3) restriction))))
              (when limit (is (<= size limit))))))))))

(test id3-people-byte-order-and-escaped-genres
  (dolist (role '("producer" "PRODUCER"))
    (with-tagged-mp3 (file (id3v2-tag 3 (list (frame 3 "IPLS" (text-frame 0 role "Alice" "engineer" "Bob")))))
      (is (equal "Alice" (tag file "PRODUCER")))
      (is (equal "Bob" (tag file "ENGINEER")))))
  (dolist (id '("TXXX" "COMM" "USLT"))
    (let* ((language (if (string= id "TXXX") "" "eng"))
           (description (if (string= id "TXXX") "CUSTOM" ""))
           (body (octets 1 language (encoded 1 description) 0 0 (subseq (encoded 1 "Keep") 2)))
           (key (cond ((string= id "TXXX") "CUSTOM") ((string= id "COMM") "COMMENT") (t "LYRICS"))))
      (with-tagged-mp3 (file (id3v2-tag 3 (list (frame 3 id body))))
        (is (equal "Keep" (tag file key))))))
  (with-tagged-mp3 (file (id3v2-tag 4 (list (frame 4 "TPE1" (octets 1 (encoded 1 "One") 0 0
                                                                 (subseq (encoded 1 "Two") 2))))))
    (is (equal '("One" "Two") (tag-values file "ARTIST"))))
  (dolist (entry '(("((17)" "(17)") ("(55)((I think...)" "(I think...)")
                    ("((Literal)" "(Literal)")))
    (with-tagged-mp3 (file (id3v2-tag 3 (list (frame 3 "TCON" (text-frame 0 (car entry))))))
      (is (equal (second entry) (tag file "GENRE"))))))

(test flac-long-picture-description
  (multiple-value-bind (blocks frames) (split-test-flac (file-octets (fixture "flac-cover.flac")))
    (let* ((old (conformance-picture))
           (mime-end (+ 8 (tagsmith::u32be old 4)))
           (description-end (+ mime-end 4 (tagsmith::u32be old mime-end)))
           (picture (octets (subseq old 0 mime-end) (u32 5000) (make-array 5000 :element-type '(unsigned-byte 8)
                                                                 :initial-element 120)
                           (subseq old description-end)))
           (bytes (test-flac-bytes (append (remove 6 blocks :key #'car) (list (cons 6 picture))) frames)))
      (with-write-copy (path bytes)
        (let* ((file (read-audio-file path)) (pictures (tagsmith:audio-file-pictures file)))
          (is (= 1 (length pictures)))
          (when pictures
            (is (= 5000 (length (tagsmith:picture-description (first pictures)))))
            (is (= 101 (length (tagsmith:read-picture-data file (first pictures)))))))
        (let ((file (tagsmith:update-tags path '(("TITLE" "Changed")))))
          (is (= 1 (length (tagsmith:audio-file-pictures file)))))))))

(test xiph-comment-pictures-and-preservation
  (dolist (name '("native" "vorbis.ogg" "opus.opus" "flac.oga" "speex.spx"))
    (let ((fields (list "TITLE=Before" (conformance-picture-field))))
      (with-write-copy
          (path (if (string= name "native") (conformance-flac fields)
                    (let* ((packets (mapcar #'cdr (test-ogg-packets (file-octets (fixture name)))))
                           (start (cond ((string= name "vorbis.ogg") 7) ((string= name "opus.opus") 8)
                                        ((string= name "flac.oga") 4) (t 0)))
                           (body (apply #'test-vorbis-bytes "v" fields))
                           (prefix (subseq (second packets) 0 start)))
                      (when (string= name "flac.oga") (replace prefix (subseq (u32 (length body)) 1) :start1 1))
                      (setf (second packets) (octets prefix body (if (string= name "vorbis.ogg") (octets 1) (octets))))
                      (repack-test-ogg packets))))
        (dolist (file (list (read-audio-file path) (tagsmith:update-tags path '(("TITLE" "Changed")))))
          (let ((pictures (tagsmith:audio-file-pictures file)))
            (is (= 1 (length pictures)))
            (when pictures
              (is (equal "image/png" (tagsmith:picture-mime-type (first pictures))))
              (is (= 101 (length (tagsmith:read-picture-data file (first pictures)))))))
          (is (equal (subseq (conformance-picture-field) 23) (tag file "METADATA_BLOCK_PICTURE"))))))))

(test ogg-flac-metadata-pictures
  (let ((file (read-audio-file (fixture "flac-cover.oga"))))
    (is (= 1 (length (tagsmith:audio-file-pictures file))))
    (when (tagsmith:audio-file-pictures file)
      (is (= 101 (length (tagsmith:read-picture-data file (first (tagsmith:audio-file-pictures file)))))))))

(test ogg-first-stream-duration
  (let* ((packets (mapcar #'cdr (test-ogg-packets (file-octets (fixture "flac.oga")))))
         (first (repack-test-ogg packets :serial 71 :granule 44100))
         (later (repack-test-ogg (mapcar #'cdr (test-ogg-packets (file-octets (fixture "flac-two.oga"))))
                                :serial 71 :granule 88200))
         (other (repack-test-ogg packets :serial 72 :granule 44100)))
    (dolist (tail (list later (apply #'octets (make-list 8 :initial-element other))))
      (with-write-copy (path (octets first tail))
        (is (= 1 (or (tagsmith:audio-file-duration (read-audio-file path)) -1)))
        (let ((file (tagsmith:update-tags path '(("TITLE" "Changed")))))
          (is (= 1 (or (tagsmith:audio-file-duration file) -1))))))))

(test ogg-comments-beyond-1024-pages
  (let* ((packets (mapcar #'cdr (test-ogg-packets (file-octets (fixture "opus.opus")))))
         (body (test-vorbis-bytes "v" (concatenate 'string "COMMENT=" (make-string (* 255 1025) :initial-element #\x))))
         (comment (octets "OpusTags" body))
         (laces (test-packet-laces comment))
         (pages (list (test-ogg-page 71 0 2 0 (apply #'octets (test-packet-laces (first packets))) (first packets)))))
    (loop for size in laces for at from 0 by 255 for sequence from 1
          do (push (test-ogg-page 71 sequence (if (= sequence 1) 0 1)
                                  (if (= size 255) #xffffffffffffffff 0) (octets size)
                                  (subseq comment at (+ at size))) pages))
    (let* ((audio (repack-test-ogg (cddr packets) :serial 71 :granule 48312))
           (audio-pages (test-ogg-pages audio)))
      (loop for page in audio-pages for sequence from (1+ (length laces))
            do (setf (aref page 5) (logand (aref page 5) (lognot 2)))
               (replace page (u32le sequence) :start1 18)
               (replace page (u32le (test-ogg-crc page)) :start1 22))
      (with-write-copy (path (apply #'octets (append (nreverse pages) audio-pages)))
        (is (= (* 255 1025) (length (tag (read-audio-file path) "COMMENT"))))
        (let ((file (tagsmith:update-tags path '(("TITLE" "Changed")))))
          (is (= (* 255 1025) (length (tag file "COMMENT"))))
          (is (equal "Changed" (tag file "TITLE"))))))))

(test mp4-total-only-positions
  (let* ((bytes (file-octets (fixture "alac.m4a")))
         (track (search (octets "trkn") bytes :test #'=))
         (disc (search (octets "disk") bytes :test #'=)))
    (is (not (null track)))
    (is (not (null disc)))
    (setf (aref bytes (+ track 22)) 0 (aref bytes (+ track 23)) 0
          (aref bytes (+ disc 22)) 0 (aref bytes (+ disc 23)) 0)
    (with-temporary-file (path bytes :type "m4a")
      (let ((file (read-audio-file path)))
        (is (= 12 (or (tagsmith:track-total file) -1)))
        (is (= 2 (or (tagsmith:disc-total file) -1)))))))

(test asf-header-extension-metadata
  (let* ((lyrics (subseq (encoded 1 (make-string 40000 :initial-element #\L)) 2))
         (metadata (conformance-asf-object "C5F8CBEA-5BAF-4877-8467-AA8C44FA4CCA"
                                          (octets (u16le 1) (conformance-asf-record "WM/Composer" 0
                                                                 (subseq (encoded 1 "Composer") 2) 0 1))))
         (library (conformance-asf-object "44231C94-9498-49D1-A141-1D134E457054"
                                         (octets (u16le 1) (conformance-asf-record "WM/Lyrics" 0 lyrics 1)))))
    (with-temporary-file (path (conformance-asf (list metadata library)) :type "wma")
      (let ((file (read-audio-file path)))
        (is (equal "Composer" (tag file "COMPOSER")))
        (is (= 40000 (length (tag file "LYRICS"))))
        (is (equal "Tïtle" (tag file "TITLE")))))))

(test asf-terminal-header-extension-read
  ;; Regression: a Header Extension placed at the very end of the ASF Header Object must not
  ;; read past the Header buffer when stepping its sub-object loop (caught on CLISP).
  (multiple-value-bind (fp sp cl data) (test-asf-base-parts)
    (let* ((mlo (test-asf-metadata
                 (list (test-asf-meta-item "WM/Genre" 0 (test-asf-utf16z "Ambient")))
                 t))
           (hext (test-asf-header-ext (list mlo)))
           (bytes (test-asf-rebuild (list fp sp cl hext) data)))
      (with-temporary-file (path bytes :type "wma")
        (let ((file (read-audio-file path)))
          (is (equal '("Ambient") (tag-values file "GENRE"))))))))

(test mpeg-rejects-non-mpeg-containers-and-trailing-sync
  ;; Regression: unsupported binary containers (non-Matroska EBML wrapping real MP3 frames, TAK,
  ;; OptimFROG, or arbitrary binary data containing a single unconfirmed sync near EOF)
  ;; must return NIL rather than being misidentified as :mpeg and mutated by update-tags.
  (let* ((mp3 (file-octets (fixture "mp3-mono-bare.mp3")))
         (ebml-with-mp3 (octets #(#x1a #x45 #xdf #xa3 #x8c
                                  #x42 #x86 #x81 #x01
                                  #x42 #x82 #x85 #x6f #x74 #x68 #x65 #x72)
                                (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
                                mp3))
         (tak-with-sync (octets "tBaK"
                                (make-array 32 :element-type '(unsigned-byte 8) :initial-element 1)
                                #(#xff #xf3 #x70 #x00)
                                (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
         (ofr-with-sync (octets "OFR "
                                (make-array 32 :element-type '(unsigned-byte 8) :initial-element 1)
                                #(#xff #xff #x90 #x00)
                                (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0)))
         (id3-then-tak (octets (tagsmith::new-ordinary-id3v24-tag '(("TITLE" "Old")))
                               "tBaK"
                               mp3))
         (random-trailing-sync (octets (make-array 64 :element-type '(unsigned-byte 8) :initial-element #x55)
                                       #(#xff #xfb #x90 #x00)
                                       (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0))))
    (dolist (sample (list ebml-with-mp3 tak-with-sync ofr-with-sync id3-then-tak random-trailing-sync))
      (with-temporary-file (path sample :type "bin")
        (is (null (read-audio-file path)))
        (signals tagsmith:unsupported-tag-update
          (tagsmith:update-tags path '(("TITLE" "Should Not Mutate"))))
        (is (equalp sample (file-octets path)))))))
