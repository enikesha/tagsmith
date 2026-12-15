;;; ID3v2 tags built here, frame by frame, in front of an untagged MPEG stream: the versions, encodings
;;; and quirks that ffmpeg's fixtures don't have.
(in-package #:tagsmith/tests)
(in-suite tagsmith)

(defun encoded (encoding text)
  "TEXT in ID3v2 ENCODING (0 Latin-1, 1 UTF-16 with a BOM, 2 UTF-16BE, 3 UTF-8)."
  (ecase encoding
    (0 (flexi-streams:string-to-octets text :external-format :latin-1))
    (1 (octets #xFF #xFE (flexi-streams:string-to-octets text :external-format (flexi-streams:make-external-format :utf-16 :little-endian t))))
    (2 (flexi-streams:string-to-octets text :external-format (flexi-streams:make-external-format :utf-16 :little-endian nil)))
    (3 (flexi-streams:string-to-octets text :external-format :utf-8))))

(defun terminator (encoding) (if (member encoding '(1 2)) (octets 0 0) (octets 0)))

(defun text-frame (encoding &rest texts)
  "A text frame's content: the encoding, then TEXTS separated by terminators."
  (apply #'octets encoding
         (loop for (text . more) on texts
               collect (encoded encoding text)
               when more collect (terminator encoding))))

(defun described-frame (encoding description text &key language)
  (octets encoding (or language "") (encoded encoding description) (terminator encoding) (encoded encoding text)))

(defun synchsafe (n)
  (octets (ldb (byte 7 21) n) (ldb (byte 7 14) n) (ldb (byte 7 7) n) (ldb (byte 7 0) n)))

(defun frame (version id content &key plain-size)
  "One frame of VERSION; PLAIN-SIZE writes a 2.4 size the way iTunes did, not synchsafe."
  (let ((size (length content)))
    (ecase version
      (2 (octets id (ldb (byte 8 16) size) (ldb (byte 8 8) size) (ldb (byte 8 0) size) content))
      (3 (octets id (u32 size) 0 0 content))
      (4 (octets id (if plain-size (u32 size) (synchsafe size)) 0 0 content)))))

(defun unsynchronised (octets)
  "OCTETS with ID3v2 unsynchronisation applied: a #x00 after each #xFF."
  (apply #'octets (loop for o across octets collect o when (= o #xFF) collect 0)))

(defun id3v2-tag (version frames &key unsynchronise (padding 16))
  (let ((body (apply #'octets (append frames (list (make-array padding :element-type '(unsigned-byte 8)
                                                                       :initial-element 0))))))
    (when unsynchronise (setf body (unsynchronised body)))
    (octets "ID3" version 0 (if unsynchronise #x80 0) (synchsafe (length body)) body)))

(defun audio () (file-octets (fixture "mp3-mono-bare.mp3")))

(defmacro with-tagged-mp3 ((file &rest tag-parts) &body body)
  (let ((path (gensym "PATH")))
    `(with-temporary-file (,path (octets ,@tag-parts (audio)) :type "mp3")
       (let ((,file (read-audio-file ,path)))
         ,@body))))

(defun ape-item (key value)
  (let ((value (encoded 3 value)))
    (octets (u32le (length value)) (u32le 0) key 0 value)))

(defun ape-footer (items-length count)
  (octets "APETAGEX" (u32le 2000) (u32le (+ items-length 32)) (u32le count) (u32le 0) (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))

(defun stored-test-zlib (payload)
  (let ((a 1) (b 0))
    (loop for byte across payload do (setf a (mod (+ a byte) 65521) b (mod (+ b a) 65521)))
    (octets 120 1 1 (u16le (length payload)) (u16le (logxor #xffff (length payload)))
            payload (u32 (+ (ash b 16) a)))))

(defun compressed-test-frame (version id payload compressed)
  (let ((bytes (frame version id (octets (if (= version 3) (u32 (length payload))
                                            (synchsafe (length payload))) compressed))))
    (setf (aref bytes 9) (if (= version 3) 128 9))
    bytes))

(test id3v2-compressed-text
  (dolist (version '(3 4))
    (with-tagged-mp3
        (file (id3v2-tag version
                        (list (compressed-test-frame
                               version "TIT2" (text-frame 0 "Compressed title")
                               (octets 120 156 99 112 206 207 45 40 74 45 46 78 77 81 40 201 44 201 73 5 0 53 197 6 88)))))
      (is (equal "Compressed title" (tag file "TITLE"))))))

(test id3v2-versions-and-encodings
  (with-tagged-mp3 (file (id3v2-tag 2 (list (frame 2 "TT2" (text-frame 0 "Old")) (frame 2 "TP1" (text-frame 1 "Ärtist")))))
    (is (equal "Old" (tag file "TITLE")))
    (is (equal "Ärtist" (tag file "ARTIST"))))
  (with-tagged-mp3 (file (id3v2-tag 3 (list (frame 3 "TIT2" (text-frame 1 "Тест")) (frame 3 "TALB" (text-frame 0 "Café")))))
    (is (equal "Тест" (tag file "TITLE")))
    (is (equal "Café" (tag file "ALBUM"))))
  (with-tagged-mp3 (file (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 3 "ユニコード"))
                                            (frame 4 "TPE1" (text-frame 3 "One" "Two"))
                                            (frame 4 "TALB" (text-frame 2 "Big Endian")))))
    (is (equal "ユニコード" (tag file "TITLE")))
    (is (equal '("One" "Two") (tag-values file "ARTIST")))
    (is (equal "Big Endian" (tag file "ALBUM")))))

(test id3v2-unsynchronisation
  ;; ÿ is #xFF in Latin-1: unsynchronisation puts a #x00 after it, which reading takes out again
  (with-tagged-mp3 (file (id3v2-tag 3 (list (frame 3 "TIT2" (text-frame 0 "ÿes ÿ"))) :unsynchronise t))
    (is (equal "ÿes ÿ" (tag file "TITLE")))))

(test id3v24-plain-sizes
  ;; A frame over 127 octets, sized as iTunes wrote 2.4 sizes, then a frame after it that must be found
  (let ((long (make-string 200 :initial-element #\a)))
    (with-tagged-mp3 (file (id3v2-tag 4 (list (frame 4 "TIT2" (text-frame 0 long) :plain-size t)
                                              (frame 4 "TPE1" (text-frame 0 "After") :plain-size t))))
      (is (equal long (tag file "TITLE")))
      (is (equal "After" (tag file "ARTIST"))))))

(test id3v2-frames
  (with-tagged-mp3 (file (id3v2-tag 3 (list (frame 3 "TXXX" (described-frame 0 "MusicBrainz Album Id" "abc-123"))
                                            (frame 3 "TXXX" (described-frame 1 "CATALOGNUMBER" "CAT 1"))
                                            (frame 3 "COMM" (described-frame 0 "" "A comment" :language "eng"))
                                            (frame 3 "COMM" (described-frame 0 "iTunNORM" "x" :language "eng"))
                                            (frame 3 "UFID" (octets "http://musicbrainz.org" 0 "track-id"))
                                            (frame 3 "TCON" (text-frame 0 "(17)"))
                                            (frame 3 "TYER" (text-frame 0 "1992"))
                                            (frame 3 "TDAT" (text-frame 0 "0111"))
                                            (frame 3 "TPE2" (text-frame 0 "Various")))))
    (is (equal "abc-123" (tag file "MUSICBRAINZ_ALBUMID")))
    (is (equal "CAT 1" (tag file "CATALOGNUMBER")))
    (is (equal "A comment" (tag file "COMMENT")))
    (is (equal "x" (tag file "COMMENT:ITUNNORM")))
    (is (equal "track-id" (tag file "MUSICBRAINZ_TRACKID")))
    (is (equal "Rock" (tag file "GENRE")))
    (is (equal "1992-11-01" (tag file "DATE")))
    (is (equal "Various" (tag file "ALBUMARTIST")))))

(test genre-references
  (is (equal "Rock" (tagsmith::genre-text "17")))
  (is (equal "Rock" (tagsmith::genre-text "(17)")))
  (is (equal "Hard" (tagsmith::genre-text "(17)Hard")))
  (is (equal "Remix" (tagsmith::genre-text "(RX)")))
  (is (equal "Shoegaze" (tagsmith::genre-text "Shoegaze")))
  (is (equal "255" (tagsmith::genre-text "255"))))

(test id3v1-and-ape-fallback
  ;; ID3v1 alone, then an APE tag before it, which speaks for the file over ID3v1
  (let* ((id3v1 (octets "TAG" (pad "V1 Title" 30) (pad "V1 Artist" 30) (pad "V1 Album" 30) "2001"
                        (pad "" 28) 0 7 17))
         (items (octets (ape-item "Title" "APE Title") (ape-item "Track" "4")))
         (ape (octets items (ape-footer (length items) 2))))
    (with-temporary-file (path (octets (audio) id3v1) :type "mp3")
      (let ((file (read-audio-file path)))
        (is (equal "V1 Title" (tag file "TITLE")))
        (is (equal "7" (tag file "TRACKNUMBER")))
        (is (equal "Rock" (tag file "GENRE")))
        (is (equal "2001" (tag file "DATE")))))
    (with-temporary-file (path (octets (audio) ape id3v1) :type "mp3")
      (let ((file (read-audio-file path)))
        (is (equal "APE Title" (tag file "TITLE")))
        (is (equal "4" (tag file "TRACKNUMBER")))))))

(test flac-after-id3v2
  ;; Some rippers put an ID3v2 tag before "fLaC": the stream is still FLAC, and its own tags win
  (with-temporary-file (path (octets (id3v2-tag 3 (list (frame 3 "TIT2" (text-frame 0 "From ID3"))
                                                        (frame 3 "TCOM" (text-frame 0 "Only in ID3"))))
                                     (file-octets (fixture "flac-16-44.flac")))
                        :type "flac")
    (let ((file (read-audio-file path)))
      (is (eq :flac (tagsmith:audio-file-container file)))
      (is (= 16 (tagsmith:audio-file-bits-per-sample file)))
      (is (equal "Tïtle" (tag file "TITLE")))
      (is (equal "Only in ID3" (tag file "COMPOSER"))))))

;;; What comes before a FLAC: ripping and tagging tools have put all of these there

(defun streaminfo (&key (rate 44100) (samples 44100))
  "A last-block STREAMINFO header and body, for 16-bit stereo."
  (octets #x80 0 0 34 0 16 0 16 0 0 0 0 0 0
          (ldb (byte 8 12) rate) (ldb (byte 8 4) rate)
          (logior (ash (ldb (byte 4 0) rate) 4) (ash 1 1) 0)
          (logior (ash #b1111 4) (ldb (byte 4 32) samples))
          (ldb (byte 8 24) samples) (ldb (byte 8 16) samples) (ldb (byte 8 8) samples) (ldb (byte 8 0) samples)
          (make-array 16 :element-type '(unsigned-byte 8) :initial-element 7)))

(defun flac-duration (&rest parts)
  "The duration of the file of PARTS, :MALFORMED when it signals so, :NONE when it is no audio."
  (with-temporary-file (path (apply #'octets parts) :type "flac")
    (handler-case (let ((file (read-audio-file path)))
                    (if file (tagsmith:audio-file-duration file) :none))
      (tagsmith:malformed-file () :malformed))))

(test flac-streaminfo-edges
  (is (= 1 (flac-duration "fLaC" (streaminfo))))
  (is (= 5/2 (flac-duration "fLaC" (streaminfo :rate 400 :samples 1000))) "a part of a second")
  (is (= (/ (ash 1 33) 44100) (flac-duration "fLaC" (streaminfo :samples (ash 1 33))))
      "the count has 36 bits, for a recording of over 27 hours")
  (is (null (flac-duration "fLaC" (streaminfo :samples 0))) "a FLAC that doesn't say how long it is")
  (is (eq :malformed (flac-duration "fLaC" (streaminfo :rate 0))) "no sample rate is no audio stream")
  (is (eq :malformed (flac-duration "fLaC" (subseq (streaminfo) 0 20))) "cut off in its first block"))

(test flac-behind-id3v2-tags
  (let ((tag (id3v2-tag 3 (list (frame 3 "TIT2" (text-frame 0 "x"))))))
    (is (= 1 (flac-duration tag "fLaC" (streaminfo))))
    (is (= 1 (flac-duration (id3v2-tag 3 (list (frame 3 "TIT2" (text-frame 0 "x"))) :padding 300)
                            "fLaC" (streaminfo)))
        "of a size that takes more than one octet to say")
    (is (= 1 (flac-duration tag tag "fLaC" (streaminfo))) "more than one")
    (let ((footed (copy-seq tag)))
      (setf (aref footed 3) 4 (aref footed 5) #x10)
      (is (= 1 (flac-duration footed "3DI" (subseq footed 3 10) "fLaC" (streaminfo))) "with a footer"))
    (is (eq :malformed (flac-duration "ID3" 3 0 0 127 127 127 127 (make-array 100 :element-type '(unsigned-byte 8) :initial-element 0)))
        "a tag that says it goes on past the end of the file")
    (is (eq :none (flac-duration tag)) "a tag with nothing after it")))
