;;; Reads audio properties, tags, chapters, and embedded pictures, and updates text tags and embedded
;;; artwork across FLAC, Ogg, MPEG, ADTS AAC, TrueAudio, MP4, Matroska/WebM, CAF, WavPack, Monkey's
;;; Audio, Musepack, WAV/RF64/BW64, AIFF/AIFC, DSF, DFF, and ASF/WMA files.
(asdf:defsystem #:tagsmith
  :description "Pure Common Lisp library for reading and writing audio metadata, artwork, and chapters"
  :author "Innokentii Enikeev <enikesha@gmail.com>"
  :license "MIT"
  :version "1.7.3"
  :homepage "https://github.com/enikesha/tagsmith"
  :bug-tracker "https://github.com/enikesha/tagsmith/issues"
  :source-control (:git "https://github.com/enikesha/tagsmith.git")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "octets")
               (:file "source")
               (:file "zlib")
               (:file
                #+(and sbcl 64-bit (or darwin linux) (not tagsmith-portable-io)) "sources/sbcl"
                #+(and ccl arm64-target (or darwin linux) (not tagsmith-portable-io)) "sources/ccl"
                #+(and abcl nio (or darwin linux) (not tagsmith-portable-io)) "sources/abcl"
                #-(and (or (and sbcl 64-bit (or darwin linux))
                           (and ccl arm64-target (or darwin linux))
                           (and abcl nio (or darwin linux)))
                       (not tagsmith-portable-io)) "sources/streams")
               (:file "audio-file")
               (:file "properties")
               (:file "genres")
               (:file "write-plan")
               (:file "mp4-atom")
               (:file "ebml")
               (:module "tags"
                :serial t
                :components ((:file "id3v1")
                             (:file "id3v2")
                             (:file "id3v2-write")
                             (:file "iff-text")
                             (:file "caf-info")
                             (:file "ape")
                             (:file "trailing")
                             (:file "flac-picture")
                             (:file "vorbis-comment")
                             (:file "mp4-ilst")
                             (:file "asf-tags")
                             (:file "matroska-tags")))
               (:module "formats"
                :serial t
                :components ((:file "mpeg")
                             (:file "adts")
                             (:file "tta")
                             (:file "flac")
                             (:file "flac-write")
                             (:file "mp4")
                             (:file "mp4-write")
                             (:file "ogg-page")
                             (:file "ogg")
                             (:file "ogg-write")
                             (:file "iff")
                             (:file "iff-write")
                             (:file "caf")
                             (:file "caf-write")
                             (:file "dsd")
                             (:file "dsd-write")
                             (:file "asf")
                             (:file "asf-write")
                             (:file "matroska")
                             (:file "matroska-write")
                             (:file "wavpack")
                             (:file "monkeys-audio")
                             (:file "musepack")
                             (:file "ape-tagged-write")))
               (:file "supported-formats")
               (:file "read")
               (:file "write")
               (:file "write-filesystem"))
  :in-order-to ((asdf:test-op (asdf:test-op #:tagsmith/tests))))

(asdf:defsystem #:tagsmith/tests
  :description "Test suite for tagsmith"
  :depends-on (#:tagsmith #:fiveam #:flexi-streams)
  :pathname "t/"
  :serial t
  :components ((:file "package")
               (:file "formats")
               (:file "source")
               (:file "zlib")
               (:file "id3v2")
               (:file "mpeg-length")
               (:file "robustness")
               (:file "write")
               (:file "write-filesystem")
               (:file "ogg-write")
               (:file "mp4-write")
               (:file "ape-write")
               (:file "chunked-write")
               (:file "asf-write")
               (:file "picture-write")
               (:file "phase8a")
               (:file "matroska-write")
               (:file "caf-write")
               (:file "reader-extras")
               (:file "id3v2-upgrade")
               (:file "conformance"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (unless (uiop:symbol-call '#:tagsmith/tests '#:run-tests)
               (error "tagsmith's tests failed"))))

(asdf:defsystem #:tagsmith/stress-tests
  :depends-on (#:tagsmith/tests)
  :pathname "t/"
  :components ((:file "stress"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (unless (uiop:symbol-call '#:tagsmith/tests '#:run-stress-tests)
               (error "tagsmith's stress tests failed"))))
