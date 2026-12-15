;;; Every fixture (t/fixtures/generate.sh) read whole: its format, its properties and its tags.
(in-package #:tagsmith/tests)
(in-suite tagsmith)

(defparameter +fixtures+
  ;; name container codec lossless rate channels bits seconds
  '(("mp3-cbr-id3v23.mp3" :mpeg :mp3 nil 44100 2 nil 1.045)
    ("mp3-vbr-id3v24.mp3" :mpeg :mp3 nil 44100 2 nil 1.045)
    ("mp3-cover.mp3" :mpeg :mp3 nil 44100 2 nil 1.045)
    ("mp3-mono-bare.mp3" :mpeg :mp3 nil 44100 1 nil 1.045)
    ("mp2.mp2" :mpeg :mp2 nil 44100 2 nil 1.019)
    ("flac-16-44.flac" :flac :flac t 44100 2 16 1.0)
    ("flac-24-96.flac" :flac :flac t 96000 2 24 1.0)
    ("flac-cover.flac" :flac :flac t 44100 2 16 1.0)
    ("aac.m4a" :mp4 :aac nil 44100 2 nil 1.023)
    ("aac-cover.m4a" :mp4 :aac nil 44100 2 nil 1.023)
    ("alac.m4a" :mp4 :alac t 44100 2 16 1.0)
    ("vorbis.ogg" :ogg :vorbis nil 44100 2 nil 1.0)
    ("opus.opus" :ogg :opus nil 48000 2 nil 1.0)
    ("flac.oga" :ogg :flac t 44100 2 16 1.0)
    ("pcm-24.wav" :wav :pcm t 44100 2 24 0.25)
    ("rf64.wav" :wav :pcm t 44100 2 16 0.25)
    ("pcm-16.aiff" :aiff :pcm t 44100 2 16 0.25)
    ("wavpack.wv" :wavpack :wavpack t 44100 2 16 1.0)
    ("wma.wma" :asf :wma2 nil 44100 2 nil 1.0)
    ("adts.aac" :adts :aac nil 44100 2 nil 1.045)
    ("trueaudio.tta" :tta :tta t 44100 2 16 1.0)
    ("matroska-opus.mka" :matroska :opus nil 48000 2 nil 1.008)
    ("matroska-flac.mka" :matroska :flac t 44100 2 16 0.25)
    ("webm-opus.webm" :webm :opus nil 48000 2 nil 1.008)
    ("caf-pcm.caf" :caf :pcm t 44100 2 16 0.25)
    ("caf-alac.caf" :caf :alac t 44100 2 16 0.5)))

(test properties
  (loop for (name container codec lossless rate channels bits seconds) in +fixtures+
        for file = (read-audio-file (fixture name))
        do (is (tagsmith:audio-file-p file) "~A isn't read" name)
           (when file
             (is (eq container (tagsmith:audio-file-container file)) "~A: container" name)
             (is (eq codec (tagsmith:audio-file-codec file)) "~A: codec" name)
             (is (eq lossless (and (tagsmith:audio-file-lossless-p file) t)) "~A: lossless" name)
             (is (eql rate (tagsmith:audio-file-sample-rate file)) "~A: sample rate" name)
             (is (eql channels (tagsmith:audio-file-channels file)) "~A: channels" name)
             (is (eql bits (tagsmith:audio-file-bits-per-sample file)) "~A: bits" name)
             (is (< (abs (- seconds (tagsmith:audio-file-duration file))) 0.01)
                 "~A: ~F seconds, not ~F" name (float (tagsmith:audio-file-duration file)) seconds)
             (is (plusp (tagsmith:audio-file-bit-rate file)) "~A: bit rate" name))))

(defun synthetic-mp1 ()
  (let ((bytes (make-array (* 192 80) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for at from 0 below (length bytes) by 192
          do (replace bytes #(255 255 72 192) :start1 at))
    bytes))

(test mpeg-sample-rate-versions
  (loop for bits in '(#xe3 #xf3 #xfb)
        for rate in '(8000 16000 32000)
        do (let ((frame (tagsmith::parse-mpeg-frame (octets #xff bits #x88 0) 0 0)))
             (is (= rate (tagsmith::mpeg-sample-rate frame))))))

(test tags
  ;; The fixtures that carry the generator's tags, in whatever tag format theirs is
  (loop for (name) in +fixtures+
        for file = (read-audio-file (fixture name))
        unless (member name '("mp3-mono-bare.mp3" "mp2.mp2" "adts.aac") :test #'string=)
          do (is (equal "Tïtle" (tag file "TITLE")) "~A: title" name)
             ;; ffmpeg writes AIFF's NAME chunk, and its AUTH chunk only from an "author"
             (unless (string= name "pcm-16.aiff")
               (is (equal "Ärtist" (tag file "ARTIST")) "~A: artist" name)
               (is (equal "Älbum" (tag file "ALBUM")) "~A: album" name)
               (is (equal 3 (tagsmith:track-number file)) "~A: track" name)
               (unless (member name '("pcm-24.wav" "rf64.wav") :test #'string=)
                 (is (equal 12 (tagsmith:track-total file)) "~A: track total" name)
                 ;; ffmpeg's APE writer names the item ALBUM_ARTIST, which TagLib leaves as it is
                 (is (equal "Album Artist"
                            (tag file (if (member name '("wavpack.wv" "trueaudio.tta") :test #'string=)
                                          "ALBUM_ARTIST"
                                          "ALBUMARTIST")))
                     "~A: album artist" name)
                 (is (equal 1 (tagsmith:disc-number file)) "~A: disc" name)
                 (is (equal 2 (tagsmith:disc-total file)) "~A: disc total" name)))))

(test pictures
  (dolist (name '("mp3-cover.mp3" "flac-cover.flac" "aac-cover.m4a" "matroska-opus.mka"))
    (let* ((file (read-audio-file (fixture name)))
           (picture (first (tagsmith:audio-file-pictures file))))
      (is (= 1 (length (tagsmith:audio-file-pictures file))) "~A: one picture" name)
      (when picture
        (is (equal "image/png" (tagsmith:picture-mime-type picture)) "~A: PNG" name)
        (let ((data (tagsmith:read-picture-data file picture)))
          (is (equalp #(137 80 78 71) (subseq data 0 4)) "~A: the octets are the PNG's" name)
          (is (= (tagsmith:picture-size picture) (length data)) "~A: size" name))))))

(test not-audio
  (is (null (read-audio-file (fixture "generate.sh"))))
  (with-temporary-file (path (octets))
    (is (null (read-audio-file path)))))
