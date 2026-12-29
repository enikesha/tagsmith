;;; How long an MPEG stream is that has no Xing, Info or VBRI header.
(in-package #:tagsmith/tests)
(in-suite tagsmith)

(defun mpeg-frames (count kbits &key (rate 44100))
  "COUNT frames of MPEG-1 layer III without padding, of KBITS kbit/s at RATE Hz. They hold no sound."
  (let* ((index (position kbits #(0 32 40 48 56 64 80 96 112 128 160 192 224 256 320)))
         (length (floor (* 144 1000 kbits) rate))
         (bytes (zeros (* count length))))
    (loop for at from 0 below (length bytes) by length
          do (replace bytes (octets #xff #xfb (+ (ash index 4) (ash (position rate #(44100 48000 32000)) 2)) 0) :start1 at))
    bytes))

(defun seconds-of-frames (count &optional (rate 44100)) (/ (* count 1152) rate))

(defun mpeg-properties (&rest parts)
  "The duration of the MP3 of PARTS, whether it is VBR, and its bit rate."
  (with-temporary-file (path (apply #'octets parts) :type "mp3")
    (let ((file (read-audio-file path)))
      (list (tagsmith:audio-file-duration file) (and (tagsmith:audio-file-vbr-p file) t)
            (tagsmith:audio-file-bit-rate file)))))

(test an-mp3-that-begins-with-silence-is-as-long-as-its-frames
  (let ((parts (list (mpeg-frames 40 32) (mpeg-frames 300 192) (mpeg-frames 300 128))))
    (destructuring-bind (seconds vbr-p bit-rate) (apply #'mpeg-properties parts)
      (is (= (seconds-of-frames 640) seconds))
      (is-true vbr-p)
      (is (= bit-rate (round (* 8 (reduce #'+ parts :key #'length)) seconds))))
    (is (= (seconds-of-frames 640)
           (first (apply #'mpeg-properties (id3v2-tag 3 (list (frame 3 "TIT2" (text-frame 0 "x")))) parts)))
        "behind a tag")))

(test a-bit-rate-that-varies-only-later-is-seen
  ;; What is read first, 8 KB, holds 19 frames of 128 kbit/s
  (is (equal (list (seconds-of-frames 1000) t) (subseq (mpeg-properties (mpeg-frames 500 128) (mpeg-frames 500 256)) 0 2)))
  (is (equal (list (seconds-of-frames 900) t)
             (subseq (mpeg-properties (mpeg-frames 300 128) (mpeg-frames 300 64) (mpeg-frames 300 128)) 0 2))))

(test what-is-no-frame-is-stepped-over
  (let ((junk (make-array 30000 :element-type '(unsigned-byte 8) :initial-element 65)))
    (is (= (seconds-of-frames 640)
           (first (mpeg-properties (mpeg-frames 40 32) (mpeg-frames 300 192) junk (mpeg-frames 300 128)))))
    (is (= (seconds-of-frames 340) (first (mpeg-properties (mpeg-frames 40 32) (mpeg-frames 300 192) junk)))
        "at the end"))
  (is (= (seconds-of-frames 340)
         (first (mpeg-properties (mpeg-frames 40 32) (mpeg-frames 300 192) (subseq (mpeg-frames 1 192) 0 300))))
      "half a frame"))

(test two-streams-of-other-sample-rates-in-a-row-last-as-long-as-both
  (is (= (+ (seconds-of-frames 340) (seconds-of-frames 500 48000))
         (first (mpeg-properties (mpeg-frames 40 32) (mpeg-frames 300 192) (mpeg-frames 500 192 :rate 48000))))))

(test an-mp3-of-one-bit-rate-isnt-read-whole
  (let ((bytes (mpeg-frames 8000 192)) (read 0))
    (is (equal (list (/ (* 8 (length bytes)) 192000) nil 192000) (mpeg-properties bytes)))
    (tagsmith::read-mpeg (tagsmith::make-source nil (length bytes)
                                                :range-reader (lambda (source offset length)
                                                                (declare (ignore source))
                                                                (incf read length)
                                                                (subseq bytes offset (+ offset length))))
                         0 (length bytes) (tagsmith::make-audio-file))
    (is (< 0 read (/ (length bytes) 20)))))
