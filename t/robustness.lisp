;;; Damaged files: every fixture cut short and with octets overwritten. Reading one answers a file or NIL,
;;; or signals MALFORMED-FILE; nothing else, and never slowly.
(in-package #:tagsmith/tests)
(in-suite tagsmith)

(defun read-damaged (octets)
  "What reading OCTETS as a file does: :FILE, :NIL, :MALFORMED, or the other condition it signalled."
  (with-temporary-file (path octets)
    (handler-case (if (read-audio-file path) :file :nil)
      (tagsmith:malformed-file () :malformed)
      (error (e) e))))

(defun damage-results (original)
  "What reading each damaged copy of ORIGINAL does: cut at sixty-four places, and with a run of octets
overwritten at as many, by a fixed random state so that a failure repeats."
  (let ((seed 42)
        (size (length original)))
    (flet ((next (limit)
             (setf seed (ldb (byte 32 0) (+ (* seed 1664525) 1013904223)))
             (ash (* seed limit) -32)))
      (append
       (loop for i from 1 below 64
             for cut = (floor (* i size) 64)
             collect (cons (format nil "cut at ~D" cut) (read-damaged (subseq original 0 cut))))
       (loop repeat 64
             collect (let* ((copy (copy-seq original))
                            (at (next size))
                            (length (min (- size at) (1+ (next 64)))))
                       (loop for i from at below (+ at length) do (setf (aref copy i) (next 256)))
                       (cons (format nil "~D octets overwritten at ~D" length at) (read-damaged copy))))))))

(test damaged-files
  (dolist (fixture +fixtures+)
    (let* ((name (first fixture))
           (start (get-internal-real-time))
           (results (damage-results (file-octets (fixture name))))
           (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
      (loop for (damage . result) in results
            do (is (member result '(:file :nil :malformed)) "~A, ~A: ~A" name damage result))
      (is (< seconds 5) "~A: ~,1F s for ~D damaged copies" name seconds (length results)))))
