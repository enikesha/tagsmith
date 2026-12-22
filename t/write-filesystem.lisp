(in-package #:tagsmith/tests)
(in-suite tagsmith)

(test flac-write-prepublication-failures
  (let ((bytes (file-octets (fixture "flac-16-44.flac"))))
    (dolist (stage '(:copy :close :snapshot :rename))
      (with-write-copy (path bytes)
        (let ((candidate nil)
              (remaining (if (eq stage :copy) 2 1))
              (tagsmith::*tag-update-checkpoint* nil))
          (setf tagsmith::*tag-update-checkpoint*
                (lambda (s temp)
                  (setf candidate temp)
                  (when (and (eq stage s) (zerop (decf remaining)))
                    (error 'file-error :pathname path))))
          (signals file-error (tagsmith:update-tags path '(("TITLE" "No"))))
          (is (equalp bytes (file-octets path)))
          (is (and candidate (not (probe-file candidate)))))))))

(test flac-write-relative-path
  (with-write-copy (path (file-octets (fixture "flac-16-44.flac")))
    (let ((*default-pathname-defaults* (uiop:pathname-directory-pathname path))
          (name (file-namestring path)))
      (multiple-value-bind (file changed) (tagsmith:update-tags name '(("TITLE" "Relative")))
        (is (eq t changed))
        (is (equal name (tagsmith:audio-file-path file)))
        (is (equal "Relative" (tag (read-audio-file path) "TITLE")))))))

(test flac-write-stale-source
  (let ((bytes (file-octets (fixture "flac-16-44.flac"))))
    (with-write-copy (path bytes)
      (let ((candidate nil)
            (tagsmith::*tag-update-checkpoint* nil))
        (setf tagsmith::*tag-update-checkpoint*
              (lambda (stage temp)
                (setf candidate temp)
                (when (eq stage :rename)
                  (with-open-file (out path :direction :output :if-exists :append
                                            :element-type '(unsigned-byte 8))
                    (write-byte 42 out)))))
        (signals tagsmith:tag-update-conflict (tagsmith:update-tags path '(("TITLE" "No"))))
        (is (equalp (octets bytes 42) (file-octets path)))
        (is (and candidate (not (probe-file candidate))))))))

(test flac-write-publication-failure
  (let ((bytes (file-octets (fixture "flac-16-44.flac"))))
    (with-write-copy (path bytes)
      (let ((candidate nil)
            (tagsmith::*tag-update-checkpoint*
              (lambda (stage temp)
                (when (eq stage :publish) (error 'file-error :pathname temp)))))
        (unwind-protect
             (progn
               (handler-case
                   (progn (tagsmith:update-tags path '(("TITLE" "Retained")))
                          (fail "Expected publication failure"))
                 (tagsmith:tag-update-publication-error (condition)
                   (setf candidate (tagsmith:tag-update-publication-candidate condition))))
               (is (and candidate (equal "Retained" (tag (read-audio-file candidate) "TITLE"))))
               (is (equalp bytes (file-octets path))))
          (when candidate (delete-file candidate)))))))

(test flac-write-to-distinct-output-and-on-write-stream
  (let ((bytes (file-octets (fixture "flac-16-44.flac"))))
    (with-write-copy (src bytes)
      (let* ((dst (merge-pathnames "sub/out.flac" (uiop:pathname-directory-pathname src)))
             (chunks nil))
        (unwind-protect
             (progn
               (multiple-value-bind (file changed)
                   (tagsmith:update-tags src '(("TITLE" "Streamed Out"))
                                         :output dst
                                         :on-write (lambda (buf start end)
                                                     (push (subseq buf start end) chunks)))
                 (is (eq t changed))
                 (is (equal dst (tagsmith:audio-file-path file)))
                 (is (equal "Streamed Out" (tag file "TITLE")))
                 ;; Source file remains completely untouched
                 (is (equalp bytes (file-octets src)))
                 ;; Output file matches streamed bytes identically
                 (let ((streamed (apply #'concatenate '(vector (unsigned-byte 8)) (nreverse chunks)))
                       (written (file-octets dst)))
                   (is (equalp streamed written)))
                 ;; Refuses to overwrite existing output by default (:output-if-exists :error)
                 (signals tagsmith:tag-update-conflict
                   (tagsmith:update-tags src '(("TITLE" "Other")) :output dst))))
          (ignore-errors (uiop:delete-file-if-exists dst))
          (ignore-errors (uiop:delete-empty-directory (uiop:pathname-directory-pathname dst))))))))
