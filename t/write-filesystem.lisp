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
