(require :asdf)
(when (uiop:getenv "TAGSMITH_PORTABLE_IO") (pushnew :tagsmith-portable-io *features*))
(asdf:load-asd (truename (merge-pathnames "../tagsmith.asd" *load-truename*)))
(asdf:load-system :tagsmith)
(load (merge-pathnames "jsonl.lisp" *load-truename*))

(defun acceptance-snapshot (file)
  (list "container" (string-downcase (tagsmith:audio-file-container file))
        "codec" (string-downcase (tagsmith:audio-file-codec file))
        "duration" (let ((duration (tagsmith:audio-file-duration file)))
                     (and duration (float duration 1d0)))
        "sample_rate" (tagsmith:audio-file-sample-rate file)
        "channels" (tagsmith:audio-file-channels file)
        "pictures" (length (tagsmith:audio-file-pictures file))
        "tags" (loop for (key . values) in (tagsmith:audio-file-tags file)
                     append (list key values))))

(defparameter *test-cover-png*
  (make-array 69 :element-type '(unsigned-byte 8)
              :initial-contents
              '(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A #x00 #x00 #x00 #x0D
                #x49 #x48 #x44 #x52 #x00 #x00 #x00 #x01 #x00 #x00 #x00 #x01
                #x08 #x02 #x00 #x00 #x00 #x90 #x77 #x53 #xDE #x00 #x00 #x00
                #x0C #x49 #x44 #x41 #x54 #x08 #xD7 #x63 #xF8 #xCF #xC0 #x00
                #x00 #x03 #x01 #x01 #x00 #x18 #xDD #x8D #xB0 #x00 #x00 #x00
                #x00 #x49 #x45 #x4E #x44 #xAE #x42 #x60 #x82)))

(let ((*read-eval* nil))
  (loop for job = (read *standard-input* nil :eof)
        until (eq job :eof)
        do (destructuring-bind (path patch &optional picture-mode) job
             (handler-case
                 (let* ((before (tagsmith:read-audio-file path))
                        (pictures (mapcar (lambda (picture) (tagsmith:read-picture-data before picture))
                                          (tagsmith:audio-file-pictures before)))
                        (candidate-size nil)
                        (tagsmith::*tag-update-checkpoint*
                          (lambda (stage candidate)
                            (when (eq stage :rename)
                              (with-open-file (in candidate :element-type '(unsigned-byte 8))
                                (setf candidate-size (file-length in))))))
                        (start (get-internal-real-time))
                        (allocated (sb-ext:get-bytes-consed)))
                   (multiple-value-bind (file changed)
                       (cond
                         ((equal picture-mode "add-png")
                          (let ((pic (tagsmith:make-picture :data *test-cover-png* :type 3 :description "")))
                            (tagsmith:update-tags path patch :pictures (list pic))))
                         ((equal picture-mode "clear")
                          (tagsmith:update-tags path patch :pictures nil))
                         (t
                          (tagsmith:update-tags path patch)))
                     (let ((seconds (/ (- (get-internal-real-time) start)
                                       internal-time-units-per-second))
                           (bytes (- (sb-ext:get-bytes-consed) allocated)))
                       (assert (equal path (tagsmith:audio-file-path file)))
                       (let ((after (tagsmith:audio-file-pictures file)))
                         (cond
                           ((equal picture-mode "add-png")
                            (assert (= 1 (length after)))
                            (assert (equalp *test-cover-png* (tagsmith:read-picture-data file (first after)))))
                           ((equal picture-mode "clear")
                            (assert (null after)))
                           (t
                            (assert (= (length pictures) (length after)))
                            (loop for old in pictures for new in after
                                  do (assert (equalp old (tagsmith:read-picture-data file new)))))))
                       (let ((reread (tagsmith:read-audio-file path)))
                         (dolist (entry (tagsmith:audio-file-tags file))
                           (assert (equal (cdr entry) (tagsmith:tag-values reread (car entry)))))
                         (assert (= (length (tagsmith:audio-file-tags file))
                                    (length (tagsmith:audio-file-tags reread)))))
                       (tagsmith-bench:write-result
                        path t 0
                        (list "before" (acceptance-snapshot before)
                              "after" (acceptance-snapshot file)
                              "changed" changed "seconds" seconds "allocated" bytes
                              "candidate_bytes" candidate-size "pictures_preserved" t)
                        *standard-output*))))
               (error (condition)
                 (tagsmith-bench:write-result
                  path nil 0
                  (list "error" (princ-to-string condition)
                        "error_type" (string-downcase (symbol-name (type-of condition)))
                        "error_key" (when (typep condition 'tagsmith:tag-update-error)
                                      (tagsmith:tag-update-error-key condition)))
                  *standard-output*)))
             (finish-output))))
