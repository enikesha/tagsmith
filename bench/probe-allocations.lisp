(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../tagsmith.asd" *load-truename*)))
(asdf:load-system :tagsmith)

(defparameter *allocation-functions*
  '(tagsmith::read-audio-source tagsmith::plan-tag-update
    tagsmith::locate-ogg-comment tagsmith::edit-ogg-comment-packet
    tagsmith::read-vorbis-comment tagsmith::edit-vorbis-comment tagsmith::encode-utf-8
    tagsmith::ogg-packet-pages tagsmith::make-ogg-page
    tagsmith::write-update-segments tagsmith::stage-tag-update))

(defun call-with-allocation-profile (function)
  (let ((originals '())
        (metrics (make-hash-table))
        (checkpoints '())
        (collect (uiop:getenv "TAGSMITH_PROFILE_GC")))
    (unwind-protect
         (progn
           (dolist (name *allocation-functions*)
             (let ((original (symbol-function name))
                   (metric (vector 0 0 0)))
               (push (cons name original) originals)
               (setf (gethash name metrics) metric
                     (symbol-function name)
                     (lambda (&rest arguments)
                       (let ((start (sb-ext:get-bytes-consed))
                             (time (get-internal-real-time)))
                         (unwind-protect (apply original arguments)
                           (incf (aref metric 0))
                           (incf (aref metric 1) (- (sb-ext:get-bytes-consed) start))
                           (incf (aref metric 2) (- (get-internal-real-time) time))))))))
           (sb-ext:gc :full t)
           (let* ((tagsmith::*tag-update-checkpoint*
                    (lambda (stage candidate)
                      (declare (ignore candidate))
                      (unless (eq stage :copy)
                        (when collect (sb-ext:gc :full t))
                        (push (cons stage (sb-kernel:dynamic-usage)) checkpoints)))))
             (let ((start (sb-ext:get-bytes-consed))
                   (time (get-internal-real-time)))
               (funcall function)
               (values metrics checkpoints
                       (- (sb-ext:get-bytes-consed) start)
                       (/ (- (get-internal-real-time) time)
                          internal-time-units-per-second)))))
      (dolist (entry originals) (setf (symbol-function (car entry)) (cdr entry))))))

(defun profile-tag-update (path)
  (let* ((size (parse-integer (or (uiop:getenv "TAGSMITH_PROFILE_COMMENT_SIZE") "0")))
         (text (when (plusp size) (make-string size :initial-element #\x)))
         (before (tagsmith:read-audio-file path))
         (title (concatenate 'string (or (tagsmith:tag before "TITLE") "") " profile"))
         (patch (append (list (list "TITLE" title))
                        (when text (list (list "COMMENT" text)))))
         (max-edit (uiop:getenv "TAGSMITH_PROFILE_MAX_EDIT_BYTES"))
         (result nil)
         (changed nil))
    (uiop:with-temporary-file (:pathname copy :type (pathname-type path) :keep t)
      (unwind-protect
           (progn
             (uiop:copy-file path copy)
             (multiple-value-bind (metrics checkpoints allocated seconds)
                 (call-with-allocation-profile
                  (lambda ()
                    (multiple-value-setq (result changed) (tagsmith:update-tags copy patch))))
               (assert changed)
               (assert (equal title (tagsmith:tag result "TITLE")))
               (when text (assert (equal text (tagsmith:tag result "COMMENT"))))
               (dolist (entry (tagsmith:audio-file-tags before))
                 (unless (assoc (car entry) patch :test #'string=)
                   (assert (equal (cdr entry) (tagsmith:tag-values result (car entry))))))
               (let ((pictures (tagsmith:audio-file-pictures result))
                     (old (tagsmith:audio-file-pictures before)))
                 (assert (= (length old) (length pictures)))
                 (loop for a in old for b in pictures
                       do (assert (equalp (tagsmith:read-picture-data before a)
                                          (tagsmith:read-picture-data result b)))))
               (format t "~&PROFILE ~A comment=~D allocated=~D seconds=~,3F~%"
                       path size allocated seconds)
               (dolist (name *allocation-functions*)
                 (let ((metric (gethash name metrics)))
                   (format t "FUNCTION ~A calls=~D inclusive-bytes=~D seconds=~,3F~%"
                           name (aref metric 0) (aref metric 1)
                           (/ (aref metric 2) internal-time-units-per-second))))
               (dolist (entry (nreverse checkpoints))
                 (format t "CHECKPOINT ~A heap-bytes=~D collected=~S~%"
                         (car entry) (cdr entry) (not (null (uiop:getenv "TAGSMITH_PROFILE_GC")))))
               (when max-edit
                 (assert (<= (aref (gethash 'tagsmith::edit-vorbis-comment metrics) 1)
                             (parse-integer max-edit))))))
        (uiop:delete-file-if-exists copy)))))

(let ((paths (uiop:command-line-arguments)))
  (unless paths (error "Provide audio files to profile on disposable copies"))
  (dolist (path paths) (profile-tag-update (truename path))))
