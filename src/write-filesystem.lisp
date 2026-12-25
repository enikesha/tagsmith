(in-package #:tagsmith)

(defvar *tag-update-checkpoint* nil)

(defun update-checkpoint (stage candidate)
  (when *tag-update-checkpoint* (funcall *tag-update-checkpoint* stage candidate)))

(defun update-source-observation (path length)
  (list (truename path) (file-write-date path) length))

(defun check-update-source (path expected)
  (let ((observed (handler-case
                      (with-source (source path)
                        (update-source-observation path (source-size source)))
                    (file-error () nil))))
    (unless (equal expected observed)
      (update-conflict "The source changed while preparing a tag update"))))

(defun write-update-segments (output source segments candidate &optional on-write)
  (let ((buffer (make-array (* 256 1024) :element-type '(unsigned-byte 8))))
    (flet ((emit (octets &optional (end (length octets)))
             (write-sequence octets output :end end)
             (when (and on-write (plusp end))
               (funcall on-write octets 0 end))))
      (dolist (segment segments)
        (update-checkpoint :copy candidate)
        (etypecase segment
          (octets (emit segment))
          (source-edit
           (emit (funcall (source-edit-transform segment)
                          (read-octets source (source-edit-start segment)
                                       (- (source-edit-end segment) (source-edit-start segment))))))
          (source-range
           (loop with end = (source-range-end segment)
                 for offset from (source-range-start segment) below end by (length buffer)
                 for length = (min (length buffer) (- end offset))
                 do (source-octets-into source offset buffer length)
                    (emit buffer length))))))))

(defun stage-tag-update (target source segments remember-candidate &optional on-write)
  (ensure-directories-exist target)
  (uiop:with-temporary-file (:stream out :pathname candidate :direction :output :keep t
                             :directory (uiop:pathname-directory-pathname target)
                             :prefix ".tagsmith-" :element-type '(unsigned-byte 8))
    (funcall remember-candidate candidate)
    (write-update-segments out source segments candidate on-write)
    (update-checkpoint :close candidate)
    :close-stream
    (update-checkpoint :snapshot candidate)
    (with-audio-read-errors (*tag-update-path*)
      (with-source (source candidate)
        (read-audio-source source *tag-update-path*)))))

(defun exact-target (target)
  "TARGET for RENAME-FILE, which gives a target without a type the type of the file it renames."
  (if (pathname-type target) target (make-pathname :type :unspecific :defaults target)))

(defun call-with-update-source (path update &key output (output-if-exists :error) on-write)
  (let* ((path (uiop:ensure-absolute-pathname
                (translate-logical-pathname (merge-pathnames path)) #'uiop:getcwd))
         (target (if output
                     (uiop:ensure-absolute-pathname
                      (translate-logical-pathname (merge-pathnames output)) #'uiop:getcwd)
                     path))
         (distinct-output-p (not (null output)))
         (observation nil)
         (candidate nil)
         (publishing nil))
    (when (or (find +nul-character+ (namestring path))
              (find +nul-character+ (namestring target)))
      (error 'simple-file-error :pathname (if (find +nul-character+ (namestring target)) target path)
             :format-control "A path cannot contain a NUL"))
    (unwind-protect
         (let ((snapshot
                 (with-source (source path)
                   (setf observation (update-source-observation path (source-size source)))
                   (funcall update source
                            (lambda (segments)
                              (stage-tag-update target source segments
                                                (lambda (temp) (setf candidate temp))
                                                on-write))))))
           (when candidate
             (unless distinct-output-p (copy-file-access path candidate))
             (update-checkpoint :rename candidate))
           (check-update-source path observation)
           (when candidate
             (when (and distinct-output-p (eq output-if-exists :error) (probe-file target))
               (update-conflict "The output path already exists"))
             (setf publishing t)
             (handler-case
                 (progn
                   (update-checkpoint :publish candidate)
                   (uiop:rename-file-overwriting-target candidate (exact-target target)))
               (error (condition)
                 (error 'tag-update-publication-error :path *tag-update-path* :pathname *tag-update-path*
                        :candidate (ignore-errors (probe-file candidate))
                        :reason (format nil "Could not publish the staged replacement: ~A" condition)))))
           (values snapshot (not (null candidate))))
      (when (and candidate (not publishing))
        (uiop:delete-file-if-exists candidate)))))
