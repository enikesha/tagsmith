(in-package #:tagsmith)

(defvar *tag-update-checkpoint* nil)

(defun update-checkpoint (stage candidate)
  (when *tag-update-checkpoint* (funcall *tag-update-checkpoint* stage candidate)))

(defun update-file-length (stream path)
  (or (file-length stream)
      (error 'simple-file-error :pathname path :format-control "No file length for ~A"
                                :format-arguments (list path))))

(defun update-source-observation (path length)
  (list (truename path) (file-write-date path) length))

(defun check-update-source (path expected)
  (let ((observed (handler-case
                      (with-open-file (in path :element-type '(unsigned-byte 8))
                        (update-source-observation path (update-file-length in path)))
                    (file-error () nil))))
    (unless (equal expected observed)
      (update-conflict "The source changed while preparing a tag update"))))

(defun write-update-segments (output source segments candidate)
  (let ((buffer (make-array (* 256 1024) :element-type '(unsigned-byte 8))))
    (dolist (segment segments)
      (update-checkpoint :copy candidate)
      (etypecase segment
        (octets (write-sequence segment output))
        (source-edit
         (write-sequence
          (funcall (source-edit-transform segment)
                   (read-octets source (source-edit-start segment)
                                (- (source-edit-end segment) (source-edit-start segment))))
          output))
        (source-range
         (loop with end = (source-range-end segment)
               for offset from (source-range-start segment) below end by (length buffer)
               for length = (min (length buffer) (- end offset))
               do (read-stream-range-into source offset buffer length)
                  (write-sequence buffer output :end length)))))))

(defun stage-tag-update (path source segments remember-candidate)
  (uiop:with-temporary-file (:stream out :pathname candidate :direction :output :keep t
                             :directory (uiop:pathname-directory-pathname path)
                             :prefix ".tagsmith-" :element-type '(unsigned-byte 8))
    (funcall remember-candidate candidate)
    (write-update-segments out source segments candidate)
    (update-checkpoint :close candidate)
    :close-stream
    (update-checkpoint :snapshot candidate)
    (with-audio-read-errors (*tag-update-path*)
      (with-source (source candidate)
        (read-audio-source source *tag-update-path*)))))

(defun call-with-update-source (path update)
  (let ((path (uiop:ensure-absolute-pathname
               (translate-logical-pathname (merge-pathnames path)) #'uiop:getcwd))
        (observation nil)
        (candidate nil)
        (publishing nil))
    (when (find +nul-character+ (namestring path))
      (error 'simple-file-error :pathname path :format-control "A path cannot contain a NUL"))
    (unwind-protect
         (let ((snapshot
                 (with-open-file (in path :element-type '(unsigned-byte 8))
                   (let ((length (update-file-length in path)))
                     (setf observation (update-source-observation path length))
                     (let ((source (make-source in length :range-reader #'read-stream-range)))
                       (funcall update source
                                (lambda (segments)
                                  (stage-tag-update path source segments
                                                    (lambda (temp) (setf candidate temp))))))))))
           (when candidate (update-checkpoint :rename candidate))
           (check-update-source path observation)
           (when candidate
             (setf publishing t)
             (handler-case
                 (progn
                   (update-checkpoint :publish candidate)
                   (uiop:rename-file-overwriting-target candidate path))
               (error (condition)
                 (error 'tag-update-publication-error :path *tag-update-path* :pathname *tag-update-path*
                        :candidate (ignore-errors (probe-file candidate))
                        :reason (format nil "Could not publish the staged replacement: ~A" condition)))))
           (values snapshot (not (null candidate))))
      (when (and candidate (not publishing))
        (uiop:delete-file-if-exists candidate)))))
