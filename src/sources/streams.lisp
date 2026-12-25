(in-package #:tagsmith)

(defun open-source (path)
  (let ((stream (open path :direction :input :element-type '(unsigned-byte 8)))
        (source nil))
    (unwind-protect
         (let ((size (file-length stream)))
           (unless size
             (error 'simple-file-error :pathname path :format-control "~A has no file length"
                                       :format-arguments (list path)))
           (setf source (make-source stream size)))
      (unless source (close stream)))))

(defun close-source (source)
  (close (source-handle source)))

(defun read-source-range-into (source offset buffer length)
  (read-stream-range-into source offset buffer length))

(defun read-source-range (source offset length)
  (read-stream-range source offset length))

(defun copy-file-access (from to)
  "Nothing here: the file TO keeps the access that new files get."
  (declare (ignore from to)))
