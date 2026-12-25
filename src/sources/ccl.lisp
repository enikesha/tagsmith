(in-package #:tagsmith)

(defun open-source (path)
  (let* ((name (ccl:native-translated-namestring (merge-pathnames path)))
         (fd (ccl::fd-open name (logior #$O_RDONLY #$O_NONBLOCK))))
    (when (minusp fd)
      (error 'simple-file-error :pathname path :format-control "Can't open ~A: errno ~D"
                                :format-arguments (list path (- fd))))
    (let ((source nil))
      (unwind-protect
           (ccl:rlet ((stat :stat))
             (unless (and (zerop (ccl:external-call "fstat" :int fd :address stat :int))
                          (= #$S_IFREG (logand #$S_IFMT (ccl:pref stat :stat.st_mode))))
               (error 'simple-file-error :pathname path :format-control "~A isn't a regular file"
                                         :format-arguments (list path)))
             (setf source (make-source fd (ccl:pref stat :stat.st_size))))
        (unless source (ccl::fd-close fd))))))

(defun close-source (source)
  (ccl::fd-close (source-handle source)))

(defun read-source-range-into (source offset octets length)
  (when (plusp length)
    (let* ((fd (source-handle source))
           (capacity (min length (* 256 1024)))
           (buffer (ccl::malloc capacity)))
      (when (ccl:%null-ptr-p buffer)
        (malformed "could not allocate a read buffer"))
      (unwind-protect
           (loop with filled = 0
                 while (< filled length)
                 do (let ((read (ccl:external-call "pread" :int fd :address buffer
                                                   :unsigned-doubleword (min capacity (- length filled))
                                                   :signed-doubleword (+ offset filled)
                                                   :signed-doubleword)))
                      (cond ((plusp read)
                             (ccl::%copy-ptr-to-ivector buffer 0 octets filled read)
                             (incf filled read))
                            ((and (minusp read) (= (ccl:get-errno) #$EINTR)))
                            (t (malformed "read ~D of ~D octets at ~D" filled length offset)))))
        (ccl::free buffer))))
  octets)

(defun read-source-range (source offset length)
  (read-source-range-into source offset (make-array length :element-type '(unsigned-byte 8)) length))

(defun copy-file-access (from to)
  "Nothing here: the file TO keeps the access that new files get."
  (declare (ignore from to)))
