(in-package #:tagsmith)

(sb-alien:define-alien-routine ("pread" %pread) sb-alien:long
  (fd sb-alien:int) (buffer sb-alien:system-area-pointer) (count sb-alien:unsigned-long)
  (offset sb-alien:long))

(sb-alien:define-alien-routine ("chown" %chown) sb-alien:int
  (name sb-alien:c-string) (uid sb-alien:unsigned-int) (gid sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("chmod" %chmod) sb-alien:int
  (name sb-alien:c-string) (mode sb-alien:unsigned-int))

(defun native-file-name (path)
  (sb-ext:native-namestring (translate-logical-pathname (merge-pathnames path)) :as-file t))

(defun copy-file-access (from to)
  "Gives the file TO the owner, group and permissions of FROM, as far as this process may."
  (multiple-value-bind (ok device inode mode links uid gid) (sb-unix:unix-stat (native-file-name from))
    (declare (ignore device inode links))
    (when ok
      (let ((name (native-file-name to)) (same #xffffffff))
        ;; Only root gives files away; a member of the group may still set that
        (unless (zerop (%chown name uid gid)) (%chown name same gid))
        (%chmod name (logand mode #o777))))))

(defun open-source (path)
  (let ((name (native-file-name path)))
    (multiple-value-bind (fd errno) (sb-unix:unix-open name sb-unix:o_rdonly 0)
      (unless fd
        (error 'simple-file-error :pathname path :format-control "Can't open ~A: ~A"
                                  :format-arguments (list name (sb-int:strerror errno))))
      (multiple-value-bind (ok device inode mode links uid gid rdev size) (sb-unix:unix-fstat fd)
        (declare (ignore device inode links uid gid rdev))
        (unless (and ok (= (logand mode sb-unix:s-ifmt) sb-unix:s-ifreg))
          (sb-unix:unix-close fd)
          (error 'simple-file-error :pathname path :format-control "~A isn't a regular file"
                                    :format-arguments (list name)))
        (make-source fd size)))))

(defun close-source (source)
  (sb-unix:unix-close (source-handle source)))

(defun read-source-range-into (source offset buffer length)
  (declare (type source source) (type index offset length) (type octets buffer)
           (optimize speed (safety 1)))
  (let ((fd (source-handle source))
        (filled 0))
    (declare (type fixnum fd) (type index filled))
    (loop while (< filled length)
          do (let ((read (sb-sys:with-pinned-objects (buffer)
                           (%pread fd (sb-sys:sap+ (sb-sys:vector-sap buffer) filled)
                                   (- length filled) (+ offset filled)))))
               (cond ((plusp read) (incf filled read))
                     ((and (minusp read) (= (sb-alien:get-errno) sb-unix:eintr)))
                     (t (malformed "read ~D of ~D octets at ~D" filled length offset)))))
    buffer))

(defun read-source-range (source offset length)
  (read-source-range-into source offset (make-array length :element-type '(unsigned-byte 8)) length))
