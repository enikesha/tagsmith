(in-package #:tagsmith)

(defparameter *raf-constructor*
  (java:jconstructor "java.io.RandomAccessFile" "java.lang.String" "java.lang.String"))
(defparameter *raf-channel* (java:jmethod "java.io.RandomAccessFile" "getChannel"))
(defparameter *raf-close* (java:jmethod "java.io.RandomAccessFile" "close"))
(defparameter *channel-close* (java:jmethod "java.nio.channels.FileChannel" "close"))
(defparameter *channel-size* (java:jmethod "java.nio.channels.FileChannel" "size"))
(defparameter *channel-read*
  (java:jmethod "java.nio.channels.FileChannel" "read" "java.nio.ByteBuffer" "long"))
(defparameter *buffer-allocate* (java:jmethod "java.nio.ByteBuffer" "allocate" "int"))

(defun open-source (path)
  (let ((name (uiop:native-namestring (translate-logical-pathname (merge-pathnames path)))))
    (handler-case
        (let ((file (java:jnew *raf-constructor* name "r"))
              (source nil))
          (unwind-protect
               (let* ((channel (java:jcall *raf-channel* file))
                      (size (java:jcall *channel-size* channel)))
                 (setf source (make-source channel size)))
            (unless source (java:jcall *raf-close* file))))
      (java:java-exception (condition)
        (error 'simple-file-error :pathname path :format-control "Can't open ~A: ~A"
                                  :format-arguments (list path condition))))))

(defun close-source (source)
  (java:jcall *channel-close* (source-handle source)))

(defun read-source-range-into (source offset buffer length)
  (replace buffer (read-source-range source offset length) :end1 length)
  buffer)

(defun read-source-range (source offset length)
  (let* ((channel (source-handle source))
         (buffer (java:jstatic *buffer-allocate* nil length))
         (octets (make-array length :element-type '(unsigned-byte 8) :nio-buffer buffer)))
    (loop with filled = 0
          while (< filled length)
          do (let ((read (java:jcall *channel-read* channel buffer (+ offset filled))))
               (unless (plusp read) (malformed "read ~D of ~D octets at ~D" filled length offset))
               (incf filled read)))
    octets))

(defun copy-file-access (from to)
  "Nothing here: the file TO keeps the access that new files get."
  (declare (ignore from to)))
