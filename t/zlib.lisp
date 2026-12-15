(in-package #:tagsmith/tests)
(in-suite tagsmith)

(test zlib-stored-encoding-boundaries
  (dolist (length '(0 1 255 65534 65535 65536 131070 131071))
    (let ((bytes (make-array length :element-type '(unsigned-byte 8))))
      (dotimes (index length) (setf (aref bytes index) (mod index 251)))
      (let ((encoded (tagsmith::deflate-zlib bytes)))
        (is (= (+ length 6 (* 5 (max 1 (ceiling length 65535)))) (length encoded)))
        (is (equalp bytes (tagsmith::inflate-zlib encoded length)))))))

(test zlib-block-types-and-invalid-streams
  (let* ((text (apply #'concatenate 'string (make-list 1000 :initial-element "abracadabra")))
         (expected (map '(simple-array (unsigned-byte 8) (*)) #'char-code text))
         (dynamic (octets 120 218 237 198 33 1 0 32 16 0 177 172 7 159 128 254 2 98 32 166 182 214 105 55 61 82
                          85 85 85 85 85 85 85 85 85 85 85 85 85 85 85 85 85 85 85 85 253 181 23 182 72 233 17))
         (fixed (octets 120 1 75 76 42 74 76 78 76 73 4 82 137 163 204 81 230 40 115 148 57 202 28 101 142
                        50 71 153 163 204 81 230 40 115 148 57 202 28 101 142 50 71 153 163 204 81 230 40 115 148
                        57 202 28 101 142 50 71 153 163 204 81 230 40 115 148 57 202 28 101 142 50 71 153 163 204
                        81 230 40 115 148 57 202 28 101 142 50 71 153 163 204 81 230 96 101 2 0 182 72 233 17))
         (stored (octets 120 1 1 5 0 250 255 104 101 108 108 111 6 44 2 21)))
    (dolist (bytes (list dynamic fixed))
      (is (equalp expected (tagsmith::inflate-zlib bytes (length expected))))
      (signals tagsmith:malformed-file (tagsmith::inflate-zlib bytes (1- (length expected))))
      (signals tagsmith:malformed-file (tagsmith::inflate-zlib bytes #xffffffff))
      (signals tagsmith:malformed-file (tagsmith::inflate-zlib (octets bytes 0) (length expected)))
      (dotimes (end (length bytes))
        (signals tagsmith:malformed-file (tagsmith::inflate-zlib (subseq bytes 0 end) (length expected))))
      (let ((bad (copy-seq bytes)))
        (setf (aref bad (1- (length bad))) (logxor 1 (aref bad (1- (length bad)))))
        (signals tagsmith:malformed-file (tagsmith::inflate-zlib bad (length expected)))))
    (is (equalp (octets "hello") (tagsmith::inflate-zlib stored 5)))
    (is (equalp (octets) (tagsmith::inflate-zlib (octets 120 156 3 0 0 0 0 1) 0)))
    (dolist (bad (list (octets 0 0 3 0 0 0 0 1)
                      (octets 120 32 3 0 0 0 0 1)
                      (octets 120 156 7 0 0 0 0 1)
                      (octets 120 1 1 5 0 249 255 104 101 108 108 111 6 44 2 21)))
      (signals tagsmith:malformed-file (tagsmith::inflate-zlib bad 5)))))
