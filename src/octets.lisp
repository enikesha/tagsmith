;;; Octet vectors: the integers and text that file formats store in them. Every reader takes the vector
;;; and an offset; the vector's bounds are checked, so a short read can't run past it.
(in-package #:tagsmith)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype index ()
  (if (typep #x100000000 'fixnum) `(integer 0 ,most-positive-fixnum) '(integer 0 *)))

(defconstant +nul-character+ (code-char 0))
(defconstant +replacement-character+ (or (code-char #xfffd) #\?))

(defmacro define-integer-reader (name bytes endian)
  "Defines (NAME octets offset), the unsigned integer of BYTES octets at OFFSET, in ENDIAN order."
  `(progn
     (declaim (inline ,name))
     (defun ,name (octets offset)
       (declare (type octets octets) (type index offset)
                (optimize speed (safety 1)))
       (logior ,@(loop for i below bytes
                       for shift = (* 8 (if (eq endian :big) (- bytes i 1) i))
                       collect `(ash (aref octets (+ offset ,i)) ,shift))))))

(define-integer-reader u16be 2 :big)
(define-integer-reader u24be 3 :big)
(define-integer-reader u32be 4 :big)
(define-integer-reader u64be 8 :big)
(define-integer-reader u16le 2 :little)
(define-integer-reader u24le 3 :little)
(define-integer-reader u32le 4 :little)
(define-integer-reader u64le 8 :little)

(declaim (inline s32be s64be))
(defun s32be (octets offset)
  (let ((u (u32be octets offset)))
    (if (logbitp 31 u) (- u #x100000000) u)))

(defun s64be (octets offset)
  (let ((u (u64be octets offset)))
    (if (logbitp 63 u) (- u #x10000000000000000) u)))

(defun store-u16be (octets offset value)
  (setf (aref octets offset) (ldb (byte 8 8) value)
        (aref octets (1+ offset)) (ldb (byte 8 0) value))
  octets)

(defun store-u16le (octets offset value)
  (setf (aref octets offset) (ldb (byte 8 0) value)
        (aref octets (1+ offset)) (ldb (byte 8 8) value))
  octets)

(defun store-u24be (octets offset value)
  (dotimes (i 3 octets)
    (setf (aref octets (+ offset i)) (ldb (byte 8 (* 8 (- 2 i))) value))))

(defun store-u32le (octets offset value)
  (dotimes (i 4 octets)
    (setf (aref octets (+ offset i)) (ldb (byte 8 (* 8 i)) value))))

(defun store-u32be (octets offset value)
  (dotimes (i 4 octets)
    (setf (aref octets (+ offset i)) (ldb (byte 8 (* 8 (- 3 i))) value))))

(defun store-u64le (octets offset value)
  (dotimes (i 8 octets)
    (setf (aref octets (+ offset i)) (ldb (byte 8 (* 8 i)) value))))

(defun store-u64be (octets offset value)
  (dotimes (i 8 octets)
    (setf (aref octets (+ offset i)) (ldb (byte 8 (* 8 (- 7 i))) value))))

(defun store-s64be (octets offset value)
  (store-u64be octets offset (if (minusp value) (+ value #x10000000000000000) value)))

(defun ieee754-float32 (bits)
  "Portably decode a 32-bit IEEE-754 big-endian float bit pattern into a double-float, or NIL for NaN/Inf."
  (let* ((sign (if (logbitp 31 bits) -1.0d0 1.0d0))
         (exp (ldb (byte 8 23) bits))
         (frac (ldb (byte 23 0) bits)))
    (cond ((= exp #xff) nil)
          ((zerop exp)
           (if (zerop frac)
               0.0d0
               (* sign (scale-float (coerce frac 'double-float) -149))))
          (t
           (* sign (scale-float (coerce (logior #x800000 frac) 'double-float) (- exp 150)))))))

(defun ieee754-float64 (bits)
  "Portably decode a 64-bit IEEE-754 big-endian float bit pattern into a double-float, or NIL for NaN/Inf."
  (let* ((sign (if (logbitp 63 bits) -1.0d0 1.0d0))
         (exp (ldb (byte 11 52) bits))
         (frac (ldb (byte 52 0) bits)))
    (cond ((= exp #x7ff) nil)
          ((zerop exp)
           (if (zerop frac)
               0.0d0
               (* sign (scale-float (coerce frac 'double-float) -1074))))
          (t
           (* sign (scale-float (coerce (logior #x10000000000000 frac) 'double-float) (- exp 1075)))))))

(defun store-synchsafe (octets offset value &optional (width 4))
  (dotimes (i width octets)
    (setf (aref octets (+ offset i)) (ldb (byte 7 (* 7 (- width i 1))) value))))

(defun encode-utf-16le (text)
  (let ((units '()))
    (loop with offset = 0
          while (< offset (length text))
          do (multiple-value-bind (code next) (string-scalar text offset)
               (unless code (malformed "Invalid Unicode scalar"))
               (setf offset next)
               (if (< code #x10000)
                   (push code units)
                   (let ((value (- code #x10000)))
                     (push (+ #xd800 (ash value -10)) units)
                     (push (+ #xdc00 (logand value #x3ff)) units)))))
    (let ((out (make-array (+ 2 (* 2 (length units))) :element-type '(unsigned-byte 8))))
      (setf (aref out 0) #xff (aref out 1) #xfe)
      (loop for unit in (nreverse units) for at from 2 by 2
            do (setf (aref out at) (ldb (byte 8 0) unit)
                     (aref out (1+ at)) (ldb (byte 8 8) unit)))
      out)))

(defparameter +crc32-ieee-table+
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (i 256 table)
      (let ((c i))
        (dotimes (j 8)
          (setf c (logxor (ash c -1) (if (oddp c) #xedb88320 0))))
        (setf (aref table i) c))))
  "Precomputed IEEE 802.3 CRC-32 lookup table (polynomial 0xEDB88320).")

(defun crc32-ieee-update (crc octets &optional (start 0) (end (length octets)))
  "Update running inverted IEEE CRC-32 state CRC with OCTETS[START..END)."
  (declare (type (unsigned-byte 32) crc) (type octets octets) (type index start end)
           (optimize speed (safety 1)))
  (let ((table +crc32-ieee-table+))
    (declare (type (simple-array (unsigned-byte 32) (256)) table))
    (loop for index of-type index from start below end
          do (setf crc (logxor (ash crc -8)
                               (aref table (logand (logxor crc (aref octets index)) #xff)))))
    crc))

(defun crc32-ieee (octets &optional (start 0) (end (length octets)))
  (logxor (crc32-ieee-update #xffffffff octets start end) #xffffffff))

(declaim (inline u8))
(defun u8 (octets offset)
  (declare (type octets octets) (type index offset) (optimize speed (safety 1)))
  (aref octets offset))

(declaim (inline synchsafe-u32))
(defun synchsafe-u32 (octets offset)
  "ID3v2's 28-bit integer: four octets of seven bits each, high bit clear."
  (declare (type octets octets) (type index offset) (optimize speed (safety 1)))
  (logior (ash (logand (aref octets offset) #x7f) 21)
          (ash (logand (aref octets (+ offset 1)) #x7f) 14)
          (ash (logand (aref octets (+ offset 2)) #x7f) 7)
          (logand (aref octets (+ offset 3)) #x7f)))

(defun octets-equal-p (octets offset magic)
  "Whether OCTETS hold the ASCII string MAGIC at OFFSET; NIL when they are too short to."
  (declare (type octets octets) (type index offset) (type simple-string magic)
           (optimize speed (safety 1)))
  (and (<= (+ offset (length magic)) (length octets))
       (loop for i of-type index below (length magic)
             always (= (aref octets (+ offset i)) (char-code (schar magic i))))))

(defun search-octets (magic octets &key (start 0) (end (length octets)))
  "Where the ASCII string MAGIC first occurs in OCTETS between START and END, or NIL."
  (declare (type octets octets) (type index start end) (type simple-string magic)
           (optimize speed (safety 1)))
  (let ((first (char-code (schar magic 0)))
        (last (- end (length magic))))
    (loop for i of-type fixnum from start to last
          when (and (= (aref octets i) first) (octets-equal-p octets i magic))
            return i)))

;;; Text

(deftype text-encoding () '(member :latin-1 :utf-8 :utf-16 :utf-16be :utf-16le))

(defun latin-1-text (octets start end)
  "OCTETS from START to END, one character each: Latin-1 text, and the ASCII of four-character codes."
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (let ((string (make-string (- end start))))
    (loop for i of-type index from start below end
          for j of-type index from 0
          do (setf (schar string j) (code-char (aref octets i))))
    string))

(defun utf-8-scalar (octets start end)
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (let* ((lead (aref octets start))
         (next (1+ start))
         (width (cond ((< lead #x80) (return-from utf-8-scalar (values lead next)))
                      ((<= #xc2 lead #xdf) 2)
                      ((<= #xe0 lead #xef) 3)
                      ((<= #xf0 lead #xf4) 4)
                      (t (return-from utf-8-scalar (values nil next)))))
         (code (ldb (byte (- 7 width) 0) lead)))
    (declare (type (unsigned-byte 24) code))
    (loop for i of-type index from next below (+ start width)
          do (when (>= i end) (return-from utf-8-scalar (values nil i)))
             (let ((octet (aref octets i)))
               (unless (and (<= #x80 octet #xbf)
                            (or (/= i next)
                                (case lead
                                  (#xe0 (>= octet #xa0))
                                  (#xed (< octet #xa0))
                                  (#xf0 (>= octet #x90))
                                  (#xf4 (< octet #x90))
                                  (otherwise t))))
                 (return-from utf-8-scalar (values nil i)))
               (setf code (logior (ash code 6) (logand octet #x3f)))))
    (values code (+ start width))))

(defun string-scalar (text offset)
  (let* ((code (char-code (char text offset)))
         (next (1+ offset)))
    (cond ((not (<= #xd800 code #xdfff))
           (values (and (<= code #x10ffff) code) next))
          ((and (= char-code-limit #x10000) (< code #xdc00) (< next (length text)))
           (let ((low (char-code (char text next))))
             (if (<= #xdc00 low #xdfff)
                 (values (+ #x10000 (ash (- code #xd800) 10) (- low #xdc00)) (1+ next))
                 (values nil next))))
          (t (values nil next)))))

(defun utf-8-scalar-width (code)
  (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))

(defun encode-utf-8 (text &key (limit (1- (min array-total-size-limit array-dimension-limit))))
  "Encode TEXT as UTF-8, or return NIL and a reason if it cannot be encoded within LIMIT bytes."
  (declare (type string text) (type index limit) (optimize speed (safety 1)))
  (let* ((text (if (simple-string-p text) text (copy-seq text)))
         (text-len (length text))
         (size (loop with offset of-type index = 0
                     with size of-type index = 0
                     while (< offset text-len)
                     do (let ((ch (char-code (schar text offset))))
                          (if (< ch #x80)
                              (progn
                                (incf offset)
                                (when (> (incf size) limit)
                                  (return-from encode-utf-8 (values nil :over-limit))))
                              (multiple-value-bind (code next) (string-scalar text offset)
                                (unless code (return-from encode-utf-8 (values nil :invalid-text)))
                                (setf offset next)
                                (when (> (incf size (the fixnum (utf-8-scalar-width code))) limit)
                                  (return-from encode-utf-8 (values nil :over-limit))))))
                     finally (return size)))
         (result (make-array size :element-type '(unsigned-byte 8))))
    (declare (type simple-string text) (type index text-len size) (type octets result))
    (loop with out of-type index = 0
          with offset of-type index = 0
          while (< offset text-len)
          do (let ((ch (char-code (schar text offset))))
               (if (< ch #x80)
                   (progn
                     (setf (aref result out) ch)
                     (incf out)
                     (incf offset))
                   (multiple-value-bind (code next) (string-scalar text offset)
                     (let ((width (utf-8-scalar-width code)))
                       (declare (type (integer 1 4) width) (type (unsigned-byte 24) code))
                       (setf (aref result out)
                             (logior (case width (2 #xc0) (3 #xe0) (4 #xf0))
                                     (ash code (* -6 (1- width)))))
                       (loop for i of-type (integer 1 4) from 1 below width
                             do (setf (aref result (+ out i))
                                      (logior #x80 (ldb (byte 6 (* 6 (- width i 1))) code))))
                       (incf out width)
                       (setf offset next))))))
    result))

(defun unicode-noncharacter-p (code)
  (or (<= #xfdd0 code #xfdef) (= (logand code #xfffe) #xfffe)))

(defun utf-16-scalar (octets start end encoding)
  (let* ((unit (if (eq encoding :utf-16be) (u16be octets start) (u16le octets start)))
         (next (+ start 2)))
    (cond ((not (<= #xd800 unit #xdfff))
           (values (unless (unicode-noncharacter-p unit) unit) next))
          ((and (< unit #xdc00) (< next end))
           (let ((low (if (eq encoding :utf-16be) (u16be octets next) (u16le octets next))))
             (if (<= #xdc00 low #xdfff)
                 (let ((code (+ #x10000 (ash (- unit #xd800) 10) (- low #xdc00))))
                   (values (unless (unicode-noncharacter-p code) code) (+ next 2)))
                 (values nil next))))
          (t (values nil next)))))

(defun store-unicode-scalar (output offset code)
  (if (and code (= char-code-limit #x10000) (>= code #x10000))
      (let ((pair (- code #x10000)))
        (setf (schar output offset) (code-char (+ #xd800 (ash pair -10)))
              (schar output (1+ offset)) (code-char (+ #xdc00 (logand pair #x3ff))))
        (+ offset 2))
      (progn
        (setf (schar output offset)
              (or (and code (< code char-code-limit) (code-char code)) +replacement-character+))
        (1+ offset))))

(defun decode-unicode (octets start end encoding)
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (let* ((utf-8 (eq encoding :utf-8))
         (size (if utf-8 (- end start) (ash (- end start) -1)))
         (text (make-string size))
         (offset 0))
    (declare (type index size offset) (type simple-string text))
    (if utf-8
        (loop while (< start end)
              do (let ((byte (aref octets start)))
                   (if (< byte #x80)
                       (progn
                         (setf (schar text offset) (code-char byte))
                         (incf start)
                         (incf offset))
                       (multiple-value-bind (code next) (utf-8-scalar octets start end)
                         (setf start next offset (store-unicode-scalar text offset code))))))
        (loop while (< start end)
              do (multiple-value-bind (code next) (utf-16-scalar octets start end encoding)
                   (setf start next offset (store-unicode-scalar text offset code)))))
    (if (= offset size) text (subseq text 0 offset))))

(defun concatenate-octets (parts)
  (let ((output (make-array (loop for part in parts sum (length part))
                            :element-type '(unsigned-byte 8)))
        (offset 0))
    (dolist (part parts output)
      (replace output part :start1 offset)
      (incf offset (length part)))))

(defparameter +base64-decode-table+
  (let ((table (make-array 256 :element-type '(signed-byte 8) :initial-element -3)))
    (loop for i from 65 to 90 do (setf (aref table i) (- i 65)))
    (loop for i from 97 to 122 do (setf (aref table i) (+ 26 (- i 97))))
    (loop for i from 48 to 57 do (setf (aref table i) (+ 52 (- i 48))))
    (setf (aref table 43) 62
          (aref table 47) 63
          (aref table 61) -2)
    (dolist (ws '(9 10 13 32))
      (setf (aref table ws) -1))
    table)
  "Base64 lookup table: 0..63 digit value, -1 whitespace, -2 '=', -3 invalid.")

(defun decode-base64 (octets start end)
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (let* ((table +base64-decode-table+)
         (in-len (max 0 (- end start)))
         (out-cap (- in-len (ash (+ in-len 3) -2)))
         (output (make-array out-cap :element-type '(unsigned-byte 8)))
         (accumulator 0) (bits 0) (digits 0) (padding 0) (at 0))
    (declare (type (simple-array (signed-byte 8) (256)) table)
             (type index in-len out-cap digits padding at)
             (type octets output)
             (type (unsigned-byte 16) accumulator)
             (type (integer 0 16) bits))
    (loop for i of-type index from start below end
          for val of-type (signed-byte 8) = (aref table (aref octets i))
          do (cond ((>= val 0)
                    (when (plusp padding) (return-from decode-base64 nil))
                    (incf digits)
                    (setf accumulator (logior (ash accumulator 6) val))
                    (incf bits 6)
                    (when (>= bits 8)
                      (decf bits 8)
                      (setf (aref output at) (ldb (byte 8 bits) accumulator))
                      (incf at)
                      (setf accumulator (ldb (byte bits 0) accumulator))))
                   ((= val -1))
                   ((= val -2)
                    (when (> (incf padding) 2) (return-from decode-base64 nil)))
                   (t (return-from decode-base64 nil))))
    (when (and (zerop accumulator) (/= (logand digits 3) 1)
               (or (zerop padding) (= (logand digits 3) (- 4 padding))))
      (if (= at (length output)) output (subseq output 0 at)))))

(defparameter +base64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun encode-base64 (octets &optional (start 0) (end (length octets)))
  "Standard Base64 ASCII string encoding OCTETS from START to END."
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (let* ((len (- end start))
         (out-len (* 4 (ceiling len 3)))
         (out (make-string out-len))
         (alphabet +base64-alphabet+)
         (in start)
         (at 0))
    (declare (type index len out-len in at)
             (type simple-string out alphabet))
    (loop while (<= (+ in 3) end)
          do (let ((n (logior (ash (aref octets in) 16)
                              (ash (aref octets (+ in 1)) 8)
                              (aref octets (+ in 2)))))
               (declare (type (unsigned-byte 24) n))
               (setf (schar out at) (schar alphabet (ldb (byte 6 18) n))
                     (schar out (+ at 1)) (schar alphabet (ldb (byte 6 12) n))
                     (schar out (+ at 2)) (schar alphabet (ldb (byte 6 6) n))
                     (schar out (+ at 3)) (schar alphabet (ldb (byte 6 0) n)))
               (incf in 3)
               (incf at 4)))
    (let ((rem (- end in)))
      (cond ((= rem 1)
             (let ((n (ash (aref octets in) 16)))
               (declare (type (unsigned-byte 24) n))
               (setf (schar out at) (schar alphabet (ldb (byte 6 18) n))
                     (schar out (+ at 1)) (schar alphabet (ldb (byte 6 12) n))
                     (schar out (+ at 2)) #\=
                     (schar out (+ at 3)) #\=)))
            ((= rem 2)
             (let ((n (logior (ash (aref octets in) 16)
                              (ash (aref octets (+ in 1)) 8))))
               (declare (type (unsigned-byte 24) n))
               (setf (schar out at) (schar alphabet (ldb (byte 6 18) n))
                     (schar out (+ at 1)) (schar alphabet (ldb (byte 6 12) n))
                     (schar out (+ at 2)) (schar alphabet (ldb (byte 6 6) n))
                     (schar out (+ at 3)) #\=)))))
    out))

(defun infer-picture-mime-type (octets &optional (start 0) (end (length octets)))
  "Infer an image MIME type from magic bytes in OCTETS from START to END, or NIL."
  (let ((len (- end start)))
    (cond
      ((and (>= len 3)
            (= (aref octets start) #xff)
            (= (aref octets (+ start 1)) #xd8)
            (= (aref octets (+ start 2)) #xff))
       "image/jpeg")
      ((and (>= len 8)
            (= (aref octets start) #x89)
            (= (aref octets (+ start 1)) #x50)
            (= (aref octets (+ start 2)) #x4e)
            (= (aref octets (+ start 3)) #x47)
            (= (aref octets (+ start 4)) #x0d)
            (= (aref octets (+ start 5)) #x0a)
            (= (aref octets (+ start 6)) #x1a)
            (= (aref octets (+ start 7)) #x0a))
       "image/png")
      ((and (>= len 6)
            (or (octets-equal-p octets start "GIF87a")
                (octets-equal-p octets start "GIF89a")))
       "image/gif")
      ((and (>= len 2)
            (= (aref octets start) #x42)
            (= (aref octets (+ start 1)) #x4d))
       "image/bmp")
      ((and (>= len 12)
            (octets-equal-p octets start "RIFF")
            (octets-equal-p octets (+ start 8) "WEBP"))
       "image/webp")
      (t nil))))

(defun plainly-utf-16le-p (octets start end)
  "Whether what OCTETS have from START to END, UTF-16 without a byte-order mark, can only be little-endian. It is if that
way each character is one of Latin or Cyrillic text, and one of them is a digit or a capital that is no character in use the
other way round, or three of them, not all the same, are of ASCII, Latin-1 or Cyrillic. The four octets of \"一一\" are
\"NN\" as well, and don't tell."
  (declare (type octets octets) (type index start end))
  (let ((telling 0) (first nil) (different-p nil) (sure-p nil))
    (loop for at from start below (1- end) by 2
          for code = (u16le octets at)
          do (cond ((or (<= #x20 code #x7e) (<= #xa0 code #xff) (<= #x400 code #x4ff))
                    (incf telling)
                    (if first
                        (unless (= code first) (setf different-p t))
                        (setf first code))
                    (when (find (code-char code) "123456789ABCDEFGHIJKLMTY") (setf sure-p t)))
                   ;; More letters with marks, and typographic quotes, dashes and dots. Thai is among these the other way round
                   ((or (<= #x100 code #x24f) (<= #x2010 code #x2026)))
                   (t (return-from plainly-utf-16le-p nil))))
    (or sure-p (and (<= 3 telling) different-p))))

(defun utf-16-byte-order (octets start end &optional (fallback :utf-16be))
  "The byte order of the UTF-16 that OCTETS hold from START to END, and whether a byte-order mark says so. Without one it is
FALLBACK, unless the text is plainly little-endian, as some taggers leave the mark out."
  (let ((mark (if (<= (+ start 2) end) (u16be octets start) 0)))
    (cond ((= mark #xfffe) (values :utf-16le t))
          ((= mark #xfeff) (values :utf-16be t))
          ((plainly-utf-16le-p octets start end) (values :utf-16le nil))
          (t (values fallback nil)))))

(defun decode-text (octets start end encoding)
  "The text that OCTETS hold from START to END in ENCODING. :UTF-16 takes its byte order from a
byte-order mark, and without one is big-endian, or what UTF-16-BYTE-ORDER sees in the text. Octets that don't decode become
U+FFFD."
  (declare (type octets octets) (type index start end) (type text-encoding encoding))
  (when (eq encoding :utf-16)
    (multiple-value-bind (order mark-p) (utf-16-byte-order octets start end)
      (setf encoding order)
      (when mark-p (incf start 2))))
  (when (member encoding '(:utf-16be :utf-16le))
    ;; An odd trailing octet is half a character: drop it rather than fail
    (when (oddp (- end start)) (decf end)))
  (if (eq encoding :latin-1)
      (latin-1-text octets start end)
      (decode-unicode octets start end encoding)))

(defun utf-8-p (octets start end)
  "Whether OCTETS from START to END are well-formed UTF-8."
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (let ((i start))
    (declare (type index i))
    (loop while (< i end)
          do (let* ((octet (aref octets i))
                    (continuations (cond ((< octet #x80) 0)
                                         ((<= #xC2 octet #xDF) 1)
                                         ((<= #xE0 octet #xEF) 2)
                                         ((<= #xF0 octet #xF4) 3)
                                         (t (return-from utf-8-p nil)))))
               (when (> (+ i continuations 1) end) (return-from utf-8-p nil))
               (loop for j from (1+ i) to (+ i continuations)
                     unless (= (logand (aref octets j) #xC0) #x80) do (return-from utf-8-p nil))
               (incf i (1+ continuations))))
    t))

(defun decode-8-bit-text (octets start end)
  "Text in a field a format calls Latin-1 or ASCII, which taggers fill with UTF-8 as often: UTF-8 when the
octets are well-formed UTF-8, Latin-1 otherwise."
  (decode-text octets start end (if (utf-8-p octets start end) :utf-8 :latin-1)))

(defun text-terminator-length (encoding)
  (if (member encoding '(:utf-16 :utf-16be :utf-16le)) 2 1))

(defun text-end (octets start end encoding)
  "Where the text that starts at START ends: at its terminator (a NUL character of ENCODING), or at END."
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (if (= 1 (text-terminator-length encoding))
      (or (position 0 octets :start start :end end) end)
      (loop for i of-type index from start below (1- end) by 2
            when (and (zerop (aref octets i)) (zerop (aref octets (1+ i))))
              return i
            finally (return end))))

(defun decode-texts (octets start end encoding &optional (byte-order :utf-16be))
  "The NUL-separated strings that OCTETS hold from START to END, without the empty one a trailing
terminator would leave."
  (declare (type octets octets) (type index start end))
  (let ((step (text-terminator-length encoding))
        (texts '()))
    (loop while (< start end)
          do (let* ((stop (text-end octets start end encoding))
                    (effective encoding))
               (when (eq encoding :utf-16)
                 (multiple-value-bind (order bom-p) (utf-16-byte-order octets start stop byte-order)
                   (setf byte-order order effective (if bom-p :utf-16 order))))
               (push (decode-text octets start stop effective) texts)
               (setf start (+ stop step))))
    (nreverse texts)))

(defun trim-text (string)
  "STRING without the spaces and NULs that fixed-width fields pad with, or NIL when nothing is left."
  (let ((trimmed (string-right-trim (list #\Space +nul-character+) string)))
    (and (plusp (length trimmed)) trimmed)))
