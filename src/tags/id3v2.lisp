;;; ID3v2.2, 2.3 and 2.4 tags (id3.org's id3v2.3.0 and id3v2.4.0-structure/-frames), read into
;;; properties the way TagLib reads them.
(in-package #:tagsmith)

(defconstant +id3v2-header-size+ 10)
(defparameter +id3v2-musicbrainz-owner+ "http://musicbrainz.org")

;;; Frames and the properties they hold

(defparameter +id3v2-frame-keys+
  (let ((table (make-hash-table :test 'equal)))
    (loop for (id key) on
          '("TALB" "ALBUM" "TBPM" "BPM" "TCOM" "COMPOSER" "TCON" "GENRE" "TCOP" "COPYRIGHT"
            "TDEN" "ENCODINGTIME" "TDLY" "PLAYLISTDELAY" "TDOR" "ORIGINALDATE" "TDRC" "DATE"
            "TDRL" "RELEASEDATE" "TDTG" "TAGGINGDATE" "TENC" "ENCODEDBY" "TEXT" "LYRICIST"
            "TFLT" "FILETYPE" "TIT1" "WORK" "TIT2" "TITLE" "TIT3" "SUBTITLE" "TKEY" "INITIALKEY"
            "TLAN" "LANGUAGE" "TLEN" "LENGTH" "TMED" "MEDIA" "TMOO" "MOOD" "TOAL" "ORIGINALALBUM"
            "TOFN" "ORIGINALFILENAME" "TOLY" "ORIGINALLYRICIST" "TOPE" "ORIGINALARTIST" "TOWN" "OWNER"
            "TPE1" "ARTIST" "TPE2" "ALBUMARTIST" "TPE3" "CONDUCTOR" "TPE4" "REMIXER"
            "TPOS" "DISCNUMBER" "TPRO" "PRODUCEDNOTICE" "TPUB" "LABEL" "TRCK" "TRACKNUMBER"
            "TRSN" "RADIOSTATION" "TRSO" "RADIOSTATIONOWNER" "TSOA" "ALBUMSORT" "TSOC" "COMPOSERSORT"
            "TSOP" "ARTISTSORT" "TSOT" "TITLESORT" "TSO2" "ALBUMARTISTSORT" "TSRC" "ISRC"
            "TSSE" "ENCODING" "TSST" "DISCSUBTITLE" "TCMP" "COMPILATION" "GRP1" "GROUPING"
            "MVNM" "MOVEMENTNAME" "MVIN" "MOVEMENTNUMBER"
            "WOAR" "ARTISTWEBPAGE" "WCOP" "COPYRIGHTURL" "WOAF" "FILEWEBPAGE" "WOAS" "AUDIOSOURCEWEBPAGE"
            "WORS" "RADIOSTATIONWEBPAGE" "WPAY" "PAYMENTWEBPAGE" "WPUB" "PUBLISHERWEBPAGE"
            ;; ID3v2.3 frames that 2.4 replaced; TYER, TDAT and TORY are put together in READ-ID3V2-TAGS
            "TORY" "ORIGINALDATE" "TYER" "DATE")
          by #'cddr
          do (setf (gethash id table) key))
    table)
  "The property of each text and URL frame that holds one.")

(defparameter +id3v22-frame-ids+
  (let ((table (make-hash-table :test 'equal)))
    (loop for (old new) on
          '("BUF" "RBUF" "CNT" "PCNT" "COM" "COMM" "CRA" "AENC" "ETC" "ETCO" "GEO" "GEOB" "IPL" "TIPL"
            "GP1" "GRP1" "MVI" "MVIN" "MVN" "MVNM" ; Apple's
            "MCI" "MCDI" "MLL" "MLLT" "PIC" "APIC" "POP" "POPM" "REV" "RVRB" "SLT" "SYLT" "STC" "SYTC"
            "TAL" "TALB" "TBP" "TBPM" "TCM" "TCOM" "TCO" "TCON" "TCP" "TCMP" "TCR" "TCOP" "TDA" "TDAT"
            "TDY" "TDLY" "TEN" "TENC" "TFT" "TFLT" "TIM" "TIME" "TKE" "TKEY" "TLA" "TLAN" "TLE" "TLEN"
            "TMT" "TMED" "TOA" "TOPE" "TOF" "TOFN" "TOL" "TOLY" "TOR" "TORY" "TOT" "TOAL" "TP1" "TPE1"
            "TP2" "TPE2" "TP3" "TPE3" "TP4" "TPE4" "TPA" "TPOS" "TPB" "TPUB" "TRC" "TSRC" "TRD" "TRDA"
            "TRK" "TRCK" "TS2" "TSO2" "TSA" "TSOA" "TSC" "TSOC" "TSI" "TSIZ" "TSP" "TSOP" "TSS" "TSSE"
            "TST" "TSOT" "TT1" "TIT1" "TT2" "TIT2" "TT3" "TIT3" "TXT" "TEXT" "TXX" "TXXX" "TYE" "TYER"
            "UFI" "UFID" "ULT" "USLT" "WAF" "WOAF" "WAR" "WOAR" "WAS" "WOAS" "WCM" "WCOM" "WCP" "WCOP"
            "WPB" "WPUB" "WXX" "WXXX")
          by #'cddr
          do (setf (gethash old table) new))
    table)
  "ID3v2.2's three-character frame ids, as the ID3v2.4 ids of the same frames.")

(defparameter +id3v22-apple-frame-ids+ '("GP1" "MVI" "MVN")
  "Those of +ID3V22-FRAME-IDS+ that only Apple's programs know: they are read and upgraded, never written.")

(defparameter +involved-people-keys+
  '(("ARRANGER" . "ARRANGER") ("ENGINEER" . "ENGINEER") ("PRODUCER" . "PRODUCER")
    ("DJ-MIX" . "DJMIXER") ("MIX" . "MIXER"))
  "The roles of TIPL (ID3v2.3's IPLS) that are properties of their own.")

(defun id3v2-encoding (octet)
  (case octet (0 :latin-1) (1 :utf-16) (2 :utf-16be) (3 :utf-8) (t nil)))

(defun genre-text (value)
  "What a TCON value names: \"17\" and \"(17)\" are genre 17, \"(17)Rock\" is Rock, \"(RX)\" Remix and
\"(CR)\" Cover."
  (let ((text value) (named nil))
    ;; ID3v2.3's references in parentheses, which text after them refines
    (loop while (and (> (length text) 2) (char= (char text 0) #\())
          do (when (char= (char text 1) #\()
               (return-from genre-text (subseq text 1)))
             (let ((close (position #\) text)))
               (unless close (return))
               (let ((ref (subseq text 1 close)))
                 (setf named (or named
                                 (cond ((string= ref "RX") "Remix")
                                       ((string= ref "CR") "Cover")
                                       (t (genre-name (parse-integer ref :junk-allowed t)))))
                       text (subseq text (1+ close))))))
    (cond ((plusp (length text))
           (if (every #'digit-char-p text) (or (genre-name (parse-integer text)) text) text))
          (t named))))

;;; Tag layout

(defun unsynchronise (octets start end)
  "OCTETS from START to END with ID3v2 unsynchronisation undone: each #xFF #x00 becomes #xFF."
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (let ((out (make-array (- end start) :element-type '(unsigned-byte 8)))
        (j 0)
        (after-ff nil))
    (declare (type index j))
    (loop for i of-type index from start below end
          for octet = (aref octets i)
          do (unless (and after-ff (zerop octet))
               (setf (aref out j) octet)
               (incf j))
             (setf after-ff (= octet #xFF)))
    (subseq out 0 j)))

(defun frame-id-p (octets offset length)
  "Whether OCTETS hold a frame id (upper-case letters and digits) of LENGTH at OFFSET."
  (declare (type octets octets) (type index offset length))
  (and (<= (+ offset length) (length octets))
       (loop for i from offset below (+ offset length)
             for c = (aref octets i)
             always (or (<= 65 c 90) (<= 48 c 57)))))

(defun id3v24-frame-size (octets offset end)
  "The size of the ID3v2.4 frame whose header is at OFFSET. 2.4 sizes are synchsafe, but iTunes and
others have written plain ones: use the plain reading when the synchsafe one can't be right and the
plain one can, judged by whether a frame or the end follows."
  (let ((synchsafe (synchsafe-u32 octets (+ offset 4)))
        (plain (u32be octets (+ offset 4))))
    (flet ((fits (size)
             (let ((next (+ offset 10 size)))
               (or (= next end)
                   (and (< next end) (zerop (aref octets next))) ; padding
                   (frame-id-p octets next 4)))))
      (cond ((= synchsafe plain) plain)
            ((logtest (u32be octets (+ offset 4)) #x80808080) plain)
            ((and (not (fits synchsafe)) (fits plain)) plain)
            (t synchsafe)))))

(defstruct (id3v2-frame (:constructor make-id3v2-frame (id octets start end file-offset)))
  "One frame's id and content: OCTETS from START to END, decoded already when the tag or the frame was
unsynchronised. FILE-OFFSET is where START is in the file, when the content is the file's own octets."
  (id "" :type string)
  (octets nil :type octets)
  (start 0 :type index)
  (end 0 :type index)
  (file-offset nil :type (or null index)))

(defun decode-id3v2-frame (id body version flags start stop body-offset)
  (when (and (>= version 3) (logbitp (if (= version 3) 6 2) flags))
    (return-from decode-id3v2-frame nil))
  (when (and (= version 4) (logbitp 1 flags))
    (setf body (unsynchronise body start stop)
          start 0 stop (length body) body-offset nil))
  (let ((compressed (and (>= version 3) (logbitp (if (= version 3) 7 3) flags)))
        (at start)
        (expected nil))
    (flet ((skip (count)
             (when (> (+ at count) stop) (malformed "Truncated ID3v2 frame format data"))
             (incf at count)))
      (cond
        ((= version 3)
         (when compressed
           (skip 4)
           (setf expected (u32be body start)))
         (when (logbitp 5 flags) (skip 1)))
        ((= version 4)
         (when (logbitp 6 flags) (skip 1))
         (when (logbitp 0 flags)
           (let ((length-at at))
             (skip 4)
             (when (logtest (u32be body length-at) #x80808080)
               (malformed "Invalid ID3v2 data length indicator"))
             (setf expected (synchsafe-u32 body length-at))))
         (when (and compressed (null expected))
           (malformed "Compressed ID3v2.4 frame has no data length indicator")))))
    (if compressed
        (let ((decoded (inflate-zlib (subseq body at stop) expected)))
          (make-id3v2-frame id decoded 0 (length decoded) nil))
        (make-id3v2-frame id body at stop (and body-offset (+ body-offset at))))))

(defun id3v2-frame-size (body offset version end)
  "The size of the content of the frame whose header is at OFFSET in BODY, whose frames end by END."
  (case version
    (2 (u24be body (+ offset 3)))
    (3 (u32be body (+ offset 4)))
    (t (id3v24-frame-size body offset end))))

;;; Slips of other programs that can be told for sure and put right without losing anything

(defun id3v22-id-with-nul (body offset)
  "The four-character id for the frame at OFFSET, if that has the ID3v2.2 one with a NUL after it, as iTunes wrote some."
  (when (and (frame-id-p body offset 3) (zerop (aref body (+ offset 3))))
    (gethash (latin-1-text body offset (+ offset 3)) +id3v22-frame-ids+)))

(defun plain-length-indicator (body offset end)
  "Where the ID3v2.4 frame at OFFSET, which ends at END, has its data length indicator, and what that should be, if a program has
written it as a plain number: that is sure when it isn't a synchsafe one and says how much there is."
  (let* ((flags (aref body (+ offset 9)))
         (at (+ offset 10 (if (logbitp 6 flags) 1 0)))
         (data (+ at 4)))
    (when (and (logbitp 0 flags) (not (logtest flags #x0c)) ; nor compressed or encrypted
               (<= data end)
               (logtest (u32be body at) #x80808080)
               (not (find #xff body :start at :end data)) ; after which unsynchronisation may have put something
               (= (u32be body at)
                  (if (logbitp 1 flags) (length (unsynchronise body data end)) (- end data))))
      (let ((size (u32be body at)))
        (values at (store-synchsafe (make-array 4 :element-type '(unsigned-byte 8)) 0 size))))))

(defun first-nonzero (octets start &optional (end (length octets)))
  "Where OCTETS first have something other than a NUL from START on and before END, or NIL."
  (declare (type octets octets) (type index start end) (optimize speed (safety 1)))
  (loop for i of-type index from start below end
        unless (zerop (aref octets i)) return i))

(defun id3v2-padding-p (body offset)
  "Whether BODY has only padding from OFFSET on: NULs, and after them perhaps what MP3ext fills it with,
its name and version with a space after them, again and again up to the tag's end."
  (let* ((start (first-nonzero body offset))
         (name "MP3ext V")
         (space (and start (octets-equal-p body start name)
                     (position 32 body :start (+ start (length name))))))
    (or (null start)
        (and space
             (loop with period = (- (1+ space) start)
                   for i from start below (length body)
                   for c = (aref body i)
                   always (or (zerop c) (= c (aref body (+ start (mod (- i start) period))))))))))

(defun repaired-id3v2-body (body version start)
  "BODY, the octets of a tag after its header, whose frames begin at START, with what other programs
are known to do wrong put right where nothing is lost by it: ID3v2.2 ids in a later tag, MP3ext's
name in the padding, NULs between two frames, an empty frame whose id is none, and a plain number as an
ID3v2.4 frame's data length indicator. It keeps its length.
The second value is true if frames have moved in it.
BODY itself is answered when nothing is wrong, when anything else is, and when a text frame after such
a gap is there before it too: those may be left over from an older tag."
  (declare (type octets body))
  (let* ((end (length body))
         (id-length (if (= version 2) 3 4))
         (header-length (if (= version 2) 6 10))
         (at start) (kept-from start)
         (kept '())                     ; the (start . end) of what stays, the last first
         (corrections '())              ; (offset . octets)
         (ids '()) (gap-p nil))
    (labels ((give-up () (return-from repaired-id3v2-body body))
             (new-id (offset) (and (>= version 3) (id3v22-id-with-nul body offset)))
             (frame-at-p (offset)
               (and (<= (+ offset header-length) end)
                    (or (frame-id-p body offset id-length) (new-id offset))))
             (skip-to (offset)
               (push (cons kept-from at) kept)
               (setf at offset kept-from offset gap-p t)))
      (loop until (or (= at end) (id3v2-padding-p body at))
            do (cond ((frame-at-p at)
                      (let* ((new-id (new-id at))
                             (id (or new-id (latin-1-text body at (+ at id-length))))
                             (next (+ at header-length (id3v2-frame-size body at version end))))
                        (when (or (> next end)
                                  (and gap-p (char= (char id 0) #\T) (not (member id '("TXXX" "TXX") :test #'string=))
                                       (member id ids :test #'string=)))
                          (give-up))
                        (when new-id (push (cons at (map 'octets #'char-code new-id)) corrections))
                        (when (= version 4)
                          (multiple-value-bind (offset octets) (plain-length-indicator body at next)
                            (when offset (push (cons offset octets) corrections))))
                        (push id ids)
                        (setf at next)))
                     ((zerop (aref body at))
                      (let ((next (first-nonzero body at)))
                        (if (frame-at-p next) (skip-to next) (give-up))))
                     ((and (> version 2) (frame-at-p (+ at header-length))
                           (not (first-nonzero body (+ at id-length) (+ at header-length))))
                      (skip-to (+ at header-length)))
                     (t (give-up))))
      (push (cons kept-from at) kept)
      (if (not (or gap-p corrections (first-nonzero body at)))
          body
          (let ((source (copy-seq body))
                (new (make-array end :element-type '(unsigned-byte 8) :initial-element 0))
                (to start))
            (loop for (offset . octets) in corrections
                  do (replace source octets :start1 offset))
            (replace new source :end2 start)
            (loop for (from . until) in (reverse kept)
                  do (replace new source :start1 to :start2 from :end2 until)
                     (incf to (- until from)))
            (values new gap-p))))))

(defun id3v2-frames-start (body version flags)
  "Where in BODY the frames begin: after the extended header, whose size 2.3 gives after the size field, and 2.4 including it."
  (if (and (> version 2) (logtest flags #x40) (>= (length body) 4))
      (if (= version 3) (+ 4 (u32be body 0)) (synchsafe-u32 body 0))
      0))

(defun id3v2-body (raw version flags)
  "The body of a tag from RAW, the octets after its header: unsynchronisation undone, and repaired as
far as REPAIRED-ID3V2-BODY does. The second value is true if it still lies as in RAW."
  (let* ((unsynchronised (and (< version 4) (logtest flags #x80)))
         (body (if unsynchronised (unsynchronise raw 0 (length raw)) raw))
         (start (id3v2-frames-start body version flags)))
    (multiple-value-bind (body moved)
        (if (<= start (length body)) (repaired-id3v2-body body version start) body)
      (values body (not (or unsynchronised moved))))))

;;; Frames that nothing can carry over: a reader steps over them, and a writer drops them when asked to

(defparameter +longest-cut-id3v2-frame+ 64
  "How many octets there may be before the first whole frame of an overwritten tag: the end of the frame that was cut.")

(defparameter +shortest-id3v2-padding+ 256
  "How many NULs a tag has to end with for what is before them to be taken for the rest of an older tag, and not for sound.")

(defun older-id3v2-frames-p (body at ids)
  "Whether what is in BODY from AT on, right behind a tag's last frame, is the rest of an older tag, of ID3v2.3 or 2.4: the end of
one frame, then whole ones, and perhaps a last one cut off, all of kinds the tag itself has, as IDS say, or private. The tag
must end in empty space: sound that a wrong tag size covers would go on to its end."
  (let ((size (length body)))
    (flet ((older-from-p (offset)
             (loop with wholes = 0
                   do (cond ((or (= offset size) (zerop (aref body offset)))
                             (return (and (plusp wholes) (not (first-nonzero body offset)))))
                            ((not (and (<= (+ offset 10) size) (frame-id-p body offset 4)
                                       (member (latin-1-text body offset (+ offset 4)) (cons "PRIV" ids) :test #'string=)))
                             (return nil)))
                      (incf offset (+ 10 (id3v24-frame-size body offset size)))
                      (if (> offset size) (return (plusp wholes)) (incf wholes)))))
      (and (>= (- size at) +shortest-id3v2-padding+)
           (not (first-nonzero body (- size +shortest-id3v2-padding+)))
           (loop for first from (1+ at) to (min (+ at +longest-cut-id3v2-frame+) (1- size))
                   thereis (older-from-p first))))))

(defun stray-octets-p (body at)
  "Whether what is in BODY from AT on, right behind a tag's last frame of ID3v2.3 or 2.4, is shorter than a frame's header and has
only empty space after it: whatever it is, it can't be a frame."
  (let* ((size (length body)) (last (position-if #'plusp body :start at :from-end t)))
    (and last (< (- last at) 9) (>= (- size last 1) +shortest-id3v2-padding+))))

(defun without-unusable-id3v2-frames (body version flags)
  "BODY, the octets of a tag after its header, without the frames of ID3v2.3 or 2.4 whose id is none, like `date', when whole
ones or the tag's end follow, and without what OLDER-ID3V2-FRAMES-P or STRAY-OCTETS-P finds. BODY itself is answered when there
are none, when anything else is wrong, and when a text after such a frame is there before it too, as either may be the older one."
  (let* ((size (length body)) (at (id3v2-frames-start body version flags)) (kept-from 0) (kept '()) (ids '()))
    (flet ((give-up () (return-from without-unusable-id3v2-frames body))
           (frame-end (offset)
             (and (<= (+ offset 10) size)
                  (let ((end (+ offset 10 (id3v2-frame-size body offset version size)))) (and (<= end size) end)))))
      (when (or (= version 2) (> at size)) (give-up))
      (loop until (or (= at size) (zerop (aref body at)))
            do (let ((end (frame-end at)))
                 (cond ((frame-id-p body at 4)
                        (let ((id (latin-1-text body at (+ at 4))))
                          (when (or (null end)
                                    (and kept (char= (char id 0) #\T) (string/= id "TXXX") (member id ids :test #'string=)))
                            (give-up))
                          (push id ids)
                          (setf at end)))
                       ((and end (loop for i from at below (+ at 4) always (<= 32 (aref body i) 126))
                             (or (= end size) (zerop (aref body end)) (frame-id-p body end 4)))
                        (push (subseq body kept-from at) kept)
                        (setf at end kept-from end))
                       ((or (older-id3v2-frames-p body at ids) (and ids (stray-octets-p body at)))
                        (push (subseq body kept-from at) kept)
                        (setf at size kept-from size))
                       (t (give-up))))))
    (if kept
        (concatenate-octets (reverse (cons (subseq body kept-from) kept)))
        body)))

(defun id3v2-frames (body version flags body-offset)
  "The frames of a tag whose BODY (the octets after its header, unsynchronised already when the whole
tag is) starts at BODY-OFFSET in the file, or NIL there when the body was unsynchronised. Frames that
are encrypted or have malformed encoded content are left out."
  (declare (type octets body))
  (let ((end (length body))
        (offset 0)
        (frames '()))
    ;; Extended header: 2.3 gives its size after the size field, 2.4 including it
    (when (and (logtest flags #x40) (>= end 4))
      (setf offset (if (= version 3) (+ 4 (u32be body 0)) (synchsafe-u32 body 0))))
    (let ((id-length (if (= version 2) 3 4))
          (header-length (if (= version 2) 6 10)))
      (loop
        (when (or (> (+ offset header-length) end) (not (frame-id-p body offset id-length)))
          (return))
        (let* ((id (latin-1-text body offset (+ offset id-length)))
               (size (id3v2-frame-size body offset version end))
               (frame-flags (if (= version 2) 0 (u8 body (+ offset 9))))
               (start (+ offset header-length))
               (stop (+ start size)))
          (when (> stop end) (return)) ; a frame cut off by the tag's end: what came before stands
          (cond ((= version 2) (setf id (gethash id +id3v22-frame-ids+ id)))
                ((and (= version 3) (string= id "IPLS")) (setf id "TIPL")))
          (let ((frame (handler-case
                           (decode-id3v2-frame id body version frame-flags start stop body-offset)
                         (malformed-file () nil))))
            (when frame (push frame frames)))
          (setf offset stop))))
    (nreverse frames)))

;;; Frame contents

(defun frame-texts (frame)
  "The strings of a text frame: its encoding octet, then NUL-separated values."
  (let ((octets (id3v2-frame-octets frame))
        (start (id3v2-frame-start frame))
        (end (id3v2-frame-end frame)))
    (when (< start end)
      (let ((encoding (id3v2-encoding (u8 octets start))))
        (when encoding
          (mapcar (lambda (text) (string-right-trim (list +nul-character+) text))
                  (decode-texts octets (1+ start) end encoding)))))))

(defun frame-described-text (frame &key language)
  "A frame of an encoding, a description and a text after it (TXXX, WXXX, and with LANGUAGE, COMM and
USLT, which have a language code between): the description and the texts, as two values."
  (let* ((octets (id3v2-frame-octets frame))
         (start (id3v2-frame-start frame))
         (end (id3v2-frame-end frame))
         (encoding (and (< start end) (id3v2-encoding (u8 octets start))))
         (description-start (+ start 1 (if language 3 0))))
    (when (and encoding (<= description-start end))
      (let* ((description-end (text-end octets description-start end encoding))
             (description (decode-text octets description-start description-end encoding))
             (text-start (min end (+ description-end (text-terminator-length encoding)))))
        (values description
                (if (string= (id3v2-frame-id frame) "WXXX")
                    ;; A URL is Latin-1 whatever the description's encoding
                    (list (latin-1-text octets text-start (text-end octets text-start end :latin-1)))
                    (decode-texts octets text-start end encoding
                                  (if (eq encoding :utf-16)
                                      (utf-16-byte-order octets description-start description-end)
                                      :utf-16be))))))))

(defun frame-picture (frame version)
  "The picture an APIC frame (2.2's PIC) holds, described, with where its octets are."
  (let* ((octets (id3v2-frame-octets frame))
         (start (id3v2-frame-start frame))
         (end (id3v2-frame-end frame))
         (encoding (and (< start end) (id3v2-encoding (u8 octets start)))))
    (when encoding
      (multiple-value-bind (mime-type type-offset)
          (if (= version 2)
              (values (let ((format (string-upcase (latin-1-text octets (1+ start) (min end (+ start 4))))))
                        (cond ((string= format "JPG") "image/jpeg")
                              ((string= format "PNG") "image/png")
                              ((string= format "GIF") "image/gif")
                              ((string= format "BMP") "image/bmp")
                              (t format)))
                      (+ start 4))
              (let ((mime-end (text-end octets (1+ start) end :latin-1)))
                (values (latin-1-text octets (1+ start) mime-end) (1+ mime-end))))
        (when (< type-offset end)
          (let* ((description-start (1+ type-offset))
                 (description-end (text-end octets description-start end encoding))
                 (data-start (min end (+ description-end (text-terminator-length encoding))))
                 (file-offset (id3v2-frame-file-offset frame)))
            (make-picture :type (u8 octets type-offset)
                          :mime-type mime-type
                          :description (decode-text octets description-start description-end encoding)
                          :size (- end data-start)
                          :offset (and file-offset (+ file-offset (- data-start start)))
                          :data (unless file-offset (subseq octets data-start end)))))))))

(defun frame-owner-data (frame)
  "A UFID frame's owner and its identifier."
  (let* ((octets (id3v2-frame-octets frame))
         (start (id3v2-frame-start frame))
         (end (id3v2-frame-end frame))
         (owner-end (text-end octets start end :latin-1)))
    (values (latin-1-text octets start owner-end)
            (latin-1-text octets (min end (1+ owner-end)) end))))

(defun frame-chapter (frame version)
  "Parse an ID3v2 CHAP frame into (values element-id chapter), or NIL if malformed."
  (let* ((octets (id3v2-frame-octets frame))
         (start (id3v2-frame-start frame))
         (end (id3v2-frame-end frame))
         (id-end (position 0 octets :start start :end end)))
    (when (and id-end (<= (+ id-end 17) end))
      (let* ((elem-id (latin-1-text octets start id-end))
             (start-ms (u32be octets (+ id-end 1)))
             (end-ms (u32be octets (+ id-end 5)))
             (sub-start (+ id-end 17))
             (title nil))
        (when (< sub-start end)
          (let ((sub-frames (id3v2-frames (subseq octets sub-start end) version 0 nil)))
            (dolist (sf sub-frames)
              (when (and (string= (id3v2-frame-id sf) "TIT2") (null title))
                (let ((texts (frame-texts sf)))
                  (when (and texts (plusp (length (first texts))))
                    (setf title (first texts))))))))
        (values elem-id
                (make-chapter :title title
                              :start-time (/ start-ms 1000)
                              :end-time (unless (= end-ms #xffffffff)
                                          (/ end-ms 1000))))))))

(defun frame-ctoc-children (frame)
  "If FRAME is a top-level ID3v2 CTOC frame (flags bit 1 set), return its ordered child element IDs."
  (let* ((octets (id3v2-frame-octets frame))
         (start (id3v2-frame-start frame))
         (end (id3v2-frame-end frame))
         (id-end (position 0 octets :start start :end end)))
    (when (and id-end (<= (+ id-end 3) end))
      (let ((flags (u8 octets (+ id-end 1)))
            (count (u8 octets (+ id-end 2)))
            (off (+ id-end 3))
            (children nil))
        (when (logbitp 1 flags)
          (dotimes (i count)
            (let ((nul (and (< off end) (position 0 octets :start off :end end))))
              (unless nul (return))
              (push (latin-1-text octets off nul) children)
              (setf off (1+ nul))))
          (nreverse children))))))

;;; The tag

(defun read-id3v2-tags (frames version)
  "The properties, pictures, and chapters of FRAMES."
  (let ((tags '()) (pictures '()) (chap-list '()) (ctoc-order nil)
        (year nil) (day-month nil))
    (dolist (frame frames)
      (let* ((id (id3v2-frame-id frame))
             (key (gethash id +id3v2-frame-keys+)))
        (cond ((string= id "TYER") (setf year (first (frame-texts frame))))
              ((string= id "TDAT") (setf day-month (first (frame-texts frame))))
              ((string= id "TCON")
               (setf tags (apply #'add-tag tags "GENRE" (mapcar #'genre-text (frame-texts frame)))))
              ((and key (char= (char id 0) #\W))
               (setf tags (add-tag tags key (latin-1-text (id3v2-frame-octets frame)
                                                          (id3v2-frame-start frame)
                                                          (text-end (id3v2-frame-octets frame)
                                                                    (id3v2-frame-start frame)
                                                                    (id3v2-frame-end frame) :latin-1)))))
              (key (setf tags (apply #'add-tag tags key (frame-texts frame))))
              ((string= id "TXXX")
               (multiple-value-bind (description texts) (frame-described-text frame)
                 (when description (setf tags (apply #'add-tag tags (described-key description) texts)))))
              ((string= id "WXXX")
               (multiple-value-bind (description texts) (frame-described-text frame)
                 (declare (ignore description))
                 (setf tags (apply #'add-tag tags "URL" texts))))
              ((or (string= id "COMM") (string= id "USLT"))
               (multiple-value-bind (description texts) (frame-described-text frame :language t)
                 (when texts
                   (let ((base (if (string= id "COMM") "COMMENT" "LYRICS")))
                     (setf tags (apply #'add-tag tags
                                       (if (zerop (length description))
                                           base
                                           (concatenate 'string base ":" (string-upcase description)))
                                       texts))))))
              ((string= id "UFID")
               (multiple-value-bind (owner identifier) (frame-owner-data frame)
                 (when (string= owner +id3v2-musicbrainz-owner+)
                   (setf tags (add-tag tags "MUSICBRAINZ_TRACKID" identifier)))))
              ((or (string= id "TIPL") (string= id "TMCL"))
               (loop for (role name) on (frame-texts frame) by #'cddr
                     for key = (if (string= id "TMCL")
                                   (concatenate 'string "PERFORMER:" (string-upcase role))
                                   (cdr (assoc (string-upcase role) +involved-people-keys+ :test #'string=)))
                     when (and key name) do (setf tags (add-tag tags key name))))
              ((string= id "APIC")
               (let ((picture (frame-picture frame version)))
                 (when picture (push picture pictures))))
              ((string= id "CHAP")
               (multiple-value-bind (elem-id chapter) (frame-chapter frame version)
                 (when chapter (push (cons elem-id chapter) chap-list))))
              ((and (string= id "CTOC") (null ctoc-order))
               (let ((order (frame-ctoc-children frame)))
                 (when order (setf ctoc-order order)))))))
    ;; ID3v2.3 keeps the year and the day apart (TYER "1992", TDAT "0111"): as one date, like TDRC
    (when year
      (setf tags (add-tag tags "DATE"
                          (if (and day-month (= 4 (length year)) (= 4 (length day-month))
                                   (every #'digit-char-p day-month))
                              (format nil "~A-~A-~A" year (subseq day-month 2 4) (subseq day-month 0 2))
                              year))))
    (let ((chapters
            (when chap-list
              (setf chap-list (nreverse chap-list))
              (if ctoc-order
                  (let ((by-id (make-hash-table :test 'equal))
                        (used (make-hash-table :test 'equal))
                        (ordered nil))
                    (dolist (pair chap-list)
                      (unless (gethash (car pair) by-id)
                        (setf (gethash (car pair) by-id) (cdr pair))))
                    (dolist (cid ctoc-order)
                      (let ((ch (gethash cid by-id)))
                        (when (and ch (not (gethash cid used)))
                          (setf (gethash cid used) t)
                          (push ch ordered))))
                    (let ((rest (loop for pair in chap-list
                                      unless (gethash (car pair) used)
                                        collect (cdr pair))))
                      (nconc (nreverse ordered)
                             (stable-sort rest #'< :key #'chapter-start-time))))
                  (stable-sort (mapcar #'cdr chap-list) #'< :key #'chapter-start-time)))))
      (values (finish-tags tags) (nreverse pictures) chapters))))

(defun read-id3v2 (source offset)
  "The ID3v2 tag at OFFSET in SOURCE: its properties, pictures, offset just past it, chapters, and
major version, as five values. NIL when there is no tag there; ID3v2 versions after 2.4 are skipped unread."
  (let ((header (read-octets source offset +id3v2-header-size+ :partial t)))
    (when (and (= (length header) +id3v2-header-size+)
               (octets-equal-p header 0 "ID3")
               (< (u8 header 3) #xFF) (< (u8 header 4) #xFF)
               (not (logtest (u32be header 6) #x80808080)))
      (let* ((version (u8 header 3))
             (flags (u8 header 5))
             (size (synchsafe-u32 header 6))
             (end (+ offset +id3v2-header-size+ size (if (logtest flags #x10) 10 0))))
        (when (> end (source-size source))
          (malformed "an ID3v2 tag at ~D ends at ~D, past the end of the file at ~D"
                     offset end (source-size source)))
        (if (not (<= 2 version 4))
            (values '() '() end '() version)
            (multiple-value-bind (body as-in-file-p)
                (id3v2-body (read-octets source (+ offset +id3v2-header-size+) size :partial t) version flags)
              (let ((usable (without-unusable-id3v2-frames body version flags)))
                (multiple-value-bind (tags pictures chapters)
                    (read-id3v2-tags (id3v2-frames usable version flags
                                                   (when (and as-in-file-p (eq usable body)) (+ offset +id3v2-header-size+)))
                                     version)
                  (values tags pictures end chapters version)))))))))

(defun read-id3v2-chain (source offset &optional (limit (source-size source)))
  (let ((tags nil) (pictures nil) (chapters nil) (end nil) (versions nil))
    (loop while (< offset limit)
          do (multiple-value-bind (found artwork next found-chapters version)
                 (read-id3v2 source offset)
               (unless next (return))
               (when (> next limit) (malformed "ID3v2 tag exceeds its metadata region"))
               (setf tags (merge-tag-sets tags found)
                     pictures (append pictures artwork)
                     offset next
                     end next)
               (when version (push version versions))
               (when (and (null chapters) found-chapters)
                 (setf chapters found-chapters))))
    (values tags pictures end chapters (nreverse versions))))
