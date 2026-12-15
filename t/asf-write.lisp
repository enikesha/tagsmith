;;; Writing ASF (WMA1/WMA2) text tags across Content Description, Extended Content Description,
;;; and Header Extension Metadata / Metadata Library objects.
(in-package #:tagsmith/tests)
(in-suite tagsmith)

(defun test-asf-utf16z (string)
  (let ((units nil))
    (loop for ch across string
          for code = (char-code ch)
          do (if (< code #x10000)
                 (push code units)
                 (let ((v (- code #x10000)))
                   (push (+ #xd800 (ash v -10)) units)
                   (push (+ #xdc00 (logand v #x3ff)) units))))
    (push 0 units)
    (let ((out (make-array (* 2 (length units)) :element-type '(unsigned-byte 8))))
      (loop for u in (nreverse units) for i from 0 by 2
            do (setf (aref out i) (ldb (byte 8 0) u)
                     (aref out (1+ i)) (ldb (byte 8 8) u)))
      out)))

(defun test-asf-obj (guid-string body)
  (octets (tagsmith::guid guid-string) (u64le (+ 24 (length body))) body))

(defun test-asf-cd (&key (title "") (artist "") (copyright "") (comment "") (rating ""))
  (let* ((fields (mapcar (lambda (s) (if (plusp (length s)) (test-asf-utf16z s) (octets)))
                         (list title artist copyright comment rating))))
    (test-asf-obj "75B22633-668E-11CF-A6D9-00AA0062CE6C"
                  (apply #'octets
                         (append (mapcar (lambda (b) (u16le (length b))) fields)
                                 fields)))))

(defun test-asf-ecd-item (name type value-bytes)
  (let ((nb (test-asf-utf16z name)))
    (octets (u16le (length nb)) nb (u16le type) (u16le (length value-bytes)) value-bytes)))

(defun test-asf-ecd (items)
  (test-asf-obj "D2D0A440-E307-11D2-97F0-00A0C95EA850"
                (apply #'octets (u16le (length items)) items)))

(defun test-asf-meta-item (name type value-bytes &key (lang 0) (stream 0))
  (let ((nb (test-asf-utf16z name)))
    (octets (u16le lang) (u16le stream) (u16le (length nb)) (u16le type)
            (u32le (length value-bytes)) nb value-bytes)))

(defun test-asf-metadata (items &optional (library-p nil))
  (test-asf-obj (if library-p
                    "44231C94-9498-49D1-A141-1D134E457054"
                    "C5F8CBEA-5BAF-4877-8467-AA8C44FA4CCA")
                (apply #'octets (u16le (length items)) items)))

(defun test-asf-padding (total-size)
  (test-asf-obj "1806D474-CADF-4509-A4BA-9AABCB96AAE8" (zeros (- total-size 24))))

(defun test-asf-header-ext (sub-objects)
  (let ((body (apply #'octets sub-objects)))
    (test-asf-obj "5FBF03B5-A92E-11CF-8EE3-00C00C205365"
                  (octets (tagsmith::guid "ABD3D211-A9BA-11CF-8EE6-00C00C205365")
                          (u16le 6) (u32le (length body)) body))))

(defun test-asf-picture-bytes (png &key (type 3) (mime "image/png") (desc "Cover"))
  (octets type (u32le (length png)) (test-asf-utf16z mime) (test-asf-utf16z desc) png))

(defun test-asf-top-objects (bytes)
  (loop with at = 0
        with end = (length bytes)
        while (<= (+ at 24) end)
        collect (let ((guid (subseq bytes at (+ at 16)))
                      (size (tagsmith::u64le bytes (+ at 16))))
                  (let ((entry (list guid at size (subseq bytes at (min end (+ at size))))))
                    (setf at (+ at size))
                    entry))))

(defun test-asf-header-children (bytes)
  (let ((header-size (tagsmith::u64le bytes 16))
        (count (tagsmith::u32le bytes 24))
        (at 30))
    (loop repeat count
          while (<= (+ at 24) header-size)
          collect (let ((guid (subseq bytes at (+ at 16)))
                        (size (tagsmith::u64le bytes (+ at 16))))
                    (let ((entry (list guid at size (subseq bytes at (min header-size (+ at size))))))
                      (setf at (+ at size))
                      entry)))))

(defun test-asf-file-properties-size (bytes)
  (let ((fp (find (tagsmith::guid "8CABDCA1-A947-11CF-8EE4-00C00C205365")
                  (test-asf-header-children bytes) :key #'first :test #'equalp)))
    (and fp (tagsmith::u64le (fourth fp) (+ 24 16)))))

(defun test-asf-data-slice (bytes)
  (let ((header-size (tagsmith::u64le bytes 16)))
    (subseq bytes header-size)))

(defun test-asf-rebuild (header-children tail-bytes &key (file-size nil) (reserved1 1) (reserved2 2))
  (let* ((body (apply #'octets header-children))
         (header-size (+ 30 (length body)))
         (total (+ header-size (length tail-bytes)))
         (header (octets (tagsmith::guid "75B22630-668E-11CF-A6D9-00AA0062CE6C")
                         (u64le header-size) (u32le (length header-children))
                         reserved1 reserved2 body))
         (out (octets header tail-bytes)))
    (let ((fp (find (tagsmith::guid "8CABDCA1-A947-11CF-8EE4-00C00C205365")
                    (test-asf-header-children out) :key #'first :test #'equalp)))
      (when fp
        (replace out (u64le (or file-size total)) :start1 (+ (second fp) 24 16))))
    out))

(defun test-asf-base-parts ()
  "Returns (values file-properties stream-properties codec-list data-bytes) from wma.wma."
  (let* ((raw (file-octets (fixture "wma.wma")))
         (children (test-asf-header-children raw))
         (fp (fourth (find (tagsmith::guid "8CABDCA1-A947-11CF-8EE4-00C00C205365") children :key #'first :test #'equalp)))
         (sp (fourth (find (tagsmith::guid "B7DC0791-A9B7-11CF-8EE6-00C00C205365") children :key #'first :test #'equalp)))
         (cl (fourth (find (tagsmith::guid "86D15240-311D-11D0-A3A4-00A0C90348F6") children :key #'first :test #'equalp))))
    (values fp sp cl (test-asf-data-slice raw))))

(defun asf-test-noop (path patch)
  (let ((bytes (file-octets path))
        (tagsmith::*tag-update-checkpoint*
          (lambda (&rest _) (declare (ignore _)) (error "A satisfied ASF patch staged a file"))))
    (is (eq nil (nth-value 1 (tagsmith:update-tags path patch))))
    (is (equalp bytes (file-octets path)))))

(defun asf-test-refusal (condition bytes patch)
  (with-temporary-file (path bytes :type "wma")
    (let ((tagsmith::*tag-update-checkpoint*
            (lambda (&rest _) (declare (ignore _)) (error "A refused ASF patch staged a file"))))
      (is (eq condition
              (handler-case (progn (tagsmith:update-tags path patch) :published)
                (tagsmith:tag-update-error (c) (type-of c))
                (tagsmith:malformed-file (c) (type-of c)))))
      (is (equalp bytes (file-octets path))))))

(test asf-write-basic-and-unicode
  (let ((orig (file-octets (fixture "wma.wma"))))
    (with-temporary-file (path orig :type "wma")
      ;; Empty patch and already-satisfied patch (matching CD Title + ECD title) are no-ops
      (asf-test-noop path nil)
      (asf-test-noop path '(("TITLE" "Tïtle") ("ARTIST" "Ärtist") ("DATE" "1999-03-04")))
      (let* ((note (coerce (mapcar #'code-char
                                   (if (= char-code-limit #x10000) '(#xd83c #xdfb5) '(#x1f3b5)))
                           'string))
             (emoji (concatenate 'string "Xtal " note " 日本語"))
             (patch `(("TITLE" ,emoji)
                      ("ARTIST" "Aphex Twin")
                      ("ALBUM" "Selected Ambient Works")
                      ("ALBUMARTIST" "Richard D. James")
                      ("ALBUM ARTIST" "Spaced Alias")
                      ("DATE" "1992-11-09")
                      ("TRACKNUMBER" "1/13")
                      ("DISCNUMBER" "1/1")
                      ("GENRE" "Ambient")
                      ("COMMENT" "Opening track  ")
                      ("COPYRIGHT" "1992 Apollo")
                      ("MUSICBRAINZ_ALBUMID" "11111111-2222-3333-4444-555555555555")
                      ("ACOUSTID_ID" "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee")
                      ("MUSICIP_PUID" "99999999-8888-7777-6666-555555555555")
                      ("CUSTOM_TAG" "Custom Value"))))
        (multiple-value-bind (file changed) (tagsmith:update-tags path patch)
          (is (eq t changed))
          (is (equal emoji (tag file "TITLE")))
          (is (equal "Aphex Twin" (tag file "ARTIST")))
          (is (equal "Selected Ambient Works" (tag file "ALBUM")))
          (is (equal "Richard D. James" (tag file "ALBUMARTIST")))
          (is (equal "Spaced Alias" (tag file "ALBUM ARTIST")))
          (is (equal "1992-11-09" (tag file "DATE")))
          (is (equal "1/13" (tag file "TRACKNUMBER")))
          (is (equal "1/1" (tag file "DISCNUMBER")))
          (is (equal "Ambient" (tag file "GENRE")))
          (is (equal "Opening track  " (tag file "COMMENT")))
          (is (equal "1992 Apollo" (tag file "COPYRIGHT")))
          (is (equal "11111111-2222-3333-4444-555555555555" (tag file "MUSICBRAINZ_ALBUMID")))
          (is (equal "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee" (tag file "ACOUSTID_ID")))
          (is (equal "99999999-8888-7777-6666-555555555555" (tag file "MUSICIP_PUID")))
          (is (equal "Custom Value" (tag file "CUSTOM_TAG")))
          ;; Unlisted ENCODING preserved
          (is (equal "Lavf62.12.101" (tag file "ENCODING")))
          ;; Audio Data Object unchanged and File Properties File Size updated
          (let ((updated (file-octets path)))
            (is (equalp (test-asf-data-slice orig) (test-asf-data-slice updated)))
            (is (= (length updated) (test-asf-file-properties-size updated))))
          ;; Repeated patch is a byte-for-byte no-op
          (asf-test-noop path patch)
          ;; Delete TITLE and DATE: both CD and any ECD aliases are cleared
          (multiple-value-bind (file2 changed2)
              (tagsmith:update-tags path '(("TITLE") ("DATE") ("COMMENT")))
            (is (eq t changed2))
            (is (null (tag file2 "TITLE")))
            (is (null (tag file2 "DATE")))
            (is (null (tag file2 "COMMENT")))
            (is (equal "Aphex Twin" (tag file2 "ARTIST")))
            (is (equal "Lavf62.12.101" (tag file2 "ENCODING")))
            (asf-test-noop path '(("TITLE") ("DATE") ("COMMENT")))))))))

(test asf-write-wma1-and-tagless
  (multiple-value-bind (fp sp cl data) (test-asf-base-parts)
    ;; Patch StreamProperties wFormatTag to #x0160 (WMA1)
    (let ((sp-wma1 (copy-seq sp)))
      (replace sp-wma1 (u16le #x0160) :start1 (+ 24 54))
      (let ((tagless (test-asf-rebuild (list fp sp-wma1 cl) data)))
        (with-temporary-file (path tagless :type "wma")
          (let ((initial (read-audio-file path)))
            (is (eq :wma1 (tagsmith:audio-file-codec initial)))
            (is (null (tagsmith:audio-file-tags initial))))
          ;; Add CD + ECD + multi-value MLO (creating CD, ECD, HeaderExt + MLO from scratch)
          (let ((patch '(("TITLE" "WMA1 Track")
                         ("ALBUM" "WMA1 Album")
                         ("GENRE" "Ambient" "Electronic"))))
            (multiple-value-bind (file changed) (tagsmith:update-tags path patch)
              (is (eq t changed))
              (is (eq :wma1 (tagsmith:audio-file-codec file)))
              (is (equal '("WMA1 Track") (tag-values file "TITLE")))
              (is (equal '("WMA1 Album") (tag-values file "ALBUM")))
              (is (equal '("Ambient" "Electronic") (tag-values file "GENRE")))
              (is (equalp data (test-asf-data-slice (file-octets path))))
              (asf-test-noop path patch))
            ;; Delete all tags back to empty
            (multiple-value-bind (file2 changed2)
                (tagsmith:update-tags path '(("TITLE") ("ALBUM") ("GENRE")))
              (is (eq t changed2))
              (is (null (tagsmith:audio-file-tags file2)))
              (is (equalp data (test-asf-data-slice (file-octets path))))
              (asf-test-noop path '(("TITLE") ("ALBUM") ("GENRE"))))))))))

(test asf-write-multivalue-and-long-text
  (let ((orig (file-octets (fixture "wma.wma"))))
    (with-temporary-file (path orig :type "wma")
      (let* ((long-lyrics (make-string 40000 :initial-element #\L))
             (patch `(("GENRE" "Ambient" "Electronic" "IDM")
                      ("CUSTOM_MULTI" "First" "Second")
                      ("LYRICS" ,long-lyrics))))
        (multiple-value-bind (file changed) (tagsmith:update-tags path patch)
          (is (eq t changed))
          (is (equal '("Ambient" "Electronic" "IDM") (tag-values file "GENRE")))
          (is (equal '("First" "Second") (tag-values file "CUSTOM_MULTI")))
          (is (equal long-lyrics (tag file "LYRICS")))
          (is (equal "Tïtle" (tag file "TITLE")))
          (is (equalp (test-asf-data-slice orig) (test-asf-data-slice (file-octets path))))
          (asf-test-noop path patch))
        ;; Shrink multi-value GENRE and long LYRICS back to single short values (moves to ECD)
        (let ((shrink '(("GENRE" "Jazz") ("CUSTOM_MULTI") ("LYRICS" "Short"))))
          (multiple-value-bind (file2 changed2) (tagsmith:update-tags path shrink)
            (is (eq t changed2))
            (is (equal '("Jazz") (tag-values file2 "GENRE")))
            (is (null (tag-values file2 "CUSTOM_MULTI")))
            (is (equal '("Short") (tag-values file2 "LYRICS")))
            (asf-test-noop path shrink)))))))

(test asf-write-all-storages-and-preservation
  (multiple-value-bind (fp sp cl data) (test-asf-base-parts)
    (let* ((png (octets 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 1 2 3 4))
           (unknown-hdr (test-asf-obj "11111111-2222-3333-4444-555555555555" (octets 1 2 3 4 5)))
           (unknown-ext (test-asf-obj "22222222-3333-4444-5555-666666666666" (octets 9 8 7 6)))
           (cd1 (test-asf-cd :title "Current" :artist "Preferred Artist" :rating "5 Stars"))
           (cd2 (test-asf-cd :title "Duplicate CD Title" :copyright "Keep Copy"))
           (ecd (test-asf-ecd
                 (list (test-asf-ecd-item "title" 0 (test-asf-utf16z "Stale ECD Title"))
                       (test-asf-ecd-item "Author" 0 (test-asf-utf16z "Hidden Artist"))
                       (test-asf-ecd-item "WM/TrackNumber" 3 (u32le 7))
                       (test-asf-ecd-item "IsVBR" 2 (u32le 1))
                       (test-asf-ecd-item "WM/UnknownFlag" 3 (u32le 42))
                       (test-asf-ecd-item "CUSTOM_BIN" 1 (octets #xde #xad #xbe #xef))
                       (test-asf-ecd-item "WM/Picture" 1 (test-asf-picture-bytes png :desc "ECD Cover")))))
           (meta (test-asf-metadata
                  (list (test-asf-meta-item "Title" 0 (test-asf-utf16z "Stale Meta Title") :stream 1)
                        (test-asf-meta-item "WM/Composer" 0 (test-asf-utf16z "Meta Composer") :stream 1))))
           (mlo (test-asf-metadata
                 (list (test-asf-meta-item "WM/Genre" 0 (test-asf-utf16z "Stale Genre") :lang 1)
                       (test-asf-meta-item "WM/Lyrics" 0 (test-asf-utf16z "Keep Lyrics") :lang 1)
                       (test-asf-meta-item "WM/Picture" 1 (test-asf-picture-bytes png :desc "MLO Cover")))
                 t))
           (hext (test-asf-header-ext (list unknown-ext meta mlo)))
           ;; Place HeaderExtension BEFORE ContentDescription and ECD to test priority independence
           (bytes (test-asf-rebuild (list fp sp cl unknown-hdr hext cd1 cd2 ecd) data)))
      (with-temporary-file (path bytes :type "wma")
        ;; Already-matching DWORD TRACKNUMBER=7 is a no-op
        (asf-test-noop path '(("TRACKNUMBER" "7")))
        ;; Preferred TITLE is "Stale Meta Title" (since hext is first!), setting TITLE to "Stale Meta Title"
        ;; is NOT a no-op because CD1 ("Current"), CD2 ("Duplicate CD Title"), ECD ("Stale ECD Title") disagree!
        (multiple-value-bind (f0 ch0) (tagsmith:update-tags path '(("TITLE" "Current")))
          (is (eq t ch0))
          (is (equal '("Current") (tag-values f0 "TITLE")))
          ;; Hidden/unlisted properties preserved
          (is (equal "Preferred Artist" (tag f0 "ARTIST")))
          (is (equal "Keep Copy" (tag f0 "COPYRIGHT")))
          (is (equal "Meta Composer" (tag f0 "COMPOSER")))
          (is (equal "Keep Lyrics" (tag f0 "LYRICS")))
          (is (equal "7" (tag f0 "TRACKNUMBER")))
          ;; Both pictures preserved with valid offsets in returned snapshot
          (is (= 2 (length (tagsmith:audio-file-pictures f0))))
          (dolist (pic (tagsmith:audio-file-pictures f0))
            (is (equalp png (tagsmith:read-picture-data f0 pic))))
          (asf-test-noop path '(("TITLE" "Current"))))
        ;; Delete TITLE: removes every copy, preserves Rating in CD1, preserves unknown objects & typed attrs
        (multiple-value-bind (f1 ch1) (tagsmith:update-tags path '(("TITLE") ("TRACKNUMBER" "9/12") ("GENRE" "Dub")))
          (is (eq t ch1))
          (is (null (tag f1 "TITLE")))
          (is (equal "9/12" (tag f1 "TRACKNUMBER")))
          (is (equal '("Dub") (tag-values f1 "GENRE")))
          (is (equal "Preferred Artist" (tag f1 "ARTIST")))
          (is (equal "Keep Copy" (tag f1 "COPYRIGHT")))
          (is (equal "Meta Composer" (tag f1 "COMPOSER")))
          (is (equal "Keep Lyrics" (tag f1 "LYRICS")))
          (is (= 2 (length (tagsmith:audio-file-pictures f1))))
          (dolist (pic (tagsmith:audio-file-pictures f1))
            (is (equalp png (tagsmith:read-picture-data f1 pic))))
          ;; Verify raw Rating, unknown header/ext objects, IsVBR, WM/UnknownFlag, CUSTOM_BIN survived
          (let ((raw (file-octets path)))
            (is (not (null (search (test-asf-utf16z "5 Stars") raw))))
            (is (not (null (search unknown-hdr raw))))
            (is (not (null (search unknown-ext raw))))
            (is (not (null (search (test-asf-utf16z "IsVBR") raw))))
            (is (not (null (search (test-asf-utf16z "WM/UnknownFlag") raw))))
            (is (not (null (search (octets #xde #xad #xbe #xef) raw))))
            (is (equalp data (test-asf-data-slice raw))))
          ;; Binary CUSTOM_BIN is not targeted by editing/deleting CUSTOM_BIN text property
          (asf-test-noop path '(("CUSTOM_BIN"))))))))

(test asf-write-padding-and-index-objects
  (multiple-value-bind (fp sp cl data) (test-asf-base-parts)
    (let* ((index-obj (test-asf-obj "D6E229D3-35DA-11D1-9034-00A0C90349BE" (zeros 40)))
           (simple-idx (test-asf-obj "33000890-E5B1-11CF-89F4-00A0C90349CB" (zeros 52)))
           (tail (octets data index-obj simple-idx))
           (cd (test-asf-cd :title "Start"))
           (pad (test-asf-padding 1024))
           ;; Also give it a stale FileProperties.FileSize initially (like real TagLib C++ edited files)
           (bytes (test-asf-rebuild (list fp sp cl cd pad) tail :file-size 12345)))
      (with-temporary-file (path bytes :type "wma")
        ;; No-op leaves stale FileProperties untouched (byte-for-byte no-op)
        (asf-test-noop path '(("TITLE" "Start")))
        (let ((orig-hdr-size (tagsmith::u64le bytes 16)))
          ;; Small edit fits inside 1024-byte padding -> Header size and Data offset UNCHANGED!
          (multiple-value-bind (f1 ch1)
              (tagsmith:update-tags path '(("TITLE" "Updated Inside Padding") ("ALBUM" "Padded Album")))
            (is (eq t ch1))
            (is (equal "Updated Inside Padding" (tag f1 "TITLE")))
            (is (equal "Padded Album" (tag f1 "ALBUM")))
            (let ((out1 (file-octets path)))
              (is (= orig-hdr-size (tagsmith::u64le out1 16)))
              (is (= (length bytes) (length out1)))
              (is (= (length out1) (test-asf-file-properties-size out1)))
              (is (equalp tail (test-asf-data-slice out1)))))
          ;; Large edit exceeds padding -> drops padding, grows header, updates FileSize, preserves Data + Indexes
          (let ((big (make-string 2000 :initial-element #\A)))
            (multiple-value-bind (f2 ch2)
                (tagsmith:update-tags path `(("COMMENT" ,big)))
              (is (eq t ch2))
              (is (equal big (tag f2 "COMMENT")))
              (let ((out2 (file-octets path)))
                (is (> (tagsmith::u64le out2 16) orig-hdr-size))
                (is (= (length out2) (test-asf-file-properties-size out2)))
                (is (equalp tail (test-asf-data-slice out2)))))))))))

(test asf-write-header-ext-padding-and-exact-fit
  (multiple-value-bind (fp sp cl data) (test-asf-base-parts)
    (let* ((hext (test-asf-header-ext (list (test-asf-padding 512))))
           (bytes (test-asf-rebuild (list fp sp cl hext) data))
           (orig-hdr-size (tagsmith::u64le bytes 16)))
      (with-temporary-file (path bytes :type "wma")
        ;; Multi-value GENRE fits inside Header Extension's 512-byte padding -> Header size UNCHANGED!
        (multiple-value-bind (f1 ch1)
            (tagsmith:update-tags path '(("GENRE" "Ambient" "Electronic")))
          (is (eq t ch1))
          (is (equal '("Ambient" "Electronic") (tag-values f1 "GENRE")))
          (let ((out1 (file-octets path)))
            (is (= orig-hdr-size (tagsmith::u64le out1 16)))
            (is (equalp data (test-asf-data-slice out1))))))
      ;; Exact-fit top-level padding (delta == P drops Padding without moving Data Object)
      ;; Adding CD with TITLE="AB" costs 34 + 6 = 40 bytes; give it 40 bytes of Padding!
      (let* ((exact-bytes (test-asf-rebuild (list fp sp cl (test-asf-padding 40)) data))
             (exact-hdr (tagsmith::u64le exact-bytes 16)))
        (with-temporary-file (path exact-bytes :type "wma")
          (multiple-value-bind (f2 ch2) (tagsmith:update-tags path '(("TITLE" "AB")))
            (is (eq t ch2))
            (is (equal "AB" (tag f2 "TITLE")))
            (let ((out2 (file-octets path)))
              (is (= exact-hdr (tagsmith::u64le out2 16)))
              (is (equalp data (test-asf-data-slice out2)))))))
      ;; 1..23-byte leftover padding (e.g. 50-byte Padding, 40-byte CD -> 10-byte leftover):
      ;; drops padding and resizes Header cleanly instead of refusing!
      (let ((tight-bytes (test-asf-rebuild (list fp sp cl (test-asf-padding 50)) data)))
        (with-temporary-file (path tight-bytes :type "wma")
          (multiple-value-bind (f3 ch3) (tagsmith:update-tags path '(("TITLE" "AB")))
            (is (eq t ch3))
            (is (equal "AB" (tag f3 "TITLE")))
            (let ((out3 (file-octets path)))
              (is (= (length out3) (test-asf-file-properties-size out3)))
              (is (equalp data (test-asf-data-slice out3)))))))
      ;; Small shrinkage absorbed into padding; large shrinkage (> 4096) shrinks file
      (let* ((cd-big (test-asf-cd :title "Keep" :comment (make-string 5000 :initial-element #\Z)))
             (padded-big (test-asf-rebuild (list fp sp cl cd-big (test-asf-padding 100)) data)))
        (with-temporary-file (path padded-big :type "wma")
          (multiple-value-bind (f4 ch4) (tagsmith:update-tags path '(("COMMENT")))
            (is (eq t ch4))
            (is (null (tag f4 "COMMENT")))
            (let ((out4 (file-octets path)))
              (is (< (length out4) (- (length padded-big) 9000)))
              (is (= (length out4) (test-asf-file-properties-size out4)))
              (is (equalp data (test-asf-data-slice out4))))))))))

(test asf-write-refusals-and-malformed
  (multiple-value-bind (fp sp cl data) (test-asf-base-parts)
    (let ((valid (file-octets (fixture "wma.wma"))))
      ;; Multi-value Content Description fields refused (including atomic multi-key patch)
      (dolist (key '("TITLE" "ARTIST" "COPYRIGHT" "COMMENT"))
        (asf-test-refusal 'tagsmith:unsupported-tag-update valid
                          `(("ALBUM" "Should Not Commit") (,key "One" "Two"))))
      ;; Over-limit Content Description value (> 65534 bytes UTF-16LE including NUL)
      (asf-test-refusal 'tagsmith:unsupported-tag-update valid
                        `(("TITLE" ,(make-string 32767 :initial-element #\X))))
      ;; Unrepresentable custom keys and Unicode noncharacters
      (dolist (bad-key '("WM/CUSTOM" "FOO/BAR" " LEADING" "TRAILING " "MUSICBRAINZ ALBUM ID"))
        (asf-test-refusal 'tagsmith:unsupported-tag-update valid
                          `(("ALBUM" "Nope") (,bad-key "Value"))))
      (when (code-char #xfdd0)
        (asf-test-refusal 'tagsmith:unsupported-tag-update valid
                          `(("TITLE" ,(string (code-char #xfdd0))))))
      (when (code-char #xfffe)
        (asf-test-refusal 'tagsmith:unsupported-tag-update valid
                          `(("ALBUM" ,(string (code-char #xfffe))))))
      ;; Non-audio (video) stream refused
      (let ((sp-vid (copy-seq sp)))
        (replace sp-vid (tagsmith::guid "BC19EFC0-5B4D-11CF-A8FD-00805F5C442B") :start1 24)
        (asf-test-refusal 'tagsmith:unsupported-tag-update
                          (test-asf-rebuild (list fp sp-vid cl) data)
                          '(("TITLE" "X"))))
      ;; WMA1, WMA2, WMA Pro, WMA Lossless, and WMA Voice are writable
      (dolist (spec '((#x0160 :wma1) (#x0161 :wma2) (#x0162 :wma-pro) (#x0163 :wma-lossless) (#x000a :wma-voice)))
        (destructuring-bind (codec expected) spec
          (let ((sp2 (copy-seq sp)))
            (replace sp2 (u16le codec) :start1 (+ 24 54))
            (with-temporary-file (path (test-asf-rebuild (list fp sp2 cl) data) :type "wma")
              (let ((patch '(("TITLE" "Codec Title") ("GENRE" "One" "Two"))))
                (multiple-value-bind (file changed) (tagsmith:update-tags path patch)
                  (is (eq t changed))
                  (is (eq expected (tagsmith:audio-file-codec file)))
                  (is (equal "Codec Title" (tag file "TITLE")))
                  (is (equal '("One" "Two") (tag-values file "GENRE"))))
                (let ((out (file-octets path)))
                  (is (= (length out) (test-asf-file-properties-size out)))
                  (is (equalp data (test-asf-data-slice out))))
                (asf-test-noop path patch))))))
      ;; Unqualified non-WMA ASF audio codec refused
      (let ((sp2 (copy-seq sp)))
        (replace sp2 (u16le #x0001) :start1 (+ 24 54))
        (asf-test-refusal 'tagsmith:unsupported-tag-update
                          (test-asf-rebuild (list fp sp2 cl) data)
                          '(("TITLE" "X"))))
      ;; Multi-stream ASF refused
      (asf-test-refusal 'tagsmith:unsupported-tag-update
                        (test-asf-rebuild (list fp sp sp cl) data)
                        '(("TITLE" "X")))
      ;; Encrypted content flag in StreamProperties refused
      (let ((sp-enc (copy-seq sp)))
        (replace sp-enc (u16le #x8001) :start1 (+ 24 48))
        (asf-test-refusal 'tagsmith:unsupported-tag-update
                          (test-asf-rebuild (list fp sp-enc cl) data)
                          '(("TITLE" "X"))))
      ;; DRM / Encryption / Signature objects in Header and Header Extension refused
      (dolist (drm-guid '("2211B3FB-BD23-11D2-B4B7-00A0C955FC6E"
                          "298AE614-2622-4C17-B935-DAE07EE9289C"
                          "2211B3FC-BD23-11D2-B4B7-00A0C955FC6E"))
        (asf-test-refusal 'tagsmith:unsupported-tag-update
                          (test-asf-rebuild (list fp sp cl (test-asf-obj drm-guid (zeros 8))) data)
                          '(("TITLE" "X"))))
      (asf-test-refusal 'tagsmith:unsupported-tag-update
                        (test-asf-rebuild (list fp sp cl
                                                (test-asf-header-ext
                                                 (list (test-asf-obj "43058533-6981-49E6-9B74-AD12CB86D58C"
                                                                     (zeros 8)))))
                                          data)
                        '(("TITLE" "X")))
      ;; Broadcast flag (bit 0) in FileProperties refused
      (let ((fp-bc (copy-seq fp)))
        (replace fp-bc (u32le 3) :start1 (+ 24 64))
        (asf-test-refusal 'tagsmith:unsupported-tag-update
                          (test-asf-rebuild (list fp-bc sp cl) data)
                          '(("TITLE" "X"))))
      ;; Unknown top-level object after Data Object refused
      (asf-test-refusal 'tagsmith:unsupported-tag-update
                        (test-asf-rebuild (list fp sp cl)
                                          (octets data (test-asf-obj "99999999-8888-7777-6666-555555555555" (zeros 8))))
                        '(("TITLE" "X")))
      ;; Malformed: trailing garbage after Data Object
      (asf-test-refusal 'tagsmith:malformed-file
                        (octets valid (octets 1 2 3 4))
                        '(("TITLE" "X")))
      ;; Malformed: bad Header reserved bytes
      (asf-test-refusal 'tagsmith:malformed-file
                        (test-asf-rebuild (list fp sp cl) data :reserved1 9)
                        '(("TITLE" "X")))
      ;; Malformed: truncated Content Description (declared lengths exceed object body)
      (let ((bad-cd (test-asf-obj "75B22633-668E-11CF-A6D9-00AA0062CE6C"
                                  (octets (u16le 100) (u16le 0) (u16le 0) (u16le 0) (u16le 0)))))
        (asf-test-refusal 'tagsmith:malformed-file
                          (test-asf-rebuild (list fp sp cl bad-cd) data)
                          '(("TITLE" "X"))))
      ;; Malformed: Header Extension data-size mismatch
      (let ((bad-ext (test-asf-obj "5FBF03B5-A92E-11CF-8EE3-00C00C205365"
                                   (octets (tagsmith::guid "ABD3D211-A9BA-11CF-8EE6-00C00C205365")
                                           (u16le 6) (u32le 4) (zeros 8)))))
        (asf-test-refusal 'tagsmith:malformed-file
                          (test-asf-rebuild (list fp sp cl bad-ext) data)
                          '(("TITLE" "X"))))
      ;; Malformed: missing FileProperties, missing StreamProperties, missing Data Object,
      ;; truncated ECD, truncated Metadata
      (asf-test-refusal 'tagsmith:malformed-file
                        (test-asf-rebuild (list sp cl) data)
                        '(("TITLE" "X")))
      (asf-test-refusal 'tagsmith:malformed-file
                        (test-asf-rebuild (list fp cl) data)
                        '(("TITLE" "X")))
      (asf-test-refusal 'tagsmith:malformed-file
                        (test-asf-rebuild (list fp sp cl) (octets))
                        '(("TITLE" "X")))
      (asf-test-refusal 'tagsmith:malformed-file
                        (test-asf-rebuild (list fp sp cl
                                                (test-asf-obj "D2D0A440-E307-11D2-97F0-00A0C95EA850"
                                                              (octets (u16le 1) (u16le 100))))
                                          data)
                        '(("TITLE" "X")))
      (asf-test-refusal 'tagsmith:malformed-file
                        (test-asf-rebuild (list fp sp cl
                                                (test-asf-header-ext
                                                 (list (test-asf-obj "C5F8CBEA-5BAF-4877-8467-AA8C44FA4CCA"
                                                                     (octets (u16le 1) (zeros 6))))))
                                          data)
                        '(("TITLE" "X"))))))

(test asf-write-failure-and-stale-source
  (let ((orig (file-octets (fixture "wma.wma"))))
    ;; Staging failures (:copy, :close, :snapshot) leave original untouched and clean up candidate
    (dolist (fail-stage '(:copy :close :snapshot))
      (with-temporary-file (path orig :type "wma")
        (let ((seen-candidate nil))
          (let ((tagsmith::*tag-update-checkpoint*
                  (lambda (stage candidate)
                    (when (eq stage fail-stage)
                      (setf seen-candidate candidate)
                      (error 'file-error :pathname path)))))
            (signals file-error (tagsmith:update-tags path '(("TITLE" "Failed Staging"))))
            (is (equalp orig (file-octets path)))
            (when seen-candidate
              (is (null (probe-file seen-candidate))))))))
    ;; Stale source check signals tag-update-conflict
    (with-temporary-file (path orig :type "wma")
      (let ((tagsmith::*tag-update-checkpoint*
              (lambda (stage &rest _)
                (declare (ignore _))
                (when (eq stage :rename)
                  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                            :if-exists :append)
                    (write-byte 0 out))))))
        (signals tagsmith:tag-update-conflict (tagsmith:update-tags path '(("TITLE" "Stale"))))))
    ;; Publication failure reports surviving candidate via tag-update-publication-error
    (with-temporary-file (path orig :type "wma")
      (let ((candidate nil)
            (tagsmith::*tag-update-checkpoint*
              (lambda (stage &rest _)
                (declare (ignore _))
                (when (eq stage :publish)
                  (error 'file-error :pathname path)))))
        (handler-case (tagsmith:update-tags path '(("TITLE" "Pub Fail")))
          (tagsmith:tag-update-publication-error (c)
            (setf candidate (tagsmith:tag-update-publication-candidate c))))
        (is (not (null candidate)))
        (when (and candidate (probe-file candidate))
          (is (equal "Pub Fail" (tag (read-audio-file candidate) "TITLE")))
          (delete-file candidate))))))
