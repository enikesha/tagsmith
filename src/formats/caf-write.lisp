;;; Apple CAF (Core Audio Format 1.0) container writer (text tags in 'info'/'id3 ' and artwork in 'id3 ').
(in-package #:tagsmith)

(defstruct (caf-raw-chunk (:constructor make-caf-raw-chunk (id header-start start end unbounded-p)))
  (id "" :type string)
  (header-start 0 :type index)
  (start 0 :type index)
  (end 0 :type index)
  (unbounded-p nil))

(defun caf-id3-chunk-p (chunk)
  (member (caf-raw-chunk-id chunk) '("id3 " "ID3 ") :test #'string=))

(defun strict-caf-chunks (source)
  "Validate CAF 1.0 header and walk all chunks strictly to EOF."
  (let* ((limit (source-size source))
         (header (read-octets source 0 8)))
    (unless (octets-equal-p header 0 "caff")
      (malformed "Invalid CAF header"))
    (unless (= (u16be header 4) 1)
      (malformed "Unsupported CAF version ~D" (u16be header 4)))
    (let ((offset 8)
          (chunks nil))
      (loop while (< offset limit)
            do (when (> (+ offset 12) limit)
                 (malformed "Truncated CAF chunk header at ~D" offset))
               (let* ((chead (read-octets source offset 12))
                      (cid (latin-1-text chead 0 4))
                      (raw-size (s64be chead 4))
                      (content (+ offset 12))
                      (unbounded-p (and (string= cid "data") (= raw-size -1))))
                 (when (and (< raw-size 0) (not unbounded-p))
                   (malformed "Negative size ~D on CAF chunk ~S" raw-size cid))
                 (let ((content-end (if unbounded-p limit (+ content raw-size))))
                   (when (> content-end limit)
                     (malformed "Truncated CAF chunk ~S at ~D" cid offset))
                   (push (make-caf-raw-chunk cid offset content content-end unbounded-p) chunks)
                   (setf offset content-end))))
      (setf chunks (nreverse chunks))
      (unless (and chunks (string= (caf-raw-chunk-id (first chunks)) "desc")
                   (>= (- (caf-raw-chunk-end (first chunks)) (caf-raw-chunk-start (first chunks))) 32))
        (malformed "CAF file must begin with a valid 32-byte 'desc' chunk"))
      (let ((data (find "data" chunks :key #'caf-raw-chunk-id :test #'string=)))
        (unless (and data (>= (- (caf-raw-chunk-end data) (caf-raw-chunk-start data)) 4))
          (malformed "CAF file is missing a valid 'data' chunk"))
        (values chunks data)))))

(defun plan-caf-tag-update (source file patch
                            &optional pictures pictures-supplied-p upgrade-id3v2)
  (declare (ignore file))
  (multiple-value-bind (chunks data-chunk) (strict-caf-chunks source)
    (let* ((info-entries (loop for chunk in chunks
                               when (string= (caf-raw-chunk-id chunk) "info")
                                 collect (cons chunk
                                               (parse-caf-info-octets
                                                (read-octets source (caf-raw-chunk-start chunk)
                                                             (- (caf-raw-chunk-end chunk)
                                                                (caf-raw-chunk-start chunk)))
                                                :strict t))))
           (id3-chunks (remove-if-not #'caf-id3-chunk-p chunks))
           ;; Keys that can stay in 'info' stay; multi-value or non-info keys are cleared from 'info'
           ;; and routed to 'id3 '.
           (info-patch (loop for entry in patch
                             collect (if (and (cdr entry) (caf-info-representable-p (car entry) (cdr entry)))
                                         entry
                                         (list (car entry)))))
           (info-additions nil)
           (id3-additions nil)
           (replacements nil)
           (insert-before-data nil))
      (dolist (entry patch)
        (let* ((key (car entry))
               (values (cdr entry))
               (in-info (some (lambda (pair) (caf-info-has-key-p (cdr pair) key)) info-entries))
               (representable (and values (caf-info-representable-p key values))))
          (when values
            (cond
              ((and in-info representable))
              ((and (not in-info) representable
                    (or info-entries (null id3-chunks)))
               (push entry info-additions))
              (t
               (push entry id3-additions))))))
      (setf info-additions (nreverse info-additions)
            id3-additions (nreverse id3-additions))

      ;; Plan ID3v2 edits/additions and embedded artwork in 'id3 ' chunks
      (multiple-value-bind (region-results created-id3)
          (plan-ordinary-id3v2-regions
           source
           (mapcar (lambda (chunk) (cons (caf-raw-chunk-start chunk) (caf-raw-chunk-end chunk))) id3-chunks)
           patch
           :additions id3-additions
           :pictures pictures
           :pictures-supplied-p pictures-supplied-p
           :upgrade-id3v2 upgrade-id3v2)

        ;; Apply edits to existing 'info' chunks (or create one before 'data' if needed)
        (if info-entries
            (loop for (chunk . records) in info-entries
                  for first-p = t then nil
                  do (multiple-value-bind (changed-p bytes)
                         (edit-caf-info-records records info-patch (when first-p info-additions))
                       (when changed-p
                         (push (source-replacement (caf-raw-chunk-header-start chunk)
                                                   (caf-raw-chunk-end chunk)
                                                   (when bytes (list bytes)))
                               replacements))))
            (when info-additions
              (multiple-value-bind (changed-p bytes)
                  (edit-caf-info-records nil nil info-additions)
                (when (and changed-p bytes)
                  (push bytes insert-before-data)))))

        ;; Apply edits to existing 'id3 ' chunks (or create one before 'data' if needed)
        (let ((used-created nil))
          (loop for chunk in id3-chunks
                for result in region-results
                for start = (caf-raw-chunk-header-start chunk)
                for end = (caf-raw-chunk-end chunk)
                do (cond
                     ((and created-id3 (not used-created)
                           (= (caf-raw-chunk-start chunk) (caf-raw-chunk-end chunk)))
                      (setf used-created t)
                      (push (source-replacement start end
                                                (list (caf-chunk-bytes (caf-raw-chunk-id chunk) created-id3)))
                            replacements))
                     (result
                      (push (source-replacement start end
                                                (when (plusp (length result))
                                                  (list (caf-chunk-bytes (caf-raw-chunk-id chunk) result))))
                            replacements))))
          (when (and created-id3 (not used-created))
            (push (caf-chunk-bytes "id3 " created-id3) insert-before-data)))

        ;; Insert any newly created metadata chunks immediately before 'data' (keeps FFmpeg
        ;; duration exact and leaves unbounded data chunk size -1 intact)
        (when insert-before-data
          (let ((data-start (caf-raw-chunk-header-start data-chunk)))
            (push (source-replacement data-start data-start (nreverse insert-before-data))
                  replacements)))

        (when replacements
          (plan-source-replacements source replacements))))))
