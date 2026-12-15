(in-package #:tagsmith)

(defun plan-tag-update (source stream-start file patch &optional pictures pictures-supplied-p)
  (case (audio-file-container file)
    (:flac (plan-flac-tag-update source stream-start file patch pictures pictures-supplied-p))
    (:ogg (plan-ogg-tag-update source patch pictures pictures-supplied-p))
    (:mpeg (plan-mpeg-tag-update source stream-start patch pictures pictures-supplied-p))
    (:adts (plan-adts-tag-update source stream-start patch pictures pictures-supplied-p))
    (:tta (plan-tta-tag-update source stream-start patch pictures pictures-supplied-p))
    (:mp4 (plan-mp4-tag-update source file patch pictures pictures-supplied-p))
    ((:wavpack :ape :mpc) (plan-ape-tagged-update source stream-start file patch pictures pictures-supplied-p))
    (:wav (plan-wav-tag-update source file patch pictures pictures-supplied-p))
    (:aiff (plan-aiff-tag-update source file patch pictures pictures-supplied-p))
    (:caf (plan-caf-tag-update source file patch pictures pictures-supplied-p))
    (:dsf (plan-dsf-tag-update source file patch pictures pictures-supplied-p))
    (:dff (plan-dff-tag-update source file patch pictures pictures-supplied-p))
    (:asf (plan-asf-tag-update source file patch pictures pictures-supplied-p))
    ((:matroska :webm) (plan-matroska-tag-update source file patch pictures pictures-supplied-p))
    (otherwise
     (let ((changes (property-patch-changes (audio-file-tags file) patch)))
       (when (or changes pictures-supplied-p)
         (unsupported-update (format nil "Writing ~A tags is not supported" (audio-file-container file))
                             (if changes (caar changes) "PICTURE")))))))

(defun update-tags (path patch &key (pictures nil pictures-supplied-p))
  "Edit each named property across all stored tag representations, including hidden copies.
Entries without values delete every occurrence. Preserve all unrelated properties and records.
When PICTURES is supplied, also replace embedded artwork across all recognized storages (NIL
removes all artwork) in the same atomic replacement; omitting :PICTURES leaves artwork untouched.
Return a fresh READ-AUDIO-FILE snapshot and whether a replacement was published. Publication
uses UIOP:RENAME-FILE-OVERWRITING-TARGET. The caller must control the file and directory."
  (let ((*tag-update-path* path))
    (handler-bind ((malformed-file (lambda (condition)
                                     (unless (malformed-file-path condition)
                                       (setf (malformed-file-path condition) path)))))
      (check-tag-patch patch)
      (let ((normalized-pictures (when pictures-supplied-p (normalize-write-pictures pictures))))
        (when (and pictures-supplied-p (assoc "METADATA_BLOCK_PICTURE" patch :test #'equal))
          (unsupported-update "Cannot edit METADATA_BLOCK_PICTURE in both patch and :pictures"
                              "METADATA_BLOCK_PICTURE"))
        (call-with-update-source
         path
         (lambda (source stage)
           (multiple-value-bind (file stream-start)
               (with-audio-read-errors (path) (read-audio-source source path))
             (unless file (unsupported-update "Not a recognized audio file"))
             (let ((segments (and (or patch pictures-supplied-p)
                                  (plan-tag-update source stream-start file patch
                                                   normalized-pictures pictures-supplied-p))))
               (if segments (funcall stage segments) file)))))))))

(defun update-pictures (path pictures)
  "Replace embedded artwork across all stored tag representations with PICTURES (a list of
PICTURE structs, or NIL to remove all artwork). Preserve all text tags, unknown metadata, and
encoded audio. Return a fresh READ-AUDIO-FILE snapshot and whether a replacement was published."
  (update-tags path nil :pictures pictures))
