(in-package #:tagsmith)

(defun plan-tag-update (source stream-start file patch
                        &optional pictures pictures-supplied-p upgrade-id3v2)
  (case (audio-file-container file)
    (:flac (plan-flac-tag-update source stream-start file patch pictures pictures-supplied-p upgrade-id3v2))
    (:ogg (plan-ogg-tag-update source patch pictures pictures-supplied-p))
    (:mpeg (plan-mpeg-tag-update source stream-start patch pictures pictures-supplied-p upgrade-id3v2))
    (:adts (plan-adts-tag-update source stream-start patch pictures pictures-supplied-p upgrade-id3v2))
    (:tta (plan-tta-tag-update source stream-start patch pictures pictures-supplied-p upgrade-id3v2))
    (:mp4 (plan-mp4-tag-update source file patch pictures pictures-supplied-p))
    ((:wavpack :ape :mpc)
     (plan-ape-tagged-update source stream-start file patch pictures pictures-supplied-p upgrade-id3v2))
    (:wav (plan-wav-tag-update source file patch pictures pictures-supplied-p upgrade-id3v2))
    (:aiff (plan-aiff-tag-update source file patch pictures pictures-supplied-p upgrade-id3v2))
    (:caf (plan-caf-tag-update source file patch pictures pictures-supplied-p upgrade-id3v2))
    (:dsf (plan-dsf-tag-update source file patch pictures pictures-supplied-p upgrade-id3v2))
    (:dff (plan-dff-tag-update source file patch pictures pictures-supplied-p upgrade-id3v2))
    (:asf (plan-asf-tag-update source file patch pictures pictures-supplied-p))
    ((:matroska :webm) (plan-matroska-tag-update source file patch pictures pictures-supplied-p))
    (otherwise
     (let ((changes (property-patch-changes (audio-file-tags file) patch)))
       (when (or changes pictures-supplied-p)
         (unsupported-update (format nil "Writing ~A tags is not supported" (audio-file-container file))
                             (if changes (caar changes) "PICTURE")))))))

(defun update-tags (path patch &key (pictures nil pictures-supplied-p) (upgrade-id3v2 nil)
                                 (drop-obsolete-id3v2-frames nil) (best-effort-dates nil)
                                 (drop-overwritten-id3v2-frames nil) (drop-unusable-id3v2-frames nil)
                                 output (output-if-exists :error) on-write)
  "Edit each named property across all stored tag representations, including hidden copies.
Entries without values delete every occurrence. Preserve all unrelated properties and records.
When PICTURES is supplied, also replace embedded artwork across all recognized storages (NIL
removes all artwork) in the same atomic replacement; omitting :PICTURES leaves artwork untouched.
UPGRADE-ID3V2 controls handling of existing ID3v2.2/v2.3 tags: NIL (default) preserves their version,
:IF-NEEDED upgrades existing ID3v2.2/v2.3 tags to ID3v2.4 only when the patch or artwork requires
ID3v2.4, and T always upgrades existing ID3v2.2/v2.3 tags to ID3v2.4 (including when PATCH is NIL).
When DROP-OBSOLETE-ID3V2-FRAMES is T (default NIL), obsolete non-upgradable ID3v2.2/v2.3 frames
removed by ID3v2.4 (EQU, RVA, LNK, TRD, TSI; EQUA, RVAD, TRDA, TSIZ) are dropped during an upgrade
instead of refusing the update; encrypted and unknown frames are still refused.
When BEST-EFFORT-DATES is T (default NIL), an upgrade makes the best of dates that contradict each other or
are wrong, and drops what is left of them, instead of refusing the update: see BEST-EFFORT-DATE.
When DROP-OVERWRITTEN-ID3V2-FRAMES is T (default NIL), what an older, longer ID3v2.3 or 2.4 tag has left in the empty space
of the present one is dropped instead of refusing the update, if it says nothing else: see OVERWRITTEN-ID3V2-FRAMES-P.
When DROP-UNUSABLE-ID3V2-FRAMES is T (default NIL), ID3v2 frames that can't be carried over are dropped instead of refusing the
update: see WITHOUT-UNUSABLE-ID3V2-FRAMES. In an upgrade that goes for unknown ID3v2.2 frames too.
When OUTPUT is supplied, stages and publishes the updated file to OUTPUT instead of overwriting PATH
(leaving PATH untouched); OUTPUT-IF-EXISTS (:ERROR default or :SUPERSEDE) controls collisions at OUTPUT.
When ON-WRITE is supplied, invokes (FUNCALL ON-WRITE OCTETS START END) for each chunk written to the
staged file, enabling zero-extra-read hashing while streaming.
Return a fresh READ-AUDIO-FILE snapshot and whether a replacement was published. The caller must
control the file and directory."
  (let ((*tag-update-path* (or output path))
        (*drop-obsolete-id3v2-frames* drop-obsolete-id3v2-frames)
        (*best-effort-dates* best-effort-dates)
        (*drop-overwritten-id3v2-frames* drop-overwritten-id3v2-frames)
        (*drop-unusable-id3v2-frames* drop-unusable-id3v2-frames))
    (handler-bind ((malformed-file (lambda (condition)
                                     (unless (malformed-file-path condition)
                                       (setf (malformed-file-path condition) path)))))
      (check-tag-patch patch)
      (check-upgrade-id3v2-option upgrade-id3v2)
      (check-drop-obsolete-id3v2-frames-option drop-obsolete-id3v2-frames)
      (check-best-effort-dates-option best-effort-dates)
      (check-drop-overwritten-id3v2-frames-option drop-overwritten-id3v2-frames)
      (check-drop-unusable-id3v2-frames-option drop-unusable-id3v2-frames)
      (unless (member output-if-exists '(:error :supersede))
        (unsupported-update "Invalid :output-if-exists option; expected :ERROR or :SUPERSEDE"))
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
             (flet ((plan-with (upgrade-flag)
                      (and (or patch pictures-supplied-p upgrade-flag)
                           (plan-tag-update source stream-start file patch
                                            normalized-pictures pictures-supplied-p
                                            upgrade-flag))))
               (let ((segments
                       (if (eq upgrade-id3v2 :if-needed)
                           (let ((result (block try-preserve
                                           (let ((*id3v2-version-upgrade-retry*
                                                   (lambda () (return-from try-preserve :retry))))
                                             (plan-with nil)))))
                             (if (eq result :retry)
                                 (plan-with t)
                                 result))
                           (plan-with (eq upgrade-id3v2 t)))))
                 (if segments (funcall stage segments) file)))))
         :output output
         :output-if-exists output-if-exists
         :on-write on-write)))))

(defun update-pictures (path pictures &key (upgrade-id3v2 nil) (drop-obsolete-id3v2-frames nil)
                                      (best-effort-dates nil) (drop-overwritten-id3v2-frames nil)
                                      (drop-unusable-id3v2-frames nil)
                                      output (output-if-exists :error) on-write)
  "Replace embedded artwork across all stored tag representations with PICTURES (a list of
PICTURE structs, or NIL to remove all artwork). Preserve all text tags, unknown metadata, and
encoded audio. UPGRADE-ID3V2 accepts NIL (default), :IF-NEEDED, or T. Return a fresh
READ-AUDIO-FILE snapshot and whether a replacement was published."
  (update-tags path nil :pictures pictures :upgrade-id3v2 upgrade-id3v2
                        :drop-obsolete-id3v2-frames drop-obsolete-id3v2-frames
                        :best-effort-dates best-effort-dates
                        :drop-overwritten-id3v2-frames drop-overwritten-id3v2-frames
                        :drop-unusable-id3v2-frames drop-unusable-id3v2-frames
                        :output output :output-if-exists output-if-exists :on-write on-write))
