(defpackage #:tagsmith
  (:use #:cl)
  (:export
   ;; What can be read and written
   #:*supported-formats*
   ;; Reading
   #:read-audio-file
   #:read-audio-octets
   #:read-audio-stream
   #:audio-file-p
   ;; Conditions
   #:tagsmith-error
   #:malformed-file
   #:malformed-file-path
   #:malformed-file-reason
   #:tag-update-error
   #:tag-update-error-path
   #:tag-update-error-reason
   #:tag-update-error-key
   #:unsupported-tag-update
   #:tag-update-conflict
   #:tag-update-publication-error
   #:tag-update-publication-candidate
   #:update-tags
   #:update-pictures
   ;; What a file is
   #:audio-file-path
   #:audio-file-container
   #:audio-file-codec
   #:audio-file-lossless-p
   #:audio-file-sample-rate
   #:audio-file-channels
   #:audio-file-bits-per-sample
   #:audio-file-duration
   #:audio-file-bit-rate
   #:audio-file-vbr-p
   #:audio-file-vbr-quality
   #:audio-file-encoder
   #:audio-file-tags
   #:audio-file-pictures
   #:audio-file-chapters
   #:audio-file-id3v2-versions
   ;; Tags
   #:tag
   #:tag-values
   #:track-number
   #:track-total
   #:disc-number
   #:disc-total
   ;; Pictures
   #:picture
   #:picture-p
   #:make-picture
   #:picture-type
   #:picture-mime-type
   #:picture-description
   #:picture-offset
   #:picture-size
   #:read-picture-data
   ;; Chapters
   #:chapter
   #:chapter-p
   #:chapter-title
   #:chapter-start-time
   #:chapter-end-time))
