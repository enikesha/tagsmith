;;; What this library can do with which files, for programs that have to know before they have a file.
(in-package #:tagsmith)

(defparameter *supported-formats*
  (loop for (container . codecs)
          in '((:mpeg :mp3 :mp2 :mp1)
               (:adts :aac)
               (:tta :tta)
               (:flac :flac)
               (:mp4 :aac :alac :mp3)
               (:ogg :vorbis :opus :flac :speex)
               (:wav :pcm :mp3 :mp2 :aac)
               (:aiff :pcm)
               (:caf :pcm :alac :aac :opus :flac :mp3 :mp2 :mp1 :ulaw :alaw :ima4 :ac3 :eac3)
               (:asf :wma1 :wma2 :wma-pro :wma-lossless :wma-voice)
               (:matroska :opus :vorbis :flac :aac :mp3 :mp2 :mp1 :alac :pcm :ac3 :eac3 :dts :wavpack :tta :truehd :mlp)
               (:webm :opus :vorbis)
               (:wavpack :wavpack :dsd)
               (:ape :ape)
               (:mpc :musepack)
               (:dsf :dsd)
               (:dff :dsd))
        append (loop for codec in codecs
                     collect (list :container container :codec codec :reads t :writes t)))
  "The formats that this library knows, each a plist: :CONTAINER and :CODEC as AUDIO-FILE-CONTAINER and AUDIO-FILE-CODEC
answer them, :READS, whether READ-AUDIO-FILE reads its files, and :WRITES, whether UPDATE-TAGS writes their tags. A container
can hold rarer codecs that aren't listed, and a file of a listed format can still be refused for what is wrong with it.")
