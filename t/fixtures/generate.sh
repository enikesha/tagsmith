#!/bin/bash
# Regenerates the test fixtures here with ffmpeg: a short tone in each format, tagged alike, a few with a
# cover. The files are committed; run this only to change them, then update t/formats.lisp.
set -euo pipefail
cd "$(dirname "$0")"
tags=(-metadata title=Tïtle -metadata artist=Ärtist -metadata album=Älbum -metadata album_artist=Album Artist
      -metadata date=1999-03-04 -metadata track=3/12 -metadata disc=1/2 -metadata genre=Rock)
tags[7]="album_artist=Album Artist"; unset 'tags[8]'
ffmpeg -v error -y -f lavfi -i "color=c=red:s=16x16:d=1" -frames:v 1 cover.png
tone() { # OUT SECONDS ARGS...
  local out=$1 seconds=$2; shift 2
  ffmpeg -v error -y -f lavfi -i "sine=f=440:d=$seconds" "$@" "$out"
}
with_cover() { # OUT SECONDS ARGS...
  local out=$1 seconds=$2; shift 2
  ffmpeg -v error -y -f lavfi -i "sine=f=440:d=$seconds" -i cover.png -map 0 -map 1 -c:v copy \
         -disposition:v attached_pic "$@" "$out"
}
tone mp3-cbr-id3v23.mp3 1 -ac 2 "${tags[@]}" -c:a libmp3lame -b:a 128k -id3v2_version 3
tone mp3-vbr-id3v24.mp3 1 -ac 2 "${tags[@]}" -c:a libmp3lame -q:a 2 -id3v2_version 4
tone mp3-mono-bare.mp3 1 -ac 1 -c:a libmp3lame -b:a 64k -write_xing 0 -id3v2_version 0
tone mp2.mp2 1 -ac 2 -c:a mp2 -b:a 192k
with_cover mp3-cover.mp3 1 -ac 2 "${tags[@]}" -c:a libmp3lame -b:a 128k -id3v2_version 3
tone flac-16-44.flac 1 -ac 2 "${tags[@]}" -c:a flac
tone flac-24-96.flac 1 -ac 2 -ar 96000 -sample_fmt s32 "${tags[@]}" -c:a flac
with_cover flac-cover.flac 1 -ac 2 "${tags[@]}" -c:a flac
tone aac.m4a 1 -ac 2 "${tags[@]}" -c:a aac -b:a 128k
tone alac.m4a 1 -ac 2 -sample_fmt s16p "${tags[@]}" -c:a alac
with_cover aac-cover.m4a 1 -ac 2 "${tags[@]}" -c:a aac -b:a 128k
tone vorbis.ogg 1 -ac 2 "${tags[@]}" -c:a vorbis -strict -2 -q:a 4
tone opus.opus 1 -ac 2 "${tags[@]}" -c:a libopus -b:a 96k
tone flac.oga 1 -ac 2 "${tags[@]}" -c:a flac -f ogg
ffmpeg -v error -y -stream_loop 1 -i flac.oga -c:a flac flac-two.oga
flac --silent --force --ogg --output-name=flac-cover.oga flac-cover.flac
tone speex-input.wav 1 -ar 16000 -ac 1 -c:a pcm_s16le
speexenc --title 'Fixture Title' --author 'Fixture Artist' speex-input.wav speex.spx
rm speex-input.wav
tone musepack-input.wav 1 -ac 2 -c:a pcm_s16le
mpcenc --silent --overwrite --quality 5 --title 'Fixture Title' --artist 'Fixture Artist' --track 3/12 --year 1999 \
       musepack-input.wav musepack.mpc
rm musepack-input.wav
tone pcm-24.wav 0.25 -ac 2 "${tags[@]}" -c:a pcm_s24le
tone rf64.wav 0.25 -ac 2 "${tags[@]}" -c:a pcm_s16le -rf64 always
tone pcm-16.aiff 0.25 -ac 2 "${tags[@]}" -c:a pcm_s16be
tone wavpack.wv 1 -ac 2 "${tags[@]}" -c:a wavpack
tone wma.wma 1 -ac 2 "${tags[@]}" -c:a wmav2 -b:a 128k
tone adts.aac 1 -ac 2 -c:a aac -b:a 128k -f adts
tone trueaudio.tta 1 -ac 2 "${tags[@]}" -c:a tta
tone matroska-opus.mka 1 -ac 2 "${tags[@]}" -c:a libopus -b:a 96k \
  -attach cover.png -metadata:s:t mimetype=image/png -metadata:s:t filename=cover.png
tone matroska-flac.mka 0.25 -ac 2 "${tags[@]}" -c:a flac
tone webm-opus.webm 1 -ac 2 "${tags[@]}" -c:a libopus -b:a 96k
tone caf-pcm.caf 0.25 -ac 2 "${tags[@]}" -c:a pcm_s16be
tone caf-alac.caf 0.5 -ac 2 "${tags[@]}" -c:a alac
rm cover.png
ls -l
