#!/bin/sh
# Draws the benchmark corpus from a music tree: every audio file is listed once (all-files.txt), then a
# stratified sample is drawn from it, so that rare formats are not drowned by MP3s.
#
#   corpus.sh ROOT OUT_DIR [PER_FORMAT] [SEED]
#
# Writes OUT_DIR/all-files.txt (all audio files under ROOT), OUT_DIR/formats.txt (count per extension)
# and OUT_DIR/corpus.txt: up to PER_FORMAT files of each extension (default 1000), shuffled with SEED
# (default 1) so that the same corpus can be drawn again.
set -eu
root=$1 out=$2 per=${3:-1000} seed=${4:-1}
mkdir -p "$out"

audio='mp3|mp2|flac|m4a|m4b|mp4|aac|alac|ogg|oga|opus|wav|aif|aiff|aifc|wv|ape|mpc|dsf|dff|wma|tta|ac3|dts|mka|webm'
if [ ! -s "$out/all-files.txt" ]; then
  find "$root" -type f -regextype posix-extended -iregex ".*\\.($audio)\$" > "$out/all-files.txt.tmp"
  mv "$out/all-files.txt.tmp" "$out/all-files.txt"
fi

sed -E 's/.*\.([^.]+)$/\1/' "$out/all-files.txt" | tr 'A-Z' 'a-z' | sort | uniq -c | sort -rn > "$out/formats.txt"

# A repeatable shuffle: GNU shuf takes its randomness from a file
yes "$seed" | head -c 1048576 > "$out/.seed"
: > "$out/corpus.txt"
awk '{print $2}' "$out/formats.txt" | while read -r ext; do
  grep -iE "\\.$ext\$" "$out/all-files.txt" | shuf --random-source="$out/.seed" | head -n "$per" >> "$out/corpus.txt"
done
shuf --random-source="$out/.seed" "$out/corpus.txt" -o "$out/corpus.txt"
rm -f "$out/.seed"
cat "$out/formats.txt"
echo "corpus: $(wc -l < "$out/corpus.txt") files"
