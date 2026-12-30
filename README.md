# tagsmith

Pure Common Lisp library for reading audio properties, tags, chapters, and embedded artwork, and
updating text tags and embedded artwork in FLAC, Ogg, MPEG, ADTS AAC, TrueAudio, MP4, Matroska/WebM,
CAF, WavPack, Monkey's Audio, Musepack, WAV/RF64/BW64, AIFF/AIFC, DSF, DFF, and ASF/WMA files. No
external runtime dependencies. Tested on SBCL, Clozure CL, and Armed Bear Common Lisp on macOS and
Linux, and CLISP on Linux.

```lisp
(asdf:load-system :tagsmith)

(let ((file (tagsmith:read-audio-file #p"track.flac")))
  (when file
    (list (tagsmith:audio-file-codec file)
          (tagsmith:audio-file-sample-rate file)
          (tagsmith:tag file "TITLE"))))
```

`read-audio-file` detects the format from the file contents and returns an `audio-file` record
(`audio-file-p`), or `nil` if the format is unrecognized. `read-audio-octets` (with optional
`:start`, `:end`, and `:load-pictures`) and `read-audio-stream` (with optional `:load-pictures`)
read from octet vectors or binary `(unsigned-byte 8)` streams directly, returning an `audio-file`
with `audio-file-path` `nil` and preloaded picture bytes by default. I/O failures can signal
`file-error` or `stream-error`. Library-specific errors inherit from `tagsmith:tagsmith-error`;
malformed input signals `tagsmith:malformed-file` (with `malformed-file-path` and
`malformed-file-reason`).

## Formats

| Container | Codecs | Tag formats |
|---|---|---|
| `:mpeg` | `:mp3`, `:mp2`, `:mp1` | ID3v2.2–2.4, APEv2, ID3v1 |
| `:adts` | `:aac` | ID3v2.2–2.4, APEv2, ID3v1 |
| `:tta` | `:tta` | ID3v2.2–2.4, APEv2, ID3v1 |
| `:flac` | `:flac` | Vorbis comments, ID3v1, ID3v2 |
| `:mp4` | `:aac`, `:alac`, `:mp3` | iTunes `ilst` |
| `:ogg` | `:vorbis`, `:opus`, `:flac`, `:speex` | Vorbis comments |
| `:wav` | `:pcm` and others by WAVE format tag (RIFF, RF64, BW64) | ID3v2, RIFF INFO |
| `:aiff` | `:pcm` and others by AIFC compression type | ID3v2, text chunks |
| `:caf` | `:pcm`, `:alac`, `:aac`, `:opus`, `:flac`, `:mp3`, `:mp2`, `:mp1`, `:ulaw`, `:alaw`, `:ima4`, `:ac3`, `:eac3`, and other CAF format IDs | `info`, ID3v2 (`id3 `) |
| `:asf` | `:wma1`, `:wma2`, `:wma-pro`, `:wma-lossless`, `:wma-voice` | Content descriptions |
| `:matroska`, `:webm` | `:opus`, `:vorbis`, `:flac`, `:aac`, `:mp3`, `:mp2`, `:mp1`, `:alac`, `:pcm`, `:ac3`, `:eac3`, `:dts`, `:wavpack`, `:tta`, `:truehd`, `:mlp`, and `A_MS/ACM` WAVE codecs | Matroska `Tags`, `Info.Title` |
| `:wavpack` | `:wavpack`, `:dsd` | APEv2, ID3v1 |
| `:ape` | `:ape` | APEv2, ID3v1 |
| `:mpc` | `:musepack` | APEv2, ID3v1 |
| `:dsf`, `:dff` | `:dsd` | ID3v2 |

`*supported-formats*` has this table for programs, without the rarer codecs: a list of plists such as
`(:container :mp4 :codec :alac :reads t :writes t)`.

## Audio properties

Accessors use the `audio-file-` prefix: `path`, `container`, `codec`, `lossless-p`, `sample-rate`
(Hz), `channels`, `bits-per-sample`, `duration` (seconds), `bit-rate` (bits per second), `vbr-p`,
`vbr-quality`, and `encoder`. Unavailable values are `nil`. For MP3 files,
`audio-file-vbr-quality` reports LAME's `-V` setting when available.

For MPEG audio, duration comes from a Xing, Info, or VBRI frame count when available. Otherwise the
bit rate is looked at in the beginning and in three places after it. If it is the same everywhere,
duration is estimated from the stream size. If not, the whole stream is read and the time of its
frames is added up. For AAC in MP4, the reader uses the average bit rate from `esds` when available.

## Tags

`audio-file-tags` returns an alist of uppercase property names and ordered string values.
`audio-file-id3v2-versions` returns the major version integer(s) (e.g., `(3)`, `(2 4)`, or `nil`) of
any ID3v2 tags in file order, allowing callers that intentionally remain on ID3v2.2/v2.3 to inspect
older tags up front.
`tag-values` returns all values for a key; `tag` returns the first value, or `nil` if absent.
Keys follow TagLib conventions where applicable, such as `TITLE`, `ALBUMARTIST`, and
`MUSICBRAINZ_ALBUMID`. Free-form keys such as `ALBUM ARTIST` remain distinct from `ALBUMARTIST`.

`track-number`, `track-total`, `disc-number`, and `disc-total` return integers or `nil`.
Totals can come from a position such as `"3/12"` or a separate total tag.

The reader merges properties from all recognized tag storages. Priority applies separately
to each key: the first storage with nonempty values supplies that key's complete ordered
value list. A preferred storage never suppresses unrelated keys from other storages.
Values from conflicting lower-priority copies are not appended.

Priority, highest first:

| Container | Property sources |
|---|---|
| Native FLAC | Vorbis comments; leading ID3v2; trailing APE; trailing ID3v1 |
| MPEG, ADTS, TrueAudio | Leading ID3v2; trailing APE; trailing ID3v1 |
| WavPack, Monkey's Audio, Musepack | APE; leading ID3v2; ID3v1 |
| WAV (RIFF, RF64, BW64) | RIFF INFO lists; ID3v2 chunks |
| AIFF/AIFC | Native text chunks; ID3v2 chunks |
| CAF | `info` chunks in file order; `id3 ` chunks in file order |
| DSF | ID3v2 tags at the declared metadata pointer |
| DFF | ID3v2 chunks |
| MP4/M4A | iTunes `ilst` regions under movie/track metadata |
| ASF | Content Description, Extended Content Description, and Metadata/Metadata Library objects in file order |
| Ogg | Comment packets from recognized logical streams in stream-start order |
| Matroska, WebM | Global `Tags` (`Tag` elements without UID scoping) in file order; `Info.Title` |

Within one source family, earlier tags, chunks, objects, or regions take priority for a
conflicting key. This includes every stacked leading ID3v2 tag. Repeated values within
the winning tag retain their order. Empty fields do not mask nonempty lower-priority values.
Artwork from the recognized storages is collected independently of property conflicts.
Ogg audio properties and duration describe the first recognized audio stream; an unknown
leading stream does not hide later recognized tags.

This per-property merge is intentionally different from TagLib C++'s whole-tag-set
property-map selection. Binary/unknown records without a decoded property mapping are
not exposed as text properties.

## Writing tags

Each patch entry replaces one key's ordered values; an entry without values removes the key.
Omitted keys are unchanged.

```lisp
(multiple-value-bind (file changed-p)
    (tagsmith:update-tags #p"01. Xtal.flac"
                          '(("TITLE" "Xtal") ("GENRE" "Ambient" "Electronic") ("COMMENT")))
  (values (tagsmith:tag file "TITLE") changed-p))
```

Native FLAC is writable with or without Vorbis comments, leading or stacked ID3v2 tags,
and trailing APEv1/APEv2 or ID3v1 metadata. A patch targets properties across the file, not just the
reader's preferred tag. Deleting `TITLE` removes every stored title, including conflicting
lower-priority copies. Replacing it updates existing representations; adding a property
uses an appropriate existing or native tag. Unlisted properties remain intact in every
storage, including values hidden by higher-priority copies. No operation clears an entire
tag set merely because the visible result would otherwise become empty.

Some programs store artwork or comments before the `STREAMINFO` block, which the FLAC format wants first. Such
files are read and written; an update that rewrites the FLAC blocks puts `STREAMINFO` in its place and keeps the
order of the others. A file without `STREAMINFO`, or with several, is refused.

Fixed-width ID3v1 cannot hold arbitrary Unicode, long text, or ordered multi-values;
APEv1 is limited to single ASCII text values. When a requested value cannot be stored
there exactly, its old targeted field is cleared and the exact values are stored in a
capable tag, creating native comments if needed. Unrelated legacy fields are preserved. Values are
never silently truncated or transliterated. Artwork, unknown records, and audio are preserved.

Ogg Vorbis, Opus, FLAC, and Speex use the same patch API. Named properties are edited in
every recognized multiplexed stream and later chain, including reused stream serials.
Unlisted properties and unknown streams are preserved. The writer updates
comment packet lacing, continuation flags, page sequence numbers, and CRCs as necessary. Identification,
setup, other metadata, and encoded audio packets are unchanged, as are audio granule positions.

MPEG audio Layers I, II, and III, raw ADTS AAC (`.aac`), and TrueAudio (`.tta`, TTA1) are writable
with ID3v2.2, v2.3, and v2.4 tags, including stacked leading tags and qualified APEv1/APEv2 or ID3v1
trailers. The writer updates named properties across the tags and trailers while preserving unlisted
frames, artwork, seek/chapter metadata, and encoded audio bytes. Untagged files receive an ID3v2.4
tag. TrueAudio writes verify header and seek-table CRC-32 checksums and exact audio-frame boundaries
before staging, and refuse encrypted (`audio_format = 2`) or trailing-garbage streams. Supported
ID3v2 frames cover all standard `T***` text frames (including `TITLE`, `ARTIST`, `ALBUM`,
`ALBUMARTIST`, `COMPOSER`, `BPM`, `COPYRIGHT`, `LABEL`, `CONDUCTOR`, `REMIXER`, `ISRC`,
`COMPILATION`, sort keys, grouping/movement frames, and `DATE`/`ORIGINALDATE`), MusicBrainz/AcoustID/MusicIP
identifiers, standard `W***` URL frames (`WOAR` supports multiple URLs; other `W***` frames and
`URL`/`WXXX` accept a single ISO-8859-1 URL), `COMMENT`/`COMMENT:*` (`COMM`/`COM`) and
`LYRICS`/`LYRICS:*` (`USLT`/`ULT`), involved people (`TIPL`/`IPLS`/`IPL` for `ARRANGER`, `ENGINEER`,
`PRODUCER`, `DJMIXER`, `MIXER`), musician credits (`TMCL` for `PERFORMER:*` in ID3v2.4), and custom
`TXXX`/`TXX` keys. `COMM` and `USLT` accept a single value per key and preserve a uniform existing
3-letter ASCII language code (or `XXX` otherwise) and existing description casing. Ordered
multi-values are supported in ID3v2.4 text/`TXXX`/`TMCL` frames and across v2.2–v2.4 in `WOAR` and
`TIPL`/`IPLS`/`IPL`; other ID3v2.2 and v2.3 text frames accept single values only, and frames
introduced in later ID3v2 versions (such as `TMCL`, `MOOD`, `DISCSUBTITLE`, `PRODUCEDNOTICE`,
`ENCODINGTIME`, `RELEASEDATE`, `TAGGINGDATE` in v2.3/v2.2, or 4-char-only frames in v2.2) are
refused on older tags by default. Pass `:upgrade-id3v2 :if-needed` to `update-tags` or
`update-pictures` to preserve existing ID3v2.2/v2.3 tags when the edit fits (keeping no-ops as
byte-for-byte no-ops) and losslessly upgrade all ID3v2.2/v2.3 tags in the file to ID3v2.4 only when
needed, or `:upgrade-id3v2 t` to always upgrade existing ID3v2.2/v2.3 tags to ID3v2.4 (including
standalone upgrades with a `nil` patch) across MPEG, ADTS, TrueAudio, WAV/RF64/BW64, AIFF/AIFC,
CAF, DSF, DFF, FLAC, and APE-tagged formats. Upgrades convert frame headers, flags, extended headers,
`TYER`/`TDAT`/`TIME` → `TDRC`, `TORY`/`TOR` → `TDOR`, `IPLS`/`IPL` → `TIPL`, `PIC` → `APIC`, and
embedded `CHAP`/`CTOC` sub-frames while preserving untouched frames, artwork, and audio bytes; tags
containing frames without a lossless ID3v2.4 mapping (such as unknown v2.2 3-character frames,
`CRM`, `LNK`, `EQUA`/`EQU`, `RVAD`/`RVA`, `TRDA`/`TRD`, `TSIZ`/`TSI`, or malformed/conflicting date
frames) are refused with `unsupported-tag-update`.

`:best-effort-dates t` has an upgrade clean up dates instead of refusing them, for callers that would rather write the
file than keep every word of its old dates. Without it any of these refuses the update:

- `TYER` beside `TDRC`, or `TORY` beside `TDOR`: the older frame wins, as tags of these versions nearly always have it.
  If the other one says the same date more exactly, that one is kept.
- several frames of one kind: the last with a date in it counts, as in reading
- a year with text around it (`1993 [1994]`): the first date in the text is kept
- a day or time that isn't one, or without a year: it is dropped, and a text without any year is too, but for `0000` and the
  like, which stay as they do without the option when there is no other date

`:drop-overwritten-id3v2-frames t` is for ID3v2.3 and 2.4 tags that a program has written over an older, longer one without
clearing the rest. What is left stands in the tag's empty space, where no reader looks, and refuses the update without the
option. With it the rest is dropped if it is the end of one frame and then only whole ones, each a `PRIV` frame or a text that the
tag itself has too. Anything else is still refused, such as other texts, a picture, or sound that a wrong tag size covers.

`:drop-unusable-id3v2-frames t` drops frames that can't be carried over, where the update is refused without it:

- an unknown ID3v2.2 frame, like `CM1`, in an upgrade
- in ID3v2.3 and 2.4, a frame whose id is none, like `date` or `CM1` with a space, if its size leads to the next frame or to the
  tag's end. Many readers stop at such a frame. Tagsmith's steps over it, with or without the option
- the rest of an older tag right behind the last frame: the end of one frame, then whole ones and perhaps one cut off, all of
  kinds that the tag itself has, or `PRIV`, and empty space after them. Their contents may differ from the tag's own
- in ID3v2.3 and 2.4, up to nine octets right behind the last frame, fewer than a frame's header has, with only empty space
  after them

Encrypted frames and any other octets that are no frames are still refused.

Custom `TXXX`/`TXX` keys must round-trip as ID3v2
descriptions (valid Unicode without NUL, no leading or trailing spaces, and not mapped to another
key). Unsupported or encrypted layouts are refused. ID3v2.2 whole-tag-compressed tags are unsupported:
the format does not define a compression scheme. Refusal leaves the source unchanged.

Some programs are known to write ID3v2 and APE tags wrongly in ways that can be told for sure. These
are read as they were meant, and are put right when the tag is written, as nothing is lost by it:

- ID3v2.2 frame ids with a NUL after them in an ID3v2.3 or 2.4 tag (iTunes: `TCP`, `TSS`)
- the name that MP3ext fills a tag's padding with
- NULs between two ID3v2 frames, and a frame without content whose id is none, when every frame after
  them is whole and no text frame there is in the tag before them too
- an APE footer that counts more items than there are, when the last one ends where the footer begins
- an ID3v2.4 frame's data length indicator that is a plain number, when that is the length
- a cover as the last APE item whose size is one octet too many
- an APE header that gives its own size as the tag's

Anything else that is wrong is refused with `malformed-file`. Apple's ID3v2.2 frames `GP1`, `MVN` and
`MVI` are read and upgraded to `GRP1`, `MVNM` and `MVIN`, but not written in ID3v2.2.

MP4/M4A/M4B files carrying at least one unencrypted audio track (including AAC, ALAC, MP3,
AC-3, E-AC-3, FLAC, and Opus), multi-track layouts (such as chapter text or video tracks), and
verified fragmented/indexed layouts (`mvex`, `sidx`, `moof`, `mfra`) are writable. Named
properties are edited in every iTunes movie and track `ilst` region, including duplicate items,
numeric genres, and free-form aliases, while non-iTunes `meta` boxes (such as QuickTime `mdta`),
covers, unlisted items, and encoded audio are preserved. On fast-start files where the movie
precedes the media, edits reuse existing `free`/`skip` padding when it fits; otherwise verified
layouts resize the movie, update `stco`/`co64` chunk offsets for every affected track (promoting
`stco` to `co64` and recalculating affected ancestor sizes and extended headers as needed), and
relocate `moof/traf/tfhd` `base_data_offset` and `mfra/tfra` `moof_offset` entries. Encrypted
(`enca`/`encv`/`sinf`/`pssh`), externally referenced, and layouts containing unknown or
unsupported offset-bearing structures (such as `saio`, `iloc`, pre-`moov` `sidx`, or
unrecognized top-level/container atoms when media would move) are refused. Octets that are no atom, behind
the last one of a file whose movie and media are whole, stay where they are. Track and disc
positions and other numeric fields accept canonical values up to 65535. `COMPILATION` and
`GAPLESSPLAYBACK` accept a single `0` or `1`. TagLib C++ 2.0.2 misreads BPM values above 32767.

WavPack, Monkey's Audio, and Musepack (SV7 and SV8) files are writable, including WavPack hybrid and
DSD files; `.wvc` correction files are not touched. Named properties are edited in the APE tag, every
leading ID3v2 tag, and a trailing ID3v1 tag. A property none of them holds goes in the APE tag, and one
is created when the file has none. Binary items, unlisted items, and encoded audio are preserved.
APEv1 tags stay APEv1, which holds only single ASCII values: other values are refused unless the file
also has an ID3v2 tag to hold them. Read-only items, keys that are not valid APE item keys (2 to 255
printable ASCII characters), and files with unrecognized data between the audio and its trailing tags
are refused.

RIFF, RF64, and BW64 WAV (PCM, IEEE float, extensible, and non-PCM codecs, including >4 GiB `ds64`
containers), AIFF and AIFF-C (PCM and compressed codecs), DSF, and DSDIFF (DFF, both uncompressed
`DSD ` and `DST `-compressed) files are writable. On WAV, named properties are edited across every
`LIST INFO` chunk and every `ID3 `/`id3 ` chunk (including stacked ID3v2 tags); INFO-representable
single values without trailing spaces stay in `LIST INFO` on INFO-only files, while tagless files,
non-INFO keys, ordered multi-values, and trailing-space values are stored in an `ID3 ` (ID3v2.4)
chunk, removing stale INFO copies and aliases (`IPRT`/`ITRK`). On RF64/BW64 files, root bytes 4–7
remain `0xFFFFFFFF`, 64-bit `ds64.riffSize` is updated, and `ds64` size-table entries, `dataSize`,
`sampleCount`, `bext`, `axml`, and `chna` chunks are preserved byte-for-byte. On AIFF/AIFC, existing
`NAME`, `AUTH`, `(c) `, and `ANNO` chunks are updated for representable single values or removed
when a replacement requires ID3v2; other additions go to an `ID3 ` (ID3v2.4) chunk. On DSF, ID3v2
tags at the declared metadata pointer (or newly appended after `data` on verified tagless files) are
updated alongside the header file length and metadata pointer. On DFF, `ID3 `/`id3 ` chunks and the
64-bit `FRM8` size are updated, and any `DSTI` frame-index offsets are relocated when a pre-`DST `
tag changes size. ID3v2 edits in all four formats use the same frame set as MPEG. Untouched chunks
(`ds64`, `fmt `, `fact`, `data`, `bext`, `axml`, `chna`, `cue `, `FVER`, `COMM`, `SSND`, `MARK`,
`PROP`, `DSD `, `DST `, `DSTI`, `DIIN`, `COMT`, unknown chunks), artwork, and encoded audio bytes
are preserved. Encrypted ID3v2 layouts, RF64/BW64 metadata chunks exceeding 32-bit size, and files
with truncated chunks, missing pad bytes, missing `ds64` entries, misplaced DSF metadata pointers,
invalid `DSTI` indices, or trailing garbage are refused.

Audio-only ASF files carrying WMA1 (`0x0160`), WMA2 (`0x0161`), WMA Pro (`0x0162`), WMA Lossless
(`0x0163`), or WMA Voice (`0x000A`) are writable across all four recognized metadata objects:
`Content Description`, `Extended Content Description`, and `Metadata` and `Metadata Library`
inside `Header Extension`. `TITLE`, `ARTIST`, `COPYRIGHT`, and `COMMENT` accept a single value
(up to 65534 UTF-16LE bytes including NUL) or deletion in `Content Description`, clearing stale
copies and aliases (`title`, `Author`, `Copyright`, `WM/Copyright`, `Description`) from the
attribute objects; multi-value patches for those four fields are refused. All other standard
`WM/` properties, MusicBrainz/AcoustID/MusicIP identifiers, and custom keys that round-trip
cleanly (without `WM/` prefix, `/`, or leading/trailing spaces) are written to `Extended Content
Description` for single values up to 65534 UTF-16LE bytes and to `Metadata Library` for ordered
multi-values or longer values, creating missing metadata objects (including `Header Extension`)
as needed. Values must be valid Unicode without NUL or Unicode noncharacters. Existing verified
`Padding` objects in `Header` or `Header Extension` are adjusted when an edit fits; otherwise
`Header` resizes and `File Properties.File Size` is updated to the exact new file size. Untouched
Header and Header Extension sub-objects, `Rating` in `Content Description`, `WM/Picture`,
typed/binary/GUID and unmapped attributes, `Data` packets, and standard post-Data index objects
(`Simple Index`, `Index`, `Media Object Index`, `Timecode Index`) are preserved byte-for-byte.
Broadcast/live files, multi-stream or non-audio files, other codecs, DRM/encrypted/signed files,
unknown top-level objects after `Data`, and malformed containers are refused.

Matroska (`.mka`, `.mkv`) and WebM (`.webm`) files with a single known-size `Segment` are writable
across all global `Tags` elements and `Info.Title`. Named properties are edited across every
recognized global `Tag` (including flat tags and hierarchical `TargetTypeValue=50`/`30` album and
track tags) and `Info.Title` (`TITLE` updates `Info.Title` for representable single values when
present, or clears `Info.Title` and writes ordered `SimpleTag` entries for multi-value `TITLE` or
deletions). UID-scoped `Tag` elements (such as per-track `ENCODER` and `DURATION` statistics),
non-50/30 target levels (such as collection tags), binary `SimpleTag`s, nested `SimpleTag`s,
language/default attributes on unlisted tags, untouched `Info`/`Tracks`/`Chapters`/`Cues` children,
non-image attachments (such as fonts), and encoded `Cluster` payloads are preserved byte-for-byte.
Edits reuse in-place `Void` padding or relocate growing `Tags`/`Attachments` to the `Segment` tail
with updated `SeekHead` and `CRC-32` elements without moving `Cluster`s; when a file lacks a
`SeekHead` or `Info`/`SeekHead` must grow past available padding, verified layouts rebuild `SeekHead`
with a `Void` reserve and relocate `Cues` (`CueClusterPosition` and `CueRefCluster`) and any
`Cluster.Position`, `Cluster.PrevSize`, and `Cluster` `CRC-32` elements via fixed-point sizing
while streaming `Cluster` block payloads untouched. Leading `Segment`-level `CRC-32` elements are
recomputed across the updated `Segment` body in both zero-shift and full-shift layouts. Unknown-size
(streaming) `Segment` or child elements, misplaced `Segment`-level `CRC-32`, multiple `Segment`s,
trailing non-`Void` data, non-round-trippable alias keys, and malformed EBML structures are refused.

Apple CAF 1.0 (`.caf`) files are writable across all `info` and `id3 `/`ID3 ` chunks. Single-value
UTF-8 properties without NUL that round-trip cleanly stay in `info` (preserving existing key
spellings and untouched entries, and tolerating CoreAudio-style trailing NUL padding), while ordered
multi-values, alias-colliding distinct keys (such as `ALBUM ARTIST`), and embedded artwork are
stored in an `id3 ` (ID3v2.4) chunk, clearing stale copies across storages. Newly created `info` or
`id3 ` chunks are inserted immediately before `data`, preserving `desc`, `chan`, `kuki`, `pakt`,
`free`, unknown chunks, and encoded audio (including unbounded `-1` `data` chunk sizes) byte-for-byte.
Unsupported CAF versions, missing `desc` or `data` chunks, negative non-`data` chunk sizes,
truncated chunks, and malformed `info` or encrypted ID3v2 payloads are refused.

FFmpeg/ffprobe 8.1.1 has known compatibility limitations with chained Ogg FLAC: large comments can
prevent duration probing, and metadata size changes can make reused-serial seek warnings appear or
disappear. The writer preserves all encoded audio packets, granules, and decoded samples; clean
seeking in every decoder is not guaranteed.

New Vorbis fields must round-trip as ASCII field names. FLAC comment bodies must fit the format's
24-bit block length. Values must be nonempty Unicode text without NUL. When an edit must stay in
ID3v2.2/v2.3, Unicode noncharacters are rejected because the existing UTF-16 reader cannot round-trip
them; ordinary supplementary Unicode characters are supported. Distinct keys such as `ALBUMARTIST`
and `ALBUM ARTIST` are not merged. An empty patch, or one already satisfied across all stored copies
of its named properties, does not replace the file. Agreement with only the preferred copy is not a
no-op. Use the returned snapshot for new picture offsets.

The writer checks the input metadata layout, then stages the edit in a sibling file and publishes
it with `uiop:rename-file-overwriting-target`. Encoded audio and unrelated embedded metadata are
preserved; legacy text records may change when required to implement the logical patch.
Replacement is atomic where the implementation allows it. On SBCL with native I/O the replaced file keeps
its permissions and its group and owner, as far as the process may set them; with `:output`, and elsewhere, the
new file has those of any new file. Crash durability, ACLs, and extended attributes are not guaranteed. Use ordinary files under exclusive
access in a directory you control; do not use symlinks, multiple hard links, or managed files.

### Conditions

All library conditions inherit from `tagsmith-error`:

- `malformed-file` (`malformed-file-path`, `malformed-file-reason`) — malformed input structure.
- `tag-update-error` (`tag-update-error-path`, `tag-update-error-reason`, `tag-update-error-key`) — base class for write errors:
  - `unsupported-tag-update` — unrepresentable edits, targeted read-only APE records, or unsupported layouts.
  - `tag-update-conflict` — observed source change before publication.
  - `tag-update-publication-error` (`tag-update-publication-candidate`) — failed replacement, exposing any surviving staged file.

## Pictures

`audio-file-pictures` lists embedded artwork (`picture`, `picture-p`). Use `picture-type`,
`picture-mime-type`, `picture-description`, `picture-offset`, and `picture-size` for metadata, and
`(read-picture-data file picture)` for the image bytes.

Construct new artwork with `make-picture` (`:data` nonempty octets, `:type` ID3v2 picture type
`0`–`20` defaulting to `3` front cover, optional `:mime-type` inferred from JPEG/PNG/GIF/BMP/WebP
magic bytes when omitted, and optional `:description`). Update artwork across all writable formats
with `update-pictures`, or pass `:pictures` to `update-tags` to update text tags and artwork in
one atomic replacement:

```lisp
(let ((cover (tagsmith:make-picture :data jpeg-octets :type 3 :description "Front")))
  (tagsmith:update-pictures #p"01. Xtal.flac" (list cover))
  (tagsmith:update-tags #p"01. Xtal.flac" '(("TITLE" "Xtal")) :pictures (list cover))
  (tagsmith:update-pictures #p"01. Xtal.flac" nil)) ; remove all artwork
```

Omitting `:pictures` from `update-tags` leaves existing artwork untouched. Supplying `:pictures`
(or calling `update-pictures`) replaces artwork across every recognized storage in the file,
clearing stale copies from secondary or legacy storages (such as leading ID3v2 `APIC`/`PIC`,
trailing APEv2 `Cover Art`, Vorbis-comment `METADATA_BLOCK_PICTURE`, Ogg FLAC `PICTURE` packets,
secondary MP4 `ilst` regions, and secondary ASF metadata objects) and storing the requested list
in the container's canonical picture storage. Text tags, unknown metadata, and encoded audio are
preserved. When the canonical storage already matches and no stale copies exist elsewhere, the
update is a byte-for-byte no-op.

Artwork writing follows the same strict round-trip contract as text writing and refuses
unrepresentable metadata with `unsupported-tag-update` before staging:

- **FLAC** (`PICTURE` blocks, 24-bit block limit) and **Ogg** (`METADATA_BLOCK_PICTURE` Vorbis
  comments in stream 0, clearing stale Ogg FLAC block-type-6 packets and secondary chains): full
  type `0`–`20`, ASCII MIME type, and UTF-8 description.
- **ID3v2** (`APIC` in v2.3/v2.4, `PIC` in v2.2; used by MPEG, ADTS, TrueAudio, WAV/RF64/BW64,
  AIFF/AIFC, CAF, DSF, and DFF): full type `0`–`20` and descriptions (rejecting Unicode
  noncharacters in v2.2/v2.3); ID3v2.2 `PIC` accepts JPEG, PNG, GIF, and BMP only (pass
  `:upgrade-id3v2 :if-needed` or `:upgrade-id3v2 t` to upgrade to ID3v2.4 `APIC`).
- **MP4 / M4A / M4B** (`covr` in movie `ilst`, reusing padding or updating fast-start offsets):
  front cover (`:type 3`), empty description, and JPEG, PNG, BMP, or GIF only.
- **APEv2** (`Cover Art (...)` binary items in WavPack, Monkey's Audio, and Musepack): distinct
  types `0`–`20` per file, UTF-8 description, and MIME matching the image header or description
  extension. APEv1-only files are refused; APEv1 files with a leading ID3v2 tag store artwork in
  ID3v2. Read-only APEv2 tags or items are refused.
- **ASF / WMA** (`WM/Picture` in `Extended Content Description` for a single picture up to 65535
  bytes, or `Metadata Library` for multiple/larger pictures): full type `0`–`20`, UTF-16LE MIME
  type, and UTF-16LE description without Unicode noncharacters.
- **Matroska** (`Attachments` / `AttachedFile` with canonical cover-art filenames, `image/*` MIME
  types, UTF-8 descriptions, and unique non-zero 64-bit `FileUID`s): full type `0`–`20` including
  multiple pictures of the same type, preserving non-image attachments (such as fonts) byte-for-byte.
  WebM does not support `Attachments`: non-empty picture lists are refused with
  `unsupported-tag-update`, while `nil` leaves a picture-free WebM unchanged.

## Chapters

`audio-file-chapters` returns an ordered list of `chapter` records (or `nil` when none are present).
Each `chapter` exposes `chapter-p`, `chapter-title` (string or `nil`), `chapter-start-time`
(seconds), and `chapter-end-time` (seconds or `nil` when unspecified). Chapters are read from:

- **ID3v2** `CHAP` frames (ordered by top-level `CTOC` when present, or by start time) across MPEG,
  ADTS, TrueAudio, FLAC, WAV/RF64/BW64, AIFF/AIFC, CAF, DSF, and DFF.
- **MP4 / M4A / M4B** QuickTime `tref/chap` chapter text tracks (UTF-8 and UTF-16) and Nero
  `moov/udta/chpl` chapter lists (versions 0 and 1).
- **Matroska / WebM** `Chapters` (`EditionEntry` / `ChapterAtom` / `ChapterDisplay`, preferring the
  default edition).
- **FLAC** `CUESHEET` metadata blocks (block type 5, using sample offsets and lead-out track bounds).

## Performance

Containerized, single-threaded steady-state benchmarks comparing **tagsmith** (SBCL 2.5.2, native `pread` I/O) against **TagLib C++ 2.3.2** (`-O3`) and **Mutagen 1.48.1** (Python 3.13) on **81 real-world audio files (494.5 MiB)** across 9 formats (`FLAC`, `MP3`, `M4A`, `Ogg Vorbis`, `Ogg Opus`, `WAV`, `AIFF`, `WavPack`, `WMA`) on Apple M2 Pro (Docker · Debian Trixie):

| Operation | Tagsmith (SBCL) | TagLib C++ 2.3.2 | Mutagen 1.48.1 |
|---|---:|---:|---:|
| Read Metadata | 10.0 ms (42 µs/file) | 4.85 ms (35 µs/file) | 10.0 ms (119 µs/file) |
| Read + Artwork (41 KiB JPEG) | 9.40 ms (47 µs/file) | 5.08 ms (38 µs/file) | 11.0 ms (172 µs/file) |
| Small Edit (2 tags) | 435.6 ms (4.02 ms/file) | 443.6 ms (183 µs/file) | 35.5 ms (366 µs/file) |
| Batch Edit (10 tags) | 338.6 ms (2.97 ms/file) | 450.6 ms (190 µs/file) | 27.1 ms (300 µs/file) |
| No-Op Sync | 60.5 ms (137 µs/file) | 444.7 ms (170 µs/file) | 27.2 ms (297 µs/file) |
| Cover Replacement (132 KiB JPEG) | 1.18 s (10.4 ms/file) | 386.0 ms (796 µs/file) | 124.1 ms (637 µs/file) |

Values show total pass time across all 81 files with per-file median in parentheses. Across the 7 container-indexed formats (`FLAC`, `MP3`, `M4A`, `WAV`, `AIFF`, `WavPack`, `WMA`), tagsmith reads in `20–45 µs/file` (up to `2.6×` faster than C++ TagLib on `M4A` and `1.6×–5.0×` faster than Mutagen); overall read + artwork extraction (`9.40 ms`) beats Mutagen (`11.0 ms`), and full-pass batch edits (`338.6 ms`) and no-op syncs (`60.5 ms`) outperform TagLib C++ (`450.6 ms` / `444.7 ms`). On writes, tagsmith stages a sibling temporary file, reads back the fresh `audio-file` snapshot, and publishes via `uiop:rename-file-overwriting-target`, whereas TagLib and Mutagen mutate files in place when edits fit inside existing padding.

![Metadata Read Latency by Format](docs/benchmarks/read_speed.svg)

![Write Operations Summary](docs/benchmarks/write_ops.svg)

See [docs/benchmarks.md](docs/benchmarks.md) for full per-format breakdowns, additional charts, methodology, and one-command Docker reproduction (`./bench/perf/run-in-docker.sh`).

## Tests

`(asdf:test-system :tagsmith)` requires FiveAM and Flexi Streams. Write tests use disposable copies.
The separate `(asdf:test-system :tagsmith/stress-tests)` suite exercises 64 MiB Ogg comments and is
memory-heavy (use `--dynamic-space-size 4096` on SBCL).

Push `:tagsmith-portable-io` onto `*features*` before compiling to force the portable Common Lisp
stream reader in place of the platform-specific fast paths (`pread` on SBCL/CCL, `FileChannel` on
ABCL).

Optional corpus verification, interoperability checks, and benchmarks live in
[bench/README.md](bench/README.md).

## License

MIT — see [LICENSE](LICENSE).
