import hashlib
from pathlib import Path
import struct

CRC_TABLE = []
for byte in range(256):
    value = byte << 24
    for bit in range(8):
        value = ((value << 1) ^ (0x04C11DB7 if value & 0x80000000 else 0)) & 0xFFFFFFFF
    CRC_TABLE.append(value)


def mp4_atom_bytes(type_, payload):
    return (len(payload) + 8).to_bytes(4, "big") + type_ + payload


def mp4_atoms(data):
    offset = 0
    while offset < len(data):
        if len(data) - offset < 8:
            raise ValueError("truncated atom header")
        size = int.from_bytes(data[offset:offset + 4], "big")
        header = 8
        if size == 1:
            if len(data) - offset < 16:
                raise ValueError("truncated extended header")
            size = int.from_bytes(data[offset + 8:offset + 16], "big")
            header = 16
        elif size == 0:
            size = len(data) - offset
        if size < header or offset + size > len(data):
            raise ValueError("invalid atom size")
        yield data[offset + 4:offset + 8], data[offset + header:offset + size], data[offset:offset + size]
        offset += size


def mp4_media_hashes(data):
    return [hashlib.sha256(raw).hexdigest() for name, _, raw in mp4_atoms(data) if name == b"mdat"]


def digest_file(path, start=0, end=None):
    digest = hashlib.sha256()
    with Path(path).open("rb") as stream:
        stream.seek(start)
        while end is None or stream.tell() < end:
            data = stream.read(1024 * 1024 if end is None else min(1024 * 1024, end - stream.tell()))
            if not data:
                break
            digest.update(data)
    return digest.hexdigest()


def crc(page):
    value = 0
    for index, byte in enumerate(page):
        byte = 0 if 22 <= index < 26 else byte
        value = ((value << 8) & 0xFFFFFFFF) ^ CRC_TABLE[(value >> 24) ^ byte]
    return value


def comment_fields(data, start=0):
    size = int.from_bytes(data[start:start + 4], "little")
    assert start + 8 + size <= len(data), "truncated vendor"
    vendor = data[start + 4:start + 4 + size]
    count = int.from_bytes(data[start + 4 + size:start + 8 + size], "little")
    offset = start + 8 + size
    fields = []
    for index in range(count):
        assert offset + 4 <= len(data), "truncated field length"
        size = int.from_bytes(data[offset:offset + 4], "little")
        offset += 4
        assert offset + size <= len(data), "truncated field"
        fields.append(data[offset:offset + size])
        offset += size
    return vendor, fields, data[offset:]


ID3_PROPERTY_KEYS = dict(zip(
    "TALB TBPM TCOM TCON TCOP TDEN TDLY TDOR TDRC TDRL TDTG TENC TEXT TFLT TIT1 TIT2 TIT3 TKEY TLAN TLEN TMED TMOO TOAL TOFN TOLY TOPE TOWN TPE1 TPE2 TPE3 TPE4 TPOS TPRO TPUB TRCK TRSN TRSO TSOA TSOC TSOP TSOT TSO2 TSRC TSSE TSST TCMP GRP1 MVNM MVIN WOAR WCOP WOAF WOAS WORS WPAY WPUB TORY TYER TDAT TIME".split(),
    "ALBUM BPM COMPOSER GENRE COPYRIGHT ENCODINGTIME PLAYLISTDELAY ORIGINALDATE DATE RELEASEDATE TAGGINGDATE ENCODEDBY LYRICIST FILETYPE WORK TITLE SUBTITLE INITIALKEY LANGUAGE LENGTH MEDIA MOOD ORIGINALALBUM ORIGINALFILENAME ORIGINALLYRICIST ORIGINALARTIST OWNER ARTIST ALBUMARTIST CONDUCTOR REMIXER DISCNUMBER PRODUCEDNOTICE LABEL TRACKNUMBER RADIOSTATION RADIOSTATIONOWNER ALBUMSORT COMPOSERSORT ARTISTSORT TITLESORT ALBUMARTISTSORT ISRC ENCODING DISCSUBTITLE COMPILATION GROUPING MOVEMENTNAME MOVEMENTNUMBER ARTISTWEBPAGE COPYRIGHTURL FILEWEBPAGE AUDIOSOURCEWEBPAGE RADIOSTATIONWEBPAGE PAYMENTWEBPAGE PUBLISHERWEBPAGE ORIGINALDATE DATE DATE DATE".split()))
ID3_V22 = dict(zip(
    "BUF CNT COM CRA ETC GEO IPL MCI MLL PIC POP REV RVA SLT STC TAL TBP TCM TCO TCP TCR TDA TDY TEN TFT TIM TKE TLA TLE TMT TOA TOF TOL TOR TOT TP1 TP2 TP3 TP4 TPA TPB TRC TRD TRK TS2 TSA TSC TSI TSP TSS TST TT1 TT2 TT3 TXT TXX TYE UFI ULT WAF WAR WAS WCM WCP WPB WXX".split(),
    "RBUF PCNT COMM AENC ETCO GEOB TIPL MCDI MLLT APIC POPM RVRB RVAD SYLT SYTC TALB TBPM TCOM TCON TCMP TCOP TDAT TDLY TENC TFLT TIME TKEY TLAN TLEN TMED TOPE TOFN TOLY TORY TOAL TPE1 TPE2 TPE3 TPE4 TPOS TPUB TSRC TRDA TRCK TSO2 TSOA TSOC TSIZ TSOP TSSE TSOT TIT1 TIT2 TIT3 TEXT TXXX TYER UFID USLT WOAF WOAR WOAS WCOM WCOP WPUB WXXX".split()))


def described_property(description):
    key = description.strip(chr(0) + " ").upper()
    names = {"MUSICBRAINZ ALBUM ID": "MUSICBRAINZ_ALBUMID",
             "MUSICBRAINZ ARTIST ID": "MUSICBRAINZ_ARTISTID",
             "MUSICBRAINZ ALBUM ARTIST ID": "MUSICBRAINZ_ALBUMARTISTID",
             "MUSICBRAINZ ALBUM RELEASE COUNTRY": "RELEASECOUNTRY",
             "MUSICBRAINZ ALBUM STATUS": "RELEASESTATUS", "MUSICBRAINZ ALBUM TYPE": "RELEASETYPE",
             "MUSICBRAINZ RELEASE GROUP ID": "MUSICBRAINZ_RELEASEGROUPID",
             "MUSICBRAINZ RELEASE TRACK ID": "MUSICBRAINZ_RELEASETRACKID",
             "MUSICBRAINZ TRACK ID": "MUSICBRAINZ_TRACKID", "MUSICBRAINZ WORK ID": "MUSICBRAINZ_WORKID",
             "ACOUSTID ID": "ACOUSTID_ID", "ACOUSTID FINGERPRINT": "ACOUSTID_FINGERPRINT",
             "MUSICIP PUID": "MUSICIP_PUID"}
    return names.get(key, key)


def synchsafe(data):
    value = 0
    for byte in data:
        value = value * 128 + (byte & 127)
    return value


def id3_texts(payload, language=False):
    if not payload:
        return []
    encoding = payload[0]
    data = payload[4 if language else 1:]
    codec = {0: "latin1", 1: "utf-16", 2: "utf-16-be", 3: "utf-8"}[encoding]
    if encoding == 1 and not data.startswith((bytes([255, 254]), bytes([254, 255]))):
        codec = "utf-16-be"
    return [text.lstrip(chr(0xfeff)) for text in data.decode(codec).split(chr(0))]


def id3_records(tag):
    version, flags = tag[3], tag[5]
    assert version in [2, 3, 4], "unknown ID3 version in preservation check"
    body = tag[10:10 + synchsafe(tag[6:10])]
    if version < 4 and flags & 128:
        body = body.replace(bytes([255, 0]), bytes([255]))
    offset = 0
    if version >= 3 and flags & 64:
        offset = 4 + int.from_bytes(body[:4], "big") if version == 3 else synchsafe(body[:4])
    records, people = [], []
    while offset < len(body) and body[offset]:
        header_size, id_size = (6, 3) if version == 2 else (10, 4)
        name = body[offset:offset + id_size].decode("ascii")
        name = ID3_V22.get(name, name)
        length = int.from_bytes(body[offset + id_size:offset + header_size - (0 if version == 2 else 2)], "big")
        if version == 4:
            length = synchsafe(body[offset + 4:offset + 8])
        end = offset + header_size + length
        assert end <= len(body), "truncated ID3 record"
        payload = body[offset + header_size:end]
        key = ID3_PROPERTY_KEYS.get(name)
        keys = [key] if key else []
        if name in ["TXXX", "COMM", "USLT"]:
            text = id3_texts(payload, name != "TXXX")
            if text:
                if name == "TXXX":
                    keys = [described_property(text[0])]
                else:
                    base = "COMMENT" if name == "COMM" else "LYRICS"
                    keys = [base + (":" + text[0].upper() if text[0] else "")]
        elif name == "WXXX":
            keys = ["URL"]
        elif name == "UFID" and payload.split(bytes([0]), 1)[0] == b"http://musicbrainz.org":
            keys = ["MUSICBRAINZ_TRACKID"]
        elif name in ["TIPL", "IPLS", "TMCL"]:
            text = id3_texts(payload)
            roles = {"PRODUCER": "PRODUCER", "ENGINEER": "ENGINEER", "ARRANGER": "ARRANGER",
                     "DJ-MIX": "DJMIXER", "MIX": "MIXER"}
            for role, value in zip(text[::2], text[1::2]):
                key = "PERFORMER:" + role.upper() if name == "TMCL" else roles.get(role.upper())
                if key:
                    keys.append(key)
                people.append((key, role, value))
        records.append((set(keys), body[offset:end]))
        offset = end
    return records, people


ID3V1_GENRES = set(("Blues|Classic Rock|Country|Dance|Disco|Funk|Grunge|Hip-Hop|Jazz|Metal|New Age|Oldies|Other|Pop|R&B|Rap|Reggae|Rock|Techno|Industrial|Alternative|Ska|Death Metal|Pranks|Soundtrack|Euro-Techno|Ambient|Trip-Hop|Vocal|Jazz+Funk|Fusion|Trance|Classical|Instrumental|Acid|House|Game|Sound Clip|Gospel|Noise|Alternative Rock|Bass|Soul|Punk|Space|Meditative|Instrumental Pop|Instrumental Rock|Ethnic|Gothic|Darkwave|Techno-Industrial|Electronic|Pop-Folk|Eurodance|Dream|Southern Rock|Comedy|Cult|Gangsta|Top 40|Christian Rap|Pop/Funk|Jungle|Native American|Cabaret|New Wave|Psychedelic|Rave|Showtunes|Trailer|Lo-Fi|Tribal|Acid Punk|Acid Jazz|Polka|Retro|Musical|Rock & Roll|Hard Rock|Folk|Folk Rock|National Folk|Swing|Fast Fusion|Bebop|Latin|Revival|Celtic|Bluegrass|Avantgarde|Gothic Rock|Progressive Rock|Psychedelic Rock|Symphonic Rock|Slow Rock|Big Band|Chorus|Easy Listening|Acoustic|Humour|Speech|Chanson|Opera|Chamber Music|Sonata|Symphony|Booty Bass|Primus|Porn Groove|Satire|Slow Jam|Club|Tango|Samba|Folklore|Ballad|Power Ballad|Rhythmic Soul|Freestyle|Duet|Punk Rock|Drum Solo|A Cappella|Euro-House|Dancehall|Goa|Drum & Bass|Club-House|Hardcore Techno|Terror|Indie|Britpop|Worldbeat|Polsk Punk|Beat|Christian Gangsta Rap|Heavy Metal|Black Metal|Crossover|Contemporary Christian|Christian Rock|Merengue|Salsa|Thrash Metal|Anime|Jpop|Synthpop|Abstract|Art Rock|Baroque|Bhangra|Big Beat|Breakbeat|Chillout|Downtempo|Dub|EBM|Eclectic|Electro|Electroclash|Emo|Experimental|Garage|Global|IDM|Illbient|Industro-Goth|Jam Band|Krautrock|Leftfield|Lounge|Math Rock|New Romantic|Nu-Breakz|Post-Punk|Post-Rock|Psytrance|Shoegaze|Space Rock|Trop Rock|World Music|Neoclassical|Audiobook|Audio Theatre|Neue Deutsche Welle|Podcast|Indie Rock|G-Funk|Dubstep|Garage Rock|Psybient").split("|"))


def represented_values(kind, key, values, old):
    if not values or kind not in ["v1", "ape1"]:
        return values
    if len(values) != 1:
        return []
    value = values[0]
    if kind == "ape1":
        return values if value.isascii() else []
    if key == "GENRE":
        return values if value in ID3V1_GENRES else []
    if key == "TRACKNUMBER":
        return values if value.isascii() and value.isdecimal() and str(int(value)) == value and 1 <= int(value) <= 255 else []
    track = old.get("TRACKNUMBER", [])
    track_present = len(track) == 1 and track[0].isascii() and track[0].isdecimal() and (
        str(int(track[0])) == track[0] and 1 <= int(track[0]) <= 255)
    limit = {"TITLE": 30, "ARTIST": 30, "ALBUM": 30, "DATE": 4,
             "COMMENT": 28 if track_present else 30}.get(key)
    return values if limit is not None and len(value) <= limit and value == value.rstrip(" " + chr(0)) and all(
        ord(char) <= 255 for char in value) else []


def verify_legacy_preservation(old, new, patch):
    changed = {entry[0] for entry in patch}
    assert len(old["id3"]) == len(new["id3"]), "ID3 tag count changed"
    for before, after in zip(old["id3"], new["id3"]):
        assert before[3:5] == after[3:5], "ID3 version changed"
        previous, old_people = id3_records(before)
        current, new_people = id3_records(after)
        assert [raw for keys, raw in previous if not keys & changed] == [
            raw for keys, raw in current if not keys & changed], "unrelated ID3 records changed"
        assert [p for p in old_people if p[0] not in changed] == [
            p for p in new_people if p[0] not in changed], "unrelated ID3 credits changed"
        for key, *values in patch:
            if not values:
                assert not any(key in keys for keys, raw in current), "deleted ID3 property survives"
    assert (old["v1"] is None) == (new["v1"] is None), "ID3v1 presence changed"
    if old["v1"] is not None:
        mask = set()
        fields = {"TITLE": (3, 33), "ARTIST": (33, 63), "ALBUM": (63, 93),
                  "DATE": (93, 97), "COMMENT": (97, 125), "TRACKNUMBER": (125, 127), "GENRE": (127, 128)}
        for key in changed:
            if key in fields:
                start, end = fields[key]
                if key == "COMMENT" and not (old["v1"][125] == 0 and old["v1"][126] > 0):
                    end = 127
                mask.update(range(start, end))
        assert bytes(b for i, b in enumerate(old["v1"]) if i not in mask) == bytes(
            b for i, b in enumerate(new["v1"]) if i not in mask), "unrelated ID3v1 fields changed"
    assert (old["ape"] is None) == (new["ape"] is None), "APE presence changed"
    if old["ape"] is not None:
        def untouched(records):
            return [raw for key, flags, raw in records if flags & 6 or key not in changed]
        assert untouched(old["ape"]) == untouched(new["ape"]), "unrelated APE records changed"


def leading_id3(stream):
    """The ID3v2 tags that start the file; leaves the stream after them."""
    tags = []
    while True:
        start = stream.tell()
        header = stream.read(10)
        if header[:3] != b"ID3":
            stream.seek(start)
            break
        size = 0
        for byte in header[6:10]:
            size = (size << 7) | (byte & 127)
        body = stream.read(size + (10 if header[3] == 4 and header[5] & 16 else 0))
        tags.append(header + body)
    return tags


def trailing_tags(stream):
    """The APE records and bytes, the ID3v1 tag, and where the audio before them ends."""
    stream.seek(0, 2)
    audio_end = stream.tell()
    v1 = None
    if audio_end >= 128:
        stream.seek(audio_end - 128)
        tail = stream.read(128)
        if tail[:3] == b"TAG":
            v1 = tail
            audio_end -= 128
    ape = None
    ape_bytes = None
    if audio_end >= 32:
        stream.seek(audio_end - 32)
        footer = stream.read(32)
        if footer[:8] == b"APETAGEX":
            size = int.from_bytes(footer[12:16], "little")
            stream.seek(audio_end - size)
            items = stream.read(size - 32)
            at, ape = 0, []
            for index in range(int.from_bytes(footer[16:20], "little")):
                length = int.from_bytes(items[at:at + 4], "little")
                flags = int.from_bytes(items[at + 4:at + 8], "little")
                key_end = items.index(0, at + 8)
                key = described_property(items[at + 8:key_end].decode("ascii"))
                key = {"TRACK": "TRACKNUMBER", "DISC": "DISCNUMBER", "YEAR": "DATE",
                       "MIXARTIST": "REMIXER"}.get(key, key)
                end = key_end + 1 + length
                assert end <= len(items), "truncated APE record"
                ape.append((key, flags, items[at:end]))
                at = end
            assert at == len(items), "APE count mismatch"
            old_end = audio_end
            audio_end -= size + (32 if int.from_bytes(footer[20:24], "little") & 0x80000000 else 0)
            stream.seek(audio_end)
            ape_bytes = stream.read(old_end - audio_end)
    return ape, ape_bytes, v1, audio_end


def flac_layout(path):
    blocks = []
    with Path(path).open("rb") as stream:
        id3 = leading_id3(stream)
        prefix_size = stream.tell()
        stream.seek(0)
        prefix = stream.read(prefix_size)
        assert stream.read(4) == b"fLaC", "missing FLAC marker"
        while True:
            header = stream.read(4)
            assert len(header) == 4, "truncated FLAC block header"
            size = int.from_bytes(header[1:], "big")
            data = stream.read(size)
            assert len(data) == size, "truncated FLAC block"
            blocks.append((header[0] & 127, data))
            if header[0] & 128:
                break
        audio_start = stream.tell()
        stream.seek(prefix_size)
        metadata = stream.read(audio_start - prefix_size)
        ape, ape_bytes, v1, audio_end = trailing_tags(stream)
    comments = [body for kind, body in blocks if kind == 4]
    assert len(comments) <= 1, "multiple comment blocks"
    return {"prefix": prefix, "blocks": [(k, b) for k, b in blocks if k != 4],
            "comment": comment_fields(comments[0]) if comments else None,
            "encoded": digest_file(path, audio_start, audio_end), "id3": id3, "v1": v1, "ape": ape,
            "metadata": metadata, "ape_bytes": ape_bytes}


APE_TAGGED_MAGICS = (b"wvpk", b"MAC ", b"MPCK", b"MP+")


def ape_tagged(path):
    with Path(path).open("rb") as stream:
        leading_id3(stream)
        return stream.read(4).startswith(APE_TAGGED_MAGICS)


def ape_tagged_layout(path):
    """WavPack, Monkey's Audio or Musepack: ID3v2 tags, the stream, then APE and ID3v1 tags."""
    with Path(path).open("rb") as stream:
        id3 = leading_id3(stream)
        start = stream.tell()
        ape, ape_bytes, v1, audio_end = trailing_tags(stream)
    return {"id3": id3, "encoded": digest_file(path, start, audio_end), "metadata": None,
            "ape": ape, "ape_bytes": ape_bytes, "v1": v1}


def ogg_pages(path):
    with Path(path).open("rb") as stream:
        while True:
            offset = stream.tell()
            header = stream.read(27)
            if not header:
                return
            assert len(header) == 27 and header[:5] == b"OggS\0", "invalid Ogg header"
            laces = stream.read(header[26])
            data = stream.read(sum(laces))
            assert len(laces) == header[26] and len(data) == sum(laces), "truncated Ogg page"
            raw = header + laces + data
            yield offset, raw, laces, data


def ogg_layout(path):
    states = {}
    streams = []
    for offset, raw, laces, data in ogg_pages(path):
        assert crc(raw) == int.from_bytes(raw[22:26], "little"), f"CRC at {offset}"
        serial = int.from_bytes(raw[14:18], "little")
        sequence = int.from_bytes(raw[18:22], "little")
        flags = raw[5]
        state = states.get(serial)
        if state is None or state["ended"]:
            assert flags & 2 and not flags & 1 and sequence == 0, "missing BOS"
            state = {"next": 0, "pending": False, "ended": False, "pieces": [], "number": 0,
                     "serial": serial, "ordinal": len(streams), "encoded": hashlib.sha256(), "raw": hashlib.sha256(),
                     "granules": [], "comment": None, "codec": None, "audio_start": None}
            states[serial] = state
            streams.append(state)
        else:
            assert not flags & 2, "unexpected BOS"
        assert sequence == state["next"], "page sequence"
        assert bool(flags & 1) == state["pending"], "continuation"
        state["next"] = (sequence + 1) & 0xFFFFFFFF
        if laces:
            state["pending"] = laces[-1] == 255
        state["ended"] = bool(flags & 4)
        assert not state["ended"] or not state["pending"], "incomplete EOS"
        state["raw"].update(raw)
        at = 0
        completed = None
        for size in laces:
            state["pieces"].append(data[at:at + size])
            at += size
            if size == 255:
                continue
            packet = b"".join(state["pieces"])
            state["pieces"] = []
            number = state["number"]
            if number == 0:
                if packet.startswith(bytes([1]) + b"vorbis"):
                    state["codec"], state["audio_start"] = "vorbis", 3
                elif packet.startswith(b"OpusHead"):
                    state["codec"], state["audio_start"] = "opus", 2
                elif packet.startswith(bytes([127]) + b"FLAC"):
                    state["codec"] = "flac"
                elif packet.startswith(b"Speex   "):
                    state["codec"], state["audio_start"] = "speex", 2 + int.from_bytes(packet[68:72], "little")
            elif number == 1 and state["codec"]:
                state["comment"] = comment_fields(packet, {"vorbis": 7, "opus": 8, "flac": 4, "speex": 0}[state["codec"]])
            if state["codec"] == "flac" and number >= 1 and state["audio_start"] is None and packet[0] & 128:
                state["audio_start"] = number + 1
            if number != 1 or not state["codec"]:
                state["encoded"].update(struct.pack(">Q", len(packet)))
                state["encoded"].update(packet)
            completed = number
            state["number"] += 1
        if completed is not None and state["audio_start"] is not None and completed >= state["audio_start"]:
            state["granules"].append((completed, int.from_bytes(raw[6:14], "little")))
    assert streams and all(state["ended"] and not state["pieces"] for state in streams), "unfinished logical stream"
    recognized = []
    others = hashlib.sha256()
    for state in streams:
        if state["codec"]:
            assert state["comment"] is not None, "missing comment packet"
            recognized.append({key: state[key] for key in ["serial", "ordinal", "codec", "comment", "granules"]} |
                              {"encoded": state["encoded"].hexdigest()})
        else:
            others.update(state["raw"].digest())
    assert recognized, "unknown Ogg codecs"
    return dict(recognized[0], others=others.hexdigest(), streams=recognized)


def isolate_ogg_streams(path, directory):
    recognized = {stream["ordinal"] for stream in ogg_layout(path)["streams"]}
    active, files = {}, []
    ordinal = -1
    try:
        for offset, raw, laces, data in ogg_pages(path):
            serial = int.from_bytes(raw[14:18], "little")
            if raw[5] & 2:
                ordinal += 1
                stream_path = Path(directory) / f"stream-{ordinal}.ogg"
                active[serial] = stream_path.open("wb") if ordinal in recognized else None
                if ordinal in recognized:
                    files.append(stream_path)
            stream = active.get(serial)
            if stream is not None:
                stream.write(raw)
            if raw[5] & 4 and stream is not None:
                stream.close()
                active[serial] = None
    finally:
        for stream in active.values():
            if stream is not None:
                stream.close()
    return files


def verify_comment_preservation(old, new, patch):
    def field_key(field):
        return field.split(b"=", 1)[0].decode("latin1").upper()
    if old is not None:
        assert new is not None, "comment removed"
        changed = {entry[0] for entry in patch}
        def untouched(fields):
            return [field for field in fields if field_key(field) not in changed]
        assert old[0] == new[0], "vendor changed"
        assert untouched(old[1]) == untouched(new[1]), "untouched raw fields changed"
        assert old[2] == new[2], "comment suffix changed"
    if new is not None:
        for key, *values in patch:
            current = [field.split(b"=", 1)[1].decode("utf-8") for field in new[1]
                       if b"=" in field and field_key(field) == key]
            existed = old is not None and any(b"=" in field and field_key(field) == key for field in old[1])
            writable = all(32 <= ord(char) <= 125 and char != "=" for char in key)
            if values and not current and not writable:
                continue
            if existed or current or not values:
                assert current == values, "targeted comment property differs"


def verify_preservation(before, after, patch, container):
    if container == "flac":
        old, new = flac_layout(before), flac_layout(after)
        for key in ["blocks", "encoded"]:
            assert old[key] == new[key], "FLAC changed " + key
        verify_legacy_preservation(old, new, patch)
        verify_comment_preservation(old["comment"], new["comment"], patch)
    elif container in ["wavpack", "ape", "mpc"]:
        old, new = ape_tagged_layout(before), ape_tagged_layout(after)
        assert old["encoded"] == new["encoded"], "encoded audio changed"
        changed = {entry[0] for entry in patch}
        if old["ape"] is None:
            assert all(key in changed for key, flags, raw in new["ape"] or []), "new APE tag has unlisted keys"
            old["ape"] = new["ape"] and []
        else:
            assert old["ape_bytes"][-24:-20] == new["ape_bytes"][-24:-20], "APE version changed"
        verify_legacy_preservation(old, new, patch)
    else:
        old, new = ogg_layout(before), ogg_layout(after)
        assert old["others"] == new["others"], "Ogg changed unknown streams"
        assert len(old["streams"]) == len(new["streams"]), "Ogg stream count changed"
        for previous, current in zip(old["streams"], new["streams"]):
            for key in ["serial", "encoded", "granules", "codec"]:
                assert previous[key] == current[key], "Ogg changed " + key
            verify_comment_preservation(previous["comment"], current["comment"], patch)
