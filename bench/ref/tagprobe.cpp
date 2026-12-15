// Reference probe on TagLib 2.x (C++): reads one path per line on stdin and writes one JSON line per
// file with the audio properties and tags TagLib finds, and how long it took.
//
//   tagprobe [--style fast|average|accurate] [--values]
//     --values  also write properties and tags (otherwise only path, ok and ns, for timing runs).
#include <taglib/fileref.h>
#include <taglib/tpropertymap.h>
#include <taglib/flacfile.h>
#include <taglib/flacproperties.h>
#include <taglib/mpegfile.h>
#include <taglib/mpegproperties.h>
#include <taglib/mp4file.h>
#include <taglib/mp4properties.h>
#include <taglib/vorbisfile.h>
#include <taglib/opusfile.h>
#include <taglib/oggflacfile.h>
#include <taglib/wavfile.h>
#include <taglib/aifffile.h>
#include <taglib/wavpackfile.h>
#include <taglib/apefile.h>
#include <taglib/dsffile.h>
#include <taglib/dsdifffile.h>
#include <taglib/asffile.h>
#include <taglib/asfproperties.h>
#include <taglib/mpcfile.h>
#include <cstring>
#include "jsonl.h"

using namespace TagLib;

namespace {

struct Format {
  const char *container;
  const char *codec;
  int bits;  // 0 when the format has no such thing (lossy codecs)
};

Format format_of(File *file) {
  if (auto *f = dynamic_cast<MPEG::File *>(file)) {
    auto *p = f->audioProperties();
    int layer = p ? p->layer() : 3;
    return {"mp3", layer == 3 ? "mp3" : layer == 2 ? "mp2" : "mp1", 0};
  }
  if (auto *f = dynamic_cast<FLAC::File *>(file))
    return {"flac", "flac", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<MP4::File *>(file)) {
    auto *p = f->audioProperties();
    bool alac = p && p->codec() == MP4::Properties::ALAC;
    return {"mp4", alac ? "alac" : "aac", alac && p ? p->bitsPerSample() : 0};
  }
  if (dynamic_cast<Ogg::Vorbis::File *>(file)) return {"ogg", "vorbis", 0};
  if (dynamic_cast<Ogg::Opus::File *>(file)) return {"ogg", "opus", 0};
  if (auto *f = dynamic_cast<Ogg::FLAC::File *>(file))
    return {"ogg", "flac", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<RIFF::WAV::File *>(file))
    return {"wav", "pcm", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<RIFF::AIFF::File *>(file))
    return {"aiff", "pcm", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<WavPack::File *>(file))
    return {"wavpack", "wavpack", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<APE::File *>(file))
    return {"ape", "ape", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<DSF::File *>(file))
    return {"dsf", "dsd", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<DSDIFF::File *>(file))
    return {"dff", "dsd", f->audioProperties() ? f->audioProperties()->bitsPerSample() : 0};
  if (auto *f = dynamic_cast<ASF::File *>(file)) {
    auto *p = f->audioProperties();
    if (!p) return {"asf", "wma", 0};
    switch (p->codec()) {
      case ASF::Properties::WMA1: return {"asf", "wma1", 0};
      case ASF::Properties::WMA2: return {"asf", "wma2", 0};
      case ASF::Properties::WMA9Pro: return {"asf", "wma-pro", 0};
      case ASF::Properties::WMA9Lossless: return {"asf", "wma-lossless", p->bitsPerSample()};
      default: return {"asf", "wma", 0};
    }
  }
  if (dynamic_cast<MPC::File *>(file)) return {"mpc", "musepack", 0};
  return {"other", "other", 0};
}

void write_tags(FILE *out, const PropertyMap &tags) {
  fputc('{', out);
  bool first = true;
  for (const auto &[key, values] : tags) {
    if (!first) fputc(',', out);
    first = false;
    json_str(out, key.toCString(true));
    fputs(":[", out);
    bool first_value = true;
    for (const auto &value : values) {
      if (!first_value) fputc(',', out);
      first_value = false;
      json_str(out, value.toCString(true));
    }
    fputc(']', out);
  }
  fputc('}', out);
}

}  // namespace

int main(int argc, char **argv) {
  auto style = AudioProperties::Average;
  bool values = false;
  for (int i = 1; i < argc; i++) {
    if (!strcmp(argv[i], "--style") && i + 1 < argc) {
      const char *s = argv[++i];
      style = !strcmp(s, "fast") ? AudioProperties::Fast
            : !strcmp(s, "accurate") ? AudioProperties::Accurate : AudioProperties::Average;
    } else if (!strcmp(argv[i], "--values")) {
      values = true;
    } else {
      fprintf(stderr, "usage: tagprobe [--style fast|average|accurate] [--values] < paths\n");
      return 2;
    }
  }

  static char path[8192];
  while (read_path(stdin, path, sizeof path)) {
    long long start = now_ns();
    FileRef ref(path, true, style);
    bool ok = !ref.isNull();
    PropertyMap tags;
    if (ok) tags = ref.properties();  // tag text is part of the work being timed
    long long ns = now_ns() - start;

    fputs("{\"path\":", stdout);
    json_str(stdout, path);
    printf(",\"ok\":%s,\"ns\":%lld", ok ? "true" : "false", ns);
    if (ok && values) {
      Format format = format_of(ref.file());
      fputs(",\"container\":", stdout);
      json_str(stdout, format.container);
      fputs(",\"codec\":", stdout);
      json_str(stdout, format.codec);
      if (format.bits > 0) printf(",\"bits_per_sample\":%d", format.bits);
      if (auto *p = ref.audioProperties()) {
        printf(",\"duration\":%.3f,\"bit_rate\":%d,\"sample_rate\":%d,\"channels\":%d",
               p->lengthInMilliseconds() / 1000.0, p->bitrate() * 1000, p->sampleRate(),
               p->channels());
      }
      fputs(",\"tags\":", stdout);
      write_tags(stdout, tags);
    }
    fputs("}\n", stdout);
  }
  return 0;
}
