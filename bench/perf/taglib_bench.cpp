// Native C++ TagLib 2.x performance benchmark harness.
//
// Compile:
//   clang++ -O3 -std=c++17 bench/perf/taglib_bench.cpp $(pkg-config --cflags --libs taglib) -o taglib_bench
//
// Usage:
//   taglib_bench --op <OP> --list <TSV> [--warmup-list <TSV>] [--rounds N] [--warmup W] [--cover <JPEG>]

#include <taglib/fileref.h>
#include <taglib/tbytevector.h>
#include <taglib/tpropertymap.h>
#include <taglib/tvariant.h>

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <ctime>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

using namespace TagLib;

namespace {

inline long long now_ns() {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return static_cast<long long>(ts.tv_sec) * 1000000000LL + ts.tv_nsec;
}

struct Entry {
  std::string path;
  std::string format;
  std::string track;
  std::string title;
  std::string artist;
};

std::vector<Entry> load_tsv(const std::string &path) {
  std::vector<Entry> out;
  std::ifstream in(path);
  std::string line;
  while (std::getline(in, line)) {
    if (line.empty()) continue;
    Entry e;
    std::stringstream ss(line);
    std::getline(ss, e.path, '\t');
    std::getline(ss, e.format, '\t');
    std::getline(ss, e.track, '\t');
    std::getline(ss, e.title, '\t');
    std::getline(ss, e.artist, '\t');
    out.push_back(std::move(e));
  }
  return out;
}

ByteVector read_file_bytes(const std::string &path) {
  std::ifstream in(path, std::ios::binary | std::ios::ate);
  if (!in) return ByteVector();
  std::streamsize sz = in.tellg();
  in.seekg(0, std::ios::beg);
  ByteVector bv(static_cast<unsigned int>(sz), 0);
  if (sz > 0) in.read(bv.data(), sz);
  return bv;
}

void write_json_str(FILE *out, const std::string &s) {
  fputc('"', out);
  for (unsigned char c : s) {
    if (c == '"' || c == '\\') {
      fputc('\\', out);
      fputc(c, out);
    } else if (c < 0x20) {
      fprintf(out, "\\u%04x", c);
    } else {
      fputc(c, out);
    }
  }
  fputc('"', out);
}

struct OpResult {
  bool ok;
  long long metric;
  std::string error;
};

// Prevent compiler from optimizing away read audio properties.
volatile long long g_sink = 0;

OpResult run_one(const std::string &op, const Entry &e, const List<VariantMap> &cover_list) {
  if (op == "read_meta") {
    FileRef ref(e.path.c_str(), true, AudioProperties::Average);
    if (ref.isNull()) return {false, 0, "FileRef isNull"};
    if (auto *p = ref.audioProperties()) {
      g_sink += p->lengthInMilliseconds() + p->sampleRate() + p->channels() + p->bitrate();
    }
    PropertyMap props = ref.properties();
    return {true, static_cast<long long>(props.size()), ""};
  }
  if (op == "read_artwork") {
    FileRef ref(e.path.c_str(), true, AudioProperties::Average);
    if (ref.isNull()) return {false, 0, "FileRef isNull"};
    PropertyMap props = ref.properties();
    g_sink += static_cast<long long>(props.size());
    auto pics = ref.complexProperties("PICTURE");
    if (pics.isEmpty()) return {false, 0, "No PICTURE complex property"};
    auto it = pics.front().find("data");
    if (it == pics.front().end()) return {false, 0, "PICTURE missing data"};
    ByteVector bv = it->second.toByteVector();
    if (bv.isEmpty()) return {false, 0, "Empty picture data"};
    g_sink += static_cast<unsigned char>(bv[0]);
    return {true, static_cast<long long>(bv.size()), ""};
  }
  if (op == "write_small") {
    FileRef ref(e.path.c_str(), false);
    if (ref.isNull()) return {false, 0, "FileRef isNull"};
    PropertyMap props = ref.properties();
    props.replace("TITLE", StringList(String("Edited — " + e.title, String::UTF8)));
    props.replace("COMMENT", StringList(String("Updated in small-edit perf benchmark", String::UTF8)));
    ref.setProperties(props);
    if (!ref.save()) return {false, 0, "save() returned false"};
    return {true, 1, ""};
  }
  if (op == "write_batch") {
    FileRef ref(e.path.c_str(), false);
    if (ref.isNull()) return {false, 0, "FileRef isNull"};
    PropertyMap props = ref.properties();
    props.replace("TITLE", StringList(String("Remastered — " + e.title, String::UTF8)));
    props.replace("ARTIST", StringList(String("Jan Morgenstern", String::UTF8)));
    props.replace("ALBUM", StringList(String("Sintel (10th Anniversary Collector's Edition)", String::UTF8)));
    props.replace("ALBUMARTIST", StringList(String("Jan Morgenstern", String::UTF8)));
    props.replace("DATE", StringList(String("2020", String::UTF8)));
    StringList genres;
    genres.append(String("Soundtrack", String::UTF8));
    genres.append(String("Orchestral", String::UTF8));
    props.replace("GENRE", genres);
    props.replace("TRACKNUMBER", StringList(String(e.track, String::UTF8)));
    props.replace("DISCNUMBER", StringList(String("1", String::UTF8)));
    props.replace("COMMENT", StringList(String("Batch-tagged with Picard-style metadata update", String::UTF8)));
    props.erase("LABEL");
    ref.setProperties(props);
    if (!ref.save()) return {false, 0, "save() returned false"};
    return {true, 1, ""};
  }
  if (op == "write_noop") {
    FileRef ref(e.path.c_str(), false);
    if (ref.isNull()) return {false, 0, "FileRef isNull"};
    PropertyMap props = ref.properties();
    props.replace("TITLE", StringList(String(e.title, String::UTF8)));
    props.replace("ARTIST", StringList(String(e.artist, String::UTF8)));
    ref.setProperties(props);
    if (!ref.save()) return {false, 0, "save() returned false"};
    return {true, 1, ""};
  }
  if (op == "write_cover") {
    FileRef ref(e.path.c_str(), false);
    if (ref.isNull()) return {false, 0, "FileRef isNull"};
    if (!ref.setComplexProperties("PICTURE", cover_list)) {
      return {false, 0, "setComplexProperties(PICTURE) returned false"};
    }
    if (!ref.save()) return {false, 0, "save() returned false"};
    return {true, 1, ""};
  }
  return {false, 0, "Unknown op: " + op};
}

}  // namespace

int main(int argc, char **argv) {
  std::string op, list_path, warmup_list_path, cover_path;
  int rounds = 1;
  int warmup = 0;

  for (int i = 1; i < argc; i++) {
    std::string arg = argv[i];
    if (arg == "--op" && i + 1 < argc) op = argv[++i];
    else if (arg == "--list" && i + 1 < argc) list_path = argv[++i];
    else if (arg == "--warmup-list" && i + 1 < argc) warmup_list_path = argv[++i];
    else if (arg == "--rounds" && i + 1 < argc) rounds = std::atoi(argv[++i]);
    else if (arg == "--warmup" && i + 1 < argc) warmup = std::atoi(argv[++i]);
    else if (arg == "--cover" && i + 1 < argc) cover_path = argv[++i];
    else {
      fprintf(stderr, "Unknown argument: %s\n", arg.c_str());
      return 2;
    }
  }
  if (op.empty() || list_path.empty()) {
    fprintf(stderr, "--op and --list are required\n");
    return 2;
  }

  List<VariantMap> cover_list;
  if (!cover_path.empty()) {
    ByteVector data = read_file_bytes(cover_path);
    if (data.isEmpty()) {
      fprintf(stderr, "Could not read cover file: %s\n", cover_path.c_str());
      return 2;
    }
    VariantMap pic;
    pic["data"] = data;
    pic["mimeType"] = String("image/jpeg", String::UTF8);
    pic["pictureType"] = String("Front Cover", String::UTF8);
    pic["description"] = String("", String::UTF8);
    cover_list.append(pic);
  }

  auto entries = load_tsv(list_path);
  std::vector<Entry> warmup_entries;
  if (!warmup_list_path.empty()) warmup_entries = load_tsv(warmup_list_path);

  // Warmup outside timing
  for (const auto &e : warmup_entries) {
    run_one(op, e, cover_list);
  }
  for (int w = 0; w < warmup; w++) {
    for (const auto &e : entries) {
      run_one(op, e, cover_list);
    }
  }

  // Timed rounds
  for (int r = 0; r < rounds; r++) {
    for (const auto &e : entries) {
      long long start = now_ns();
      OpResult res = run_one(op, e, cover_list);
      long long ns = now_ns() - start;

      fprintf(stdout, "{\"round\":%d,\"path\":", r);
      write_json_str(stdout, e.path);
      fputs(",\"format\":", stdout);
      write_json_str(stdout, e.format);
      fprintf(stdout, ",\"ok\":%s,\"ns\":%lld,\"metric\":%lld",
              res.ok ? "true" : "false", ns, res.metric);
      if (!res.error.empty()) {
        fputs(",\"error\":", stdout);
        write_json_str(stdout, res.error);
      }
      fputs("}\n", stdout);
    }
    fflush(stdout);
  }
  return 0;
}
