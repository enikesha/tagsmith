/* Reference probe on libavformat: reads one path per line on stdin and writes one JSON line per file
   with the audio properties and tags ffmpeg finds, and how long it took.

   avprobe [--mode open|probe] [--values]
     open   avformat_open_input only: container headers, what a tag reader is up against.
     probe  then avformat_find_stream_info, which decodes a few frames: what ffprobe does.
     --values  also write properties and tags (otherwise only path, ok and ns, for timing runs). */
#include <libavformat/avformat.h>
#include <libavutil/dict.h>
#include <libavutil/log.h>
#include <stdlib.h>
#include "jsonl.h"

static void write_dict(FILE *out, const AVDictionary *dict) {
  const AVDictionaryEntry *e = NULL;
  int first = 1;
  fputc('{', out);
  while ((e = av_dict_iterate(dict, e))) {
    if (!first) fputc(',', out);
    first = 0;
    json_str(out, e->key);
    fputc(':', out);
    json_str(out, e->value);
  }
  fputc('}', out);
}

int main(int argc, char **argv) {
  int probe = 0, values = 0;
  for (int i = 1; i < argc; i++) {
    if (!strcmp(argv[i], "--mode") && i + 1 < argc) probe = !strcmp(argv[++i], "probe");
    else if (!strcmp(argv[i], "--values")) values = 1;
    else { fprintf(stderr, "usage: avprobe [--mode open|probe] [--values] < paths\n"); return 2; }
  }
  av_log_set_level(AV_LOG_QUIET);

  static char path[8192];
  while (read_path(stdin, path, sizeof path)) {
    AVFormatContext *fmt = NULL;
    long long start = now_ns();
    int ok = avformat_open_input(&fmt, path, NULL, NULL) == 0;
    if (ok && probe) ok = avformat_find_stream_info(fmt, NULL) >= 0;
    int audio = -1;
    if (ok) audio = av_find_best_stream(fmt, AVMEDIA_TYPE_AUDIO, -1, -1, NULL, 0);
    long long ns = now_ns() - start;

    fputs("{\"path\":", stdout);
    json_str(stdout, path);
    printf(",\"ok\":%s,\"ns\":%lld", ok ? "true" : "false", ns);
    if (ok && values) {
      fputs(",\"container\":", stdout);
      json_str(stdout, fmt->iformat->name);
      if (fmt->duration != AV_NOPTS_VALUE)
        printf(",\"duration\":%.6f", fmt->duration / (double)AV_TIME_BASE);
      if (fmt->bit_rate > 0) printf(",\"container_bit_rate\":%lld", (long long)fmt->bit_rate);
      if (audio >= 0) {
        const AVStream *st = fmt->streams[audio];
        const AVCodecParameters *par = st->codecpar;
        fputs(",\"codec\":", stdout);
        json_str(stdout, avcodec_get_name(par->codec_id));
        printf(",\"sample_rate\":%d,\"channels\":%d", par->sample_rate, par->ch_layout.nb_channels);
        if (par->bits_per_raw_sample > 0) printf(",\"bits_per_sample\":%d", par->bits_per_raw_sample);
        else if (par->bits_per_coded_sample > 0) printf(",\"bits_per_sample\":%d", par->bits_per_coded_sample);
        if (par->bit_rate > 0) printf(",\"bit_rate\":%lld", (long long)par->bit_rate);
        if (st->duration != AV_NOPTS_VALUE)
          printf(",\"stream_duration\":%.6f", st->duration * av_q2d(st->time_base));
        fputs(",\"stream_tags\":", stdout);
        write_dict(stdout, st->metadata);
      }
      fputs(",\"tags\":", stdout);
      write_dict(stdout, fmt->metadata);
    }
    fputs("}\n", stdout);
    avformat_close_input(&fmt);
  }
  return 0;
}
