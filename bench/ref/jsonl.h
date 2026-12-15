/* Shared by the reference probes: JSON Lines output and a per-file clock. */
#ifndef BENCH_JSONL_H
#define BENCH_JSONL_H

#include <stdio.h>
#include <string.h>
#include <time.h>

static inline long long now_ns(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (long long)ts.tv_sec * 1000000000LL + ts.tv_nsec;
}

/* Writes S as a JSON string. Bytes that aren't valid UTF-8 are written as U+FFFD, so one bad tag
   can't make the whole line unreadable. */
static inline void json_str(FILE *out, const char *s) {
  const unsigned char *p = (const unsigned char *)(s ? s : "");
  fputc('"', out);
  while (*p) {
    unsigned char c = *p;
    if (c == '"' || c == '\\') { fputc('\\', out); fputc(c, out); p++; }
    else if (c < 0x20) { fprintf(out, "\\u%04x", c); p++; }
    else if (c < 0x80) { fputc(c, out); p++; }
    else {
      int n = (c >= 0xF0 && c < 0xF5) ? 3 : (c >= 0xE0) ? 2 : (c >= 0xC2 && c < 0xE0) ? 1 : -1;
      int ok = n > 0;
      for (int i = 1; ok && i <= n; i++) ok = (p[i] & 0xC0) == 0x80;
      if (ok) { fwrite(p, 1, n + 1, out); p += n + 1; }
      else { fputs("\\ufffd", out); p++; }
    }
  }
  fputc('"', out);
}

/* Reads one path per line from IN into BUF (newline stripped). Returns 0 at end of input. */
static inline int read_path(FILE *in, char *buf, size_t size) {
  if (!fgets(buf, (int)size, in)) return 0;
  size_t n = strlen(buf);
  if (n && buf[n - 1] == '\n') buf[--n] = 0;
  return 1;
}

#endif
