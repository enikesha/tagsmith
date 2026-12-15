/* Drops the page cache of each file named on stdin (one path per line), so the next reader of it
   meets the disk. Touches only those files' pages, nothing system-wide. */
#define _GNU_SOURCE
#include <fcntl.h>
#include <unistd.h>
#include "jsonl.h"

int main(void) {
  static char path[8192];
  int failed = 0;
  while (read_path(stdin, path, sizeof path)) {
    int fd = open(path, O_RDONLY);
    if (fd < 0 || posix_fadvise(fd, 0, 0, POSIX_FADV_DONTNEED) != 0) failed++;
    if (fd >= 0) close(fd);
  }
  if (failed) fprintf(stderr, "evict: %d files not evicted\n", failed);
  return 0;
}
