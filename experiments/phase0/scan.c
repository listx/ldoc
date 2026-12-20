// Baseline for experiment 1: the same scan as scan.cinch, in C.
// Usage: scan-c FILE ROUNDS
#define _GNU_SOURCE
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

static uint64_t now(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint64_t)ts.tv_sec * 1000000000u + ts.tv_nsec;
}

// A plain scalar validator with an 8-byte ASCII fast path, comparable to
// the shape of Cinch's scalar fallback (not a SIMD validator).
static int utf8_valid(const unsigned char *s, size_t n) {
  size_t i = 0;
  while (i < n) {
    if (i + 8 <= n) {
      uint64_t w;
      memcpy(&w, s + i, 8);
      if ((w & 0x8080808080808080ull) == 0) { i += 8; continue; }
    }
    unsigned c = s[i];
    if (c < 0x80) { i++; continue; }
    size_t len; unsigned min;
    if ((c & 0xE0) == 0xC0) { len = 2; min = 0x80; c &= 0x1F; }
    else if ((c & 0xF0) == 0xE0) { len = 3; min = 0x800; c &= 0x0F; }
    else if ((c & 0xF8) == 0xF0) { len = 4; min = 0x10000; c &= 0x07; }
    else return 0;
    if (i + len > n) return 0;
    for (size_t k = 1; k < len; k++) {
      if ((s[i + k] & 0xC0) != 0x80) return 0;
      c = (c << 6) | (s[i + k] & 0x3F);
    }
    if (c < min || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF)) return 0;
    i += len;
  }
  return 1;
}

struct scan { long lines, sections, checksum; };

static int starts(const char *p, const char *eol, const char *lit) {
  size_t n = strlen(lit);
  return (size_t)(eol - p) >= n && memcmp(p, lit, n) == 0;
}

static struct scan scan(const char *s, size_t n) {
  struct scan r = {0, 0, 0};
  int verb = 0;
  const char *p = s, *end = s + n;
  while (p < end) {
    const char *nl = memchr(p, '\n', end - p);
    const char *eol = nl ? nl : end;
    r.lines++;
    if (verb) {
      if (*p == '.' && starts(p, eol, ".end")) verb = 0;
    } else if (*p == '=') {
      r.sections++;
      r.checksum += p - s;
    } else if (*p == '.' && (starts(p, eol, ".code") || starts(p, eol, ".math"))) {
      verb = 1;
    }
    p = eol + 1;
  }
  return r;
}

int main(int argc, char **argv) {
  if (argc != 3) return 1;
  FILE *f = fopen(argv[1], "rb");
  if (!f) return 3;
  fseek(f, 0, SEEK_END);
  long n = ftell(f);
  fseek(f, 0, SEEK_SET);
  char *buf = malloc(n);
  if (fread(buf, 1, n, f) != (size_t)n) return 3;
  fclose(f);
  int rounds = atoi(argv[2]);
  uint64_t best_v = UINT64_MAX, best_s = UINT64_MAX;
  struct scan r = {0, 0, 0};
  int ok = 0;
  for (int i = 0; i < rounds; i++) {
    uint64_t t0 = now();
    ok = utf8_valid((unsigned char *)buf, n);
    uint64_t t1 = now();
    r = scan(buf, n);
    uint64_t t2 = now();
    if (t1 - t0 < best_v) best_v = t1 - t0;
    if (t2 - t1 < best_s) best_s = t2 - t1;
  }
  printf("bytes %ld valid %s\n", n, ok ? "yes" : "no");
  printf("utf8_ns %lu scan_ns %lu\n", best_v, best_s);
  printf("lines %ld sections %ld checksum %ld\n", r.lines, r.sections, r.checksum);
  return 0;
}
