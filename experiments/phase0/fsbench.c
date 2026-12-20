// Baseline for experiment 2: the same steps as fsbench.cinch, in C.
// Usage: fsbench-c ROOT THREADS
#define _GNU_SOURCE
#include <dirent.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

static uint64_t now(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (uint64_t)ts.tv_sec * 1000000000u + ts.tv_nsec;
}

static char **paths;
static size_t npaths, cap;
static char **bufs;
static size_t *lens;
static const char *root;

// Pre-order walk with sorted entries, like effect/find.
static int cmp(const void *a, const void *b) {
  return strcmp(*(char *const *)a, *(char *const *)b);
}
static void walk(const char *dir) {
  DIR *d = opendir(dir);
  if (!d) return;
  char **names = NULL;
  size_t n = 0, c = 0;
  struct dirent *e;
  while ((e = readdir(d))) {
    if (!strcmp(e->d_name, ".") || !strcmp(e->d_name, "..")) continue;
    if (n == c) names = realloc(names, (c = c ? 2 * c : 64) * sizeof *names);
    names[n++] = strdup(e->d_name);
  }
  closedir(d);
  qsort(names, n, sizeof *names, cmp);
  for (size_t i = 0; i < n; i++) {
    char *p;
    if (asprintf(&p, "%s/%s", dir, names[i]) < 0) exit(9);
    struct stat st;
    if (lstat(p, &st) == 0 && S_ISDIR(st.st_mode)) {
      walk(p);
      free(p);
    } else {
      if (npaths == cap) paths = realloc(paths, (cap = cap ? 2 * cap : 1024) * sizeof *paths);
      paths[npaths++] = p;
    }
    free(names[i]);
  }
  free(names);
}

struct job { size_t k, nthreads; long acc; };

static void *do_read(void *arg) {
  struct job *j = arg;
  for (size_t i = j->k; i < npaths; i += j->nthreads) {
    struct stat st;
    if (stat(paths[i], &st)) exit(5);
    int fd = open(paths[i], O_RDONLY);
    if (fd < 0) exit(5);
    bufs[i] = malloc(st.st_size);
    lens[i] = read(fd, bufs[i], st.st_size);
    close(fd);
    j->acc += lens[i];
  }
  return NULL;
}

static void *do_stat(void *arg) {
  struct job *j = arg;
  for (size_t i = j->k; i < npaths; i += j->nthreads) {
    struct stat st;
    if (stat(paths[i], &st)) exit(6);
    j->acc += st.st_mtim.tv_nsec & 1;
  }
  return NULL;
}

static void *do_write(void *arg) {
  struct job *j = arg;
  char dst[4096], tmp[4096];
  for (size_t i = j->k; i < npaths; i += j->nthreads) {
    // src/dNN/fNNNNN.ldoc -> out/dNN/fNNNNN.html
    const char *rel = paths[i] + strlen(root) + 5;  // skip "ROOT/src/"
    snprintf(dst, sizeof dst, "%s/out/%.3s/%.6s.html", root, rel, rel + 4);
    snprintf(tmp, sizeof tmp, "%s.tmp", dst);
    int fd = open(tmp, O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (fd < 0) exit(7);
    if (write(fd, bufs[i], lens[i]) != (ssize_t)lens[i]) exit(7);
    close(fd);
    if (rename(tmp, dst)) exit(7);
    j->acc++;
  }
  return NULL;
}

static long run(void *(*f)(void *), size_t nthreads) {
  pthread_t th[64];
  struct job jobs[64];
  long acc = 0;
  for (size_t k = 0; k < nthreads; k++) {
    jobs[k] = (struct job){k, nthreads, 0};
    pthread_create(&th[k], NULL, f, &jobs[k]);
  }
  for (size_t k = 0; k < nthreads; k++) {
    pthread_join(th[k], NULL);
    acc += jobs[k].acc;
  }
  return acc;
}

int main(int argc, char **argv) {
  if (argc != 3) return 1;
  root = argv[1];
  size_t nthreads = atoi(argv[2]);
  char src[4096];
  snprintf(src, sizeof src, "%s/src", root);
  uint64_t t0 = now();
  walk(src);
  uint64_t t1 = now();
  bufs = calloc(npaths, sizeof *bufs);
  lens = calloc(npaths, sizeof *lens);
  uint64_t t2 = now();
  long total = run(do_read, nthreads);
  uint64_t t3 = now();
  long odd = run(do_stat, nthreads);
  uint64_t t4 = now();
  long written = run(do_write, nthreads);
  uint64_t t5 = now();
  printf("tasks %zu files %zu bytes %ld written %ld walk_ns %lu read_ns %lu stat_ns %lu write_ns %lu odd %ld\n",
         nthreads, npaths, total, written, t1 - t0, t3 - t2, t4 - t3, t5 - t4, odd);
  return 0;
}
