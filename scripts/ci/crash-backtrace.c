// LD_PRELOADed into the integration shards: prints a C backtrace when one dies on a fatal signal.
// glibc dropped its own version of this (libSegFault.so) in 2.35.
// It also turns off OpenSSL's cleanup at exit, which segfaulted shards whose tests had all passed: a
// thread still ending then walks the per-thread handlers that cleanup has just freed.
#define _GNU_SOURCE
#include <dlfcn.h>
#include <execinfo.h>
#include <signal.h>
#include <stdint.h>
#include <stdlib.h>
#include <unistd.h>

static void crashed(int sig) {
  static const char msg[] = "\n[crash-backtrace]\n";
  void *frames[64];
  signal(sig, SIG_DFL);
  if (write(2, msg, sizeof msg - 1) > 0) backtrace_symbols_fd(frames, backtrace(frames, 64), 2);
  raise(sig);
}

__attribute__((constructor)) static void install(void) {
  static const int fatal[] = {SIGABRT, SIGSEGV, SIGBUS, SIGILL};
  void *frame[1];
  backtrace(frame, 1); // loads the unwinder now: the handler must not allocate from a broken heap
  unsetenv("LD_PRELOAD"); // only the shard itself, not the programs it starts
  for (unsigned i = 0; i < sizeof fatal / sizeof *fatal; i++) signal(fatal[i], crashed);
  int (*openssl_init)(uint64_t, const void *) = (int (*)(uint64_t, const void *))dlsym(RTLD_DEFAULT, "OPENSSL_init_crypto");
  if (openssl_init) openssl_init(0x00080000, NULL); // OPENSSL_INIT_NO_ATEXIT; only the first call decides
}
