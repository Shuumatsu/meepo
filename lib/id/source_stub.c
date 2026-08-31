#include <caml/mlvalues.h>
#include <stdint.h>

#if defined(__aarch64__)

CAMLprim value meepo_id_source_ticks(value unit) {
  uint64_t ticks;
  (void)unit;
  __asm__ __volatile__("mrs %0, cntvct_el0" : "=r"(ticks));
  return Val_long((intnat)ticks);
}

#else

#include <time.h>

CAMLprim value meepo_id_source_ticks(value unit) {
  struct timespec now;
  (void)unit;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return Val_long((intnat)((uint64_t)now.tv_sec * 1000000000ull + (uint64_t)now.tv_nsec));
}

#endif
