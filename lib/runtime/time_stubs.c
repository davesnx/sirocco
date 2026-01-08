#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <time.h>

#ifdef __APPLE__
#include <mach/mach_time.h>
static mach_timebase_info_data_t timebase_info;
static int timebase_initialized = 0;
#endif

/* Get monotonic time in nanoseconds */
CAMLprim value caml_clock_gettime_ns(value unit) {
    CAMLparam1(unit);
    int64_t ns;

#ifdef __APPLE__
    if (!timebase_initialized) {
        mach_timebase_info(&timebase_info);
        timebase_initialized = 1;
    }
    uint64_t mach_time = mach_absolute_time();
    ns = (int64_t)(mach_time * timebase_info.numer / timebase_info.denom);
#else
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    ns = (int64_t)ts.tv_sec * 1000000000LL + (int64_t)ts.tv_nsec;
#endif

    CAMLreturn(caml_copy_int64(ns));
}

