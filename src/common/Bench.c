/* C11 FFI implementation for polypurs Bench module (cpurs backend).
 *
 * Uses CLOCK_MONOTONIC for sub-microsecond timing precision, volatile barriers
 * to keep benchmark inputs opaque and results live, and strict cpurs ownership
 * conventions (borrowed parameters, owned return values).
 */
#if !defined(_POSIX_C_SOURCE) && !defined(__APPLE__)
#  define _POSIX_C_SOURCE 200809L
#endif

#include "cpurs_runtime.h"

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <time.h>

static bool            g_bench_epoch_init = false;
static struct timespec g_bench_epoch;

/* foreign import benchNow :: Effect Number */
double cpurs_ffi_Bench_benchNow(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    if (CPURS_UNLIKELY(!g_bench_epoch_init)) {
        g_bench_epoch = ts;
        g_bench_epoch_init = true;
        return 0.0;
    }
    double sec = (double)(ts.tv_sec - g_bench_epoch.tv_sec);
    double nsec = (double)(ts.tv_nsec - g_bench_epoch.tv_nsec);
    return sec * 1e6 + nsec * 1e-3;
}

/* foreign import opaque :: forall a. a -> Effect a */
CPURS_NOINLINE cpurs_val_t cpurs_ffi_Bench_opaque(cpurs_val_t a) {
    cpurs_inc(a);
    volatile cpurs_val_t barrier = a;
    return barrier;
}

/* foreign import formatNumber :: Number -> String */
cpurs_str_t *cpurs_ffi_Bench_formatNumber(double n) {
    char buf[64];
    int len = snprintf(buf, sizeof(buf), "%.6f", n);
    if (len <= 0) {
        return cpurs_empty_str();
    }
    if ((size_t)len >= sizeof(buf)) {
        len = (int)(sizeof(buf) - 1u);
    }
    return cpurs_str_from_literal(buf, (uint32_t)len);
}

/* foreign import measureBatch :: Int -> Int -> Effect Int -> Effect Number */
double cpurs_ffi_Bench_measureBatch(
    int32_t     iterations,
    int32_t     expected,
    cpurs_val_t action
) {
    if (iterations <= 0) {
        cpurs_panic("Bench.measureBatch: iterations must be positive");
    }

    volatile cpurs_val_t act_barrier = action;
    cpurs_val_t act = act_barrier;
    volatile int32_t sink = 0;
    int32_t result = 0;

    struct timespec t0;
    struct timespec t1;
    clock_gettime(CLOCK_MONOTONIC, &t0);
    for (int32_t i = 0; i < iterations; i++) {
        cpurs_inc(act);
        cpurs_val_t rv = cpurs_run_effect(act);
        result = cpurs_unbox_int(rv);
        cpurs_dec(rv);
        sink = result;
    }
    clock_gettime(CLOCK_MONOTONIC, &t1);
    (void)sink;

    if (CPURS_UNLIKELY(result != expected)) {
        cpurs_panic("Unstable benchmark result");
    }

    double elapsed_us =
        (double)(t1.tv_sec - t0.tv_sec) * 1e6 +
        (double)(t1.tv_nsec - t0.tv_nsec) * 1e-3;
    return elapsed_us / (double)iterations;
}
