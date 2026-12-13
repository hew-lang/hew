// Linux-only calibration probe. Link with --wrap=hew_stream_write_start_native
// to count notifications to the caller, including coalesced and late wakes.
// Keep this out of timing runs: the wrapper adds allocation and atomic traffic.
#include "hew_host.h"

#include <inttypes.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
    HewWaker target;
    atomic_size_t refs;
} Counter;

static atomic_uint_fast64_t starts, wakes;

static void retain(void *context) {
    Counter *counter = context;
    atomic_fetch_add_explicit(&counter->refs, 1, memory_order_relaxed);
}

static void release(void *context) {
    Counter *counter = context;
    if (atomic_fetch_sub_explicit(&counter->refs, 1, memory_order_acq_rel) == 1) {
        counter->target.release(counter->target.context);
        free(counter);
    }
}

static void wake(void *context) {
    Counter *counter = context;
    atomic_fetch_add_explicit(&wakes, 1, memory_order_relaxed);
    counter->target.wake(counter->target.context);
}

extern void *__real_hew_stream_write_start_native(void *, const HewWaker *, void *,
                                                  const void *, const void *, bool,
                                                  const void *, int32_t *);

void *__wrap_hew_stream_write_start_native(void *sink, const HewWaker *waker, void *data,
                                           const void *layout, const void *parent, bool park,
                                           const void *sink_layout, int32_t *status) {
    Counter *counter = malloc(sizeof(*counter));
    if (!counter) abort();
    counter->target = *waker;
    atomic_init(&counter->refs, 1);
    waker->retain(waker->context);
    atomic_fetch_add_explicit(&starts, 1, memory_order_relaxed);
    HewWaker observed = {counter, wake, retain, release};
    void *operation = __real_hew_stream_write_start_native(
        sink, &observed, data, layout, parent, park, sink_layout, status);
    release(counter);
    return operation;
}

__attribute__((destructor)) static void report(void) {
    fprintf(stderr, "writes %" PRIuFAST64 " wakes %" PRIuFAST64 "\n",
            atomic_load(&starts), atomic_load(&wakes));
}
