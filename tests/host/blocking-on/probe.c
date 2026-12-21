// Each connection records its own C lifetime, including the concurrent hook.
#define _POSIX_C_SOURCE 200809L
#include <assert.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdlib.h>
#include <time.h>

typedef struct {
    pthread_t worker;
    atomic_int entered, interrupted, hook_done, returned;
    int expected_hooks;
} Conn;

static atomic_int running, closed;

static int64_t nanos(void) {
    struct timespec now;
    assert(clock_gettime(CLOCK_MONOTONIC, &now) == 0);
    return now.tv_sec * INT64_C(1000000000) + now.tv_nsec;
}

static void pause_ms(long ms) {
    struct timespec delay = {0, ms * 1000000};
    while (nanosleep(&delay, &delay) != 0) {}
}

Conn *bo_new(int64_t hooks) {
    Conn *conn = calloc(1, sizeof *conn);
    assert(conn);
    conn->expected_hooks = hooks;
    return conn;
}

int64_t bo_call(int64_t ms, Conn *conn) {
    int64_t start = nanos();
    conn->worker = pthread_self();
    assert(!atomic_exchange(&conn->entered, 1));
    atomic_fetch_add(&running, 1);
    while (nanos() - start < ms * 1000000 && !conn->interrupted)
        pause_ms(1);
    atomic_fetch_sub(&running, 1);
    conn->returned = 1;
    return nanos() - start;
}

// A cancelled call must release both a copied argument and an untaken
// result, without releasing the borrowed handle in the generated thunk.
typedef struct HewString HewString;
extern HewString *hew_string_clone(const HewString *text);

HewString *bo_echo(Conn *conn, const HewString *text) {
    bo_call(300, conn);
    return hew_string_clone(text);
}

void bo_interrupt(Conn *conn) {
    assert(conn->entered && !conn->returned);
    assert(!pthread_equal(conn->worker, pthread_self()));
    assert(!atomic_exchange(&conn->interrupted, 1));
    // The caller must also wait for a hook that outlasts the C call.
    const char *delay = getenv("BO_HOOK_MS");
    assert(delay);
    long ms = strtol(delay, NULL, 10);
    assert(ms == 25 || ms == 300);
    int64_t start = nanos();
    pause_ms(ms);
    assert(nanos() - start >= ms * 1000000);
    conn->hook_done = 1;
}

void bo_free(Conn *conn) {
    assert(conn->returned);
    assert(conn->interrupted == conn->expected_hooks);
    assert(conn->hook_done == conn->expected_hooks);
    atomic_fetch_add(&closed, 1);
    free(conn);
}

int64_t bo_running(void) { return running; }
int64_t bo_closed(void) { return closed; }
