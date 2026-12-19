#include <pthread.h>
#include <stdint.h>
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t ready = PTHREAD_COND_INITIALIZER;
static void *held;
static int releases;
extern int32_t __real_hew_remote_call_poll(void *);
extern void __real_hew_remote_call_free(void *);
// Hold the first completed acquisition between poll and take. The other
// select arm can win only after this grant belongs to the operation.
int32_t __wrap_hew_remote_call_poll(void *op) {
    int32_t status = __real_hew_remote_call_poll(op);
    pthread_mutex_lock(&lock);
    if (!releases && status == 0) {
        held = op;
        pthread_cond_signal(&ready);
        status = -1;
    }
    pthread_mutex_unlock(&lock);
    return status;
}
void __wrap_hew_remote_call_free(void *op) {
    pthread_mutex_lock(&lock);
    if (op == held) {
        held = NULL;
        releases++;
    }
    pthread_mutex_unlock(&lock);
    __real_hew_remote_call_free(op);
}
int64_t await_grant(void) {
    pthread_mutex_lock(&lock);
    while (!held) pthread_cond_wait(&ready, &lock);
    pthread_mutex_unlock(&lock);
    return 42;
}
int64_t released_grants(void) {
    pthread_mutex_lock(&lock);
    int count = releases;
    pthread_mutex_unlock(&lock);
    return count;
}
