// SDK callbacks connect the ordinary typed node service to its component host.
#include "hew.h"
#include "hew_host.h"
#include <assert.h>
#include <stdbool.h>

typedef struct LiveControlCallbacks {
    void *context;
    void (*prepare)(void *, const HewBytes *, void *, void *, void *);
    void (*replace)(void *, const HewText *, uint64_t, uint64_t, void *, void *, void *, void *, void *);
    void (*status)(void *, void *, void *, void *, void *);
    void (*route)(void *, bool, uint64_t, const HewText *, const HewText *, const HewText *, void *, void *, void *);
    void (*transform)(void *, const HewText *, const HewText *, bool, bool, const HewBytes *, const HewText *, const HewText *,
                      void *, void *, void *, void *);
    void (*preview)(void *, const HewText *, const HewText *, uint64_t, void *, void *, void *);
} LiveControlCallbacks;

static LiveControlCallbacks callbacks;

void live_control_install_v5(const LiveControlCallbacks *value) {
    assert(value != NULL && callbacks.context == NULL);
    callbacks = *value;
}

void live_control_uninstall(void) {
    callbacks = (LiveControlCallbacks){0};
}

void live_control_prepare(const HewBytes *artifact, void *status, void *digest, void *error) {
    callbacks.prepare(callbacks.context, artifact, status, digest, error);
}

void live_control_replace(const HewText *digest, uint64_t predecessor, uint64_t within_ms,
                          void *status, void *epoch, void *identity, void *accepted, void *error) {
    callbacks.replace(callbacks.context, digest, predecessor, within_ms, status, epoch, identity, accepted, error);
}

void live_control_status(void *status, void *epoch, void *digest, void *error) {
    callbacks.status(callbacks.context, status, epoch, digest, error);
}

void live_control_route(bool guarded, uint64_t epoch, const HewText *digest,
                        const HewText *source, const HewText *body, void *status, void *accepted, void *error) {
    callbacks.route(callbacks.context, guarded, epoch, digest, source, body, status, accepted, error);
}

void live_control_transform(const HewText *submitter, const HewText *digest, bool portable_only, bool supplied, const HewBytes *component,
                            const HewText *source, const HewText *body,
                            void *status, void *disposition, void *output, void *error) {
    callbacks.transform(callbacks.context, submitter, digest, portable_only, supplied, component, source, body,
                        status, disposition, output, error);
}

void live_control_preview(const HewText *digest, const HewText *input, uint64_t within_ms,
                          void *status, void *outcome, void *error) {
    callbacks.preview(callbacks.context, digest, input, within_ms, status, outcome, error);
}
