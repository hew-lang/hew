// The Hew compiler inside an app. See hew-embed/README.md.
#ifndef HEW_EMBED_H
#define HEW_EMBED_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct HewEmbedCompiler HewEmbedCompiler;

typedef struct {
  char *json;       // {"diagnostics": [...], "used_files": [...]} or {"error": "..."}
  uint8_t *module;  // the wasm module, or NULL when the program has errors
  size_t module_len;
} HewEmbedResult;

// Prepares a compiler for one hew_runtime.wasm. `scratch_dir` must exist and be
// writable. Returns NULL on failure, with a message in `error`.
HewEmbedCompiler *hew_embed_new(const uint8_t *runtime, size_t runtime_len,
                                const char *scratch_dir, char **error);

// Compiles {"entry": "main.hew", "files": [{"path": ..., "source": ...}]}.
HewEmbedResult hew_embed_compile(const HewEmbedCompiler *compiler, const char *project);

void hew_embed_result_free(HewEmbedResult result);
void hew_embed_string_free(char *text);
void hew_embed_free(HewEmbedCompiler *compiler);

#ifdef __cplusplus
}
#endif

#endif
