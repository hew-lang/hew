#include "lld/Common/Driver.h"
#include "llvm/Support/CrashRecoveryContext.h"
#include "llvm/Support/raw_ostream.h"

#include <cstdlib>
#include <cstring>
#include <string>

LLD_HAS_DRIVER(wasm)

// Returns 0 on success, 1 when the link failed, and 2 when it failed in a way
// that leaves LLD unusable. `messages` receives a malloc'd copy of the
// linker's output, or null when it printed nothing.
extern "C" int hew_embed_wasm_ld(const char *const *args, size_t count, char **messages) {
  std::string text;
  llvm::raw_string_ostream out(text);
  // LLD reports a fatal error by leaving through the crash recovery context.
  // Without one enabled it would exit the whole app.
  llvm::CrashRecoveryContext::Enable();
  const lld::Result result = lld::lldMain(llvm::ArrayRef<const char *>(args, count), out, out,
                                          {{lld::Wasm, &lld::wasm::link}});
  llvm::CrashRecoveryContext::Disable();
  out.flush();
  *messages = text.empty() ? nullptr : strdup(text.c_str());
  if (!result.canRunAgain)
    return 2;
  return result.retCode == 0 ? 0 : 1;
}
