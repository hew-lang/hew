#include "lld/Common/Driver.h"
#include "llvm/Support/CrashRecoveryContext.h"
#include "llvm/Support/Signals.h"
#include "llvm/Support/raw_ostream.h"

#include <csignal>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <string>

LLD_HAS_DRIVER(wasm)

// LLD reports a fatal error by leaving through the crash recovery context.
// Without one enabled it would exit the whole app. Enabling it, and writing an
// output file, also installs signal handlers. Those belong to the app: Android's
// runtime handles SIGSEGV and SIGQUIT in normal operation. LLVM installs each
// set once, so do that here and put the app's handlers straight back.
static void enable_recovery() {
  struct sigaction app[NSIG];
  bool known[NSIG];
  for (int signal = 1; signal < NSIG; ++signal)
    known[signal] = sigaction(signal, nullptr, &app[signal]) == 0;
  llvm::CrashRecoveryContext::Enable();
  const char *unused = "hew-embed-unused";
  llvm::sys::RemoveFileOnSignal(unused);
  llvm::sys::DontRemoveFileOnSignal(unused);
  for (int signal = 1; signal < NSIG; ++signal)
    if (known[signal])
      sigaction(signal, &app[signal], nullptr);
}

// Returns 0 on success, 1 when the link failed, and 2 when it failed in a way
// that leaves LLD unusable. `messages` receives a malloc'd copy of the
// linker's output, or null when it printed nothing.
extern "C" int hew_lld_wasm(const char *const *args, size_t count, char **messages) {
  std::string text;
  llvm::raw_string_ostream out(text);
  static std::once_flag once;
  std::call_once(once, enable_recovery);
  const lld::Result result = lld::lldMain(llvm::ArrayRef<const char *>(args, count), out, out,
                                          {{lld::Wasm, &lld::wasm::link}});
  out.flush();
  *messages = text.empty() ? nullptr : strdup(text.c_str());
  if (!result.canRunAgain)
    return 2;
  return result.retCode == 0 ? 0 : 1;
}
