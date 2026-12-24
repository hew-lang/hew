// Divide an unoptimized program into units that LLVM optimizes and emits
// independently, and load one unit back into a worker's own context.
#include "llvm-c/Types.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/Twine.h"
#include "llvm/Bitcode/BitcodeReader.h"
#include "llvm/Bitcode/BitcodeWriter.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/Module.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Support/raw_ostream.h"

#include <cstdint>
#include <memory>
#include <vector>

using namespace llvm;

namespace {

// One row per global value, in module order: functions, then variables.
struct Placement {
  // The units that hold a definition or a copy, one bit each.
  uint64_t units;
  // The unit that emits the only definition other units may refer to.
  uint32_t owner;
  uint32_t kind;
};

enum Kind : uint32_t {
  // A declaration, or a definition only its owner holds.
  Owned = 0,
  // Every unit that uses the value has its own private copy.
  Copied = 1,
  // Other units see the owner's constant without emitting it.
  Visible = 2,
};

// A small constant whose address nothing can observe.
constexpr uint64_t CopiedConstantBytes = 256;
// A constant other units may read through, such as a type descriptor.
constexpr uint64_t VisibleConstantBytes = 1024;

void collectGlobals(const Value *root, SmallPtrSetImpl<const Value *> &seen,
                    SmallVectorImpl<const GlobalValue *> &found) {
  SmallVector<const Value *, 8> pending{root};
  while (!pending.empty()) {
    const Value *value = pending.pop_back_val();
    if (!isa<Constant>(value) || isa<ConstantData>(value) ||
        !seen.insert(value).second)
      continue;
    if (const auto *global = dyn_cast<GlobalValue>(value)) {
      found.push_back(global);
      continue;
    }
    for (const Value *operand : cast<Constant>(value)->operands())
      pending.push_back(operand);
  }
}

} // namespace

// Choose units of about `weight` instructions each and rename what they
// share. Units are runs of the module's own order, so the division depends
// only on the program. Functions of at most `copyLimit` instructions are
// copied into each unit that calls them, which keeps them inlinable. One whose
// address is taken keeps a single identity instead.
// Returns the unit count, or 0 when the module must stay whole.
extern "C" unsigned hewLLVMPartitionModule(
    LLVMModuleRef input, uint64_t weight, unsigned maxUnits, unsigned copyLimit,
    void *output,
    void (*take)(void *, const uint8_t *, size_t, const void *, size_t)) {
  auto &module = *reinterpret_cast<Module *>(input);
  if (!module.getModuleInlineAsm().empty() || !module.alias_empty() ||
      !module.ifunc_empty() || maxUnits > 64)
    return 0;

  uint64_t total = 0;
  DenseMap<const Function *, unsigned> sizes;
  for (const Function &function : module) {
    if (function.isDeclaration())
      continue;
    if (function.hasSection() || function.hasComdat())
      return 0;
    const unsigned size = function.getInstructionCount();
    sizes[&function] = size;
    total += size;
  }
  const unsigned units = static_cast<unsigned>(
      std::min<uint64_t>(maxUnits, total / std::max<uint64_t>(weight, 1)));
  if (units < 2)
    return 0;

  DenseMap<const GlobalValue *, Placement> places;
  const auto copied = [&](const Function &function) {
    return function.hasLocalLinkage() && !function.isPresplitCoroutine() &&
           !function.hasFnAttribute(Attribute::NoInline) &&
           !function.hasAddressTaken() && sizes.lookup(&function) <= copyLimit;
  };
  uint64_t owned = 0;
  for (const Function &function : module)
    if (!function.isDeclaration() && !copied(function))
      owned += sizes.lookup(&function);
  SmallVector<const GlobalValue *, 64> pending;
  uint64_t placed = 0;
  for (const Function &function : module) {
    if (function.isDeclaration())
      continue;
    if (copied(function)) {
      places[&function] = {0, 0, Copied};
      continue;
    }
    const auto unit = static_cast<unsigned>(std::min<uint64_t>(
        units - 1, placed * units / std::max<uint64_t>(owned, 1)));
    placed += sizes.lookup(&function);
    places[&function] = {uint64_t(1) << unit, unit, Owned};
    pending.push_back(&function);
  }
  const DataLayout &layout = module.getDataLayout();
  for (const GlobalVariable &variable : module.globals()) {
    if (variable.isDeclaration())
      continue;
    Kind kind = Owned;
    if (variable.isConstant() && !variable.hasSection() &&
        !variable.isThreadLocal() && variable.hasLocalLinkage()) {
      const uint64_t size = layout.getTypeAllocSize(variable.getValueType());
      if (variable.hasGlobalUnnamedAddr() && size <= CopiedConstantBytes)
        kind = Copied;
      else if (size <= VisibleConstantBytes)
        kind = Visible;
    }
    places[&variable] = {0, 0, kind};
    if (!variable.hasLocalLinkage()) {
      places[&variable].units = 1;
      pending.push_back(&variable);
    }
  }

  // Follow references until every value names all the units that use it.
  DenseMap<const GlobalValue *, SmallVector<const GlobalValue *, 8>> uses;
  for (const Function &function : module) {
    if (function.isDeclaration())
      continue;
    SmallPtrSet<const Value *, 32> seen;
    auto &found = uses[&function];
    for (const Instruction &instruction : instructions(function))
      for (const Value *operand : instruction.operands())
        collectGlobals(operand, seen, found);
  }
  for (const GlobalVariable &variable : module.globals()) {
    if (variable.isDeclaration())
      continue;
    SmallPtrSet<const Value *, 32> seen;
    collectGlobals(variable.getInitializer(), seen, uses[&variable]);
  }
  while (!pending.empty()) {
    const GlobalValue *user = pending.pop_back_val();
    const Placement from = places.lookup(user);
    const uint64_t holders = isa<Function>(user) && from.kind == Owned
                                 ? uint64_t(1) << from.owner
                                 : from.units;
    for (const GlobalValue *used : uses[user]) {
      auto place = places.find(used);
      if (place == places.end() || (place->second.units & holders) == holders)
        continue;
      place->second.units |= holders;
      if (!isa<Function>(used) || place->second.kind == Copied)
        pending.push_back(used);
    }
  }

  std::vector<Placement> rows;
  const auto settle = [&](GlobalValue &value) {
    auto place = places.find(&value);
    if (place == places.end()) {
      rows.push_back({0, 0, Owned});
      return;
    }
    Placement &row = place->second;
    if (!isa<Function>(value))
      row.owner = row.units ? countr_zero(row.units) : 0;
    // Another unit refers to this definition by name. The suffix keeps the
    // name out of reach of native code and the runtime.
    if (row.kind != Copied && value.hasLocalLinkage() &&
        (row.units & (row.units - 1))) {
      value.setName(value.getName() + ".hew");
      value.setLinkage(GlobalValue::ExternalLinkage);
      value.setVisibility(GlobalValue::HiddenVisibility);
      value.setDSOLocal(true);
    }
    rows.push_back(row);
  };
  for (Function &function : module)
    settle(function);
  for (GlobalVariable &variable : module.globals())
    settle(variable);

  SmallVector<char, 0> bytes;
  raw_svector_ostream stream(bytes);
  WriteBitcodeToFile(module, stream);
  take(output, reinterpret_cast<const uint8_t *>(bytes.data()), bytes.size(),
       rows.data(), rows.size() * sizeof(Placement));
  return units;
}

// Load unit `index`. Bodies that belong elsewhere are never read.
extern "C" LLVMModuleRef hewLLVMLoadPartition(LLVMContextRef contextRef,
                                              const uint8_t *data, size_t size,
                                              const void *plan,
                                              size_t planBytes,
                                              unsigned index) {
  auto &context = *reinterpret_cast<LLVMContext *>(contextRef);
  auto parsed = getLazyBitcodeModule(
      MemoryBufferRef(StringRef(reinterpret_cast<const char *>(data), size),
                      "hew.unit"),
      context);
  if (!parsed) {
    consumeError(parsed.takeError());
    return nullptr;
  }
  std::unique_ptr<Module> module = std::move(*parsed);
  const auto *row = static_cast<const Placement *>(plan);
  if (planBytes != (module->size() + module->global_size()) * sizeof(Placement))
    return nullptr;
  const uint64_t bit = uint64_t(1) << index;
  for (Function &function : *module) {
    const Placement place = *row++;
    if (function.isDeclaration())
      continue;
    if (!(place.kind == Copied ? (place.units & bit) != 0
                               : place.owner == index))
      function.deleteBody();
  }
  SmallVector<GlobalVariable *, 16> dead;
  for (GlobalVariable &variable : module->globals()) {
    const Placement place = *row++;
    if (variable.isDeclaration())
      continue;
    if (place.kind == Copied ? (place.units & bit) != 0
                             : place.owner == index && place.units)
      continue;
    if (variable.hasAppendingLinkage()) {
      dead.push_back(&variable);
      continue;
    }
    if (place.kind == Visible && (place.units & bit)) {
      variable.setLinkage(GlobalValue::AvailableExternallyLinkage);
      continue;
    }
    variable.setInitializer(nullptr);
    variable.setLinkage(GlobalValue::ExternalLinkage);
  }
  for (GlobalVariable *variable : dead)
    variable->eraseFromParent();
  if (Error error = module->materializeAll()) {
    consumeError(std::move(error));
    return nullptr;
  }
  return reinterpret_cast<LLVMModuleRef>(module.release());
}
