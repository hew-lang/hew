// Divide an unoptimized program into units that LLVM optimizes and emits
// independently.
#include "llvm-c/Types.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/Twine.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/Module.h"
#include "llvm/Support/xxhash.h"
#include "llvm/Transforms/Utils/Cloning.h"
#include "llvm/Transforms/Utils/ValueMapper.h"

#include <cstdint>
#include <memory>
#include <vector>

using namespace llvm;

namespace {

// A set of units.
struct Units {
  static constexpr unsigned Limit = 128;
  uint64_t words[Limit / 64] = {};

  static Units only(unsigned unit) {
    Units units;
    units.words[unit / 64] = uint64_t(1) << (unit % 64);
    return units;
  }
  bool has(unsigned unit) const {
    return (words[unit / 64] >> (unit % 64)) & 1;
  }
  // Add `other`, and return whether that added any.
  bool add(const Units &other) {
    bool grew = false;
    for (unsigned word = 0; word < Limit / 64; ++word) {
      grew |= (other.words[word] & ~words[word]) != 0;
      words[word] |= other.words[word];
    }
    return grew;
  }
  unsigned count() const {
    unsigned total = 0;
    for (uint64_t word : words)
      total += popcount(word);
    return total;
  }
  unsigned first() const {
    for (unsigned word = 0; word < Limit / 64; ++word)
      if (words[word])
        return word * 64 + countr_zero(words[word]);
    return 0;
  }
};

struct Placement {
  // The units that hold a definition or a copy.
  Units units;
  // The unit that emits the only definition other units may refer to.
  uint32_t owner;
  uint32_t kind;
};

enum Kind : uint32_t {
  // Only its owner holds the definition.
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
// The fault site ids of one body. Edits elsewhere change them, so they live
// with the site table and other units load them.
constexpr StringLiteral BodySitesPrefix = "__hew_body_sites.";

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

using Places = DenseMap<const GlobalValue *, Placement>;

// Builds the module of one unit. It takes the bodies only this unit holds out
// of the program, copies the others, and declares what they refer to when a
// body or an initializer first names it.
class UnitBuilder final : public ValueMaterializer {
public:
  UnitBuilder(Module &program, const Places &places, unsigned index)
      : places(places), index(index),
        unit(std::make_unique<Module>("hew.unit", program.getContext())),
        mapper(values, RF_IgnoreMissingLocals, nullptr, this) {
    unit->setSourceFileName(program.getSourceFileName());
    unit->setTargetTriple(program.getTargetTriple());
    unit->setDataLayout(program.getDataLayout());
  }

  std::unique_ptr<Module> build(Module &program, ArrayRef<Function *> functions,
                                ArrayRef<GlobalVariable *> variables) {
    // The unit keeps the program's order of definitions.
    for (Function *function : functions)
      values[function] = add(*function, function->getLinkage());
    for (GlobalVariable *variable : variables) {
      const Placement place = places.lookup(variable);
      const bool visible = place.kind == Visible && place.owner != index;
      values[variable] = add(*variable, variable->getValueType(),
                             visible ? GlobalValue::AvailableExternallyLinkage
                                     : variable->getLinkage());
    }
    for (Function *function : functions) {
      auto *target = cast<Function>(values[function]);
      if (places.lookup(function).kind == Copied)
        copyBody(*function, *target);
      else
        takeBody(*function, *target);
    }
    for (GlobalVariable *variable : variables) {
      auto *target = cast<GlobalVariable>(values[variable]);
      target->setInitializer(mapper.mapConstant(*variable->getInitializer()));
      mapper.remapGlobalObjectMetadata(*target);
    }
    // Copying a body names a list of compile units even where there are none.
    if (NamedMDNode *none = unit->getNamedMetadata("llvm.dbg.cu"))
      unit->eraseNamedMetadata(none);
    for (const NamedMDNode &named : program.named_metadata()) {
      NamedMDNode *target = unit->getOrInsertNamedMetadata(named.getName());
      for (const MDNode *node : named.operands())
        target->addOperand(mapper.mapMDNode(*node));
    }
    return std::move(unit);
  }

  Value *materialize(Value *value) override {
    if (auto *function = dyn_cast<Function>(value)) {
      Function *target = add(*function, declaredLinkage(*function));
      target->setPersonalityFn(nullptr);
      target->setPrefixData(nullptr);
      target->setPrologueData(nullptr);
      return target;
    }
    if (auto *variable = dyn_cast<GlobalVariable>(value)) {
      Type *type = variable->getValueType();
      // The size of another unit's table is no part of this one.
      if (places.count(variable) && variable->isConstant() &&
          unit->getDataLayout().getTypeAllocSize(type) > VisibleConstantBytes)
        type = Type::getInt8Ty(unit->getContext());
      return add(*variable, type, declaredLinkage(*variable));
    }
    return nullptr;
  }

private:
  GlobalValue::LinkageTypes declaredLinkage(const GlobalValue &value) const {
    return places.count(&value) ? GlobalValue::ExternalLinkage
                                : value.getLinkage();
  }

  Function *add(const Function &function, GlobalValue::LinkageTypes linkage) {
    Function *target = Function::Create(function.getFunctionType(), linkage,
                                        function.getAddressSpace(),
                                        function.getName(), unit.get());
    target->copyAttributesFrom(&function);
    return target;
  }

  GlobalVariable *add(const GlobalVariable &variable, Type *type,
                      GlobalValue::LinkageTypes linkage) {
    auto *target = new GlobalVariable(*unit, type, variable.isConstant(),
                                      linkage, nullptr, variable.getName(),
                                      nullptr, variable.getThreadLocalMode(),
                                      variable.getAddressSpace());
    target->copyAttributesFrom(&variable);
    target->copyMetadata(&variable, 0);
    return target;
  }

  void takeBody(Function &function, Function &target) {
    target.stealArgumentListFrom(function);
    target.splice(target.end(), &function);
    target.copyMetadata(&function, 0);
    mapper.remapFunction(target);
  }

  void copyBody(const Function &function, Function &target) {
    for (auto [from, to] : zip(function.args(), target.args()))
      values[&from] = &to;
    SmallVector<ReturnInst *, 8> returns;
    CloneFunctionInto(&target, &function, values,
                      CloneFunctionChangeType::DifferentModule, returns, "",
                      nullptr, nullptr, this);
  }

  const Places &places;
  const unsigned index;
  std::unique_ptr<Module> unit;
  ValueToValueMapTy values;
  ValueMapper mapper;
};

} // namespace

// Choose units of about `weight` instructions each and rename what they
// share. Units are runs of the module's own order. A run ends at a function
// that its own name and size select, so an edit moves only the ends near it.
// The last unit holds the program's tables, which almost every edit changes.
// Functions of at most `copyLimit` instructions are copied into each unit that
// calls them, which keeps them inlinable. One whose address is taken keeps a
// single identity instead. Passes the unit count and each unit's module to
// `take`, in order, and returns the count, or returns 0 when the module must
// stay whole. A divided module has lost the bodies its units took.
extern "C" unsigned
hewLLVMPartitionModule(LLVMModuleRef input, uint64_t weight, unsigned maxUnits,
                       unsigned copyLimit, void *output,
                       void (*take)(void *, uint32_t, LLVMModuleRef)) {
  auto &module = *reinterpret_cast<Module *>(input);
  if (!module.getModuleInlineAsm().empty() || !module.alias_empty() ||
      !module.ifunc_empty() || maxUnits < 3 || maxUnits > Units::Limit)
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
  if (total / std::max<uint64_t>(weight, 1) < 2)
    return 0;

  Places places;
  const auto copied = [&](const Function &function) {
    return function.hasLocalLinkage() && !function.isPresplitCoroutine() &&
           !function.hasFnAttribute(Attribute::NoInline) &&
           !function.hasAddressTaken() && sizes.lookup(&function) <= copyLimit;
  };
  uint64_t owned = 0;
  for (const Function &function : module)
    if (!function.isDeclaration() && !copied(function))
      owned += sizes.lookup(&function);
  while (owned / weight >= maxUnits / 4 * 3)
    weight *= 2;
  const uint64_t least = std::max<uint64_t>(weight / 2, 1);
  SmallVector<const GlobalValue *, 64> pending;
  uint64_t placed = 0;
  unsigned unit = 0;
  for (const Function &function : module) {
    if (function.isDeclaration())
      continue;
    if (copied(function)) {
      places[&function] = {{}, 0, Copied};
      continue;
    }
    const uint64_t size = sizes.lookup(&function);
    if (unit + 2 < maxUnits && placed >= least &&
        (placed >= 2 * weight ||
         xxh3_64bits(function.getName()) % least < size)) {
      ++unit;
      placed = 0;
    }
    placed += size;
    places[&function] = {Units::only(unit), unit, Owned};
    pending.push_back(&function);
  }
  if (unit == 0)
    return 0;
  const unsigned tables = unit + 1;
  const unsigned units = tables + 1;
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
    if (variable.getName().starts_with(BodySitesPrefix)) {
      places[&variable] = {Units::only(tables), tables, Owned};
      continue;
    }
    places[&variable] = {{}, 0, kind};
    if (!variable.hasLocalLinkage()) {
      places[&variable].units = Units::only(tables);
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
    const Units holders = isa<Function>(user) && from.kind == Owned
                              ? Units::only(from.owner)
                              : from.units;
    for (const GlobalValue *used : uses[user]) {
      auto place = places.find(used);
      if (place == places.end() || !place->second.units.add(holders))
        continue;
      if (!isa<Function>(used) || place->second.kind == Copied)
        pending.push_back(used);
    }
  }

  std::vector<SmallVector<Function *, 0>> functions(units);
  std::vector<SmallVector<GlobalVariable *, 0>> variables(units);
  // Another unit refers to a shared definition by name. The suffix keeps the
  // name out of reach of native code and the runtime.
  const auto share = [&](GlobalValue &value, const Placement &place) {
    if (place.kind == Copied || !value.hasLocalLinkage() ||
        place.units.count() < 2)
      return;
    value.setName(value.getName() + ".hew");
    value.setLinkage(GlobalValue::ExternalLinkage);
    value.setVisibility(GlobalValue::HiddenVisibility);
    value.setDSOLocal(true);
  };
  for (Function &function : module) {
    if (function.isDeclaration())
      continue;
    const Placement &place = places.find(&function)->second;
    share(function, place);
    for (unsigned index = 0; index < units; ++index)
      if (place.kind == Copied ? place.units.has(index) : place.owner == index)
        functions[index].push_back(&function);
  }
  for (GlobalVariable &variable : module.globals()) {
    if (variable.isDeclaration())
      continue;
    Placement &place = places.find(&variable)->second;
    // A program's tables stay in the last unit, whatever reads them.
    place.owner = place.units.has(tables) ? tables : place.units.first();
    share(variable, place);
    for (unsigned index = 0; index < units; ++index)
      if (place.units.has(index) &&
          (place.kind != Owned || place.owner == index))
        variables[index].push_back(&variable);
  }

  for (unsigned index = 0; index < units; ++index) {
    const auto unit = UnitBuilder(module, places, index)
                          .build(module, functions[index], variables[index]);
    take(output, units, reinterpret_cast<LLVMModuleRef>(unit.get()));
  }
  return units;
}
