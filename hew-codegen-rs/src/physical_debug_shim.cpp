// LLVM debug operations without an LLVM-C entry point. Pointer-value locations
// need explicit storage after coroutine splitting so the backend keeps address
// and value indirection apart.

#include <cassert>
#include <cstdint>
#include <set>
#include <tuple>
#include <utility>

#include "llvm-c/DebugInfo.h"
#include "llvm-c/TargetMachine.h"
#include "llvm-c/Types.h"
#include "llvm/ADT/APInt.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/MapVector.h"
#include "llvm/ADT/PostOrderIterator.h"
#include "llvm/ADT/SmallPtrSet.h"
#include "llvm/ADT/SmallString.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/ADT/StringRef.h"
#include "llvm/BinaryFormat/Dwarf.h"
#include "llvm/IR/CFG.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/DIBuilder.h"
#include "llvm/IR/DataLayout.h"
#include "llvm/IR/DebugInfoMetadata.h"
#include "llvm/IR/DebugProgramInstruction.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Metadata.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/Value.h"
#include "llvm/Support/Casting.h"
#include "llvm/Support/CodeGen.h"
#include "llvm/Support/MD5.h"
#include "llvm/Target/TargetMachine.h"

using namespace llvm;

static DIBuilder *unwrapBuilder(LLVMDIBuilderRef builder) {
  return reinterpret_cast<DIBuilder *>(builder);
}

template <typename T> static T *unwrapMetadata(LLVMMetadataRef metadata) {
  if (!metadata)
    return nullptr;
  return dyn_cast<T>(reinterpret_cast<Metadata *>(metadata));
}

// LLVM's AArch64 backend (seen in LLVM 22; kept for 23) drops the wrong
// dereference from a spilled frame address with a field offset. Materialize
// the field address after CoroSplit; remove this normalization when both
// backends preserve the original expression.
extern "C" void hewLLVMStabilizeDebugFrameLocations(LLVMModuleRef module) {
  auto *ir = reinterpret_cast<Module *>(module);
  if (!ir->getNamedMetadata("llvm.dbg.cu"))
    return;
  for (auto &function : *ir) {
    // CoroSplit reloads a spilled value at the start of each block that uses
    // it, after the block's debug records are placed and under the user's
    // line. A breakpoint on that line would then stop before the records
    // that say which locals hold a value. The reload is plumbing, so it
    // belongs to line 0.
    for (auto &block : function) {
      DebugLoc previous;
      for (auto &instruction : block) {
        if (!instruction.getName().contains(".reload")) {
          if (instruction.getDebugLoc())
            previous = instruction.getDebugLoc();
          continue;
        }
        if (!instruction.getDebugLoc() || !instruction.getDebugLoc().getLine())
          continue;
        // Mid-line, the reload simply continues the line it interrupts; at
        // the start of a block it has no line yet.
        instruction.setDebugLoc(
            previous ? previous
                     : DebugLoc(DILocation::get(
                           ir->getContext(), 0, 0,
                           instruction.getDebugLoc()->getScope())));
      }
    }
    SmallVector<std::pair<DbgVariableRecord *, Instruction *>, 8> records;
    for (auto &block : function)
      for (auto &instruction : block)
        for (auto &record : instruction.getDbgRecordRange())
          if (auto *variable = dyn_cast<DbgVariableRecord>(&record))
            if (variable->isDbgValue() && !variable->isKillLocation() &&
                !variable->hasArgList() &&
                variable->getNumVariableLocationOps() == 1)
              if (variable->getVariableLocationOp(0)
                      ->getType()
                      ->isPointerTy()) {
                auto ops = variable->getExpression()->getElements();
                unsigned offset = ops.size() == 4 ? 1 : 0;
                if ((ops.size() == 3 || ops.size() == 4) &&
                    (offset == 0 || ops[0] == dwarf::DW_OP_deref) &&
                    ops[offset] == dwarf::DW_OP_plus_uconst &&
                    ops.back() == dwarf::DW_OP_deref)
                  records.push_back({variable, &instruction});
              }

    DenseMap<DILocalVariable *, AllocaInst *> slots;
    for (auto [variable, instruction] : records) {
      auto *pointer = variable->getVariableLocationOp(0);
      auto ops = variable->getExpression()->getElements();
      auto *marker = variable->getMarker();
      DbgMarker suffix;
      suffix.absorbDebugValues(make_range(variable->getIterator(),
                                          marker->getDbgRecordRange().end()),
                               *marker, false);
      IRBuilder<> location(instruction);
      // The address store belongs to the variable's scope, on line 0, so the
      // scope exists in the code even when no source statement lies directly
      // in it; a scope with no code would drop its variables.
      location.SetCurrentDebugLocation(DILocation::get(
          ir->getContext(), 0, 0, variable->getVariable()->getScope()));
      Value *address = pointer;
      if (ops.size() == 4)
        address = location.CreateLoad(pointer->getType(), address);
      address = location.CreateConstGEP1_64(Type::getInt8Ty(ir->getContext()),
                                            address, ops[ops.size() - 2]);
      auto &slot = slots[variable->getVariable()];
      if (!slot) {
        IRBuilder<> entry(&function.getEntryBlock(),
                          function.getEntryBlock().getFirstInsertionPt());
        slot = entry.CreateAlloca(pointer->getType(), nullptr,
                                  "debug.local.address");
      }
      location.CreateStore(address, slot);
      variable->replaceVariableLocationOp(pointer, slot);
      variable->setExpression(DIExpression::get(
          ir->getContext(), {dwarf::DW_OP_deref, dwarf::DW_OP_deref}));
      instruction->getParent()
          ->createMarker(instruction)
          ->absorbDebugValues(suffix, false);
    }
  }
}

// A local whose slot holds its address needs two loads, which LLVM 23 writes
// to CodeView as S_DEFRANGE_REGISTER_REL_INDIR. Windows debuggers up to at
// least 10.0.26100 don't know that record and call the value unavailable.
// Describe the local as a C++ reference in the slot instead, which every
// version reads.
extern "C" void hewLLVMReferToHomedLocals(LLVMModuleRef module) {
  auto *ir = reinterpret_cast<Module *>(module);
  if (!ir->getModuleFlag("CodeView"))
    return;
  const uint64_t homed[] = {dwarf::DW_OP_deref, dwarf::DW_OP_deref};
  MapVector<DILocalVariable *, SmallVector<DbgVariableRecord *, 4>> records;
  SmallPtrSet<DILocalVariable *, 8> direct;
  for (auto &function : *ir)
    for (auto &block : function)
      for (auto &instruction : block)
        for (auto &record : instruction.getDbgRecordRange())
          if (auto *variable = dyn_cast<DbgVariableRecord>(&record)) {
            if (variable->isKillLocation())
              continue;
            if (variable->getExpression()->getElements() == ArrayRef(homed))
              records[variable->getVariable()].push_back(variable);
            else
              direct.insert(variable->getVariable());
          }
  for (auto &[variable, uses] : records) {
    // Its one type can't describe a value and an address.
    if (direct.contains(variable) || !variable->getType())
      continue;
    auto *reference = DIDerivedType::get(
        ir->getContext(), dwarf::DW_TAG_reference_type, "", nullptr, 0, nullptr,
        variable->getType(), ir->getDataLayout().getPointerSizeInBits(), 0, 0,
        std::nullopt, std::nullopt, DINode::FlagZero);
    variable->replaceOperandWith(3, reference);
    for (auto *use : uses)
      use->setExpression(
          DIExpression::get(ir->getContext(), {dwarf::DW_OP_deref}));
  }
}

// A reload that instruction selection adds has no location, so it continues
// the line before it unless it opens a block. Give code that belongs to no line
// a block of its own where it would otherwise join a source line:
//
// - A coroutine's ramp returns once its first segment suspends. Its return
//   starts with such a reload, and a debugger stepping out of the segment would
//   stop on the ramp's first statement again.
// - CodeView has no line 0. LLVM gives the instructions at the head of a block
//   that have none the block's first real line, so a breakpoint there would
//   stop before the stores that say where the locals are. A block with no line
//   at all adds nothing to the line table.
extern "C" void hewLLVMSeparateUnattributedCode(LLVMModuleRef module) {
  auto *ir = reinterpret_cast<Module *>(module);
  if (!ir->getNamedMetadata("llvm.dbg.cu"))
    return;
  const bool codeview = ir->getModuleFlag("CodeView");
  auto lined = [](const Instruction &instruction) {
    return instruction.getDebugLoc() && instruction.getDebugLoc().getLine();
  };
  for (auto &function : *ir) {
    if (function.isDeclaration() || !function.getSubprogram())
      continue;
    SmallVector<Instruction *, 16> starts;
    for (auto &block : function) {
      auto *end = block.getTerminator();
      if (isa<ReturnInst>(end) && !lined(*end))
        if (auto *call = dyn_cast_or_null<CallInst>(end->getPrevNode()))
          if (lined(*call))
            starts.push_back(end);
      if (!codeview || block.isEntryBlock())
        continue;
      bool stores = false;
      for (auto &instruction : block) {
        if (isa<PHINode>(instruction))
          continue;
        if (lined(instruction)) {
          if (stores)
            starts.push_back(&instruction);
          break;
        }
        stores |= isa<StoreInst>(instruction);
      }
    }
    for (auto *start : starts) {
      auto *head = start->getParent();
      head->splitBasicBlock(start);
      head->getTerminator()->setDebugLoc(
          DILocation::get(ir->getContext(), 0, 0,
                          start->getDebugLoc() ? start->getDebugLoc().getScope()
                                               : function.getSubprogram()));
    }
  }
}

// Emission appends the helper blocks of an operation after every block the body
// already has, so one statement's code lies in several places. Each place opens
// the line again for a debugger, which then stops on it once per place while
// stepping. Lay an unoptimized body out in execution order instead, taking the
// block with the smallest source line among those whose predecessors are laid
// out: a loop's body before its exit, and all of a statement before the next.
// Of two that start on one line, the block that also ends there goes first.
extern "C" void hewLLVMOrderDebugBlocks(LLVMModuleRef module) {
  auto *ir = reinterpret_cast<Module *>(module);
  if (!ir->getNamedMetadata("llvm.dbg.cu"))
    return;
  for (auto &function : *ir) {
    if (function.isDeclaration() || !function.getSubprogram())
      continue;
    DenseMap<BasicBlock *, unsigned> index;
    SmallVector<BasicBlock *, 32> blocks;
    for (BasicBlock *block : ReversePostOrderTraversal<Function *>(&function)) {
      index[block] = blocks.size();
      blocks.push_back(block);
    }
    // Edges that go back to a loop's head do not hold it up.
    SmallVector<unsigned, 32> waiting(blocks.size(), 0);
    for (unsigned from = 0; from < blocks.size(); ++from)
      for (BasicBlock *next : successors(blocks[from]))
        waiting[index[next]] += index[next] > from;
    // A block without a line continues the line that reaches it.
    auto span = [](BasicBlock *block, unsigned reached) {
      unsigned first = 0, last = 0;
      for (auto &instruction : *block)
        if (const DebugLoc &location = instruction.getDebugLoc())
          if (unsigned line = location.getLine()) {
            first = first ? first : line;
            last = line;
          }
      return first ? std::pair(first, last) : std::pair(reached, reached);
    };
    std::set<std::tuple<std::pair<unsigned, unsigned>, unsigned>> ready;
    ready.insert({span(blocks[0], 0), 0});
    BasicBlock *previous = nullptr;
    while (!ready.empty()) {
      auto [lines, at] = *ready.begin();
      ready.erase(ready.begin());
      BasicBlock *block = blocks[at];
      if (previous)
        block->moveAfter(previous);
      previous = block;
      for (BasicBlock *next : successors(block)) {
        unsigned to = index[next];
        if (to > at && --waiting[to] == 0)
          ready.insert({span(next, lines.second), to});
      }
    }
  }
}

// CoroSplit moves a parameter that outlives a suspension into a stack home
// stored a few instructions into the ramp, and points the parameter's record
// at that home. Until the store runs the argument is described nowhere, so a
// breakpoint at the ramp's first instruction reads the parameter as optimized
// out. Describe the incoming argument itself from the first instruction; the
// record that names the home takes over once the store has run.
extern "C" void hewLLVMDescribeRampArguments(LLVMModuleRef module) {
  auto *ir = reinterpret_cast<Module *>(module);
  if (!ir->getNamedMetadata("llvm.dbg.cu"))
    return;
  for (auto &function : *ir) {
    if (function.isDeclaration())
      continue;
    auto &entry = function.getEntryBlock();
    SmallVector<std::pair<Argument *, DbgVariableRecord *>, 4> arguments;
    DenseMap<Value *, Argument *> homes;
    for (auto &instruction : entry)
      if (auto *store = dyn_cast<StoreInst>(&instruction))
        if (auto *argument = dyn_cast<Argument>(store->getValueOperand()))
          if (isa<AllocaInst>(store->getPointerOperand()))
            homes[store->getPointerOperand()] = argument;
    for (auto &instruction : entry)
      for (auto &record : instruction.getDbgRecordRange())
        if (auto *variable = dyn_cast<DbgVariableRecord>(&record))
          if (variable->isDbgValue() && !variable->hasArgList() &&
              variable->getNumVariableLocationOps() == 1 &&
              variable->getVariable()->isParameter())
            if (auto home = homes.find(variable->getVariableLocationOp(0));
                home != homes.end())
              arguments.push_back({home->second, variable});
    for (auto [argument, variable] : arguments) {
      auto *record = new DbgVariableRecord(
          ValueAsMetadata::get(argument), variable->getVariable(),
          DIExpression::get(ir->getContext(), {}), variable->getDebugLoc(),
          DbgVariableRecord::LocationType::Value);
      entry.insertDbgRecordBefore(record, entry.begin());
    }
  }
}

// An unoptimized coroutine ramp addresses its frame through the SSA value
// `llvm.coro.begin` returned. Without the register allocator's variable
// tracking that value is only described in the block that defines it, so a
// parameter or local living in the frame reads as optimized out everywhere
// else in the ramp. Give each such frame address one stack home, the way
// CoroSplit already does for the resume clones' frame argument, and read
// the variable through it.
extern "C" void hewLLVMHomeRampFrameAddresses(LLVMModuleRef module) {
  auto *ir = reinterpret_cast<Module *>(module);
  if (!ir->getNamedMetadata("llvm.dbg.cu"))
    return;
  for (auto &function : *ir) {
    SmallVector<DbgVariableRecord *, 8> records;
    for (auto &block : function)
      for (auto &instruction : block)
        for (auto &record : instruction.getDbgRecordRange())
          if (auto *variable = dyn_cast<DbgVariableRecord>(&record))
            if (variable->isDbgDeclare())
              if (auto *address =
                      dyn_cast<Instruction>(variable->getVariableLocationOp(0)))
                if (!isa<AllocaInst>(address))
                  records.push_back(variable);
    DenseMap<Value *, AllocaInst *> homes;
    for (auto *variable : records) {
      auto *address = cast<Instruction>(variable->getVariableLocationOp(0));
      auto &home = homes[address];
      if (!home) {
        IRBuilder<> entry(&function.getEntryBlock(),
                          function.getEntryBlock().getFirstInsertionPt());
        home = entry.CreateAlloca(address->getType(), nullptr,
                                  "debug.frame.address");
        IRBuilder<> store(address->getParent(),
                          isa<PHINode>(address)
                              ? address->getParent()->getFirstInsertionPt()
                              : std::next(address->getIterator()));
        store.SetCurrentDebugLocation(DebugLoc());
        store.CreateStore(address, home);
      }
      variable->replaceVariableLocationOp(address, home);
      variable->setExpression(DIExpression::prepend(variable->getExpression(),
                                                    DIExpression::DerefBefore));
    }
  }
}

// A DWARF 5 line table names each file with its MD5 so a debugger can tell
// the text it shows from the text compiled. LLVM-C creates files without a
// checksum, so the unit's file is replaced with one that carries it.
extern "C" LLVMMetadataRef
hewLLVMDICompileUnitChecksumFile(LLVMDIBuilderRef builder, LLVMMetadataRef unit,
                                 const char *name, size_t name_len,
                                 const char *directory, size_t directory_len,
                                 const char *text, size_t text_len) {
  auto *compile_unit = unwrapMetadata<DICompileUnit>(unit);
  if (!builder || !compile_unit)
    return nullptr;
  MD5 hash;
  hash.update(StringRef(text, text_len));
  MD5::MD5Result digest;
  hash.final(digest);
  SmallString<32> hex = digest.digest();
  auto *file = unwrapBuilder(builder)->createFile(
      StringRef(name, name_len), StringRef(directory, directory_len),
      DIFile::ChecksumInfo<StringRef>(DIFile::CSK_MD5, hex));
  assert(compile_unit->getOperand(0) == compile_unit->getRawFile());
  compile_unit->replaceOperandWith(0, file);
  return reinterpret_cast<LLVMMetadataRef>(file);
}

// Create an imported source file using the digest measured at source loading.
extern "C" LLVMMetadataRef
hewLLVMDIChecksumFile(LLVMDIBuilderRef builder, const char *name,
                      size_t name_len, const char *directory,
                      size_t directory_len, const char *checksum) {
  if (!builder)
    return nullptr;
  auto *file = unwrapBuilder(builder)->createFile(
      StringRef(name, name_len), StringRef(directory, directory_len),
      DIFile::ChecksumInfo<StringRef>(DIFile::CSK_MD5,
                                      StringRef(checksum, 32)));
  return reinterpret_cast<LLVMMetadataRef>(file);
}

// Whether `machine` optimizes: the compile unit and every subprogram state it
// so a debugger expects partial locations instead of reporting a fault.
extern "C" bool hewLLVMTargetMachineOptimizes(LLVMTargetMachineRef machine) {
  return machine && reinterpret_cast<TargetMachine *>(machine)->getOptLevel() !=
                        CodeGenOptLevel::None;
}

extern "C" uint32_t hewLLVMDebugMetadataVersion() {
  return llvm::DEBUG_METADATA_VERSION;
}

extern "C" uint64_t hewLLVMUWTableKindAsync() {
  return static_cast<uint64_t>(llvm::UWTableKind::Async);
}

// Switch-lowered coroutine splitting clones a body into a ramp, a `.resume`
// continuation and destroy/cleanup parts. The ramp and continuation run the
// source; the destroy parts only release a suspended frame. The ramp stores
// the continuation at frame offset 0 and the destroy part (or a select of
// destroy and cleanup) one pointer later, which is how this finds them
// without reading symbol names. Each destroy part becomes an artificial
// subprogram on line 0 named by its own symbol, so a debugger never resolves
// a source name or line to it, and its variables and labels are dropped.
extern "C" void hewLLVMMarkCoroutineDestroyParts(LLVMModuleRef module) {
  auto *ir = reinterpret_cast<Module *>(module);
  if (!ir->getNamedMetadata("llvm.dbg.cu"))
    return;
  const DataLayout &layout = ir->getDataLayout();
  SmallPtrSet<Function *, 16> parts;
  auto note = [&](Value *stored) {
    if (auto *function = dyn_cast<Function>(stored)) {
      parts.insert(function);
    } else if (auto *select = dyn_cast<SelectInst>(stored)) {
      for (Value *arm : {select->getTrueValue(), select->getFalseValue()})
        if (auto *function = dyn_cast<Function>(arm))
          parts.insert(function);
    }
  };
  for (auto &function : *ir)
    for (auto &block : function)
      for (auto &instruction : block) {
        auto *store = dyn_cast<StoreInst>(&instruction);
        if (!store || !store->getValueOperand()->getType()->isPointerTy())
          continue;
        Value *stored = store->getValueOperand();
        if (!isa<Function>(stored) && !isa<SelectInst>(stored))
          continue;
        APInt offset(layout.getIndexTypeSizeInBits(
                         store->getPointerOperand()->getType()),
                     0);
        store->getPointerOperand()->stripAndAccumulateConstantOffsets(
            layout, offset, /* AllowNonInbounds */ true);
        // Only a ramp stores its own parts: the part's subprogram is the
        // ramp's, cloned by the split.
        DISubprogram *ramp = function.getSubprogram();
        if (!ramp)
          continue;
        if (offset == 0) {
          // The resume part runs the source, so it keeps its lines and
          // variables, but it is not the function a person asks for by name:
          // a breakpoint on the name belongs to the ramp alone, one location
          // per call instead of one more per resumption.
          if (auto *resume = dyn_cast<Function>(store->getValueOperand()))
            if (DISubprogram *cloned = resume->getSubprogram())
              if (cloned != ramp &&
                  cloned->getRawFile() == ramp->getRawFile() &&
                  cloned->getLine() == ramp->getLine() &&
                  cloned->getRawType() == ramp->getRawType() &&
                  cloned->getName() != (ramp->getName() + ".resume").str()) {
                // CoroSplit renames the clone after its symbol.
                assert(cloned->getOperand(2) == cloned->getRawName());
                cloned->replaceOperandWith(
                    2, MDString::get(resume->getContext(),
                                     (ramp->getName() + ".resume").str()));
                // A debugger prefers a linkage name over the source name.
                assert(cloned->getOperand(3) == cloned->getRawLinkageName());
                cloned->replaceOperandWith(3, nullptr);
              }
          continue;
        }
        if (offset != layout.getPointerSize())
          continue;
        auto same = [&](Value *candidate) {
          auto *part = dyn_cast<Function>(candidate);
          DISubprogram *cloned = part ? part->getSubprogram() : nullptr;
          return cloned && cloned != ramp &&
                 cloned->getRawFile() == ramp->getRawFile() &&
                 cloned->getLine() == ramp->getLine() &&
                 cloned->getRawType() == ramp->getRawType();
        };
        if (auto *select = dyn_cast<SelectInst>(stored)) {
          if (same(select->getTrueValue()) && same(select->getFalseValue()))
            note(stored);
        } else if (same(stored)) {
          note(stored);
        }
      }
  for (Function *function : parts) {
    DISubprogram *old = function->getSubprogram();
    if (!old || function->isDeclaration())
      continue;
    LLVMContext &context = function->getContext();
    auto *part = DISubprogram::getDistinct(
        context, old->getRawScope(),
        MDString::get(context, function->getName()), nullptr, old->getRawFile(),
        0, old->getRawType(), 0, old->getRawContainingType(),
        old->getVirtualIndex(), old->getThisAdjustment(),
        old->getFlags() | DINode::FlagArtificial, old->getSPFlags(),
        old->getRawUnit());
    function->setSubprogram(part);
    DebugLoc unattributed = DILocation::get(context, 0, 0, part);
    for (auto &block : *function)
      for (auto &instruction : block) {
        instruction.dropDbgRecords();
        if (instruction.getDebugLoc())
          instruction.setDebugLoc(unattributed);
      }
  }
}
