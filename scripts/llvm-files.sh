# shellcheck shell=bash
# The part of an LLVM release that Hew uses, for scripts/dev-setup.sh and the
# setup-llvm action to source.
#
# Hew links the LLVM core libraries (Polly included: llvm-config lists it) and
# runs clang, lld and a handful of llvm-* utilities. The release also ships
# MLIR, Flang, LLDB, BOLT, the clang tooling and statically linked copies of
# ~200 tools: 10 of its 12 GB. Unpack only what the repository uses.
_llvm_bins=(
    clang clang++ clang-cpp "clang-${LLVM_MAJOR}" clang-cl clang-format git-clang-format
    lld ld.lld ld64.lld lld-link wasm-ld llvm-config opt llc lli
    llvm-ar llvm-ranlib llvm-as llvm-dis llvm-link llvm-mc llvm-nm llvm-objcopy
    llvm-objdump llvm-readobj llvm-readelf llvm-strip llvm-size llvm-strings
    llvm-symbolizer llvm-addr2line llvm-cxxfilt llvm-dwarfdump llvm-dwarfutil
    llvm-pdbutil llvm-cov llvm-profdata llvm-extract llvm-diff
)
_llvm_excludes=(
    'lib/libMLIR*' 'lib/libmlir*' 'lib/libFortran*' 'lib/libflang*' 'lib/libFlang*'
    'lib/libFIR*' 'lib/libHLFIR*' 'lib/libCUF*' 'lib/libMIF*' 'lib/liblldb*' 'lib/libclang*.a'
    'lib/libclang.so*' 'lib/libclang-cpp.so*' 'lib/liblld*.a' 'lib/libLTO.so*' 'lib/libbolt*'
    'lib/libLLVMBOLT*' 'lib/libfindAllSymbols.a' 'lib/python3*' 'lib/objects-*' 'lib/libear'
    'lib/libscanbuild' 'lib/cmake/mlir' 'lib/cmake/flang' 'lib/cmake/clang' 'lib/cmake/lld'
    'include/mlir' 'include/mlir-c' 'include/flang' 'include/lldb' 'include/clang'
    'include/clang-c' 'include/clang-tidy' 'include/lld'
)

# llvm_members <archive-root>: set LLVM_MEMBERS to the tar arguments that
# unpack only that part.
llvm_members() {
    local top="$1" name
    LLVM_MEMBERS=()
    for name in "${_llvm_excludes[@]}"; do LLVM_MEMBERS+=(--exclude "${top}/${name}"); done
    LLVM_MEMBERS+=(--wildcards "${top}/lib" "${top}/include")
    for name in "${_llvm_bins[@]}"; do LLVM_MEMBERS+=("${top}/bin/${name}"); done
}
