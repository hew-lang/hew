#!/bin/sh
# Assemble the common contents of a Hew release archive.
#
# Platform jobs own signing, archive formats, and smoke tests. This script owns
# the tree they all ship and refuses to publish a partial stage. With
# --debug-symbols DIR it also moves the compiler's debug info out of the staged
# binary into DIR (see scripts/split-debug-symbols.sh for the layout).
#
# The shared runtime for `hew build --link=dynamic` ships as
# lib/libhew.so.<version> (lib/libhew.<version>.dylib on macOS). By default
# (--shared-runtime auto) use this source release's library beside --native-lib.
# A target built without one (a staticlib-only cross
# build) ships without it and `--link=dynamic` reports that. Windows ships
# lib/hew_native.dll and its import library for the prompt alone: the
# `hew eval` prompt keeps values in bin/hew-live-host, which loads the shared
# runtime, so a package with one ships the other.
set -eu

usage() {
    cat >&2 <<'EOF'
usage: scripts/stage-release-package.sh \
  --source-dir DIR --bin-dir DIR [--bin-suffix SUFFIX] \
  --native-lib FILE --native-triple TRIPLE --native-lib-name NAME \
  --wasi-lib-dir DIR [--optional-wasi] [--live-runtime FILE] \
  [--shared-runtime FILE|auto|none] \
  --destination DIR --completion-shells "SHELL ..." [--debug-symbols DIR]
EOF
}

die() {
    printf 'stage-release-package: %s\n' "$*" >&2
    exit 1
}

source_dir=
bin_dir=
bin_suffix=
native_lib=
native_triple=
native_lib_name=
wasi_lib_dir=
destination=
completion_shells=
optional_wasi=false
live_runtime=
shared_runtime=auto
debug_symbols=

while [ "$#" -gt 0 ]; do
    option=$1
    case "$option" in
    --source-dir | --bin-dir | --bin-suffix | --native-lib | \
        --native-triple | --native-lib-name | --wasi-lib-dir | \
        --destination | --completion-shells | --live-runtime | --debug-symbols | \
        --shared-runtime)
        [ "$#" -ge 2 ] || die "$option requires a value"
        value=$2
        shift 2
        ;;
    --optional-wasi)
        optional_wasi=true
        shift
        continue
        ;;
    --help | -h)
        usage
        exit 0
        ;;
    *)
        usage
        die "unknown option: $option"
        ;;
    esac

    case "$option" in
    --source-dir) source_dir=$value ;;
    --bin-dir) bin_dir=$value ;;
    --bin-suffix) bin_suffix=$value ;;
    --native-lib) native_lib=$value ;;
    --native-triple) native_triple=$value ;;
    --native-lib-name) native_lib_name=$value ;;
    --wasi-lib-dir) wasi_lib_dir=$value ;;
    --destination) destination=$value ;;
    --completion-shells) completion_shells=$value ;;
    --live-runtime) live_runtime=$value ;;
    --shared-runtime) shared_runtime=$value ;;
    --debug-symbols) debug_symbols=$value ;;
    esac
done

[ -n "$source_dir" ] || die "--source-dir must not be empty"
[ -n "$bin_dir" ] || die "--bin-dir must not be empty"
[ -n "$native_lib" ] || die "--native-lib must not be empty"
[ -n "$native_triple" ] || die "--native-triple must not be empty"
[ -n "$native_lib_name" ] || die "--native-lib-name must not be empty"
[ -n "$wasi_lib_dir" ] || die "--wasi-lib-dir must not be empty"
[ -n "$destination" ] || die "--destination must not be empty"
[ -n "$completion_shells" ] || die "--completion-shells must not be empty"

case "$native_triple" in
. | .. | */* | *\\*) die "native triple must be one path component: $native_triple" ;;
esac
case "$native_lib_name" in
. | .. | */* | *\\*) die "native library name must be one path component: $native_lib_name" ;;
esac
case "$destination" in
/ | . | ..) die "refusing unsafe destination: $destination" ;;
esac

[ -f "$bin_dir/hew$bin_suffix" ] ||
    die "missing release binary: $bin_dir/hew$bin_suffix"
[ -f "$native_lib" ] || die "missing native release library: $native_lib"
[ -d "$source_dir/std" ] || die "missing standard library directory: $source_dir/std"
for header in hew.h hew_host.h; do
    [ -f "$source_dir/runtime/hew-cabi/include/$header" ] ||
        die "missing public C header: $source_dir/runtime/hew-cabi/include/$header"
done
wasi_files=$(cat "$(dirname "$0")/wasi-sdk-files.txt")
include_wasi=true
if [ ! -d "$wasi_lib_dir" ] && [ "$optional_wasi" = true ]; then
    include_wasi=false
    printf 'Standalone WASI libraries unavailable; staging the native toolchain.\n'
else
    [ -d "$wasi_lib_dir" ] || die "missing portable WASI library directory: $wasi_lib_dir"
    for wasi_lib in $wasi_files; do
        [ -f "$wasi_lib_dir/$wasi_lib" ] && [ -s "$wasi_lib_dir/$wasi_lib" ] ||
            die "missing portable WASI library: $wasi_lib_dir/$wasi_lib"
    done
fi
for document in LICENSE-MIT LICENSE-APACHE NOTICE THIRD-PARTY-LICENSES README.md; do
    [ -f "$source_dir/$document" ] || die "missing release document: $source_dir/$document"
done
if [ -n "$live_runtime" ]; then
    [ -f "$live_runtime" ] || die "missing live shared runtime: $live_runtime"
    [ "$include_wasi" = true ] || die "live execution requires portable WASI libraries"
    for companion in hew-live-host hew-live-node; do
        [ -f "$bin_dir/$companion$bin_suffix" ] || die "missing live companion: $companion$bin_suffix"
    done
    [ -f "$source_dir/extras/hew-live/README.md" ] || die "missing live SDK documentation"
fi

case "$shared_runtime" in
none) shared_runtime= ;;
auto)
    shared_runtime=
    case "$native_triple" in
    *-apple-darwin)
        prefix=libhew.
        suffix=.dylib
        ;;
    *-linux-gnu* | *-unknown-freebsd)
        prefix=libhew.so.
        suffix=
        ;;
    *-windows-msvc)
        prefix=
        candidate="$(dirname "$native_lib")/hew_native.dll"
        [ ! -f "$candidate" ] || shared_runtime=$candidate
        ;;
    *) prefix= ;;
    esac
    if [ -n "$prefix" ]; then
        # An older alias may still exist in a reused Cargo target directory.
        version=$(awk -F'"' '
            /^\[workspace\.package\]/ { package = 1; next }
            /^\[/ { package = 0 }
            package && /^version[[:space:]]*=/ { print $2; exit }
        ' "$source_dir/Cargo.toml")
        [ -n "$version" ] || die "missing workspace package version"
        candidate="$(dirname "$native_lib")/$prefix$version$suffix"
        if [ -f "$candidate" ]; then
            shared_runtime=$candidate
        fi
    fi
    ;;
*) [ -f "$shared_runtime" ] || die "missing shared runtime: $shared_runtime" ;;
esac
import_library=
if [ -n "$shared_runtime" ]; then
    case "$(basename "$shared_runtime")" in
    libhew.so.[0-9]* | libhew.[0-9]*.dylib) ;;
    hew_native.dll)
        import_library=$shared_runtime.lib
        [ -f "$import_library" ] || die "missing the shared runtime's import library: $import_library"
        ;;
    *) die "shared runtime must carry its release in its name: $shared_runtime" ;;
    esac
fi

prompt_worker=
if [ -n "$shared_runtime" ]; then
    prompt_worker=$bin_dir/hew-live-host$bin_suffix
    [ -f "$prompt_worker" ] || die "missing the hew eval prompt's worker: $prompt_worker"
fi

if [ -n "$debug_symbols" ]; then
    if [ -e "$debug_symbols" ] || [ -L "$debug_symbols" ]; then
        die "debug symbols destination already exists: $debug_symbols"
    fi
fi

destination_parent=$(dirname "$destination")
mkdir -p "$destination_parent"
if [ -e "$destination" ] || [ -L "$destination" ]; then
    die "destination already exists: $destination"
fi
stage_dir=$(mktemp -d "$destination_parent/.hew-release-stage.XXXXXX") ||
    die "could not create staging directory under $destination_parent"
package_root=$stage_dir/package
cleanup() {
    rm -rf "$stage_dir"
}
trap cleanup EXIT HUP INT TERM

mkdir -p "$package_root/bin" "$package_root/lib/$native_triple" \
    "$package_root/std" \
    "$package_root/include" "$package_root/completions" "$package_root/share/hew"

cp "$bin_dir/hew$bin_suffix" "$package_root/bin/hew$bin_suffix"
chmod +x "$package_root/bin/hew$bin_suffix"

cp "$native_lib" "$package_root/lib/$native_lib_name"
cp "$native_lib" "$package_root/lib/$native_triple/$native_lib_name"
if [ -n "$shared_runtime" ]; then
    # One copy, at the host path the compiler searches after lib/<triple>/;
    # `cp -L` resolves the versioned name to the library it names.
    cp -L "$shared_runtime" "$package_root/lib/$(basename "$shared_runtime")"
    chmod 755 "$package_root/lib/$(basename "$shared_runtime")"
    [ -z "$import_library" ] || cp "$import_library" "$package_root/lib/"
    cp "$prompt_worker" "$package_root/bin/"
    chmod +x "$package_root/bin/$(basename "$prompt_worker")"
fi
if [ "$include_wasi" = true ]; then
    mkdir -p "$package_root/lib/wasm32-wasip1"
    for wasi_lib in $wasi_files; do
        cp "$wasi_lib_dir/$wasi_lib" "$package_root/lib/wasm32-wasip1/$wasi_lib"
    done
fi
cp -R "$source_dir/std/." "$package_root/std/"
# Every debugger helper: gdb and lldb scripts, the init files and the natvis.
for helper in "$source_dir"/scripts/debug/*; do
    [ -f "$helper" ] || continue
    cp "$helper" "$package_root/share/hew/"
done
cp "$source_dir/runtime/hew-cabi/include/hew.h" "$source_dir/runtime/hew-cabi/include/hew_host.h" \
    "$package_root/include/"

completion_count=0
for completion_shell in $completion_shells; do
    case "$completion_shell" in
    *[!A-Za-z0-9_.-]*) die "invalid completion shell name: $completion_shell" ;;
    esac
    completion_path=$package_root/completions/hew.$completion_shell
    # Launch the original binary. Windows can still hold the executable's
    # image open during the rename that publishes the completed package.
    "$bin_dir/hew$bin_suffix" completions "$completion_shell" >"$completion_path" ||
        die "completion generation failed for $completion_shell"
    [ -s "$completion_path" ] ||
        die "completion generation produced empty output for $completion_shell"
    completion_count=$((completion_count + 1))
done
[ "$completion_count" -gt 0 ] || die "no completion files were generated"

for document in LICENSE-MIT LICENSE-APACHE NOTICE THIRD-PARTY-LICENSES README.md; do
    cp "$source_dir/$document" "$package_root/$document"
done

if [ -n "$live_runtime" ]; then
    mkdir -p "$package_root/lib/hew" "$package_root/share/hew/live"
    for companion in hew-live-host hew-live-node; do
        cp "$bin_dir/$companion$bin_suffix" "$package_root/bin/"
        chmod +x "$package_root/bin/$companion$bin_suffix"
    done
    runtime_name=$(basename "$live_runtime")
    case "$runtime_name" in
    hew_native.dll) runtime_name=hew.dll ;;
    libhew_native.dylib) runtime_name=libhew.dylib ;;
    libhew_native.so) runtime_name=libhew.so ;;
    esac
    cp -L "$live_runtime" "$package_root/lib/hew/$runtime_name"
    # Live modules record the runtime's versioned name (its SONAME); give it
    # that name too so their `$ORIGIN/..` search finds it.
    if [ -n "$shared_runtime" ]; then
        ln -s "$runtime_name" "$package_root/lib/hew/$(basename "$shared_runtime")"
    fi
    cp "$source_dir/extras/hew-live/README.md" "$package_root/share/hew/live/README.md"
    cp "$source_dir/extras/hew-live/tests/fixtures/router.hew" "$package_root/share/hew/live/router.hew"
    "$package_root/bin/hew-live-node$bin_suffix" prepare-transport \
        --compiler "$package_root/bin/hew$bin_suffix" \
        --runtime "$package_root/lib/hew/$runtime_name" \
        --output "$package_root/lib/hew/live-node" >/dev/null ||
        die "live transport preparation failed"
    examples_dir="$package_root/share/hew/live/examples"
    processor_dir="$examples_dir/processor"
    mkdir -p "$processor_dir/contracts" "$examples_dir/labels"
    for name in main.hew pool.hew portable.hew run.py; do
        cp "$source_dir/extras/hew-live/examples/processor/$name" "$processor_dir/"
    done
    cp "$source_dir"/extras/hew-live/examples/labels/*.hew "$examples_dir/labels/"
    for role in Control Processor; do
        contract=$(printf '%s' "$role" | tr '[:upper:]' '[:lower:]')
        "$package_root/bin/hew$bin_suffix" wire emit --actor "$role" \
            "$package_root/lib/hew/live-node/node.hew" >"$processor_dir/contracts/$contract.hew"
    done
fi

if [ -n "$debug_symbols" ]; then
    symbols_root=$stage_dir/symbols
    sh "$source_dir/scripts/split-debug-symbols.sh" --triple "$native_triple" \
        --built-dir "$bin_dir" --binary "$package_root/bin/hew$bin_suffix" \
        --destination "$symbols_root" || die "debug symbol split failed"
fi

mv "$package_root" "$destination"
printf 'Staged Hew release package at %s\n' "$destination"
if [ -n "$debug_symbols" ]; then
    mkdir -p "$(dirname "$debug_symbols")"
    mv "$symbols_root" "$debug_symbols"
    printf 'Staged Hew debug symbols at %s\n' "$debug_symbols"
fi
