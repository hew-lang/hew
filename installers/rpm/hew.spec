Name:           hew
Version:        0.1.0
Release:        1%{?dist}
Summary:        The Hew programming language compiler and package manager

License:        MIT OR Apache-2.0
URL:            https://hew.sh
ExclusiveArch:  x86_64 aarch64

%ifarch x86_64
%define hew_arch x86_64
%endif
%ifarch aarch64
%define hew_arch aarch64
%endif

Source0:        https://github.com/hew-lang/hew/releases/download/v%{version}/hew-v%{version}-linux-%{hew_arch}.tar.gz
Source1:        https://github.com/hew-lang/hew/releases/download/v%{version}/hew-v%{version}-linux-%{hew_arch}-debug.tar.gz

# Pre-built, already-stripped binaries: rpmbuild's find-debuginfo has nothing
# to extract. The compiler's DWARF ships in the release's debug archive, which
# the explicit hew-debuginfo subpackage below installs.
%global debug_package %{nil}

# These prebuilt static libraries include Wasm objects. The host strip
# program only understands native objects. Keep the SDK archives intact.
%global __brp_strip_lto %{nil}
%global __brp_strip_static_archive %{nil}

# LLVM, libstdc++, zlib, and zstd are statically linked into hew.
# Rust binaries link only glibc. Let RPM auto-detect the binary dependencies.
# Native Hew builds also need a C driver and the system C development files.
Requires:       (gcc or clang)
Requires:       glibc-devel
Requires:       libhew%{version} = %{version}-%{release}
# AutoProv: no — we don't export reusable shared-library provides.
AutoProv:       no

%description
Hew is a statically-typed, actor-oriented programming language targeting
concurrent and distributed systems, featuring Erlang-inspired supervision
trees and first-class async/await.

This package provides:
  - hew          the compiler driver
  - libhew.a     the combined runtime + stdlib static library

# The shared runtime carries the exact release in its SONAME
# (libhew.so.<version>). Its package is named for the release so releases
# install side by side: upgrading hew leaves programs built with
# `--link=dynamic` by an earlier release working.
%package -n libhew%{version}
Summary:        Hew runtime and standard library (shared, release %{version})
AutoReqProv:    yes

%description -n libhew%{version}
The shared Hew runtime that programs built with `hew build --link=dynamic`
by Hew %{version} load at start-up.

%package debuginfo
Summary:        Debug symbols for the Hew compiler
Requires:       %{name} = %{version}-%{release}
AutoReqProv:    no

%description debuginfo
Separate DWARF for the hew compiler driver, installed under
/usr/lib/debug/.build-id so gdb, lldb and eu-stack symbolize a compiler
crash by the binary's build-id.

%prep
%autosetup -n hew-v%{version}-linux-%{hew_arch} -a 1

%install
install -Dm755 bin/hew          %{buildroot}%{_bindir}/hew
install -Dm755 bin/hew-live-host %{buildroot}%{_bindir}/hew-live-host

install -Dm644 lib/libhew.a %{buildroot}%{_libdir}/hew/libhew.a
if [ -d lib/wasm32-wasip1 ]; then
    cp -R lib/wasm32-wasip1 %{buildroot}%{_libdir}/hew/
fi
# The shared runtime goes in the system libdir, where the loader finds it
# without a run path; the compiler finds it through %{_libdir}/hew.
install -Dm755 lib/libhew.so.%{version} %{buildroot}%{_libdir}/libhew.so.%{version}
ln -s ../libhew.so.%{version} %{buildroot}%{_libdir}/hew/libhew.so.%{version}

# Standard library
if [ -d std ]; then
  install -dm755 %{buildroot}%{_datadir}/hew/std
  cp -r std/. %{buildroot}%{_datadir}/hew/std/
fi

# C headers
if [ -d share ]; then
  install -dm755 %{buildroot}%{_datadir}
  cp -r share/. %{buildroot}%{_datadir}/
fi

install -dm755 %{buildroot}%{_includedir}
cp -r include/. %{buildroot}%{_includedir}/

# Shell completions
[ -f completions/hew.bash ] && \
  install -Dm644 completions/hew.bash \
    %{buildroot}%{_datadir}/bash-completion/completions/hew
[ -f completions/hew.zsh ] && \
  install -Dm644 completions/hew.zsh \
    %{buildroot}%{_datadir}/zsh/site-functions/_hew
[ -f completions/hew.fish ] && \
  install -Dm644 completions/hew.fish \
    %{buildroot}%{_datadir}/fish/vendor_completions.d/hew.fish

# Generate dynamic completion filelist
{
  find %{buildroot}%{_datadir}/bash-completion -type f 2>/dev/null
  find %{buildroot}%{_datadir}/zsh -type f 2>/dev/null
  find %{buildroot}%{_datadir}/fish -type f 2>/dev/null
} | sed "s|^%{buildroot}||" > %{_builddir}/completions.lst || true

# Compiler debug symbols, keyed by build-id
install -dm755 %{buildroot}/usr/lib/debug
cp -r hew-v%{version}-linux-%{hew_arch}-debug/.build-id %{buildroot}/usr/lib/debug/

# Licenses
install -Dm644 LICENSE-MIT    %{buildroot}%{_licensedir}/%{name}/LICENSE-MIT
install -Dm644 LICENSE-APACHE %{buildroot}%{_licensedir}/%{name}/LICENSE-APACHE
install -Dm644 NOTICE         %{buildroot}%{_licensedir}/%{name}/NOTICE
install -Dm644 THIRD-PARTY-LICENSES %{buildroot}%{_licensedir}/%{name}/THIRD-PARTY-LICENSES

%files -f %{_builddir}/completions.lst
%license LICENSE-MIT LICENSE-APACHE NOTICE THIRD-PARTY-LICENSES
%{_bindir}/hew
%{_bindir}/hew-live-host
%{_libdir}/hew/
%{_datadir}/hew/
%{_includedir}/hew.h
%{_includedir}/hew_host.h

%files -n libhew%{version}
%license LICENSE-MIT LICENSE-APACHE NOTICE THIRD-PARTY-LICENSES
%{_libdir}/libhew.so.%{version}

%post -n libhew%{version} -p /sbin/ldconfig
%postun -n libhew%{version} -p /sbin/ldconfig

%files debuginfo
/usr/lib/debug/.build-id/

%changelog
* Thu Feb 19 2026 The Hew Project Developers <hello@hew.sh> - 0.1.0-1
- Initial RPM packaging
