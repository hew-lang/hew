//! Unpacking a package archive that anyone could have published.
//!
//! The first byte picks the input: compressed bytes as they are, or a list of
//! tar entries that the harness writes with valid checksums, because a mutated
//! tar would rarely get past its first header.
//!
//! Properties: unpacking never panics or writes outside its directory, a
//! refused archive leaves nothing behind, and an accepted package can be
//! packed and unpacked again without a change.
#![no_main]

use std::path::Path;

use hew_pkg::tarball::{pack, unpack};
use libfuzzer_sys::fuzz_target;

const MANIFEST: &[u8] = b"[package]\nname = \"x\"\nversion = \"1.0.0\"\n";

/// Entry types: files, links, directories, long names, extended headers and
/// GNU's sparse and contiguous files.
const KINDS: &[u8] = b"00005512346LKxgS7\0";

fn entry(tar: &mut Vec<u8>, kind: u8, name: &[u8], size: u64, contents: &[u8]) {
    let mut header = tar::Header::new_gnu();
    header.set_size(size);
    header.set_mode(0o644);
    header.set_uid(0);
    header.set_gid(0);
    header.set_mtime(0);
    header.set_entry_type(tar::EntryType::new(kind));
    let field = &mut header.as_old_mut().name;
    let len = name.len().min(field.len());
    field[..len].copy_from_slice(&name[..len]);
    header.set_cksum();
    tar.extend_from_slice(header.as_bytes());
    tar.extend_from_slice(contents);
    tar.resize(tar.len().next_multiple_of(512), 0);
}

/// Each entry is four bytes (kind, name length, contents length, how much
/// larger the header says the contents are), the name and the contents.
fn entries(mut data: &[u8], tar: &mut Vec<u8>) {
    while let [kind, name, contents, extra, rest @ ..] = data {
        let (name, rest) = rest.split_at(usize::from(*name).min(rest.len()));
        let (contents, rest) = rest.split_at(usize::from(*contents).min(rest.len()));
        let kind = KINDS[usize::from(*kind) % KINDS.len()];
        let size = contents.len() as u64 + u64::from(*extra);
        entry(tar, kind, name, size, contents);
        data = rest;
    }
    tar.resize(tar.len() + 1024, 0);
}

fn check(archive: &[u8]) {
    // Unpacking syncs every file, which only memory makes fast enough.
    let scratch = tempfile::tempdir_in("/dev/shm")
        .or_else(|_| tempfile::tempdir())
        .expect("a scratch directory");
    let package = scratch.path().join("package");
    let accepted = unpack(archive, &package).is_ok();
    let written: Vec<_> = std::fs::read_dir(scratch.path())
        .expect("list the scratch directory")
        .map(|entry| entry.expect("a scratch entry").file_name())
        .collect();
    if !accepted {
        assert!(written.is_empty(), "a refused archive left {written:?}");
        return;
    }
    assert_eq!(written, ["package"], "written beside the package");
    assert!(package.join("hew.toml").is_file(), "no manifest");
    repack(&package, &scratch.path().join("again"));
}

fn repack(package: &Path, again: &Path) {
    // Packing can refuse a package for its contents.
    let Ok(first) = pack(package, &[], &[]) else {
        return;
    };
    unpack(&first.data, again).expect("a packed package unpacks");
    let second = pack(again, &[], &[]).expect("an unpacked package packs");
    assert_eq!(first.files, second.files, "packing again changed the files");
    assert_eq!(
        first.checksum, second.checksum,
        "packing again changed a file"
    );
}

fuzz_target!(|data: &[u8]| {
    let Some((mode, data)) = data.split_first() else {
        return;
    };
    if mode % 8 == 0 {
        check(data);
        return;
    }
    let mut tar = Vec::new();
    if mode % 8 != 1 {
        entry(&mut tar, b'0', b"hew.toml", MANIFEST.len() as u64, MANIFEST);
    }
    entries(data, &mut tar);
    check(&zstd::encode_all(tar.as_slice(), 1).expect("compress the archive"));
});
