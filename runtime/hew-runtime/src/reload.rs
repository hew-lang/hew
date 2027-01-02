//! Replacing the code of the running program (`hew live`).
//!
//! `hew live` starts a program with a Unix socket named in its environment and
//! sends the path of one patch image per line. The image is loaded, checked
//! against the images before it, and only then takes over their slots, so a
//! refused patch changes nothing. The reply is `ok`, the number of live actors
//! whose code changed and the actor types of which none is left after a crash,
//! or `error` and the reason.
//!
//! An image is never unloaded: a turn that began in it finishes in it, and
//! closures and destructors it handed out stay valid.

use std::collections::BTreeSet;
use std::ffi::{c_void, CStr, CString};
use std::io::{BufRead, BufReader, Write};
use std::os::fd::AsRawFd;
use std::os::unix::fs::{FileTypeExt, MetadataExt};
use std::os::unix::net::UnixStream;
use std::path::Path;
use std::sync::atomic::{AtomicPtr, Ordering};

use crate::internal::types::{HewActorState, HewDispatchFn};
use crate::lifetime::PoisonSafe;
use hew_cabi::reload::{HewReloadImage, RELOAD_CONTROL_ENV, SYMBOL_RELOAD_IMAGE};

/// The dispatch functions of actors that crashed with no supervisor to replace
/// them, in a program that takes patches.
static CRASHED: PoisonSafe<Option<BTreeSet<usize>>> = PoisonSafe::new(None);

/// What a loaded patch reached.
#[derive(Debug, Default, PartialEq, Eq)]
struct Reached {
    /// Live actors whose code changed.
    actors: usize,
    /// Actor types of which every actor is gone and one had crashed.
    crashed: BTreeSet<String>,
}

pub(crate) fn note_unsupervised_crash(dispatch: Option<HewDispatchFn>) {
    if let Some(dispatch) = dispatch {
        CRASHED.access(|crashed| {
            if let Some(crashed) = crashed {
                crashed.insert(dispatch as usize);
            }
        });
    }
}

/// The images loaded so far, in generation order.
struct Images(Vec<&'static HewReloadImage>);

// SAFETY: the records are constant statics of images that stay loaded, and the
// slots they point to are only accessed atomically.
unsafe impl Send for Images {}

/// Offer the program's own image and start receiving patches, when `hew live`
/// started this process.
///
/// # Safety
///
/// `image` must point to the program's image record, which lives as long as the
/// process.
#[no_mangle]
pub unsafe extern "C" fn hew_reload_start(image: *const HewReloadImage) {
    let Some(address) = std::env::var_os(RELOAD_CONTROL_ENV) else {
        return;
    };
    // SAFETY: guaranteed by the caller.
    let image = unsafe { &*image };
    let expected_uid = current_euid();
    if let Err(reason) = verify_control_socket_path(Path::new(&address), expected_uid) {
        if reason != SocketCheckError::NotFound {
            eprintln!("hew live: refusing reload control socket: {reason}");
        }
        return;
    }
    let control = match crate::generator::host_for_runtime("use the network", || {
        UnixStream::connect(&address)
    }) {
        Ok(control) => control,
        // The command takes one connection. A program that starts a copy of
        // itself hands the copy this variable too.
        Err(error)
            if matches!(
                error.kind(),
                std::io::ErrorKind::NotFound | std::io::ErrorKind::ConnectionRefused
            ) =>
        {
            return;
        }
        Err(error) => {
            eprintln!("hew live: cannot reach the command that started this program: {error}");
            return;
        }
    };
    if let Err(reason) = verify_control_peer(&control, expected_uid) {
        eprintln!("hew live: refusing reload control peer: {reason}");
        return;
    }
    CRASHED.access(|crashed| *crashed = Some(BTreeSet::new()));
    let images = Images(vec![image]);
    let started = std::thread::Builder::new()
        .name("hew-reload".into())
        .spawn(move || serve(control, images));
    if let Err(error) = started {
        eprintln!("hew live: cannot receive changes: {error}");
    }
}

fn serve(control: UnixStream, mut images: Images) {
    let Ok(mut replies) = control.try_clone() else {
        return;
    };
    // The stream ends with the command, which also ends this program.
    for line in BufReader::new(control).lines() {
        let Ok(path) = line else { return };
        let reply = match images.load(&path) {
            Ok(Reached { actors, crashed }) => {
                let crashed = crashed.into_iter().collect::<Vec<_>>().join("\t");
                format!("ok {actors} {crashed}\n")
            }
            Err(error) => format!("error {}\n", error.replace('\n', " ")),
        };
        if replies.write_all(reply.as_bytes()).is_err() {
            return;
        }
    }
}

impl Images {
    /// Load the image at `path` and give it the slots it names.
    fn load(&mut self, path: &str) -> Result<Reached, String> {
        let path = CString::new(path).map_err(|error| error.to_string())?;
        // SAFETY: `path` is a C string. The image's initializers register
        // descriptors with this runtime and run no program code.
        let handle = crate::generator::host_for_runtime("load a library", || unsafe {
            libc::dlopen(path.as_ptr(), libc::RTLD_NOW | libc::RTLD_LOCAL)
        });
        if handle.is_null() {
            return Err(loader_error());
        }
        let symbol = CString::new(SYMBOL_RELOAD_IMAGE).map_err(|error| error.to_string())?;
        // SAFETY: the handle is open and is never closed.
        let image = unsafe { libc::dlsym(handle, symbol.as_ptr()) }.cast::<HewReloadImage>();
        if image.is_null() {
            return Err(loader_error());
        }
        // SAFETY: the compiler emits this record under this name, and the
        // image stays loaded for the life of the process.
        let image: &'static HewReloadImage = unsafe { &*image };
        self.adopt(image)
    }

    fn adopt(&mut self, image: &'static HewReloadImage) -> Result<Reached, String> {
        if image.generation as usize != self.0.len() {
            return Err(format!(
                "change {} does not follow change {}",
                image.generation,
                self.0.len() - 1
            ));
        }
        let redirects = if image.redirect_count == 0 {
            &[][..]
        } else {
            // SAFETY: the record states the length of its own table.
            unsafe { std::slice::from_raw_parts(image.redirects, image.redirect_count as usize) }
        };
        // Resolve every slot before storing into any.
        let slots = redirects
            .iter()
            .map(|redirect| {
                let owner = self
                    .0
                    .get(redirect.generation as usize)
                    .filter(|owner| redirect.slot < owner.slot_count)
                    .ok_or_else(|| {
                        format!(
                            "slot {} of change {} does not exist",
                            redirect.slot, redirect.generation
                        )
                    })?;
                let slot = redirect.slot as usize;
                // SAFETY: the index is within the owner's tables, whose
                // pointers name statics of an image that stays loaded.
                let entry = unsafe { (*owner.slots.add(slot), *owner.entries.add(slot)) };
                Ok(entry)
            })
            .collect::<Result<Vec<(*const AtomicPtr<c_void>, *const c_void)>, String>>()?;
        if let Some(initialize) = image.initialize {
            // SAFETY: the record names a registration function without
            // preconditions, run once before any body of the image.
            unsafe { initialize() };
        }
        for (redirect, (slot, _)) in redirects.iter().zip(&slots) {
            // SAFETY: the slot is a live pointer-sized static that calls load
            // atomically. Release publishes the image's initialized data.
            unsafe { (**slot).store(redirect.body.cast_mut(), Ordering::Release) };
        }
        self.0.push(image);
        let mut live = Vec::new();
        crate::lifetime::live_actors::for_each_live(|actor| {
            let state = actor.actor_state.load(Ordering::Acquire);
            // An ended actor stays tracked until its last handle goes.
            if state != HewActorState::Crashed as i32 && state != HewActorState::Stopped as i32 {
                live.extend(actor.dispatch.map(|dispatch| dispatch as usize));
            }
        });
        let entries: BTreeSet<_> = slots.iter().map(|(_, entry)| entry.addr()).collect();
        let actors = live.iter().filter(|actor| entries.contains(actor)).count();
        // Each image has its own dispatch function for one actor type.
        let mut crashed: BTreeSet<_> = CRASHED
            .access(|crashed| crashed.clone())
            .into_iter()
            .flatten()
            .map(crate::actor_names::type_name)
            .collect();
        for actor in live {
            crashed.remove(&crate::actor_names::type_name(actor));
        }
        Ok(Reached { actors, crashed })
    }
}

fn current_euid() -> u32 {
    // SAFETY: `geteuid` has no preconditions and always succeeds.
    unsafe { libc::geteuid() }
}

#[derive(Debug, PartialEq, Eq)]
enum SocketCheckError {
    NotFound,
    Rejected(String),
}

impl std::fmt::Display for SocketCheckError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NotFound => f.write_str("socket not found"),
            Self::Rejected(reason) => f.write_str(reason),
        }
    }
}

/// Verify that the reload control path is a real Unix socket (not a symlink)
/// owned by `expected_uid` and not world-accessible before connecting.
fn verify_control_socket_path(path: &Path, expected_uid: u32) -> Result<(), SocketCheckError> {
    let meta = match std::fs::symlink_metadata(path) {
        Ok(meta) => meta,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            return Err(SocketCheckError::NotFound);
        }
        Err(error) => {
            return Err(SocketCheckError::Rejected(format!(
                "cannot inspect control socket: {error}"
            )));
        }
    };
    if !meta.file_type().is_socket() {
        return Err(SocketCheckError::Rejected(
            "control path is not a Unix domain socket".into(),
        ));
    }
    if meta.uid() != expected_uid {
        return Err(SocketCheckError::Rejected(format!(
            "control socket owner uid {} does not match process euid {expected_uid}",
            meta.uid()
        )));
    }
    if meta.mode() & 0o007 != 0 {
        return Err(SocketCheckError::Rejected(format!(
            "control socket mode {:04o} permits world access",
            meta.mode() & 0o7777
        )));
    }
    Ok(())
}

/// Verify via kernel peer credentials that the listening peer on `stream`
/// runs as `expected_uid`, so another local user cannot inject `dlopen` paths.
fn verify_control_peer(stream: &UnixStream, expected_uid: u32) -> Result<(), String> {
    let peer_uid = peer_euid(stream)?;
    if peer_uid != expected_uid {
        return Err(format!(
            "peer uid {peer_uid} does not match process euid {expected_uid}"
        ));
    }
    Ok(())
}

#[cfg(any(target_os = "linux", target_os = "android"))]
fn peer_euid(stream: &UnixStream) -> Result<u32, String> {
    let mut cred = libc::ucred {
        pid: 0,
        uid: 0,
        gid: 0,
    };
    #[expect(
        clippy::cast_possible_truncation,
        reason = "size_of::<libc::ucred>() is 12 bytes and fits in socklen_t"
    )]
    let mut len = std::mem::size_of::<libc::ucred>() as libc::socklen_t;
    // SAFETY: `stream` owns a live Unix socket fd and `cred` is writable for `len` bytes.
    let rc = unsafe {
        libc::getsockopt(
            stream.as_raw_fd(),
            libc::SOL_SOCKET,
            libc::SO_PEERCRED,
            (&raw mut cred).cast::<c_void>(),
            &raw mut len,
        )
    };
    if rc != 0 {
        return Err(format!(
            "SO_PEERCRED failed: {}",
            std::io::Error::last_os_error()
        ));
    }
    Ok(cred.uid)
}

#[cfg(any(
    target_os = "macos",
    target_os = "ios",
    target_os = "freebsd",
    target_os = "openbsd",
    target_os = "netbsd",
    target_os = "dragonfly"
))]
fn peer_euid(stream: &UnixStream) -> Result<u32, String> {
    let mut user_id: libc::uid_t = 0;
    let mut group_id: libc::gid_t = 0;
    // SAFETY: `stream` owns a live Unix socket fd and both pointers are writable.
    let rc = unsafe { libc::getpeereid(stream.as_raw_fd(), &raw mut user_id, &raw mut group_id) };
    if rc != 0 {
        return Err(format!(
            "getpeereid failed: {}",
            std::io::Error::last_os_error()
        ));
    }
    Ok(user_id)
}

#[cfg(not(any(
    target_os = "linux",
    target_os = "android",
    target_os = "macos",
    target_os = "ios",
    target_os = "freebsd",
    target_os = "openbsd",
    target_os = "netbsd",
    target_os = "dragonfly"
)))]
fn peer_euid(_stream: &UnixStream) -> Result<u32, String> {
    Err("peer credential verification is unsupported on this platform".into())
}

fn loader_error() -> String {
    // SAFETY: `dlerror` returns null or a C string valid until the next loader
    // call on this thread.
    let message = unsafe { libc::dlerror() };
    if message.is_null() {
        return "the loader gave no reason".into();
    }
    // SAFETY: checked non-null above.
    unsafe { CStr::from_ptr(message) }
        .to_string_lossy()
        .into_owned()
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::reload::HewReloadRedirect;

    const fn body(address: usize) -> *const c_void {
        std::ptr::without_provenance(address)
    }

    /// The tables of a test image, constant statics like those of a real one.
    struct Table<T>(T);

    // SAFETY: the pointers name other statics or are never dereferenced, and
    // the slots they reach are atomics.
    unsafe impl<T> Sync for Table<T> {}

    /// An image with one slot that holds `current`, taking over `redirects`,
    /// and that slot.
    macro_rules! image {
        ($generation:expr, $current:expr, [$($redirect:expr),*]) => {{
            static SLOT: AtomicPtr<c_void> = AtomicPtr::new(body($current).cast_mut());
            static SLOTS: Table<[*const AtomicPtr<c_void>; 1]> = Table([&raw const SLOT]);
            static ENTRIES: Table<[*const c_void; 1]> = Table([body($current)]);
            static REDIRECTS: Table<&[HewReloadRedirect]> = Table(&[$($redirect),*]);
            #[allow(clippy::cast_possible_truncation, reason = "a handful of redirects")]
            static IMAGE: Table<HewReloadImage> = Table(HewReloadImage {
                generation: $generation,
                slot_count: 1,
                redirect_count: REDIRECTS.0.len() as u32,
                slots: SLOTS.0.as_ptr(),
                entries: ENTRIES.0.as_ptr(),
                redirects: REDIRECTS.0.as_ptr(),
                initialize: None,
            });
            (&IMAGE.0, &SLOT)
        }};
    }

    const fn redirect(generation: u32, slot: u32, address: usize) -> HewReloadRedirect {
        HewReloadRedirect {
            generation,
            slot,
            body: body(address),
        }
    }

    fn holds(slot: &AtomicPtr<c_void>) -> usize {
        slot.load(Ordering::Acquire).addr()
    }

    #[test]
    fn a_patch_takes_over_the_slots_of_every_earlier_image() {
        let (program, first) = image!(0, 0x10, []);
        let (one, second) = image!(1, 0x20, [redirect(0, 0, 0x20)]);
        let (two, _) = image!(2, 0x30, [redirect(0, 0, 0x30), redirect(1, 0, 0x30)]);
        let mut images = Images(vec![program]);
        images.adopt(one).unwrap();
        assert_eq!((holds(first), holds(second)), (0x20, 0x20));
        images.adopt(two).unwrap();
        assert_eq!((holds(first), holds(second)), (0x30, 0x30));
    }

    #[test]
    fn a_refused_patch_changes_no_slot() {
        let (program, slot) = image!(0, 0x10, []);
        let mut images = Images(vec![program]);
        let (unknown_slot, _) = image!(1, 0x20, [redirect(0, 0, 0x20), redirect(0, 1, 0x20)]);
        let (unknown_image, _) = image!(1, 0x20, [redirect(0, 0, 0x20), redirect(1, 0, 0x20)]);
        let (skipped, _) = image!(2, 0x20, [redirect(0, 0, 0x20)]);
        for refused in [unknown_slot, unknown_image, skipped] {
            images.adopt(refused).unwrap_err();
            assert_eq!(holds(slot), 0x10);
            assert_eq!(images.0.len(), 1);
        }
    }

    #[test]
    fn a_file_that_is_no_patch_is_refused() {
        let (program, _) = image!(0, 0x10, []);
        let error = Images(vec![program])
            .load("/nonexistent/change")
            .unwrap_err();
        assert!(error.contains("/nonexistent/change"), "{error}");
    }

    #[test]
    fn control_socket_and_peer_uid_verification_fail_closed() {
        use std::os::unix::fs::PermissionsExt;
        use std::os::unix::net::UnixListener;

        let dir = tempfile::tempdir().expect("tempdir");
        let sock_path = dir.path().join("reload.sock");
        let listener = UnixListener::bind(&sock_path).expect("bind test reload socket");
        std::fs::set_permissions(&sock_path, std::fs::Permissions::from_mode(0o600))
            .expect("chmod 0600");

        let uid = current_euid();
        assert_eq!(verify_control_socket_path(&sock_path, uid), Ok(()));
        assert!(matches!(
            verify_control_socket_path(&sock_path, uid.wrapping_add(1)),
            Err(SocketCheckError::Rejected(_))
        ));

        // World-accessible socket must be rejected.
        std::fs::set_permissions(&sock_path, std::fs::Permissions::from_mode(0o666))
            .expect("chmod 0666");
        assert!(matches!(
            verify_control_socket_path(&sock_path, uid),
            Err(SocketCheckError::Rejected(_))
        ));

        // Symlink to socket must be rejected.
        std::fs::set_permissions(&sock_path, std::fs::Permissions::from_mode(0o600))
            .expect("restore chmod 0600");
        let link_path = dir.path().join("reload.link");
        std::os::unix::fs::symlink(&sock_path, &link_path).expect("symlink");
        assert!(matches!(
            verify_control_socket_path(&link_path, uid),
            Err(SocketCheckError::Rejected(_))
        ));

        // Connected peer UID must match our euid and fail closed on mismatch.
        let stream = UnixStream::connect(&sock_path).expect("connect");
        let _accepted = listener.accept().expect("accept");
        assert_eq!(verify_control_peer(&stream, uid), Ok(()));
        assert!(verify_control_peer(&stream, uid.wrapping_add(1)).is_err());
    }
}
