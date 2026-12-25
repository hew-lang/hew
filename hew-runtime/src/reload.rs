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
use std::os::unix::net::UnixStream;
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
    let control = match UnixStream::connect(&address) {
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
        let handle = unsafe { libc::dlopen(path.as_ptr(), libc::RTLD_NOW | libc::RTLD_LOCAL) };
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
}
