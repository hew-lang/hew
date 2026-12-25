//! Images whose code a running program replaces in place (`hew live`).
//!
//! Every replaceable body is reached through a slot: a pointer the image owns
//! and each call loads. A patch image names the slots of earlier images its own
//! bodies take over. The compiler only pairs bodies with the same private ABI
//! and the same data shapes, so a call through a redirected slot is an ordinary
//! call. Images are never unloaded: frames that entered an earlier body finish
//! in it.

use core::ffi::c_void;
use core::sync::atomic::AtomicPtr;

/// The image record a patch exports for the runtime to find.
pub const SYMBOL_RELOAD_IMAGE: &str = "HewReloadImage";

/// Names the Unix socket on which a replaceable program receives patches.
pub const RELOAD_CONTROL_ENV: &str = "HEW_INTERNAL_RELOAD_CONTROL";

/// One slot of an earlier image and the body that takes it over.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewReloadRedirect {
    pub generation: u32,
    pub slot: u32,
    pub body: *const c_void,
}

/// One image's slots and what it replaces.
#[repr(C)]
#[derive(Debug)]
pub struct HewReloadImage {
    /// Zero for the program, then one more for each patch loaded into it.
    pub generation: u32,
    pub slot_count: u32,
    pub redirect_count: u32,
    pub slots: *const *const AtomicPtr<c_void>,
    /// The stub that enters each slot, by which the runtime knows an actor.
    pub entries: *const *const c_void,
    pub redirects: *const HewReloadRedirect,
    /// Registers the names of the image's actors. Null in the program, whose
    /// entry has already registered them.
    pub initialize: Option<unsafe extern "C" fn()>,
}
