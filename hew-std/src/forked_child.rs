//! A child process that holds copies of this process's descriptors.

/// A forked child that waits, as one between fork and exec does, holding a
/// copy of every descriptor this process had open. Dropping it ends the child.
pub(crate) struct ForkedChild(libc::pid_t);

impl ForkedChild {
    pub(crate) fn hold_descriptors() -> Self {
        // SAFETY: the child calls only async-signal-safe functions.
        let pid = unsafe { libc::fork() };
        assert!(pid >= 0, "fork: {}", std::io::Error::last_os_error());
        if pid == 0 {
            loop {
                // SAFETY: pause is async-signal-safe; the parent kills the child.
                unsafe { libc::pause() };
            }
        }
        Self(pid)
    }
}

impl Drop for ForkedChild {
    fn drop(&mut self) {
        // SAFETY: the child is this process's own and is reaped once.
        unsafe {
            libc::kill(self.0, libc::SIGKILL);
            libc::waitpid(self.0, std::ptr::null_mut(), 0);
        }
    }
}
