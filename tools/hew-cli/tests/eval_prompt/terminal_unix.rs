//! A pseudo-terminal from `openpty`.

use std::fs::File;
use std::io::{Read, Write};
use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
use std::os::unix::process::CommandExt;
use std::path::Path;
use std::process::{Child, Command};
use std::time::Duration;

/// `hew eval` and the terminal it owns.
pub struct Device {
    process: Child,
    screen: File,
}

impl Device {
    #[allow(
        clippy::useless_conversion,
        reason = "ioctl request types differ between Linux and macOS"
    )]
    pub fn open(hew: &Path, directory: &Path) -> Self {
        let (mut master, mut slave) = (-1, -1);
        // SAFETY: the null arguments select default terminal settings.
        let opened = unsafe {
            libc::openpty(
                &raw mut master,
                &raw mut slave,
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                std::ptr::null_mut(),
            )
        };
        assert_eq!(opened, 0, "{}", std::io::Error::last_os_error());
        // SAFETY: openpty returned two new descriptors, each owned once here.
        let (screen, slave) = unsafe { (File::from_raw_fd(master), OwnedFd::from_raw_fd(slave)) };
        // SAFETY: marks an owned descriptor close-on-exec.
        unsafe { libc::fcntl(master, libc::F_SETFD, libc::FD_CLOEXEC) };
        let mut command = Command::new(hew);
        command
            .arg("eval")
            .current_dir(directory)
            .env("HEW_HOME", directory)
            .env("TERM", "xterm")
            .stdin(slave.try_clone().unwrap())
            .stdout(slave.try_clone().unwrap())
            .stderr(slave);
        // SAFETY: only async-signal-safe calls run between fork and exec.
        unsafe {
            command.pre_exec(|| {
                if libc::setsid() == -1 || libc::ioctl(0, libc::TIOCSCTTY.into(), 0) == -1 {
                    return Err(std::io::Error::last_os_error());
                }
                Ok(())
            });
        }
        Self {
            process: command.spawn().unwrap(),
            screen,
        }
    }

    pub fn write(&mut self, bytes: &[u8]) {
        self.screen.write_all(bytes).unwrap();
    }

    /// What the program wrote, or nothing when `timeout` passes first.
    pub fn read(&mut self, timeout: Duration) -> Vec<u8> {
        let mut ready = libc::pollfd {
            fd: self.screen.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        // SAFETY: polls one valid descriptor.
        unsafe { libc::poll(&raw mut ready, 1, timeout.as_millis().try_into().unwrap()) };
        let mut bytes = vec![0; 4096];
        let count = if ready.revents == 0 {
            0
        } else {
            self.screen.read(&mut bytes).unwrap_or(0)
        };
        bytes.truncate(count);
        bytes
    }

    pub fn runs(&mut self) -> bool {
        self.process.try_wait().unwrap().is_none()
    }
}

impl Drop for Device {
    fn drop(&mut self) {
        let _ = self.process.kill();
        let _ = self.process.wait();
    }
}
