//! A pseudo-console. The standard library cannot start a process in one.

use std::ffi::OsStr;
use std::fs::File;
use std::io::{Error, Read, Write};
use std::os::windows::ffi::OsStrExt;
use std::os::windows::io::{AsRawHandle, FromRawHandle, OwnedHandle};
use std::path::Path;
use std::ptr::{null, null_mut};
use std::sync::mpsc;
use std::time::Duration;

use windows_sys::Win32::Foundation::WAIT_TIMEOUT;
use windows_sys::Win32::System::Console::{ClosePseudoConsole, CreatePseudoConsole, COORD, HPCON};
use windows_sys::Win32::System::Pipes::CreatePipe;
use windows_sys::Win32::System::Threading::{
    CreateProcessW, DeleteProcThreadAttributeList, InitializeProcThreadAttributeList,
    TerminateProcess, UpdateProcThreadAttribute, WaitForSingleObject, CREATE_UNICODE_ENVIRONMENT,
    EXTENDED_STARTUPINFO_PRESENT, INFINITE, PROCESS_INFORMATION,
    PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE, STARTF_USESTDHANDLES, STARTUPINFOEXW,
};

/// `hew eval` and the console it owns.
pub struct Device {
    process: OwnedHandle,
    console: HPCON,
    keyboard: File,
    screen: mpsc::Receiver<Vec<u8>>,
}

/// The read and write ends of a new pipe.
fn pipe() -> (File, File) {
    let (mut read, mut write) = (null_mut(), null_mut());
    // SAFETY: fills two handles, each owned once here.
    unsafe {
        let made = CreatePipe(&raw mut read, &raw mut write, null(), 0);
        assert_ne!(made, 0, "{}", Error::last_os_error());
        (File::from_raw_handle(read), File::from_raw_handle(write))
    }
}

fn wide(text: &OsStr) -> Vec<u16> {
    text.encode_wide().chain([0]).collect()
}

/// This process's environment with `HEW_HOME` set to `home`.
fn environment(home: &Path) -> Vec<u16> {
    let mut block = Vec::new();
    for (name, value) in std::env::vars_os()
        .filter(|(name, _)| !name.eq_ignore_ascii_case("HEW_HOME"))
        .chain([("HEW_HOME".into(), home.into())])
    {
        block.extend(name.encode_wide());
        block.push(u16::from(b'='));
        block.extend(wide(&value));
    }
    block.push(0);
    block
}

impl Device {
    pub fn open(hew: &Path, directory: &Path) -> Self {
        let (keys, keyboard) = pipe();
        let (mut screen, output) = pipe();
        let mut console: HPCON = 0;
        // SAFETY: both pipe ends are open; the console keeps copies of them.
        let made = unsafe {
            CreatePseudoConsole(
                COORD { X: 200, Y: 50 },
                keys.as_raw_handle(),
                output.as_raw_handle(),
                0,
                &raw mut console,
            )
        };
        assert_eq!(made, 0, "create a pseudo-console");
        drop((keys, output));
        let process = start(hew, directory, console);
        let (send, receive) = mpsc::channel();
        std::thread::spawn(move || {
            let mut bytes = [0; 4096];
            while let Ok(count @ 1..) = screen.read(&mut bytes) {
                if send.send(bytes[..count].to_vec()).is_err() {
                    return;
                }
            }
        });
        Self {
            process,
            console,
            keyboard,
            screen: receive,
        }
    }

    pub fn write(&mut self, bytes: &[u8]) {
        self.keyboard.write_all(bytes).unwrap();
    }

    /// What the console drew, or nothing when `timeout` passes first.
    pub fn read(&mut self, timeout: Duration) -> Vec<u8> {
        self.screen.recv_timeout(timeout).unwrap_or_default()
    }

    pub fn runs(&mut self) -> bool {
        // SAFETY: reads the state of an owned process.
        unsafe { WaitForSingleObject(self.process.as_raw_handle(), 0) == WAIT_TIMEOUT }
    }
}

fn start(hew: &Path, directory: &Path, console: HPCON) -> OwnedHandle {
    let mut command = wide(format!("\"{}\" eval", hew.display()).as_ref());
    let environment = environment(directory);
    let directory = wide(directory.as_os_str());
    let mut size = 0;
    // SAFETY: the first call only reports the size that the second one uses,
    // and every buffer outlives the process's creation.
    unsafe {
        InitializeProcThreadAttributeList(null_mut(), 1, 0, &raw mut size);
        let mut attributes = vec![0_usize; size.div_ceil(size_of::<usize>())];
        let list = attributes.as_mut_ptr().cast();
        let ready = InitializeProcThreadAttributeList(list, 1, 0, &raw mut size);
        assert_ne!(ready, 0, "{}", Error::last_os_error());
        let attached = UpdateProcThreadAttribute(
            list,
            0,
            PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE as usize,
            console as *const _,
            size_of::<HPCON>(),
            null_mut(),
            null(),
        );
        assert_ne!(attached, 0, "{}", Error::last_os_error());
        let mut startup: STARTUPINFOEXW = std::mem::zeroed();
        startup.StartupInfo.cb = size_of::<STARTUPINFOEXW>().try_into().unwrap();
        // Without this the program would get this test's redirected streams.
        startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
        startup.lpAttributeList = list;
        let mut process: PROCESS_INFORMATION = std::mem::zeroed();
        let started = CreateProcessW(
            null(),
            command.as_mut_ptr(),
            null(),
            null(),
            0,
            EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT,
            environment.as_ptr().cast(),
            directory.as_ptr(),
            (&raw const startup).cast(),
            &raw mut process,
        );
        assert_ne!(started, 0, "{}", Error::last_os_error());
        DeleteProcThreadAttributeList(list);
        drop(OwnedHandle::from_raw_handle(process.hThread));
        OwnedHandle::from_raw_handle(process.hProcess)
    }
}

impl Drop for Device {
    fn drop(&mut self) {
        // SAFETY: ends the owned process, then the console it ran in.
        unsafe {
            TerminateProcess(self.process.as_raw_handle(), 1);
            WaitForSingleObject(self.process.as_raw_handle(), INFINITE);
            ClosePseudoConsole(self.console);
        }
    }
}
