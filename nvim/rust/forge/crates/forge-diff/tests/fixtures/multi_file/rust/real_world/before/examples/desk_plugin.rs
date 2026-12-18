//! A host owns the desk for the duration of a synchronous visitor call.
use std::ffi::{CStr, c_char, c_int};
use std::ptr::NonNull;

type Visit = unsafe extern "C" fn(*const c_char, usize) -> c_int;

#[repr(C)]
pub struct Desk {
    pub name: *const c_char,
    pub count: usize,
    pub visit: Visit,
}

/// # Safety
/// The host must provide a live descriptor, a NUL-terminated name and a
/// compatible visitor for the entire call. A null descriptor is permitted.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn nightline_visit(desk: *const Desk) -> c_int {
    let Some(handle) = NonNull::new(desk.cast_mut()) else {
        return -1;
    };
    // SAFETY: the caller keeps the descriptor live for this call.
    let desk = unsafe { handle.as_ref() };
    if desk.name.is_null() {
        return -2;
    }
    // SAFETY: the visitor and its arguments have the shared host lifetime.
    unsafe { (desk.visit)(desk.name, desk.count) }
}

#[cfg(unix)]
mod terminal {
    use super::c_int;

    unsafe extern "C" {
        #[link_name = "isatty"]
        fn is_terminal(fd: c_int) -> c_int;
    }

    pub(super) fn interactive() -> bool {
        // SAFETY: isatty accepts any file descriptor and sets errno on failure.
        unsafe { is_terminal(1) == 1 }
    }
}

#[cfg(not(unix))]
mod terminal {
    use std::io::{self, IsTerminal};

    pub(super) fn interactive() -> bool {
        io::stdout().is_terminal()
    }
}

unsafe extern "C" fn show(name: *const c_char, count: usize) -> c_int {
    // SAFETY: nightline_visit passes the host's validated C string.
    let name = unsafe { CStr::from_ptr(name) }.to_string_lossy();
    let separator = if terminal::interactive() { " · " } else { "\t" };
    println!("{name}{separator}{count}");
    0
}

fn main() {
    let desk = Desk { name: c"Ferry desk".as_ptr(), count: 3, visit: show };
    // SAFETY: the desk remains in this stack frame and the string is static.
    let status = unsafe { nightline_visit(&desk) };
    assert_eq!(status, 0);
}
