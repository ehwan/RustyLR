// The CLI and the browser compile exactly the same engine.
#[path = "../../../rusty_lr_executable/src/playground/mod.rs"]
mod playground;

use std::cell::RefCell;

thread_local! {
    static BUFFER: RefCell<Vec<u8>> = const { RefCell::new(Vec::new()) };
}

// Only one request is in flight per worker. The host writes UTF-8 to input(),
// calls execute() once, then copies the result before the next input().
#[unsafe(no_mangle)]
pub extern "C" fn input(size: usize) -> *mut u8 {
    BUFFER.with_borrow_mut(|bytes| {
        bytes.resize(size, 0);
        bytes.as_mut_ptr()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn execute() -> usize {
    BUFFER.with_borrow_mut(|bytes| {
        *bytes = playground::request(bytes);
        bytes.len()
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn output() -> *const u8 {
    BUFFER.with_borrow(|bytes| bytes.as_ptr())
}
