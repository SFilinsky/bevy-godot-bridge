//! Keep engine console calls on the scene thread. A worker sends ordinary
//! text with its result, so each match owns its messages until collection.
use godot::classes::Os;
use godot::global::{godot_error, godot_print};
use godot::obj::Singleton;
use std::cell::{Cell, RefCell};
use std::fmt::Arguments;
use std::mem::take;

pub(super) type Lines = Vec<(bool, String)>;

thread_local! {
    static VERBOSE: Cell<Option<bool>> = const { Cell::new(None) };
    static LINES: RefCell<Lines> = const { RefCell::new(Vec::new()) };
}

/// Read the host setting once before starting a worker.
pub fn verbose_output() -> bool {
    VERBOSE.get().unwrap_or_else(|| Os::singleton().is_stdout_verbose())
}

pub(super) fn set_worker_output(verbose: bool) {
    VERBOSE.set(Some(verbose));
}

pub(super) fn drain() -> Lines {
    LINES.with_borrow_mut(take)
}

/// Print directly in the scene or send text back with the current calculation.
pub fn print_to_host(error: bool, message: Arguments<'_>) {
    if VERBOSE.get().is_some() {
        LINES.with_borrow_mut(|lines| lines.push((error, message.to_string())));
    } else if error {
        godot_error!("{message}");
    } else {
        godot_print!("{message}");
    }
}
