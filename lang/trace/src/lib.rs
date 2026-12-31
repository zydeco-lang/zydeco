//! Every step of one Zydeco compilation as a stream of events.
//!
//! A [`Tracer`] compiles a source root like the backends do and reports each program on the way
//! with the place of every node in its text, where that node came from, and why a pass changed it.
//! The readers of a trace decide how any of it looks.

mod core;
mod evaluate;
pub mod event;
mod page;
mod record;
mod source;

pub use event::Event;
pub use record::{TraceError, Tracer};
