//! The board model, storage and git sync behind the `kando` binary.
//!
//! This library is here for the binary and its tests. It is not a supported
//! interface and can change in any release, which is why nothing in it shows
//! up in these docs. Scripts and other tools should use the `kando` command,
//! which has `--json` output.

#[doc(hidden)]
pub mod board;
#[doc(hidden)]
pub mod config;

// Short paths for the types the binary and the tests use most.
#[doc(hidden)]
pub use board::{Board, Card, Column, Policies, Priority, Template};
#[doc(hidden)]
pub use board::storage::{BoardContext, BoardMode};
#[doc(hidden)]
pub use config::{BoardConfig, KandoToml, LocalConfig};
