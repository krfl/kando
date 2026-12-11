//! The board model, storage and git sync behind the `kando` binary.
//!
//! This library is here for the binary and its tests. It is not a supported
//! interface and can change in any release. Scripts and other tools should
//! use the `kando` command, which has `--json` output.

pub mod board;
pub mod config;

// Re-exports of the types most callers need.
pub use board::{Board, Card, Column, Policies, Priority, Template};
pub use board::storage::{BoardContext, BoardMode};
pub use config::{BoardConfig, KandoToml, LocalConfig};
