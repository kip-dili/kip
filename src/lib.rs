#![forbid(unsafe_code)]

mod argument_buffer;
pub mod ast;
mod cache;
mod case_order;
pub mod cli;
mod cli_check;
mod cli_debug;
pub mod codegen;
#[cfg(all(target_arch = "x86_64", target_os = "linux"))]
pub mod compiler;
pub mod engine;
pub(crate) mod formatter;
mod integer;
pub use integer::Integer;
pub mod language_server;
pub mod lexer;
pub mod morphology;
pub mod names;
pub mod parser;
pub mod render;
pub mod runtime;
pub mod source;
pub mod typecheck;
