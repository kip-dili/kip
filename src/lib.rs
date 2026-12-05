#![forbid(unsafe_code)]

pub mod ast;
mod cache;
pub mod cli;
mod cli_debug;
pub mod codegen;
#[cfg(all(target_arch = "x86_64", target_os = "linux", not(kipc_sdk_only)))]
pub mod compiler;
pub mod engine;
pub mod language_server;
pub mod lexer;
pub mod morphology;
pub mod names;
pub mod parser;
pub mod render;
pub mod runtime;
pub mod source;
pub mod typecheck;
