# mexl-rs

[![build](https://github.com/stevecallear/mexl-rs/actions/workflows/test.yml/badge.svg)](https://github.com/stevecallear/mexl-rs/actions)

This repository contains the Rust implementation of the **mexl** expression language and related WASI bindings.

## Repository Structure

- [crates/mexl](crates/mexl/README.md): The core mexl expression language interpreter, including parser, compiler, VM, and standard library.
- [crates/wasi](crates/wasi/README.md): WASI component bindings for mexl, exposing compile and run functionality to WebAssembly runtimes.

Each crate contains its own README with usage examples, language details, and integration notes.

## Getting Started

See the [mexl crate README](crates/mexl/README.md) for a language overview, examples, and API documentation.

For WASI/wasmtime integration, see the [mexl_wasi crate README](crates/wasi/README.md) and the integration tests in [crates/wasi/tests/integration.rs](crates/wasi/tests/integration.rs).