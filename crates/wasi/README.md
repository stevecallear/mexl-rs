# mexl_wasi

mexl_wasi exposes the compile and run functionality of the mexl expression language using the WASI component model. It provides a WASI interface that allows expression to be compiled and executed with a given environment from any WASI-compatible runtime.

The interface includes two main functions: `compile`, which takes an expression string and returns a program ID, and `run`, which takes a program ID and a JSON-encoded environment and returns the result value. This design enables easy integration with runtimes such as [wasmtime](https://github.com/bytecodealliance/wasmtime), and allows environments to be passed as JSON for maximum interoperability.

## Example Usage

See the integration test in [tests/integration.rs](tests/integration.rs) for a complete example using wasmtime to load and call the WASI component.