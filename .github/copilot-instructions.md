
# AI Coding Agent Instructions for mexl-rs

## Project Overview
**mexl** is a Rust-based expression language interpreter for evaluating expressions with operators, functions, type casting, null coalescing, and WASI integration. The core pipeline is:

```
Input String → compile() → Program → run() → Object (result)
               ↓                        ↓
          [Lexer → Parser → Compiler]  [VM]
```

### Core Components
- **Lexer** ([src/lexer.rs](crates/mexl/src/lexer.rs)): Tokenizes input
- **Parser** ([src/parser.rs](crates/mexl/src/parser.rs)): Pratt parser builds AST
- **Compiler** ([src/compiler.rs](crates/mexl/src/compiler.rs)): AST → bytecode
- **VM** ([src/vm.rs](crates/mexl/src/vm.rs)): Stack-based bytecode execution
- **AST** ([src/ast.rs](crates/mexl/src/ast.rs)): Expression enum for syntax nodes
- **Objects** ([src/object.rs](crates/mexl/src/object.rs)): Runtime values, type conversions
- **Environment** ([src/environment.rs](crates/mexl/src/environment.rs)): Variable bindings
- **Builtins** ([src/builtin.rs](crates/mexl/src/builtin.rs)): Native functions (len, lower, upper, etc.)
- **Bytecode** ([src/code.rs](crates/mexl/src/code.rs)): Opcodes and instruction encoding

### WASI Integration
- **WASI bindings** ([crates/wasi/src/bindings.rs](crates/wasi/src/bindings.rs), [wit/mexl-wasi.wit](crates/wasi/wit/mexl-wasi.wit)) expose compile/run to WASM components
- **WASI adapter** ([crates/wasi/src/lib.rs](crates/wasi/src/lib.rs)): Caches compiled programs, runs with JSON environments
- **Integration tests** ([crates/wasi/tests/integration.rs](crates/wasi/tests/integration.rs)): Validates WASI component model

## Design Patterns

### Null Coalescing
Null values are **not errors**—they coalesce to the default of the other operand type:
- `null + 5` → `5` (null adopts integer)
- `null + "text"` → `"text"` (null adopts string)
- `null` alone → `Object::Null`
See [object.rs](crates/mexl/src/object.rs) for default helpers.

### Type Unification
Infix operations unify integer/float to float; other mismatches do not error. See [vm.rs](crates/mexl/src/vm.rs) `execute_binary_operation`.

### Integer Division
Integer division truncates (`3 / 2 = 1`). Explicit float cast enforces float division: `(3 as float) / 2 = 1.5`. Casting result does not affect algebra: `(3 / 2) as float = 1.0`.

### Builtin Function Design
- **Guaranteed return type**: e.g., `len()` always returns integer
- **Null handling**: Returns default type (e.g., `len(null) = 0`)
- **Invalid non-null input**: Raises error (user must cast)

## Developer Workflows

### Build & Test
```bash
cargo build        # Compile the library
cargo test         # Run tests (test_compile_and_run in lib.rs)
```

### WASI Build & Test
```bash
cargo build --package mexl-wasi --target wasm32-wasip1
cargo test --package mexl-wasi
```

### Adding a Builtin Function
1. Define handler in [builtin.rs](crates/mexl/src/builtin.rs) as `fn(Vec<Object>) -> Result<Object, MexlError>`
2. Register in [compiler.rs](crates/mexl/src/compiler.rs) to emit OpCall opcode with function index
3. Register in [vm.rs](crates/mexl/src/vm.rs) to map index to handler

### Adding an Operator
1. Add token to [token.rs](crates/mexl/src/token.rs)
2. Add precedence in [parser.rs](crates/mexl/src/parser.rs) `get_precedence`
3. Add infix/prefix parsing in [parser.rs](crates/mexl/src/parser.rs)
4. Add opcode to [code.rs](crates/mexl/src/code.rs)
5. Add compilation in [compiler.rs](crates/mexl/src/compiler.rs)
6. Add VM execution in [vm.rs](crates/mexl/src/vm.rs)

### Operator Precedence (Lowest to Highest)
Defined in [parser.rs](crates/mexl/src/parser.rs): Or → And → Equals → Comparison → Sum → Product → Prefix → Cast → Call → Index

## Key File Reference
- **Entry point**: [src/lib.rs](crates/mexl/src/lib.rs) — `compile()`, `run()`, `eval()`
- **Test fixtures**: [src/tests/fixtures.rs](crates/mexl/src/tests/fixtures.rs)
- **Type system**: [src/object.rs](crates/mexl/src/object.rs)
- **Bytecode format**: [src/code.rs](crates/mexl/src/code.rs)
- **Error handling**: Uses `Result<T, MexlError>` throughout

## Known Limitations & TODOs
- [ ] WASI bindings: Only basic compile/run exposed, no advanced features

## Test Coverage
- Extensive fixtures in [src/tests/fixtures.rs](crates/mexl/src/tests/fixtures.rs) for all types, null coalescing, errors, and WASI

## License
- MIT License ([LICENSE](LICENSE))

### Adding a Builtin Function
1. Define handler in [builtin.rs](src/builtin.rs) with signature `fn(Vec<Object>) -> Result<Object, MexlError>`
2. Register in [compiler.rs](src/compiler.rs) `compile_call` case to emit OpCall opcode with function index
3. Register in [vm.rs](src/vm.rs) `execute_call` to map index to handler function

### Adding an Operator
1. Add token to [token.rs](src/token.rs) (e.g., TokenType::CustomOp)
2. Add precedence in [parser.rs](src/parser.rs) `get_precedence`
3. Add infix/prefix parsing in [parser.rs](src/parser.rs) `parse_infix_expression`
4. Add opcode to [code.rs](src/code.rs) (e.g., OpCustom)
5. Add compilation in [compiler.rs](src/compiler.rs) `compile_infix_expression`
6. Add VM execution in [vm.rs](src/vm.rs) `execute_binary_operation`

### Operator Precedence (Lowest to Highest)
Defined in [parser.rs](src/parser.rs#L5-L16): Or → And → Equals → Comparison → Sum → Product → Prefix → Cast → Call → Index

## Key File Reference
- **Entry point**: [src/lib.rs](src/lib.rs) — `compile()` and `run()` functions
- **Test fixtures**: [src/tests/fixtures.rs](src/tests/fixtures.rs) — reusable test data
- **Type system**: [src/object.rs](src/object.rs) — Object enum and cast functions
- **Bytecode format**: [src/code.rs](src/code.rs) — Opcode enum and instruction helpers
- **Error handling**: Uses `Result<T, String>` throughout; errors bubble up from compile/run phases

## Known Limitations & TODOs
- [ ] Error if multiple top-level expressions (currently terminates early)
- [ ] Index operator for arrays/strings (`arr[0]`, `str[1]`)
- [ ] Array members via dot notation (e.g., `arr.0 == arr[0]`)
- [ ] Slice operator for arrays/strings (e.g., `arr[1..5]`, `str[..3]`)
