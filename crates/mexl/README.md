# mexl

`mexl` is a simple expression language. Originally written in [Go](https://github.com/stevecallear/mexl), it has been ported primarly as a learning exercise and to provide a stronger foundation for WASI targets.

It is intended to offer a simple syntax for expressions, but with high performance and a type system designed to reduce complexity when handling unknown inputs.

## Getting Started

```rust
use mexl::{Environment, compile, run};

let program = compile("email ew \"@email.com\" or \"beta\" in roles").unwrap();
let mut env = Environment::default();
env.set("email", "user@email.com".into());
env.set("roles", vec!["admin".into(), "beta".into()].into());
let result = run(&program, &env).unwrap();
assert_eq!(result, true.into());
```

## Language Overview

### Operators

| Operator | Alternative | Description |
|----------|--------|-------------|
| eq | == | equal |
| ne | != | not equal |
| lt | < | less than |
| gt | > | greater than |
| le | <= | less than or equal |
| ge | >= | greater than or equal |
| sw | | starts with |
| ew | | ends with |
| in | | in an array or string |
| and | && | and |
| or | \|\| | or |
| not | ! | not |

### Null Coalescing

Nulls are coalesced by default. The following expression would evaluate to null:

```rust
let out = mexl::eval("x.y.z", &env)?; // x is not defined, out is null
```

### Type Coercion

Numeric expressions containing float and integer values will result in a float value:

```rust
let out = mexl::eval("1 + 1.1", &env)?; // out is 2.1
```

Integer division truncates the result:

```rust
let out = mexl::eval("3 / 2", &env)?; // out is 1
```

To force float division, cast explicitly:

```rust
let out = mexl::eval("3 as float / 2", &env)?; // out is 1.5
```

If a binary expression contains a null value it will be coerced to the default value of the appropriate type:

```rust
let out = mexl::eval("null + 1", &env)?; // out is 1
```

## Functions

The following built-in functions are available:

| Function | Description |
|----------|-------------|
| len | the length of the string or array |
| lower | the lowercase representation of the string |
| upper | the uppercase representation of the string |
| trim | the whitespace trimmed string |

### Custom Functions

Custom functions can be specified for the `Environment` using `define_function`.

Generally a function should:
- **Guarantee a return type** (e.g., `len()` always returns an integer)
- **Handle null gracefully** by returning the default value of the return type
- **Raise an error for invalid non-null input** (user must cast if needed)

Example:

```rust
let program = mexl::compile("reverse(word) ew \"eh\"")?;
    
let mut env = Environment::default();
env.set("word", "hello".into());
env.define_function("reverse", |args| {
    // args length checking omitted for brevity
    match args[0] {
        Object::Null => Ok(Object::default_string()), // explictly handle null
        Object::String(ref s) => {
            let reversed: String = s.chars().rev().collect();
            Ok(reversed.into())
        }
        _ => Err(mexl::MexlError::RuntimeError(
            "Invalid argument type".into(),
        )),
    }
});

let result = mexl::run(program, &env)?;
assert!(result == true.into());
```

## Feature Flags

### `serde`
Enables serialization and deserialization for `Environment` and `Object` types using [serde](https://serde.rs/).

Usage:

Add to your Cargo.toml:

```toml
[dependencies]
mexl = { version = "*", features = ["serde"] }
```