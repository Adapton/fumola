# fumola_proc_macro

Compile-time parsing of Fumola expressions in Rust. This crate is part of [Fumola](https://github.com/Adapton/fumola/tree/v0.0.312).
Use nightly Rust. The [language guide](https://fumola.org/) and
[Adapton v9](https://github.com/Adapton/adapton-consensus/blob/v9/standard/release-v9.md)
describe the language and its incremental semantics.

Use matching versions of `fumola` and `fumola_proc_macro` in your project.

```rust
use fumola_proc_macro::parse_static;
let program: &'static fumola::ast::Prog = parse_static!("1 + 2");
```

Each call site retains one tree per thread that uses it. This preserves the
static reference lifetime without sharing reference-counted syntax across threads.
