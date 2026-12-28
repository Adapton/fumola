# 0.0.312

- Implement Adapton v9 Standing Demand on ordinary roots. Register a root, stabilize live registrations in order and release observers independently.
- Bundle the module library in the interpreter package. Use `fumola-eval --stdlib eval` from outside a Fumola checkout.
- Restore `fumola_proc_macro::parse_static!` for the current parser and syntax tree. It retains one immutable tree per expansion per thread.
- Release `fumola_syntax`, `fumola_parser`, `fumola_semantics`, `fumola` and `fumola_proc_macro` together.
