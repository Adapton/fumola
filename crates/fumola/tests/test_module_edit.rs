//! (^ticket(1007)) A module defined again after an edit, as a program is edited and run again in one session: its
//! relative imports resolve against its own directory, as they did the first time, and the program sees the edit.

fn session() -> fumola::state::State {
    let mut s = fumola::state::State::empty();
    s.set_module(None, "a/lib.fumola".to_string(), "module { public func k() { 10 } }")
        .expect("the library");
    s.set_module(
        None,
        "a/b/m.fumola".to_string(),
        r#"import L "../lib"; module { public func f() { L.k() + 1 } }"#,
    )
    .expect("the module");
    s
}

#[test]
fn an_edited_module_keeps_its_relative_imports() {
    let mut s = session();
    assert_eq!(s.eval(r#"import M "a/b/m"; M.f()"#), fumola::eval::eval("11"));
    s.set_module(
        None,
        "a/b/m.fumola".to_string(),
        r#"import L "../lib"; module { public func f() { L.k() + 2 } }"#,
    )
    .expect("defined again after the edit, its import of ../lib found");
    assert_eq!(s.eval(r#"import M "a/b/m"; M.f()"#), fumola::eval::eval("12"));
}
