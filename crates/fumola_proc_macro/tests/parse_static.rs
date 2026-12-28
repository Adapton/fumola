use fumola_proc_macro::parse_static;

fn program() -> &'static fumola::ast::Prog {
    parse_static!("let x = 20; x + 22")
}

#[test]
fn matches_runtime_parser() {
    assert_eq!(program(), &fumola::check::parse("let x = 20; x + 22").unwrap());
    assert!(std::ptr::eq(program(), program()));
    std::thread::spawn(|| assert_eq!(program(), &fumola::check::parse("let x = 20; x + 22").unwrap()))
        .join().unwrap();
}
