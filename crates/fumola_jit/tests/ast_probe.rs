#[test]
fn print_ast() {
    for src in ["let p = `chunk(3) := 7; @(p)", "force(`s(1)(2) := thunk { 1 + 2 })"] {
        let prog = fumola::check::parse(src).unwrap();
        println!("{}\n{:#?}", src, prog);
    }
}
