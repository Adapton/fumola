// Performance mode is process-wide. Keep history tests in their normal mode.
use fumola_semantics::vm_types::{Core, Limits};

#[test]
fn caller_roots_are_separate_from_readers() {
    if std::env::var("FUMOLA_PERF").as_deref() != Ok("1") {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "caller_roots_are_separate_from_readers"])
            .env("FUMOLA_PERF", "1")
            .status()
            .unwrap();
        assert!(status.success());
        return;
    }
    let program = r#"
        let x = 1 := 0;
        let y = 2 := 9;
        let t = 3 := thunk { if ((@ x) == 0) @ y else 1 };
        let root = 4 := thunk { force t };
        assert ((force root) == 9);
        var i = 0;
        while (i < 100) {
            let _ = x := 1;
            assert ((force root) == 1);
            assert ((@ y) == 9);
            let _ = x := 0;
            assert ((force root) == 9);
            i += 1
        };
        ()
    "#;
    let mut core = Core::new(fumola::check::parse(program).unwrap());
    core.run(&Limits::none()).unwrap();
    let sizes = core.agent.adapton_state.component_sizes(false);
    let count = |key: &str| sizes.iter().find(|r| r.0 == key).unwrap().1;
    assert_eq!(count("dcg.roots"), 4);
    assert_eq!(count("dcg.edges"), 3);
    assert_eq!(count("dcg.readersEdges"), 3);
    assert_eq!(count("dcg.thunkTraceEdges"), 3);
    assert_eq!(count("dcg.trace"), 0);
    assert_eq!(count("dcg.history.events"), 0);
}
