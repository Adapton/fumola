"""Standing Demand on ordinary Fumola roots."""
from pathlib import Path
import json, runpy, sys

v8 = runpy.run_path(str(Path(__file__).with_name('check-v8.py')))
evaluate = v8['evaluate']

def dynamic_scope():
    evaluate("""
        let e = A.editor();
        let g = e.group();
        let inner = e.group();
        let x = `input := 1;
        let t = `result := thunk { (@ x) + 1 };
        func helper() { e.observe(t) };
        func flush() { e.stabilize() };
        func outer() {
            let first = helper();
            let other = e.standing(inner, helper);
            other.release();
            first.release();
            helper()
        };
        let h = e.standing(g, outer);
        x := 2;
        A.resetStats();
        flush();
        assert (A.countVector()[2] == 0);
        e.standing(g, flush);
        assert (A.countVector()[2] == 1);
        assert (h.read() == ?3);
        h.release();
        assert (h.read() == null);
        assert ((force t) == 3)
    """)
    print('Dynamic editor scope passed', flush=True)

if __name__ == '__main__':
    dynamic_scope()
