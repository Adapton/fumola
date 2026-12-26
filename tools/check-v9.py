"""Standing Demand on ordinary Fumola roots."""
from pathlib import Path
import json, runpy, subprocess, sys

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


SETUP = """
let e = A.editor();
let g = e.group();
let h = e.group();
func flush() { e.stabilize() };
let branch = `branch := true;
let x = `left_dash_input := 2;
let y = `right_dash_input := 2;
let pick = `pick_dash_input := thunk { if (@ branch) { @ x } else { @ y } };
let left = `left_dash_root := thunk { (force pick) + 1 };
let right = `right_dash_root := thunk { (force pick) * 2 };
func observeLeft() { e.observe(left) };
func observeRight() { e.observe(right) };
var checkpoints = [];
"""
names = {'left-root':'left', 'right-root':'right', 'branch':'branch',
         'left-input':'x', 'right-input':'y'}


def program(steps, mode):
    lines = [SETUP]
    for step in steps:
        op, *args = step['command']
        a = args[0]
        if op == 'observe':
            helper = 'observe' + names[args[2]].title()
            lines.append(f'let obs{args[1]} = e.standing({a}, {helper});')
        elif op == 'put':
            lines.append(f'{names[a]} := {str(args[1]).lower()};')
        elif op == 'release':
            lines.append(f'obs{a}.release();')
        elif op == 'stabilize':
            if mode == 'spans':
                lines.append(f'A.timeBegin("{a}");')
            lines.append(f'e.standing({a}, flush);')
            if mode == 'spans':
                lines.append(f'let _ = A.timeEnd("{a}");')
        elif op == 'force':
            lines.append(f'assert ((force {names[a]}) == {step["demands"][0][1]});')
        elif op == 'value':
            answer = 'null' if step['error'] == 'released' else '?' + str(step['demands'][0][1])
            lines.append(f'assert (obs{a}.read() == {answer});')
        else:
            raise ValueError(op)
        if mode == 'checkpoint' and step['demands']:
            root = names[step['demands'][-1][0]]
            lines.append(f'checkpoints := prim "arrayPushBack" (checkpoints, (A.checkpoint({root})).0);')
        lines.append('prim "print" ("COUNTS " # debug_show (A.countVector()));')
    if mode != 'counts':
        lines.append('prim "print" ("HISTORY " # A.IntoJSON.fromHistory(A.peekHistory(), checkpoints))')
    return '\n'.join(lines)


def run(steps, mode):
    perf = '1' if mode == 'counts' else '0'
    raw = evaluate(program(steps, mode), perf, perf)
    rows, _, hist = raw.partition('HISTORY ')
    totals = [json.loads(s[7:]) for s in rows.splitlines() if s.startswith('COUNTS ')]
    assert len(totals) == len(steps), rows[-300:]
    if mode == 'counts':
        return totals, None
    h = json.JSONDecoder().raw_decode(hist.strip().replace('_dash_', '-'))[0]
    return totals, h


def canonical(h):
    import compare as c
    def node(n):
        return None if n is None else c.node_id(n)
    def checkpoint(p):
        rows = [(node(r['before']), node(r['after']), r['kind'], r['relation'])
                for r in p['comparisons']]
        return (p['eventCount'], p['previousEventCount'], node(p['root']), sorted(rows, key=str))
    return dict(events=list(map(c.event, h['events'])), nodes=list(map(c.node, h['nodes'])),
                edges=[c.edge(e, True) for e in h['edges']],
                checkpoints=list(map(checkpoint, h.get('checkpoints', []))))


def control(exe, steps, mode):
    commands = []
    for step in steps:
        commands.append(' '.join(map(str, step['command'])).lower())
        if mode == 'checkpoint' and step['demands']:
            commands.append('checkpoint ' + step['demands'][-1][0])
    args = [exe, '--native'] + (['--spans'] if mode == 'spans' else [])
    raw = subprocess.check_output(args, input='\n'.join(commands)+'\n', text=True)
    reads, totals, history = raw.split('\n', 2)
    expected = [s['error'] or str(s['demands'][0][1]) for s in steps
                if s['command'][0] in ('value','force')]
    assert reads.split() == expected
    return list(map(int, totals.split())), json.loads(history)


def replay(consensus, exe):
    sys.path.insert(0, str(consensus/'tools'))
    fixture = json.loads((consensus/'experiments/standing/observer.json').read_text())
    for order, script in enumerate(fixture['scripts']):
        steps = script['steps']
        assert len(steps) == 36
        totals = []
        for i in range(1, len(steps)+1):
            prefix = steps[:i]
            want, reference = control(exe, prefix, 'plain')
            totals.append(want)
            got, history = run(prefix, 'plain')
            assert got == totals, (order, i, got[-1], want)
            agree(order, i, history, reference)
        print(order, '36 prefixes agree with Core', flush=True)
        for mode in ['counts', 'checkpoint', 'spans']:
            got, history = run(steps, mode)
            assert got == totals, (order, mode, got[-1], totals[-1])
            if mode != 'counts':
                _, reference = control(exe, steps, mode)
                agree(order, mode, history, reference)
            print(order, mode, 'passed', flush=True)


def agree(order, label, actual, reference):
    from itertools import zip_longest
    got, want = canonical(actual), canonical(reference)
    for key in want:
        for i, (x,y) in enumerate(zip_longest(got[key], want[key])):
            assert x == y, (order, label, key, i, x, y)


def failures():
    # Distinct errors make delivery past the first failing root observable.
    traps = """
    let a = `trapA := thunk { if (@ branch) { 1 } else { force x } };
    let b = `trapB := thunk { if (@ branch) { 1 } else { assert false; 0 } };
    """
    bad = 'AdaptonError(TypeMismatch'
    checkpoint = 'AdaptonError(Internal'
    cases = [
        ('branch := false; let _ = g.observe(a);', bad),
        ('let handle = g.observe(a); branch := false; let _ = handle.read();', bad),
        ('let _ = A.checkpoint(left);', checkpoint),
        ('let _ = force left; let _ = A.checkpoint(right);', checkpoint),
        ('let _ = force left; let _ = A.checkpoint(left); let _ = A.checkpoint(left);', checkpoint),
    ]
    for first, second, error in [('a','b',bad), ('b','a','AssertionFailure')]:
        cases.append((f'let _ = g.observe(left); let _ = g.observe({first}); '
                      f'let _ = g.observe({second}); branch := false; g.stabilize();', error))
    for source, error in cases:
        try:
            evaluate(SETUP + traps + source + '()')
        except RuntimeError as exc:
            assert error in str(exc), (source, exc)
        else:
            raise AssertionError(source)
        # A failed session is terminal. Start a fresh interpreter each time.
        evaluate(SETUP + 'let handle = g.observe(left); assert (handle.read() == ?3)')
    print('Seven failures and clean restarts passed', flush=True)


if __name__ == '__main__':
    if not __debug__:
        raise RuntimeError('enable assertions')
    dynamic_scope()
    failures()
    replay(Path(sys.argv[1]).resolve(), Path(sys.argv[2]).resolve())
