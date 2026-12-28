"""Compare Fumola Standing to ordinary force expansion of the v9 fixture."""
import json
import tempfile
import runpy
import sys
from pathlib import Path

evaluate = runpy.run_path(str(Path(__file__).with_name('check-v8.py')))['evaluate']
plan = json.loads((Path(sys.argv[1]) / 'experiments/standing/observer.json').read_text())
roots = {'left-root': 'lroot', 'right-root': 'rroot'}
inputs = {'branch': 'branch', 'left-input': 'x', 'right-input': 'y'}


sys.path.insert(0, str(Path(sys.argv[1]).resolve() / 'tools'))
import compare


def normalized(h):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / 'history.json'
        path.write_text(json.dumps(h))
        result = compare.normalized(path)
    result['status'] = [e['edge'].get('status') for e in h['edges']]
    # Comparison sites form a multiset. Rust's table iteration order varies
    # between runs. Preserve checkpoint order, all fields and multiplicities.
    result['checkpoints'] = [
        dict(cp, comparisons=sorted(cp['comparisons'], key=lambda site: json.dumps(site, sort_keys=True)))
        for cp in h.get('checkpoints', [])
    ]
    return result


def agree(a, b):
    for key, xs in a.items():
        ys = b[key]
        if xs != ys:
            i = next((j for j,(x,y) in enumerate(zip(xs,ys)) if x != y),min(len(xs),len(ys)))
            raise AssertionError((key,i,str(xs[i:i+1])[:600],str(ys[i:i+1])[:600]))


def replay(script, automatic, mode):
    lines = ['''let branch = `branch := true;
let x = `left_dash_input := 2;
let y = `right_dash_input := 2;
let pick = `pick_dash_input := thunk { if (@ branch) { @ x } else { @ y } };
let lroot = `left_dash_root := thunk { (force pick) + 1 };
let rroot = `right_dash_root := thunk { (force pick) * 2 };
var g = A.Standing.group();
var h = A.Standing.group();
var checkpoints = [];''']
    owners = {}
    for step in script['steps']:
        op, *args = step['command']
        demands = step['demands']
        if op == 'put':
            cmd = f'{inputs[args[0]]} := {json.dumps(args[1])};'
        elif not automatic or op == 'force':
            cmd = ' '.join(f'assert ((force {roots[r]}) == {v});' for r, v in demands)
        elif op == 'observe':
            group, name, root = args
            owners[name] = group
            cmd = f'let (next_{name}, id_{name}) = A.Standing.observe({group}, {roots[root]}); {group} := next_{name};'
        elif op == 'stabilize':
            cmd = f'A.Standing.stabilize({args[0]});'
        else:
            name, = args
            group = owners[name]
            if op == 'release':
                cmd = f'{group} := A.Standing.release({group}, id_{name});'
            else:
                assert op == 'value'
                expected = 'null' if step['error'] else '?' + str(demands[0][1])
                cmd = f'assert (A.Standing.value({group}, id_{name}) == {expected});'
        if op == 'stabilize' and mode == 'span':
            cmd = f'A.timed("{args[0]}", func() {{ {cmd} () }});'
        lines.append(cmd)
        if mode == 'capture' and demands:
            root = roots[demands[-1][0]]
            lines.append(f'checkpoints := prim "arrayPushBack" (checkpoints, (A.checkpoint({root})).0);')
        lines.append('prim "print" ("C " # debug_show (A.countVector()));')
    lines.append('prim "print" ("H " # A.IntoJSON.fromHistory(A.peekHistory(), checkpoints))')
    raw = evaluate('\n'.join(lines))
    counts, hist = raw.split('H ', 1)
    result = json.JSONDecoder().raw_decode(hist.strip())[0]
    rows = [s for s in counts.splitlines() if s.startswith('C ')]
    assert len(rows) == len(script['steps'])
    want = sum(bool(step['demands']) for step in script['steps']) if mode == 'capture' else 0
    assert len(result.get('checkpoints', [])) == want
    return rows, normalized(result)


if __name__ == '__main__':
    if not __debug__:
        raise RuntimeError('assertions required')
    for script in plan['scripts']:
        for capture in ['capture','plain','span']:
            expected = replay(script, False, capture)
            actual = replay(script, True, capture)
            assert actual[0] == expected[0], 'counter mismatch'
            agree(actual[1], expected[1])
            print('v9 replay matched', len(actual[0]), 'commands, mode', capture, flush=True)

    failure = """
    let flag = `flag := true;
    let bad = `bad := thunk {
      if ((@ flag) == false) { assert false };
      1
    };
    let later = `later := thunk {
      if ((@ flag) == false) { let _ = force flag };
      2
    };
    let g = A.Standing.group();
    """
    observe = 'let (active, h) = A.Standing.observe(g, bad); '
    for case in ['flag := false; ' + observe,
                 observe + 'flag := false; let _ = A.Standing.value(active, h);',
                 observe + 'let (both, _) = A.Standing.observe(active, later); flag := false; A.Standing.stabilize(both);']:
        try:
            evaluate(failure + case + ' ()')
        except RuntimeError as e:
            # The evaluator discards buffered print output on interruption.
            # Only bad asserts. Running later first would force a cell.
            assert str(e).strip() == 'Error: Interruption(AssertionFailure)', e
        else:
            raise AssertionError('root failure was lost')
        evaluate(failure + observe + 'assert (A.Standing.value(active, h) == ?1)')
    print('v9 ordered failures and fresh sessions passed')
