"""Compare Fumola Standing to ordinary force expansion of the v9 fixture."""
import json
import runpy
import sys
from pathlib import Path

evaluate = runpy.run_path(str(Path(__file__).with_name('check-v8.py')))['evaluate']
plan = json.loads((Path(sys.argv[1]) / 'experiments/standing/observer.json').read_text())
roots = {'left-root': 'lroot', 'right-root': 'rroot'}
inputs = {'branch': 'branch', 'left-input': 'x', 'right-input': 'y'}


def replay(script, automatic, capture):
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
        if op == 'stabilize' and not capture:
            cmd = f'A.timed("{args[0]}", func() {{ {cmd} () }});'
        lines.append(cmd)
        if capture and demands:
            root = roots[demands[-1][0]]
            lines.append(f'checkpoints := prim "arrayPushBack" (checkpoints, (A.checkpoint({root})).0);')
        lines.append('prim "print" ("C " # debug_show (A.countVector()));')
    lines.append('prim "print" ("H " # A.IntoJSON.fromHistory(A.peekHistory(), checkpoints))')
    raw = evaluate('\n'.join(lines))
    counts, hist = raw.split('H ', 1)
    result = json.JSONDecoder().raw_decode(hist.strip())[0]
    rows = [s for s in counts.splitlines() if s.startswith('C ')]
    assert len(rows) == len(script['steps'])
    return rows, result


if not __debug__:
    raise RuntimeError('assertions required')
for script in plan['scripts']:
    for capture in [True, False]:
        expected = replay(script, False, capture)
        actual = replay(script, True, capture)
        assert actual[0] == expected[0], 'counter mismatch'
        assert actual[1] == expected[1], 'history mismatch'
        print('v9 replay matched', len(actual[0]), 'commands, capture', capture)
