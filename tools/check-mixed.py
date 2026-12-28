"""Replay the two v9 checker programs with and without Standing."""
import json
from pathlib import Path
import runpy
import sys

if not __debug__:
    raise RuntimeError("assertions required")
here = Path(__file__).resolve().parent
root = Path(sys.argv[1]).resolve()
sys.path.insert(0, str(root / "tools"))
import typecheck_ref

# Keep the schedules in sync with experiments/standing/mixed.py.
standard=next(e for e in json.loads((root/'experiments.json').read_text()) if e['name']=='typecheck')
assert standard['edits']==[[0,'same'],[0,'new'],[0,'orig'],[4,'new'],[4,'orig'],[7,'same'],[7,'new']]
large=dict(shape='large',n=16,k=2,edits=standard['edits']+[[15,'new'],[0,'new'],[15,'orig'],[0,'orig'],[7,'orig']])
policies=['closed','occasional','always','early','pause']

def schedule(ex,policy,verify):
    rows=[]
    active=True
    for i in range(len(ex['edits'])+1):
        def emit(cmd):
            rows.append((i,cmd))
        if i==0:
            emit('observe')
        else:
            if policy=='pause' and i==3:
                emit('release')
                active=False
            j,k=ex['edits'][i-1]
            emit(f'edit {j} {k}')
            if policy=='early' and i in (2,5,7,10):
                emit('panel')
            emit('batch')
            if policy=='pause' and i==6:
                emit('observe')
                active=True
        if active and verify:
            emit('inspect')
        if policy=='always' or (policy in ('occasional','pause') and i in (0,2,5,7,10)) or (policy=='early' and i==0):
            emit('panel')
    return rows


def plans():
    for ex in (standard, large):
        answers = typecheck_ref.expected(ex)
        for policy in policies:
            for verify in (False, True):
                commands = schedule(ex, policy, verify)
                expected = [answers[i] for i, cmd in commands if cmd in ('panel', 'inspect')]
                yield ex, policy, [cmd for _, cmd in commands], expected

driver = runpy.run_path(str(here / 'check-v9.py'))
imports = """import T "fumola/examples/typecheck/typecheck";
import L "fumola/collections/loop";
"""


def run(ex, commands, auto):
    big = json.dumps(ex['shape'] == 'large')
    lines = [f"""let defs = T.program({big}, {ex['n']});
let initial = T.prepare({ex['k']}, defs);
let root = (initial.root).0;
let panel = `problems := thunk {{ let _ = force root; T.diagnostics(initial, defs) }};
var lp = initial;
var group = A.Standing.group();
var handle = 0;
var checkpoints = [];"""]
    live = False
    captures = 0
    for cmd in commands:
        target = None
        if cmd == 'observe':
            live = True
            target = 'root'
            lines.append('let pair = A.Standing.observe(group, root); group := pair.0; handle := pair.1;'
                         if auto else 'let _ = force root;')
        elif cmd == 'release':
            live = False
            if auto:
                lines.append('group := A.Standing.release(group, handle);')
        elif cmd == 'batch':
            if live:
                target = 'root'
            if auto:
                lines.append('A.Standing.stabilize(group);')
            elif live:
                lines.append('let _ = force root;')
        elif cmd == 'panel':
            target = 'panel'
            lines.append('prim "print" ("OUT " # debug_show (force panel));')
        elif cmd == 'inspect':
            lines.append('prim "print" ("OUT " # debug_show (T.diagnostics(initial, defs)));')
        else:
            _, i, kind = cmd.split()
            j = 2 * int(i)
            lines.append(f'lp := L.replace(lp, {j}, (defs[{j}].0, T.editExp({i}, "{kind}")));')
        if target:
            captures += 1
            lines.append(f'checkpoints := prim "arrayPushBack" (checkpoints, (A.checkpoint({target})).0);')
        lines.append('prim "print" ("C " # debug_show (A.countVector()));')
    lines.append('prim "print" ("H " # A.IntoJSON.fromHistory(A.peekHistory(), checkpoints))')
    raw = driver['evaluate']('\n'.join(lines), imports=imports)
    rows, data = raw.split('H ', 1)
    counts = [s for s in rows.splitlines() if s.startswith('C ')]
    assert len(counts) == len(commands)
    answers = [json.loads(s[4:]) for s in rows.splitlines() if s.startswith('OUT ')]
    h = driver['normalized'](json.JSONDecoder().raw_decode(data.strip())[0])
    assert len(h["checkpoints"]) == captures
    return dict(h, counts=counts, answers=answers)


for ex, policy, commands, expected in plans():
    trace = run(ex, commands, True)
    assert trace['answers'] == expected, policy
    driver['agree'](trace, run(ex, commands, False))
    print(ex['shape'], policy, len(commands), flush=True)
