"""Exercise native Fumola expressions with the v8 Core plans and fingerprints."""
from pathlib import Path
import json, os, runpy, subprocess, sys, tempfile

root = Path(__file__).resolve().parents[1]
legacy = runpy.run_path(str(root / 'tools/check-v6.py'))
symbol = legacy['symbol']
exe = root / os.getenv('FUMOLA_EVAL','target/release/fumola-eval')


def evaluate(source, perf='0', counts='0', imports=''):
    with tempfile.NamedTemporaryFile(mode='w', dir=root, suffix='.fumola') as f:
        f.write(imports + 'import A "fumola/system/adapton";\nmodule { public func run() { A.reset();\n'+source+'\n} }')
        f.flush()
        path = Path(f.name)
        cmd = [exe,'eval',f'import V "{path.stem}"; V.run()', '-i',*legacy['FILES'],path.name]
        proc = subprocess.run(cmd, cwd=root, text=True, stdout=subprocess.PIPE,
                              env=dict(os.environ,FUMOLA_PERF=perf,FUMOLA_COUNTS=counts,FUMOLA_ADAPTON_HISTORY='1'))
        if proc.returncode:
            raise RuntimeError(proc.stdout[-900:])
        return proc.stdout


def parity(standard):
    sample = 'prim "print" ("C " # debug_show (A.countVector())); A.resetStats();'
    windows = ['let x = `input := 0; let t = `parity := thunk { (@ x) % 2 }; let u = `outer := thunk {force t}; assert ((force u) == 0);',
               'x := 2;', 'assert ((force u) == 0);', 'assert ((force u) == 0);',
               'x := 3; assert ((force u) == 1);','x := 4; x := 3; assert ((force u) == 1);']
    want = [list(map(int,s.split())) for s in (standard/'counts-v8.txt').read_text().splitlines()]
    for perf,counts in [('0','0'),('1','1'),('1','0')]:
        code = '\n'.join(w+sample for w in windows)
        if perf == '1':
            code += 'assert (A.checkpoint(u) == null); assert (A.peekHistory().events.size() == 0);'
        rows = [json.loads(s[2:]) for s in evaluate(code,perf,counts).splitlines() if s.startswith('C ')]
        expected = [[0]*10]*6 if (perf,counts)==('1','0') else want
        assert rows == expected, (perf, counts, rows)
    print('Fumola passed the six counter windows in all three modes',flush=True)


def task(op,*args):
    def force(i):
        return f'force (A.pointer({symbol(args[i])}))'
    if op == 'leaf':
        return f'@ (A.pointer({symbol(args[0])}))'
    if op == 'end':
        return '['+args[0]+']'
    if op == 'first':
        return '[(@ (A.pointer(`published)))[0]]'
    if op == 'wrap':
        return force(0)
    if op == 'publish':
        return f'let v = {force(0)}; let _ = `published := v; v'
    if op == 'observe':
        return f'let v = {force(0)}; let _ = {force(1)}; v'
    if op == 'range':
        return f'''let xs = {force(0)}; var out = [];
          for (x in xs.vals()) {{ if (x >= {args[1]} and x < {args[2]}) {{ out := prim "arrayPushBack" (out,x) }} }};
          out'''
    if op == 'gate':
        return 'if ((@ (A.pointer(`present)))[0] == 1) { '+task('join',*args[1:])+' } else { ['+args[0]+'] }'
    setup = f'let xs = {force(0)}; let ys = {force(1)};'
    if op == 'join':
        return setup+'''var out = xs;
          for (y in ys.vals()) { out := prim "arrayPushBack" (out,y) }; out'''
    assert op == 'merge'
    return setup+'''var out = []; var i = 0; var j = 0;
        while (i < xs.size() or j < ys.size()) {
          if (j == ys.size() or (i < xs.size() and xs[i] <= ys[j])) {
            out := prim "arrayPushBack" (out,xs[i]); i += 1
          } else { out := prim "arrayPushBack" (out,ys[j]); j += 1 }
        }; out'''


def driver(plan,output,enabled):
    steps = ["var checkpoints = [];"]
    for line in Path(plan).read_text().splitlines():
        kind,name,*args = line.split()
        if kind == 'cell':
            steps.append(f'let _ = {symbol(name)} := [{",".join(args)}];')
        elif kind == 'task':
            steps.append(f'let _ = {symbol(name)} := thunk {{ {task(*args)} }};')
        else:
            assert kind == 'demand'
            steps.append(f'let ptr = A.pointer({symbol(name)}); let answer = force ptr;')
            if enabled == 'on':
                steps.append('checkpoints := prim "arrayPushBack" (checkpoints, (A.checkpoint(ptr)).0);')
            steps.append('prim "print" ("OUT " # debug_show answer); prim "print" ("COUNTS " # debug_show (A.countVector()));')
    steps.append('prim "print" ("HISTORY " # A.IntoJSON.fromHistory(A.peekHistory(), checkpoints))')
    raw = evaluate('\n'.join(steps)).replace('_dash_', '-').replace('"@now"', '"Now"').replace('"@here"', '"Here"')
    rows,hist = raw.split('HISTORY ',1)
    h = json.JSONDecoder().raw_decode(hist.strip())[0]
    # Native histories use tagged edge IDs and sometimes singleton meta-times.
    import compare
    for coll in ('events','nodes','edges'):
        for item in h[coll]:
            item['metaTime'] = compare.mt(item['metaTime'])
            if 'edgeId' in item:
                item['edgeId'] = str(compare.num(item['edgeId']))
            if 'trace' in item.get('node',{}):
                item['node']['trace'] = [str(compare.num(e)) for e in item['node']['trace']]
    Path(output).write_text(json.dumps(h))
    for s in rows.splitlines():
        if s.startswith(('OUT ','COUNTS ')):
            print(s)


if __name__ == '__main__':
    if not __debug__:
        raise RuntimeError('enable assertions')
    consensus = Path(sys.argv[1]).resolve()
    sys.path.insert(0,str(consensus/'tools'))
    if len(sys.argv)>2:
        driver(*sys.argv[2:])
    else:
        import check_settled as c
        parity(c.STANDARD)
        want = json.loads((c.STANDARD/'checkpoints-v8.json').read_text())
        with tempfile.TemporaryDirectory() as tmp:
            for key,fn in [('QuickHull',c.quick_hull),('mergeSort',c.merge_sort),('control',c.long_value)]:
                cmd = [sys.executable,Path(__file__).resolve(),consensus]
                got = c.run(key,fn,{'fumola':(cmd,root)},Path(tmp))
                assert got == want[key], (key,[k for k in got if got[k]!=want[key]])
                print(key, 'matches Core fingerprints',flush=True)
