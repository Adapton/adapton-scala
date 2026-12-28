"""Compile the pinned v8 counter probe and v9 command fixture into native tests."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile

consensus = Path(sys.argv[1]).resolve()
windows = (consensus / 'standard/counts-v8.txt').read_text().strip().splitlines()
scripts = json.loads((consensus / 'experiments/standing/observer.json').read_text())['scripts']
scripts = [dict(s, mode=mode) for s in scripts for mode in ('plain', 'capture', 'span')]
setup = """val e=Engine(true)
val g=new e.StandingGroup
val h=new e.StandingGroup
val branch=e.cell("branch",true)
val x=e.cell("left-input",2)
val y=e.cell("right-input",2)
val pick=e.thunk("pick-input",0)(e.get(if e.get(branch) then x else y))
val lhs=e.thunk("left-root",0)(e.force(pick)+1)
val rhs=e.thunk("right-root",0)(e.force(pick)*2)
val rows=Vector.newBuilder[Vector[Int]]"""
parity = """val e=Engine(logging)
val x=e.cell("x",0)
val p=e.thunk("parity",0)(e.get(x)%2)
val outer=e.thunk("outer",0)(e.force(p))"""
names = {'left-input': 'x', 'right-input': 'y', 'branch': 'branch',
         'left-root': 'lhs', 'right-root': 'rhs'}
put = 'e.put({x},{v})'
force = 'assert(e.force({r})=={v})'
check = 'assert(e.countsV8==List{row})'


def probe():
    yield parity
    for edits, answer, row in zip([[], [2], [], [], [3], [4, 3]],
                                   [0, None, 0, 0, 1, 1], windows, strict=True):
        for v in edits:
            yield put.format(x='x', v=v)
        if answer is not None:
            yield force.format(r='outer', v=answer)
        yield check.format(row='[' + ','.join(row.split()) + ']')
        yield 'e.resetStats()'


def replay(script, auto):
    yield setup
    for index, step in enumerate(script['steps']):
        op, *args = step['command']
        demands = step['demands']
        timed = op == 'stabilize' and script['mode'] == 'span'
        if timed:
            g = args[0]
            yield f'e.timed("{g}") {{'
        prefix = '    ' if timed else ''
        if op == 'put':
            key, v = args
            yield put.format(x=names[key], v=json.dumps(v))
        elif not auto or op == 'force':
            for root, v in demands:
                yield prefix + force.format(r=names[root], v=v)
        elif op == 'observe':
            g, h, root = args
            r = names[root]
            yield f'val {h}={g}.observe({r})'
        elif op == 'release':
            h, = args
            yield f'{h}.release()'
        elif op == 'value':
            h, = args
            if step['error'] == 'released':
                yield prefix + f'assert({h}.value().isEmpty)'
            else:
                v = demands[0][1]
                yield f'assert({h}.value().contains({v}))'
        elif op == 'stabilize':
            g, = args
            yield prefix + f'{g}.stabilize()'
        else:
            raise ValueError(step)
        if timed:
            yield '    ()'
            yield '}'
        if demands and script['mode'] == 'capture':
            r = names[demands[-1][0]]
            yield f'e.checkpoint({r})'
        yield f'rows += e.countsV8'


header = r"""import adapton.Engine
@main def runStanding(): Unit = {
"""
source = header + 'for (logging <- List(false,true)) {\n' + '\n'.join(probe()).replace('List[','List(').replace('])','))') + '\n}\n'
source += 'locally {\n' + parity.replace("Engine(logging)", "Engine(false,false)") + '\n' + force.format(r="outer",v=0) + '\n' + 'assert(e.countsV8 == Vector.fill(10)(0))' + '\n}\n'
for i, script in enumerate(scripts):
    for auto in (False, True):
        source += f'def run{i}{auto} = {{\n' + '\n'.join(replay(script, auto)) + '\n(rows.result(),e.history)\n}\n'
    source += f'assert(run{i}False == run{i}True)\n'
source += '}\n'
with tempfile.TemporaryDirectory(dir='.') as tmp:
    path = Path(tmp) / 'main.scala'
    path.write_text(source)
    subprocess.run(['scala-cli','run','src',path,'--server=false','--main-class','runStanding'], check=True)
