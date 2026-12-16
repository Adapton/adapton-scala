# adapton-scala
Demand-driven incremental computation in Scala 3.

```scala
import adapton.Engine
val g = Engine()
val x = g.cell("input", 2)
val odd = g.thunk("odd", x)(g.get(x) % 2 == 1)
assert(!g.force(odd))
g.put(x, 3)
assert(g.force(odd))
```

Use one synchronous graph per computation. Cell and Thunk types are path
dependent on the engine. Keep the type of each name fixed, including type
arguments erased on the JVM. Use immutable values with meaningful equality.
The engine compares boxed values with Java Objects.equals, distinguishing
Int and Long. Composite keys must implement equality for all distinctions
observed by their bodies.
Equal keys under the same thunk name must imply interchangeable bodies.
Include changing captures in the key. Use getAt for projected reads and
reserve peek for observers outside the graph. Discard a graph after a failed
evaluation. History mode retains records for the lifetime of the graph.

## Consensus v4

Use Scala CLI with Java 21, Python 3 and a sibling checkout of
[adapton-consensus](https://github.com/Adapton/adapton-consensus) at tag v4.

```sh
scala-cli --power package src tests --assembly -o driver --server=false
./driver
python3 tests/check.py ./driver ../consensus
```

The driver runs the small type checker and both edit paths with and without
sorting. It receives the input specification alone. Python calls the upstream
checker on the outputs and JSON history. Algorithms adapted from
[adapton-py](https://github.com/Adapton/adapton-py) under Apache-2.0.
