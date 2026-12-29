# adapton-scala

[Run the type checker and explore the experiment drivers](EXAMPLES.md)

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

## Install from source

Version 0.2.0 implements [Adapton standard v9](https://github.com/Adapton/adapton-consensus/blob/v9/standard/release-v9.md), including Standing Demand.

Use the source with Scala CLI. The source directives select Scala
and the ujson dependency.

```sh
git clone --depth 1 --branch v0.2.0 https://github.com/Adapton/adapton-scala.git adapton-scala
scala-cli run adapton-scala/src Main.scala
```

## Crossover plots

For 32,768 values and 16 edits, the DCG ran 2.73× as fast as repeated sorting for **full output**
(33.39 vs 91.13 ms). Requesting just the first 256 took 5.31 ms.

Each point includes the initial demand and all subsequent edits and demands.
The dashed orange line sorts the whole input from scratch each time.
Solid blue lines use the demanded computation graph (DCG). Lines connect
measured medians. The vertical scale varies by panel.

| 4,096 values | 8,192 values |
|---|---|
| ![4,096 values](bench/4096.svg) | ![8,192 values](bench/8192.svg) |
| **16,384 values** | **32,768 values** |
| ![16,384 values](bench/16384.svg) | ![32,768 values](bench/32768.svg) |

The first three result columns give the earliest **measured edit count**
at which the median DCG time beats a full sort and stays ahead at every
later sample. Zero includes the initial build. A dash means no sustained
crossover through edit 16. The last four columns are total milliseconds at edit 16.

| Values | First 256 | First 10% | All | Sort ms | 256 ms | 10% ms | All ms |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 4,096 | 1 | 2 | 16 | 15.04 | 3.75 | 5.82 | 13.10 |
| 8,192 | 0 | 1 | 1 | 21.80 | 2.93 | 3.98 | 9.40 |
| 16,384 | 0 | 1 | 1 | 41.44 | 2.66 | 5.60 | 16.35 |
| 32,768 | 0 | 1 | 2 | 91.13 | 5.31 | 12.85 | 33.39 |

This [benchmark](bench/) uses a balanced merge tree with 256-value leaves.
It follows the [Rust crossover plots](https://github.com/Adapton/adapton-rs#crossover-plots)
in presentation. The fixed blocks and point replacements differ from report 94
and the shared consensus experiments. Prefix comparisons combine reduced demand
and reuse. Only the full-output comparison asks both strategies for the same result.

<details>
<summary>Method, raw timings and reproduction</summary>

Each leaf sorts its block. Each internal thunk merges up to the requested
prefix length. Each edit replaces one block with a copy whose first value is
a new minimum. This changes every requested prefix. The baseline uses
Vector.sorted. Both start with prepared blocks and edits.
Timing includes applying edits and retaining each output, excludes input
generation and verification, and uses history off. Every prefix was checked
element for element against the corresponding fresh sort after timing.

For each size, [the runner](bench/run.py) discards one warm-up round and measures
five seeds (11–15), rotating strategy order and shuffling checkpoints.
Each checkpoint starts a fresh graph. Input values follow the Park–Miller
recurrence (multiplier 48271). Edit i, starting at zero, writes −i−1 to
block (11 + 37i) modulo the block count. The 10% demand rounds down.
[Raw nanoseconds](bench/samples.csv) include runtime and GC noise.
Local measurements used scalac and java with the same dependencies as the Scala CLI build.

Measured on a shared Linux Xeon Platinum 8573C host with Scala 3.3.6 and OpenJDK 21.
Use these results for comparisons within this port. Near ties can change
across runs. From the repository root, with Python 3.12 available, run

```sh
scala-cli --power package src bench --assembly -o /tmp/scala-perf --server=false
python3 bench/run.py /tmp/scala-perf
python3 bench/plot.py
```

The plot script regenerates the SVGs and prints the replacement table rows.
</details>

## Consensus

CI uses [`consensus-ref`](consensus-ref) to select the [adapton-consensus](https://github.com/Adapton/adapton-consensus) checkout.
Run the shared experiments with that checkout to reproduce the check. The checker compares
outputs with fresh computations and normalized DCG histories with the standard.
Timing and crossover points are measured separately.

This port is a **Secondary** member. Once the Core implementations agree on a change,
Secondary ports can advance independently by updating their reference and rerunning the checks.
See the [adoption process](https://github.com/Adapton/adapton-consensus/blob/main/WORKFLOW.md) and [member status](https://github.com/Adapton/adapton-consensus/blob/main/members.json).

Use Scala CLI with Java 21, Python 3 and a sibling checkout of
[adapton-consensus](https://github.com/Adapton/adapton-consensus) at the revision in `consensus-ref`.

```sh
scala-cli --power package src tests --assembly -o driver --server=false
./driver
python3 tests/check.py ./driver ../consensus
```

The driver runs the small type checker and both edit paths with and without
sorting. It receives the input specification alone. Python calls the upstream
checker on the outputs and JSON history. Algorithms adapted from
[adapton-py](https://github.com/Adapton/adapton-py) under Apache-2.0.


## Standing Demand (v9)

Use `new engine.StandingGroup`, `observe`, `value`, `stabilize` and `release`. Read `countsV8` and call `checkpoint(root)` after demand. Observe forces a root before registering it. Stabilization forces live registrations in order, including duplicates. Release affects just one registration. Discard a failed session. Keep published values immutable for settled comparisons.

Run `python3 tests/standing.py ../consensus` after the normal build with the consensus checkout at v9. The driver checks the six v8 count windows and both v9 observer scripts against ordinary demands.

For timing without counters, use `counting = false` with history disabled. Run `python3 tests/v8.py ../consensus` for the settled fixtures and `python3 tests/mixed.py ../consensus` for ordered failures and the shared Problems panel. The mixed checker uses a flat context with one input cell per definition. It checks both programs against fresh answers, and compares histories and counts with ordinary demand on the same graph.
