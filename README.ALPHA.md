# Criterium 0.5.x

The goal is to make criterium more data driven, and usable in more
contexts.

## Status

Early alpha.  Breaking changes will be made.

## Quick Start

### Installation

Add criterium as an alias in your `deps.edn`:

```clojure
{:aliases
 {:bench {:extra-deps {org.hugoduncan/criterium {:mvn/version "0.5.245-ALPHA"}}
          ;; JDK 17+ options for optimal dead-code elimination
          :jvm-opts ["-XX:+UnlockExperimentalVMOptions"
                     "-XX:CompileCommand=blackhole,criterium.blackhole.Blackhole::consume"]}}}
```

For benchmarks with generated arguments, also add the arg-gen library:

```clojure
{:aliases
 {:bench {:extra-deps {org.hugoduncan/criterium {:mvn/version "0.5.245-ALPHA"}
                       org.hugoduncan/criterium.arg-gen {:mvn/version "0.5.245-ALPHA"}}
          :jvm-opts ["-XX:+UnlockExperimentalVMOptions"
                     "-XX:CompileCommand=blackhole,criterium.blackhole.Blackhole::consume"]}}}
```

To time an expression use `criterium.bench/bench`.

```clojure
(require '[criterium.bench :as bench])
(bench/bench (criterium.jvm/wait 10000)) ; 10us busy wait
```

If you are using portal, try:

```clojure
(require 'criterium.viewer.portal)
(require '[criterium.bench :as bench])
(bench/bench (criterium.jvm/wait 10000)
  :viewer :portal
  :bench-plan criterium.bench-plans/histogram)
```

## New features

- improved accuracy on very fast functions.
- charting via portal
- thread memory allocation collection
- agent to allow capture of all allocations during the execution of an
  expression.

### Using the Native Agent

The native agent provides detailed allocation tracking. Due to JVMTI limitations, it must be loaded at JVM startup:

```bash
# Get the agent path
clojure -Sdeps '{:deps {org.hugoduncan/criterium {:mvn/version "0.5.245-ALPHA"}}}' \
  -e '(require '"'"'[criterium.agent :as agent]) (println (first (agent/jvm-opts)))'

# Restart with the agent (use the path from above)
clojure -J-agentpath:/tmp/criterium-agent-macos-x64-abc123.dylib -M:dev
```

In your REPL:

```clojure
(require '[criterium.agent :as agent])

;; Verify agent is loaded
(agent/loaded?)
;; => true

;; Benchmarks now include allocation tracking
(require '[criterium.bench :as bench])
(bench/bench (reduce + (range 1000)))
```

See [projects/agent/README.md](projects/agent/README.md) for complete documentation.

### Argument Generation

The `criterium.arg-gen` namespace (in the separate `org.hugoduncan/criterium.arg-gen` artifact) provides benchmarks with generated arguments using test.check generators. This is useful for benchmarking functions with realistic, varied inputs.

```clojure
(require '[criterium.arg-gen :as arg-gen])
(require '[clojure.test.check.generators :as gen])
(require '[criterium.bench :as bench])

;; Benchmark with generated arguments
(bench/bench-measured
  (arg-gen/measured
    [a gen/large-integer
     b gen/large-integer]
    (+ a b)))

;; With options for size and reproducibility
(bench/bench-measured
  (arg-gen/measured {:size 50 :seed 12345}
    [coll (gen/vector gen/small-integer)]
    (reduce + coll)))
```

The `measured` macro uses `let`-style bindings where each right-hand side is a test.check generator. The body is measured with fresh generated values for each sample.

## Design

The `bench` cli is a thin layer over the following.

Criterium separates metrics collection from the processing of the metrics
to analyse and display them.

We provide multiple ways to collect metrics; running a collection plan,
instrumenting a function, or triggering collection on events.  You can
also provide metrics by any other means you like.

Benchmarks are pipelines that can be run with different reporting
targets.

### Metrics Collection

Controlled sampling is based on the concept of a "measured".  This
consists of a pair of functions, a state constructor, used to capture
arguments, and a measure function, that takes the output of the state
constructor as an argument, together with an evaluation count, runs the
benchmark subject the given number of times, and returns the total time
taken.

This design addresses both time resolution and argument capture
concerns.

Other ways of sampling are provided.  You can instrument a function to
collect samples, or can use a trigger which collects samples based on
deltas between successive firing of the trigger.

### Benchmark

Once samples have been collected they are passed to the benchmark, which
provides analysis and viewing.

#### Analysis

The analysis is based on a set of analysis functions that read and write
paths in a data map.  Each analysis reads and writes default paths in
the map, but these can be explicitly specified.

Each built-in analysis adds `:provenance` to its result. `:analysis` names
the operation. `:inputs` maps each input role to a path in the data map
before the step ran. For example, use `(get-in data (:samples inputs))`
to get the samples. Absent optional inputs have no path. A skipped step
leaves the map unchanged.

`:requested` contains the options passed to the step. `:options` records
the effective settings, including defaults. Check `:by-metric` for settings
such as the bootstrap size after outlier removal. For domain extraction and
comparison, `:by-run` lists source paths relative to each run's `:data`, in
input order. Each element maps a metric ID to paths by role: `:value`,
`:lower`, `:upper`, `:bounds` (both bounds from a bootstrap interval) or
`:box-plot`. Only the roles that apply are present.

To repeat a bootstrap calculation, use the requested options and the
recorded seed. The effective quantile lists already include the defaults.
Do not supply them again.

```clojure
(require '[criterium.bench :as bench]
         '[criterium.analyse :as analyse])

(bench/bench (reduce + (range 100)) :limit-time-s 0.3)
(let [data (:data (bench/last-bench))
      entry (:bootstrap-stats data)
      {:keys [inputs requested options]} (:provenance entry)
      replay (analyse/bootstrap-stats (assoc requested :seed (:seed options)))]
  (prn inputs options)
  (= (:bootstrap entry) (get-in (replay data) [:bootstrap-stats :bootstrap])))
```

Bootstrap, KDE, modes and distribution fits accept an integer `:seed`.
If you omit it, each invocation generates one. Replay requires the same
inputs, metric order and implementation. Use distinct output IDs to keep
the inputs available. If a step replaces an entry, `:previous` keeps its
provenance, not the old data. Custom analysis functions must record their
own provenance.

To see how the results were calculated, export the provenance as a graph
in [Graphviz](https://graphviz.org) DOT text. Most nodes are entries of the
data map, with their operation and settings. Other nodes show a source path, a
missing source, or an earlier or unrecorded version of an entry. The sample
counts are normally on the source of the samples. An edge that names an input
role goes from an input to the analysis that read it. "Replaced by" and
"possible version" edges show the versions of an ID, not inputs.

```clojure
(require '[criterium.analysis-graph :as analysis-graph]
         '[criterium.bench :as bench])

(bench/bench (reduce + (range 100)) :limit-time-s 0.3)
(spit "graph.dot" (analysis-graph/dot (:data (bench/last-bench))))
```

Then render the text with Graphviz:

```bash
dot -Tsvg graph.dot -o graph.svg
```

The export reads only the retained data. It runs no benchmark or analysis,
and does not need Graphviz. An optional second argument is a map of options:

- `:detail` is `:detailed` (the default) to show all the effective settings,
  or `:differences` to omit the defaults that you did not request. The method,
  the seed and the resample counts always show, and so does each request that
  differs from the setting that was used. A request with no recorded effective
  value also shows, and the label says so.
- `:summaries?` is `true` to add brief results, such as the number of outliers
  and the bin width of a histogram. The default is `false`.

#### View

Viewing is based on a set of viewing function that read paths from
the data map.  Each view uses default paths, but these can be
explicitly specified.

The built in views support different viewers.  The default viewer,
`:print`, prints results in human readable format.  There are also
`:pprint` and `:portal` viewers.

The `:portal` viewer is capable of displaying charts.

## Development Plan

Features that will probably get added:

- add KDE to improve estimation of the PDF.
- add bi-modal detection, probably based on KDE.
- add a percentile sampling mode based oh HDRHistogram
- add charting and regressions around change in metrics with a varied parameter
- add charting to compare alternate implementations of expressions
- add fitting of different distributions (e.g. hyperbolic secant)
