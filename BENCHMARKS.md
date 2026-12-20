# Comparing Coil Clojure with Jolt and JVM Clojure

Build and measure on Apple Silicon macOS. The default build uses Coil's
release mode with `-O3 --single-module`. The first build needs access to
the native backend revision in `Coil.toml`. The comparison also needs a
checkout of Jolt, a Chez installation with its kernel development files,
the Clojure CLI, a JDK and Python 3.

## Thread safety

**Rebuild old Coil Clojure programs that use cached pools or futures before
running them.** Earlier binaries could create thousands of native threads
while the first workers waited for the submitting thread to let them run. On this Mac the OS panicked twice during this workload.
An existing standalone executable embeds its runtime. Installing a new
compiler or setting an environment variable cannot update it.

The runtime reserves capacity before creating a native thread. The
default budget is 256, including the main thread, scheduler carriers and
workers across pools. Set `COIL_CLOJURE_MAX_NATIVE_THREADS` to an integer
from 1 through 256 to lower the limit. An exhausted budget raises
`OutOfMemoryError` with the message `native thread limit reached`.
Virtual threads and the built-in Clojure future and agent pools share
carriers. Native libraries can create their own threads outside this
budget. Set `COIL_CLOJURE_STATS=1` to see the peak count of registered
native threads and the configured limit at exit.

Use `tools/bench` for the cached-pool workload. It first tests the
**same newly built executable** with a one-thread limit and checks for
the expected failure. Only then does it run the 60,000-task input with
a budget of 72, check the result and verify the 64-worker rendezvous
fits. It also monitors the process independently on macOS. The reference
runtimes lack this admission check, so `executors` runs only on Coil and
is excluded from all speedups.

Methods of Clojure objects, such as a comparator or the `equals` of a key,
can run in the middle of an operation on a concurrent collection. The
collection's own lock is let go meanwhile, so each operation has to check its
assumptions again afterwards. `tests/aot/callbacks.clj` and
`tests/aot/split-maps.clj` cover this. Failures of this kind are rare: run a
thread test dozens of times before trusting it. One crash that happened in
about a third of the runs got past a check that ran each test three times.

`tests/aot/coordination.clj` checks the less common classes of
`java.util.concurrent` and gives the same results on the JVM, and
`tests/aot/parking.clj` checks that `LockSupport` loses no permit.
`SubmissionPublisher` is missing and throws when used.

## Memory

The collector stops all threads and traces every live object, so it runs
only after a program has allocated some headroom. That is at least 1/128 of
the physical memory, from 16 to 128 MiB. A Mac with 16 GB or more gets
128 MiB. The headroom grows with the live data: it is never less than the
live data itself, and a program that retains a few megabytes gets up to twice
the minimum.

Set `COIL_CLOJURE_GC_HEADROOM_MB` to an integer from 1 through 4096 to
change the minimum. A lower value makes the process smaller and collections
more frequent. Anything else is an error at startup.
With 128 MiB rather than 64, programs that allocate steadily, such as the
hiccup, clout, compojure, schema and spec rows of clojure-library-benchmarks,
took 3 to 9 percent fewer cycles. Their peak resident size went from about
160 to 190 MB.

## Reproduce the comparison

Run from the project root. Set `JOLT_ROOT` if the reference checkout is
somewhere other than `../jolt`. Use `JOLT_CHEZ` and `JOLT_CHEZ_CSV` to
select a specific Chez executable and matching kernel files if needed.

```sh
make test-aot
make bench ARGS='--rounds 3'
```

For a shorter run, select workload names from Jolt's `bench/run.sh --list`.
The default is one process per runtime. The optional `startup` row always
uses seven launches.

```sh
make bench ARGS='--rounds 3 fib collections string-build startup'
make bench ARGS='--verify-only'
make bench ARGS='--rounds 3 executors'
```

The compatibility suite runs separately with `make corpus`. It reports
individual mismatches on stdout, totals on stderr and a nonzero status
when there are failures. The runner identifies the one excluded case
that waits indefinitely for an undelivered promise.

## What the measurements cover

* The harness gets the workload names and arguments from Jolt and copies
  the unmodified sources into private temporary directories. It builds
  a fresh standalone executable for each of Coil Clojure and Jolt
  (`--direct-link --opt`). JVM Clojure runs the same namespace with
  `clojure -Sdeps '{:paths ["."]}' -M -m`.
* Each process uses the benchmark's warmups, timing boundaries and
  printed mean. Process order rotates each round. Each table entry is
  the median of the process means in milliseconds. Several benchmarks
  print only integral milliseconds, so small gaps may be timing noise.
  If a median rounds to zero, the harness keeps the printed result,
  checks the individual times, and excludes that workload from speedup
  ratios. The win counts still compare the printed medians.
* For rows that print a result the harness compares every process,
  including any reported subtest results. It compares integers exactly
  and allows a tolerance of 1e-12 for floating-point results. A separate
  program in `tools/bench_check.clj` calls the timing-only workloads at
  their full input sizes outside the measurement processes. The GC
  control reports collection timings instead of a computed result.
* `hash-eq` includes the record class symbol in each hash. Jolt uses
  `hash-eq.Point`, while Coil and the JVM use `hash_eq.Point`. The checker
  verifies the record contributions and compares the remaining totals
  separately. If the raw totals differ the harness also reports speedups
  with that workload excluded.
* A speedup is the reference time divided by Coil's time. The geometric
  mean gives each workload equal weight. For the comparison against the
  faster reference on each row, the numerator is the smaller of the two
  reference times. A tie does not count as a win.
  An additional summary excludes the GC control and unhinted variants
  so that very slow reflective calls on the JVM have less influence.
* Startup measures process launch through exit for `hello`. It invokes
  `java` directly with a classpath resolved before timing. These numbers
  are separate from throughput and exclude build time.

Each invocation prints its directory under `build/bench/`. It contains
`run.json` with revisions, working tree status, tool versions and binary
digests, `results.tsv` with the medians, `samples.tsv` with the process
means in measurement order, `startup.tsv` when requested, and the
individual build, verification and timing logs.

## Real libraries

`tools/bench-apps` runs published Clojure libraries on all three runtimes:
HoneySQL, data.json, standard-clojure-style over 56 library source files, a
small Ring, Hiccup, HoneySQL and JSON web application under `wrk`, and loading
HoneySQL from source with each runtime's own compiler.

```sh
make build/clj && tools/bench-apps --rounds 3 --warm 15 --secs 5
tools/bench-apps --rounds 1 --warm 2 --secs 2 json-read format
```

It needs `git`, `wrk`, the Clojure CLI and the Jolt checkout. The results must
match on every runtime or the row reads `DIFFERS`. The `PATCHES` list in the
script has the source changes the libraries need, which are the same on every
runtime. Sockets come from `java.net` on the JVM and from BSD calls through
`jolt.ffi` on Jolt and Coil, because Coil has no `java.net` sockets.

18 December 2026, Apple M2 Max, Clojure 1.11.1 on JDK 21.0.1, Jolt 6a659de.
Median of three processes, 15 seconds of warmup in each. "Before" is Coil
Clojure at the start of the same day:

| Workload | Before | Coil | Jolt | JVM |
|---|---:|---:|---:|---:|
| Compile HoneySQL (ms) | 58.9 | 57.9 | 288.3 | 98.9 |
| HoneySQL queries (ms) | 59.7 | 30.8 | 61.1 | 22.3 |
| Formatter (ms) | 5,699 | 337 | 460 | 896 |
| JSON write (ms) | 106.1 | 2.19 | 15.4 | 1.38 |
| JSON read (ms) | 365.8 | 3.33 | 19.5 | 1.40 |
| HTTP JSON, 1 connection (req/s) | 875 | 11,114 | 3,588 | 12,555 |
| HTTP JSON, 8 connections (req/s) | 880 | 53,305 | 15,509 | 43,337 |
| HTTP HTML, 1 connection (req/s) | 1,529 | 10,953 | 5,039 | 11,507 |
| HTTP HTML, 8 connections (req/s) | 1,611 | 51,352 | 9,024 | 47,495 |

Threads run Clojure code in parallel. With 8 connections the server handles
about five times as many requests as with one. The HTTP rows for Coil are
from a later build than the other rows and from a single server process. The
JSON rows for Coil are medians of three runs of the latest build, on a machine
that was busy with other work.

The compiler turns `transduce`, `into` with a transducer, `mapv`, `filterv`,
`run!` and `reduce` with a function literal into single loops
(`src/compiler/folds.coil`, `src/rt/spans.coil`). Over 1,000 items `transduce`
went from 28.6 to 1.7 microseconds and `into` from 27.5 to 5.4, against 2.3
and 7.5 on the JVM.

Copying small functions into their callers was tried and dropped. Loops that do
little but call got about 10% faster, no application did, and the code of
`clojure.core` grew by 14%.
