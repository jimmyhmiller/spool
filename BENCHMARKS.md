# Comparing Spool with Jolt and JVM Clojure

Build and measure on Apple Silicon macOS. Spool runs on Linux with x86-64 too, but
these tools and numbers are for macOS. By default, `make build/spool`
uses Coil's `--release --backend native -O2` for the runtime and its
built-in JVM compatibility modules. Use a Coil compiler built with
Stogir's symbol address allocation fix (`4f487fd`). The backend in
`Coil.toml` is a separate dependency used by the runtime to compile
functions. The first build needs access to that revision. The comparison
also needs a checkout of Jolt, a Chez installation with its kernel
development files, the Clojure CLI, a JDK and Python 3.

For [Java startup, warmup and sustained execution on Spool and HotSpot](JVM.md#measure-java-startup-and-warmup),
run `make bench-jvm`. It requires the Spool build, JDK 21 and Python 3.
Use `make bench-jvm ARGS=--rhino` to include the JavaScript interpreter
from the unmodified Rhino 1.7.15 JAR. The report at
`build/bench-jvm/index.html` includes separate compiler diagnostics.
Use `tools/bench-jvm --rhino --rules app.rules` to apply one
[custom Java policy](JVM.md#customize-the-java-optimizer) to the comparison.

## Thread safety

**Rebuild old Spool programs that use cached pools or futures before
running them.** Earlier binaries could create thousands of native threads
while the first workers waited for the submitting thread to let them run. On this Mac the OS panicked twice during this workload.
An existing standalone executable embeds its runtime. Installing a new
compiler or setting an environment variable cannot update it.

The runtime reserves capacity before creating a native thread. The
default budget is 256, including the main thread, scheduler carriers and
workers across pools. Set `SPOOL_MAX_NATIVE_THREADS` to an integer
from 1 through 256 to lower the limit. An exhausted budget raises
`OutOfMemoryError` with the message `native thread limit reached`.
Virtual threads and the built-in Clojure future and agent pools share
carriers. Native libraries can create their own threads outside this
budget. Set `SPOOL_STATS=1` to see the peak count of registered
native threads and the configured limit at exit.

Use `tools/bench` for the cached-pool workload. It first tests the
**same newly built executable** with a one-thread limit and checks for
the expected failure. Only then does it run the 60,000-task input with
a budget of 72, check the result and verify the 64-worker rendezvous
fits. It also monitors the process independently on macOS. The reference
runtimes lack this admission check, so `executors` runs only on Spool and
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

After loading the kernel and any linked application, the collector seals
the permanent generation before running application initializers. Subsequent
collections trace the working set and references from modified permanent
objects. The working set excludes the permanent generation.

The default allocation headroom starts at 4 MiB after sealing. At each
collection the runtime counts the 64 KiB pages held in thread-local
allocation caches, one per size class used by each thread. A refill can
charge a whole page even if the thread needs just one object. To leave
room for work after these refills, the next budget is the largest of
4 MiB, four times the live working set and twice the observed cache
footprint. Idle threads with empty caches do not increase the budget.

The hardware budget caps this allowance at 1/128 of physical memory
bounded to 16–128 MiB. The working set itself is always a lower bound.
During bootstrap the collector uses the hardware budget.

Set `SPOOL_GC_HEADROOM_MB` to an integer from 1 through 4096 to use
the previous manual policy. It grants at least that much space or the
size of the live heap, whichever is greater, and can double the requested
headroom as the working set grows. This is an allocation budget between
collections. Peak RSS also includes code, stacks, shared libraries and
unused space on allocation pages. Invalid settings fail at startup.

## Application size and C interop

The default application keeps the compiler for `eval` and loading source.
Use `--no-jit` for a closed set of namespaces. The linker can then discard
the compiler and machine backend. Any attempt to compile a new form in
that executable raises `UnsupportedOperationException`. Use `--include`
to bundle namespaces that the application will require by name.

```sh
bin/spool build -m my.app -o app
bin/spool build --no-jit -m my.app --include my.plugin -o app-small
```

Setting `SPOOL_NO_JIT=1` at run time is useful for checking whether
a normal application needs dynamic compilation. Only the build option
removes the compiler from the file.

The linker stores literal streams and groups of precompiled arm64 procedures
using the macOS compression library. Startup loads the initializers. The
first call into a group expands the native code into a write-protected
`MAP_JIT` arena. Both application modes use this loader. For ordinary
linked text, set `SPOOL_PACK=0` when building the application.
`SPOOL_SYMBOLS=1` also retains the function names for debuggers.
The application and kernel image formats changed together. Rebuild the
compiler with `make build/spool` before rebuilding applications.

On Linux an application is about three times as large, for two reasons.
Coil's ELF objects hold all functions in one section, so the linker can't
discard the compiler and machine backend from a `--no-jit` application: that is
7.2 MB of the 21 MB of "Hello, world". Nothing is compressed either, which
accounts for about 6 MB more.

On Darwin arm64, `spool.ffi` resolves a C symbol once. Eligible fixed
integer and pointer calls use the function address directly. A native
ABI adapter handles the other signatures and callbacks without libffi.
The existing blocking and error capture options still apply. The
`make test-aot` suite builds the C fixture in `tests/aot/ffi-abi.c`,
checks the linked libraries and exercises both calling directions.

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
  a fresh standalone executable for each of Spool and Jolt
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
  `hash-eq.Point`, while Spool and the JVM use `hash_eq.Point`. The checker
  verifies the record contributions and compares the remaining totals
  separately. If the raw totals differ the harness also reports speedups
  with that workload excluded.
* A speedup is the reference time divided by Spool's time. The geometric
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
make build/spool && tools/bench-apps --rounds 3 --warm 15 --secs 5
tools/bench-apps --rounds 1 --warm 2 --secs 2 json-read format
```

It needs `git`, `wrk`, the Clojure CLI and the Jolt checkout. The results must
match on every runtime or the row reads `DIFFERS`. The `PATCHES` list in the
script has the source changes the libraries need, which are the same on every
runtime. Sockets come from `java.net` on the JVM and from BSD calls through
`spool.ffi` on Jolt and Spool, because Spool has no `java.net` sockets.

18 December 2026, Apple M2 Max, Clojure 1.11.1 on JDK 21.0.1, Jolt 6a659de.
Median of three processes, 15 seconds of warmup in each.

| Workload | Spool | Jolt | JVM |
|---|---:|---:|---:|
| Compile HoneySQL (ms) | 57.9 | 288.3 | 98.9 |
| HoneySQL queries (ms) | 30.8 | 61.1 | 22.3 |
| Formatter (ms) | 337 | 460 | 896 |
| JSON write (ms) | 2.19 | 15.4 | 1.38 |
| JSON read (ms) | 3.33 | 19.5 | 1.40 |
| HTTP JSON, 1 connection (req/s) | 11,114 | 3,588 | 12,555 |
| HTTP JSON, 8 connections (req/s) | 53,305 | 15,509 | 43,337 |
| HTTP HTML, 1 connection (req/s) | 10,953 | 5,039 | 11,507 |
| HTTP HTML, 8 connections (req/s) | 51,352 | 9,024 | 47,495 |

Threads run Clojure code in parallel. With 8 connections the server handles
about five times as many requests as with one. The HTTP rows for Spool are
from a later build than the other rows and from a single server process. The
JSON rows for Spool are medians of three runs of the latest build, on a machine
that was busy with other work.

The compiler turns `transduce`, `into` with a transducer, `mapv`, `filterv`,
`run!` and `reduce` with a function literal into single loops
(`src/compiler/folds.coil`, `src/rt/spans.coil`). Over 1,000 items `transduce`
takes 1.7 microseconds and `into` 5.4, against 2.3 and 7.5 on the JVM.
