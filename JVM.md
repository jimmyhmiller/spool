# Run Java classes in Coil Clojure

The CLI links Java libraries from the same classpath as Clojure. The
`build` command compiles Java methods ahead of time and includes their
native code in the executable. Interactive CLI commands compile Java
methods as they are used. Pass `--jit-java` to `build` for the same
on-demand compilation in a standalone executable. You can mix class files, JARs, Clojure and
[Coil namespaces](HOST.md) in one project.

## Launch a Java main class

On Apple Silicon macOS, compile the example once with JDK 21 and run it
with the native Java launcher from the repository root.

```sh
mkdir -p build/java-example
javac --release 21 -g -d build/java-example bench/jvm/Warm.java
bin/jolt --java -cp build/java-example bench.Warm collatz 200000 2 3
```

The launcher selects `public static void main(String[])` by descriptor.
It initializes the class and passes subsequent arguments in a Java string
array. Supply directories or JARs separated by `:` with `-cp`, `-classpath`
or `--class-path`. With no option the launcher uses `CLASSPATH` or the
current directory. Java launches bypass `deps.edn`. They load class files
and resources from that Java path. The namespaces that implement built-in
platform APIs such as `java.util.Locale` still come from the installation.
The native runtime executes the class files itself.

## Adaptive Java compilation

On the first call, the quick Stogir backend compiles a method to native
code. A shared counter tracks method entries and visits to backward branch
targets. Once the method is hot, a worker optimizes it. A later poll installs
the resulting address in the method template that existing callers share.
This also applies to Java compiled on demand with `build --jit-java`.
Ahead-of-time Java methods already go through the optimizing backend at build time.

- Java ints, longs, floats and doubles stay in native registers or spills
  across arithmetic and local operations. Runtime calls still use boxed
  values. Primitive array access checks storage and bounds before accessing
  packed data. Unsupported layouts and failures use the checked runtime path.
- On-stack replacement lets a long loop finish in optimized code on its
  first invocation. Transfers save the verifier's live locals and operand
  stack at a bytecode offset. The method dispatcher unwinds the old native
  frame, keeps any method monitor and enters the destination with that state.
  Constructors, class initializers, frames containing uninitialized objects
  and entries outside a bounded frame budget use ordinary invocation-based
  promotion.
- A hot caller can inline a verified path through a short Java method.
  Baseline code records visits to calls, memory operations and the two
  edges of conditional branches. The optimizer considers successfully
  linked sites in order of frequency. A virtual or interface call needs a receiver class
  guard. When the receiver is an unchanged parameter inside a loop, the
  check can run at each entry, including entry through a loop transfer.
  A miss invalidates the specialized code and resumes the original code at
  the guarded bytecode position. The optimizer can then install a generic
  version. Already running copies can still deoptimize.
- Inlined paths can check array bounds, read nonvolatile fields and
  follow a branch with at least 95% of the configured weight. They delay
  up to two array stores until all guards pass. A failed check invokes the
  original method with the caller's operands and exception handlers.
  The compiler rejects paths that might read a delayed store, acquire a
  volatile field or repeat an effect. In small acyclic callers, temporary
  `Double` results can stay on the stack. Calls, identity comparisons,
  stores and returns materialize one heap object shared by all aliases.
- A linked call loads the callee's current native entry. It still handles
  loop transfers and exceptions. Field and array operations check the
  class or storage layout before using specialized code. Dense signed
  switches can use the backend's jump tables even when keys cross zero.
- The optimizer groups four iterations of eligible counted loops. A widened
  bound check protects the increment near `Integer.MAX_VALUE`. Each copy
  keeps its own early exits, and a scalar loop handles the tail.

For a deterministic trace of promotion, inlining and guard failure, run

```sh
javac --release 21 -g -d build/java-example tests/jvm/adaptive/*.java
COIL_CLOJURE_TRACE_NATIVE=1 COIL_CLOJURE_TRACE_JAVA=1 \
  COIL_CLOJURE_OPTIMIZE_AFTER=128 COIL_CLOJURE_JIT_SYNC=1 \
  bin/jolt --java -cp build/java-example fixture.Adaptive 'hello world' λ
```

`direct` and `optimized` show installed native addresses. `JVM resumed`
reports the address actually used after a transfer. `inline` and `unroll`
describe compiler decisions and `deopt` records a failed assumption.
The default promotion threshold is 2,000. `COIL_CLOJURE_OPTIMIZE_AFTER=0`
disables promotion. `COIL_CLOJURE_JIT_SYNC=1` waits for the worker at a
promotion, which makes one-off changes in receiver type easier to test.
Compilation normally runs in the background.

`make test-jvm` runs differential tests against the JDK, including numeric
edge cases, exceptions, synchronized loops, concurrent callers forcing GC,
a changing receiver and a null receiver inside a Java handler. The loop
test checks that the method still owns its monitor after a transfer and
appears exactly once in the stack trace with the correct source line.
The launcher and primitive fixtures also run from standalone executables
after removing the source JAR.

## Customize the Java optimizer

The JIT uses the [Stogir application rule language](https://github.com/jimmyhmiller/coil-stogir-declarative/blob/0d66b6bc65461b121132dfeb76bff1cfbfd5344c/APPLICATION_RULES.md).
The executable embeds [java.rules](src/jvm/java.rules). To tune an
application without rebuilding, put just the changes in a file. This
example allows profiling of larger callers and spends up to 160 bytecode
bytes on a frequently called helper in the test dispatcher.

```sh
mkdir -p build/java-example
javac --release 21 -g -d build/java-example tests/jvm/adaptive/Rules.java
cat >build/java-example/app.rules <<'RULES'
override java-caller match module => growth-limit(12000)
rule dispatch-helper match call
  when caller.name == "fixture.Rules.dispatch" and profile.calls >= 32
  => inline-budget(160)
RULES
bin/jolt --java --print-rules
bin/jolt --java --rules build/java-example/app.rules --rule-files
COIL_CLOJURE_EXPLAIN_JAVA_RULES=1 COIL_CLOJURE_TRACE_NATIVE=1 \
  bin/jolt --java --rules build/java-example/app.rules -cp build/java-example fixture.Rules
```

`--print-rules` prints the embedded source. `--rule-files` lists resolved
sources, including transitive imports. You can also set
`COIL_CLOJURE_JAVA_RULES` to a file for an application with the JIT.
The environment file loads first after the defaults, then repeated
`--rules` files load in order. `import "common.rules"` resolves relative
to its source file. The last active match wins for each action.
`override` replaces a named declaration and `disable local-numbers`,
for example, turns off temporary box placement. A parse error or an
unsupported Java action stops the launch with a diagnostic.

| Match | Java meaning |
| --- | --- |
| `module` | `growth-limit(n)` bounds the caller's bytecode size for site profiling. `inline-limits(a,b,c)` gives the ordinary, in-loop and total per-caller byte budgets. |
| `call` | `inline-budget(n)` adjusts an individual site. Zero excludes the site. |
| `builtin` | `expand()` permits a checked lowering for a linked call, a platform method or a JVM operation such as `jvm.getfield`, `jvm.aaload` or `jvm.localDouble`. |
| `branch` | `weights(a,b)` assigns weight to the taken edge and fallthrough. Weights guide both guarded path selection and native code generation. |
| `function` | `no-unroll()` keeps a counted loop scalar. |

Method names include the dotted class name and omit the descriptor.
`function.values` and `callee.size` count bytecode bytes, `function.blocks`
counts basic blocks and `site.id` is a bytecode offset. `site.argc` counts
operands, including a receiver when present. `site.cold` means at most one
visit. `profile.calls` counts attempts. For a branch it is the sum of
`profile.taken` and `profile.other`. The Java adapter rejects
`site.constants` and `callee.callsites` because it does not collect them.

Profiling is bounded at 1,024 sites per method. The first eight virtual
or interface sites can receive extra restart points. The inliner examines
up to 48 ranked calls and copies at most 16 paths, 256 bytes each and
4,096 bytes total, subject to the tighter rule budgets. The rules cannot
bypass verification, linking, initialization, guards or exception handling.
Rule explanations show permissions. Native `inline` and `expand` lines
show which opportunities the compiler used. Java frame tracing routes
calls through the dispatcher, so leave it off to inspect direct calls.

## Measure Java startup and warmup

The [benchmark runner](tools/bench-jvm) uses the release build on Apple
Silicon macOS, JDK 21 and Python 3. The first command runs three Java
workloads. The second also runs all nine [Rhino scripts](bench/rhino/js).

```sh
make bench-jvm
make bench-jvm ARGS=--rhino
```

For Rhino, place the unmodified Maven artifact `org.mozilla:rhino:1.7.15`
in the usual local cache. If needed, fetch it with
`mvn dependency:get -Dartifact=org.mozilla:rhino:1.7.15`. The runner
checks the JAR against the SHA-256 in [rhino_cases.py](tools/rhino_cases.py).
Use `make bench-jvm ARGS='--rhino --verify-only'` to check results and
compiler activity without running or replacing the timing report.
To test one custom policy against HotSpot, use
`tools/bench-jvm --rhino --rules path/to/app.rules` after building.
The runner clears environment overrides and applies the selected file
to every Coil process, including startup.

Open `build/bench-jvm/index.html` to explore the timings. Each successful
run replaces the comparison. `processes.csv` holds individual launches
and process summaries. `samples.csv` includes every first execution,
warmup sample, measured sample, count, input and checked result.
`result.json` includes the raw observations, paired order, summaries,
host and JDK information, compiler checks, rule decisions, backend revision,
and hashes of the Coil executable, rules, JAR, inputs and classes. The report
runs offline.

### What the clocks measure

The runner compiles each Java driver once and gives the same class files
to `build/clj --java` and the JDK's own `bin/java`. Fresh processes alternate
which runtime goes first. Compilation uses the defaults unless the runner
receives an explicit rule file. No
build tools, tracing, or script compilation by a separate process enter
the timed launch. The filesystem cache is warm.

- **Minimal startup** uses 30 pairs. The parent starts its monotonic
  clock just before process creation and reads the first flushed line from
  [Startup.java](bench/jvm/Startup.java). It also records time through exit.
- **First result** runs from launch to the first answer for a real workload.
  The Java driver measures the first call separately with `System.nanoTime`.
  For Rhino it also records context and scope setup, then the time to parse
  the JavaScript and compile it to interpreter instructions. The first
  answer is flushed before the repeated work begins.
- **Extra warmup** estimates how much more active time is needed after
  that first result. For each process, find the first three consecutive
  samples whose times per operation are each at most 1.10 times its warmed
  reference. Count the time before this streak starts. A value of zero
  means the first repeat already qualified. A missing streak is reported
  as unreached and ranks after observed values in the median. This is a
  throughput threshold. It cannot identify the exact instant a compiler
  installed code or guarantee there will be no later slowdowns.
- **Work to warm** adds the first call to extra warmup within each process
  before taking the median. This excludes startup, Rhino setup and parsing.
- **Warmed time** takes the median across six process pairs per workload.
  Each process contributes one value. Workload order rotates, and no two
  benchmark processes run concurrently.

[Warm.java](bench/jvm/Warm.java) measures individual Java calls, grouped in
batches of four with 16 input variants. A process runs 32 warmup batches
and 32 measured batches after the first call. The reference is the median
measured batch divided by four. The runner checks every answer against
HotSpot, including exact double bits for quadrature.

[RhinoBench.java](bench/rhino/RhinoBench.java) sets the JavaScript
optimization level to -1 on both runtimes, uses ES6, and checks the
script class is `org.mozilla.javascript.InterpretedFunction`. Both VMs
adaptively compile the Java implementation of Rhino. Each process reuses
one parsed script and checks every execution. The first 20 warmup windows
last at least 25 ms each to measure early changes. Another 14 warmup windows
and 16 measured windows last at least 250 ms each. The reference divides
elapsed time across the measured windows by the number of completed scripts.
Windows finish the last batch and include collections and scheduling.
Warmup is resolved only to a window boundary.

A separate diagnostic run verifies HotSpot level 4 compilation and
optimized native code on Coil. It checks actual loop transfers for
the Java kernels and compilation of `Interpreter.interpretLoop` for each
Rhino input. With the defaults it also requires interface inlining in
quadrature and inlining of `doGetVar` and `doSetVar` in the Numeric and
Mandelbrot scripts. Diagnostics and timed runs are separate processes.

## Run ClojureScript

From the repository root, build the published ClojureScript compiler with
its Closure and Transit dependencies. You need the artifacts in your Maven
cache to build the compiler and Node to run the JavaScript.

```sh
make build/cljsc
mkdir -p build/demo
cp -R tests/cljs/src build/demo/
cd build/demo
../cljsc -t node -O none \
    -d out -o demo.js -c demo.core
node demo.js native cljs
```

This prints `native-cljs λ 42`. The project has two ClojureScript namespaces,
a Clojure macro, and a dependency on `clojure.string`.

The standalone launcher in `tools/cljs/coil/cljs.clj` computes the default
externs index and Google dependency list when building the compiler. Both
come from the pinned JARs embedded in the executable. The project is absent
from that build. The launcher delegates to `cljs.main`, which still reads
the user's compiler options, custom externs, macros and source files.
JavaScript transpilation and output generation run in the compiler process.

Use `make build/cljsc-jit` to build the same standalone compiler with
Java bytecode bundled for compilation on first use. Both versions
precompile the Clojure namespaces and load the project's macros at runtime.
Run `../cljsc-jit` with the same arguments as `../cljsc` above.

Run `make test-cljs`
from the repository root for a fresh temporary project with the shared
ClojureScript AOT cache disabled. The test checks the bundled indexes
against fresh parses, including symbol metadata, and supplies custom
externs. It checks the emitted modules, source map and analysis cache,
verifies that no Java methods were compiled at run time, then runs the
Node entry point.

`make bench-cljs` compares one clean build per runtime on macOS. It checks
the resolved JARs, emitted file names and Node output. It also compares
JavaScript bytes and requires identical `cljs.core` and Google library
files. Each timer covers the CLI process from launch to exit. Building
the compiler, preparing dependencies, the independent index checks and
running Node happen outside the timer. See `build/bench-cljs/index.html`
and `build/bench-cljs/result.json` for the measured pair.

`make bench-cljs-warm` times clean builds in two long-lived processes.
Both run [the same loop](tools/cljs-bench/coil/cljs_bench.clj) through
`cljs.cli/main` with the standard compiler indexes. Calling `cljs.main/-main`
would shut down the agent pools after the first build. Coil precompiles
the Clojure code in this runner with `--jit-java` and compiles Java methods
on demand. Each process warms up for 10 builds, then measures 20 builds
with a new compiler environment and empty output paths. The timer excludes
startup, moving outputs and verifying them. The benchmark runs every output
in Node and writes `build/bench-cljs-warm/index.html` and `result.json`.

### Profile the compiler build

To sample the process that creates `cljsc`, use Xcode's Time Profiler on
the same input project as `make build/cljsc`. The build of `clj` finishes
before recording starts. Keep the output and trace in a fresh directory
so an existing executable stays usable.

```sh
make build/clj
(
  set -eu
  root=$PWD
  dir=$(mktemp -d "$root/build/profile-cljsc.XXXXXXXX")
  cp tests/cljs/deps.edn "$dir/"
  cp -R tools/cljs "$dir/src"
  cd "$dir"
  unset CLASSPATH JOLT_PATH JOLT_PWD
  xcrun xctrace record --template 'Time Profiler' --output "$dir/cljsc.trace" \
    --env "COIL_CLOJURE_HOME=$root" --env JOLT_NO_USER_DEPS=1 \
    --launch -- "$root/build/clj" build -m coil.cljs -o "$dir/cljsc"
  open "$dir/cljsc.trace"
)
```

On the main thread, follow `clj.build.record!` through namespace loading
and `jvm.aot.build!`. The `clj.codegen.worker` threads scan the classpath
and compile independent functions while the main thread prepares more work.
Their CPU times overlap. Set `DECLARATIVE_THREADS` to limit the number of
compilation threads, including the main thread. A value of 1 runs inline.

## Call a Java library

Use `:paths` for a directory containing package directories or a JAR.
Maven dependencies work through `:deps`. For example, from the repository
root, run the following with JDK 21 or newer to build the example input.

```sh
mkdir -p build/example-classes
javac --release 21 -d build/example-classes tests/jvm/*.java
build/clj -Sdeps '{:paths ["build/example-classes"]}' -e '
  (do (import (quote fixture.Example)) nil)
  (println (Example/sum 10))
  (println (.apply (Example. 3) 2))
  (println (Example/run (reify fixture.Scale (apply [_ x] (inc x))) 41))'
```

Expected output is `45`, `7`, and `42`. Normal Clojure interop works for
imports, constructors, public fields, methods, overloads, and callbacks into
Clojure. Run `make test-jvm` to check a Java 8 class directory, a JAR, and
Java 21 class files. It also checks failures on truncated files, invalid
branches, stack underflow and an incorrect method return.

## Build an executable

Declare Java directories and JARs in `:paths` or use Maven dependencies.
Run `build/clj build -m your.ns -o app` from the project. The build
compiles concrete methods even in classes referenced only by reflection.
The executable can run without the original Java classpath. Rebuild it
after changing a dependency. Add `--no-jit` to omit the compiler for
applications that need no runtime compilation of Clojure or Java.
With `--jit-java`, the executable still contains all the class files
and resolves class providers at build time. Verification and native code
generation of each concrete Java method happen on first use. This requires
the runtime compiler, so the flag conflicts with `--no-jit`.

## Implementation

- `src/jvm/classfile.coil` reads binary names, constant-pool entries, member
  descriptors, code, exception handlers, line numbers and bootstrap methods.
- `bytecode.coil` decodes instructions and branch targets. `verify.coil`
  propagates local and stack types through control flow and exception edges.
- `loader.coil` links each class to its superclass and interfaces, allocates
  storage and separates class initialization from loading. The first active
  use runs the initializer. A recursive reference on that thread can see the
  in-progress class.
- `lower.coil` turns operand-stack positions and local slots into SSA variables
  in `native.cir`. Both compilation modes share this lowering.
  `primitive.coil` emits typed arithmetic. `flow.coil` recognizes conditional
  expressions and counted loops. `profile.coil` ranks candidates and
  checks copied paths. `rules.coil` maps Java facts to the Stogir reader
  and evaluator. `platform.coil` checks platform method signatures.
  `src/compiler/tier.coil` owns
  the queue, compilation worker, installation and invalidation.
  Calls across the language boundary share the same heap and calling
  convention. The JVM descriptor selects overloads within Java code.
- `discovery.coil` scans directories and ranges of JAR entries in parallel.
  The main thread resolves matching paths in classpath order, installs
  providers and lowers methods. A bounded queue in `src/compiler/codegen.coil`
  feeds finished Clojure functions and Java methods to the same workers.
  The image writer waits for each result in order and can process other
  pending work while waiting.
- `aot.coil` emits position-independent machine code, class metadata and relocatable
  method templates. `image.coil` restores each class on demand, reconnects
  call sites to the new process and leaves class initialization to the
  first active use. Each process has its own static fields and caches.
- `runtime.coil`, `methods.coil` and `dynamic.coil` link calls and fields,
  route platform calls to the compatibility layer, and link supported javac
  lambda, method-reference and string-concatenation bootstrap methods.
- `strings.coil` handles Java's UTF-16 indexing, including surrogate
  pairs split by substring. It keeps a per-thread view of non-ASCII text
  for repeated calls to `charAt`. A GC cycle invalidates these views.

Set `COIL_CLOJURE_TRACE_JAVA=1` to print image counts, linked classes, method
compilations and exceptions, including throws later caught by Java code.
`JVM AOT link` loads precompiled code. `JVM bytecode link` reads a bundled
class for on-demand compilation. `JVM compile` generates new code.
Use `COIL_CLOJURE_REPORT_MISSING=1`
with [the compatibility tools](HOST.md) to investigate a missing platform API.

## Scope

The runtime uses a non-moving, conservative collector. It scans saved
registers and stack frames when threads stop. Installed native code and
the metadata that keeps its constants alive remain for the process lifetime.

The reader supports class file versions 45 through 65 (Java 21), excluding
preview features. The reader and stack analysis are for trusted dependencies. The runtime
does not implement the JVM security model or a full JVM verifier.

Support for the Java standard library is bounded by the runtime's native
implementations. There is no fallback process running a JVM. JNI, arbitrary
bootstrap methods and legacy `jsr` / `ret` subroutines are unsupported.
Application builds check class formats up front. Default AOT builds also
verify method bytecode during the build. A missing platform dependency
can surface on first use.
