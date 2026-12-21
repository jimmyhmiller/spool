# Run Java classes in Coil Clojure

The CLI links Java libraries from the same classpath as Clojure. The
`build` command compiles Java methods ahead of time and includes their
native code in the executable. Interactive CLI commands compile Java
methods as they are used. Pass `--jit-java` to `build` for the same
on-demand compilation in a standalone executable. You can mix class files, JARs, Clojure and
[Coil namespaces](HOST.md) in one project.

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

The reader supports class file versions 45 through 65 (Java 21), excluding
preview features. The reader and stack analysis are for trusted dependencies. The runtime
does not implement the JVM security model or a full JVM verifier.

Support for the Java standard library is bounded by the runtime's native
implementations. There is no fallback process running a JVM. JNI, arbitrary
bootstrap methods and legacy `jsr` / `ret` subroutines are unsupported.
Application builds check class formats up front. Default AOT builds also
verify method bytecode during the build. A missing platform dependency
can surface on first use.
