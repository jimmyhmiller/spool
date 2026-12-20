# Run Java classes in Coil Clojure

The CLI links Java libraries from the same classpath as Clojure. It compiles
Java methods to native code in the running process. You can mix class files,
JARs, Clojure and [Coil namespaces](HOST.md) in one project.

## Run ClojureScript

Build the CLI with `make` in the repository root. Set
`COIL_CLOJURE_HOME` to the absolute path of that directory. These commands use
the published ClojureScript compiler with its Closure and Transit dependencies.
They require Node and the compiler artifacts in your Maven cache.

```sh
export COIL_CLOJURE_HOME="$PWD"
cd tests/cljs
"$COIL_CLOJURE_HOME/build/clj" -m cljs.main -t node -O none \
    -d out -o demo.js -c demo.core
node demo.js native cljs
```

This prints `native-cljs λ 42`. The project has two ClojureScript namespaces,
a Clojure macro, and a dependency on `clojure.string`. Run `make test-cljs`
from the repository root for a fresh temporary project with the shared
ClojureScript AOT cache disabled. The test checks the emitted modules, source
map and analysis cache, then runs the Node entry point.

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
  in `native.cir`. The native backend generates the method on first use.
  Calls across the language boundary share the same heap and calling
  convention. The JVM descriptor selects overloads within Java code.
- `runtime.coil`, `methods.coil` and `dynamic.coil` link calls and fields,
  route platform calls to the compatibility layer, and link supported javac
  lambda, method-reference and string-concatenation bootstrap methods.

Set `COIL_CLOJURE_TRACE_JAVA=1` to print method compilations and exceptions,
including throws later caught by Java code. Use `COIL_CLOJURE_REPORT_MISSING=1`
with [the compatibility tools](HOST.md) to investigate a missing platform API.

## Scope

The reader supports class file versions 45 through 65 (Java 21), excluding
preview features. The reader and stack analysis are for trusted dependencies. The runtime
does not implement the JVM security model or a full JVM verifier. Java methods
require the JIT. A standalone application linked with `--no-jit` cannot
compile classpath bytecode on demand.

Support for the Java standard library is bounded by the runtime's native
implementations. There is no fallback process running a JVM. JNI, arbitrary
bootstrap methods and legacy `jsr` / `ret` subroutines are unsupported.
An unsupported class format, method or platform dependency may surface on
first use because compilation is lazy.
