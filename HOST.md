# Write Coil for Clojure

`build/clj` loads a Coil namespace from the same source roots as Clojure. A
`clj/defn` becomes a Var. A `clj/defclass` is available through `:import`. To
supply a JVM name to existing Clojure code, use `clj.jvm` from either language.

For compiled Java libraries, see [Run Java classes in Coil Clojure](JVM.md).
It covers loading a JAR, calling Java and running the ClojureScript compiler.

## Run the example

From this repository on Apple Silicon macOS, use the project's Coil compiler,
Python 3 and the Xcode command line tools. A JDK is optional for inspecting
Java signatures. The example uses JDK 21 for the signature checks.

```sh
make
cd examples/host
../../build/clj -m app.main
../../build/clj build --no-jit -m app.main -o /tmp/coil-host-example
(cd / && /tmp/coil-host-example)
```

The [example](examples/host/src/app/main.clj) prints the first ten Fibonacci
numbers, `10`, counts for even and odd keys, `3.0 5.0 10.0`, and `2 42.0`.
The executable contains the compiled namespaces and their native code.
It runs without Coil, a JVM, the source files or the compilation cache.

## Export functions

Set `{:paths ["src"]}` in `deps.edn`. Put this in `src/demo/math.coil`.

```clojure
(module demo.math)
(import "clj" :as clj)

(defn square [(x i64)] (-> i64) (* x x))

(clj/defn sum-squares [(xs clj/Vector)] (-> i64)
  (let [(mut total) 0]
    (for [x xs]
      (set! total (+ total (square (clj/long x)))))
    total))

(clj/defn twice [(f clj/Fn) (x clj/Value)] (-> clj/Value)
  (clj/call f (clj/call f x)))
```

Use a normal namespace alias. Only the two exported functions are public
to Clojure. Inside Coil, they are ordinary typed functions.

```clojure
(require '[demo.math :as m])
(m/sum-squares [3 4])                 ; 25
(m/twice inc 40)                      ; 42
(map m/sum-squares [[1 2] [3 4]])     ; (5 25)
(:arglists (meta #'m/twice))          ; ([f x])
```

The [map example](examples/host/src/app/math.coil) uses a callback to build
a frequency map. The public helpers live in [sdk/clj.coil](sdk/clj.coil).

| Coil type | Clojure value | Operations |
| --- | --- | --- |
| `i64`, `i32`, `i16`, `i8` | long, int, short, byte | Checked conversion on entry |
| `f64`, `f32`, `bool`, `u16` | double, float, boolean, char | A char is one UTF-16 code unit |
| `String` | string | UTF-8 bytes in Coil, including embedded NULs |
| `clj/String`, `clj/Keyword` | original string or keyword | `clj/string` for string bytes, `clj/keyword` to construct a keyword |
| `clj/Value` | any value including nil | `clj/nil?`, `clj/long`, `clj/double`, `clj/as-vector`, `clj/as-map` |
| `clj/Vector` | persistent vector | `len`, `get`, `for`, `clj/vector`, `clj/conj` |
| `clj/Map` | persistent map | `len`, `clj/map`, `clj/get` with optional fallback, `clj/assoc` |
| `clj/Fn` | callable value | `(clj/call f arg ...)` returns a `clj/Value` |
| A local class such as `Point` | instance of the class | Read fields in Coil. Returning the struct creates an instance |
| `void` | nil | Return type only |

Wrap native values with `clj/value` (i64), `clj/floating`, `clj/boolean`,
`clj/text` or `clj/nil`. Use `clj/as-value` on an existing wrapped value.
A reference with an explicit JVM type can be nullable, for example
`(path clj/Value "java.nio.file.Path")` and `(-> clj/Value "[B")`. Use the
binary spelling `"[Ljava.lang.String;"` for a String array.

The generated entry checks the argument count and conversions. Callback
exceptions propagate back to Clojure with their original data. A helper that
fails sets a pending exception. Use `clj/failed?` before further native
side effects. The vector iterator stops on failure. To raise an exception
from a function returning `clj/Value`, return
`(clj/error "java.lang.IllegalStateException" "message")`.

Keep runtime values and borrowed string views on the calling thread's
stack while using them. Persistent collections and declared object fields
retain their contents across collections. A raw word saved in unregistered
native memory is not a GC root.

## Import a class

In `src/app/geometry.coil`, a class is a Coil struct with immutable fields
on the Clojure side. Methods take the receiver first.

```clojure
(module app.geometry)
(import "clj" :as clj)
(import "coil.math" :use [sqrt])

(clj/defclass Point [(x f64) (y f64)]
  (field ORIGIN Point (Point :x 0.0 :y 0.0))
  (method length [(self Point)] (-> f64)
    (sqrt (+ (* (.x self) (.x self)) (* (.y self) (.y self)))))
  (method scale [(self Point) (factor f64)] (-> Point)
    (Point :x (* (.x self) factor) :y (* (.y self) factor))))
```

```clojure
(ns app.distances (:import [app.geometry Point]))

(let [p (Point. 3.0 4.0)]
  [(instance? Point p) (.-x p) (.length p) (.length (.scale p 2.0))])
;; [true 3.0 5.0 10.0]

(defprotocol Measure (measure [x]))
(extend-type Point Measure (measure [p] (.length p)))
```

Importing `app.geometry.Point` loads `app.geometry`. Namespace dashes
become underscores in filenames and binary class names. A class gets an
all-fields constructor unless you supply explicit `constructor` forms.
A Coil constructor returns the struct. Use `static` for static methods,
`field` for static final fields, and `implements` to name interfaces.
Static fields initialize once on first access. For example, `Point/ORIGIN`
returns the same point on every read.
See [Point with two constructors](examples/host/src/compat/point.coil) and
[Holder implementing IDeref](tests/host/src/host/fixtures.coil).

## Supply a JVM symbol

Use the exact binary class name and a public member name. Declare each
overload separately. These forms install an implementation in the native
runtime. They don't start a JVM or create Java bytecode.

In Coil, `(import "clj.jvm" :as jvm)` exposes `jvm/defstatic`,
`jvm/defmethod`, `jvm/deffield` and `jvm/defclass`. The following is the
[runtime implementation](runtime/compat/integral.coil) of `Long.compare`.

```clojure
(jvm/defstatic java.lang.Long/compare [(x i64) (y i64)] (-> i32)
  (cond (< x y) -1 (> x y) 1 :else 0))
```

For a library, put declarations in a regular module and require it in
your Clojure application. For runtime contributions, add a module at
`runtime/compat/name.coil` with `(module compat.name)` and run `make`.
The build links these declarations into the runtime during bootstrap.

In Clojure, use type hints on parameters and put the return type after
the argument vector. The [working example](examples/host/src/compat/objects.clj)
adds both the int and long overloads of `Objects.checkFromToIndex`.

```clojure
(ns demo.compat (:require [clj.jvm :as jvm]))

(jvm/defstatic demo.Tools/twice [^long n] long (* 2 n))
(jvm/deffield demo.Tools/LIMIT int 42)
(jvm/defmethod java.lang.String/twice [^String this] String (str this this))

(jvm/defclass demo.Pair [^long x ^long y]
  (constructor [] [0 0])
  (constructor [^long a ^long b] [a b])
  (method sum [this] long (+ (.-x this) (.-y this)))
  (static zero [] demo.Pair (demo.Pair.)))
```

A Clojure constructor returns a vector in field order. Untagged parameters
mean `java.lang.Object`. The receiver is excluded from the JVM descriptor.

```clojure
(require '[demo.compat] '[clj.jvm :as jvm])
(import '[demo Tools Pair])
(Tools/twice 21)                       ; 42
(.twice "ab")                          ; "abab"
(.sum (Pair. 20 22))                   ; 42
(jvm/members Pair)                     ; signatures, descriptors and sources
```

A library can advertise a new class from a differently named namespace in
`deps.edn`. Then a use of the class can load its provider automatically.

```clojure
{:paths ["src"] :jolt/provides {compat.point ["java.awt.Point"]}}
```

Require a module explicitly when extending a class the runtime already
provides. Duplicate declarations from different providers fail with both
source names. Compiler intrinsics and existing native class layouts are
reserved. When the compiler knows the parameter types, it retains the
selected overload. Dynamic calls use runtime types. Use an explicit cast
such as `(int n)` when choosing between integer overloads.

## Find, generate and check declarations

From `examples/host`, these commands take you from a missing method to the
implemented example.

```sh
clj=../../build/clj
"$clj" -e '(try (java.util.Objects/checkFromToIndex 1 2 3) (catch Throwable _ nil))'
"$clj" compat missing java.util.Objects
"$clj" compat generate java.util.Objects/checkFromToIndex --clj
"$clj" compat check java.util.Objects --require compat.objects
"$clj" compat members java.awt.Point --require compat.point
"$clj" compat check java.awt.Point --require compat.point
"$clj" compat catalog java.lang.Long/compare
"$clj" compat generate java.nio.file.Files/readString --arity 1 --coil
```

- `missing` shows the latest CLI run with failed JVM lookups in this
  project. It records kind, class, member and argument count only.
  `(jvm/missing)` reads the current process. Set
  `COIL_CLOJURE_REPORT_MISSING=0` to disable recording.
- `members` lists declarations installed through these APIs. Legacy host
  code also implements JVM methods outside this list.
- `catalog`, `generate` and `check` use the local JDK's `javap -public -s`.
  Use `JAVA_HOME` to select a JDK. `generate` prints signatures with the
  bodies left open for you to implement. Use `--class` to include fields
  and constructors, or select one constructor with `ClassName/new`.
- `check` verifies name, kind and erased descriptor for each selected
  declaration. It makes no claim about behavior or completeness. Use
  `--descriptor '(JJ)I'`, `--arity 2` or `--json` to filter or export.

## Loading and rebuilding

Within a root, resolution tries `.clj`, `.cljc`, then `.coil`. The module
declaration must match the namespace. The driver uses `COIL_CLOJURE_COIL`,
then `build/toolchain/bin/coil` when present, then `coil` on `PATH`.
To check a standalone example from `examples/host`, run
`COIL_NAMESPACE_ROOTS="../../sdk:src" coil check src/app/math.coil` using
the same compiler.

The first load builds a native object and a local dynamic library. The
cache key covers the compiler, SDK, options, search paths and the source
files Coil resolved, including transitive imports. Set `COIL_CLOJURE_CACHE`
to override `~/Library/Caches/coil-clojure`.

Use `(require 'demo.math :reload)` after editing Coil. Existing references
to a function value keep the old code. Calls through its Var see the new
definition. Methods on existing instances pick up new bodies. Restart to
change the field layout or implemented interfaces. A failed compile leaves
the loaded code usable. Rebuild a fixed executable to change its code.

Run `make test-host` at the repository root to exercise the loader, typed
calls, callbacks during GC, reflection, overloads, JDK tools, reloads, and
both forms of linked executable.
