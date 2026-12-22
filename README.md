# Spool

Spool is Clojure as a native program. There is no JVM: a compiler written in
Clojure turns your code into machine code, at the REPL as well as ahead of time,
on a runtime written in [Coil](https://github.com/jimmyhmiller/coil). It runs on
macOS with Apple Silicon and on Linux with x86-64.

```sh
make
bin/spool                          # a REPL
bin/spool new hello                # a project with a program and a test
bin/spool -m my.app                # run a namespace
bin/spool build --no-jit -m my.app -o my-app
```

Building takes Coil, clang, `make` and, on Linux, the development files of zlib.

## What you can do with it

**Ship one file.** `spool build` makes an executable that needs nothing else on
the machine. "Hello, world" takes 7 MB on macOS and 21 MB on Linux, and starts so fast that Clojure is fit for
command-line tools and git hooks.

**Wait for a hundred thousand things at once.** `go` blocks and the
tasks of `spool.scope` are fibers of about 10 KB each, and a `future` that waits
holds no native thread either. Code that waits looks like any other code.

```clojure
(with-scope [s]
  (let [visits (mapv #(fork s (visit %)) (range 100000))]
    (reduce + (map deref visits))))
```

**Start tasks that cannot leak.** When `with-scope`, `race` or `with-timeout`
returns, everything that it started has ended, and the `finally` blocks have run.
One failure cancels the rest, and it is the exception that you see.

**Call C without a wrapper or a build step.** This is all it takes to use a
function of a library:

```clojure
(ffi/load-library {:darwin "libsqlite3.dylib" :linux "libsqlite3.so.0"})
(ffi/defcfn open* "sqlite3_open" [:string :pointer] :int)
```

When a function has to be as fast as C, [write it in Coil](HOST.md) next to
your Clojure and `require` it.

**Debug, profile and refactor from your editor, with nothing to install.** The
nREPL server is part of `spool`. It has the ops of cider-nrepl built in: the
debugger that steps through your source, the inspector, tests, tracing, formatting,
references, and values shown in the code. CIDER connects and finds everything there.

**See what your program is doing.** `spool profile` shows where the time goes, as
a table or a flame graph. `spool.inspect-tasks` lists every thread, fiber and `go`
block, what each waits for, and where it was started.

**Find out whether a library works before you try it.** `spool port` reads a
library, from a directory or a Maven coordinate, and lists each use of Java that has
nothing behind it here, with the line, and what to use instead.

The programs of the [tour](examples/tour) show these, a page each.

## Documentation

- [Guide: the REPL, editors, tests, profiling, concurrency and porting](GUIDE.md)
- [Write Coil for Clojure](HOST.md)
- [Run Java classes](JVM.md)
- [Benchmarks, memory and application size](BENCHMARKS.md)
- [Add-on libraries](libs/README.md)

## What is different

Spool follows Clojure 1.12, and the tests of Clojure itself run against it. Many
Java classes that Clojure programs use are here, such as those of `java.io`,
`java.util.concurrent` and `java.time`, but not all of Java. A member that is
missing throws an error with its name; it never returns a wrong value silently.
There is no reflection beyond that, and no Swing or JDBC. The guide tells
[how to port a library](GUIDE.md#port-a-library).

## License

Spool is derived from [Jolt](https://github.com/jolt-lang/jolt) by Dmitri
Sotnikov and contributors. Both are under the Eclipse Public License 2.0. See
[LICENSE](LICENSE) and [NOTICE](NOTICE).
