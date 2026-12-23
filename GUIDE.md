# Guide to Spool

`spool help` lists the commands. Each reads the `deps.edn` of the directory it is
run in, with `:paths`, `:deps` from Maven, git or a local directory, and `:aliases`.

## Start a project

```sh
spool new hello
cd hello
spool -m hello.core
spool test
spool build --no-jit -m hello.core -o hello
```

`--no-jit` leaves the compiler out of the executable. Without it the program is
about twice as large, and can use `eval` and `load-file`.

## Libraries

Spool downloads what `deps.edn` names, from Maven Central, Clojars, your
`:mvn/repos` and git. It needs no JVM for that, only OpenSSL or `curl`, and `git`
for git libraries. The files go to `~/.m2/repository`, which the Clojure CLI also
uses, and the classpath has the same order as there.

The options are those of `clojure`:

```sh
spool -P                       # only download
spool -Stree                   # what needs what
spool -M:alias args            # the :main-opts of an alias
spool -X:test                  # its :exec-fn
spool -T:build jar :version 1  # a function of a tool, without the project
```

`-Sforce` resolves again, `-Srepro` leaves out your own `deps.edn`, and `-Sdeps`
adds to the one of the project. `SPOOL_OFFLINE=1` uses only what has been
downloaded. Repositories that ask for a password don't work yet.

At the REPL, `(add-lib 'org.clojure/data.csv)` gets the newest release of a library,
and `(sync-deps)` what you have added to `deps.edn` since you started.

## The REPL

`spool` in a terminal edits entries of several lines, completes names, shows
documentation, keeps a history, and lays values out for the width of the window.
^C stops an evaluation, and the REPL goes on. If the input is not a terminal, it is
the plain REPL of `clojure.main`.

`spool doc NAME` explains a function, macro or namespace from the shell.

## Editors

`spool nrepl` starts a server and writes `.nrepl-port`, which editors look for. In
Emacs, `M-x cider-connect` is all. No middleware or dependency has to be added.

| To | In CIDER |
|---|---|
| step through a function | `C-u C-M-x`, or put `#dbg` before a form |
| stop only at one form | `#break` |
| stop where something throws | `#dbgexn` or `#exn` |
| see values in the source as code runs | `cider-enlighten-mode`, or `#light` before a form |
| find who uses a function | `cider-xref-fn-refs` |
| find who implements a protocol | `cider-who-implements` |
| look into a value | `cider-inspect` |
| reload what changed | `cider-ns-refresh` |

The debugger also steps through methods of `deftype`, `reify` and `proxy`, and
through code on other threads. `#dbg ^{:break/when (> n 10)}` stops only when the
condition holds. Every connection debugs for itself, so that two people
or two editors on one server do not get each other's steps.

References are read from the sources of the loaded namespaces. They include uses in
macros and in functions whose code was inlined, and leave out locals with the
same name.

`cider/spec-example` makes its examples with `org.clojure/test.check`, which the
project has to have as a dependency.

## Tests and formatting

```sh
spool test                         # all tests of the project
spool test hello.core-test/greets    # one test
spool test --watch                 # again after each change
spool fmt                          # format the project
spool fmt --check src              # for a build server: fail if something would change
```

A failed test shows what differs between the two values. `spool fmt` formats like
cljfmt.

## See where time goes

```sh
spool profile --flame profile.html -m my.app
```

This looks at the stacks of all threads many times a second, and needs no change to
the program. At the REPL:

```clojure
(require '[spool.profile :as p])
(p/profile {:flame "profile.html"} (work))
```

`{:waiting true}` counts threads that wait, too, which shows what a slow request is
waiting for.

`spool.inspect-tasks` tells what the program is doing now:

```clojure
(require '[spool.inspect-tasks :as t])
(t/tasks)              ; every thread, fiber and go block
(t/task 42)            ; one, with its stack
(t/waited-channels)    ; channels, and who waits for them
```

## Concurrency

Atoms, refs, agents, futures, promises, `pmap`, reducers and all of `core.async`
work as in Clojure. `go` blocks and the tasks of `spool.scope` are fibers. A fiber
that waits, for a channel, a promise, a sleep or a socket, leaves its native thread
to others. So does a `future` or a virtual thread. A foreign call that blocks keeps
its native thread.

`spool.scope` is for tasks that belong together:

```clojure
(require '[spool.scope :refer [with-scope fork race with-timeout pmap-n]])

(with-scope [s]
  (let [user   (fork s (fetch-user id))
        orders (fork s (fetch-orders id))]
    {:user @user :orders @orders}))

(race [#(fetch "a") #(fetch "b")])     ; the first answer; the other is cancelled
(with-timeout 200 (fetch "a"))         ; or a TimeoutException
(pmap-n 20 fetch urls)                 ; at most 20 at a time
```

A cancelled task ends where it waits. Its `finally` blocks run, and `(catch
Throwable ...)` cannot keep it alive. A task that only computes can call
`(spool.fibers/yield)` now and then.

A program has at most 256 native threads. `Executors/newFixedThreadPool` and
`(Thread. f)` use them up. Fibers and futures that wait do not.

## Port a library

```sh
spool port                             # this project
spool port org.clojure/data.json       # a library in ~/.m2/repository
spool port --all path/to/lib.jar       # with uses that do no harm
```

The report has each class or member that is missing, the line that uses it, and
what could take its place. A library can load and still have parts that do
not work, because a missing member throws only when it is reached.

`(set! *warn-on-reflection* true)` and `(set! *unchecked-math* :warn-on-boxed)`
print the warnings that the JVM's compiler prints, with the same words and
positions, so you can find a missing type hint in a library for both without
starting a JVM. A warning about a loop comes once, not once for each time that
the JVM compiles the loop.

Put code for Spool in a `.cljc` file, in a branch of its own. `:spool` comes
before `:clj`, since Spool reads both:

```clojure
(defn now []
  #?(:spool (my.clock/now)
     :clj   (System/currentTimeMillis)))
```

What usually takes the place of Java:

- **A Java library with a C counterpart.** Bind it with `spool.ffi`. The
  [SQLite program](examples/tour/c.clj) of the tour is 50 lines.
- **An inner loop in Java.** Write it [in Coil](HOST.md).
- **A class that must have a certain name.** `clj.jvm` gives one to a type
  written in Clojure or Coil.
- **A program.** Run it with `spool.process` or `clojure.java.shell`.
- **Class files, when nothing else will do.** Spool can also [compile
  those](JVM.md).
