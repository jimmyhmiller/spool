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

Tools are installed once and then run anywhere. Spool and the Clojure CLI share them:

```sh
spool -Ttools install io.github.seancorfield/deps-new '{:git/tag "v0.8.0"}' :as new
spool -Tnew app :name me/app
spool -Ttools list             # also install-latest, show and remove
```

`-Sforce` resolves again, `-Srepro` leaves out your own `deps.edn`, and `-Sdeps`
adds to the one of the project. `SPOOL_OFFLINE=1` uses only what has been
downloaded. The users, passwords (also encrypted ones) and mirrors of
`~/.m2/settings.xml` count for the repositories of `:mvn/repos` with the same names.
A `-SNAPSHOT` version is looked for again once a day, or with `-Sforce`.

`-X:deps` asks about dependencies:

```sh
spool -X:deps find-versions :lib org.clojure/data.csv :n 3
spool -X:deps list             # also tree, aliases and git-resolve-tags
spool -X:deps help/doc         # what each takes
```

At the REPL, `(add-lib 'org.clojure/data.csv)` gets the newest release of a library,
and `(sync-deps)` what you have added to `deps.edn` since you started.

## HTTP

`slurp`, `clojure.java.io` and `java.net.URL` read http and https addresses. The
libraries `babashka.http-client` and `clj-http-lite` work unchanged, as Spool has
`java.net.http.HttpClient` and `java.net.HttpURLConnection`. Certificates are checked
against those of the system, through its OpenSSL.

```clojure
(require '[babashka.http-client :as http])
(:body (http/get "https://clojure.org"))
```

`spool.http/request` is what they are made of. It answers with a stream and uses
connections again. It speaks HTTP/1.1, and has no web sockets or client
certificates. The client of `java.net.http` keeps cookies in a `java.net.CookieManager`.
An executable has HTTP in it if the program contains an address. If all of them come
from outside, add `(require 'spool.java.http-connection)`.

## Databases

`next.jdbc` works unchanged with SQLite and PostgreSQL. Spool has `java.sql` and both
drivers in it, so a project needs no jar for them:

```clojure
(require '[next.jdbc :as jdbc])
(def db (jdbc/get-datasource {:dbtype "sqlite" :dbname "app.db"}))
(jdbc/execute! db ["create table note (id integer primary key, body text)"])
(jdbc/execute-one! db ["insert into note (body) values (?)" "hello"] {:return-keys true})
(def pg (jdbc/get-datasource {:dbtype "postgresql" :dbname "app" :user "me" :password "secret"}))
```

SQLite is the library of the system, `libsqlite3`, which most systems have. The driver
for PostgreSQL is written in Clojure and speaks the server's protocol itself, with TLS,
SCRAM passwords, prepared statements, batches, `COPY` with `CopyManager`, `org.postgresql.util.PGobject`, arrays
and `LISTEN`. The rows of a query come at once, or in parts inside of
a transaction with a `:fetch-size`, as on a JVM. Other drivers are Java classes, which
Spool cannot load, but a driver in Clojure can register itself with
`java.sql.DriverManager`.

A pool of connections comes with it, under the names of HikariCP, which is Java as well.
`next.jdbc.connection/->pool` and `component` take it as they take the original:

```clojure
(import 'com.zaxxer.hikari.HikariDataSource)
(def pool (next.jdbc.connection/->pool HikariDataSource {:dbtype "postgresql" :dbname "app" :maximumPoolSize 5}))
```

## Encryption

`javax.crypto` has `Mac` with the HMACs of MD5 and SHA, `Cipher` with AES in its usual
modes, ChaCha20-Poly1305 and RSA, `KeyGenerator`, and PBKDF2 in `SecretKeyFactory`.
`java.security` has key pairs, `KeyFactory` and `Signature` for RSA, for the curves
P-256, P-384, P-521 and secp256k1, and for Ed25519 and Ed448. `KeyAgreement` does ECDH
and X25519. The work is done by the system's OpenSSL.

`buddy-sign` works with these, for tokens signed with a password or with keys:

```clojure
(require '[buddy.sign.jwt :as jwt])
(def pair (.generateKeyPair (java.security.KeyPairGenerator/getInstance "Ed25519")))
(def token (jwt/sign {:user 1} (.getPrivate pair) {:alg :eddsa}))
(jwt/unsign token (.getPublic pair) {:alg :eddsa})   ; {:user 1}
```

Certificates and key stores are missing, and say so.

## JSON

`clojure.data.json`, `cheshire` and `jsonista` come with Spool, written for it, so they
need no Jackson and start at once. A project names them in its `deps.edn` as ever.
Encoders of `cheshire.generate/add-encoder` get a generator with the methods of
Jackson's. Its binary formats, Smile and CBOR, are missing.

## XML

`clojure.xml` and `org.clojure/data.xml` work, as Spool has the SAX parser, the
`javax.xml.stream` reader and writer, and the `Transformer` that writes documents with
indentation. There are no style sheets, schemas or DOM.

## Dates and times

Spool has `java.time`: local dates and times, zones, offsets, clocks, durations,
periods, formatters and their builder, and the fields of weeks and quarters. It is
compiled into Spool, so a script that uses it starts at once.

```clojure
(import '(java.time ZonedDateTime ZoneId) 'java.time.format.DateTimeFormatter)
(-> (ZonedDateTime/parse "2024-03-09T02:30:15-05:00[America/New_York]")
    (.withZoneSameInstant (ZoneId/of "Asia/Tokyo"))
    (.format (DateTimeFormatter/ofPattern "EEEE d MMMM uuuu, HH:mm zzz")))
```

The rules of the zones come from `/usr/share/zoneinfo`, and the names of months, days
and zones from the ICU of the system. Names and localized styles can therefore differ a
little from those of a JVM, which has its own copies. The calendars of
`java.time.chrono` are not there, apart from the one of ISO.

## The REPL

`spool` in a terminal edits entries of several lines, completes names, shows
documentation, keeps a history, and lays values out for the width of the window.
^C stops an evaluation, and the REPL goes on. If the input is not a terminal, it is
the plain REPL of `clojure.main`.

`spool doc NAME` explains a function, macro or namespace from the shell.

`(source map)` prints the code that runs. The functions of `clojure.core` that are written
in Coil show that, and an editor goes there, too:

```clojure
(source swap!)                                    ; (defn swap :cc ...
(require '[spool.ide.clojuredocs :as docs])
(docs/examples 'reduce)                           ; from ClojureDocs, downloaded once
```

A program that ends with an error prints its message, the place, and the stack with the
names of the program's functions. The exit code is 1.

```
Execution error (ArithmeticException) at user/half (a.clj:1).
Divide by zero

Stack:
  user/half   a.clj:1
  user/go     a.clj:2
```

`(System/console)` reads lines and passwords, without showing these, from the terminal.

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
| look into a value | `cider-inspect`, and there statistics of a collection |
| read examples | `cider-clojuredocs` |
| reload what changed | `cider-ns-refresh` |

The debugger also steps through methods of `deftype`, `reify` and `proxy`, and
through code on other threads. `#dbg ^{:break/when (> n 10)}` stops only when the
condition holds. Every connection debugs for itself, so that two people
or two editors on one server do not get each other's steps.

References are read from the sources of the loaded namespaces. They include uses in
macros and in functions whose code was inlined, and leave out locals with the
same name.

Conjure and Calva use the same server.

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

Metrics libraries that report to JMX work, and `clojure.java.jmx` reads what they
register in the process. Tools on a JVM cannot connect to it.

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

A few things are different from a JVM, and a library can notice them:

- `(int 1)`, `(short 1)` and `(byte 1)` check the range, and then are a `Long` like
  every other integer. `(instance? Integer (int 1))` is false. An array of `int` is
  one, and gives out a `Long` too.
- A character is a whole Unicode character. `(count "a😀b")` is 3, and `reverse`,
  `subs` and `seq` never cut one in two. A JVM counts UTF-16 units, and says 4.
- A Java class cannot be loaded, so a library that is partly in Java needs those
  classes from Spool or from a dependency. `:spool/provides` in the `deps.edn` of a
  library names the namespaces that define them.
- Macros can write `deftype*` and rewrite what `deftype` expands to. `defrecord` and
  `reify` do not expand to `deftype*` and `reify*`.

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
- **A class that must have a certain name.** `gen-class` makes it, with its
  constructors, state and static methods, as soon as the form is read: nothing has to
  be compiled first. Only `:exposes`, for protected fields, is missing, and says so.
  `clj.jvm` gives a name to a type written in Clojure or Coil.
- **A program.** Run it with `spool.process` or `clojure.java.shell`.
- **Class files, when nothing else will do.** Spool can also [compile
  those](JVM.md).
