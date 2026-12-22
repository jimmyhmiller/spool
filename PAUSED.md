# Paused work on conformance

Delete this file before merging. The commit it came with DOES NOT BUILD.

## State of the build
- `make` stops at src/compiler/namespace.coil:255: `utf/push-str!` does not exist in clj.utf. In `warn!`, use the `push-str!` of coil.string (add it to the `:use` list of that import). Later errors may follow; nothing after it was compiled.
- `build/spool` and `bootstrap/spool.ir` (equal to build/seed.ir) are from 15:19, before the edits listed under "Half done". Run `make`, then `make seed`; the kernel .clj files need the new host functions `defining!` and `lib-loaded!` (`lib-loaded!` was built already).

## Finished, built, and in bootstrap/spool.ir
- Typed fields of records and types are converted and checked; reader constructor literals `#a.B[..]` / `#a.B{..}`; compare of vector-of; BigInt ranges; nth of a Matcher; java.util.Map members of maps and records; AbstractMethodError; class graph; metadata of Vars printed with *print-meta*.
- Protocols: `extend`/`extend-type` replace the earlier extension; "is not a protocol"; "already directly implements"; methods not in the interfaces are refused by deftype, defrecord and reify; `:tag` and metadata in `:sigs`.
- `ns` marks its namespace as loaded, a failed load unmarks it; `empty?` of transients.

## The two protocol points of the coordinator
1. `:on` / `:on-interface`: done in src/rt/types.coil (`make-protocol`, `protocol-class!`), and the comment above defprotocol in core/clojure/core/30-macros.clj is updated. Tests in tests/aot are NOT written.
2. `(supers R)` with both user.P and user/P: done, `alias?` in src/compiler/signatures.coil leaves out names with "/". `isa?`, `ancestors`, `bases` and `parents` still have to be checked for it, and tests are NOT written.

## Half done (edited, never compiled or run)
- src/compiler/namespace.coil: Clojure's "WARNING: x already refers to ..." and "REJECTED: ..." (`referred`, `replacing!`, `defining!`, `refer-var!`), the methods of clojure.lang.Namespace (`member`), and refer! no longer refers classes and hidden names of a namespace. Clojure 1.12 replaces a referred Var of another namespace with a warning; Spool threw.
- core/spool/analyzer.clj calls `spool.host/defining!` before a def (three places).
- src/rt/interop.coil sends Namespace methods to it; src/host/vars.coil: `.bindRoot` clears :macro; core/clojure/core/50-io.clj: print-initialized is dynamic.
- When it builds: compare q12.clj with JVM Clojure 1.12, and look for new warnings when stdlib namespaces load or are built (add `:refer-clojure :exclude` there).

## Last checks
- After the 15:19 build: suite 10390 pass, 6 fail, 0 error (byte, int, short 1 each, num 2, vec 1). Clojure's own tests: 68 namespaces, 19213 pass, 51 fail, 84 error, 23 not clean.
- `make test-aot` and `make -s corpus` were last run at commit 84f7ca7, not since: test-aot passed, corpus 8517/8621. Ids failing there that did not fail before, all where the corpus disagrees with JVM Clojure: 1004 2673 2674 2808 2811 2812 4065-4068 4452 4475 4481 4604 4607-4611 4888 6569.
- Benchmarks were last run at 84f7ca7 too: within about 1% of the base, except startup +2%, keyword +6%, multimethod +3%.

## Next steps
1. Make it build, `make seed`, rerun both suites. ns-libs fails in a batch only because `(refer 'clojure.core :rename ..)` in errors.clj referred core's class Vars; the refer! change should fix it.
2. Tests in tests/aot for the two protocol points, typed fields, extension replacement, constructor literals.
3. test-aot, corpus, benchmark (records with ^long/^double fields and ranges changed), then a milestone commit.
4. Other failures of Clojure's tests: compilation (`set!` of a method call or static field), reflect (field-descriptor->class-symbol and others), java-interop (load: `instance?` arity in a macro), method-thunks and param-tags (`Class/.method` must cast its target; bad method names; Instant.atOffset), main (renumbering-read), rt (reflection warnings), vectors (.index of an rseq), protocols, reader (Calendar and Timestamp), data-structures (class of struct maps), clearing. Missing names: clojure.test.junit, clojure.test.tap, clojure.java.basis, clojure.uuid, clojure.repl/{set-break-handler!,thread-stopper}, clojure.core.reducers/{fjtask,pool}. Print-dup of BigInteger. Check that transducers does not hang.
5. A reason for each remaining clojure.test-clojure entry in tests/conformance/known-failures.txt.
6. Part 3, not begun: strings indexed by UTF-16 units; `(vec (eduction (halt-when ..) ..))`; `(coll? (eduction ..))` false; `(pos? nil)` NullPointerException; `(aget ^objects (int-array 1) 0)` ClassCastException.
7. Remove the unused pprint hooks in src/rt/print.coil (`__set-pprint-write-hook!`, `__with-pprint-routing`, `hook`, `route`, `routed`).

Helper scripts and probes (q*.clj, with JVM output in q*.j) are in build/pause-helpers, which git ignores.
