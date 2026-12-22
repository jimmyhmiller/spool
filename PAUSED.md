# Paused on 22 December 2026

Work on `best-clojure` stopped because the Mac was about to be turned off. Delete this file when the work goes on.
Goal: make Spool the best way to use Clojure (support, concurrency, REPL and editors, porting, documentation). Port things instead of chasing the JVM.

## State
- Last good commit: "Compare the whole output of the scopes example" (after 1b26138). `test-aot`, `test-host` and both versions of CIDER passed for the work in 1b26138; `test-core-async` last passed at e8a7c15.
- The WIP commit after it changes how the nREPL server prints (`stdlib/spool/nrepl.clj`): the printers that editors name (`cider.nrepl.pprint/*`, `nrepl.util.print/pr`), a quota that stops printing midway, and streaming in parts. The names and options work.
- **`tests/aot/nrepl-server.clj` fails in the WIP commit** with a read timeout, at the new check that prints `(range)` with a quota.

## Next: print long values as they are made
The cause is in the core. `print-method`, `pr` and `prn` build the whole text before they write any, so `(prn (range))` shows nothing and fills memory. `clojure.pprint` is not affected. Planned fix in `src/rt/print.coil`, not started:
1. Give `Style` a target writer, 0 when the text is wanted whole (`pr-str`, `str`).
2. In the loop of `emit-coll!`, when there is a target and the builder has more than some kilobytes, `append!` them to the target, check for `v/FAIL`, and empty the builder.
3. Pass the writer from `__pr-to`, `__pr-out` and `__print-out`. Shorter values must still go out in one piece.
4. Check with `build/inf.clj` (untracked; arguments range, vec, lazy, map, pr, pprint) and `build/pr.clj`, then all suites. The branch `conformance` also changes `print.coil`, in other places.

## After that
- The branch `conformance` in `.worktrees/conformance`: see its `PAUSED.md`. Review, merge, `make seed`, run all suites, then remove that worktree.
- Missing namespaces to check: clojure.test.junit, clojure.test.tap, clojure.java.basis, clojure.repl.deps, clojure.tools.deps.interop, clojure.parallel.
- `ZoneId/systemDefault` is missing (data.json uses it), and the advice of `spool port` for it is poor.
- Add pretty printing to `tests/editors/cider.el`: that check never asked for it, so it missed that the printers did not work.
- Calva and Conjure have not been run. Every op of theirs is there but the ClojureDocs ones and shadow-cljs's.
- Not run since Spool compiles itself: `test-jvm`, `test-cljs`, heap tests. Last full run of everything at the end.
- Pad `spool`, cell `tools`, describes the new tools. The older cells still use the old name and paths.
