"""Small, deterministic fixtures for evidence embedded in the benchmark report."""
import io
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools"))
from jvm_diagnostics import CoilLog, HotSpotLog, counters, gc_windows
from jvm_samples import DISPATCH, allocation_contexts, resolver, summarize


class Samples(unittest.TestCase):
    def test_gc_windows(self):
        trace = """Using G1
GC(0) Pause Full (System.gc()) 10M->2M(40M) 3.124ms
Rhino window begin
GC(1) Pause Young (Normal) (G1 Evacuation Pause) 10M->3M(40M) 0.082ms
GC(2) Concurrent Mark Cycle 7.315ms
GC(2) Pause Remark 13M->8M(40M) 1.150ms
Rhino window end
Rhino window begin
Rhino window end
"""
        name, (w, empty) = gc_windows(trace, "jvm", 2)
        self.assertEqual(name, "G1")
        self.assertEqual([event["ns"] for event in w], [82000, 1150000])
        self.assertEqual(empty, [])
        logged = "Coil GC tracing enabled\nRhino window begin\nCoil GC(7) Pause Young 324000ns\nRhino window end\n"
        self.assertEqual(gc_windows(logged, "coil", 1),
                         ("Coil", [[dict(cycle=7, reason="Young", ns=324000)]]))
        for bad in (logged.replace("324000ns", "?"), logged.split("\n", 1)[1],
                    logged.split("Rhino window end")[0], logged + "Rhino window end\n"):
            with self.assertRaises(ValueError):
                gc_windows(bad, "coil", 1)

    def test_exclusive_visits(self):
        report = """    200 Thread_51
    + 200 wait  (in libsystem) + 32  [0x2020]
    200 Thread_52
    + 200 ???  (in <unknown binary>)  [0x1111]
    +   90 ???  (in <unknown binary>)  [0x1200]
    +     30 clj.heap.run-cycle!  (in clj) + 12  [0x4444]
    +   20 ???  (in <unknown binary>)  [0x7777]
Total number in stack
"""
        trace = (f"JVM method ab 0100 {DISPATCH} ()V\nJVM installed ab 1 1100 256\n"
                 f"optimized {DISPATCH} 256 bytes at 1100\nJVM method ac 1200 helper.read (I)V\n"
                 "direct helper.read 128 bytes at 1200\n")
        counts = summarize("coil", report, trace, CoilLog(trace))
        self.assertEqual((counts["total"], counts["dispatch"], counts["unassigned"]), (200, 90, 20))
        self.assertEqual(counts["methods"][1], dict(name="helper.read", descriptor="(I)V", tier="direct", hits=60))
        self.assertEqual(counts["native"], [dict(name="clj.heap.run-cycle!", image="clj", hits=30)])
        with self.assertRaises(ValueError):
            summarize("coil", report.replace("30 clj.", "91 clj."), trace, CoilLog(trace))

    def test_overlapping_ranges(self):
        find = resolver([(0, 40, "one", "c2"), (5, 10, "two", "c1"), (40, 80, "three", "c2")])
        self.assertIsNone(find(6))
        self.assertEqual(find(10), ("one", "c2"))
        self.assertEqual(find(40), ("three", "c2"))
        self.assertIsNone(find(80))


class Compilers(unittest.TestCase):
    def test_installed_code_and_cumulative_guards(self):
        trace = """JVM method ab 0810 Test.run ()V
JVM method ac 0910 Test.run (I)V
JVM plan ab 1
guard Test.run 1 calc 5 10 5
JVM end-plan ab 1
JVM installed ab 1 1210 48
JVM plan ab 2
primitive call Test.calc in Test.run at bytecode 1
expand Test.calc in Test.run at bytecode 1
monitor call Test.calc in Test.run at bytecode 1
fold static Test.CONSTANT in Test.run at bytecode 3
provider field java.util.Locale.ROOT in Test.run at bytecode 7
keep factory Test.run Test.inner (F)V 3 Test.read (I)I 6 Test.make (I)LTest$Value;
fresh receiver Test$Child in Test.run at bytecode 19
member receiver Test$Child in Test.run at bytecode 38
mixed string java.lang.CharSequence.length in Test.run at bytecode 39
inside Test.run at call 30 from Test.factory at bytecode 12 fresh receiver Test$Parent
inside Test.run at call 30 from Test.factory at bytecode 3 fold static Test.KEY
scalar object fixture.Direct in Test.run at bytecode 14
JVM allocation fields fixture.Direct Test.run ()V 14
local deque java.util.ArrayDeque in Test.run at bytecode 20
JVM allocation stack java.util.ArrayDeque Test.run ()V 20
inside Test.run at call 30 from Test.factory at bytecode 6 scalar object fixture.Indirect
JVM allocation fields fixture.Indirect Test.factory (I)LTest; 6 Test.wrapper (I)I 5 Test.run ()V 30
JVM allocation escape fixture.Direct Test.run ()V 42
JVM layout thread 104 [B Test.build ()[B 12 Test.run ()V 47 length 32
JVM layout runtime 80 fixture.Data Test.run ()V 56
copy budget Test.run sites 3 of 32 bytes 28 of 150 analyses 6 of 96
copy reuse Test.run removed 2 bytes 15 added 1
copy lengths 1 2 in Test.run at bytecode 51
dispatch 4 classes in Test.run at bytecode 57 first Test.Child
JVM end-plan ab 2
JVM plan ac 1
primitive call Test.other in Test.run at bytecode 2
JVM end-plan ac 1
JVM installed ac 1 1310 60
JVM installed ab 2 1230 32
JVM retired ac
JVM plan ab 3
primitive call Test.pending in Test.run at bytecode 3
JVM end-plan ab 3
guard Test.run 1 calc 5 12 0
"""
        compiled = CoilLog(trace)
        self.assertNotIn(("Test.run", "(I)V"), compiled.active)
        with self.assertRaises(ValueError):
            compiled.unique("Test.run")
        d = compiled.evidence(("Test.run", "()V"))
        self.assertEqual(d["compilations"], 2)
        self.assertEqual(counters(trace, "Test.run")["guards"],
                         [dict(method="calc", call=1, bci=5, count=22, misses=5)])
        self.assertEqual(d["primitive_calls"], [dict(callee="Test.calc", bci=1)])
        self.assertEqual(d["monitor_calls"], [dict(callee="Test.calc", bci=1)])
        self.assertIn(dict(action="expand", whole=False, callee="Test.calc", bci=1, monitor=True), d["sites"])
        self.assertEqual(d["folded"], [dict(field="Test.CONSTANT", bci=3)])
        self.assertEqual(d["provider_fields"], [dict(field="java.util.Locale.ROOT", bci=7)])
        self.assertEqual(d["kept_factories"], [
            dict(caller="Test.inner", caller_descriptor="(F)V", call=3, helper="Test.read", descriptor="(I)I",
                 bci=6, factory="Test.make", factory_descriptor="(I)LTest$Value;")])
        self.assertEqual(d["fresh_receivers"], [dict(type="Test$Child", bci=19)])
        self.assertEqual(d["member_receivers"], [dict(type="Test$Child", bci=38)])
        self.assertIn(dict(action="mixed string", whole=False, callee="java.lang.CharSequence.length", bci=39),
                      d["sites"])
        self.assertIn(dict(action="fresh receiver", callee="Test$Parent", caller="Test.factory", bci=12, call=30),
                      d["inside"])
        self.assertIn(dict(action="fold static", callee="Test.KEY", caller="Test.factory", bci=3, call=30), d["inside"])
        self.assertEqual(d["scalar_objects"][-1]["frames"],
                         [dict(method="Test.run", descriptor="()V", bci=30),
                          dict(method="Test.wrapper", descriptor="(I)I", bci=5),
                          dict(method="Test.factory", descriptor="(I)LTest;", bci=6)])
        self.assertEqual(d["materializations"][0]["bci"], 42)
        self.assertEqual(d["fixed_layouts"], [
            dict(allocator="thread", type="[B", bytes=104, length=32, frames=[
                dict(method="Test.run", descriptor="()V", bci=47), dict(method="Test.build", descriptor="()[B", bci=12)]),
            dict(allocator="runtime", type="fixture.Data", bytes=80, frames=[dict(method="Test.run", descriptor="()V", bci=56)])])
        self.assertEqual(d["dispatch"][0]["first_owner"], "Test.Child")
        self.assertEqual(d["copy_budget"]["analyses"], 6)
        self.assertEqual(d["copy_budget"]["removed"], 2)
        self.assertEqual(d["copy_budget"]["saved_bytes"], 15)
        self.assertEqual(d["copy_budget"]["added"], 1)
        with self.assertRaises(ValueError):
            CoilLog(trace.replace("28 of 150", "151 of 150")).evidence(("Test.run", "()V"))
        self.assertEqual(d["copy_lengths"], [dict(first=1, second=2, bci=51)])
        self.assertEqual([{k: v for k, v in s.items() if k != "frames"} for s in d["scalar_objects"]],
                         [dict(type="fixture.Direct", method="Test.run", call=None, bci=14, strategy="fields"),
                          dict(type="java.util.ArrayDeque", method="Test.run", call=None, bci=20, strategy="stack"),
                          dict(type="fixture.Indirect", method="Test.factory", call=30, bci=6, strategy="fields")])

    def test_allocation_contexts(self):
        outer = dict(method="A.run", descriptor="()V", bci=16)
        inner = dict(method="B.create", descriptor="(D)V", bci=2)
        leaf = dict(method="java.lang.Double.valueOf", descriptor="(D)Ljava/lang/Double;", bci=0)
        kind = "java.lang.Double"
        coil = [dict(type=kind, frames=[inner], strategy="deferred")]
        c2 = [dict(type=kind, frames=[outer, inner, leaf]), dict(type=kind, frames=[inner, leaf]),
              dict(type=kind, frames=[dict(inner, descriptor="(I)V"), leaf]),
              dict(type=kind, frames=[outer, dict(inner, bci=5), leaf])]
        rows = allocation_contexts(coil, c2)
        self.assertEqual(len(rows), 4)
        common = next(r for r in rows if r["coil"])
        self.assertEqual(common["jvm"], [c2[1]])
        self.assertEqual(len(common["related"]), 1)
        self.assertEqual(rows[common["related"][0]]["jvm"], [c2[0]])

    def test_nested_calls_and_executed_traps(self):
        log = io.StringIO("""<hotspot_log>
          <tty>
            <nmethod compiler="c2" compile_id="2" method="Test run ()V" size="340" bytes="15"
                     insts_offset="88" stub_offset="216"/>
            <nmethod compiler="c2" compile_id="3" method="Test run ()V"/>
            <make_not_entrant compile_id="3"/>
            <uncommon_trap compile_id="2" reason="class_check"/>
          </tty>
          <task compile_id="2">
            <klass id="8" name="Test"/>
            <type id="9" name="void"/>
            <klass id="10" name="[Ljava.lang.String;"/>
            <type id="11" name="boolean"/>
            <method id="1" holder="8" name="run" return="9"/>
            <method id="2" holder="8" name="middle" arguments="8 10" return="11"/>
            <method id="3" holder="8" name="child" return="9"/>
            <parse method="1">
              <bc bci="4"/><call method="2"/><inline_success reason="hot"/>
              <parse method="2">
                <bc bci="6"/><call method="3"/><inline_fail reason="too big"/>
                <uncommon_trap reason="null_check"/>
              </parse>
            </parse>
            <late_inline method="3"><jvms method="2" bci="6"/><jvms method="1" bci="4"/></late_inline>
            <parse method="3"/>
            <eliminate_allocation type="8"><jvms method="2" bci="1"/><jvms method="1" bci="4"/></eliminate_allocation>
            <task_done success="1"/>
          </task>
        </hotspot_log>""")
        d = HotSpotLog(log).evidence(("Test.run", "()V"))
        self.assertEqual(d["runtime_traps"], {"class_check": 1})
        self.assertEqual(d["code_bytes"], 128)
        self.assertEqual(d["eliminated"][0]["frames"][0]["method"], "Test.run")
        self.assertEqual(d["eliminated"][0]["frames"][1]["descriptor"], "(LTest;[Ljava/lang/String;)Z")
        self.assertEqual(d["sites"][1], dict(caller="Test.middle", callee="Test.child", bci=6,
                                             path=[dict(method="Test.run", bci=4)],
                                             action="inline", reason="late inline"))


if __name__ == "__main__":
    unittest.main()
