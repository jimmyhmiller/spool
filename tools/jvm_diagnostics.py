"""Evidence from untimed HotSpot and Coil runs of the measured classes."""
import re
import xml.etree.ElementTree as ET
from collections import Counter
from decimal import Decimal

PRIMITIVES = dict(boolean="Z", byte="B", char="C", short="S", int="I", long="J",
                  float="F", double="D", void="V")


def gc_windows(trace, vm, count):
    """Pair stop-the-world events with the checked allocation windows."""
    collector = None
    windows = []
    active = None
    for line in trace.splitlines():
        if vm == "coil" and line == "Coil GC tracing enabled":
            collector = "Coil"
        elif vm == "jvm" and line.startswith("Using "):
            collector = line[6:]
        elif line == "Rhino window begin":
            if active is not None or not collector:
                raise ValueError("Missing GC tracing or nested allocation windows")
            active = []
        elif line == "Rhino window end":
            if active is None:
                raise ValueError("Unmatched allocation window end")
            windows.append(active)
            active = None
        elif active is not None and re.match(r"(?:Coil )?GC\(\d+\) Pause ", line):
            event = re.fullmatch(r"(Coil )?GC\((\d+)\) Pause (.+) (\d+(?:\.\d+)?)(ns|ms)", line)
            if not event or bool(event[1]) != (vm == "coil"):
                raise ValueError(f"Unrecognized GC pause on {vm}: {line}")
            ns = Decimal(event[4]) * (1_000_000 if event[5] == "ms" else 1)
            active.append(dict(cycle=int(event[2]), reason=event[3], ns=int(ns)))
    if active is not None or len(windows) != count:
        raise ValueError(f"Incomplete GC tracing on {vm}")
    return collector, windows


def signature(entry):
    owner, name, desc = entry.get("method").split()
    return owner + "." + name, desc


class HotSpotLog:
    """Resolve active C2 compilations by class, name and JVM descriptor."""

    def __init__(self, log):
        root = ET.parse(log).getroot()
        self.tty = root.find("tty")
        self.tasks = {t.get("compile_id"): t for t in root.iter("task")}
        self.active = {}
        retired = {x.get("compile_id") for x in self.tty.iter("make_not_entrant")}
        for code in self.tty.iter("nmethod"):
            if code.get("compiler") == "c2" and code.get("compile_id") not in retired:
                key = signature(code)
                old = self.active.get(key)
                if old is None or code.get("compile_kind") != "osr" or old.get("compile_kind") == "osr":
                    self.active[key] = code

    def evidence(self, key):
        if key not in self.active:
            raise ValueError(f"No active C2 compilation of {key}")
        code = self.active[key]
        return c2_evidence(self.tty, self.tasks[code.get("compile_id")], code, key[0])


def c2_evidence(tty, task, code, target):
    """Method IDs are local to the task, including in nested parses."""
    cid = code.get("compile_id")
    result = task.find("task_done")
    if result is None or result.get("success") != "1":
        raise ValueError(f"Incomplete C2 compilation of {target}")
    classes = {x.get("id"): x.get("name") for x in task.iter("klass")}
    methods = {x.get("id"): x for x in task.iter("method")}
    names = {mid: classes[x.get("holder")] + "." + x.get("name") for mid, x in methods.items()}
    types = {tid: (name if name.startswith("[") else "L" + name + ";").replace(".", "/")
             for tid, name in classes.items()}
    types.update({t.get("id"): PRIMITIVES[t.get("name")] for t in task.iter("type")})

    def frame(f):
        mid = f.get("method")
        m = methods[mid]
        args = "".join(types[t] for t in m.get("arguments", "").split())
        return dict(method=names[mid], descriptor="(" + args + ")" + types[m.get("return")],
                    bci=int(f.get("bci")))

    entry = task.find("parse").get("method")
    if names[entry] != target:
        raise ValueError(f"Unexpected C2 parse of {names[entry]} for {target}")

    # Each parse has its own bytecode cursor. A virtual call may be
    # followed by a concrete target at the same offset. Keep the target
    # attached to the compiler's decision, not the declared interface.
    decisions = {}

    def visit(parse, path):
        caller, bci, callee = parse.get("method"), None, None
        for event in parse:
            if event.tag == "bc":
                bci, callee = int(event.get("bci")), None
            elif event.tag == "call":
                callee = event.get("method")
            elif event.tag == "parse" and bci is not None:
                visit(event, path + ((caller, bci),))
            elif callee and bci is not None:
                key = (path, caller, bci, callee)
                if event.tag in ("inline_success", "inline_fail"):
                    decisions[key] = ("inline" if event.tag == "inline_success" else "decline",
                                      event.get("reason"))
                elif event.tag == "intrinsic":
                    decisions[key] = ("intrinsic", event.get("id"))

    # A late inline request can fail. Require the corresponding top-level
    # parse before superseding a decision from the initial parse.
    late = None
    for event in task:
        if event.tag == "late_inline":
            late = event
        elif event.tag == "parse":
            path = ()
            if late is not None and late.get("method") == event.get("method"):
                path = tuple((f.get("method"), int(f.get("bci"))) for f in reversed(late.findall("jvms")))
                if path:
                    caller, pc = path[-1]
                    decisions[path[:-1], caller, pc, late.get("method")] = ("inline", "late inline")
            visit(event, path)
            late = None

    sites = [dict(caller=names[parent], bci=pc, callee=names[child], action=action, reason=reason,
                  path=[dict(method=names[mid], bci=offset) for mid, offset in path])
             for (path, parent, pc, child), (action, reason) in decisions.items()]
    eliminated = [dict(type=classes[item.get("type")], frames=[frame(f) for f in reversed(item.findall("jvms"))])
                  for item in task.iter("eliminate_allocation")]
    # Compile-time trap records include guards that never fire. Only
    # events in the tty section record actual uncommon traps at runtime.
    traps = Counter(x.get("reason") for x in tty.iter("uncommon_trap") if x.get("compile_id") == cid)
    return dict(entry="osr" if code.get("compile_kind") == "osr" else "normal", bytecodes=int(code.get("bytes")),
                code_bytes=int(code.get("stub_offset")) - int(code.get("insts_offset")),
                nmethod_bytes=int(code.get("size")), inlined_bytes=int(result.get("inlined_bytes", 0)),
                sites=sites, eliminated=eliminated, runtime_traps=traps)


class CoilLog:
    """Plans can be pending, installed asynchronously or invalidated."""

    events = re.compile(r"^JVM (method|plan|end-plan|installed|retired) ([a-f0-9]+)(.*)$", re.M)

    def __init__(self, trace):
        self.active, self.at, self.counts = {}, {}, Counter()
        names, plans, starts = {}, {}, {}
        for row in self.events.finditer(trace):
            action, handle, data = row.groups()
            if action == "method":
                pc, name, desc = data.split()
                names[handle] = self.at[int(pc, 16)] = (name, desc)
            elif action == "plan":
                starts[handle, data.strip()] = row.end()
            elif action == "end-plan":
                key = handle, data.strip()
                plans[key] = trace[starts.pop(key):row.start()]
            elif action == "retired":
                self.active.pop(names[handle], None)
            else:
                ordinal, pc, size = data.split()
                method = self.at[int(pc, 16)] = names[handle]
                self.counts[method] += 1
                # A permanent generic entry after a receiver miss has
                # no speculative plan. Do not credit it with old copies.
                self.active[method] = (int(size), plans.get((handle, ordinal), ""))

    def unique(self, name):
        matches = {m for m in self.at.values() if m[0] == name}
        if len(matches) != 1:
            raise ValueError(f"Expected one overload for the diagnostic target {name}")
        key = matches.pop()
        if key not in self.active:
            raise ValueError(f"No installed Coil compilation of {key}")
        return key

    def evidence(self, key):
        size, plan = self.active[key]
        return dict(coil_optimized_bytes=size, compilations=self.counts[key],
                    **plan_evidence(plan, key[0]))


def counters(trace, target):
    """Sum actual attempts over the entire diagnostic process."""
    root = re.escape(target)
    totals = {}
    for call, callee, pc, count, misses in re.findall(
            rf"^guard {root} (\d+) (\S+) (-?\d+) (\d+) (\d+)$", trace, re.M):
        if not 0 <= int(misses) <= int(count):
            raise ValueError(f"Inconsistent guard counters in {target} at {call}")
        key = (int(call), callee, int(pc))
        row = totals.setdefault(key, dict(call=key[0], method=callee, bci=key[2], count=0, misses=0))
        row["count"] += int(count)
        row["misses"] += int(misses)
    refreshes = len(re.findall(rf"^reprofile {root} at bytecode ", trace, re.M))
    return dict(guards=list(totals.values()), refreshes=refreshes)


def allocation_paths(trace, target):
    sites, escapes, layouts = [], [], []
    for strategy, layout, size, name, frames, length in re.findall(
            r"^JVM (?:allocation (fields|stack|deferred|escape)|layout (thread|runtime) (\d+)) "
            r"(\S+) (.+?)(?: length (\d+))?$",
            trace, re.M):
        parts = frames.split()
        if not parts or len(parts) % 3:
            raise ValueError(f"Incomplete allocation trace for {name}")
        path = [dict(method=parts[i], descriptor=parts[i+1], bci=int(parts[i+2]))
                for i in range(len(parts) - 3, -1, -3)]
        if path[0]["method"] != target:
            continue
        if layout:
            row = dict(type=name, allocator=layout, bytes=int(size), frames=path)
            if length:
                row["length"] = int(length)
            layouts.append(row)
            continue
        record = dict(type=name, method=path[-1]["method"], call=path[0]["bci"] if len(path) > 1 else None,
                      bci=path[-1]["bci"], strategy=strategy, frames=path)
        (escapes if strategy == "escape" else sites).append(record)
    return sites, escapes, layouts


def plan_evidence(trace, target):
    root = re.escape(target)
    sites = [dict(action="inline" if action.startswith("inline") else action,
                  whole=action == "inline body", callee=callee, bci=int(bci))
             for action, callee, bci in re.findall(
                 rf"^(inline body|inline|expand|mixed string) (\S+) in {root} at bytecode (\d+)$", trace, re.M)]
    decisions = Counter(re.findall(rf": rule (\S+) in {root} site ", trace))
    branches = [dict(bci=int(pc), resume=int(target)) for pc, target in
                re.findall(rf"^split branch in {root} at bytecode (\d+) resumes at (\d+)$", trace, re.M)]
    switches = [dict(bci=int(pc), kept=int(kept), edges=int(edges)) for pc, kept, edges in
                re.findall(rf"^split switch in {root} at bytecode (\d+) kept (\d+) of (\d+) edges$", trace, re.M)]
    direct = [dict(callee=callee, bci=int(pc)) for callee, pc in
              re.findall(rf"^primitive call (\S+) in {root} at bytecode (\d+)$", trace, re.M)]
    monitored = [dict(callee=callee, bci=int(pc)) for callee, pc in
                 re.findall(rf"^monitor call (\S+) in {root} at bytecode (\d+)$", trace, re.M)]
    for site in sites:
        if site["action"] == "expand" and dict(callee=site["callee"], bci=site["bci"]) in monitored:
            site["monitor"] = True
    folded = [dict(field=field, bci=int(pc)) for field, pc in
              re.findall(rf"^fold static (\S+) in {root} at bytecode (\d+)$", trace, re.M)]
    providers = [dict(field=field, bci=int(pc)) for field, pc in
                 re.findall(rf"^provider field (\S+) in {root} at bytecode (\d+)$", trace, re.M)]
    kept = [dict(caller=caller, caller_descriptor=cdesc, call=int(call), helper=helper, descriptor=hdesc,
                 bci=int(bci), factory=factory, factory_descriptor=fdesc)
            for caller, cdesc, call, helper, hdesc, bci, factory, fdesc in re.findall(
                rf"^keep factory {root} (\S+) (\S+) (\d+) (\S+) (\S+) (\d+) (\S+) (\S+)$", trace, re.M)]
    fresh = [dict(type=owner, bci=int(pc)) for owner, pc in
             re.findall(rf"^fresh receiver (\S+) in {root} at bytecode (\d+)$", trace, re.M)]
    members = [dict(type=owner, bci=int(pc)) for owner, pc in
               re.findall(rf"^member receiver (\S+) in {root} at bytecode (\d+)$", trace, re.M)]
    nested = [dict(callee=child, call=int(call), caller=parent, bci=int(pc)) for child, call, parent, pc
              in re.findall(rf"^nested (\S+) in {root} at call (\d+) from (\S+) at bytecode (\d+)$", trace, re.M)]
    inside = [dict(callee=child, call=int(call), caller=parent, bci=int(pc), action=action)
              for call, parent, pc, action, child in re.findall(
                  rf"^inside {root} at call (\d+) from (\S+) at bytecode (\d+) (.+) (\S+)$", trace, re.M)]
    scalars = [dict(method=caller, bci=int(pc)) for caller, pc in
               re.findall(rf"^scalar Double in {root} from (\S+) at bytecode (\d+)$", trace, re.M)]
    objects, escapes, layouts = allocation_paths(trace, target)
    budget = re.search(rf"^copy budget {root} sites (\d+) of (\d+) bytes (\d+) of (\d+) analyses (\d+) of (\d+)$",
                       trace, re.M)
    limits = dict(zip(("sites", "max_sites", "bytes", "max_bytes", "analyses", "max_analyses"),
                      map(int, budget.groups()))) if budget else None
    if limits:
        if any(limits[k] > limits["max_" + k] for k in ("sites", "bytes", "analyses")):
            raise ValueError(f"Exceeded copy budget for {target}")
        reuse = re.search(rf"^copy reuse {root} removed (\d+) bytes (\d+) added (\d+)$", trace, re.M)
        limits.update(zip(("removed", "saved_bytes", "added"), map(int, reuse.groups()) if reuse else (0, 0, 0)))
    lengths = [dict(bci=int(pc), first=int(a), second=int(b)) for a, b, pc in
               re.findall(rf"^copy lengths (\d+) (\d+) in {root} at bytecode (\d+)$", trace, re.M)]
    hoisted = [dict(kind=kind, local=int(slot)) for kind, slot in
               re.findall(rf"^hoist (fields|array|argument) in {root} for local (\d+)$", trace, re.M)]
    dispatch = [dict(classes=int(n), bci=int(pc), first_owner=owner or None) for n, pc, owner in
                re.findall(rf"^dispatch (\d+) classes in {root} at bytecode (\d+)(?: first (\S+))?$", trace, re.M)]
    receivers = [dict(bci=int(pc), classes=[first, second], both_inlined=mode == 'inline')
                 for mode, pc, first, second in
                 re.findall(rf"^(inline|mixed) pair in {root} at bytecode (\d+) for (\S+) and (\S+)$", trace, re.M)]
    return dict(sites=sites, rule_matches=decisions, branches=branches, nested=nested, inside=inside,
                scalar_doubles=scalars, scalar_objects=objects, hoisted=hoisted, dispatch=dispatch, receivers=receivers,
                materializations=escapes, fixed_layouts=layouts, copy_budget=limits, copy_lengths=lengths,
                switches=switches, primitive_calls=direct, folded=folded, fresh_receivers=fresh,
                member_receivers=members, monitor_calls=monitored, provider_fields=providers, kept_factories=kept)
