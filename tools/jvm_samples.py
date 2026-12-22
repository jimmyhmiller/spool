"""Resolve the leaf PCs in a macOS sample report using this process's JIT code ranges."""
import bisect
import re
from collections import Counter
from jvm_diagnostics import signature


THREAD = re.compile(r"^ +(\d+) Thread_\d+")
FRAME = re.compile(r"^([^\w]+?)(\d+) (.+?) +\(in ([^)]+)\).*\[(0x[0-9a-fA-F]+)\]")
COIL = re.compile(r"^(optimized|direct) (\S+) (\d+) bytes at ([0-9a-f]+)$", re.M)
PACKAGE = "org.mozilla.javascript."
DISPATCH = PACKAGE + "Interpreter.interpretLoop"


def native_ranges(vm, trace, log):
    if vm == "spool":
        for tier, method, size, pc in COIL.findall(trace):
            start = int(pc, 16)
            name, desc = log.at.get(start, (method, ""))
            if name != method:
                raise ValueError(f"Spool code map mismatch for {name} and {method}")
            yield start, start + int(size), name, tier, desc
    else:
        for entry in log.tty.iter("nmethod"):
            if entry.get("compiler") not in ("c1", "c2"):
                continue
            start = int(entry.get("address"), 16)
            name, desc = signature(entry)
            yield (start + int(entry.get("insts_offset")), start + int(entry.get("stub_offset")),
                   name, entry.get("compiler"), desc)


def resolver(ranges):
    # A sample report has no timestamp for an individual hit. Do not
    # credit a method if two code blobs owned the same PC in this run.
    entries = sorted(ranges)
    starts = [row[0] for row in entries]
    ends = []
    for _, end, *_ in entries:
        ends.append(max(end, ends[-1] if ends else 0))

    def lookup(pc):
        i = bisect.bisect_right(starts, pc) - 1
        result = None
        while i >= 0 and pc < ends[i]:
            if pc < entries[i][1]:
                if result is not None and result != entries[i][2:]:
                    return None
                result = entries[i][2:]
            i -= 1
        return result

    return lookup


def thread_samples(report):
    """Convert inclusive call-tree weights to exclusive leaf counts."""
    threads = []
    stack = []
    for line in report.splitlines():
        if line.startswith("Total number in stack"):
            break
        header = THREAD.match(line)
        if header:
            frames = []
            threads.append((int(header[1]), frames))
            stack.clear()
        elif threads and (match := FRAME.match(line)):
            depth, count, pc = len(match[1]), int(match[2]), int(match[5], 16)
            while stack and stack[-1][0] >= depth:
                stack.pop()
            if stack:
                stack[-1][1] -= count
            row = [depth, count, pc, match[3], match[4]]
            stack.append(row)
            frames.append(row)
    return threads


def summarize(vm, report, trace, log):
    lookup = resolver(native_ranges(vm, trace, log))
    threads = []
    for total, frames in thread_samples(report):
        hits, native = Counter(), Counter()
        for _, count, pc, symbol, image in frames:
            if count < 0:
                raise ValueError("A sampled frame contains more children than visits")
            if count and (site := lookup(pc)):
                hits[site] += count
            elif count and symbol != "???" and image != "<unknown binary>":
                native[symbol, image] += count
        rhino = sum(n for (name, _, _), n in hits.items() if name.startswith(PACKAGE))
        if rhino:
            if sum(row[1] for row in frames) != total:
                raise ValueError(f"Incomplete call tree for the {vm} execution thread")
            threads.append((rhino, total, hits, native))
    threads.sort(key=lambda row: row[0], reverse=True)
    if not threads or (len(threads) > 1 and threads[1][0] * 4 >= threads[0][0]):
        raise ValueError(f"Could not identify the Rhino execution thread for {vm}")
    rhino, total, hits, native = threads[0]
    other = total - sum(hits.values()) - sum(native.values())
    if total < 100 or rhino < 10 or other < 0:
        raise ValueError(f"Incomplete {vm} sample with {rhino} Rhino hits in {total} observations")
    return dict(total=total, rhino=rhino, unassigned=other,
                dispatch=sum(n for (name, _, _), n in hits.items() if name == DISPATCH),
                native=[dict(name=name, image=image, hits=n) for (name, image), n in native.most_common()],
                methods=[dict(name=method, tier=tier, descriptor=desc, hits=n)
                         for (method, tier, desc), n in hits.most_common()])


def allocation_contexts(spool_sites, c2_sites):
    """Compare paths even when only one VM inlined the containing method.

    Double.valueOf is an intrinsic in Spool. HotSpot can instead copy
    the JDK factory and eliminate its new. Compare the actual invocation
    offset, keeping the complete C2 record for inspection.
    """
    rows = {}
    for vm, sites in (("spool", spool_sites), ("jvm", c2_sites)):
        for site in sites:
            frames = site["frames"]
            if not frames:
                raise ValueError("Missing allocation context")
            path = tuple((f["method"], f["descriptor"], f["bci"]) for f in frames)
            if (vm == "jvm" and site["type"] == "java.lang.Double" and len(path) > 1 and
                    path[-1] == ("java.lang.Double.valueOf", "(D)Ljava/lang/Double;", 0)):
                path = path[:-1]
            key = site["type"], path
            row = rows.setdefault(key, dict(type=site["type"], frames=frames[:len(path)], spool=[], jvm=[]))
            row[vm].append(site)
    keys = sorted(rows)
    for kind, path in keys:
        row = rows[kind, path]
        # Never infer a match from just a shared leaf or two same-named
        # overloads. One entire path must occur within the other one.
        row["related"] = [i for i, (other, candidate) in enumerate(keys)
                          if kind == other and len(path) != len(candidate)
                          and path[-len(candidate):] == candidate[-len(path):]
                          and any(row[a] and rows[other, candidate][b]
                                  for a, b in (("spool", "jvm"), ("jvm", "spool")))]
    return [rows[key] for key in keys]


def compiled_methods(samples, spool, hotspot):
    """Compare the same overload for helper decisions. Allocation paths
    can also lead through a caller compiled separately by only one VM."""
    hits = {}
    for vm in ("spool", "jvm"):
        by_method = Counter()
        for row in samples[vm]["methods"]:
            by_method[row["name"], row["descriptor"]] += row["hits"]
        hits[vm] = by_method
    helpers, objects, eliminated = [], [], []
    for key in sorted(spool.active.keys() | hotspot.active.keys()):
        name, desc = key
        if not name.startswith(PACKAGE):
            continue
        ours = spool.evidence(key) if key in spool.active else None
        c2 = hotspot.evidence(key) if key in hotspot.active else None
        if ours:
            objects.extend(ours["scalar_objects"])
        if c2:
            eliminated.extend(c2["eliminated"])
        if not ours or not c2 or name == DISPATCH:
            continue
        counts = {vm: rows[key] for vm, rows in hits.items()}
        # A method that was inlined into its callers may never be sampled
        # by itself. Keep matching compilations that explain allocations.
        if (any(counts.values()) or ours["scalar_objects"] or ours["fixed_layouts"] or
                ours["kept_factories"] or c2["eliminated"]):
            helpers.append(dict(name=name, descriptor=desc, hits=counts, spool=ours, c2=c2))
    helpers.sort(key=lambda h: -sum(n / samples[v]["total"] for v, n in h["hits"].items()))
    return dict(helpers=helpers, allocation_contexts=allocation_contexts(objects, eliminated))
