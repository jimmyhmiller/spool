package bench;

import org.mozilla.javascript.Context;
import org.mozilla.javascript.Script;
import org.mozilla.javascript.Scriptable;
import org.mozilla.javascript.ScriptableObject;

/** One driver for the Java launchers and standalone Spool applications. */
public final class RhinoBench {
    private static Script load(Context cx, String[] args) throws ReflectiveOperationException {
        if (args[0].equals("jsc") && args.length == 7) {
            // There is no source argument or on-demand compiler on this path.
            return (Script) Class.forName("scripts." + args[1]).getConstructor().newInstance();
        }
        if ((args[0].equals("source") && args.length == 8) ||
            ((args[0].equals("profile") || args[0].equals("sample")) && args.length == 9)) {
            return interpret(cx, args[1], args[args.length - 1]);
        }
        throw new IllegalArgumentException("expected jsc, source, profile or sample with script text");
    }

    static Script interpret(Context cx, String name, String source) {
        cx.setOptimizationLevel(-1);
        return cx.compileString(source, name + ".js", 1, null);
    }

    private static int execute(Script script, Context cx, Scriptable scope, int expected) {
        Object result = script.exec(cx, scope);
        if (!(result instanceof Number) || ((Number) result).doubleValue() != expected) {
            throw new AssertionError("Expected " + expected + ", got " + result);
        }
        return ((Number) result).intValue();
    }

    // Batch short scripts to amortize clock reads. Count complete batches and
    // use their actual elapsed time, including collections and scheduling.
    static void window(Script script, Context cx, Scriptable scope, int expected,
                       int millis, long[] counts, long[] times, int index) {
        int batch = 1;
        long count = 0;
        long start = System.nanoTime(), now = start;
        do {
            long before = now;
            for (int i = 0; i < batch; ++i) execute(script, cx, scope, expected);
            count += batch;
            now = System.nanoTime();
            if (now - before < 500000L && batch < 1024) batch *= 2;
        } while (now - start < millis * 1000000L);
        counts[index] = count;
        times[index] = now - start;
    }

    public static void main(String[] args) throws ReflectiveOperationException {
        boolean sample = args[0].equals("sample");
        boolean profile = sample || args[0].equals("profile");
        int input = Integer.parseInt(args[2]);
        int expected = Integer.parseInt(args[3]);
        int warmup = profile && !sample ? 0 : Integer.parseInt(args[4]);
        int shortWindows = profile && !sample ? Integer.parseInt(args[4]) : 0;
        int samples = Integer.parseInt(args[5]);
        int duration = Integer.parseInt(args[6]);
        int shortDuration = profile ? Integer.parseInt(args[7]) : 0;
        long start = System.nanoTime();
        Context cx = Context.enter();
        try {
            cx.setLanguageVersion(Context.VERSION_ES6);
            Scriptable scope = cx.initSafeStandardObjects();
            ScriptableObject.putProperty(scope, "input", Integer.valueOf(input));
            long initialized = System.nanoTime();
            Script script = load(cx, args);
            long compiled = System.nanoTime();
            int result = execute(script, cx, scope, expected);
            long first = System.nanoTime();
            // In a separate profiling process this line signals readiness
            // to the external sampler. Never attach it to a timed run.
            if (sample) window(script, cx, scope, expected, warmup, new long[1], new long[1], 0);
            if (profile) {
                System.out.println(result);
                System.out.flush();
            }
            long[] counts = new long[samples];
            long[] times = new long[samples];
            if (samples > 0) {
                // Profile mode retains every window. Short initial windows
                // resolve early tier changes before sustained measurement.
                if (!profile) window(script, cx, scope, expected, warmup, counts, times, 0);
                for (int i = 0; i < samples; ++i) {
                    window(script, cx, scope, expected, i < shortWindows ? shortDuration : duration,
                           counts, times, i);
                }
            }
            System.out.println(script.getClass().getName());
            if (profile) {
                System.out.println((initialized - start) + " " + (compiled - initialized)
                                   + " " + (first - compiled));
            } else {
                System.out.println(result);
            }
            for (int i = 0; i < samples; ++i) System.out.println(counts[i] + " " + times[i]);
        } finally {
            Context.exit();
        }
    }
}
