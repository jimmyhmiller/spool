package bench;

import org.mozilla.javascript.Context;
import org.mozilla.javascript.Script;
import org.mozilla.javascript.Scriptable;
import org.mozilla.javascript.ScriptableObject;

/** The same class file drives HotSpot and the standalone Coil executable. */
public final class RhinoBench {
    private static Script load(Context cx, String[] args) throws ReflectiveOperationException {
        if (args[0].equals("jsc") && args.length == 7) {
            // There is no source argument or on-demand compiler on this path.
            return (Script) Class.forName("scripts." + args[1]).getConstructor().newInstance();
        }
        if (args[0].equals("source") && args.length == 8) {
            cx.setOptimizationLevel(-1);
            return cx.compileString(args[7], args[1] + ".js", 1, null);
        }
        throw new IllegalArgumentException("expected jsc or source with script text");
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
    private static void window(Script script, Context cx, Scriptable scope, int expected,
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
        int input = Integer.parseInt(args[2]);
        int expected = Integer.parseInt(args[3]);
        int warmup = Integer.parseInt(args[4]);
        int samples = Integer.parseInt(args[5]);
        int duration = Integer.parseInt(args[6]);
        Context cx = Context.enter();
        try {
            cx.setLanguageVersion(Context.VERSION_ES6);
            Scriptable scope = cx.initSafeStandardObjects();
            ScriptableObject.putProperty(scope, "input", Integer.valueOf(input));
            Script script = load(cx, args);
            int result = execute(script, cx, scope, expected);
            long[] counts = new long[samples];
            long[] times = new long[samples];
            if (samples > 0) {
                window(script, cx, scope, expected, warmup, counts, times, 0);
                for (int i = 0; i < samples; ++i) {
                    window(script, cx, scope, expected, duration, counts, times, i);
                }
            }
            System.out.println(script.getClass().getName());
            System.out.println(result);
            for (int i = 0; i < samples; ++i) System.out.println(counts[i] + " " + times[i]);
        } finally {
            Context.exit();
        }
    }
}
