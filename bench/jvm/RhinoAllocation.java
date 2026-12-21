package bench;

import com.sun.management.ThreadMXBean;
import java.lang.management.ManagementFactory;
import org.mozilla.javascript.Context;
import org.mozilla.javascript.Script;
import org.mozilla.javascript.Scriptable;
import org.mozilla.javascript.ScriptableObject;

/** Run in separate processes so even acquiring the bean stays out of the timings. */
public final class RhinoAllocation {
    public static void main(String[] args) {
        ThreadMXBean bean = (ThreadMXBean) ManagementFactory.getThreadMXBean();
        if (!bean.isThreadAllocatedMemorySupported() || !bean.isThreadAllocatedMemoryEnabled()) {
            throw new IllegalStateException("The allocation counter must be enabled");
        }
        Context cx = Context.enter();
        try {
            cx.setLanguageVersion(Context.VERSION_ES6);
            Scriptable scope = cx.initSafeStandardObjects();
            ScriptableObject.putProperty(scope, "input", Integer.valueOf(args[1]));
            Script script = RhinoBench.interpret(cx, args[0], args[2]);
            int expected = Integer.parseInt(args[3]);
            int warmup = Integer.parseInt(args[4]), duration = Integer.parseInt(args[5]);
            int samples = Integer.parseInt(args[6]);
            long[] counts = new long[samples], times = new long[samples], bytes = new long[samples];
            RhinoBench.window(script, cx, scope, expected, warmup, counts, times, 0);
            for (int i = 0; i < samples; i++) {
                System.err.println("Rhino window begin");
                long before = bean.getCurrentThreadAllocatedBytes();
                RhinoBench.window(script, cx, scope, expected, duration, counts, times, i);
                long after = bean.getCurrentThreadAllocatedBytes();
                System.err.println("Rhino window end");
                if (before < 0 || after < before) throw new AssertionError("Invalid allocation counter");
                bytes[i] = after - before;
            }
            System.out.println(script.getClass().getName());
            for (int i = 0; i < samples; i++) {
                System.out.println(counts[i] + " " + bytes[i] + " " + times[i]);
            }
        } finally {
            Context.exit();
        }
    }
}
