package fixture;

public final class Adaptive {
    interface Step { long apply(long x, int i); }
    static final class Add implements Step {
        public long apply(long x, int i) { return x + i; }
    }
    static final class Mix implements Step {
        public long apply(long x, int i) { return x * 31L ^ i; }
    }

    static int calls;
    static int init = 42;
    static long smear(long x) { return x ^ (x >>> 23); }

    // The left operand of + is live below the receiver and arguments.
    // Replaying the prefix of the method on a guard miss changes calls.
    static long dispatch(Step op, long x, int i) {
        ++calls;
        return smear(x) + op.apply(x, i);
    }

    static long guarded(Step op, long x, int i) {
        try {
            return x ^ op.apply(x, i);
        } catch (NullPointerException expected) {
            return 517;
        }
    }

    // Stable parameter throughout the loop. Different callers are allowed
    // to supply a different implementation, or never enter the loop.
    static long repeat(Step op, long x, int count) {
        for (int i = 0; i < count; ++i) x = op.apply(x, i);
        return x;
    }

    // A store to the parameter prevents hoisting the guard. The first
    // iteration after the change must resume with an intact double and
    // long on the operand stack, without incrementing touches twice.
    static int touches;
    static double change(Step op, Step next, int count) {
        double sum = 0.25;
        for (int i = 0; i < count; ++i) {
            if (i == count - 5) op = next;
            ++touches;
            sum += 37L + op.apply(i * 9L, i);
        }
        return sum;
    }

    static synchronized long visit(int[] seen, long multiplier) {
        long acc = -17;
        for (int i = 0; i < seen.length; ++i) {
            ++seen[i];
            acc += i * multiplier;
        }
        if (!Thread.holdsLock(Adaptive.class)) throw new AssertionError();
        StackTraceElement[] frames = new Throwable().getStackTrace();
        int copies = 0;
        for (StackTraceElement frame : frames) {
            if ("fixture.Adaptive".equals(frame.getClassName()) && "visit".equals(frame.getMethodName())) {
                ++copies;
                System.out.println(frame.getFileName() + " " + frame.getLineNumber());
            }
        }
        if (copies != 1) throw new AssertionError();
        return acc;
    }

    static int withHandler(int n) {
        int result = 0;
        try {
            for (int i = 0; i <= n; i++) result += 12345678 / (n - i);
            return -1;
        } catch (ArithmeticException expected) {
            return result;
        }
    }

    public static void main(int wrongOverload) { throw new AssertionError(); }
    public static void main(String[] args) {
        if (init != 42 || args.length != 2 || !args[0].equals("hello world") || !args[1].equals("λ"))
            throw new AssertionError();
        Step add = new Add();
        Step mix = new Mix();
        long x = Long.MAX_VALUE;
        for (int i = 0; i < 100000; ++i) {
            x = dispatch(add, x, i);
            x += guarded(add, x, i);
        }
        if (guarded(null, x, 7) != 517) throw new AssertionError();
        for (int i = 0; i < 100000; ++i) x = dispatch((i & 3) == 0 ? add : mix, x, i);
        if (calls != 200000) throw new AssertionError();
        System.out.println(x);
        System.out.println(calls);
        System.out.println(repeat(add, x, 2000000));
        System.out.println(repeat(mix, x, 12));
        System.out.println(repeat(null, x, 0));
        System.out.println(Double.doubleToLongBits(change(add, mix, 100000)));
        if (touches != 100000) throw new AssertionError();
        int[] seen = new int[2000000];
        System.out.println(visit(seen, 7000000001L));
        for (int n : seen) if (n != 1) throw new AssertionError();
        System.out.println(withHandler(seen.length));
    }
}

class BadMain {
    private static void main(String[] ignored) { throw new AssertionError(); }
    public static void main(int ignored) { throw new AssertionError(); }
}

class PlatformProvider {
    public static void main(String[] args) {
        System.out.println(java.util.Locale.ROOT.toLanguageTag());
        System.out.println("EAST".toLowerCase(java.util.Locale.ROOT));
    }
}
