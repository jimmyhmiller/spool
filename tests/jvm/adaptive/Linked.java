package fixture;

/** The primitive ABI must survive exceptions, virtual calls, OSR and deopt. */
public final class Linked {
    static class Fields {
        volatile long bits;
        float scale;
        Object token;
    }
    static final class Record extends Fields implements Cloneable {
        volatile double d;
        int n;
        boolean flag;
        Record(int i, long b, double x, float w, Object ref) {
            if (bits != 0 || d != 0 || scale != 0 || token != null || flag || n != 0)
                throw new AssertionError("field defaults");
            n = i;
            d = x;
            scale = w;
            bits = b;
            flag = i < 0;
            token = ref;
        }
        public Record clone() throws CloneNotSupportedException { return (Record) super.clone(); }
    }

    interface Calculation { double calc(long bits, double x, int i, float w, Object token); }
    static final class First implements Calculation {
        public double calc(long bits, double x, int i, float w, Object token) {
            if (i < 0) throw new IllegalArgumentException();
            if (token == null) throw new AssertionError();
            return (bits % 7) * w + x;
        }
    }
    static final class Next implements Calculation {
        public double calc(long bits, double x, int i, float w, Object token) {
            return x + i * w - (bits % 9);
        }
    }

    static long zeroArgs() { return 10L; }
    static double asDouble(long bits) { return Double.longBitsToDouble(bits); }
    static long asLong(double x) { return Double.doubleToLongBits(x); }
    static float scale(float w, int i) { return w / (i + 1); }
    static long divide(long x, long y) { return x / y; }
    static double exercise(Calculation f, double x, int i, Record r) {
        try {
            return f.calc(r.bits, x, i, r.scale, r.token);
        } catch (IllegalArgumentException expected) {
            return -0.0;
        }
    }
    static double loop(int n, double x) {
        for (int j = 0; j < n; j++) x = (x + j) * 0.875;
        return x;
    }
    static long run() throws CloneNotSupportedException {
        Object token = new Object();
        Calculation first = new First(), other = new Next();
        long result = 1;
        for (int i = 0; i < 18000; ++i) {
            long bits = (i & 1) == 0 ? Long.MIN_VALUE + i : Long.MAX_VALUE - i;
            double d = asDouble((i & 3) == 0 ? Long.MIN_VALUE : zeroArgs());
            Record r = new Record(i, bits, d, scale(0.5f, i & 31), token);
            Record copy = r.clone();
            copy.bits = 0;
            copy.token = new Object();
            copy.d = 1.25;
            if ((i & 8191) == 8191) System.gc();
            if (r.bits != bits || r.token != token || r.n != i || asLong(r.d) != asLong(d)
                    || copy.d != 1.25 || copy.token == r.token || copy.bits != 0) throw new AssertionError();
            double y = exercise(i < 12000 ? first : other, d, i == 9800 ? -1 : i, r);
            result = result * 31 + asLong(y);
            result ^= asLong(loop(i == 10240 ? 150000 : 0, y));
            try {
                result += divide(bits, i == 13500 ? 0 : i + 1);
            } catch (ArithmeticException e) {
                result ^= bits;
            }
        }
        return result;
    }
    public static void main(String[] args) throws CloneNotSupportedException {
        System.out.println(run());
    }
}
