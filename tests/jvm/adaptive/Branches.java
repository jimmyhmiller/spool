package fixture;

/** Resume after the condition with both a live expression and completed effects. */
public final class Branches {
    private static volatile int visits;
    private static int events;

    static int next() { return ++visits; }
    static long run() {
        long x = 0x7e123456789abcdeL;
        double d = 0.5;
        int[] values = {17};
        int caught = 0;
        for (int i = 0; i < 16000; ++i) {
            x = (x << 7) ^ (x >>> 25) ^ (next() == 2711
                    ? (long) (d * (values[0] + ++events)) : i);
            try {
                if (i >= 5000) {
                    ++events;
                    d += values[i == 5000 ? 1 : 0] / 2.0;
                    x ^= (long) d;
                }
            } catch (ArrayIndexOutOfBoundsException expected) {
                ++caught;
                System.gc();
            }
            d += 1.25;
        }
        if (visits != 16000 || events != 11001 || caught != 1) throw new AssertionError();
        return x ^ Double.doubleToRawLongBits(d);
    }

    public static void main(String[] args) { System.out.println(run()); }
}
