package fixture;

/** A changing dispatch table with a live key, exception handlers and effects. */
public final class Phases implements Runnable {
    static final class Counter {
        int keys;
        int catches;
        int iterations;
        int next(int k) { ++keys; return k; }
    }

    static long table(Counter counter, int k, int count) {
        long x = Long.MAX_VALUE - k;
        double d = 0.25;
        for (int i = 0; i < count; ++i) {
            try {
                switch (counter.next(k)) {
                    case -16: x += 1; break;
                    case -15: x += 2; break;
                    case -14: x += 3; break;
                    case -13: x += 4; break;
                    case -12: x += 5; break;
                    case -11: x += 6; break;
                    case -10: x += 7; break;
                    case -9: x += 8; break;
                    case -8: x += 9; break;
                    case -7: x += 10; break;
                    case -6: x += 11; break;
                    case -5: x += 12; break;
                    case -4: x += 13; break;
                    case -3: x += 14; break;
                    case -2: x += 15; break;
                    case -1: x += 16; break;
                    case 0: x += 17; break;
                    case 1: x += 18; break;
                    case 2: x += 19; break;
                    case 3: x += 20; break;
                    case 4: x += 21; break;
                    case 5: x += 22; break;
                    case 6: x += 23; break;
                    case 7: x += 24; break;
                    case 8: x += 25; break;
                    case 9: x += 26; break;
                    case 10: x += 27; break;
                    case 11: x += 28; break;
                    case 12: x += 29; break;
                    case 13: x += 30; break;
                    case 14: x += 31; break;
                    case 15:
                    case 16: x = x * 13L; break;
                    case 17: x += 200 / i; break;
                    case 18: throw new IllegalStateException();
                    default: x ^= k; break;
                }
                d += i * 0.25;
            } catch (ArithmeticException expected) {
                x *= 7;
                counter.catches++;
            } catch (IllegalStateException expected) {
                x *= 3;
                counter.catches++;
            } finally {
                counter.iterations++;
            }
        }
        return x ^ Double.doubleToLongBits(d);
    }

    long result;
    public void run() {
        Counter counter = new Counter();
        long h = table(counter, -1, 20000);
        int calls = 20000;
        for (int k : new int[] {-16, 15, 16, Integer.MIN_VALUE, 17, 18, Integer.MAX_VALUE, 0}) {
            System.gc();
            for (int i = 0; i < 20; ++i) {
                h = h * 31 + table(counter, k, i + 1);
                calls += i + 1;
            }
        }
        if (counter.keys != calls || counter.iterations != calls || counter.catches != 230)
            throw new AssertionError();
        result = h;
    }

    public static void main(String[] args) throws InterruptedException {
        Phases a = new Phases(), b = new Phases();
        Thread t = new Thread(a);
        t.start();
        b.run();
        t.join();
        if (a.result != b.result) throw new AssertionError();
        System.out.println(b.result);
    }
}
