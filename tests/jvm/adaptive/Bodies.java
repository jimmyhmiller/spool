package fixture;

/** Inlined constructors and effectful helpers must keep their own exception PCs. */
public final class Bodies {
    static volatile int events;
    static int finished, checks;

    static final class Item {
        final int n;
        Item(int n) {
            ++events;
            if (n < 0) throw new IllegalArgumentException();
            this.n = n;
        }
    }

    static long apply(Item item, int[] dst, int[] src, int divisor) {
        try {
            ++events;
            ++dst[0];
            return (((long) item.n << 32) | src[0]) / divisor;
        } catch (ArithmeticException e) {
            return -13;
        } finally {
            ++finished;
        }
    }

    static int check(int i) {
        ++checks;
        if (i != 8091) return i;
        StackTraceElement[] trace = new Throwable().getStackTrace();
        show(trace[0]);
        show(trace[1]);
        return -3;
    }

    static void show(StackTraceElement frame) {
        System.out.println(frame.getClassName() + "." + frame.getMethodName() + " "
                + frame.getFileName() + " " + frame.getLineNumber());
    }

    private static int entered, left, loads, completed, visits;

    static int load(int[] values, int index) {
        ++loads;
        if (index == 2) {
            StackTraceElement[] trace = new Throwable().getStackTrace();
            show(trace[0]);
            show(trace[1]);
            show(trace[2]);
            show(trace[3]);
            show(trace[4]);
        }
        return values[index];
    }

    static int checked(int[] values, int index) {
        try {
            return load(values, index);
        } finally {
            ++completed;
        }
    }

    static int read(int[] values, int index) {
        ++entered;
        return checked(values, index);
    }

    static int outer(int[] values, int index) {
        try {
            return read(values, index);
        } catch (ArrayIndexOutOfBoundsException e) {
            return -17;
        } finally {
            ++left;
        }
    }

    static int nested() {
        int[] values = {1, 3, 5};
        int sum = 0;
        for (int i = 0; i < 12000; ++i) {
            try {
                sum += outer(i == 9753 ? null : values, i == 5001 ? 2 : i == 7755 ? 3 : i & 1);
            } catch (NullPointerException e) {
                sum -= 91;
            }
        }
        if (entered != 12000 || left != entered || loads != entered || completed != entered)
            throw new AssertionError();
        return sum;
    }

    static boolean odd(int n) {
        ++visits;
        return n != 0 && even(n - 1);
    }

    static boolean even(int n) {
        ++visits;
        return n == 0 || odd(n - 1);
    }

    static int parity() {
        for (int i = 0; i < 12000; ++i)
            if (even(i & 7) != ((i & 1) == 0)) throw new AssertionError();
        return visits;
    }

    static long run() {
        long sum = 0;
        int[] both = {0};
        for (int i = 0; i < 12000; ++i) {
            try {
                Item item = new Item(i == 5001 ? -1 : i);
                long part = apply(item, both, i == 6101 ? null : both, i == 7001 ? 0 : i + 1);
                sum = sum * 31 + part + check(i);
            } catch (IllegalArgumentException e) {
                sum += 123;
            } catch (NullPointerException e) {
                sum -= 999;
            }
            if (i == 6899) System.gc();
        }
        if (events != 23999 || finished != 11999 || checks != 11998 || both[0] != 11999)
            throw new AssertionError();
        return sum;
    }

    public static void main(String[] args) {
        System.out.println(run());
        System.out.println(nested());
        System.out.println(parity());
    }
}
