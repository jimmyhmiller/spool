package fixture;

class Base {
    public final int scale;
    Base(int scale) { this.scale = scale; }
    public int apply(int x) { return x * scale; }
}

public final class Example extends Base implements Scale {
    public static int initialized;
    private static final int amount = initial();
    private static int initial() { ++initialized; return 42; }

    public enum Direction { LEFT, RIGHT, UP, DOWN }

    public Example(int scale) { super(scale); }
    @Override public int apply(int x) { return super.apply(x) + 1; }
    public static int invokeInterface(Scale x) { return x.twice(2); }
    public static int switchEnum(Direction which) {
        switch (which) {
            case UP: return amount;
            case DOWN: return -amount;
            default: return 0;
        }
    }

    public static int sum(int n) {
        int total = 0;
        for (int i = 0; i < n; i++) total += i;
        return total;
    }
    public static int choose(int n) {
        switch (n) {
            case -1: return 8;
            case 10000: return 12;
            default: return (n >>> 3) ^ (n << 17);
        }
    }
    public static String overloaded(long x) { return "long"; }
    public static String overloaded(String x) { return "string"; }
    public static String overloaded(Object x) { return "object"; }
    public static long mix(long x) { return ((x << 36) + x) ^ (x >>> 5); }
    public static double fractions(float x, double y) { return (x * 2.5f) - y; }
    public static char next(char c) { return (char) (c + 1); }
    public static boolean flip(boolean b) { return !b; }
    public static int arrays(int[] a) {
        int[][] b = new int[2][a.length];
        for (int i = 0; i < a.length; i++) b[1][i] = a[i] * a[i];
        return b[1][1];
    }
    public static synchronized int divide(int n) {
        try { return 42 / n; }
        catch (ArithmeticException ex) { return -1; }
    }
    public static void fail() { throw new IllegalArgumentException("from Java"); }
}
