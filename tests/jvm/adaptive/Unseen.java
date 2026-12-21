package fixture;

/**
 * Copies of these methods leave out the ways that were never taken. When one
 * is taken at last, the method has to finish as if it had been called.
 */
public final class Unseen {
    static class Cell {
        Object value;
        int n;
        Cell(Object value, int n) { this.value = value; this.n = n; }
        int get(int rare) {
            if (rare == 0) return n;
            n += rare;
            value = "changed " + n;
            return -n;
        }
    }
    static StringBuilder log = new StringBuilder();
    // A method with a handler can only be copied whole.
    static void note(Object x) {
        if (x == null) throw new NullPointerException();
        log.append(x);
    }

    static int number(Cell c, int rare) {
        int a = c.n;
        if (rare != 0) {
            c.n = a + rare;
            for (int i = 0; i < rare; i++) { a = a * 3 + i; try { note('n'); } catch (NullPointerException e) { log.append('!'); } }
            return a ^ c.n;
        }
        return a + 1;
    }
    static long wide(Cell c, long x, double d, int rare) {
        if (rare == 0) return x + c.n;
        try { note('w'); note(x); note(d); } catch (NullPointerException e) { log.append('!'); }
        return x * 1000003L + (long) (d * rare) + Long.MIN_VALUE;
    }
    static double real(double x, long y, int rare) {
        if (rare == 0) return x + y;
        try { note('r'); } catch (NullPointerException e) { log.append('!'); }
        return Math.sqrt(x) / (y - y);
    }
    static float single(float x, int rare) {
        if (rare != 0) { try { note('f'); note(null); } catch (NullPointerException e) { log.append('!'); } return x / 3 + rare; }
        return x * 2;
    }
    static Object reference(Cell c, Object other, int rare) {
        if (rare == 0) return c.value;
        try { note('o'); } catch (NullPointerException e) { log.append('!'); }
        c.value = other;
        return rare == 1 ? null : new Object[]{c, other};
    }
    static void nothing(Cell c, int rare) {
        if (rare == 0) { c.n++; return; }
        try { note('v'); } catch (NullPointerException e) { log.append('!'); }
        c.n -= rare;
        synchronized (c) { c.value = c; }
    }
    // The throw is in what was left out: no handler, one here, one outside.
    static int thrower(int x, int rare) {
        if (rare != 0) {
            try { note('t'); } catch (NullPointerException e) { log.append('!'); }
            throw new IllegalStateException("rare " + x);
        }
        return x + 2;
    }
    static int catcher(int[] xs, int i, int rare) {
        try {
            if (rare != 0) { log.append('c'); return xs[xs.length + i]; }
            return xs[i];
        } catch (ArrayIndexOutOfBoundsException e) {
            log.append('C');
            return -7;
        } finally {
            calls++;
        }
    }
    static int calls;
    static int inner(Cell c, int rare) {
        if (rare < 0) return thrower(c.n, -rare) + number(c, -rare);
        return number(c, 0) + c.get(rare);
    }
    static int middle(Cell c, int rare) {
        if (c == null) return -1;
        int a = inner(c, rare);
        return a + c.n;
    }

    static long round(Cell c, int[] xs, int rare) {
        long sum = 0;
        for (int i = 0; i < 3; i++) {
            int r = i == 1 ? rare : 0;
            sum = sum * 31 + number(c, r);
            sum = sum * 31 + wide(c, sum, i, r);
            sum = sum * 31 + Double.doubleToLongBits(real(i, sum & 1023, r));
            sum = sum * 31 + (int) single(i, r);
            Object o = reference(c, xs, r);
            sum = sum * 31 + (o == null ? 1 : o == xs ? 2 : o instanceof Object[] ? 3 : 4);
            nothing(c, r);
            sum = sum * 31 + catcher(xs, i, r);
            sum = sum * 31 + middle(c, r) + c.n;
            try {
                sum = sum * 31 + thrower(i, r);
                sum = sum * 31 + middle(c, -r);
            } catch (IllegalStateException e) {
                sum = sum * 31 + e.getMessage().length();
                StackTraceElement[] at = e.getStackTrace();
                for (int k = 0; k < at.length; k++)
                    log.append(' ').append(at[k].getMethodName()).append(':').append(at[k].getLineNumber());
            }
        }
        return sum;
    }

    public static void main(String[] args) {
        int warm = Integer.parseInt(args[0]);
        long sum = 0;
        int[] xs = {5, 6, 7};
        Cell c = new Cell("start", 1);
        for (int i = 0; i < warm; i++) sum = sum * 31 + round(c, xs, 0);
        // More than it takes to have new code made with the new ways in it.
        for (int i = 0; i < 40; i++) {
            c.value = "v" + i;
            sum = sum * 31 + round(c, xs, i % 4);
            if (i < 8) System.out.println(i + " " + sum + " " + c.n + " " + log);
            log.setLength(0);
        }
        for (int i = 0; i < warm; i++) sum = sum * 31 + round(c, xs, i % 50 == 0 ? 2 : 0);
        System.out.println(sum + " " + c.n + " " + calls + " " + log.length() + " " + (c.value == c));
    }
}
