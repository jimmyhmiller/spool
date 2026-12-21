package fixture;

import java.lang.reflect.Field;
import java.util.Arrays;

/** A value read once stays good while other memory is written, and no longer. */
public final class Reread {
    static class Node {
        Object left, right;
        int n;
        double real;
        Node(Object left, int n) { this.left = left; this.n = n; }
    }
    static class Wide extends Node {
        Object more;
        Wide(Object left, int n) { super(left, n); more = left; }
    }

    static Object shared = "shared";
    static Node last;
    static int calls;

    // Other fields, new objects and pure helpers come between the reads.
    static int others(Node p, Node q, int[] ints, Object[] refs) {
        int a = p.n;
        q.left = new Node(p, a);
        q.real = a;
        ints[0] = a + 1;
        refs[0] = q;
        shared = refs;
        int hash = "abc".equals(shared) ? 1 : 2;
        return a * 31 + p.n + hash + ints[0];
    }
    // The same field through another name, and through a subclass.
    static int alias(Node p, Node q, Wide w) {
        int a = p.n;
        q.n = a + 1;
        int b = p.n;
        w.n = b + 3;
        Object l = p.left;
        q.left = w;
        w.more = l;
        return a * 7 + b * 5 + p.n + (p.left == l ? 100 : 200) + (w.left == w ? 1000 : 2000);
    }
    // Elements of every kind, by name, by arraycopy and by fill.
    static long elements(Object[] a, Object[] b, long[] j, long[] k, byte[] x, byte[] y, double[] d, double[] e) {
        Object o = a[1];
        b[1] = "new";
        long l = j[1];
        k[1] = l + 9;
        byte c = x[1];
        y[1] = (byte) (c + 1);
        double r = d[1];
        e[1] = r + 0.5;
        long s = (a[1] == o ? 1 : 2) + 10 * (j[1] - l) + 100 * (x[1] - c) + (long) (1000 * (d[1] - r));
        System.arraycopy(b, 1, a, 0, 2);
        s = 31 * s + (a[0] == o ? 1 : 2) + (a[1] == o ? 4 : 8);
        Arrays.fill(b, "x");
        System.arraycopy(k, 0, j, 1, 2);
        return 31 * s + (a[1] == "x" ? 16 : 32) + j[1] + j[2];
    }
    static void touch(Node p) { calls++; p.n += 2; p.right = p.left; p.left = "touched"; }
    static int called(Node p, boolean rare) {
        int a = p.n;
        Object l = p.left;
        if (rare) touch(p);
        return a * 3 + p.n + (l == p.left ? 10 : 20) + (p.right == l ? 100 : 200);
    }
    static int reflected(Node p, Field f, int to) throws Exception {
        int a = p.n;
        f.set(p, to);
        return a * 3 + p.n;
    }
    // Both ways of a branch may never have been taken before the last calls,
    // inside a loop that is short in each call.
    static long leave(Node p, int[] xs, int n, int odd) {
        long sum = 0;
        for (int i = 0; i < n; i++) {
            int v = xs[i];
            if (v == odd) { p.n++; sum += called(p, true); }
            if (v != odd) sum += v ^ p.n; else touch(p);
            for (int k = 0; k < 2; k++) sum = sum * 3 + (p.left == null ? 1 : p.n + k);
        }
        return sum;
    }

    public static void main(String[] args) throws Exception {
        Field f = Node.class.getDeclaredField("n");
        f.setAccessible(true);
        long sum = 0;
        int[] xs = {1, 2, 3, 4, 5, 6, 7, 8};
        for (int i = 0; i < 6000; i++) {
            Node p = new Node(null, i);
            Node q = i % 3 == 0 ? p : new Node("q", -i);
            Wide w = new Wide("w", i ^ 5);
            sum = 31 * sum + others(p, q, new int[2], new Object[1]);
            sum = 31 * sum + alias(p, q, w);
            sum = 31 * sum + alias(w, i % 2 == 0 ? w : p, w);
            Object[] a = {"a", "b", "c"}, b = i % 5 == 0 ? a : new Object[]{"d", "e", "f"};
            long[] j = {i, 2, 3}, k = i % 7 == 0 ? j : new long[]{4, 5, 6};
            byte[] x = {1, 2}, y = i % 2 == 0 ? x : new byte[2];
            double[] d = {1, i}, e = i % 3 == 0 ? d : new double[2];
            sum = 31 * sum + elements(a, b, j, k, x, y, d, e);
            sum = 31 * sum + called(p, i > 5900);
            sum = 31 * sum + reflected(p, f, i % 11);
            sum = 31 * sum + leave(p, xs, i % 8, i > 5500 && i % 9 == 0 ? 3 : -1);
            last = p;
        }
        // One long run at last, which then goes where nobody went before.
        int[] many = new int[300000];
        for (int i = 0; i < many.length; i++) many[i] = i % 1000 == 999 ? -5 : i;
        sum = 31 * sum + leave(last, many, many.length, -5);
        System.out.println(sum + " " + last.n + " " + calls + " " + last.left);
    }
}
