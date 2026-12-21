package fixture;
import java.util.*;
import java.util.function.*;

/** Calls from compiled code into the platform, and values that come back from it. */
public final class HostCalls {
    public interface Source { String text(); Exact exact(); }
    public static class Exact { public int n; public String label = "label"; public Exact(int n) { this.n = n; } }
    public static final class More extends Exact { public More(int n) { super(n + 1); } }
    static final Object[] MIXED = {"text", 1.5, 7, 7L, 'c', true, null, new Exact(1), new More(1), new int[2],
        new String[] {"a"}, new ArrayList<Object>(), 2.5f, new StringBuilder("b")};

    static long tests(Object x) {
        long r = 0;
        if (x instanceof CharSequence) r |= 1;
        if (x instanceof Number) r |= 2;
        if (x instanceof Comparable) r |= 4;
        if (x instanceof Exact) r |= 8;
        if (x instanceof More) r |= 16;
        if (x instanceof String) r |= 32;
        if (x instanceof Collection) r |= 64;
        if (x instanceof Object[]) r |= 128;
        if (x instanceof Double) r |= 256;
        if (x instanceof Integer) r |= 512;
        if (x instanceof java.io.Serializable) r |= 1024;
        if (Number.class.isInstance(x)) r |= 2048;
        return r;
    }
    static String cast(Object x) {
        try { return ((Exact) x) == null ? "null" : "exact"; } catch (ClassCastException e) { return "cast"; }
    }
    static String append(Object x) { return new StringBuilder().append(x).append((CharSequence) "|").toString(); }
    static int equal(Object x, Object y) { return x.equals(y) ? 1 : 0; }
    static String kind(Object x) { return x.getClass().getName(); }
    static <A, B> B through(Function<A, B> f, A x) { return f.apply(x); }
    static int span(String s, String part) {
        return s.length() * 100 + s.indexOf(part) * 10 + (s.isEmpty() ? 0 : s.charAt(s.length() - 1)) + s.substring(0, s.length() / 2).length();
    }
    static String fill(int[] a, int from, int to, int v) {
        try { Arrays.fill(a, from, to, v); return Arrays.toString(a); }
        catch (RuntimeException e) { return e.getClass().getName(); }
    }
    static String fills(int i) {
        char[] c = new char[3]; byte[] b = new byte[3]; short[] s = new short[3]; long[] l = new long[3];
        Arrays.fill(c, (char) (65 + i % 3)); Arrays.fill(b, (byte) (200 + i % 3)); Arrays.fill(s, 1, 2, (short) (40000 + i % 3)); Arrays.fill(l, 1L << 40);
        return new String(c) + Arrays.toString(b) + Arrays.toString(s) + Arrays.toString(l);
    }
    static String lists(int n) {
        try { List<Object> a = new ArrayList<>(n); a.add(n); List<Object> b = new LinkedList<>(); b.add("x"); return a + "" + b; }
        catch (IllegalArgumentException e) { return "negative"; }
    }
    static String nothing(int which) {
        String s = null; Object o = null; int[] a = null;
        try {
            switch (which) {
                case 0: return "" + s.length();
                case 1: return "" + "abc".indexOf(s);
                case 2: return s.substring(1);
                case 3: return "" + o.getClass();
                case 4: Arrays.fill(a, 1); return "filled";
                case 5: return "" + Double.parseDouble(s);
                default: return "" + o.equals(s);
            }
        } catch (NullPointerException e) { return "null"; }
    }
    static long bounds(int i) {
        long big = Integer.MAX_VALUE + (long) i;
        return Math.max(i, -i) + 3L * Math.min(i, -i) + 5 * Math.max(big, -big) + 7 * Math.min(Long.MIN_VALUE + i, 0L)
            + Math.max(Integer.MIN_VALUE, i) + Math.min(Integer.MAX_VALUE, i);
    }
    /** What a host object gives must have the declared type before anything relies on it. */
    public static String use(Source s) {
        try { return s.text().length() + ":" + s.exact().n; }
        catch (ClassCastException e) { return "cast"; }
        catch (NullPointerException e) { return "null"; }
    }
    public static String label(Exact e) { return e.label == null ? "null" : "" + e.label.length(); }

    public static String warm(Source s, int rounds) {
        String last = "";
        for (int i = 0; i < rounds; i++) last = use(s);
        return last;
    }
    static String round(int i) {
        StringBuilder out = new StringBuilder();
        for (Object x : MIXED) {
            out.append(tests(x)).append(' ').append(cast(x)).append(' ');
            if (x == null || x instanceof String || x instanceof Number || x instanceof Character || x instanceof Boolean || x instanceof ArrayList || x instanceof StringBuilder)
                out.append(append(x));
            if (x != null) out.append(kind(x));
            out.append(';');
        }
        Object[] numbers = {0.0, -0.0, Double.NaN, 1.0, 1, 1L, 1f, "1"};
        for (Object x : numbers) for (Object y : numbers) out.append(equal(x, y));
        Exact one = new Exact(3);
        out.append(equal(one, one)).append(equal(one, new Exact(3))).append(equal("ab", "a" + "b")).append(equal(new ArrayList<>(), new LinkedList<>()));
        Function<Object, String> text = String::valueOf; Function<String, Integer> length = String::length;
        Function<Object, Integer> hash = Object::hashCode; Function<Integer, List<Integer>> make = ArrayList::new;
        Function<Collection<?>, Integer> size = Collection::size;
        out.append(through(text, i % 2 == 0 ? (Object) 5 : "five")).append(through(length, "four")).append(through(hash, i % 2 == 0 ? (Object) 12 : "x"));
        out.append(through(make, 4)).append(through(size, i % 2 == 0 ? new ArrayList<>(Arrays.asList(1, 2)) : new HashSet<>(Arrays.asList(1))));
        out.append(span("hello", "l")).append(span("h\u00e9llo\u20ac", "l")).append(span("", "l")).append(span("a\0b", "b"));
        out.append(fill(new int[4], 1, 3, -9)).append(fill(new int[4], 0, 4, 1)).append(fill(new int[4], 2, 2, 1));
        out.append(fill(new int[4], 3, 2, 1)).append(fill(new int[4], -1, 2, 1)).append(fill(new int[4], 0, 5, 1));
        out.append(fills(i)).append(lists(i % 2 == 0 ? 3 : -3));
        for (int k = 0; k < 7; k++) out.append(nothing(k));
        out.append(bounds(i % 100 - 50));
        return out.toString();
    }
    public static String run(int rounds) {
        long hash = 0; String last = "";
        for (int i = 0; i < rounds; i++) { last = round(i); hash = hash * 31 + last.hashCode(); }
        return hash + " " + last;
    }
    public static void main(String[] args) { System.out.println(run(Integer.parseInt(args[0]))); }
}
