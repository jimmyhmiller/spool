package fixture;

import java.util.Comparator;
import java.util.ArrayList;
import java.util.AbstractMap;
import java.util.AbstractSequentialList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.ListIterator;
import java.util.LinkedHashSet;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collector;
import java.util.stream.Collectors;
import java.util.function.IntFunction;
import java.util.function.IntUnaryOperator;
import java.util.function.ToIntFunction;

class Base {
    public final int scale;
    Base(int scale) { this.scale = scale; }
    public int apply(int x) { return x * scale; }
    public Object description() { return "base"; }
}

public final class Example extends Base implements Scale {
    @Override public String description() { return "example"; }
    public static final class Identity implements Cloneable {
        public int number;
        public final Object token = new Object();
        @Override public int hashCode() { return super.hashCode(); }
        @Override public boolean equals(Object obj) { return super.equals(obj); }
        @Override public String toString() { return super.toString(); }
        @Override public Identity clone() throws CloneNotSupportedException {
            return (Identity) super.clone();
        }
        public void increment() { number++; }
    }
    public interface Child extends Scale {}
    public static int run(Scale f, int x) { return f.apply(x); }
    private static int readScale(Base x) { return x.scale; }
    private static int callApply(Base x) { return x.apply(2); }
    private static boolean textAt(CharSequence s) {
        return s.length() == 4 && s.charAt(1) == '\ud83d' && s.charAt(2) == '\ude42';
    }
    private synchronized boolean locked() { return Thread.holdsLock(this); }
    private static synchronized boolean classLocked() { return Thread.holdsLock(Example.class); }

    // A recursive call can succeed while the initializer that made it
    // subsequently fails. It must never publish an initialized call site.
    private static final class Recursive {
        static {
            if (readRecursive() == 1) throw new IllegalStateException();
        }
        static int read() { return 1; }
    }
    private static int readRecursive() { return Recursive.read(); }
    public static boolean exerciseSites() {
        Base base = new Base(4);
        Example child = new Example(3);
        String text = "a\ud83d\ude42b";
        if (!textAt(text) || !textAt(new StringBuilder(text))) return false;
        if (!text.startsWith("a") || text.equals("other") || text.equals(null)) return false;
        if (text.indexOf('b') != 3 || text.lastIndexOf("b", 2) != -1) return false;
        if (text.indexOf(0x1f642) != 1 || text.indexOf(0xde42) != 2) return false;
        if (!text.substring(3).equals("b") || text.subSequence(1, 3).length() != 2) return false;
        if (text.substring(1, 2).length() != 1 || text.substring(2, 3).charAt(0) != '\ude42') return false;
        ToIntFunction<String> length = String::length;
        if (length.applyAsInt(text) != 4) return false;
        try { textAt(null); return false; } catch (NullPointerException expected) {}
        try { text.charAt(4); return false; } catch (StringIndexOutOfBoundsException expected) {}
        for (int i = 0; i < 8; i++) {
            boolean pickBase = i % 3 == 0;
            Base x = pickBase ? base : child;
            if (readScale(x) != (pickBase ? 4 : 3)) return false;
            if (callApply(x) != (pickBase ? 8 : 7)) return false;
            if (!child.locked() || !classLocked()) return false;
        }
        try { readScale(null); return false; } catch (NullPointerException expected) {}
        try { callApply(null); return false; } catch (NullPointerException expected) {}
        try { readRecursive(); return false; } catch (ExceptionInInitializerError expected) {}
        try { readRecursive(); return false; } catch (NoClassDefFoundError expected) {}
        return true;
    }
    public static Map<String,String> defaultMap() {
        final Map<String,String> storage = new LinkedHashMap<>();
        Map<String,String> view = new AbstractMap<String,String>() {
            @Override public Set<Entry<String,String>> entrySet() { return storage.entrySet(); }
            @Override public String put(String key, String value) { return storage.put(key, value); }
            @Override public String get(Object key) { return storage.get(key); }
            @Override public boolean containsKey(Object key) { return storage.containsKey(key); }
            @Override public String remove(Object key) { return storage.remove(key); }
        };
        view.put("nullable", null);
        if (view.getOrDefault("nullable", "absent") != null) throw new AssertionError();
        if (!view.getOrDefault("missing", "absent").equals("absent")) throw new AssertionError();
        view.putIfAbsent("nullable", "yes");
        view.computeIfAbsent("a", key -> key + "b");
        view.computeIfPresent("a", (key, value) -> value + "c");
        view.merge("a", "d", String::concat);
        if (!view.replace("a", "abcd", "done")) throw new AssertionError();
        if (!view.remove("nullable", "yes")) throw new AssertionError();
        if (!"done".equals(storage.get("a"))) throw new AssertionError();
        view.compute("more", (key, old) -> key);
        view.replaceAll((key, value) -> key.equals("a") ? value : value + "!");
        StringBuilder joined = new StringBuilder();
        view.forEach((key, value) -> joined.append(key).append(value));
        if (!"adonemoremore!".equals(joined.toString())) throw new AssertionError();
        if (!"more!".equals(view.replace("more", "updated"))) throw new AssertionError();
        view.compute("more", (key, old) -> null);
        if (storage.containsKey("more")) throw new AssertionError();
        return view;
    }
    public static List<String> sequential() {
        final List<String> storage = new ArrayList<>();
        List<String> view = new AbstractSequentialList<String>() {
            public int size() { return storage.size(); }
            public ListIterator<String> listIterator(int i) {
                return storage.listIterator(i);
            }
        };
        view.add("a");
        view.add(0, "b");
        view.set(1, "c");
        if (!view.get(1).equals("c") || !view.listIterator().next().equals("b"))
            throw new AssertionError();
        view.remove(0);
        if (!storage.get(0).equals("c")) throw new AssertionError();
        return view;
    }
    public static boolean referenceIdentity(Object x) {
        java.lang.ref.ReferenceQueue<Object> queue = new java.lang.ref.ReferenceQueue<>();
        java.lang.ref.WeakReference<Object> ref = new java.lang.ref.WeakReference<Object>(x, queue) {};
        return ref.get() == x && ref.enqueue() && queue.poll() == ref && queue.poll() == null;
    }
    public static int initialized;
    public static int lazyCount;
    public static final class Lazy {
        static { ++lazyCount; }
        public static final int value = read();
        public static int read() { return 42; }
    }
    // Only named by the command line in the native application test.
    public static final class Indirect {
        public static int total(int n) { return sum(n); }
    }
    public static final class Broken {
        private static int fail() { throw new IllegalArgumentException("bad initializer"); }
        public static final int value = fail();
    }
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
    public static int unbox(int n) {
        List<Object> values = new ArrayList<>();
        values.add(n);
        return (Integer) values.get(0) + 1;
    }
    public static Integer boxed(int n) { return n; }
    public static Map<String, String> pair(String key, String value) {
        return new AbstractMap<String, String>() {
            public Set<Map.Entry<String, String>> entrySet() {
                return Collections.singleton(new Map.Entry<String, String>() {
                    public String getKey() { return key; }
                    public String getValue() { return value; }
                    public String setValue(String v) { throw new UnsupportedOperationException(); }
                });
            }
        };
    }
    public static int firstByte(byte[] input) throws java.io.IOException {
        java.io.FilterInputStream stream = new java.io.FilterInputStream(new java.io.ByteArrayInputStream(input)) {
            @Override public int read() throws java.io.IOException { return in.read(); }
        };
        try { return stream.read(); } finally { stream.close(); }
    }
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
    public static int captured(int delta, int x) {
        IntUnaryOperator plus = n -> n + delta;
        return plus.applyAsInt(x);
    }
    public static int refs(int factor, int x) {
        IntFunction<Example> ctor = Example::new;
        Example example = ctor.apply(factor);
        IntUnaryOperator bound = example::apply;
        ToIntFunction<Example> unbound = e -> e.apply(x);
        return bound.applyAsInt(x) + unbound.applyAsInt(example);
    }
    public static int byLength(String a, String b) {
        Comparator<String> comparator = Comparator.comparingInt(String::length)
                .reversed().thenComparing(Comparator.naturalOrder());
        return comparator.compare(a, b);
    }
    public static String concat(String key, int n, boolean found) {
        return key + "=" + n + ", " + found;
    }
    public static String collect(String[] values) {
        Collector<String, List<String>, String> collector = Collector.of(ArrayList::new, List::add,
                (a, b) -> { a.addAll(b); return a; }, a -> a.get(a.size() - 1));
        return Arrays.stream(values).collect(collector);
    }
    public static LinkedHashSet<String> unique(String[] values) {
        return Arrays.stream(values).collect(Collectors.toCollection(LinkedHashSet::new));
    }
    public static int identity(String[] values) {
        Collector<String, List<String>, List<String>> c = Collector.of(ArrayList::new, List::add,
                (a, b) -> { a.addAll(b); return a; }, Collector.Characteristics.UNORDERED);
        if (!c.characteristics().contains(Collector.Characteristics.IDENTITY_FINISH)) return -1;
        return Arrays.stream(values).collect(c).size();
    }
}
