package fixture;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.ConcurrentModificationException;
import java.util.Iterator;
import java.util.LinkedList;
import java.util.List;
import java.util.Locale;
import java.util.Objects;

public final class Builtins {
    static int calls;
    static final class Key {
        @Override public int hashCode() { calls++; return -171; }
        @Override public boolean equals(Object other) {
            calls++;
            return other instanceof String;
        }
    }

    interface Source { int next(); }
    static final class A implements Source { public int next() { return 11; } }
    static final class B implements Source { public int next() { return 29; } }
    static final class Value {
        final int n;
        Value(int n) { this.n = n; }
    }

    // Cold calls consume all reserved transfer points. The hot call
    // also has an uninitialized Value live below its receiver.
    static int late(Source s, boolean cold) {
        try {
            if (cold) {
                return s.next() + s.next() + s.next() + s.next()
                        + s.next() + s.next() + s.next() + s.next();
            }
            return new Value(s.next()).n;
        } catch (NullPointerException missing) {
            return -1;
        }
    }

    static int compare(Object x, Object y) {
        return x.hashCode() + (x.equals(y) ? 10 : 0) + (Objects.equals(x, y) ? 1 : 0);
    }

    static int text(String x, Object y) {
        return (x.equals(y) ? 1 : 0) - x.hashCode();
    }

    static class Chars implements CharSequence {
        final String content;
        int visits;
        Chars(String value) { content = value; }
        public int length() { visits++; return content.length(); }
        public char charAt(int i) { visits++; return content.charAt(i); }
        public CharSequence subSequence(int i, int j) { return content.subSequence(i, j); }
        @Override public int hashCode() { visits++; return -91; }
        @Override public boolean equals(Object other) { visits++; return this == other; }
    }

    static int mixed(CharSequence x, Object other, int i) {
        try {
            int hash = x.hashCode() + (x.equals(other) ? 100 : 0);
            return hash + x.length() + x.charAt(i);
        } catch (NullPointerException e) {
            return -4;
        } catch (IndexOutOfBoundsException e) {
            return 42;
        }
    }

    static void mixedStrings() {
        Chars value = new Chars("coil");
        Chars other = new Chars("aaa") {
            @Override public int hashCode() { return 168; }
            @Override public char charAt(int i) { return (char) ('b' + i); }
        };
        int sum = 0;
        for (int i = 0; i < 8000; i++) {
            CharSequence x = i % 3 == 0 ? value : "java";
            if (i == 7013) x = other;
            if (i == 7014) x = null;
            if (i == 7018) x = "λ\uD83C\uDF0D";
            sum += mixed(x, (i & 1) == 0 ? x : value, i >= 7900 ? -1 : i % 4);
            sum += mixed((i & 1) == 0 ? "java" : value, other, i == 7899 ? 4 : 1);
        }
        System.out.println(sum);
        System.out.println(value.visits + other.visits);
    }

    static int nullable(Object x, Object y) {
        return (Objects.equals(x, y) ? 4 : 0)
             + (x instanceof String ? 2 : 0)
             + ((String) x == null ? 1 : 0);
    }

    public static Locale root() { return Locale.ROOT; }

    static int convert(String text, Locale language) {
        try {
            String upper = text.toUpperCase(language);
            String lower = text.toLowerCase(language);
            return upper.hashCode() * 31 + lower.hashCode() +
                    (upper == text ? 11 : 0) + (lower == text ? 23 : 0);
        } catch (NullPointerException e) {
            return -9;
        }
    }

    @SuppressWarnings("deprecation")
    static void locales() {
        String[] words = {"North west", "EAST", "south", "", "Iıiİ", "ΟΣ", "ß"};
        Locale turkish = new Locale("tr");
        int checksum = 0;
        for (int i = 0; i < 4000; ++i) {
            String text = words[i % words.length];
            checksum += convert(text, i % 5 == 0 ? turkish : root());
            checksum += convert(text, Locale.US);
        }
        System.out.println(checksum + convert(null, root()) + convert("x", null));
    }

    static long parse(String text, int start, int end) {
        try {
            String digits = text.substring(start, end);
            return Double.doubleToLongBits(Double.parseDouble(digits));
        } catch (NumberFormatException badText) {
            return 1;
        } catch (IndexOutOfBoundsException badRange) {
            return 2;
        } catch (NullPointerException missing) {
            return 3;
        }
    }

    static int search(String text, String needle, int c, int start) {
        return text.indexOf(needle, start) * 37 + text.indexOf(c, start);
    }

    static long boxes(int n, long l) {
        Integer x = Integer.valueOf(n);
        Long y = Long.valueOf(l);
        return x.intValue() + y.longValue() + (x == Integer.valueOf(n) ? 1 : 0) +
               (y == Long.valueOf(l) ? 10 : 0);
    }

    enum Option { FIRST, SECOND, THIRD, FOURTH, FIFTH, LAST }

    private static int initialized;
    static final class Lazy {
        static { ++initialized; }
    }

    static Class<?> literal() {
        return Lazy.class;
    }

    static boolean instance(Class<?> type, Object value) {
        return type.isInstance(value);
    }

    static boolean source(Object value) {
        return Source.class.isInstance(value);
    }

    static void classes() {
        Object yes = new A(), no = "text";
        Class<?> type = Lazy.class;
        for (int i = 0; i < 12000; i++) {
            Object value = (i & 1) == 0 ? yes : no;
            if (literal() != type || instance(Source.class, value) != (value == yes)
                    || source(value) != (value == yes)) throw new AssertionError();
        }
        if (initialized != 0 || !instance(String.class, no) || instance(String.class, yes)
                || !instance(Source.class, new B()) || instance(Source.class, null)
                || source(null) || !instance(byte[].class, new byte[0])
                || instance(String[].class, new Object[0])) throw new AssertionError();
        Lazy late = new Lazy();
        if (initialized != 1 || literal() != type || !instance(type, late) || instance(type, no)
                || !source(yes) || source(late)) throw new AssertionError();
        try {
            instance(null, null);
            throw new AssertionError();
        } catch (NullPointerException expected) {
            System.out.println(initialized);
        }
    }

    static String name(Option value) {
        return value.name();
    }

    static int ordinal(Enum<?> value) {
        return value.ordinal();
    }

    static int choices(Option value) {
        return value.ordinal() * 31 + value.name().length();
    }

    static Object binding(ThreadLocal<?> key) {
        return key.get();
    }

    static void lookups() {
        ThreadLocal<String> first = new ThreadLocal<>(), second = new ThreadLocal<>();
        first.set("a");
        int n = 0;
        for (int i = 0; i < 10000; i++) {
            if (binding(first) != "a" || name(Option.SECOND) != "SECOND") throw new AssertionError();
            n += ordinal(Option.SECOND);
        }
        if (name(Option.FIRST) != "FIRST" || ordinal(Option.FIRST) != 0) throw new AssertionError();
        Option[] options = Option.values();
        for (int i = 0; i < 12000; ++i) {
            int index = i < 3 ? i : 3 + i % 2;
            n += choices(options[index]);
        }
        n += choices(Option.LAST);
        try {
            ordinal(null);
            throw new AssertionError();
        } catch (NullPointerException expected) {
            n++;
        }
        try {
            name(null);
            throw new AssertionError();
        } catch (NullPointerException expected) {
            n++;
        }
        second.set("b");
        if (binding(first) != "a" || binding(second) != "b") throw new AssertionError();
        first.set(null);
        if (binding(first) != null) throw new AssertionError();
        first.set("c");
        if (binding(first) != "c") throw new AssertionError();
        first.remove();
        if (binding(first) != null || binding(second) != "b") throw new AssertionError();
        ThreadLocal<String> custom = new ThreadLocal<>() {
            public String get() { return "override"; }
        };
        if (binding(custom) != "override") throw new AssertionError();
        System.out.println(n);
    }

    static void numbers() {
        long sum = 0;
        for (int i = 0; i < 10000; i++) {
            sum = 31 * sum + parse("[123.875]", 1, 8);
            sum += search("a, b, c, d", ", ", ',', i & 7);
            sum += boxes(i & 255, i - 100);
        }
        System.out.println(sum);
        String[] inputs = {"+1", "-0.0", ".125", "12345.", "-45.375", "1.0e-10",
            "9e999", "  0.25d ", "0x1.8p1", "NaN", "-Infinity", "9007199254740993",
            "0.00000000000000000000001", "", "x", "--5", "1..2"};
        for (String s : inputs) System.out.println(parse(s, 0, s.length()));
        System.out.println(parse("4", 1, 0));
        System.out.println(parse("4", -1, 1));
        System.out.println(parse(null, 0, 1));
        System.out.println(search("λ‣\uD83C\uDF0D", "\uDF0D", 0x1f30d, 1));
        System.out.println(search("a\0b", "\0", 0, -5));
        System.out.println(boxes(Integer.MAX_VALUE, Long.MIN_VALUE));
        System.out.println(boxes(Integer.MIN_VALUE, Long.MAX_VALUE));
    }

    static void strings() {
        String[] samples = {"", "\0", "abc", "abc\0", "12345678", "123456789",
                            "12345678A", "\uD83C\uDF0Dλ", "negative-hash", "Aa", "BB"};
        // A startup-only override must not claim all calls at this site.
        int sum = compare(new Key(), "start");
        for (int i = 0; i < 10000; i++) {
            String s = samples[i % samples.length];
            String t = (i & 1) == 0 ? s : new String(s);
            sum += compare(s, t);
            sum += text(s, samples[(i + 1) % samples.length]);
            sum += nullable(null, null);
        }
        System.out.println(sum);
        String source = "prefix A B C \0 tail of a longer string";
        for (int start : new int[]{-100, 0, 1, 9, 12, 18, source.length(), Integer.MAX_VALUE}) {
            System.out.println(source.indexOf(" ", start));
            System.out.println(source.indexOf(' ', start));
            System.out.println(source.indexOf("tai", start));
            System.out.println(source.indexOf("", start));
            System.out.println(source.indexOf(0, start));
            System.out.println(source.indexOf(0x10000, start));
            System.out.println(source.indexOf(-1, start));
        }
        String supplementary = "\uD83C\uDF0D";
        System.out.println(supplementary.indexOf(0x1f30d, 0));
        System.out.println(supplementary.indexOf("\uDF0D", 1));
        System.out.println(compare(supplementary.substring(1), supplementary.substring(1)));
        String high = supplementary.substring(0, 1);
        String low = supplementary.substring(1);
        System.out.println((int) high.charAt(0) + (int) low.charAt(0));
        System.out.println(high.length() + low.length());
        char[] units = new char[2];
        high.getChars(0, 1, units, 0);
        low.getChars(0, 1, units, 1);
        System.out.println((int) units[0] + (int) units[1]);
        System.out.println(compare(supplementary, high + low));
        System.out.println(compare(supplementary, high.concat(low)));
        for (String s : samples) {
            System.out.println(text(s, new String(s)));
            System.out.println(compare(s, null));
        }
        Key k = new Key();
        System.out.println(compare(k, k));
        System.out.println(compare(k, "s"));
        System.out.println(compare("s", k));
        System.out.println(text("s", k));
        System.out.println(calls);
        System.out.println(nullable("x", null));
        System.out.println(nullable(null, k));
        try {
            System.out.println(compare(null, null));
        } catch (NullPointerException expected) {
            System.out.println("null receiver");
        }
        try {
            System.out.println(nullable(k, k));
        } catch (ClassCastException expected) {
            System.out.println("bad cast");
        }
    }

    static int copy(Object x, int i, Object y, int j, int n) {
        try {
            System.arraycopy(x, i, y, j, n);
            return 0;
        } catch (NullPointerException expected) {
            return 1;
        } catch (ArrayStoreException expected) {
            return 2;
        } catch (ArrayIndexOutOfBoundsException expected) {
            return 3;
        }
    }

    static void copyZero(Object x, Object y, int i) {
        System.arraycopy(x, i, y, i, 0);
    }

    static void bulk(Object[] refs, byte[] bytes, int i, int j, int count) {
        System.arraycopy(refs, i, refs, j, count);
        System.arraycopy(bytes, i, bytes, j, count);
    }

    static void ranges() {
        Object[] refs = new Object[65];
        byte[] bytes = new byte[65];
        for (int k = 0; k < 2500; k++) {
            for (int t = 0; t < refs.length; ++t) {
                refs[t] = t;
                bytes[t] = (byte) t;
            }
            int i = k & 1, j = 1 - i, n = k < 1100 ? 63 : k % 65;
            bulk(refs, bytes, i, j, n);
            if (k == 1800) System.gc();
            for (int t = 0; t < refs.length; ++t) {
                int expected = t >= j && t < j + n ? t + i - j : t;
                if ((Integer) refs[t] != expected || bytes[t] != expected) throw new AssertionError();
            }
        }
        bulk(refs, bytes, 65, 65, 0);
        try {
            bulk(refs, bytes, 0, 0, Integer.MIN_VALUE);
            throw new AssertionError();
        } catch (ArrayIndexOutOfBoundsException expected) {
            System.out.println("checked copy");
        }
    }

    static void copyPacked(int n) {
        double[] d = {1, 2, 3};
        int[] a = {0, 1, 2, -99, 4};
        char[] c = {'1', '2', '3', '4'};
        byte[] b = {-10, -9, -8, -7, -6};
        for (int i = 0; i < n; i++) {
            d[0] = i;
            a[3] = -i;
            c[0] = (char) (i + 600);
            b[1] = (byte) i;
            System.arraycopy(d, 0, d, 2, 1);
            System.arraycopy(a, 1, a, 0, 4);
            System.arraycopy(c, 0, c, 1, 2);
            System.arraycopy(b, 1, b, 2, 3);
        }
        System.out.println((int) d[2] + a[0] + c[2] + b[4]);
    }

    static void copies() {
        ranges();
        Object[] x = {"a", "b", "c", "d", "e", "f"};
        Object[] y = new Object[5];
        for (int i = 0; i < 10000; i++) {
            if (copy(x, 1, y, 2, (i & 1) == 0 ? 2 : 3) != 0) throw new AssertionError();
            copyZero(x, y, 5);
        }
        System.out.println(y[2]);
        System.out.println(y[4]);
        System.out.println(copy(x, 1, x, 2, 3));
        System.out.println(x[4]);
        System.out.println(copy(x, 2, x, 1, 3));
        System.out.println(x[1]);
        System.out.println(x[3]);
        System.out.println(copy(x, 0, y, 0, 5));
        System.out.println(copy(x, 4, y, 3, 2));
        System.out.println(copy(x, 5, y, 3, 2));
        System.out.println(copy(x, 4, y, 4, 2));
        System.out.println(copy(x, Integer.MAX_VALUE, y, 0, 2));
        System.out.println(copy(x, 0, new Object[1], 0, 2));
        System.out.println(copy(x, -1, y, 0, 3));
        System.out.println(copy(x, 1, y, Integer.MAX_VALUE, 3));
        System.out.println(copy(x, 0, y, 0, -1));
        System.out.println(copy(x, 0, new Object[2], 0, 3));
        System.out.println(copy(null, 0, y, 0, 3));
        System.out.println(copy(x, 1, null, 0, 3));
        System.out.println(copy("x", 1, y, 0, 3));
        System.out.println(copy(new int[4], 1, new long[3], 0, 3));
        String[] strings = {"1", "2", "3"};
        System.out.println(copy(new Object[]{"start", new Key(), "end"}, 0, strings, 0, 3));
        System.out.println(strings[0]);
        System.out.println(strings[1]);
        try {
            copyZero(x, y, 6);
            throw new AssertionError();
        } catch (ArrayIndexOutOfBoundsException expected) {
            System.out.println("bad range");
        }
        try {
            copyZero(null, y, 0);
            throw new AssertionError();
        } catch (NullPointerException expected) {
            System.out.println("null source");
        }
        copyPacked(10000);
    }

    static String fromChars(char[] chars, int off, int n) {
        return new String(chars, off, n);
    }
    static String copyChars(String s, int i, int j, char[] chars, int off) {
        s.getChars(i, j, chars, off);
        return new String(chars);
    }
    static void charRanges() {
        char[] chars = {'!', 'a', 'b', 'c', 'd', 'e', 'f', 'g', '?'};
        int sum = 0;
        for (int i = 0; i < 6000; i++) {
            String s = copyChars("abcdefgh", 1, 8, chars, 1);
            String t = fromChars(chars, 0, 9);
            if (!s.equals(t) || s == t) throw new AssertionError();
            sum += fromChars(chars, 1, i % 8).hashCode();
        }
        String split = copyChars("\u03bb\ud83c\udf0d", 0, 2, chars, 7);
        String pair = copyChars("\ud83c\udf0d", 0, 2, chars, 7);
        if (split.charAt(7) != '\u03bb' || split.charAt(8) != '\ud83c'
                || !fromChars(chars, 7, 2).equals("\ud83c\udf0d")) throw new AssertionError();
        if (!copyChars("", 0, 0, chars, 9).equals(pair)) throw new AssertionError();
        int failed = 0;
        try { copyChars("ABC", -1, 1, chars, 0); } catch (IndexOutOfBoundsException e) { failed++; }
        try { copyChars("ABC", 2, 1, chars, 1); } catch (IndexOutOfBoundsException e) { failed++; }
        try { copyChars("ABC", 2, 4, chars, 0); } catch (IndexOutOfBoundsException e) { failed++; }
        try { copyChars("ABC", 0, 3, chars, 7); } catch (IndexOutOfBoundsException e) { failed++; }
        try { copyChars("ABC", 0, 3, chars, -1); } catch (IndexOutOfBoundsException e) { failed++; }
        try { copyChars("ABC", 0, 3, null, 0); } catch (NullPointerException e) { failed++; }
        try { fromChars(chars, 1, Integer.MAX_VALUE); } catch (IndexOutOfBoundsException e) { failed++; }
        try { fromChars(chars, 1, -1); } catch (IndexOutOfBoundsException e) { failed++; }
        try { fromChars(null, 0, 0); } catch (NullPointerException e) { failed++; }
        if (failed != 9 || !pair.equals(fromChars(chars, 0, 9))) throw new AssertionError();
        System.out.println(sum);
    }

    static void fill(Object[] a, int start, int end, Object value) {
        Arrays.fill(a, start, end, value);
    }
    static void fillAll(Object[] a, Object value) { Arrays.fill(a, value); }
    static Object query(ArrayDeque<Object> q) {
        boolean empty = q.isEmpty();
        Object item = q.poll();
        if (empty != (item == null)) throw new AssertionError();
        return item;
    }
    static void add(List<Object> list, Object item) {
        if (!list.add(item)) throw new AssertionError();
    }
    static StringBuilder append(StringBuilder b, String s, char c) { return b.append(s).append(c); }

    static void collections() {
        ArrayDeque<Object> q = new ArrayDeque<>();
        List<Object> list = new ArrayList<>();
        Object[] refs = new Object[7];
        Object mark = new Object();
        StringBuilder b = new StringBuilder();
        for (int i = 0; i < 6000; i++) {
            fillAll(refs, null);
            fill(refs, 1, 6, mark);
            add(list, refs[3]);
            if (refs[0] != null || refs[6] != null || query(q) != null
                    || append(b, "x", 'a') != b) throw new AssertionError();
        }
        if (b.length() != 12000 || list.size() != 6000 || list.get(5000) != mark)
            throw new AssertionError();
        append(b, "\ud83c", '\udf0d');
        append(b, null, '\u03bb');
        if (!b.toString().endsWith("\ud83c\udf0dnull\u03bb")) throw new AssertionError();
        q.addFirst(mark);
        if (query(q) != mark || query(q) != null) throw new AssertionError();
        Iterator<Object> it = list.iterator();
        add(list, null);
        try {
            it.next();
            throw new AssertionError();
        } catch (ConcurrentModificationException expected) { }
        List<Object> linked = new LinkedList<>();
        add(linked, mark);
        if (linked.get(0) != mark) throw new AssertionError();
        String[] strings = new String[2];
        fillAll(strings, "ok");
        fill(strings, 1, 1, mark);
        int failed = 0;
        try { fill(strings, 0, 1, mark); } catch (ArrayStoreException e) { failed++; }
        try { fill(refs, 3, 2, mark); } catch (IllegalArgumentException e) { failed++; }
        try { fill(refs, -1, 2, mark); } catch (ArrayIndexOutOfBoundsException e) { failed++; }
        try { fill(refs, 0, 8, mark); } catch (ArrayIndexOutOfBoundsException e) { failed++; }
        try { fill(null, 0, 0, mark); } catch (NullPointerException e) { failed++; }
        if (failed != 5 || !"ok".equals(strings[0]) || refs[0] != null) throw new AssertionError();
        System.out.println(b.length() + list.size());
    }

    public static void main(String[] args) {
        Source a = new A();
        int sum = 0;
        for (int i = 0; i < 10000; i++) sum += late(a, false);
        System.out.println(sum + late(new B(), false) + late(null, false) + late(a, true));
        strings();
        mixedStrings();
        charRanges();
        collections();
        copies();
        numbers();
        lookups();
        classes();
        locales();
    }
}
