package fixture;

import java.util.ArrayDeque;
import java.util.NoSuchElementException;

// Cold switch arms must not spend the whole budget ahead of a hot site.
// Keep the real bytecode table larger than 1024 bytes.
public final class Rules {
    static int calls, finished, effects;
    static int cold(int x) { return x * 73 + 1; }
    static int word(byte[] data, int i) {
        return ((data[i] & 255) << 8) | (data[i + 1] & 255);
    }

    static int dispatch(int which, byte[] data, int i) {
        calls++;
        switch (which) {
            case -128, -124, -120, -116, -112, -108: return cold(1);
            case -104, -100, -96, -92, -88, -84: return cold(2);
            case -80, -76, -72, -68, -64, -60: return cold(3);
            case -56, -52, -48, -44, -40, -36: return cold(4);
            case -32, -28, -24, -20, -16, -12: return cold(5);
            case -8, -4, 0, 4, 8, 12: return cold(6);
            case 16, 20, 24, 28, 32, 36: return cold(7);
            case 40, 44, 48, 52, 56, 60: return cold(8);
            case 64, 68, 72, 76, 80, 84: return cold(9);
            case 88, 92, 96, 100, 104, 108: return cold(10);
            case 112, 116, 120, 124, 128: return cold(11);
            default:
                try {
                    return 13 + word(data, i);
                } catch (ArrayIndexOutOfBoundsException e) {
                    return -2;
                } catch (NullPointerException e) {
                    return -3;
                } finally {
                    finished++;
                }
        }
    }

    static class State {
        int index;
        volatile int signal;
        byte b;
        short s;
        boolean bit;
        char c;
        volatile long l;
        double d;
        Object o;
    }
    static final class Other extends State {}
    static State stored;

    static class Parent {
        int id;
        int read() { return id; }
    }
    static final class A extends Parent {}
    static final class B extends Parent {}
    static final class C extends Parent {}
    static final class D extends Parent {}
    static final class E extends Parent {}
    static final class F extends Parent {}

    static int inspect(Object o, Parent p) {
        return p.id + ((Parent) o).id;
    }

    // A short startup phase fills the field cache and puts several
    // distinct classes ahead of the frequent class at checkcast.
    static int known() {
        Parent[] inputs = {new A(), new B(), new C(), new D(), new E()};
        int total = 0;
        for (int i = 0; i < 12000; i++) {
            Parent p = i < 4 ? inputs[i] : inputs[4];
            p.id = i;
            total += inspect(p, p);
        }
        Parent late = new F();
        late.id = -17;
        total += inspect(late, late);
        for (int i = 0; i < 2000; ++i) {
            Parent next = (i & 1) == 0 ? inputs[4] : late;
            next.id = i ^ 373;
            total += inspect(next, next);
        }
        for (Parent p : inputs) total += inspect(p, p);
        try {
            total += inspect(null, late);
        } catch (NullPointerException expected) {
            total++;
        }
        try {
            total += inspect("different", late);
        } catch (ClassCastException expected) {
            total--;
        }
        return total;
    }

    static class Point {
        int x, y;
        final int[] row;
        static int made;
        Point(int x, int size) {
            this.x = x;
            made++;
            this.row = new int[size];
            this.y = next();
        }
        int next() { return x + 1; }
        int sum(int n) {
            int total = 0;
            for (int i = 0; i < n; i++) {
                total += ++x + y;
                row[0] ^= total;
            }
            return total + row[0];
        }
    }
    static final class Colored extends Point {
        int x = -7;
        Colored(int x) { super(x, 1); }
        @Override int next() { return super.x - 1; }
    }
    static int receivers() {
        Point p = new Point(0, 1);
        int result = p.sum(20000);
        for (int i = 0; i < 6000; i++) result += new Point(i, 1).sum(2);
        try {
            new Point(1, -1);
            throw new AssertionError();
        } catch (NegativeArraySizeException expected) {
            result += Point.made;
        }
        Colored c = new Colored(10);
        result += c.sum(10000);
        if (c.x != -7 || c.y != 9 || ((Point) c).x != 10010) throw new AssertionError();
        return result + Point.made;
    }

    static int fifth(Parent p) { return p.read() + 1; }
    static int inheritedField() {
        Parent[] setup = {new A(), new B(), new C(), new D()};
        int sum = 0;
        for (int i = 0; i < 5000; i++) sum += setup[i & 3].read();
        Parent hot = new E();
        for (int i = 0; i < 10000; i++) {
            hot.id = i;
            sum += fifth(hot);
        }
        setup[0].id = 20;
        return sum + fifth(setup[0]);
    }

    interface Operation { int apply(int n); }
    static class One implements Operation { public int apply(int n) { return n + 1; } }
    static final class Inherited extends One {}
    static final class Twice extends One { public int apply(int n) { return 2 * n; } }
    static final class Inverse extends One { public int apply(int n) { return 100 / n; } }
    static final class Last extends One { public int apply(int n) { return -n; } }
    static final class Locked extends One {
        public synchronized int apply(int n) {
            if (!Thread.holdsLock(this)) throw new AssertionError();
            return n + 7;
        }
    }

    static int choose(Operation op, int n) {
        try {
            return n + op.apply(n);
        } catch (NullPointerException expected) {
            return -1;
        } catch (ArithmeticException expected) {
            return -2;
        }
    }

    interface Step { double value(double n, int[] calls); }
    static final class Plus implements Step {
        @Override public double value(double n, int[] calls) { return n + calls[0]; }
    }
    static final class Times implements Step {
        @Override public double value(double n, int[] calls) {
            ++calls[0];
            if (n < 0) throw new IllegalArgumentException();
            return n * calls[0];
        }
    }
    static final class Safe implements Step {
        @Override public synchronized double value(double n, int[] calls) {
            if (!Thread.holdsLock(this)) throw new AssertionError();
            return n - calls[0];
        }
    }
    static double pair(Step step, double n, int[] calls) {
        try {
            return 1 + step.value(n, calls);
        } catch (IllegalArgumentException e) {
            return -1;
        } catch (NullPointerException e) {
            return -2;
        } catch (ArrayIndexOutOfBoundsException e) {
            return -3;
        }
    }
    static void testPair() {
        Step add = new Plus(), mul = new Times();
        int[] calls = {0};
        double sum = 0;
        for (int i = 0; i < 12000; ++i) sum += pair((i & 1) == 0 ? add : mul, i + 0.5, calls);
        sum += pair(new Safe(), 42, calls);
        sum += pair(mul, -1, calls);
        sum += pair(add, 8, new int[0]);
        sum += pair(null, 0, calls);
        sum += pair(mul, 3, calls);
        if (calls[0] != 6002) throw new AssertionError();
        System.out.println((long) sum);
    }

    static void testDispatch() {
        Operation[] operations = {new One(), new Inherited(), new Twice(), new Inverse()};
        // Observe the steady-state receiver after the initial four.
        Operation common = new Last();
        int sum = 0;
        for (int i = 0; i < 10000; i++)
            sum = 31 * sum + choose(i < 4 || i % 7 == 0 ? operations[i & 3] : common, i + 1);
        System.out.println(sum);
        System.out.println(choose(null, 7));
        System.out.println(choose(operations[3], 0));
        System.out.println(choose(new Last(), 3));
        System.out.println(choose(new Locked(), 3));
        System.out.println(choose(operations[2], 17));
    }

    static int advance(State current, State next, int seed, boolean flip) {
        current.index = seed;
        int first = current.index++;
        int sum = first + current.index;
        current = next;
        current.signal = seed + 7;
        sum += current.signal;
        if (flip) current = stored;
        return sum + current.index++;
    }

    static int walk(State current, State next, int n) {
        int sum = 0;
        for (int i = 0; i < n; i++) {
            if (i == 3000) current = next;
            if (i == 4000) current = null;
            try {
                sum += current.index++;
            } catch (NullPointerException expected) {
                current = stored;
                sum--;
            }
        }
        return sum;
    }

    static int readBytes(byte[] current, byte[] other, int n) {
        int sum = 0;
        for (int i = 0; i < n; i++) {
            if (i == 2000) current = other;
            if (i == 3000) current = null;
            try {
                sum += current[i & 1];
            } catch (NullPointerException expected) {
                current = other;
            } catch (ArrayIndexOutOfBoundsException expected) {
                sum--;
            }
        }
        return sum;
    }

    static int readBooleans(boolean[] flags, int n) {
        int count = 0;
        for (int i = 0; i < n; i++) {
            flags[i & 1] = (i & 4) == 0;
            if (flags[i & 1]) count++;
        }
        return count;
    }

    static void testFields(State state, State next) {
        stored = state;
        System.out.println(walk(state, new Other(), 5000));
        System.out.println(walk(null, next, 5000));
        System.out.println(advance(new Other(), next, Integer.MAX_VALUE, false));
        System.out.println(advance(state, new Other(), Integer.MIN_VALUE, true));
        System.out.println(advance(next, next, -7, false));
        try {
            advance(state, null, 1, false);
            throw new AssertionError();
        } catch (NullPointerException expected) {
            System.out.println(state.index);
        }
    }

    static long fields(State state, int n, Object[] xs, Object value) {
        stored = state;
        state.b = (byte) n;
        state.s = (short) (n * 337);
        state.c = (char) (n * -113);
        state.bit = (n & 2) != 0;
        state.d = n * 1.25;
        state.l = (1L << 62) + n;
        state.o = value;
        try {
            xs[0] = value;
            if (xs[0] != stored.o) throw new AssertionError();
        } catch (ArrayStoreException expected) {
            return -4;
        }
        return state.l + state.b + state.s + state.c + (long) state.d + (state.bit ? 1 : 0);
    }

    static int type(Object x) {
        int r = x instanceof Double ? 10 : 0;
        try {
            Number n = (Number) x;
            double v = n.doubleValue();
            return r + (Double.isNaN(v) ? 17 : (int) v);
        } catch (ClassCastException expected) {
            return -5;
        } catch (NullPointerException expected) {
            return -6;
        }
    }

    // A direct call can return an OSR or deoptimization frame. A caller
    // with a handler must still receive ordinary Java exceptions.
    static int work(int n) {
        effects++;
        if (n < 0) throw new IllegalArgumentException();
        int s = 1;
        for (int i = 0; i < n; i++) s = 31 * s + i;
        return s;
    }
    static int calling(int n) {
        if (n == -2) return 0;
        try {
            return 2 + work(n);
        } catch (IllegalArgumentException expected) {
            return -7;
        }
    }

    static int copy(State state, int[] visits, double[] values, int index) {
        if (state.bit) return 17;
        ++visits[0];
        values[index] = -0.5;
        return index;
    }

    static int copyAt(State state, int[] visits, double[] values, int index) {
        try {
            return 10 + copy(state, visits, values, index);
        } catch (ArrayIndexOutOfBoundsException expected) {
            return -8;
        } catch (NullPointerException expected) {
            return -9;
        }
    }

    // Source and destination may be the same object. Deferring the store
    // until after the load would change this method's observable result.
    static int alias(int[] dst, int[] src) {
        ++dst[0];
        return src[0];
    }

    static int guardedLoad(State state) {
        return (int) state.l;
    }

    static int update(State state, Object[] destination, Object value, int index) {
        ++state.index;
        state.o = value;
        state.b = (byte) index;
        destination[index] = value;
        return index;
    }

    static int readAfterWrite(State a, State b) {
        ++a.index;
        return b.index;
    }

    static int updates(State state, Object[] destination, Object value, int index) {
        try {
            return update(state, destination, value, index) + readAfterWrite(state, state);
        } catch (ArrayIndexOutOfBoundsException expected) {
            return -2;
        } catch (ArrayStoreException expected) {
            return -3;
        } catch (NullPointerException expected) {
            return -4;
        }
    }

    static int ordered(int[] both, State state) {
        return alias(both, both) + guardedLoad(state);
    }

    static int low(int n) {
        return switch (n) {
            case -2147483648 -> 1;
            case -2147483647 -> 2;
            case -2147483646 -> 3;
            case -2147483645 -> 4;
            case -2147483644 -> 5;
            default -> -1;
        };
    }

    static int high(int n) {
        return switch (n) {
            case 2147483643 -> 11;
            case 2147483644 -> 12;
            case 2147483645 -> 13;
            case 2147483646 -> 14;
            case 2147483647 -> 15;
            default -> -2;
        };
    }

    static final class Custom extends Number {
        public double doubleValue() { return 12.5; }
        public float floatValue() { return 21.0f; }
        public int intValue() { return -73; }
        public long longValue() { return 19; }
        public int hashCode() { return 871; }
    }

    static int number(Number x) { return x.intValue(); }
    static int checksum(Object x) { return x.hashCode(); }

    static int unit(CharSequence text, int i) {
        try {
            return text.length() * 31 + text.charAt(i);
        } catch (IndexOutOfBoundsException | NullPointerException e) {
            return -1;
        }
    }

    static int queue(ArrayDeque<String> q) {
        try {
            return q.removeFirst().length();
        } catch (NoSuchElementException expected) {
            return -10;
        }
    }

    static int text(String text, char[] data, ArrayDeque<String> q) {
        text.getChars(0, text.length(), data, 1);
        if (!q.isEmpty()) throw new AssertionError();
        q.addFirst(text);
        int n = queue(q);
        if (q.poll() != null) throw new AssertionError();
        return data[n] + checksum(text);
    }

    static Number wrap(double x, Number alternative) {
        if (alternative != null) return alternative;
        return Double.valueOf(x);
    }

    static Object pass(Object x) {
        effects++;
        return x;
    }

    static Number product(Number a, Number b) {
        if (a instanceof Integer) return a;
        return Double.valueOf(a.doubleValue() * b.doubleValue());
    }

    static Number difference(Number a, Number b) {
        return Double.valueOf(a.doubleValue() - b.doubleValue());
    }

    static int combine(double n, Number alternate, Object[] out, double[] values, int action) {
        Number a = wrap(n, alternate);
        Number b = wrap(n + 1, null);
        Number answer;
        switch (action) {
            case 0: answer = product(a, b); break;
            case 1: answer = difference(a, b); break;
            case 2:
                out[0] = a;
                out[1] = a;
                return -1;
            default:
                effects++;
                return 32;
        }
        out[0] = a;
        values[0] = answer.doubleValue();
        return answer.intValue();
    }

    static int combineAt(double n, Number alternate, Object[] out, double[] values, int action) {
        try {
            return combine(n, alternate, out, values, action);
        } catch (ArrayIndexOutOfBoundsException expected) {
            return -11;
        } catch (ArrayStoreException expected) {
            return -12;
        }
    }

    static void testCombined() {
        Object[] out = new Object[2];
        double[] values = new double[1];
        // The first instanceof profile entry answers true for Integer.
        // The copied path needs the second, false answer for Double.
        System.out.println(product(Integer.valueOf(5), null).intValue());
        int sum = 0;
        for (int i = 0; i < 10000; i++) {
            int action = i % 3;
            sum += combineAt(i, null, out, values, action);
            if (action == 2 && out[0] != out[1]) throw new AssertionError();
        }
        System.out.println(sum);
        System.out.println(combineAt(9, new Custom(), out, values, 1));
        System.out.println(combineAt(10, Integer.valueOf(33), out, values, 0));
        System.out.println(combineAt(11, null, out, new double[0], 0));
        System.out.println(((Number) out[0]).intValue());
        System.out.println(combineAt(12, null, new String[2], values, 2));
        System.out.println(combineAt(13, null, out, values, 3));
        System.out.println(combineAt(-0.0, null, out, values, 0));
        System.out.println(1.0 / values[0]);
        System.out.println(combineAt(Double.NaN, null, out, values, 1));
    }

    // Copies of wrap can keep boxes local until a store, identity
    // comparison, generic call or return makes a real object necessary.
    static Number boxes(double x, Number alt, State state, Object[] out, int mode) {
        Number a = wrap(x, alt);
        Number b = wrap(x + 1, null);
        double total = a.doubleValue() + b.doubleValue();
        if (mode == 0) {
            state.d = total;
            return null;
        }
        if (mode == 1) return a;
        out[0] = a;
        state.o = a;
        if (pass(a) != out[0] || state.o != a || a == b) throw new AssertionError();
        return a;
    }

    static void testBoxes(State state, Object[] out) {
        Number custom = new Custom();
        Number held = boxes(-0.0, null, state, out, 1);
        for (int i = 0; i < 20; i++) {
            Number x = boxes(i + 0.25, null, state, out, 2);
            if (out[0] != x || x != state.o || x.doubleValue() != i + 0.25) throw new AssertionError();
        }
        System.out.println(1.0 / held.doubleValue());
        System.out.println(boxes(10, custom, state, out, 2) == custom);
        System.out.println(boxes(3, null, state, new Number[1], 2).intValue());
        try {
            boxes(3, null, state, new String[1], 2);
            throw new AssertionError();
        } catch (ArrayStoreException expected) {
            System.out.println("covariant store checked");
        }
    }

    public static void main(String[] args) {
        testPair();
        System.out.println(receivers());
        System.out.println(inheritedField());
        System.out.println(known());
        byte[] bytes = {(byte) 0x80, 3, (byte) 0xff};
        State state = new State();
        State mode = new State();
        State updated = new State();
        Object[] destination = new Object[1];
        int[] visits = {0};
        int[] both = {5};
        double[] values = {2};
        Object[] xs = new Object[1];
        char[] chars = new char[8];
        ArrayDeque<String> q = new ArrayDeque<>();
        long h = 0;
        for (int i = 0; i < 12000; i++) {
            h += advance(state, mode, i, false);
            h = h * 31 + dispatch(1, bytes, i & 1);
            h += fields(state, i, xs, bytes);
            h += type(Double.valueOf(i * 1.5));
            h += calling(i == 150 ? 10000 : (i & 3) == 0 ? 0 : -2);
            h += copyAt(mode, visits, values, 0);
            h += ordered(both, state);
            h += updates(updated, destination, state, 0);
            h += number(Double.valueOf(i + 0.5));
            h += text((i & 1) == 0 ? "string" : "λ\uD83C\uDF0D", chars, q);
            h += unit("12345678abcdefgh", i & 15);
            h += low(Integer.MIN_VALUE + (i & 7)) + high(Integer.MAX_VALUE - (i & 7));
            boxes(i, i % 100 == 0 ? Integer.valueOf(7) : null, mode, xs, 0);
            h += (long) mode.d;
        }
        for (int i = -140; i <= 140; i++) h = 31 * h + dispatch(i, bytes, 1);
        if (updated.index != 24000 || updated.o != state || destination[0] != state)
            throw new AssertionError();
        h += updates(updated, destination, mode, 255);
        if (updated.index != 24001 || updated.o != mode || updated.b != -1 || destination[0] != state)
            throw new AssertionError();
        h += updates(updated, new String[1], updated, 0);
        if (updated.index != 24002 || updated.o != updated) throw new AssertionError();
        h += updates(updated, null, destination, 1);
        if (updated.index != 24003 || updated.o != destination) throw new AssertionError();
        h += updates(null, destination, mode, 0);
        System.out.println(h);
        System.out.println(unit("12345678", 8) + unit("", -1) + unit(null, 0));
        System.out.println(unit("λ\uD83C\uDF0D", 1) + unit("\uD83C\uDF0D", 1) +
                           unit(new StringBuilder("abc"), 1));
        testFields(state, mode);
        testDispatch();
        System.out.println(readBytes(bytes, new byte[]{-4}, 5000));
        System.out.println(readBytes(null, bytes, 5000));
        System.out.println(readBooleans(new boolean[]{true, false}, 5000));
        System.out.println(dispatch(1, null, 0));
        System.out.println(dispatch(1, bytes, 2));
        System.out.println(dispatch(1, bytes, -1));
        System.out.println(calls);
        System.out.println(finished);
        System.out.println(fields(new Other(), -11, xs, "ok"));
        System.out.println(fields(state, 2, new String[2], bytes));
        System.out.println(fields(state, 3, new String[2], "yes"));
        System.out.println(type(42));
        System.out.println(type(Double.NaN));
        System.out.println(type(null));
        System.out.println(type("no"));
        System.out.println(low(Integer.MAX_VALUE) + high(Integer.MIN_VALUE));
        System.out.println(number(Double.NaN));
        System.out.println(number(Double.POSITIVE_INFINITY));
        System.out.println(number(Double.NEGATIVE_INFINITY));
        System.out.println(number(Long.MAX_VALUE));
        System.out.println(number(new Custom()));
        System.out.println(type(new Custom()));
        System.out.println(checksum(new Custom()));
        System.out.println(queue(q));
        testCombined();
        testBoxes(state, xs);
        System.out.println(calling(10000));
        System.out.println(calling(-1));
        System.out.println(effects);
        System.out.println(copyAt(mode, visits, values, -1));
        System.out.println(copyAt(mode, visits, null, 0));
        mode.bit = true;
        System.out.println(copyAt(mode, visits, null, 0));
        System.out.println(copyAt(null, visits, values, 0));
        System.out.println(visits[0]);
        System.out.println(values[0]);
    }
}
