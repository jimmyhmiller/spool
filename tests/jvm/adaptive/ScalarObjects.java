package fixture;

// Check both the scalar fields and the paths that must retain identity.
public final class ScalarObjects {
    static class Entry {
        final String name;
        final int index;
        int unset;
        Entry(String name) {
            this.name = name;
            this.index = -1;
        }
        Entry(int index) {
            this.name = null;
            this.index = index;
        }
    }

    static final class Bits {
        final long id;
        final double amount;
        final float extra;
        final byte flag;
        final boolean enabled;
        final char code;
        final Object ref;
        Bits(long id, double amount, float extra, byte flag, boolean enabled, char code, Object ref) {
            this.amount = amount;
            this.ref = ref;
            this.extra = extra;
            this.id = id;
            this.flag = flag;
            this.code = code;
            this.enabled = enabled;
        }
    }

    static final class Effect {
        final int i;
        Effect(int i) { this.i = i; effects++; }
    }

    static final class Published {
        final int i;
        Published(int i) { this.i = i; saved = this; }
    }

    static final class Mutable {
        volatile int i;
        Mutable(int i) { this.i = i; }
    }

    static final class Pair {
        private long hi;
        private int lo;
        private Object token;
        Pair(long hi, int lo) { this.hi = hi; this.lo = lo; }
        long hi() { return hi; }
        void hi(long x) { hi = x; }
        int lo() { return lo; }
        void lo(int x) { lo = x; }
        Object token() { return token; }
        void token(Object x) { token = x; }
        int sideEffect() { effects++; return lo; }
        synchronized long locked() { return hi; }
    }

    static long update(Pair seed, int trips) {
        Pair pair = new Pair((seed.hi() << 4) + 1, seed.lo() - 1);
        pair.token("initialized");
        for (int i = 0; i < trips; i++) {
            if (i == 7500) System.gc();
            if ((i & 3) == 0) {
                pair.hi(pair.hi() + (pair.lo() & 15));
                pair.lo(pair.lo() + 5);
            } else {
                pair.hi = pair.hi + 7;
                pair.lo = pair.lo - 1;
            }
        }
        if (pair.token() != "initialized") throw new AssertionError();
        return pair.hi() + pair.lo();
    }

    static long guarded(int i, boolean cold) {
        Pair pair = new Pair(i, i);
        if (cold) return pair.sideEffect();
        return pair.hi();
    }

    static long monitored(int i) {
        Pair pair = new Pair(i, i);
        return pair.locked();
    }

    static Object leaked;
    static int save(Pair p) { leaked = p; return p.lo(); }
    static int indirect(int i) {
        Pair p = new Pair(0, i);
        p.lo(save(p) + 1);
        if (leaked != p) throw new AssertionError();
        return p.lo();
    }

    static class Accumulator {
        long n;
        void add(Pair input) {
            n += input.hi;
            input.lo += 3;
        }
    }

    static final class Saving extends Accumulator {
        void add(Pair input) {
            leaked = input;
            input.lo -= 2;
        }
    }

    static long consume(long offset, Pair input) {
        Accumulator receiver = new Accumulator();
        receiver.add(input);
        input.hi(input.hi() + offset);
        return receiver.n;
    }

    static long forwarded(int i) {
        Pair p = new Pair(i, -i);
        long n = consume(1L << 33, p);
        return p.hi() + p.lo() + n;
    }

    static int choose(boolean other, Pair p) {
        Accumulator receiver = other ? new Saving() : new Accumulator();
        receiver.add(p);
        return p.lo;
    }

    static long unknown(int i, boolean other) {
        Pair p = new Pair(i, i);
        int n = choose(other, p);
        return n + p.lo;
    }

    static Pair published;
    static void publish(int delta, Pair input) {
        if (published != null && published != input) throw new AssertionError();
        published = input;
        System.gc();
        input.hi += delta;
        input.lo--;
    }

    static long late(int i, Object token, boolean disclose) {
        Pair p = new Pair(1L << 40, i);
        p.token(token);
        p.lo(p.lo() + 2);
        if (disclose) {
            publish(5, p);
            p.hi(p.hi() + 11);
            publish(7, p);
        }
        return p.hi() + p.lo();
    }

    static int nestedUse(int i, boolean disclose) {
        Pair p = new Pair(i, i);
        if (disclose) p.lo(save(p) + 6);
        return p.lo();
    }

    static Pair ordinary = new Pair(777, 1);
    static Pair prepared(long i, int k) {
        if (k == 0) return ordinary;
        if (k == -1) return null;
        Pair p = new Pair(i, k);
        p.hi += k;
        p.lo(k + 11);
        return p;
    }

    static long repeatedly(int n) {
        long total = 0;
        for (int i = 0; i < n; i++) {
            total += prepared(1L << 32, i & 3).hi();
        }
        return total;
    }

    static long precisely(int i) {
        return prepared(2L << 32, i).hi();
    }

    static int mutate(Pair item, int count) {
        for (int i = 0; i < count; i++) {
            if (i == 9000) System.gc();
            item.lo += 3;
            item.hi ^= item.lo;
        }
        return item.lo;
    }

    static long throughLoop(int i) {
        Pair item = new Pair(i, i);
        int n = mutate(item, i);
        return item.hi + n;
    }

    static int effects;
    static Published saved;
    static Entry escaped;
    static final Entry fallback = new Entry("existing");

    static int direct(String name) {
        Entry e = new Entry(name);
        return e.name.length() + e.index + e.unset;
    }

    static long wide(long id, double amount, float extra, byte flag, boolean enabled, char code, Object ref) {
        Bits b = new Bits(id, amount, extra, flag, enabled, code, ref);
        return b.id + (long) b.amount + (int) b.extra + b.flag +
               (b.enabled ? 200 : 0) + b.code + (b.ref == ref ? 0 : 1);
    }

    static Entry factory(int i) {
        if (i == -2) return null;
        if (i == -1) return fallback;
        if ((i & 1) != 0) return new Entry(i);
        return new Entry("key");
    }

    static int fromFactory(int i) {
        Entry e = factory(i);
        if (i == -3) System.gc();
        return e.name == null ? e.index : e.name.length() + e.index;
    }

    static int two(int i) {
        Entry x = new Entry(i);
        Entry y = new Entry("second");
        return x.index + y.index + y.name.length();
    }

    static int observable(int i) {
        Effect e = new Effect(i);
        Published p = new Published(i);
        Mutable m = new Mutable(i);
        return e.i + p.i + m.i;
    }

    static int escape(int i) {
        Entry e = factory(i);
        escaped = e;
        return e.index;
    }

    static int alias(int i) {
        Entry e = new Entry(i);
        Entry other = e;
        other.unset = 10;
        return e.unset;
    }

    static int reassign(int i) {
        Entry e = new Entry(i);
        if (i < 0) e = fallback;
        return e.index;
    }

    public static void main(String[] args) {
        long sum = 0;
        Pair seed = new Pair(12345678901L, -12345);
        // Train the allocation and then promote inside the long loop
        // with a real, already initialized Pair in the incoming frame.
        for (int i = 0; i < 128; i++) sum += update(seed, 1);
        System.out.println(update(seed, 18000));
        for (int i = 0; i < 15000; i++) {
            sum += direct("hello") + two(i) + fromFactory(i);
            sum += wide(0x1_0000_0000L + i, i / 3.0, -10.5f, (byte) i, (i & 1) == 0, (char) i, fallback);
            sum += observable(i) + escape(i) + alias(i) + reassign(i);
            sum += update(seed, i & 7) + indirect(i) + guarded(i, false) + monitored(i);
            sum += forwarded(i) + unknown(i, false);
            sum += late(i, seed, false) + nestedUse(i, false) + precisely(i) + throughLoop(i & 7);
        }
        if (unknown(13, true) != 22 || ((Pair) leaked).lo != 11) throw new AssertionError();
        if (late(-9, seed, true) != (1L << 40) + 23 - 9 || published.token != seed ||
                published.hi != (1L << 40) + 23 || published.lo != -9) throw new AssertionError();
        if (nestedUse(11, true) != 17 || ((Pair) leaked).lo != 17) throw new AssertionError();
        System.out.println(throughLoop(20000));
        System.out.println(repeatedly(16000));
        System.out.println(repeatedly(16000));
        try {
            precisely(-1);
            throw new AssertionError();
        } catch (NullPointerException expected) {
            System.out.println("null factory");
        }
        System.out.println(update(seed, 18000));
        System.out.println(guarded(7, true));
        try {
            update(null, 1);
            throw new AssertionError();
        } catch (NullPointerException missing) {
            System.out.println("null argument");
        }
        System.out.println(sum);
        System.out.println(effects);
        System.out.println(saved.i);
        System.out.println(escaped.index);
        System.out.println(reassign(-7));
        System.out.println(fromFactory(-1));
        System.out.println(fromFactory(-3));
        try {
            System.out.println(fromFactory(-2));
            throw new AssertionError();
        } catch (NullPointerException expected) {
            System.out.println("null return");
        }
    }
}
