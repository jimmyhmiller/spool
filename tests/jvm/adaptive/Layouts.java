package fixture;

import java.util.AbstractList;

// Instances of classes with only Java superclasses have a short header.
// Those that extend a class of the runtime have the full one. Mix both at
// the same call, field and type-test sites, in both orders.
public class Layouts {
    interface Value { long get(); }
    static class Plain implements Value, Cloneable {
        int a; long b; Object c; boolean d = true; double e = 0.5;
        Plain(int a) { this.a = a; b = -a; c = this; }
        public long get() { return a + b * 3 + (d ? 1 : 0) + (long) (e * 4); }
        Plain copy() throws CloneNotSupportedException { return (Plain) clone(); }
    }
    static final class Wider extends Plain {
        long f = 7;
        Wider(int a) { super(a); }
        public long get() { return super.get() * f; }
    }
    static final class Empty implements Value { public long get() { return 11; } }
    static class Failure extends RuntimeException implements Value {
        int a; long b = 9;
        Failure(int a) { super("failure " + a); this.a = a; }
        public long get() { return a * b; }
    }
    static final class Nested extends Failure {
        int g = 3;
        Nested(int a) { super(a); }
        public long get() { return super.get() + g; }
    }
    static final class Items extends AbstractList<Object> implements Value {
        int n = 4;
        public Object get(int i) { return i * n; }
        public int size() { return n; }
        public long get() { return size() + (Integer) get(3); }
    }
    static final Value[] ALL = {new Plain(3), new Failure(5), new Wider(2), new Nested(8), new Empty(), new Items()};

    static long call(Value x) { return x.get(); }
    static long plain(Plain x) { return x.a + x.b; }
    static long failure(Failure x) { return x.a + x.b; }
    static int kind(Object x) {
        if (x instanceof Wider) return 1;
        if (x instanceof Failure) return 2;
        if (x instanceof Items) return 3;
        return x instanceof Plain ? 4 : 5;
    }
    // One receiver, a pair with different headers, then more than a site keeps.
    static long run(int n, int first, int count) {
        long sum = 0;
        for (int i = 0; i < n; i++) {
            Value x = ALL[(first + i % count) % ALL.length];
            sum = sum * 31 + call(x) + kind(x);
            if (x instanceof Plain p) { p.a ^= 1; sum += plain(p); }
            if (x instanceof Failure f) { f.a ^= 1; sum += failure(f); }
        }
        return sum;
    }
    static long pair(Value x, Value y, int n) {
        long sum = 0;
        for (int i = 0; i < n; i++) sum += ((i & 3) == 0 ? x : y).get();
        return sum;
    }
    static long fresh(int n) {
        long sum = 0;
        for (int i = 0; i < n; i++) {
            Plain p = new Wider(i);
            p.c = new Failure(i);
            sum += p.get() + ((Failure) p.c).get();
        }
        return sum;
    }
    public static Object make(int a) { return new Plain(a); }

    public static void main(String[] args) throws Exception {
        System.out.println(pair(ALL[0], ALL[0], 5000));
        System.out.println(pair(ALL[0], ALL[1], 5000));
        System.out.println(pair(ALL[3], ALL[2], 5000));
        for (int count = 1; count <= ALL.length; count++)
            for (int first = 0; first < ALL.length; first++)
                System.out.println(run(3000, first, count));
        System.out.println(fresh(5000));
        Plain p = new Plain(6), q = p.copy();
        q.a = 60;
        System.out.println(p.get() + " " + q.get() + " " + (q.c == p) + " " + p.equals(q) + " " + (p.hashCode() == p.hashCode()));
        try { call(null); } catch (NullPointerException e) { System.out.println("null call"); }
        try { plain(null); } catch (NullPointerException e) { System.out.println("null field"); }
        try { Object o = ALL[1]; System.out.println(((Plain) o).a); } catch (ClassCastException e) { System.out.println("cast"); }
        try { throw (Failure) ALL[3]; } catch (Failure e) { System.out.println(e.getMessage() + " " + e.a); }
        System.out.println(((Items) ALL[5]).contains(8) + " " + ALL[5]);
    }
}
