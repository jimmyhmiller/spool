package fixture;

/** A superclass call keeps its receiver and bypasses the override.
 * A virtual call inside it still dispatches normally. */
public final class Special {
    private static int created, cleanup, calls, caught;

    static class Parent {
        final int bias;
        Parent(int bias) { this.bias = bias; created++; }
        int extra(int n) { return n; }
        long compute(int n) {
            try {
                if (n == 4017) throw new IllegalArgumentException();
                return ((long) bias << 37) + extra(n);
            } finally {
                cleanup++;
            }
        }
        synchronized int locked() { return bias; }
    }

    static class Child extends Parent {
        Child(int bias) { super(bias + 1); }
        @Override int extra(int n) { return n * 2; }
        @Override long compute(int n) {
            try {
                return super.compute(n) + super.locked();
            } catch (IllegalArgumentException bad) {
                caught++;
                return -73;
            }
        }
        private int use(int n) { calls++; return n ^ bias; }
        int read(Child other, int n) {
            try {
                // javac --release 8 emits invokespecial for this private call.
                return other.use(n);
            } catch (NullPointerException missing) {
                caught++;
                return 43;
            }
        }
    }

    static final class Leaf extends Child {
        Leaf(int bias) { super(bias); }
        @Override int extra(int n) { return n - 7; }
        @Override synchronized int locked() { return -145; }
    }

    static volatile Child saved;

    static int fixed(Child arg, int n) {
        if (n < 0) return 0;
        return arg.extra(n) ^ arg.bias;
    }

    static int changed(Child arg, int n) {
        if (n == 6001) arg = null;
        if (n == 6002) arg = new Leaf(7);
        try {
            return arg.extra(n) + arg.bias;
        } catch (NullPointerException e) {
            return -1;
        }
    }

    static int direct(int n) {
        Child c = new Child(n);
        saved = c;
        int value = c.extra(n) + fixed(c, n) + changed(c, n);
        if (n == 6003) c = new Leaf(18);
        return value ^ c.extra(n);
    }

    static int loop(int n) {
        Child c = new Child(11);
        int result = 0;
        for (int i = 0; i < n; i++) {
            result += c.extra(i);
            if (i == 5693) c = new Leaf(12);
        }
        return result;
    }

    public static final class Holder {
        public final Parent item;
        Holder(Parent item) { this.item = item; }

        int read(int n, java.lang.reflect.Field change, Parent next) throws Exception {
            int result = n;
            try {
                result += item.bias;
                result ^= item.bias + n;
                if (change != null) change.set(this, next);
                result += item.extra(n);
                result += item.bias;
                return result ^ item.bias;
            } catch (NullPointerException e) {
                return result + 17;
            }
        }
    }

    public static void main(String[] args) throws Exception {
        long sum = 0;
        Child other = new Leaf(83);
        for (int i = 0; i < 8000; i++) {
            Child c = i < 5000 ? new Child(i) : new Leaf(-i);
            sum += c.compute(i) ^ c.read(i == 6101 ? null : other, i);
        }
        if (created != 8001 || cleanup != 8000 || calls != 7999 || caught != 2)
            throw new AssertionError();
        System.out.println(sum);
        for (int i = 0; i < 8000; i++) sum += direct(i);
        System.out.println(sum ^ loop(18000));
        Holder holder = new Holder(new Child(30));
        Holder empty = new Holder(null);
        java.lang.reflect.Field change = Holder.class.getField("item");
        change.setAccessible(true);
        for (int i = 0; i < 8000; i++) {
            sum += holder.read(i, null, null);
            if (i == 6103) sum += holder.read(i, change, new Child(41));
            if (i == 6203) sum += holder.read(i, change, other);
            if (i == 6503) sum += empty.read(i, null, null);
            if (i == 7903) sum += holder.read(i, change, null);
        }
        System.out.println(sum);
    }
}
