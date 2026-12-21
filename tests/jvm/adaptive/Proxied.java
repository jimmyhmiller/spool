package fixture;

// Classes that Clojure extends with proxy. Compiled code reads the fields of
// a proxy like those of any other instance, and calls what it overrides.
public class Proxied {
    public interface Named { default String name() { return "named " + this.label(); } String label(); }
    public static abstract class Shape implements Named {
        int side; long scale = 2; Object last; public double weight = 0.5;
        protected Shape(int side) { this.side = side; last = label(); }
        protected Shape(int side, long scale) { this(side); this.scale = scale; }
        public abstract int corners();
        public int area() { return side * side; }
        public long twice() { return scale * area(); }
        public String label() { return "shape"; }
        protected String hidden() { return "hidden " + side; }
        public String reveal() { return hidden(); }
        public Object last() { return last; }
    }
    public static class Square extends Shape {
        public Square(int side) { super(side); }
        public int corners() { return 4; }
    }
    public static final class Closed { public Closed() {} }

    static long read(Shape s) { return s.side + s.scale * 3 + s.area() + s.corners(); }
    // Warm up with compact instances only, then with what Clojure passes.
    public static long sum(Shape[] shapes, int n) {
        long sum = 0;
        for (int i = 0; i < n; i++) {
            Shape s = shapes[i % shapes.length];
            s.last = shapes;
            sum = sum * 31 + read(s) + s.twice();
            s.side ^= 1;
        }
        return sum;
    }
    public static Shape[] shapes(int n) {
        Shape[] out = new Shape[n];
        for (int i = 0; i < n; i++) out[i] = new Square(i);
        return out;
    }
    public static String describe(Named x) { return x.name(); }
    public static int side(Shape s) { return s.side; }
    public static boolean same(Object x, Object y) { return x.equals(y) && x.hashCode() == y.hashCode(); }
}
