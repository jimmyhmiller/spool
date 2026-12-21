package fixture;

/** Reclaim the cost of a constructor and getter after scalar replacement.
 * A helper that now fits unlocks replacement of the second object. */
public final class Budget {
    static final class Cell {
        int value;
        Cell(int value) { this.value = value; }
        int get() { return value; }
    }

    static int visits;
    static void add(Cell c, int x) { c.value += 3 * x; visits++; }

    static int through(int n) {
        Cell first = new Cell(n);
        int value = first.get();
        Cell second = new Cell(n + 1);
        add(second, value);
        return second.get();
    }

    public static void main(String[] args) {
        int sum = 0;
        for (int i = 0; i < 12000; i++) {
            int v = through(i);
            if (v != 4 * i + 1) throw new AssertionError();
            sum += v;
        }
        if (visits != 12000) throw new AssertionError();
        System.out.println(sum);
    }
}
