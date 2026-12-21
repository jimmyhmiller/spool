package fixture;

/** The helper and its factory each fit a small budget, but together they exceed it. */
public final class FactoryBudget {
    static final class Cell {
        final int value;
        Cell(int n) { value = n; }
    }

    static int calls;
    static Cell create(int n) {
        calls++;
        return new Cell(n);
    }

    static int read(int n) {
        Cell c = create(n);
        return c.value + 1;
    }

    static int outer(int n) { return read(n) + 2; }

    public static void main(String[] args) {
        int sum = 0;
        // Profile the helper independently before compiling its caller.
        for (int i = 0; i < 3000; i++) sum += read(i);
        for (int i = 0; i < 9000; i++) {
            int value = outer(i);
            if (value != i + 3) throw new AssertionError();
            sum += value;
        }
        if (calls != 12000) throw new AssertionError();
        System.out.println(sum);
    }
}
