package fixture;

/** Recheck array layouts on OSR, on reassignment and on entry to copied calls. */
public final class ArrayArguments {
    private static double move(Object[] source, Object[] dest, double[] values, int i) {
        dest[i] = source[i];
        double x = values[i];
        values[i] = x + 1;
        return x;
    }

    private static double run(Object[] source, Object[] dest, double[] data) {
        double sum = 0;
        double[] empty = new double[0], numbers = data;
        Object[] out = dest;
        String[] strings = {"abc", "def"};
        int errors = 0;
        for (int i = 0; i < 15000; ++i) {
            if (i == 4103) out = strings;
            if (i == 4105) out = dest;
            if (i == 5386) numbers = null;
            if (i == 5387) numbers = data;
            if (i == 6900) {
                // The first load on the operand stack predates the second definition.
                sum += numbers[(numbers = empty).length];
                dest[0] = null;
            }
            if (i == 6901) {
                if (out[0] != source[0]) throw new AssertionError();
                numbers = data;
            }
            if (i == 7000) System.gc();
            if (i == 8051) out = source;
            if (i == 8054) out = dest;
            int index = i == 9111 ? -1 : i & 1;
            try {
                sum += move(source, out, numbers, index);
            } catch (ArrayIndexOutOfBoundsException e) {
                ++errors;
            } catch (ArrayStoreException e) {
                errors += 10;
            } catch (NullPointerException e) {
                errors += 100;
            }
        }
        if (errors != 112 || strings[0] != source[0] || strings[1] != "def") throw new AssertionError();
        return sum;
    }

    static class Entry {}
    static final class Special extends Entry {}

    static void assign(Object[] array, int index, Object item) {
        array[index] = item;
    }

    static int checked(Object[] array, int index, Object item) {
        try {
            assign(array, index, item);
            if (array[index] != item) throw new AssertionError();
            return 1;
        } catch (ArrayStoreException badType) {
            return 2;
        } catch (ArrayIndexOutOfBoundsException bounds) {
            return 3;
        } catch (NullPointerException missing) {
            return 4;
        }
    }

    static void covariance() {
        Entry[] entries = new Entry[1];
        Entry one = new Entry();
        Object[] objects = new Object[1];
        int n = 0;
        for (int i = 0; i < 12000; i++) {
            n += checked(entries, 0, one);
            n += checked(objects, 0, "x");
        }
        System.gc();
        if (checked(entries, 0, "x") != 2 || entries[0] != one) throw new AssertionError();
        if (checked(new Special[1], 0, one) != 2 || checked(entries, 0, new Special()) != 1 ||
            checked(null, 0, one) != 4 || checked(entries, -1, "x") != 3 ||
            checked(entries, 0, null) != 1 || checked(new String[1], 0, one) != 2 ||
            checked(new String[1][], 0, new String[1]) != 1) throw new AssertionError();
        System.out.println(n);
    }

    public static void main(String[] args) {
        covariance();
        System.out.println((long) run(new Object[]{"ok", 8}, new Object[2], new double[]{1, 2}));
    }
}
