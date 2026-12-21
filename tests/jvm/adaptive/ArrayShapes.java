package fixture;

/** A runtime length that changes after loop promotion. */
public final class ArrayShapes implements Runnable {
    static final int[] lengths = new int[3072];
    volatile double[] saved;
    volatile Object[] references;
    boolean passed;

    long varying(int[] sizes) {
        long count = 0;
        for (int n : sizes) {
            double[] data = new double[n];
            Object[] owners = new Object[n];
            if (data.length != n || owners.length != n) throw new AssertionError();
            if (n != 0) {
                if (data[0] != 0 || data[n - 1] != 0 || owners[n - 1] != null)
                    throw new AssertionError();
                data[0] = -1;
                data[n - 1] = n;
                owners[n - 1] = data;
            }
            saved = data;
            references = owners;
            count += n;
        }
        return count;
    }

    // Rare misses alternate between two values. Neither should replace
    // the dominant length, even after many more misses than initial votes.
    long scattered(int[] sizes) {
        long count = 0;
        for (int n : sizes) {
            double[] data = new double[n];
            if (data.length != n || data[n - 1] != 0) throw new AssertionError();
            data[n - 1] = n;
            saved = data;
            count += n;
        }
        return count;
    }

    public void run() {
        int[] mixed = new int[lengths.length];
        for (int i = 0; i < mixed.length; i++) mixed[i] = (i & 1) == 0 ? 5 : 9;
        for (int i = 0; i < 20; i++) {
            if (varying(mixed) != 7L * mixed.length) throw new AssertionError();
            if (i == 7) System.gc();
            if (references[8] != saved || saved[8] != 9 || saved[0] != -1) throw new AssertionError();
        }
        if (varying(new int[]{0, 1, 15, 16, 250}) != 282) throw new AssertionError();
        try {
            varying(new int[]{9, -1});
            throw new AssertionError();
        } catch (NegativeArraySizeException expected) {
            if (saved.length != 9 || references[8] != saved) throw new AssertionError();
        }
        passed = true;
    }

    public static void main(String[] args) throws InterruptedException {
        ArrayShapes first = new ArrayShapes(), second = new ArrayShapes(), third = new ArrayShapes();
        for (int i = 0; i < lengths.length; i++) lengths[i] = 5;
        if (first.varying(lengths) != 5L * lengths.length) throw new AssertionError();
        Thread a = new Thread(second), b = new Thread(third);
        a.start();
        b.start();
        first.run();
        a.join();
        b.join();
        if (!first.passed || !second.passed || !third.passed) throw new AssertionError();
        for (int i = 0; i < lengths.length; i++) lengths[i] = 6;
        if (first.scattered(lengths) != 6L * lengths.length) throw new AssertionError();
        for (int i = 0; i < lengths.length; i += 16) lengths[i] = (i & 16) == 0 ? 3 : 5;
        for (int i = 0; i < 40; i++)
            if (first.scattered(lengths) != 6L * lengths.length - 2L * (lengths.length / 16))
                throw new AssertionError();
        System.out.println("array shapes verified");
    }
}
