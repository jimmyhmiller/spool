package fixture;

import com.sun.management.ThreadMXBean;
import java.lang.management.ManagementFactory;

public final class Allocation implements Runnable {
    static volatile byte[] keep;
    static final ThreadMXBean bean = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    boolean passed;
    static final class Packet {
        int index;
        byte[] data;
    }
    volatile Packet latest;
    volatile Double number;

    // Run the same compiled method on multiple threads. Both allocation
    // sites escape, so each thread must be charged even on the fast path.
    void publish(int i) {
        Packet packet = new Packet();
        byte[] data = new byte[32];
        if (packet.index != 0 || packet.data != null || data[31] != 0) throw new AssertionError();
        data[31] = (byte) i;
        packet.index = i;
        packet.data = data;
        latest = packet;
        long bits = (i & 1) == 0 ? 0x8000000000000000L : 0x7ff8000000000001L + i;
        double value = Double.longBitsToDouble(bits);
        Double a = Double.valueOf(value);
        number = a;
        if (number != a || number == Double.valueOf(value) || Double.doubleToRawLongBits(number) != bits)
            throw new AssertionError();
    }

    // These sites see a stable positive size, then an unexpected size.
    // Dirty the storage to check that reused slots really are reset.
    static int arrays(int n, boolean collect) {
        byte[] b = new byte[n];
        int[] i = new int[n];
        short[] s = new short[n];
        long[] j = new long[n];
        float[] f = new float[n];
        double[] d = new double[n];
        char[] c = new char[n];
        boolean[] z = new boolean[n];
        Object[] a = new Object[n];
        int[][] nested = new int[n][];
        if (n == 0) return a.length + nested.length + i.length;
        for (int k = 0; k < n; k++) {
            if (b[k] != 0 || i[k] != 0 || s[k] != 0 || j[k] != 0 || f[k] != 0 || d[k] != 0
                    || c[k] != 0 || z[k] || a[k] != null || nested[k] != null)
                throw new AssertionError();
            b[k] = -8;
            i[k] = k + 2;
            s[k] = -3;
            j[k] = 77;
            f[k] = 11;
            d[k] = -5;
            c[k] = 'Z';
            z[k] = true;
            a[k] = b;
            nested[k] = i;
        }
        if (collect) System.gc();
        if (a[0] != b || nested[0] != i || !z[0] || b[0] != -8 || s[0] != -3 || j[0] != 77
                || f[0] != 11 || d[0] != -5 || c[0] != 'Z') throw new AssertionError();
        return nested[0][n - 1];
    }

    static int empty(int n) {
        return new long[n].length + new Object[n].length;
    }

    static int literals(int value) {
        boolean[] flags = {false, true};
        byte[] bytes = {0, -1};
        short[] shorts = {0, 1};
        char[] letters = {0, 'X'};
        int[] numbers = {0, 0, value, 0};
        long[] longs = {0, -1};
        float[] floats = {0, -0f};
        double[] doubles = {0, -0d};
        String[] words = {null, "word"};
        String[][] groups = {null, words};
        if (flags[0] || !flags[1] || bytes[0] != 0 || bytes[1] != -1 || shorts[0] != 0
                || shorts[1] != 1 || letters[0] != 0 || letters[1] != 'X'
                || numbers[0] != 0 || numbers[1] != 0 || numbers[3] != 0
                || longs[0] != 0 || longs[1] != -1 || words[0] != null || groups[0] != null
                || groups[1] != words || Float.floatToRawIntBits(floats[0]) != 0
                || Float.floatToRawIntBits(floats[1]) != Integer.MIN_VALUE
                || Double.doubleToRawLongBits(doubles[0]) != 0
                || Double.doubleToRawLongBits(doubles[1]) != Long.MIN_VALUE)
            throw new AssertionError();
        return numbers[2];
    }

    public void run() {
        for (int i = 0; i < 4000; i++) publish(i);
        long before = bean.getCurrentThreadAllocatedBytes();
        for (int i = 0; i < 12000; i++) {
            publish(i);
            if (i == 4097) System.gc();
            if (latest.index != i || latest.data[31] != (byte) i) throw new AssertionError();
        }
        if (bean.getCurrentThreadAllocatedBytes() - before < 12000 * 40) throw new AssertionError();
        for (int i = 0; i < 6000; ++i) {
            if (arrays(7, i == 4001) != 8 || empty(0) != 0 || literals(i) != i) throw new AssertionError();
        }
        if (arrays(0, false) != 0 || arrays(200, false) != 201 || empty(4) != 8)
            throw new AssertionError();
        try {
            arrays(-1, false);
            throw new AssertionError();
        } catch (NegativeArraySizeException expected) {
            // The exception belongs to the first allocation.
        }
        long start = bean.getCurrentThreadAllocatedBytes();
        for (int i = 0; i < 128; i++) keep = new byte[4096];
        System.gc();
        long middle = bean.getCurrentThreadAllocatedBytes();
        keep = new byte[1024];
        long end = bean.getCurrentThreadAllocatedBytes();
        passed = start >= 0 && middle - start >= 128 * 4096 && end - middle >= 1024;
    }

    public static void main(String[] args) throws InterruptedException {
        if (!bean.isThreadAllocatedMemorySupported()) throw new AssertionError();
        bean.setThreadAllocatedMemoryEnabled(false);
        if (bean.isThreadAllocatedMemoryEnabled() || bean.getCurrentThreadAllocatedBytes() != -1)
            throw new AssertionError();
        bean.setThreadAllocatedMemoryEnabled(true);
        if (!bean.isThreadAllocatedMemoryEnabled()) throw new AssertionError();
        Allocation first = new Allocation(), second = new Allocation(), third = new Allocation();
        first.run();
        Thread t = new Thread(second), u = new Thread(third);
        t.start();
        u.start();
        t.join();
        u.join();
        if (!first.passed || !second.passed || !third.passed) throw new AssertionError();
        System.out.println("allocation counts checked");
    }
}
