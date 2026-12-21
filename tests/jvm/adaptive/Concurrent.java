package fixture;

/** Race the same method's promotion and invalidation from multiple Java
 * threads. Objects live across OSR, collections, calls and a guard miss. */
public final class Concurrent implements Runnable {
    static int finished;
    static final String[] keys = new String[1024];
    final int id;
    long result;

    Concurrent(int id) { this.id = id; }

    static synchronized void complete() { finished++; }

    static long shared(int id, Adaptive.Step op, Adaptive.Step next) {
        long[] saved = {Long.MAX_VALUE - id, 0};
        double weight = 0.25;
        long x = id;
        for (int i = 0; i < 80000; ++i) {
            if ((i & 16383) == 8192) {
                saved[1] += x;
                System.gc();
            }
            if (i == 50000 + id) op = next;
            weight += (i & 7) * 0.5;
            x = op.apply(x, i);
        }
        return saved[0] ^ saved[1] ^ x ^ Double.doubleToLongBits(weight);
    }

    public void run() {
        int checksum = 0;
        for (int i = 0; i < 8192; ++i) {
            String text = keys[i & 1023];
            if ((id & 1) == 0) checksum += text.length();
            checksum ^= text.hashCode();
            if ((id & 1) != 0) checksum += text.length();
        }
        values.set(id + 1);
        result = shared(id, new Adaptive.Add(), new Adaptive.Mix()) ^ checksum;
        for (int i = 0; i < 5000; ++i) {
            if (values.get() != id + 1) throw new AssertionError();
        }
        values.remove();
        if (values.get() != null) throw new AssertionError();
        values.set(null);
        if (values.get() != null) throw new AssertionError();
        complete();
    }

    static final ThreadLocal<Integer> values = new ThreadLocal<>();

    public static void main(String[] args) throws InterruptedException {
        for (int i = 0; i < keys.length; i++) {
            keys[i] = new String(new char[]{(char) (i * 11), (char) (i * 31), (char) (i * 13)});
        }
        Thread[] threads = new Thread[4];
        Concurrent[] workers = new Concurrent[threads.length];
        for (int i = 0; i < threads.length; i++) {
            workers[i] = new Concurrent(i);
            threads[i] = new Thread(workers[i]);
        }
        for (Thread t : threads) t.start();
        for (Thread t : threads) t.join();
        if (finished != threads.length) throw new AssertionError();
        for (Concurrent w : workers) System.out.println(w.result);
    }
}
