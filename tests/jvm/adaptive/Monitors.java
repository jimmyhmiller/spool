package fixture;

/** All calls, including primitive return paths and resumed frames,
 * own exactly one monitor until the method has returned or thrown. */
public final class Monitors implements Runnable {
    private static final Monitors shared = new Monitors();
    private static long total;
    private long visits;

    static synchronized long stat(long n) {
        if (!Thread.holdsLock(Monitors.class)) throw new AssertionError();
        total += n;
        return n ^ Long.MIN_VALUE;
    }

    private synchronized void tick() {
        if (!Thread.holdsLock(this)) throw new AssertionError();
        visits++;
    }

    synchronized double add(double n, int count) {
        tick();
        if (!Thread.holdsLock(this)) throw new AssertionError();
        double r = n;
        if (count != 0) {
            for (int i = 0; i < count; i++) r += i;
            if (!Thread.holdsLock(this)) throw new AssertionError();
            if (count < 0) throw new IllegalArgumentException();
        }
        return r;
    }

    static long step(Monitors instance, int n, int count) {
        long value = stat(n);
        try {
            return Double.doubleToRawLongBits(instance.add(n + 0.5, count)) ^ value;
        } catch (IllegalArgumentException expected) {
            return 19;
        } catch (NullPointerException expected) {
            return 23;
        } finally {
            if (Thread.holdsLock(Monitors.class) || (instance != null && Thread.holdsLock(instance)))
                throw new AssertionError();
        }
    }

    public void run() {
        for (int i = 1; i <= 3000; ++i) {
            if (step(shared, i, 0) != (Double.doubleToRawLongBits(i + 0.5) ^ (i ^ Long.MIN_VALUE)))
                throw new AssertionError();
        }
    }

    public static void main(String[] args) throws InterruptedException {
        long sum = 0;
        for (int i = 1; i <= 4096; i++) {
            sum += step(shared, i, 0);
            sum += step(shared, -i, 0);
        }
        sum ^= step(shared, 41, 90000);
        sum ^= step(shared, 53, -1);
        sum ^= step(null, 61, 0);
        Thread[] threads = new Thread[4];
        for (int i = 0; i < threads.length; i++) threads[i] = new Thread(shared);
        for (Thread t : threads) t.start();
        for (Thread t : threads) t.join();
        if (shared.visits != 8194 + 3000 * 4 || total != 155 + 3000L * 3001 * 2)
            throw new AssertionError();
        System.out.println(sum ^ total ^ shared.visits);
    }
}
