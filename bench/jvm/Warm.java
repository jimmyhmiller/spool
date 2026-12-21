package bench;

/**
 * The same class file drives both VMs. Each batch computes four grids,
 * integer ranges or integrals. Every return value escapes the timed region and is verified.
 */
public final class Warm {
    static long mandelbrot(int width, int height, int limit, double shift) {
        long sum = 0;
        for (int row = 0; row < height; ++row) {
            double cy = (row + 0.5) * 2.0 / height - 1.0;
            for (int col = 0; col < width; ++col) {
                double cx = (col + 0.5) * 3.0 / width - 2.0 + shift;
                double x = 0.0, y = 0.0, xx = 0.0, yy = 0.0;
                int n = 0;
                while (n < limit && xx + yy <= 4.0) {
                    y = 2.0 * x * y + cy;
                    x = xx - yy + cx;
                    xx = x * x;
                    yy = y * y;
                    ++n;
                }
                sum += n;
            }
        }
        return sum;
    }

    static long collatz(int first, int count) {
        long sum = 0;
        for (int start = first; start < first + count; ++start) {
            long x = start;
            int steps = 0;
            while (x != 1) {
                x = (x & 1) == 0 ? x >>> 1 : 3 * x + 1;
                ++steps;
            }
            sum += steps;
        }
        return sum;
    }

    interface Integrand { double value(double x); }
    static final class Arc implements Integrand {
        public double value(double x) { return 4.0 / (1.0 + x * x); }
    }

    // Midpoint quadrature through an interface call at every point.
    static long integrate(Integrand f, int count, double upper) {
        double step = upper / count;
        double sum = 0.0;
        for (int i = 0; i < count; ++i) sum += f.value((i + 0.5) * step);
        return Double.doubleToLongBits(sum * step);
    }

    static long compute(int kernel, Integrand f, int size, int input) {
        if (kernel == 0) return mandelbrot(size, size * 2 / 3, 128, input / 4096.0);
        if (kernel == 1) return collatz(1 + input * 41, size);
        return integrate(f, size, 1.0 + input / 4096.0);
    }

    public static void main(String[] args) {
        if (args.length != 4) throw new IllegalArgumentException("kernel size warmup samples");
        int kernel;
        if (args[0].equals("mandelbrot")) kernel = 0;
        else if (args[0].equals("collatz")) kernel = 1;
        else if (args[0].equals("integrate")) kernel = 2;
        else throw new IllegalArgumentException(args[0]);
        Integrand f = new Arc();
        int size = Integer.parseInt(args[1]);
        int warmup = Integer.parseInt(args[2]);
        int samples = Integer.parseInt(args[3]);
        if (size < 3 || size > 20000000 || warmup < 0 || samples < 1) throw new IllegalArgumentException();
        // Let the parent observe the first useful result immediately. All I/O
        // after this point waits until the end of the timed series.
        long begin = System.nanoTime();
        long first = compute(kernel, f, size, 0);
        long firstTime = System.nanoTime() - begin;
        System.out.println(first);
        System.out.flush();
        long[] durations = new long[4 * (warmup + samples)];
        long[] results = new long[durations.length];
        for (int i = 0; i < warmup + samples; ++i) {
            int seed = i * 5;
            long start = System.nanoTime();
            long a = compute(kernel, f, size, seed & 15);
            long one = System.nanoTime();
            long b = compute(kernel, f, size, (seed + 1) & 15);
            long two = System.nanoTime();
            long c = compute(kernel, f, size, (seed + 2) & 15);
            long three = System.nanoTime();
            long d = compute(kernel, f, size, (seed + 3) & 15);
            long end = System.nanoTime();
            durations[4*i] = one - start;
            durations[4*i+1] = two - one;
            durations[4*i+2] = three - two;
            durations[4*i+3] = end - three;
            results[4*i] = a;
            results[4*i+1] = b;
            results[4*i+2] = c;
            results[4*i+3] = d;
        }
        System.out.println(firstTime);
        for (int i = 0; i < durations.length; ++i)
            System.out.println(durations[i] + " " + results[i]);
    }
}
