package fixture;

/** Compare raw results with the JDK, including both Java floating-point widths. */
public final class Primitives {
    static long integers(int a, int b, long x, long y) {
        int i = a + b ^ a - b ^ a * b ^ -a;
        i += (a << b) ^ (a >> b) ^ (a >>> b);
        i ^= (short) a + (byte) b + (char) a + (int) y;
        long j = x + y ^ x - y ^ x * y ^ -x;
        j += (x << b) ^ (x >> b) ^ (x >>> b);
        j ^= (x & y) | (x ^ y);
        if (b != 0) i ^= (a / b) + (a % b);
        if (y != 0) j ^= (x / y) + (x % y);
        return j ^ i;
    }

    static int signs(double a, double b) {
        return (a == b ? 1 : 0) | (a != b ? 2 : 0) | (a < b ? 4 : 0) |
               (a > b ? 8 : 0) | (a <= b ? 16 : 0) | (a >= b ? 32 : 0);
    }
    static int signs(float a, float b) {
        return (a == b ? 1 : 0) | (a != b ? 2 : 0) | (a < b ? 4 : 0) |
               (a > b ? 8 : 0) | (a <= b ? 16 : 0) | (a >= b ? 32 : 0);
    }
    static double choose(boolean take, double x, double y) {
        return take ? x * x + y : x * y - y;
    }

    static long doubles(double a, double b) {
        long w = Double.doubleToLongBits((a + b) * (a - b) / b);
        w ^= Double.doubleToLongBits(-a);
        w = 31 * w + Double.doubleToLongBits(a * 2.0);
        w ^= Double.doubleToLongBits(a % b);
        w ^= Double.doubleToLongBits(choose(a < b, a, b));
        return w ^ (int) a ^ (long) b ^ signs(a, b);
    }

    static long singles(float a, float b) {
        int w = Float.floatToIntBits((a + b) * (a - b) / b);
        w ^= Float.floatToIntBits(-a);
        w = 31 * w + Float.floatToIntBits(2.0f * a);
        w ^= Float.floatToIntBits(a % b);
        return w ^ (int) a ^ (long) b ^ signs(a, b) ^ Double.doubleToLongBits(a);
    }

    static long mixed(long n) {
        return Float.floatToIntBits((float)n) ^ Double.doubleToLongBits((double)n)
             ^ Float.floatToIntBits((float)(int)n) ^ Double.doubleToLongBits((double)(int)n);
    }

    static long counted(int i, int end, int stop) {
        long result = 0;
        while (i < end && i != stop) {
            result = (result + i) * 31L;
            ++i;
        }
        return result ^ i;
    }

    static long shorter(int end) {
        long acc = 1;
        for (int i = 0; i < end; i++) {
            acc = acc * 13L + i;
            --end; // Cannot use the original bound for the group.
        }
        return acc;
    }

    static long groups() {
        long result = counted(0, 1000000, -1);
        for (int k = 0; k <= 20; ++k) {
            result = result * 31 + counted(Integer.MAX_VALUE - k, Integer.MAX_VALUE, -1);
            result = result * 31 + counted(Integer.MIN_VALUE, Integer.MIN_VALUE + k, 0);
            result = result * 31 + counted(Integer.MAX_VALUE, Integer.MIN_VALUE, 1);
            result = result * 31 + counted(-10, 11, k - 10);
            result = result * 31 + shorter(k);
        }
        return result ^ shorter(100001);
    }

    static int arrayFailures(int[] input, int i) {
        try {
            input[i] += 42;
            return input.length + input[i];
        } catch (NullPointerException ok) {
            return -1;
        } catch (ArrayIndexOutOfBoundsException ok) {
            return -2;
        }
    }

    static long arrays(int count) {
        double[] ds = new double[3];
        float[] fs = new float[3];
        long[] ls = new long[3];
        int[] is = new int[3];
        short[] ss = new short[3];
        char[] cs = new char[3];
        byte[] bs = new byte[3];
        boolean[] zs = new boolean[3];
        long sum = 0;
        for (int i = 0; i < count; ++i) {
            int k = i % 3;
            ds[k] += i * 1.25;
            fs[k] -= i * 0.3f;
            ls[k] += Long.MAX_VALUE - i;
            is[k] ^= i * 65751;
            ss[k] += i;
            cs[k] += i;
            bs[k] -= i;
            zs[k] = !zs[k];
            sum += (long)ds[k] ^ (long)fs[k] ^ ls[k] ^ is[k] ^ ss[k] ^ cs[k] ^ bs[k] ^ (zs[k] ? -1 : 0);
        }
        try {
            sum += ls[count];
            throw new AssertionError();
        } catch (ArrayIndexOutOfBoundsException ok) {
            return sum;
        }
    }

    static long bitMethods(long bits, int single) {
        double x = Double.longBitsToDouble(bits);
        float y = Float.intBitsToFloat(single);
        long z = Double.doubleToRawLongBits(x) ^ Float.floatToRawIntBits(y);
        z = z * 31 + Double.doubleToLongBits(x);
        z = z * 31 + Float.floatToIntBits(y);
        z = z * 31 + (Double.isInfinite(x) ? 1 : 0);
        z = z * 31 + (Double.isFinite(x) ? 1 : 0);
        z = z * 31 + Double.doubleToLongBits(Math.sqrt(Math.abs(x)));
        z = z * 31 + Double.doubleToLongBits(Math.ceil(x));
        return z * 31 + Double.doubleToLongBits(Math.floor(x));
    }

    public static void main(String[] args) {
        long[] ns = {0, 1, -1, 3, -37, 32, 63, 64, 65535, 2147483647, -2147483648,
                     Long.MIN_VALUE, Long.MAX_VALUE, 0x12345678fedcba98L};
        double[] ds = {0.0, -0.0, 1.0, -1.25, 0.1, 1.0e22, -1.0e22, Double.NaN,
                       37, -37, 3, -3, 2147483647.0, 2147483648.0, -2147483648.0, -2147483649.0,
                       Double.MIN_VALUE, Double.MAX_VALUE, Double.NEGATIVE_INFINITY, Double.POSITIVE_INFINITY};
        for (int repeat = 0; repeat < 32; repeat++) {
            long ints = 0, casts = 0, single = 0, twice = 0;
            for (long a : ns) {
                casts = casts * 31 + mixed(a);
                for (long b : ns) ints = 31 * ints + integers((int)a, (int)b, a, b);
            }
            for (double a : ds) {
                for (double b : ds) {
                    single = single * 31 + singles((float)a, (float)b);
                    twice = twice * 31 + doubles(a, b);
                }
            }
            System.out.println(ints + " " + casts + " " + single + " " + twice);
        }
        System.out.println(arrays(10000));
        System.out.println(arrayFailures(null, 0) + " " + arrayFailures(new int[1], -1)
                         + " " + arrayFailures(new int[1], 0));
        System.out.println(groups());
        long h = 0;
        for (int i = 0; i < 6000; i++) {
            double d = ds[i % ds.length];
            h = h * 31 + bitMethods(Double.doubleToRawLongBits(d), Float.floatToRawIntBits((float)d));
            h = h * 31 + bitMethods(0xfff8000000001234L, 0xffc01234);
        }
        System.out.println(h);
    }
}
