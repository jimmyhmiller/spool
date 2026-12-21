package fixture;

import java.lang.reflect.Field;

public final class FinalFields {
    private static int initializations;

    static final class Values {
        private static int init() { initializations++; return -9; }
        static final int NUMBER = init();
        static final long WIDE = 0x123456789abcdef0L + NUMBER;
        static final float SINGLE = NUMBER / 4f;
        static final double REAL = NUMBER / 8.0;
        static final Object EMPTY = null;
        static final Object KEY = new Object();
        static final int[] DATA = {NUMBER};
        static volatile int changing = NUMBER;
    }

    // make-final.py marks token final after javac has emitted the writes.
    public static final class Writes {
        public static int token = 3;
        public static final int stable = token + 7;
        static int read() { return token + stable; }
        static void own(int value) { token = value; }
    }

    static long value(Object key) {
        if (Values.KEY != key || Values.EMPTY != null) throw new AssertionError();
        return Values.WIDE ^ (Values.NUMBER + Values.changing + Values.DATA[0])
            ^ Float.floatToRawIntBits(Values.SINGLE) ^ Double.doubleToRawLongBits(Values.REAL);
    }

    static void external(int value) { Writes.token = value; }

    public static void main(String[] args) throws Exception {
        Class<?> type = Values.class;
        if (initializations != 0) throw new AssertionError();
        Object key = Values.KEY;
        long total = 0;
        for (int i = 0; i < 4096; i++) {
            Values.changing = -i;
            Values.DATA[0] = i * 2;
            total += value(key) + Writes.read();
        }
        System.out.println(total);
        System.out.println(initializations);
        Field field = Writes.class.getField("token");
        field.setAccessible(true);
        try {
            field.set(null, Integer.valueOf(22));
            throw new AssertionError();
        } catch (IllegalAccessException expected) {
            System.out.println(Writes.read());
        }
        int rejected = 0;
        for (int i = 0; i < 16; i++) {
            try { Writes.own(90 + i); } catch (IllegalAccessError e) { rejected++; }
            try { external(i); } catch (IllegalAccessError e) { rejected++; }
            total += Writes.read();
        }
        System.out.println(total);
        System.out.println(rejected);
        System.out.println(Writes.read());
    }
}
