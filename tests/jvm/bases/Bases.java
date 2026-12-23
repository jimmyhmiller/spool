package fixture;

import clojure.lang.*;
import java.io.*;
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.*;
import java.util.function.Consumer;

/** Classes that extend abstract classes of Java and Clojure, as those of libraries do. */
public class Bases {
    public static class Add extends AFn {
        private final long n;
        public Add(long n) { this.n = n; }
        public Object invoke(Object x) { return ((Number) x).longValue() + n; }
        public Object invoke(Object x, Object y) { return invoke(((Number) x).longValue() + ((Number) y).longValue()); }
    }
    public static class Less extends AFunction {
        public Object invoke(Object x, Object y) { return ((Number) x).longValue() < ((Number) y).longValue(); }
    }
    public static class Rest extends RestFn {
        public int getRequiredArity() { return 1; }
        protected Object doInvoke(Object x, Object more) { return RT.vector(x, more); }
    }
    public static class Count extends ASeq {
        private final int n;
        public Count(int n) { this.n = n; }
        public Object first() { return n; }
        public ISeq next() { return n == 1 ? null : new Count(n - 1); }
        public Obj withMeta(IPersistentMap m) { return this; }
    }
    public static class LateEntry extends clojure.lang.MapEntry {
        public LateEntry(Object k) { super(k, null); }
        public Object val() { return "late " + key(); }
    }
    public static class Pipe extends AbstractQueue<Object> {
        private final LinkedList<Object> items = new LinkedList<>();
        public boolean offer(Object x) { return items.size() < 3 && items.add(x); }
        public Object poll() { return items.poll(); }
        public Object peek() { return items.peek(); }
        public int size() { return items.size(); }
        public Iterator<Object> iterator() { return items.iterator(); }
    }
    public static class Loud extends FilterReader {
        public Loud(Reader in) { super(in); }
        public int read(char[] b, int off, int len) throws IOException {
            int n = in.read(b, off, len);
            for (int i = off; i < off + n; i++) b[i] = Character.toUpperCase(b[i]);
            return n;
        }
    }
    public static class Doubling extends FilterWriter {
        public Doubling(Writer out) { super(out); }
        public void write(int c) throws IOException { super.write(c); out.write(c); }
    }
    public static class Event extends EventObject {
        public final String what;
        public Event(Object source, String what) { super(source); this.what = what; }
        public Object origin() { return source; }
    }
    public static class Names extends ClassValue<String> {
        public int computed = 0;
        protected String computeValue(Class<?> c) { computed++; return c.getSimpleName(); }
    }
    public static class Direct extends AbstractExecutorService {
        private boolean stopped;
        public void execute(Runnable r) { r.run(); }
        public void shutdown() { stopped = true; }
        public List<Runnable> shutdownNow() { stopped = true; return new ArrayList<>(); }
        public boolean isShutdown() { return stopped; }
        public boolean isTerminated() { return stopped; }
        public boolean awaitTermination(long n, TimeUnit unit) { return stopped; }
    }
    public static class Upto extends Spliterators.AbstractSpliterator<Object> {
        private int i = 0;
        private final int n;
        public Upto(int n) { super(n, Spliterator.ORDERED); this.n = n; }
        public boolean tryAdvance(Consumer<? super Object> f) { if (i >= n) return false; f.accept(i++); return true; }
    }
    public static class Sum extends RecursiveTask<Long> {
        private final long from, to;
        public Sum(long from, long to) { this.from = from; this.to = to; }
        protected Long compute() {
            if (to - from < 10) { long s = 0; for (long i = from; i < to; i++) s += i; return s; }
            Sum a = new Sum(from, (from + to) / 2), b = new Sum((from + to) / 2, to);
            a.fork();
            return b.compute() + a.join();
        }
    }
    public static class Tick extends TimerTask {
        public final CountDownLatch latch = new CountDownLatch(2);
        public void run() { latch.countDown(); }
    }
    public static class Brackets extends java.text.Format {
        public StringBuffer format(Object x, StringBuffer b, java.text.FieldPosition p) { return b.append('<').append(x).append('>'); }
        public Object parseObject(String s, java.text.ParsePosition p) { if (!s.startsWith("<")) return null; p.setIndex(s.length()); return s.substring(1, s.length() - 1); }
    }
    public static class Cells {
        static final AtomicIntegerFieldUpdater<Cells> I = AtomicIntegerFieldUpdater.newUpdater(Cells.class, "i");
        static final AtomicLongFieldUpdater<Cells> J = AtomicLongFieldUpdater.newUpdater(Cells.class, "j");
        static final AtomicReferenceFieldUpdater<Cells, Object> R = AtomicReferenceFieldUpdater.newUpdater(Cells.class, Object.class, "r");
        volatile int i = 5;
        volatile long j = 7;
        volatile Object r = "a";
        int plain = 1;
        public Object[] run() {
            Object s = new Object();
            return new Object[] {
                I.incrementAndGet(this), I.getAndAdd(this, 10), i, I.compareAndSet(this, 16, Integer.MAX_VALUE), I.incrementAndGet(this),
                J.getAndDecrement(this), J.updateAndGet(this, x -> x * 3), J.accumulateAndGet(this, 4, Math::max), j,
                R.compareAndSet(this, "a", s), r == s, R.compareAndSet(this, "a", "b"), R.getAndSet(this, "c") == s, R.get(this), R.updateAndGet(this, x -> x + "!") };
        }
        public int race(int threads, int each) throws Exception {
            Thread[] all = new Thread[threads];
            I.set(this, 0);
            for (int t = 0; t < threads; t++) { all[t] = new Thread(() -> { for (int k = 0; k < each; k++) I.incrementAndGet(this); }); all[t].start(); }
            for (Thread t : all) t.join();
            return i;
        }
        public static Object wrong(String name) { return AtomicIntegerFieldUpdater.newUpdater(Cells.class, name); }
    }
    public static class Overloads {
        public final String made;
        public Overloads(String s) { made = "String " + s; }
        public Overloads(Integer i) { made = "Integer " + i; }
        public Overloads(Object o, String s) { made = "Object, String"; }
        public Overloads(Object o, Integer i) { made = "Object, Integer"; }
        public static String of(String s) { return "String " + s; }
        public static String of(Class<?> c) { return "Class " + c; }
        public static String of(Object o) { return "Object " + o; }
        public String on(Number n, String s) { return "Number, String"; }
        public String on(Number n, Class<?> c) { return "Number, Class"; }
        public String on(long n, java.util.List<?> l) { return "long, List"; }
    }
    public static class More extends Overloads {
        public More() { super("more"); }
        @Override public String on(Number n, String s) { return "More: " + super.on(n, s); }
    }
}
