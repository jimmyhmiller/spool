package bench;

/** First readable output and process exit are timed by the parent. */
public final class Startup {
    public static void main(String[] args) {
        System.out.println(42);
        System.out.flush();
    }
}
