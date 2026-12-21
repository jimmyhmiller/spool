package fixture;

import java.util.ArrayDeque;
import java.util.NoSuchElementException;

public final class LocalDeque {
    static final class Item {
        final int id;
        Item(int id) { this.id = id; }
    }

    static ArrayDeque<Item> published;

    // The long call crosses the promotion threshold with a live Java
    // deque. Further calls may start with private stack storage.
    static int run(int n, boolean collect) {
        ArrayDeque<Item> q = new ArrayDeque<>();
        for (int i = 0; i < n; i++) {
            Item item = new Item(i + 1);
            q.addFirst(item);
        }
        if (collect) System.gc();
        int sum = 0;
        while (!q.isEmpty()) {
            Item item = q.removeFirst();
            sum = 31 * sum + item.id;
            if (collect && item.id == 5) System.gc();
        }
        if (q.poll() != null) throw new AssertionError();
        return sum;
    }

    static int poll(Item first, Item second) {
        ArrayDeque<Item> q = new ArrayDeque<>();
        q.addFirst(first);
        q.addFirst(second);
        return 17 * q.poll().id + q.poll().id;
    }

    static Item remove(Item x) {
        ArrayDeque<Item> q = new ArrayDeque<>();
        if (x != null) q.addFirst(x);
        return q.removeFirst();
    }

    static int escape(Item x) {
        ArrayDeque<Item> q = new ArrayDeque<>();
        q.addFirst(x);
        published = q;
        return q.isEmpty() ? 0 : 1;
    }

    static int bothEnds(Item x, Item y) {
        ArrayDeque<Item> q = new ArrayDeque<>();
        q.addFirst(x);
        q.addLast(y);
        return q.removeFirst().id;
    }

    static int alias(Item x) {
        ArrayDeque<Item> q = new ArrayDeque<>();
        ArrayDeque<Item> other = q;
        q.addFirst(x);
        return other.removeFirst().id;
    }

    public static void main(String[] args) {
        int sum = 0;
        for (int i = 0; i < 55; i++) sum += run(1, false);
        sum += run(4096, true);
        Item a = new Item(9), b = new Item(2);
        for (int i = 0; i < 5500; i++) {
            sum += run(i % 7, false);
            sum += poll(a, b) + remove(a).id;
            sum += escape(b) + bothEnds(a, b) + alias(b);
        }
        System.out.println(sum);
        System.out.println(published.removeFirst().id);
        for (int n : new int[]{0, 1, 15, 16, 17, 23, 1000}) System.out.println(run(n, true));
        try {
            poll(a, null);
            throw new AssertionError();
        } catch (NullPointerException expected) {
            System.out.println("null element");
        }
        try {
            remove(null);
            throw new AssertionError();
        } catch (NoSuchElementException expected) {
            System.out.println("empty");
        }
    }
}
