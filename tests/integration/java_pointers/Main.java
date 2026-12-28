import static java_pointers.java_pointers.*;

public class Main {
    public static class Key {
        private final int id;
        private Key(int id) { this.id = id; }
        public static Key of(int id) { return new Key(id); }
        public int id() { return id; }
    }

    public interface Subscription {
        int id();
        static Subscription of(int id) { return () -> id; }
    }

    /** A class a reflective copy could construct, silently losing identity. */
    public static class Plain {
        public static final Plain INSTANCE = new Plain();
        public static Plain get() { return INSTANCE; }
        public static boolean isSame(Plain value) { return value == INSTANCE; }
    }

    public static boolean isNull(Subscription value) {
        return value == null;
    }

    static void check(boolean condition, String message) {
        if (!condition) throw new AssertionError(message);
    }

    public static void main(String[] args) {
        check(null_interface(), "null interface pointer");
        check(null_class(), "null class pointer");
        check(returned_null() == null, "returned null");
        check(sum_classes() == 777, "array of objects: " + sum_classes());
        check(same_object(), "identity through an array");
        check(sum_interfaces() == 77, "array of interfaces: " + sum_interfaces());
    }
}
