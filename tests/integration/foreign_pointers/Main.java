import static foreign_pointers.foreign_pointers.*;

public class Main {
    static void check(boolean condition, String message) {
        if (!condition) throw new AssertionError(message);
    }

    public static void main(String[] args) {
        String a = "a", other = new String("a");
        check(is_null(null), "null is null");
        check(!is_null(a), "object is not null");
        check(same(a, a) && !same(a, other) && !same(a, null) && same(null, null), "==");
        check(same_by_ptr_eq(a, a) && !same_by_ptr_eq(a, other), "ptr::eq");
        check(through_as_ref(a) == a && through_as_ref(null) == null, "as_ref");
        check(through_bytes(a) == a && through_bytes(null) == null, "round trip");
        check(null_pointer() == null, "null constant");
        check(same_bytes(a, a) && !same_bytes(a, other), "identity, not equals");
    }
}
