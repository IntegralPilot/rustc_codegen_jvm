import java.util.ArrayList;
import java.util.function.Function;
import static java_generics.java_generics.*;

public class Main {
    static void check(boolean condition, String message) {
        if (!condition) throw new AssertionError(message);
    }

    @SuppressWarnings({"unchecked", "rawtypes"})
    public static void main(String[] args) {
        Function raw = (Function) (Object) longest();
        check("abc".equals(raw.apply("abc")), "first");
        check("abc".equals(raw.apply("a")), "keeps longest");
        check("abcdef".equals(raw.apply("abcdef")), "longer");
        try {
            raw.apply(1);
            throw new AssertionError("wrong type accepted");
        } catch (ClassCastException expected) {
        }
        Function<String, String> twice = value -> value + value;
        check(applied_length(twice, "ab") == 4, "Java implementation");
        check(last_length(new ArrayList<>(), "four") == 4, "generic bindings");
    }
}
