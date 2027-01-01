import static interop_objects.interop_objects.*;

public class Main {
    static int runs;
    public static Runnable field = () -> runs += 100;

    public static void ran() {
        runs++;
    }

    public static void accept(Runnable value) {
        if (value == null) throw new AssertionError("Rust object arrived as null");
        value.run();
    }

    public static void acceptBox(Runnable value) {
        accept(value);
    }

    public static Runnable supply() {
        return () -> runs += 10;
    }

    public static void main(String[] args) {
        leaked_empty();
        boxed_empty();
        run_supplied();
        run_field();
        field.run();
        if (runs != 113) throw new AssertionError("runs " + runs);
        leaked_then_coerced();
        from_factory();
        borrowed_empty();
        if (runs != 116) throw new AssertionError("runs " + runs);
    }
}
