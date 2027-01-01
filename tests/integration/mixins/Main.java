import java.lang.annotation.*;
import java.lang.reflect.*;
import java.util.*;
import java.util.jar.JarFile;
import testmixin.TargetAccessor;

public class Main {
    public static class Target {}
    @Retention(RetentionPolicy.CLASS) public @interface Mixin { Class<?>[] value(); }
    @Retention(RetentionPolicy.RUNTIME) public @interface At { String value(); }
    @Retention(RetentionPolicy.RUNTIME) public @interface Inject { String[] method(); At[] at(); }
    @Retention(RetentionPolicy.RUNTIME) public @interface ModifyArg { String[] method(); }
    @Retention(RetentionPolicy.RUNTIME) public @interface Local { String value(); }
    @Retention(RetentionPolicy.RUNTIME) public @interface Shadow {}
    @Retention(RetentionPolicy.RUNTIME) public @interface Unique {}
    @Retention(RetentionPolicy.RUNTIME) public @interface Overwrite {}
    @Retention(RetentionPolicy.RUNTIME) public @interface Accessor { String value() default ""; }
    @Retention(RetentionPolicy.RUNTIME) public @interface Invoker { String value() default ""; }

    static final List<Long> records = new ArrayList<>();
    public static void record(long value) { records.add(value); }
    public static int length(String value) { return value.length(); }

    static void check(boolean condition, String message) {
        if (!condition) throw new AssertionError(message);
    }

    static Method method(Class<?> owner, String name, Class<?>... parameters) throws Exception {
        Method method = owner.getDeclaredMethod(name, parameters);
        method.setAccessible(true);
        return method;
    }

    public static void main(String[] args) throws Exception {
        Class<?> mixin = Class.forName("testmixin.TargetMixin");

        // Shape: nothing a Java mixin would not contain.
        check(mixin.getSuperclass() == Object.class, "superclass");
        check(mixin.getDeclaredConstructors().length == 0, "constructors");
        Set<String> names = new TreeSet<>();
        for (Method m : mixin.getDeclaredMethods()) {
            names.add(m.getName());
            check(!(Modifier.isStatic(m.getModifiers()) && !Modifier.isPrivate(m.getModifiers())),
                "non-private static " + m.getName());
            check(!m.getName().equals("eq") && !m.getName().startsWith("rustCopy")
                && !m.getName().contains("relative"), "unexpected member " + m.getName());
        }
        for (Class<?> i : mixin.getInterfaces()) {
            check(!i.getName().equals("org.rustlang.runtime.RustCopy"), "RustCopy");
            check(!i.getName().startsWith("testmixin."), "access interface in mixin package");
        }
        check(mixin.getDeclaredFields().length == 2, "fields " + Arrays.toString(mixin.getDeclaredFields()));
        Field clicks = mixin.getDeclaredField("clicks");
        Field title = mixin.getDeclaredField("title");
        check(Modifier.isPrivate(clicks.getModifiers()) && clicks.getType() == int.class
            && clicks.isAnnotationPresent(Unique.class), "unique field");
        check(Modifier.isPrivate(title.getModifiers()) && title.getType() == String.class
            && title.isAnnotationPresent(Shadow.class), "shadow field");

        // Exact names, descriptors, modifiers and annotations.
        Method onStatic = method(mixin, "example$onStatic", int.class, String.class);
        check(onStatic.getReturnType() == boolean.class, "static return");
        check(onStatic.getModifiers() == (Modifier.PRIVATE | Modifier.STATIC), "private static");
        Inject inject = onStatic.getAnnotation(Inject.class);
        check(inject != null && inject.method()[0].equals("init") && inject.at()[0].value().equals("HEAD"), "inject");
        check(((Local) onStatic.getParameterAnnotations()[0][0]).value().equals("first"), "parameter annotation");
        check(onStatic.getParameterAnnotations()[1].length == 0, "second parameter");
        Method onInit = method(mixin, "on_init", int.class);
        check(onInit.getModifiers() == Modifier.PRIVATE && onInit.getReturnType() == void.class, "private instance");
        check(onInit.getAnnotation(Inject.class).at()[0].value().equals("TAIL"), "instance inject");
        Method tick = method(mixin, "tick", int.class);
        check(tick.getModifiers() == Modifier.PRIVATE && tick.isAnnotationPresent(Shadow.class), "shadow method");
        check(method(mixin, "describe").getModifiers() == Modifier.PUBLIC, "public overwrite");
        Method wide = method(mixin, "wide", long.class, double.class, String.class);

        // Behaviour: handlers reach their Rust bodies.
        check((Boolean) onStatic.invoke(null, 7, "abc"), "static body");
        check((Double) wide.invoke(null, 5L, 1.5, "ab") == 3.5, "wide body");
        Field unsafeField = Class.forName("sun.misc.Unsafe").getDeclaredField("theUnsafe");
        unsafeField.setAccessible(true);
        Object unsafe = unsafeField.get(null);
        Object instance = unsafe.getClass().getMethod("allocateInstance", Class.class).invoke(unsafe, mixin);
        title.setAccessible(true);
        title.set(instance, "four");
        try {
            onInit.invoke(instance, 3);
            throw new AssertionError("shadow stub must not run");
        } catch (InvocationTargetException expected) {
            check(expected.getCause() instanceof AssertionError, "shadow stub " + expected.getCause());
        }
        check((Integer) method(mixin, "describe").invoke(instance) == 3, "overwrite");
        check(records.equals(List.of(10L, 5L, 7L)), "records " + records);

        // Interface mixin.
        check(TargetAccessor.class.isInterface(), "accessor interface");
        check(TargetAccessor.class.getDeclaredMethods().length == 4, "accessor methods");
        check(TargetAccessor.class.getDeclaredMethod("getCount").getAnnotation(Accessor.class)
            .value().equals("count"), "accessor annotation");
        check(Modifier.isAbstract(TargetAccessor.class.getDeclaredMethod("setCount", int.class)
            .getModifiers()), "setter");
        check(TargetAccessor.class.getDeclaredMethod("invokeBump").isAnnotationPresent(Invoker.class), "invoker");
        Method instances = TargetAccessor.class.getDeclaredMethod("getInstances");
        check(instances.getModifiers() == (Modifier.PUBLIC | Modifier.STATIC), "static accessor");
        class Impl implements TargetAccessor {
            int count = 1;
            public int getCount() { return count; }
            public void setCount(int value) { count = value; }
            public void invokeBump() { count += 10; }
        }
        check(mixins.mixins.use_accessor(new Impl()) == 12, "accessor calls");

        // Nothing but the mixins themselves may live in the mixin package.
        try (JarFile jar = new JarFile(new java.io.File(
                TargetAccessor.class.getProtectionDomain().getCodeSource().getLocation().toURI()))) {
            List<String> inPackage = jar.stream().map(e -> e.getName())
                .filter(n -> n.startsWith("testmixin/") && n.endsWith(".class")).sorted().toList();
            check(inPackage.equals(List.of("testmixin/TargetAccessor.class", "testmixin/TargetMixin.class")),
                "mixin package " + inPackage);
        }
    }
}
