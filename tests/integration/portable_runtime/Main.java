import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.constantpool.MemberRefEntry;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.MethodModel;
import java.util.Set;
import java.util.TreeSet;
import java.util.jar.JarFile;

public class Main {
    /** Loads its own copy of the program, as a platform without some JDK class would. */
    static final class Isolated extends ClassLoader {
        private final Set<String> absent;

        Isolated(Set<String> absent) {
            super(ClassLoader.getPlatformClassLoader());
            this.absent = absent;
        }

        @Override
        protected Class<?> loadClass(String name, boolean resolve) throws ClassNotFoundException {
            if (absent.contains(name)) {
                throw new ClassNotFoundException(name);
            }
            var resource = name.replace('.', '/') + ".class";
            if (name.startsWith("java.") || ClassLoader.getSystemResource(resource) == null) {
                return super.loadClass(name, resolve);
            }
            Class<?> loaded = findLoadedClass(name);
            if (loaded != null) {
                return loaded;
            }
            try (InputStream stream = ClassLoader.getSystemResourceAsStream(resource)) {
                byte[] bytes = stream.readAllBytes();
                return defineClass(name, bytes, 0, bytes.length);
            } catch (java.io.IOException error) {
                throw new ClassNotFoundException(name, error);
            }
        }
    }

    static int run(ClassLoader loader) throws Exception {
        return (int) loader.loadClass("portable_runtime.portable_runtime").getMethod("run").invoke(null);
    }

    static void check(boolean condition, String message) {
        if (!condition) throw new AssertionError(message);
    }

    /** Only classes never loaded on such a platform may call into these. */
    static void checkReferences() throws Exception {
        var found = new TreeSet<String>();
        for (var path : System.getProperty("java.class.path").split(java.io.File.pathSeparator)) {
            if (!path.endsWith(".jar")) continue;
            try (var jar = new JarFile(path)) {
                if (jar.getEntry("org/rustlang/runtime/Pointer.class") != null) {
                    for (var rules : new String[] {"com.android.tools/r8", "proguard"}) {
                        check(jar.getEntry("META-INF/" + rules + "/rustc-codegen-jvm.pro") != null,
                                "R8 rules are not in the program jar: " + rules);
                    }
                }
                for (var entry : java.util.Collections.list(jar.entries())) {
                    if (!entry.getName().startsWith("org/rustlang/runtime/") || !entry.getName().endsWith(".class")) continue;
                    var model = ClassFile.of().parse(jar.getInputStream(entry).readAllBytes());
                    var name = model.thisClass().asInternalName().substring("org/rustlang/runtime/".length());
                    for (var constant : model.constantPool()) {
                        if (constant instanceof MemberRefEntry member
                                && member.owner().asInternalName().equals("java/lang/ClassValue")) {
                            found.add(name.split("\\$")[0] + " uses ClassValue");
                        }
                    }
                    // javac's own lambdas are desugared by D8; explicit calls are not.
                    for (MethodModel method : model.methods()) {
                        method.code().ifPresent(code -> code.forEach(element -> {
                            if (element instanceof InvokeInstruction call
                                    && call.owner().asInternalName().equals("java/lang/invoke/LambdaMetafactory")) {
                                found.add(name.split("\\$")[0] + " uses LambdaMetafactory");
                            }
                        }));
                    }
                }
            }
        }
        var expected = Set.of("JvmClassValues uses ClassValue", "JvmLambdas uses LambdaMetafactory");
        check(found.equals(expected), "unexpected references: " + found);
    }

    public static void main(String[] args) throws Exception {
        int expected = portable_runtime.portable_runtime.run();
        int withoutClassValue = run(new Isolated(Set.of("java.lang.ClassValue")));
        check(withoutClassValue == expected, "without ClassValue: " + withoutClassValue);
        System.setProperty("org.rustlang.portableRuntime", "true");
        int portable = run(new Isolated(Set.of("java.lang.ClassValue")));
        check(portable == expected, "portable: " + portable + " != " + expected);
        checkReferences();
    }
}
