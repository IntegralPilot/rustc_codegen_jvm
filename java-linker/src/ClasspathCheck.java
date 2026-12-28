import java.io.File;
import java.io.IOException;
import java.lang.classfile.*;
import java.lang.classfile.instruction.*;
import java.lang.reflect.AccessFlag;
import java.net.URL;
import java.net.URLClassLoader;
import java.util.*;
import java.util.jar.JarFile;

/** Usage: java ClasspathCheck.java <jar> <classpath>. Needs JDK 24 or newer. */
public class ClasspathCheck {
    static final Map<String, ClassModel> own = new LinkedHashMap<>();
    static final Map<String, Optional<ClassModel>> outside = new HashMap<>();
    static final SortedSet<String> problems = new TreeSet<>();
    static ClassLoader loader;
    static final List<String> UNCHECKED = List.of("org/rustlang/runtime/", "org/rustlang/core/",
        "org/rustlang/alloc/", "org/rustlang/std/", "compiler_builtins/", "rustc_demangle/",
        "std_detect/", "hashbrown/", "panic_unwind/", "panic_abort/");

    public static void main(String[] args) throws IOException {
        try (var jar = new JarFile(args[0])) {
            for (var entry : Collections.list(jar.entries())) {
                if (!entry.getName().endsWith(".class") || entry.getName().startsWith("META-INF/")) continue;
                var model = ClassFile.of().parse(jar.getInputStream(entry).readAllBytes());
                own.put(model.thisClass().asInternalName(), model);
            }
        }
        var urls = new ArrayList<URL>();
        for (var path : args[1].split(File.pathSeparator)) {
            if (path.isEmpty()) continue;
            if (!new File(path).exists()) problems.add("classpath entry " + path + " does not exist");
            urls.add(new File(path).toURI().toURL());
        }
        loader = new URLClassLoader(urls.toArray(URL[]::new), ClassLoader.getPlatformClassLoader());
        for (var model : own.values()) {
            // Only the program's own classes are checked: std has references to
            // functions the runtime lacks, which fail only if something calls them.
            if (UNCHECKED.stream().anyMatch(model.thisClass().asInternalName()::startsWith)) continue;
            references(model);
            interfaces(model);
            declaredOverrides(model);
            mixin(model);
        }
        problems.forEach(System.out::println);
        System.exit(problems.isEmpty() ? 0 : 1);
    }

    static ClassModel find(String name) {
        var local = own.get(name);
        if (local != null) return local;
        return outside.computeIfAbsent(name, key -> {
            try (var stream = loader.getResourceAsStream(key + ".class")) {
                return stream == null ? Optional.empty() : Optional.of(ClassFile.of().parse(stream.readAllBytes()));
            } catch (IOException error) {
                throw new java.io.UncheckedIOException(error);
            }
        }).orElse(null);
    }

    static String dotted(String name) {
        return name.replace('/', '.');
    }

    /** The class and everything it inherits from, as far as it can be found. */
    static List<ClassModel> hierarchy(ClassModel start) {
        var result = new ArrayList<ClassModel>();
        var seen = new HashSet<String>();
        var queue = new ArrayDeque<ClassModel>(List.of(start));
        while (!queue.isEmpty()) {
            var model = queue.removeFirst();
            if (!seen.add(model.thisClass().asInternalName())) continue;
            result.add(model);
            var parents = new ArrayList<String>();
            model.superclass().ifPresent(parent -> parents.add(parent.asInternalName()));
            model.interfaces().forEach(parent -> parents.add(parent.asInternalName()));
            for (var parent : parents) {
                var found = find(parent);
                if (found == null) problems.add(dotted(parent) + " is not on the classpath");
                else queue.add(found);
            }
        }
        return result;
    }

    static void references(ClassModel model) {
        var from = dotted(model.thisClass().asInternalName());
        for (var method : model.methods()) {
            var code = method.code().orElse(null);
            if (code == null) continue;
            for (var element : code) {
                if (element instanceof InvokeInstruction call) {
                    member(from, call.owner().asInternalName(), call.name().stringValue(),
                        call.type().stringValue(), true, call.opcode() == Opcode.INVOKESTATIC, call.isInterface());
                } else if (element instanceof FieldInstruction access) {
                    var opcode = access.opcode();
                    member(from, access.owner().asInternalName(), access.name().stringValue(),
                        access.type().stringValue(), false,
                        opcode == Opcode.GETSTATIC || opcode == Opcode.PUTSTATIC, null);
                }
            }
        }
    }

    static void member(String from, String owner, String name, String type, boolean isMethod,
            boolean isStatic, Boolean viaInterface) {
        // Arrays have no class file; these two have signature-polymorphic methods.
        if (own.containsKey(owner) || owner.startsWith("[")
                || owner.equals("java/lang/invoke/MethodHandle") || owner.equals("java/lang/invoke/VarHandle")) {
            return;
        }
        var described = dotted(owner) + "." + name + (isMethod ? "" : " ") + type;
        var model = find(owner);
        if (model == null) {
            problems.add(dotted(owner) + " is not on the classpath (used by " + from + ")");
            return;
        }
        if (viaInterface != null && viaInterface != model.flags().has(AccessFlag.INTERFACE)) {
            problems.add(dotted(owner) + (viaInterface ? " is a class, not an interface" : " is an interface, not a class")
                + " (used by " + from + ")");
            return;
        }
        var similar = new ArrayList<String>();
        for (var candidate : hierarchy(model)) {
            var members = isMethod ? candidate.methods() : candidate.fields();
            for (var element : members) {
                var elementName = element instanceof MethodModel m ? m.methodName().stringValue()
                    : ((FieldModel) element).fieldName().stringValue();
                var elementType = element instanceof MethodModel m ? m.methodType().stringValue()
                    : ((FieldModel) element).fieldType().stringValue();
                var flags = element instanceof MethodModel m ? m.flags().flags() : ((FieldModel) element).flags().flags();
                if (!elementName.equals(name)) continue;
                if (!elementType.equals(type)) {
                    similar.add(elementType);
                    continue;
                }
                if (flags.contains(AccessFlag.STATIC) != isStatic) {
                    problems.add(described + (isStatic ? " is not static" : " is static") + " (used by " + from + ")");
                }
                return;
            }
        }
        problems.add("no " + (isMethod ? "method " : "field ") + described + " (used by " + from + ")"
            + (similar.isEmpty() ? "" : "; it has " + String.join(", ", similar)));
    }

    /** A concrete class must implement what its outside interfaces declare. */
    static void interfaces(ClassModel model) {
        if (model.flags().has(AccessFlag.INTERFACE) || model.flags().has(AccessFlag.ABSTRACT)) return;
        var chain = hierarchy(model);
        var implemented = new HashSet<String>();
        for (var type : chain) {
            for (var method : type.methods()) {
                if (!method.flags().has(AccessFlag.ABSTRACT) && !method.flags().has(AccessFlag.STATIC)) {
                    implemented.add(method.methodName().stringValue() + method.methodType().stringValue());
                }
            }
        }
        for (var type : chain) {
            var name = type.thisClass().asInternalName();
            if (own.containsKey(name) || !type.flags().has(AccessFlag.INTERFACE)) continue;
            for (var method : type.methods()) {
                var signature = method.methodName().stringValue() + method.methodType().stringValue();
                if (method.flags().has(AccessFlag.ABSTRACT) && !implemented.contains(signature)) {
                    problems.add(dotted(model.thisClass().asInternalName()) + " does not implement "
                        + dotted(name) + "." + signature);
                }
            }
        }
    }

    /** Methods `#[jvm::interface]` declares must be ones Java can dispatch to. */
    static void declaredOverrides(ClassModel model) {
        for (var annotation : annotations(model)) {
            if (!annotation.className().stringValue().equals("Lorg/rustlang/runtime/JavaOverrides;")) continue;
            for (var value : values(annotation, "value")) {
                var declared = ((AnnotationValue.OfString) value).stringValue();
                var hash = declared.indexOf('#');
                var open = declared.indexOf('(', hash);
                var owner = declared.substring(0, hash);
                var name = declared.substring(hash + 1, open);
                var type = declared.substring(open);
                var target = find(owner);
                // A missing interface is already reported by the hierarchy walk.
                if (target == null) continue;
                var similar = new ArrayList<String>();
                var found = false;
                for (var candidate : hierarchy(target)) {
                    for (var method : candidate.methods()) {
                        if (method.flags().has(AccessFlag.STATIC) || !method.methodName().equalsString(name)) continue;
                        if (method.methodType().equalsString(type)) found = true;
                        else similar.add(method.methodType().stringValue());
                    }
                }
                if (!found) {
                    problems.add(dotted(owner) + " has no method " + name + type + " (declared in #[jvm::interface], "
                        + "implemented by " + dotted(model.thisClass().asInternalName()) + ")"
                        + (similar.isEmpty() ? "" : "; it has " + String.join(", ", similar)));
                }
            }
        }
    }

    static List<Annotation> annotations(AttributedElement element) {
        var result = new ArrayList<Annotation>();
        element.findAttribute(Attributes.runtimeVisibleAnnotations()).ifPresent(a -> result.addAll(a.annotations()));
        element.findAttribute(Attributes.runtimeInvisibleAnnotations()).ifPresent(a -> result.addAll(a.annotations()));
        return result;
    }

    static Annotation annotation(AttributedElement element, String simpleName) {
        for (var annotation : annotations(element)) {
            var type = annotation.className().stringValue();
            if (type.startsWith("Lorg/spongepowered/asm/mixin/") && type.endsWith("/" + simpleName + ";")) {
                return annotation;
            }
        }
        return null;
    }

    static List<AnnotationValue> values(Annotation annotation, String name) {
        for (var element : annotation.elements()) {
            if (!element.name().stringValue().equals(name)) continue;
            return element.value() instanceof AnnotationValue.OfArray array ? array.values() : List.of(element.value());
        }
        return List.of();
    }

    static void mixin(ClassModel model) {
        var mixin = annotation(model, "Mixin");
        if (mixin == null) return;
        var from = dotted(model.thisClass().asInternalName());
        var targets = new ArrayList<String>();
        for (var value : values(mixin, "value")) {
            var descriptor = ((AnnotationValue.OfClass) value).className().stringValue();
            targets.add(descriptor.substring(1, descriptor.length() - 1));
        }
        for (var value : values(mixin, "targets")) {
            targets.add(((AnnotationValue.OfString) value).stringValue().replace('.', '/'));
        }
        for (var name : targets) {
            var target = find(name);
            if (target == null) {
                problems.add(dotted(name) + " is not on the classpath (target of " + from + ")");
                continue;
            }
            var members = new HashSet<String>();
            var methods = new HashSet<String>();
            for (var type : hierarchy(target)) {
                for (var method : type.methods()) {
                    members.add(method.methodName().stringValue() + method.methodType().stringValue());
                    if (type == target) {
                        methods.add(method.methodName().stringValue());
                        methods.add(method.methodName().stringValue() + method.methodType().stringValue());
                    }
                }
                for (var field : type.fields()) {
                    members.add(field.fieldName().stringValue() + " " + field.fieldType().stringValue());
                }
            }
            var missing = " is missing from " + dotted(name) + " (in " + from + ")";
            for (var field : model.fields()) {
                var member = field.fieldName().stringValue() + " " + field.fieldType().stringValue();
                if (annotation(field, "Shadow") != null && !members.contains(member)) {
                    problems.add("@Shadow " + member + missing);
                }
            }
            for (var method : model.methods()) {
                var member = method.methodName().stringValue() + method.methodType().stringValue();
                if (annotation(method, "Shadow") != null && !members.contains(member)) {
                    problems.add("@Shadow " + member + missing);
                }
                for (var kind : List.of("Inject", "Redirect", "ModifyArg", "ModifyArgs", "ModifyVariable", "ModifyConstant")) {
                    var injector = annotation(method, kind);
                    if (injector == null) continue;
                    for (var value : values(injector, "method")) {
                        var selector = ((AnnotationValue.OfString) value).stringValue();
                        // Patterns and owner-qualified selectors are left to Mixin.
                        if (selector.matches(".*[*+{;/].*\\(.*") || selector.matches("[^(]*[*+{;/.].*")) continue;
                        if (!methods.contains(selector)) {
                            problems.add("@" + kind + " method " + selector + missing);
                        }
                    }
                }
            }
        }
    }
}
