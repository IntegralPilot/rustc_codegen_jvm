package org.rustlang.runtime;

/**
 * JDK classes that Android does not have. A class naming one of them directly
 * must be loaded only after checking here.
 */
final class Platform {
    /** Forces the fallbacks, so that they can be tested on a JVM. */
    private static final boolean PORTABLE = Boolean.getBoolean("org.rustlang.portableRuntime");

    static final boolean CLASS_VALUE = has("java.lang.ClassValue");
    static final boolean LAMBDA_METAFACTORY = has("java.lang.invoke.LambdaMetafactory");

    private Platform() {}

    private static boolean has(String name) {
        if (PORTABLE) {
            return false;
        }
        try {
            Class.forName(name, false, Platform.class.getClassLoader());
            return true;
        } catch (ClassNotFoundException missing) {
            return false;
        }
    }
}
