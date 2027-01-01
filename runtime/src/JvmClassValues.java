package org.rustlang.runtime;

import java.util.function.Function;

/** Loaded only where {@code ClassValue} exists. */
final class JvmClassValues {
    private JvmClassValues() {}

    static <T> Function<Class<?>, T> create(Function<Class<?>, T> compute) {
        ClassValue<T> values = new ClassValue<T>() {
            @Override
            protected T computeValue(Class<?> type) {
                return compute.apply(type);
            }
        };
        return values::get;
    }
}
