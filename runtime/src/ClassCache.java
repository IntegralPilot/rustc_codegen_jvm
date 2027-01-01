package org.rustlang.runtime;

import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Function;

/** A value computed once per class: a {@code ClassValue} where there is one. */
abstract class ClassCache<T> {
    private final Function<Class<?>, T> values;

    ClassCache() {
        values = Platform.CLASS_VALUE ? JvmClassValues.create(this::computeValue) : fromMap();
    }

    protected abstract T computeValue(Class<?> type);

    final T get(Class<?> type) {
        return values.apply(type);
    }

    private Function<Class<?>, T> fromMap() {
        ConcurrentHashMap<Class<?>, T> map = new ConcurrentHashMap<>();
        return type -> {
            T value = map.get(type);
            if (value != null) {
                return value;
            }
            // Not computeIfAbsent: computing one class may look up another.
            value = computeValue(type);
            T first = map.putIfAbsent(type, value);
            return first == null ? value : first;
        };
    }
}
