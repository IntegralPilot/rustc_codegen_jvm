package org.rustlang.runtime;

import java.lang.invoke.CallSite;
import java.lang.invoke.LambdaMetafactory;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;

/** Loaded only where {@code LambdaMetafactory} exists. */
final class JvmLambdas {
    private JvmLambdas() {}

    static CallSite metafactory(MethodHandles.Lookup lookup, String name, MethodType factoryType,
            MethodType erasedType, MethodHandle implementation, MethodType instantiatedType)
            throws Throwable {
        return LambdaMetafactory.metafactory(
                lookup, name, factoryType, erasedType, implementation, instantiatedType);
    }
}
