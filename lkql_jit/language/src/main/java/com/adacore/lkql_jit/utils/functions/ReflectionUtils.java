//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.utils.functions;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.lkql_jit.LKQLTypeSystemGen;
import com.adacore.lkql_jit.exceptions.LKQLRuntimeError;
import com.adacore.lkql_jit.nodes.expressions.Expr;
import com.adacore.lkql_jit.utils.LKQLTypesHelper;
import com.adacore.lkql_jit.values.interop.LKQLList;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.nodes.Node;
import com.oracle.truffle.api.nodes.UnexpectedResultException;
import java.lang.reflect.Array;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.util.ArrayList;
import java.util.List;

/** Util functions to perform reflection operations and facilitate Langkit library usage. */
public final class ReflectionUtils {

    /**
     * Convert an LKQL argument that does not require an analysis context.
     *
     * @param source The source argument to refine.
     * @param type The type that the Langkit library awaits.
     * @param argument The argument node (for debug purpose).
     * @return The refined argument.
     */
    public static Object refineArgument(Object source, Class<?> type, Expr argument) {
        // Get the result from the type helper
        Object res = LKQLTypesHelper.fromLKQLValue(source);

        if (LangkitSupport.AnalysisUnit[].class.isAssignableFrom(type)) {
            LKQLList resList;
            try {
                resList = LKQLTypeSystemGen.expectLKQLList(res);
            } catch (UnexpectedResultException e) {
                throw LKQLRuntimeError.wrongType(
                    LKQLTypesHelper.LKQL_LIST,
                    LKQLTypesHelper.fromJava(e.getResult()),
                    argument
                );
            }
            LangkitSupport.AnalysisUnit[] resArray =
                (LangkitSupport.AnalysisUnit[]) Array.newInstance(
                    type.getComponentType(),
                    (int) resList.size()
                );
            for (int i = 0; i < resList.size(); i++) {
                try {
                    resArray[i] = LKQLTypeSystemGen.expectAnalysisUnit(resList.get(i));
                } catch (UnexpectedResultException e) {
                    throw LKQLRuntimeError.wrongType(
                        LKQLTypesHelper.ANALYSIS_UNIT,
                        LKQLTypesHelper.fromJava(e.getResult()),
                        argument
                    );
                }
            }
            res = resArray;
        }

        // Return the result
        return res;
    }

    /** Call a property on a node and get the result. */
    @CompilerDirectives.TruffleBoundary
    public static Object callProperty(
        LangkitSupport.NodeInterface node,
        LangkitSupport.Reflection.Field fieldDescription,
        Node caller,
        Expr[] args,
        Object... arguments
    ) {
        // Verify if there is more arguments than params
        if (arguments.length > fieldDescription.params().size()) {
            throw LKQLRuntimeError.wrongArity(
                fieldDescription.params().size(),
                arguments.length,
                caller
            );
        }

        Object[] refinedArgs = new Object[fieldDescription.params().size()];
        try {
            // Create the argument list with the default values if needed
            for (int i = 0; i < refinedArgs.length; i++) {
                LangkitSupport.Reflection.Param currentParam = fieldDescription.params().get(i);
                if (i < arguments.length) {
                    var argumentNode = args == null ? null : args[i];
                    if (
                        LangkitSupport.SymbolInterface.class.isAssignableFrom(currentParam.type())
                    ) {
                        if (!(arguments[i] instanceof String text)) {
                            throw LKQLRuntimeError.wrongType(
                                LKQLTypesHelper.LKQL_STRING,
                                LKQLTypesHelper.fromJava(arguments[i]),
                                argumentNode
                            );
                        }
                        try (var context = node.getUnit().getContext()) {
                            refinedArgs[i] = context.createSymbol(text);
                        }
                    } else {
                        refinedArgs[i] = refineArgument(
                            arguments[i],
                            currentParam.type(),
                            argumentNode
                        );
                    }
                } else {
                    if (currentParam.defaultValue().isPresent()) {
                        refinedArgs[i] = currentParam.defaultValue().get();
                    } else {
                        throw LKQLRuntimeError.wrongArity(
                            fieldDescription.params().size(),
                            arguments.length,
                            caller
                        );
                    }
                }
            }

            // Call the method and check the result is valid
            var raw = fieldDescription.javaMethod().invoke(node, refinedArgs);
            var res = LKQLTypesHelper.toLKQLValue(raw);
            if (res == null) {
                throw LKQLRuntimeError.unsupportedType(
                    raw == null ? Void.class : raw.getClass(),
                    caller
                );
            }
            return res;
        } catch (IllegalArgumentException e) {
            // Explore the argument types
            for (int i = 0; i < refinedArgs.length; i++) {
                if (!fieldDescription.params().get(i).type().isInstance(refinedArgs[i])) {
                    throw LKQLRuntimeError.conversionError(
                        LKQLTypesHelper.fromJava(refinedArgs[i]),
                        LKQLTypesHelper.debugName(fieldDescription.params().get(i).type()),
                        caller
                    );
                }
            }

            // Throw a default exception
            throw LKQLRuntimeError.create("Invalid argument type, but cannot find which", caller);
        } catch (InvocationTargetException e) {
            Throwable targetException = e.getTargetException();
            if (targetException instanceof Error error) {
                // Forward fatal errors without wrapping them in
                // LKQLRuntimeError: those shouldn't be caught as they
                // imply that resuming execution is not appropriate. This could
                // for example be an ExitException.
                throw error;
            }
            throw LKQLRuntimeError.langkitError(targetException, caller);
        } catch (IllegalAccessException e) {
            throw LKQLRuntimeError.create("Java reflection access failed", caller);
        }
    }

    /**
     * Get the field description corresponding to the provided name in the given node description.
     */
    @CompilerDirectives.TruffleBoundary
    public static LangkitSupport.Reflection.Field getField(
        LangkitSupport.Reflection.Node description,
        String fieldName
    ) {
        return description.fieldDescriptions().get(fieldName);
    }

    /** Get the class simple name of an object. */
    @CompilerDirectives.TruffleBoundary
    public static String getClassSimpleName(Object obj) {
        return obj.getClass().getSimpleName();
    }

    /**
     * Get all declared fields for a given class including the inherited ones.
     *
     * @param startClass The class to get the field from, recursively going up in its hierarchy.
     * @param exclusiveParent The limit class to stop the recursion to.
     */
    @CompilerDirectives.TruffleBoundary
    public static List<Field> getFieldsUpTo(Class<?> startClass, Class<?> exclusiveParent) {
        List<Field> currentClassFields = new ArrayList<>(List.of(startClass.getDeclaredFields()));
        Class<?> parentClass = startClass.getSuperclass();

        if (parentClass != null && (!(parentClass.equals(exclusiveParent)))) {
            List<Field> parentClassFields = getFieldsUpTo(parentClass, exclusiveParent);
            currentClassFields.addAll(parentClassFields);
        }

        return currentClassFields;
    }
}
