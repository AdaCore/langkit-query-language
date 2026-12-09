//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.langkit_translator.passes;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.lkql_jit.exceptions.LKQLEngineException;
import com.adacore.lkql_jit.nodes.pass.AddBlock;
import com.adacore.lkql_jit.nodes.pass.DelBlock;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;

/**
 * This class is used during the typing pass of nanopasses
 * ({@link ResolutionPass}). It holds the typing environement during a pass,
 * and is updated at each step during pass verification to typecheck each pass.
 */
public class PassContext {

    /** This is a map from class names to all its available members. */
    public final HashMap<String, ClassDescriptor> env;

    private PassContext() {
        this.env = new HashMap<>();
    }

    public static PassContext initial(LangkitSupport.Reflection.Library targetLibrary) {
        PassContext ctx = new PassContext();
        targetLibrary.nodeMap().forEach((k, v) -> ctx.addClass(k, List.of(v.fields())));
        return ctx;
    }

    // Public API

    /** Update the context by adding new classes and field declared in an `add` block. */
    public void update(AddBlock add) {
        for (var clazz : add.classes) {
            addClass(clazz.name, clazz.fields);
        }
        for (var prefixField : add.fields) {
            addField(prefixField.prefix, prefixField.field);
        }
    }

    /** Update the context by deleting classes and field declared in a `del` block. */
    public void update(DelBlock del) {
        for (var clazz : del.classes) {
            deleteClass(clazz);
        }
        for (var prefixField : del.fields) {
            deleteField(prefixField.prefix, prefixField.field);
        }
    }

    // Private methods

    /** Add a new class to the context. */
    private void addClass(String className, Collection<String> fields) {
        if (env.containsKey(className)) throw LKQLEngineException.create(
            "invalid add class: " + className
        );
        env.put(className, new ClassDescriptor(new HashSet<>(fields)));
    }

    /**
     * Delete a class from the context.
     *
     * @throws LKQLEngineException If context does not contains className.
     */
    private void deleteClass(String className) {
        if (env.remove(className) == null) throw LKQLEngineException.create(
            "invalid del class: " + className
        );
    }

    /**
     * Add a new field to an existing class already in the context.
     *
     * @throws LKQLEngineException If context does not contains className or if className already
     *                             contains fieldName.
     */
    private void addField(String className, String fieldName) {
        final ClassDescriptor existing = env.get(className);
        if (existing == null || !existing.fields.add(fieldName)) throw LKQLEngineException.create(
            "invalid add field: " + className + "." + fieldName
        );
    }

    /**
     * Delete a field from a class of the context.
     *
     * @throws LKQLEngineException If context does not contains className or if className does
     *                             not contains fieldName.
     */
    private void deleteField(String className, String fieldName) {
        final var existing = env.get(className);
        if (
            existing == null || !existing.fields.remove(fieldName)
        ) throw LKQLEngineException.create("invalid del field: " + className + "." + fieldName);
    }

    public record ClassDescriptor(HashSet<String> fields) {}
}
