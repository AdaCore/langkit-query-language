//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.values;

import com.adacore.liblktlang.Liblktlang.TypeRef;
import com.adacore.lkql_jit.Constants;
import com.adacore.lkql_jit.LKQLContext;
import com.adacore.lkql_jit.runtime.Closure;
import com.adacore.lkql_jit.utils.functions.ObjectUtils;
import com.adacore.lkql_jit.utils.functions.SourceSectionUtils;
import com.adacore.lkql_jit.values.interop.LKQLAnnotation;
import com.adacore.lkql_jit.values.interop.LKQLCallable;
import com.oracle.truffle.api.CallTarget;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.dsl.Cached;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.interop.InteropLibrary;
import com.oracle.truffle.api.library.ExportLibrary;
import com.oracle.truffle.api.library.ExportMessage;
import com.oracle.truffle.api.nodes.DirectCallNode;
import com.oracle.truffle.api.nodes.IndirectCallNode;
import com.oracle.truffle.api.nodes.Node;
import com.oracle.truffle.api.nodes.RootNode;
import com.oracle.truffle.api.source.SourceSection;
import java.util.Optional;

/** This class represents a functional value. */
@ExportLibrary(InteropLibrary.class)
public class LKQLFunction extends LKQLCallable {

    // ----- Attributes -----

    /** The root node representing the function body. */
    public final RootNode rootNode;

    /** The closure for the function execution. */
    public final Closure closure;

    /** The node representing the body of the function. */
    public final Node body;

    /** References to the param declarations, useful for instrumentation. */
    public final TypeRef[] parameterRefs;

    // ----- Constructors -----

    /**
     * Create a new function value.
     *
     * @param rootNode The function root node.
     * @param closure The closure of the function.
     * @param documentation The documentation of the function.
     * @param parameterNames The names of the parameters.
     * @param parameterTypes Type annotations for function parameters, may contain nulls.
     * @param parameterDefaultValues Truffle nodes representing parameter default values.
     * @param body Expression representing the function semantics.
     */
    public LKQLFunction(
        final RootNode rootNode,
        final Closure closure,
        final String documentation,
        final String[] parameterNames,
        final String[] parameterTypes,
        final TypeRef[] parameterRefs,
        final Node[] parameterDefaultValues,
        final Node body,
        final LKQLAnnotation[] annotations
    ) {
        super(
            rootNode.getName(),
            LKQLCallable.CallableKind.FUNCTION,
            parameterNames,
            parameterTypes,
            parameterDefaultValues,
            documentation,
            annotations
        );
        this.rootNode = rootNode;
        this.closure = closure;
        this.body = body;
        this.parameterRefs = parameterRefs;
    }

    /* Default arg wrapper */
    public LKQLFunction(
        final RootNode rootNode,
        final Closure closure,
        final String documentation,
        final String[] parameterNames,
        final String[] parameterTypes,
        final Node[] parameterDefaultValues,
        final Node body,
        final LKQLAnnotation[] annotations
    ) {
        this(
            rootNode,
            closure,
            documentation,
            parameterNames,
            parameterTypes,
            new TypeRef[parameterTypes.length],
            parameterDefaultValues,
            body,
            annotations
        );
    }

    // ----- Instance methods -----

    @Override
    public Optional<SourceSection> getDeclarationLocation() {
        return Optional.ofNullable(rootNode.getEncapsulatingSourceSection());
    }

    @Override
    public boolean takesClosure() {
        return this.hasClosure();
    }

    @Override
    public Object getClosure() {
        return hasClosure() ? this.closure : null;
    }

    /** Shortcut function to get the function associated call target. */
    public CallTarget getCallTarget() {
        return this.rootNode.getCallTarget();
    }

    public Node[] getParameterDefaultValues() {
        return parameterDefaultValues;
    }

    public boolean hasClosure() {
        return closure != Closure.EMPTY;
    }

    @CompilerDirectives.TruffleBoundary
    private void observeArgs(Object[] args) {
        final var ctx = LKQLContext.get(null);
        if (ctx.getOptions().typesLogFile().isEmpty()) return;

        final var sourceSection = rootNode.getEncapsulatingSourceSection();
        if (sourceSection == null) return;

        final var source = sourceSection.getSource();
        final var log = ctx.typesLog;

        final var offset = hasClosure() ? 1 : 0;

        for (int i = 0; i < parameterRefs.length; i++) {
            final var arg = args[i + offset];
            final var ref = parameterRefs[i];
            if (arg != null && ref != null && ref.getText().equals("Any")) {
                final var target = SourceSectionUtils.createSection(
                    ref.getSourceLocationRange(),
                    source
                );
                log.observe(target, arg);
            }
        }
    }

    // ----- Value methods -----

    /** Inner class for the function execution. */
    @ExportMessage
    public static class Execute {

        /** Execute the function with the cached strategy. */
        @Specialization(
            guards = "function.getCallTarget() == directCallNode.getCallTarget()",
            limit = Constants.SPECIALIZED_LIB_LIMIT
        )
        protected static Object doCached(
            @SuppressWarnings("unused") final LKQLFunction function,
            final Object[] arguments,
            @Cached("create(function.getCallTarget())") DirectCallNode directCallNode
        ) {
            function.observeArgs(arguments);
            return directCallNode.call(arguments);
        }

        /** Execute the function with the uncached strategy. */
        @Specialization(replaces = "doCached")
        protected static Object doUncached(
            final LKQLFunction function,
            final Object[] arguments,
            @Cached IndirectCallNode indirectCallNode
        ) {
            function.observeArgs(arguments);
            return indirectCallNode.call(function.getCallTarget(), arguments);
        }
    }

    // ----- Override methods -----

    @Override
    public boolean equals(Object o) {
        if (o == this) return true;
        if (!(o instanceof LKQLFunction other)) return false;
        return ObjectUtils.equals(this.rootNode, other.rootNode);
    }

    @Override
    public int hashCode() {
        return ObjectUtils.hashCode(rootNode);
    }
}
