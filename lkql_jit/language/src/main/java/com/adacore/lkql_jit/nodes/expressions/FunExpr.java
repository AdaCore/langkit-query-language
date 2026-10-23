//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.nodes.expressions;

import com.adacore.liblktlang.Liblktlang.TypeRef;
import com.adacore.lkql_jit.LKQLLanguage;
import com.adacore.lkql_jit.langkit_translator.passes.framing_utils.ClosureDescriptor;
import com.adacore.lkql_jit.nodes.root_nodes.FunctionRootNode;
import com.adacore.lkql_jit.nodes.utils.CreateClosureNode;
import com.adacore.lkql_jit.values.LKQLFunction;
import com.adacore.lkql_jit.values.interop.LKQLAnnotation;
import com.oracle.truffle.api.frame.FrameDescriptor;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.source.SourceSection;
import java.util.Arrays;

/** This node represents a function expression. */
public final class FunExpr extends Expr {

    // ----- Attributes -----

    /**
     * The root node representing the function execution.
     *
     * This field doesn't need to be a child for execution purposes, but this is temporarily needed
     * until the {@link ResolutionPass} is removed and the nanopass framework relies on static
     * typing only.
     */
    @Child
    private FunctionRootNode functionRootNode;

    public FunctionRootNode getFunctionRootNode() {
        return functionRootNode;
    }

    /** The names of the parameters. */
    private final String[] parameterNames;

    /** Type annotations provided to function parameters. */
    private final String[] parameterTypes;

    /** References to the param declarations, useful for instrumentation. */
    private final TypeRef[] parameterRefs;

    /** Documentation for the function */
    private final String documentation;

    /** The default values of the parameters. */
    private final Expr[] parameterValues;

    public final String name;

    @Child
    private CreateClosureNode createClosureNode;

    // ----- Constructors -----

    /** Create a new function expression node. */
    public FunExpr(
        SourceSection location,
        FrameDescriptor frameDescriptor,
        ClosureDescriptor closureDescriptor,
        String[] parameterNames,
        String[] parameterTypes,
        TypeRef[] parameterRefs,
        Expr[] parameterDefaultValues,
        String documentation,
        Expr body,
        String name
    ) {
        super(location);
        this.functionRootNode = new FunctionRootNode(
            location,
            LKQLLanguage.get(this),
            frameDescriptor,
            false,
            true,
            parameterNames,
            parameterDefaultValues,
            body,
            name
        );
        this.name = name;
        this.parameterNames = parameterNames;
        this.parameterTypes = parameterTypes;
        this.parameterRefs = parameterRefs;
        this.parameterValues = parameterDefaultValues;
        this.documentation = documentation;
        this.createClosureNode = new CreateClosureNode(closureDescriptor);
    }

    /* Default arg wrapper */
    public FunExpr(
        SourceSection location,
        FrameDescriptor frameDescriptor,
        ClosureDescriptor closureDescriptor,
        String[] parameterNames,
        String[] parameterTypes,
        Expr[] parameterDefaultValues,
        String documentation,
        Expr body,
        String name
    ) {
        this(
            location,
            frameDescriptor,
            closureDescriptor,
            parameterNames,
            parameterTypes,
            new TypeRef[parameterTypes.length],
            parameterDefaultValues,
            documentation,
            body,
            name
        );
    }

    // ----- Execution methods -----

    @Override
    public Object executeGeneric(VirtualFrame frame) {
        return this.executeFunction(frame);
    }

    @Override
    public LKQLFunction executeFunction(VirtualFrame frame) {
        return new LKQLFunction(
            this.functionRootNode,
            createClosureNode.execute(frame),
            this.documentation,
            this.parameterNames,
            this.parameterTypes,
            this.parameterRefs,
            this.parameterValues,
            this.functionRootNode.getBody(),
            new LKQLAnnotation[0]
        );
    }

    // ----- Override methods -----

    @Override
    public String toString(int indentLevel) {
        return this.nodeRepresentation(
            indentLevel,
            new String[] { "names", "expr" },
            new Object[] { Arrays.toString(this.parameterNames), this.functionRootNode }
        );
    }
}
