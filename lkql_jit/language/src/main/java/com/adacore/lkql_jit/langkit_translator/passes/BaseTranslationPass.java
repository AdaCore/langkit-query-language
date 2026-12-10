//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.langkit_translator.passes;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.lkql_jit.LKQLContext;
import com.adacore.lkql_jit.built_ins.AllBuiltIns;
import com.adacore.lkql_jit.exceptions.LKQLStaticErrors;
import com.adacore.lkql_jit.langkit_translator.passes.framing_utils.ScriptFrames;
import com.adacore.lkql_jit.nodes.arguments.Arg;
import com.adacore.lkql_jit.nodes.arguments.ArgList;
import com.adacore.lkql_jit.nodes.arguments.ExprArg;
import com.adacore.lkql_jit.nodes.arguments.NamedArg;
import com.adacore.lkql_jit.nodes.expressions.Expr;
import com.adacore.lkql_jit.nodes.expressions.value_read.*;
import com.adacore.lkql_jit.utils.functions.SourceSectionUtils;
import com.oracle.truffle.api.source.Source;
import com.oracle.truffle.api.source.SourceSection;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/** This is a class to share common code between the LKQL and Lkt lowering passes. */
public class BaseTranslationPass {

    // ----- Attributes -----

    /** Source currently being translated. */
    final Source source;

    /** Frames in the currently translated source. */
    final ScriptFrames frames;

    /** Collector used to register all errors that occur during the translation phase. */
    protected final LKQLStaticErrors errors;

    private final LangkitSupport.Reflection.Library targetLibrary;

    // ----- Constructors -----

    /**
     * Create a base translation pass, configuring it with provided arguments.
     *
     * @param source Truffle source that the tree to translate is coming from.
     * @param frames Frames created from the parsing tree.
     * @param errors Collector for errors that may happen during the translation.
     */
    public BaseTranslationPass(Source source, ScriptFrames frames, LKQLStaticErrors errors) {
        this.source = source;
        this.frames = frames;
        this.errors = errors;
        this.targetLibrary = LKQLContext.get(null).getTargetLibrary();
    }

    // ----- Instance methods -----

    /** Create the source location for the given node. */
    public SourceSection loc(LangkitSupport.NodeInterface node) {
        return SourceSectionUtils.createSection(node.getSourceLocationRange(), this.source);
    }

    /**
     * Process arguments into a list, verifying that all named args are placed after unnamed args
     * and no named arg is repeated.
     *
     * Then return a new argument list node with them.
     *
     * @param args The list of args to be processed.
     * @param loc The source location for the ArgList to have.
     */
    public ArgList buildArgs(List<Arg> args, SourceSection loc) {
        // Visit all arguments to create the argument list and perform static checks
        final Set<String> seenNames = new HashSet<>();
        for (var curArg : args) {
            if (curArg instanceof ExprArg exprArg && !seenNames.isEmpty()) {
                errors.positionalAfterNamedArgument(exprArg.getSourceSection());
            } else if (curArg instanceof NamedArg namedArg) {
                if (seenNames.contains(namedArg.getArgStringName())) {
                    errors.multipleSameNameArguments(
                        namedArg.getArgStringName(),
                        namedArg.getSourceSection()
                    );
                }
                seenNames.add(namedArg.getArgStringName());
            }
        }

        // Return the new argument list node
        return new ArgList(loc, args.toArray(new Arg[0]));
    }

    /** Create a symbol reading expression accessing the provided symbol. */
    public Expr buildRead(String symbol, SourceSection loc) {
        // First look for the symbol in the frame local bindings
        if (this.frames.isBinding(symbol) && this.frames.isBindingDeclared(symbol)) {
            return new ReadLocal(loc, this.frames.getBinding(symbol));
        }
        // In a second time look in the parameters of the frame
        else if (this.frames.isParameter(symbol)) {
            return new ReadParameter(loc, this.frames.getParameter(symbol));
        }
        // Then look in the closure for the symbol
        else if (this.frames.isClosure(symbol)) {
            final var slotInfo = this.frames.getClosure(symbol);
            if (this.frames.isClosureDeclared(symbol)) {
                return ReadClosureNodeGen.create(loc, slotInfo.slot(), slotInfo.isGlobal());
            } else {
                return new ReadClosureUnsafe(loc, slotInfo.slot(), symbol);
            }
        } else if (this.frames.isPrelude(symbol)) {
            return new ReadPrelude(loc, this.frames.getPrelude(symbol));
        }
        // Finally look in the LKQL built-ins
        else if (AllBuiltIns.functions().containsKey(symbol)) {
            return new ReadBuiltIn(loc, AllBuiltIns.functions().get(symbol).getLeft());
        }
        // If we're in interactive mode and the symbol hasn't been found any other way, issue a
        // ReadDynamic, which will read from the global scope. This is only necessary in
        // interactive mode.
        else if (this.source.isInteractive()) {
            return new ReadDynamic(loc, symbol);
        }

        // If we get here, it means that the symbol isn't in the lexical environment
        errors.unknownSymbol(symbol, loc);
        return null;
    }

    /**
     * Get the reflection description for the node corresponding to the provided name. Emitting a
     * diagnostic if the provide name doesn't lead to an existing node type.
     */
    protected LangkitSupport.Reflection.Node getNodeDescription(
        LangkitSupport.NodeInterface nodeKindId
    ) {
        final var text = nodeKindId.getText();
        if (text.equals("BaseNode")) return null;
        final var description = targetLibrary.nodeMap().get(text);
        if (description == null) {
            errors.invalidKindName(loc(nodeKindId));
            return null;
        } else {
            return description;
        }
    }

    /** Get the node class corresponding to the provided name. */
    protected Class<? extends LangkitSupport.NodeInterface> getNodeClass(
        LangkitSupport.NodeInterface nodeKindId
    ) {
        var description = getNodeDescription(nodeKindId);
        return description == null ? null : description.clazz();
    }
}
