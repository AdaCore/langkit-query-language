//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.checker;

import com.adacore.langkit_support.LangkitSupport;
import java.util.ArrayDeque;
import java.util.Collections;
import java.util.Iterator;
import java.util.List;

/** Supplies nodes and their context to the checker using frontend-specific traversal semantics. */
@FunctionalInterface
public interface CheckerTraversal {
    /**
     * Return a fresh iterator that visits the root first. If a visit has semantic successors,
     * resolve them when the caller asks for the following visit so it can check the current node
     * first. Both {@code hasNext()} and {@code next()} may trigger this lookup.
     */
    Iterator<TraversalStep> iterator(LangkitSupport.NodeInterface root);

    /** Iterate over the visits starting at the given root. */
    default Iterable<TraversalStep> visits(LangkitSupport.NodeInterface root) {
        return () -> iterator(root);
    }

    /** Traverse only syntax-tree nodes, without language-specific source classification. */
    static CheckerTraversal syntaxTree() {
        return root -> {
            if (root.isNone()) return Collections.emptyIterator();
            var pending = new ArrayDeque<>(List.of(root));
            return new Iterator<TraversalStep>() {
                @Override
                public boolean hasNext() {
                    return !pending.isEmpty();
                }

                @Override
                public TraversalStep next() {
                    var node = pending.pop();
                    // Push the last child first so the leftmost child is visited next.
                    for (int i = node.getChildrenCount() - 1; i >= 0; i--) {
                        var child = node.getChild(i);
                        if (!child.isNone()) pending.push(child);
                    }
                    return new TraversalStep(node, false, RuleInstance.SourceMode.GENERAL);
                }
            };
        };
    }

    /**
     * A node and the context used to select its rules and attach an instantiation trace.
     *
     * @param node The node to check, preserving any frontend-specific semantic context.
     * @param inInstantiation Whether this step visits the node as part of a generic instantiation.
     * @param sourceMode Which source-specific rules to run in addition to general rules, or GENERAL
     *                   if the frontend does not classify sources.
     */
    record TraversalStep(
        LangkitSupport.NodeInterface node,
        boolean inInstantiation,
        RuleInstance.SourceMode sourceMode
    ) {}
}
