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
public interface CheckerTraversal<S extends CheckerTraversal.TraversalStep> {
    /**
     * Return a fresh iterator that visits the root first. If a visit has semantic successors,
     * resolve them when the caller asks for the following visit so it can check the current node
     * first. Both {@code hasNext()} and {@code next()} may trigger this lookup.
     */
    Iterator<S> iterator(LangkitSupport.NodeInterface root);

    /** Iterate over the visits starting at the given root. */
    default Iterable<S> visits(LangkitSupport.NodeInterface root) {
        return () -> iterator(root);
    }

    /** Traverse only syntax-tree nodes, without language-specific source classification. */
    static CheckerTraversal<TraversalStep> syntaxTree() {
        record SyntaxTraversalStep(LangkitSupport.NodeInterface node) implements TraversalStep {}
        return root -> {
            if (root.isNone()) return Collections.emptyIterator();
            var pending = new ArrayDeque<>(List.of(root));
            return new Iterator<TraversalStep>() {
                @Override
                public boolean hasNext() {
                    return !pending.isEmpty();
                }

                @Override
                public SyntaxTraversalStep next() {
                    var node = pending.pop();
                    // Push the last child first so the leftmost child is visited next.
                    for (int i = node.getChildrenCount() - 1; i >= 0; i--) {
                        var child = node.getChild(i);
                        if (!child.isNone()) pending.push(child);
                    }
                    return new SyntaxTraversalStep(node);
                }
            };
        };
    }

    /** A node together with the frontend context for checking it. */
    interface TraversalStep {
        LangkitSupport.NodeInterface node();

        default RuleInstance.SourceMode sourceMode() {
            return RuleInstance.SourceMode.GENERAL;
        }

        /** Whether to run a rule already selected for this source mode. */
        default boolean appliesTo(Rule rule) {
            return true;
        }
    }
}
