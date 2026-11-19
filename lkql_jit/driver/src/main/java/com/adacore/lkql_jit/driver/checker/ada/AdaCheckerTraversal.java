//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.checker.ada;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.libadalang.Libadalang;
import com.adacore.lkql_jit.driver.checker.CheckerTraversal;
import com.adacore.lkql_jit.driver.checker.Rule;
import com.adacore.lkql_jit.driver.checker.RuleInstance;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.Iterator;
import java.util.List;

/** Ada traversal of instantiated trees and separate bodies, with SPARK classification. */
public final class AdaCheckerTraversal
    implements CheckerTraversal<AdaCheckerTraversal.AdaTraversalStep> {

    /**
     * A node and its context on this traversal path.
     *
     * @param node The node to check, including its Libadalang semantic context.
     * @param inInstantiation Whether this step visits the node as part of a generic instantiation.
     * @param sourceMode The source mode (Ada or SPARK) assigned to this node for this visit.
     */
    public record AdaTraversalStep(
        LangkitSupport.NodeInterface node,
        boolean inInstantiation,
        RuleInstance.SourceMode sourceMode
    ) implements TraversalStep {
        @Override
        public boolean appliesTo(Rule rule) {
            return !inInstantiation || rule.followGenericInstantiations();
        }
    }

    /** Whether to follow generic instantiations to their designated declarations and bodies. */
    private final boolean followInstantiations;

    /** Whether to classify subprogram bodies as SPARK or Ada according to their proof status. */
    private final boolean classifySpark;

    /**
     * Configure the semantic operations performed during traversal.
     *
     * @param followInstantiations Whether to visit instantiated declarations and bodies.
     * @param classifySpark Whether to distinguish SPARK code from other Ada code.
     */
    public AdaCheckerTraversal(boolean followInstantiations, boolean classifySpark) {
        this.followInstantiations = followInstantiations;
        this.classifySpark = classifySpark;
    }

    /**
     * Create a new {@code AdaCheckerTraversal} configured from the supplied rule instances.
     * Follow generic instantiations if any configured rule requests them. Classify subprogram
     * bodies as Ada or SPARK if any node rule instance is restricted to either source mode.
     */
    public static AdaCheckerTraversal forRules(List<RuleInstance> rules) {
        return new AdaCheckerTraversal(
            rules.stream().anyMatch(i -> i.instantiatedRule.followGenericInstantiations()),
            rules
                .stream()
                .anyMatch(
                    i ->
                        i.instantiatedRule.kind() == Rule.Kind.NODE &&
                        i.sourceMode != RuleInstance.SourceMode.GENERAL
                )
        );
    }

    @Override
    public Iterator<AdaTraversalStep> iterator(LangkitSupport.NodeInterface root) {
        return new Iterator<>() {
            private final Deque<AdaTraversalStep> pending = new ArrayDeque<>(
                List.of(new AdaTraversalStep(root, false, RuleInstance.SourceMode.ADA))
            );
            private AdaTraversalStep stepToExpand;

            private void expandPreviousStep() {
                // Resolve successors after the caller has checked the current node.
                if (stepToExpand != null) {
                    pushSuccessors(stepToExpand, pending);
                    stepToExpand = null;
                }
            }

            @Override
            public boolean hasNext() {
                expandPreviousStep();
                return !pending.isEmpty();
            }

            @Override
            public AdaTraversalStep next() {
                expandPreviousStep();
                stepToExpand = pending.pop();
                return stepToExpand;
            }
        };
    }

    private void pushSuccessors(AdaTraversalStep visit, Deque<AdaTraversalStep> pending) {
        switch (visit.node()) {
            case Libadalang.GenericInstantiation instantiation -> {
                if (followInstantiations) {
                    var declaration = instantiation.pDesignatedGenericDecl();
                    var body = declaration.pBodyPartForDecl(false);
                    if (!body.isNone()) {
                        pending.push(new AdaTraversalStep(body, true, visit.sourceMode()));
                    }
                    pending.push(new AdaTraversalStep(declaration, true, visit.sourceMode()));
                }
            }
            case Libadalang.BodyStub stub -> {
                if (visit.inInstantiation()) {
                    var body = stub.pNextPartForDecl(false);
                    pending.push(new AdaTraversalStep(body, true, visit.sourceMode()));
                }
            }
            default -> {}
        }

        // Push children last to first so the checker visits them in syntax-tree order.
        // For example, visit an instantiation's arguments before entering the generic it instantiates.
        for (int i = visit.node().getChildrenCount() - 1; i >= 0; i--) {
            var child = visit.node().getChild(i);
            if (!child.isNone()) {
                var sourceMode = visit.sourceMode();
                if (classifySpark && child instanceof Libadalang.BaseSubpBody body) {
                    sourceMode = body.pIsSubjectToProof()
                        ? RuleInstance.SourceMode.SPARK
                        : RuleInstance.SourceMode.ADA;
                }
                pending.push(new AdaTraversalStep(child, visit.inInstantiation(), sourceMode));
            }
        }
    }
}
