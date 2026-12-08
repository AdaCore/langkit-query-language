//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.checker.ada;

import com.adacore.langkit_support.LangkitSupport.NodeInterface;
import com.adacore.libadalang.Libadalang;
import com.adacore.lkql_jit.driver.checker.CheckerTraversal.TraversalStep;
import com.adacore.lkql_jit.driver.checker.ada.AdaCheckerTraversal.AdaTraversalStep;
import com.adacore.lkql_jit.driver.diagnostics.DiagnosticContext;
import com.adacore.lkql_jit.driver.diagnostics.DiagnosticLocationProvider;
import com.adacore.lkql_jit.driver.source_support.SourceSection;
import java.util.Arrays;
import java.util.Optional;

/** Supplies Ada-specific context for checker diagnostics. */
public final class AdaDiagnosticLocationProvider implements DiagnosticLocationProvider {

    private final boolean reportInstantiationChain;

    public AdaDiagnosticLocationProvider(boolean reportInstantiationChain) {
        this.reportInstantiationChain = reportInstantiationChain;
    }

    @Override
    public SourceSection primaryLocation(NodeInterface node) {
        if (node instanceof Libadalang.BasicDecl decl) {
            var name = decl.pDefiningName();
            if (!name.isNone()) return SourceSection.from(name);
        }
        return DiagnosticLocationProvider.super.primaryLocation(node);
    }

    @Override
    public Optional<DiagnosticContext> contextFor(TraversalStep step) {
        if (step instanceof AdaTraversalStep adaStep && !adaStep.inInstantiation()) {
            return Optional.empty();
        }
        return contextFor(step.node());
    }

    @Override
    public Optional<DiagnosticContext> contextFor(NodeInterface node) {
        if (reportInstantiationChain && node instanceof Libadalang.AdaNode adaNode) {
            // Libadalang lists the innermost instantiation first. Report the locations from
            // the outermost instantiation down to the one containing this node.
            var locations = Arrays.stream(adaNode.pGenericInstantiations())
                .map(SourceSection::from)
                .toList()
                .reversed();
            return locations.isEmpty()
                ? Optional.empty()
                : Optional.of(new DiagnosticContext("Generic instantiation chain", locations));
        }
        return Optional.empty();
    }
}
