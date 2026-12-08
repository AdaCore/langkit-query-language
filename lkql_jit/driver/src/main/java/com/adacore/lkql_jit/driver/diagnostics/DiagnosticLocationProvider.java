//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.diagnostics;

import com.adacore.langkit_support.LangkitSupport.NodeInterface;
import com.adacore.lkql_jit.driver.checker.CheckerTraversal.TraversalStep;
import com.adacore.lkql_jit.driver.source_support.SourceSection;
import java.util.Optional;

/** Supplies source locations for checker diagnostics. */
@FunctionalInterface
public interface DiagnosticLocationProvider {
    /** Primary location to highlight when a node rule reports a violation. */
    default SourceSection primaryLocation(NodeInterface node) {
        return SourceSection.from(node);
    }

    Optional<DiagnosticContext> contextFor(NodeInterface node);

    /** Node rules can supply the traversal context of the violation. */
    default Optional<DiagnosticContext> contextFor(TraversalStep step) {
        return contextFor(step.node());
    }
}
