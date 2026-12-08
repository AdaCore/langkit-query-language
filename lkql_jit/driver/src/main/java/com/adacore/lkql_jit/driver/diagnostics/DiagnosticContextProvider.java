//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.diagnostics;

import com.adacore.langkit_support.LangkitSupport.NodeInterface;
import com.adacore.lkql_jit.driver.checker.CheckerTraversal.TraversalStep;
import java.util.Optional;

/** Supplies related source locations for a violation's original node. */
@FunctionalInterface
public interface DiagnosticContextProvider {
    Optional<DiagnosticContext> contextFor(NodeInterface node);

    /** Node rules can supply the traversal context of the violation. */
    default Optional<DiagnosticContext> contextFor(TraversalStep step) {
        return contextFor(step.node());
    }
}
