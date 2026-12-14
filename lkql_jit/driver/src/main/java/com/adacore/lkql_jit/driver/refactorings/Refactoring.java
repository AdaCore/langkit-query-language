//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.refactorings;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.lkql_jit.driver.diagnostics.DiagnosticCollector;

/** Class offering an abstraction over all refactoring processes. */
@FunctionalInterface
public interface Refactoring {
    /** Take a parsing tree root and return its source after refactoring actions. */
    String apply(LangkitSupport.AnalysisUnit unit, DiagnosticCollector diags);

    public static boolean isWhitespace(LangkitSupport.TokenInterface token) {
        return token.getText().isBlank();
    }
}
