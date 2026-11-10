//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.refactorings;

import com.adacore.lkql_jit.utils.TypesLog;

/**
 * Refactoring taking as input untyped LKQL V2 code (annotated with `Any`) and a
 * log produced from observed runtime types, and outputing code annotated with
 * the infered types.
 * @see TypesLog
 */
public class TypesFromLog implements TokenBasedRefactoring {

    TypesLog log;

    public TypesFromLog(TypesLog log) {
        this.log = log;
    }

    @Override
    public void apply(State state) {
        // We will only match lines for this path
        final var filePath = state.unit.getFileName();
        final var last = state.unit.getLastToken();
        var token = state.unit.getFirstToken();

        final var entries = log.getEntriesForFile(filePath);

        for (var e : entries) {
            int startLine = e.lineStart();
            int startCol = e.colStart();
            int endLine = e.lineEnd();
            int endCol = e.colEnd() + 1; // tokens are off by 1
            String type = log.getRewriteType(e);

            // search right token
            while (true) {
                var range = token.getSourceLocationRange();
                if (
                    range.getStart().line == startLine &&
                    range.getStart().column == startCol &&
                    range.getEnd().line == endLine &&
                    range.getEnd().column == endCol
                ) break;

                token = token.next();
                // exit loop if last token reached
                if (token.equals(last)) return;
            }

            state.replace(token, type);
        }
    }
}
