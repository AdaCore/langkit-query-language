//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.nodes.patterns;

import com.oracle.truffle.api.dsl.Fallback;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.frame.VirtualFrame;
import com.oracle.truffle.api.source.SourceSection;

/** This node represents a pattern to match integer values. */
public abstract class StringPattern extends Pattern {

    // ----- Attributes -----

    /** Value of the pattern. */
    private final String toMatch;

    // ----- Constructors -----

    /**
     * Create a new integer pattern node.
     *
     * @param location The location of the node in the source.
     */
    public StringPattern(SourceSection loc, String toMatch) {
        super(loc);
        this.toMatch = toMatch;
    }

    // ----- Execution methods -----

    @Specialization
    public boolean onString(@SuppressWarnings("unused") VirtualFrame frame, String val) {
        return val.equals(toMatch);
    }

    @Fallback
    public boolean onOther(
        @SuppressWarnings("unused") VirtualFrame frame,
        @SuppressWarnings("unused") Object other
    ) {
        return false;
    }

    // ----- Override methods -----

    @Override
    public String toString(int indentLevel) {
        return this.nodeRepresentation(
            indentLevel,
            new String[] { "toMatch" },
            new Object[] { this.toMatch }
        );
    }
}
