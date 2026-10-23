//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.nodes.utils;

import com.adacore.lkql_jit.LKQLContext;
import com.adacore.lkql_jit.nodes.expressions.Expr;
import com.adacore.lkql_jit.utils.TypesLog;
import com.oracle.truffle.api.dsl.NodeChild;
import com.oracle.truffle.api.dsl.Specialization;
import com.oracle.truffle.api.source.SourceSection;

@NodeChild(value = "observed", type = Expr.class)
public abstract class TypeObserver extends Expr {

    private final SourceSection target;

    private final TypesLog log;

    protected TypeObserver(SourceSection location, SourceSection target) {
        super(location);
        this.target = target;
        this.log = LKQLContext.get(null).typesLog;
    }

    @Specialization
    public Object onObject(Object obj) {
        log.observe(target, obj);
        return obj;
    }

    @Override
    public String toString(int indentLevel) {
        return this.nodeRepresentation(indentLevel);
    }
}
