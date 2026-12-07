//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.values;

import com.adacore.langkit_support.LangkitSupport.NodeInterface;
import com.oracle.truffle.api.CompilerDirectives.TruffleBoundary;
import java.util.HashMap;

/**
 * This class is a proxy to a typed native Langkit node.
 * This allows the rewriting code to handle the native nodes and the dynamic
 * nodes transparently.
 * It's used only in the first nanopass (see {@link DynamicNode} for the
 * others), and it's then replaced by a DynamicNode.
 */
public class LangkitNodeProxy extends DynamicNode {

    /** The native Langkit node this class proxies to. */
    public final NodeInterface base;

    @TruffleBoundary
    public static LangkitNodeProxy convertAST(NodeInterface root) {
        return new LangkitNodeProxy(root);
    }

    @TruffleBoundary
    private LangkitNodeProxy(NodeInterface root) {
        super(
            root.getDescription().className(),
            new HashMap<>(),
            new HashMap<>(),
            root.isListNode()
        );
        this.base = root; // keep a reference

        if (root.isNone()) {
            // early exit to avoid looking at fields
            return;
        }

        if (root.isListNode()) {
            for (int i = 0; i < root.getChildrenCount(); i++) {
                children.put("item_" + i, new LangkitNodeProxy(root.getChild(i)));
            }
        } else if (root.isTokenNode()) {
            fields.put("value", root.getText());
        } else {
            final var fieldNames = root.getFieldNames();
            for (int i = 0; i < fieldNames.length; i++) {
                children.put(fieldNames[i], new LangkitNodeProxy(root.getChild(i)));
            }
        }
    }
}
