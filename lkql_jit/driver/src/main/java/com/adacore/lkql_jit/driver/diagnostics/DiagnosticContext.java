//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.diagnostics;

import com.adacore.lkql_jit.driver.source_support.SourceSection;
import java.util.List;

/** Describes additional contextual information attached to a diagnostic. */
public record DiagnosticContext(String description, List<SourceSection> locations) {
    public DiagnosticContext {
        locations = List.copyOf(locations);
    }
}
