//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.checker;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.libadalang.Libadalang;
import com.adacore.lkql_jit.driver.diagnostics.AutoFix;
import com.adacore.lkql_jit.driver.diagnostics.DiagnosticCollector;
import com.adacore.lkql_jit.driver.diagnostics.Hint;
import com.adacore.lkql_jit.driver.diagnostics.variants.Error;
import com.adacore.lkql_jit.driver.diagnostics.variants.RuleViolation;
import com.adacore.lkql_jit.driver.source_support.Source;
import com.adacore.lkql_jit.driver.source_support.SourceSection;
import com.adacore.lkql_jit.exceptions.LKQLRuntimeError;
import com.adacore.lkql_jit.values.interop.LKQLDynamicObject;
import com.github.difflib.DiffUtils;
import com.oracle.truffle.api.exception.AbstractTruffleException;
import java.util.*;
import org.graalvm.polyglot.Context;
import org.graalvm.polyglot.PolyglotException;

/**
 * The main checking class, it contains all the traversal and checking logic. An instance of this
 * class corresponds to 1 checking process.
 */
public final class CheckerRun {

    // ----- Attributes -----

    /** Whether debug information should be displayed. */
    private final boolean debugMode;

    /** Rule instances to run during the checking process. */
    private final List<RuleInstance> ruleInstances;

    /** Context to execute LKQL functions in. */
    private final Context executionContext;

    /** Analysis context used to parse sources to analyze */
    private final LangkitSupport.AnalysisContextInterface analysisContext;

    /** Analysis units to apply checkers on. */
    private final List<LangkitSupport.AnalysisUnit> units;

    /** Frontend traversal supplying the nodes and context to check. */
    private final CheckerTraversal traversal;

    /** Whether and how to apply auto-fixing function of executed rules. */
    private final AutoFixMode autoFixMode;

    /** Whether to skip the partial formatting when generating an auto-fix. */
    private final boolean skipPartialFormatting;

    /**
     * Whether to compute and store generic traces when a violation is reported in a generic
     * instantiation.
     */
    private final boolean storeGenericTraces;

    // ----- Constructors -----

    public CheckerRun(
        boolean debugMode,
        List<RuleInstance> ruleInstances,
        Context executionContext,
        LangkitSupport.AnalysisContextInterface analysisContext,
        List<LangkitSupport.AnalysisUnit> units,
        CheckerTraversal traversal,
        AutoFixMode autoFixMode,
        boolean skipPartialFormatting,
        boolean storeGenericTraces
    ) {
        this.debugMode = debugMode;
        this.ruleInstances = ruleInstances;
        this.executionContext = executionContext;
        this.analysisContext = analysisContext;
        this.units = units;
        this.traversal = traversal;
        this.autoFixMode = autoFixMode;
        this.skipPartialFormatting = skipPartialFormatting;
        this.storeGenericTraces = storeGenericTraces;
    }

    // ----- Instance methods -----

    /** Perform the checking process and report all diagnostics in the provided collector. */
    public void start(DiagnosticCollector diagnostics) {
        // Start by splitting rule instances by kinds
        List<RuleInstance> nodeRuleInstances = new ArrayList<>();
        List<RuleInstance> unitRuleInstances = new ArrayList<>();
        ruleInstances.forEach(i -> {
            switch (i.instantiatedRule.kind()) {
                case NODE -> nodeRuleInstances.add(i);
                case UNIT -> unitRuleInstances.add(i);
                case STUB -> {}
            }
        });

        // First run node rules
        runNodeRules(nodeRuleInstances, diagnostics);

        // Then run unit rules
        runUnitRules(unitRuleInstances, diagnostics);
    }

    /**
     * Apply all given node rule instances, collect violations in the provided diagnostic collector
     * and if required apply auto-fixing functions.
     */
    private void runNodeRules(List<RuleInstance> ruleInstances, DiagnosticCollector diagnostics) {
        // Index source-specific instances once so each step can look up its group by source mode.
        List<RuleInstance> generalInstances = new ArrayList<>();
        Map<RuleInstance.SourceMode, List<RuleInstance>> sourceSpecificInstances = new EnumMap<>(
            RuleInstance.SourceMode.class
        );

        // Keep general instances in a shared list and append each remaining instance to its
        // mode's list, preserving the configured order within each group.
        for (var instance : ruleInstances) {
            if (instance.sourceMode == RuleInstance.SourceMode.GENERAL) {
                generalInstances.add(instance);
            } else {
                sourceSpecificInstances
                    .computeIfAbsent(instance.sourceMode, mode -> new ArrayList<>())
                    .add(instance);
            }
        }

        // Traverse each unit once. At each step, check general rules first, then the rules for
        // the source mode supplied by the traversal.
        for (var unit : units) {
            for (var step : traversal.visits(unit.getRoot())) {
                executeInstancesOnStep(generalInstances, step, diagnostics);
                executeInstancesOnStep(
                    sourceSpecificInstances.getOrDefault(step.sourceMode(), List.of()),
                    step,
                    diagnostics
                );
            }
        }
    }

    /** Run the given rule instances on a traversal step. */
    private void executeInstancesOnStep(
        List<RuleInstance> ruleInstances,
        CheckerTraversal.TraversalStep step,
        DiagnosticCollector diagnostics
    ) {
        for (var instance : ruleInstances) {
            if (
                !step.inInstantiation() || instance.instantiatedRule.followGenericInstantiations()
            ) {
                try {
                    // Create arguments to pass to the rule's function
                    var arguments = instance.checkerArguments;
                    if (instance.instantiatedRule.checker().takesClosure()) {
                        arguments[1] = step.node();
                    } else {
                        arguments[0] = step.node();
                    }

                    // Call the rule's function and get the boolean result
                    var checkRes = executionContext
                        .asValue(instance.instantiatedRule.checker())
                        .execute(arguments);
                    if (!checkRes.isBoolean()) {
                        diagnostics.add(
                            new Error(
                                "The result of a node checking function must be a boolean",
                                SourceSection.from(
                                    instance.instantiatedRule
                                        .checker()
                                        .getDeclarationLocation()
                                        .get()
                                )
                            )
                        );
                    } else if (checkRes.asBoolean()) {
                        // If required, compute the generic trace
                        final List<SourceSection> genericTrace;
                        if (storeGenericTraces && step.inInstantiation()) {
                            // Get the generic instantiations trace from Libadalang, reversing the
                            // returned list because we want it to be outermost first.
                            genericTrace = Arrays.stream(
                                ((Libadalang.AdaNode) step.node()).pGenericInstantiations()
                            )
                                .map(SourceSection::from)
                                .toList()
                                .reversed();
                        } else {
                            genericTrace = List.of();
                        }

                        // Create the base diagnostic
                        var ruleViolation = new RuleViolation(
                            instance,
                            SourceSection.from(
                                switch (step.node()) {
                                    case Libadalang.BasicDecl decl -> {
                                        var defName = decl.pDefiningName();
                                        yield defName.isNone() ? step.node() : defName;
                                    }
                                    default -> step.node();
                                }
                            ),
                            genericTrace
                        );

                        // If required, call the auto fixing function
                        if (
                            autoFixMode != AutoFixMode.DISABLED &&
                            instance.instantiatedRule.autoFix().isPresent()
                        ) {
                            try (var rewritingContext = getRewritingContext()) {
                                var autoFix = instance.instantiatedRule.autoFix().get();

                                // Create arguments to call the auto-fix function
                                var closureOffset = autoFix.takesClosure() ? 1 : 0;
                                var autoFixArguments = instance.autoFixArguments;
                                autoFixArguments[closureOffset] = step.node();
                                autoFixArguments[1 + closureOffset] = rewritingContext;

                                // Then, call the auto-fix function
                                executionContext.asValue(autoFix).execute(autoFixArguments);

                                // Gather the changes of all rewritten units
                                var changes = new ArrayList<AutoFix.Change>();
                                for (var rewritingUnit : rewritingContext.rewritingUnits()) {
                                    var targetSource = Source.from(rewritingUnit.getAnalysisUnit());
                                    var patch = DiffUtils.diff(
                                        targetSource.getLines(),
                                        Source.splitLines(
                                            skipPartialFormatting
                                                ? rewritingUnit.unparse()
                                                : rewritingUnit.unparseWithPartialFormatting()
                                        )
                                    );
                                    if (!patch.getDeltas().isEmpty()) {
                                        changes.add(new AutoFix.Change(targetSource, patch));
                                    }
                                }

                                // Then attach them to the rule violation, described by the rule
                                if (!changes.isEmpty()) {
                                    ruleViolation.setAutoFix(
                                        new AutoFix(
                                            instance.instantiatedRule.autoFixDescription(),
                                            changes
                                        )
                                    );
                                }
                            }
                        }

                        // Add the rule violation to diagnostics
                        diagnostics.add(ruleViolation);
                    }
                } catch (PolyglotException e) {
                    handlePolyglotException(
                        diagnostics,
                        e,
                        new Hint(
                            "Error occurred when analyzing " + step.node().toString(),
                            SourceSection.from(step.node())
                        )
                    );
                }
            }
        }
    }

    /**
     * Apply given unit rule instances on all specified units and collect results in the provided
     * diagnostic collector.
     */
    private void runUnitRules(
        List<RuleInstance> unitRuleInstances,
        DiagnosticCollector diagnostics
    ) {
        for (var instance : unitRuleInstances) {
            for (var unit : units) {
                executeInstanceOnUnit(instance, unit, diagnostics);
            }
        }
    }

    /** Internal helper to run a rule instance on the provided analysis unit. */
    private void executeInstanceOnUnit(
        RuleInstance instance,
        LangkitSupport.AnalysisUnit unit,
        DiagnosticCollector diagnostics
    ) {
        // Create arguments to pass to the rule's checking function
        var arguments = instance.checkerArguments;
        if (instance.instantiatedRule.checker().takesClosure()) {
            arguments[1] = unit;
        } else {
            arguments[0] = unit;
        }

        // Then call the checker
        try {
            var checkRes = this.executionContext.asValue(
                instance.instantiatedRule.checker()
            ).execute(arguments);

            // Ensure the checker result is an iterable value
            if (checkRes.hasIterator()) {
                var iterator = checkRes.getIterator();
                assert iterator.isIterator();

                // For each element consider it as a violation report
                while (iterator.hasIteratorNextElement()) {
                    var resObj = iterator.getIteratorNextElement().as(LKQLDynamicObject.class);
                    var message = (String) resObj.getUncached("message");
                    final SourceSection location;
                    final List<SourceSection> genericTrace;
                    switch (resObj.getUncached("loc")) {
                        case LangkitSupport.NodeInterface ni -> {
                            location = SourceSection.from(ni);
                            // Get the generic instantiations trace from Libadalang, reversing the
                            // returned list because we want it to be outermost first.
                            genericTrace = storeGenericTraces
                                ? Arrays.stream(((Libadalang.AdaNode) ni).pGenericInstantiations())
                                      .map(SourceSection::from)
                                      .toList()
                                      .reversed()
                                : List.of();
                        }
                        case LangkitSupport.TokenInterface ti -> {
                            location = SourceSection.from(ti);
                            genericTrace = List.of();
                        }
                        default -> {
                            location = null;
                            genericTrace = null;
                        }
                    }

                    // If the violation report location is valid, emit a rule violation
                    if (location != null) {
                        diagnostics.add(
                            new RuleViolation(message, instance, location, genericTrace)
                        );
                    } else {
                        diagnostics.add(
                            new Error(
                                "Checker result is not locatable",
                                SourceSection.from(
                                    instance.instantiatedRule
                                        .checker()
                                        .getDeclarationLocation()
                                        .get()
                                )
                            )
                        );
                    }
                }
            } else {
                diagnostics.add(
                    new Error(
                        "Checker result is not iterable",
                        SourceSection.from(
                            instance.instantiatedRule.checker().getDeclarationLocation().get()
                        )
                    )
                );
            }
        } catch (PolyglotException e) {
            handlePolyglotException(
                diagnostics,
                e,
                new Hint(
                    "Error occurred when analyzing " + unit.getFileName(false),
                    SourceSection.from(unit.getRoot())
                )
            );
        }
    }

    /** Get the rewriting context for the current run, creating it if it hasn't been. */
    private LangkitSupport.RewritingContextInterface getRewritingContext() {
        var ctx = analysisContext.getRewritingContext();
        return ctx == null ? analysisContext.startRewriting() : ctx;
    }

    /** Handle the polyglot exception and store it in diagnostics if this is required. */
    private void handlePolyglotException(
        DiagnosticCollector diagnostics,
        PolyglotException polyglotException,
        Hint hint
    ) {
        // Fetch whether the exception is from the Langkit analysis library
        var exceptionFromAnalysisLib = false;
        if (polyglotException.isGuestException()) {
            var guestException = polyglotException.getGuestObject();
            if (
                guestException != null &&
                guestException.as(AbstractTruffleException.class) instanceof
                    LKQLRuntimeError lkqlRuntimeError
            ) {
                exceptionFromAnalysisLib = lkqlRuntimeError.getCause() != null;
            }
        }

        // If the checker is not in debug mode, errors from the analysis library aren't forwarded
        if (debugMode || !exceptionFromAnalysisLib) {
            diagnostics.handleException(polyglotException, hint);
        }
    }

    // ----- Inner classes and enums -----

    /** Represents the way to apply auto-fix functions when one is available. */
    public enum AutoFixMode {
        /** Do not run auto-fix functions at all. */
        DISABLED,

        /** Include auto-fix result in the generated report. */
        IN_REPORT,
    }
}
