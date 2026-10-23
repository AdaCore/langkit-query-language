//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.langkit_translator.passes;

import static com.adacore.liblktlang.Liblktlang.*;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.liblktlang.Liblktlang;
import com.adacore.liblktlang.Liblktlang.TypeRef;
import com.adacore.lkql_jit.Constants;
import com.adacore.lkql_jit.LKQLContext;
import com.adacore.lkql_jit.exceptions.LKQLEngineException;
import com.adacore.lkql_jit.exceptions.LKQLStaticErrors;
import com.adacore.lkql_jit.exceptions.LogLocation;
import com.adacore.lkql_jit.langkit_translator.passes.framing_utils.ScriptFrames;
import com.adacore.lkql_jit.langkit_translator.passes.framing_utils.ScriptFramesBuilder;
import com.adacore.lkql_jit.nodes.Identifier;
import com.adacore.lkql_jit.nodes.LKQLNode;
import com.adacore.lkql_jit.nodes.TopLevelList;
import com.adacore.lkql_jit.nodes.arguments.Arg;
import com.adacore.lkql_jit.nodes.arguments.ArgList;
import com.adacore.lkql_jit.nodes.arguments.ExprArg;
import com.adacore.lkql_jit.nodes.arguments.NamedArg;
import com.adacore.lkql_jit.nodes.declarations.Import;
import com.adacore.lkql_jit.nodes.declarations.*;
import com.adacore.lkql_jit.nodes.expressions.CastExpr;
import com.adacore.lkql_jit.nodes.expressions.Expr;
import com.adacore.lkql_jit.nodes.expressions.*;
import com.adacore.lkql_jit.nodes.expressions.block_expression.BlockBody;
import com.adacore.lkql_jit.nodes.expressions.block_expression.BlockBodyDecl;
import com.adacore.lkql_jit.nodes.expressions.block_expression.BlockExpr;
import com.adacore.lkql_jit.nodes.expressions.dot.DotAccessNodeGen;
import com.adacore.lkql_jit.nodes.expressions.dot.DotAccessWrapperNodeGen;
import com.adacore.lkql_jit.nodes.expressions.dot.SafeDotAccessNodeGen;
import com.adacore.lkql_jit.nodes.expressions.literals.*;
import com.adacore.lkql_jit.nodes.expressions.match.Match;
import com.adacore.lkql_jit.nodes.expressions.match.MatchArm;
import com.adacore.lkql_jit.nodes.expressions.operators.*;
import com.adacore.lkql_jit.nodes.expressions.value_read.ReadParameter;
import com.adacore.lkql_jit.nodes.patterns.BindingPattern;
import com.adacore.lkql_jit.nodes.patterns.FilteredPattern;
import com.adacore.lkql_jit.nodes.patterns.NotPattern;
import com.adacore.lkql_jit.nodes.patterns.NullPattern;
import com.adacore.lkql_jit.nodes.patterns.OrPattern;
import com.adacore.lkql_jit.nodes.patterns.Pattern;
import com.adacore.lkql_jit.nodes.patterns.UniversalPattern;
import com.adacore.lkql_jit.nodes.patterns.*;
import com.adacore.lkql_jit.nodes.patterns.node_patterns.ExtendedNodePattern;
import com.adacore.lkql_jit.nodes.patterns.node_patterns.NodeKindPattern;
import com.adacore.lkql_jit.nodes.patterns.node_patterns.NodePatternDetail;
import com.adacore.lkql_jit.nodes.patterns.node_patterns.NodePatternFieldNodeGen;
import com.adacore.lkql_jit.nodes.patterns.node_patterns.NodePatternPropertyNodeGen;
import com.adacore.lkql_jit.nodes.utils.TypeObserverNodeGen;
import com.adacore.lkql_jit.options.LKQLOptions;
import com.adacore.lkql_jit.utils.functions.SourceSectionUtils;
import com.adacore.lkql_jit.utils.functions.StringUtils;
import com.oracle.truffle.api.source.Source;
import com.oracle.truffle.api.source.SourceSection;
import java.math.BigInteger;
import java.util.*;
import java.util.logging.Level;
import java.util.stream.Stream;
import java.util.stream.StreamSupport;

/** Namespace class containing all passes to expand from Lkt syntax to the LKQL Truffle tree. */
public final class LktPasses {

    public static final class Typecheck {

        public static void check(
            final Source source,
            Liblktlang.LangkitRoot root,
            LKQLOptions.TypecheckingMode typecheckingMode,
            LKQLStaticErrors errors
        ) {
            root
                .walk()
                .filter(Liblktlang.LktNode::pXrefEntryPoint)
                .map(Liblktlang.LktNode::pSolveEnclosingContext)
                .filter(solverResult -> !solverResult.success)
                .flatMap(solverResult -> Stream.of(solverResult.diagnostics))
                .forEach(diag -> {
                    final var diagnosticMsg = LangkitSupport.renderSolverDiag(diag);
                    if (typecheckingMode == LKQLOptions.TypecheckingMode.STRICT) {
                        errors.addDiag(
                            diagnosticMsg,
                            SourceSectionUtils.createSection(
                                diag.location.getSourceLocationRange(),
                                source
                            )
                        );
                    } else {
                        LKQLContext.get(null)
                            .getLogger()
                            .log(
                                Level.WARNING,
                                diagnosticMsg,
                                LogLocation.from(
                                    diag.location.getUnit(),
                                    diag.location.getSourceLocationRange()
                                )
                            );
                    }
                });
        }
    }

    /**
     * Container class containing utilities related to the framing pass. The framing pass itself is
     * a simple function (buildFrames).
     *
     * <p>The function itself should not need to change. Instead, needsFrame and getBindingName can
     * be extended to accommodate for new node types.
     */
    public static final class Frames {

        public enum FrameKind {
            Concrete,
            Virtual,
            None,
        }

        /**
         * Return whether the provided Lkt node is an expression used as a right hand operand in
         * a stream related binary operation.
         */
        private static boolean isStreamOpRhs(LktNode node) {
            return (
                node instanceof Liblktlang.Expr &&
                node.parent() instanceof Liblktlang.BinOp binOp &&
                (binOp.fOp() instanceof OpStreamCons || binOp.fOp() instanceof OpStreamConcat) &&
                binOp.fRight().equals(node)
            );
        }

        /**
         * Whether "node" needs a frame to be introduced to contain inner bindings.
         * NB: this does not include the Query node (which needs a concrete frame)
         * because it's handled in its own separate function
         */
        private static FrameKind needsFrame(LktNode node) {
            if (
                node instanceof FunDecl ||
                node instanceof Liblktlang.LambdaExpr ||
                node instanceof Liblktlang.LangkitRoot ||
                isStreamOpRhs(node) ||
                node instanceof StructDecl // lowered into function
            ) {
                return FrameKind.Concrete;
            } else if (
                node instanceof Liblktlang.BlockExpr ||
                node instanceof Liblktlang.Isa ||
                node instanceof Liblktlang.PatternMatchBranch
            ) {
                return FrameKind.Virtual;
            } else {
                return FrameKind.None;
            }
        }

        /**
         * Internal helper for the public "buildFrames" pass, doing all the work of recursing on the
         * nodes and building the frame tree.
         */
        private static void recurseBuildFrames(LktNode node, ScriptFramesBuilder builder) {
            // Queries need special handling
            if (node instanceof Liblktlang.Query query) {
                handleQuery(query, builder);
                return;
            }

            if (node instanceof Liblktlang.FullDecl decl && isBuiltin(decl)) {
                return;
            }

            switch (node) {
                case Liblktlang.Import importStmt -> {
                    for (var importedName : importStmt.fImportedNames()) {
                        builder.addImportedBinding(
                            (!importedName.fRenaming().isNone())
                                ? importedName.fRenaming().getText()
                                : importedName.fOriginalName().getText()
                        );
                    }
                }
                case Liblktlang.ImportFrom importFromStmt -> {
                    for (var importedName : importFromStmt.fImportedNames()) {
                        builder.addImportedBinding(
                            (!importedName.fRenaming().isNone())
                                ? importedName.fRenaming().getText()
                                : importedName.fOriginalName().getText()
                        );
                    }
                }
                case Liblktlang.ImportAllFrom importAllStmt -> {
                    var unit = importAllStmt.pReferencedUnits()[0];
                    var root = (Liblktlang.LangkitRoot) unit.getRoot();
                    for (var decl : root.fDecls()) {
                        builder.addImportedBinding(decl.fDecl().fSynName().getText());
                    }
                }
                case LangkitRoot _ -> {}
                case FunParamDecl funParamDecl -> {
                    builder.addParameter(funParamDecl.fSynName().getText());
                }
                case LambdaParamDecl lambdaParamDecl -> {
                    builder.addParameter(lambdaParamDecl.fSynName().getText());
                }
                case FieldDecl fieldDecl -> {
                    builder.addParameter(fieldDecl.fSynName().getText());
                }
                case Decl decl -> {
                    builder.addBinding(decl.fSynName().getText());
                }
                default -> {}
            }

            var frameKind = needsFrame(node);
            switch (frameKind) {
                case Concrete -> builder.openFrame(node);
                case Virtual -> builder.openVirtualFrame(node);
                case None -> {}
            }

            // Visit children
            for (var c : node.children()) {
                if (!c.isNone()) {
                    recurseBuildFrames(c, builder);
                }
            }

            if (frameKind != FrameKind.None) {
                builder.closeFrame();
            }
        }

        /** Public pass to build a frame tree from an LktNode root node. */
        public static ScriptFramesBuilder buildFrames(LktNode root) {
            final ScriptFramesBuilder builder = new ScriptFramesBuilder();
            recurseBuildFrames(root, builder);
            return builder;
        }

        /**
         * Special handling for query comprehensions
         * since the source part is not included in the concrete frame.
         */
        public static void handleQuery(Liblktlang.Query query, ScriptFramesBuilder builder) {
            recurseBuildFrames(query.fSource(), builder);
            builder.openFrame(query);
            recurseBuildFrames(query.fPattern(), builder);
            if (!query.fGuard().isNone()) recurseBuildFrames(query.fGuard(), builder);
            if (!query.fMapping().isNone()) recurseBuildFrames(query.fMapping(), builder);
            builder.closeFrame();
        }
    }

    private static class TranslationPass extends BaseTranslationPass {

        public TranslationPass(Source source, ScriptFrames frames, LKQLStaticErrors errors) {
            super(source, frames, errors);
        }

        private String parseStringLiteral(final StringLit stringLit) {
            // Prepare the result
            final String res;

            // If the string literal is as simple one
            if (stringLit instanceof SingleLineStringLit) {
                res = StringUtils.translateEscapes(
                    stringLit.getText().substring(1, stringLit.getText().length() - 1)
                );
            }
            // If the string literal is a block iterate over all of its parts
            else {
                final StringBuilder builder = new StringBuilder();
                for (var line : ((BlockStringLit) stringLit).fLines().children()) {
                    var str = StringUtils.translateEscapes(line.getText().substring(2));

                    if (!str.isEmpty()) {
                        // First character should be a whitespace, as specified in
                        // the user manual.
                        if (str.charAt(0) != ' ') {
                            errors.invalidBlockStringFirstChar(loc(line));
                        } else {
                            builder.append(str.substring(1)).append("\n");
                        }
                    }
                }
                res = builder.toString().trim();
            }

            // Return the result
            return res;
        }

        /**
         * Helper to create a function expression. The signature is complex because there is no
         * abstraction for a function expression in Lkt.
         */
        private FunExpr createFunExpr(
            LktNode function,
            String functionName,
            StringLit doc,
            Liblktlang.Expr functionBody,
            LktNodeBaseList params
        ) {
            this.frames.enterFrame(function);

            var paramNames = new String[params.getChildrenCount()];
            var paramTypes = new String[paramNames.length];
            var paramRefs = new TypeRef[paramNames.length];
            var defaultVals = new Expr[paramNames.length];

            for (int i = 0; i < params.getChildrenCount(); i++) {
                String paramName;
                TypeRef paramRef;
                Liblktlang.Expr defaultValue;
                switch (params.getChild(i)) {
                    case FunParamDecl funParamDecl -> {
                        paramName = funParamDecl.fSynName().getText();
                        paramRef = funParamDecl.fDeclType();
                        defaultValue = funParamDecl.fDefaultVal();
                    }
                    case LambdaParamDecl lambdaParamDecl -> {
                        paramName = lambdaParamDecl.fSynName().getText();
                        paramRef = lambdaParamDecl.fDeclType();
                        defaultValue = lambdaParamDecl.fDefaultVal();
                    }
                    default -> throw LKQLEngineException.shouldNotReachHere();
                }
                paramNames[i] = paramName;
                paramTypes[i] = paramRef.getText();
                paramRefs[i] = paramRef;
                defaultVals[i] = defaultValue.isNone() ? null : buildExpr(defaultValue);
            }

            var body = buildExpr(functionBody);
            if (
                LKQLContext.get(null).getOptions().typesLogFile().isPresent() &&
                function instanceof Liblktlang.FunDecl funDecl &&
                funDecl.fReturnType().getText().equals("Any")
            ) {
                body = TypeObserverNodeGen.create(loc(funDecl), loc(funDecl.fReturnType()), body);
            }

            final FunExpr res = new FunExpr(
                loc(functionBody),
                this.frames.getFrameDescriptor(),
                this.frames.getClosureDescriptor(),
                paramNames,
                paramTypes,
                paramRefs,
                defaultVals,
                doc == null || doc.isNone() ? "" : doc.pDenotedValue().value.trim(),
                body,
                functionName
            );

            this.frames.exitFrame();

            return res;
        }

        /** Helper to get a referenced decl when possible without crashing and null otherwise. */
        private Liblktlang.Decl getReferencedDecl(Liblktlang.Expr expr) {
            try {
                return expr.pReferencedDecl();
            } catch (Exception _) {
                return null;
            }
        }

        /** Get the node class corresponding to the provided Lkt type reference. */
        protected Class<? extends LangkitSupport.NodeInterface> getReferencedNodeClass(
            Liblktlang.TypeRef typeRef
        ) {
            try {
                final var refDecl = typeRef.pReferencedDecl();
                if (!refDecl.isNone()) {
                    return getNodeClass(refDecl.fSynName());
                }
            } catch (Exception _) {}

            // Fallback to using the typeRef's text, in case we are running on untyped LKQLv2 code.
            return getNodeClass(typeRef);
        }

        private TopLevelList buildRoot(Liblktlang.LangkitRoot root) {
            frames.enterFrame(root);
            final List<LKQLNode> topLevelNodes = new ArrayList<>();

            for (var importClause : root.fImports()) {
                switch (importClause) {
                    case Liblktlang.Import importStmt -> {
                        for (var importedName : importStmt.fImportedNames()) {
                            final var bindingName = !importedName.fRenaming().isNone()
                                ? importedName.fRenaming().getText()
                                : importedName.fOriginalName().getText();

                            final var moduleName = importedName.fOriginalName().getText();
                            frames.declareBinding(bindingName);
                            topLevelNodes.add(
                                new ValueDeclaration(
                                    loc(importStmt),
                                    frames.getBinding(bindingName),
                                    new Import(loc(importStmt), moduleName, errors)
                                )
                            );
                        }
                    }
                    case Liblktlang.ImportFrom importFromStmt -> {
                        final var loc = loc(importFromStmt);
                        final var moduleName = importFromStmt.fModuleName().getText();
                        for (var importedName : importFromStmt.fImportedNames()) {
                            final var bindingName = !importedName.fRenaming().isNone()
                                ? importedName.fRenaming().getText()
                                : importedName.fOriginalName().getText();

                            final var srcImport = new Import(loc, moduleName, errors);

                            frames.declareBinding(bindingName);
                            topLevelNodes.add(
                                new ValueDeclaration(
                                    loc,
                                    frames.getBinding(bindingName),
                                    DotAccessWrapperNodeGen.create(
                                        loc,
                                        DotAccessNodeGen.create(
                                            loc,
                                            new Identifier(
                                                loc,
                                                importedName.fOriginalName().getText()
                                            ),
                                            (Import) srcImport.copy()
                                        )
                                    )
                                )
                            );
                        }
                    }
                    case Liblktlang.ImportAllFrom importAllStmt -> {
                        final var loc = loc(importAllStmt);
                        final var moduleName = importAllStmt.fModuleName().getText();
                        final var importRoot = (Liblktlang.LangkitRoot) importAllStmt
                            .pReferencedUnits()[0].getRoot();
                        final var srcImport = new Import(loc, moduleName, errors);
                        for (var decl : importRoot.fDecls()) {
                            // skip typedecls (no accessible value)
                            if (decl.fDecl() instanceof Liblktlang.ClassDecl) continue;
                            var bindingName = decl.fDecl().fSynName().getText();
                            frames.declareBinding(bindingName);
                            topLevelNodes.add(
                                new ValueDeclaration(
                                    loc,
                                    frames.getBinding(bindingName),
                                    DotAccessWrapperNodeGen.create(
                                        loc,
                                        DotAccessNodeGen.create(
                                            loc,
                                            new Identifier(loc, bindingName),
                                            (Import) srcImport.copy()
                                        )
                                    )
                                )
                            );
                        }
                    }
                    default -> {
                        throw LKQLEngineException.shouldNotReachHere();
                    }
                }
            }

            for (var fullDecl : root.fDecls()) {
                if (isBuiltin(fullDecl)) continue; // skip builtins from prelude

                buildDecl(fullDecl.fDecl()).ifPresent(topLevelNodes::add);
            }

            frames.exitFrame();

            return new TopLevelList(
                loc(root),
                frames.getFrameDescriptor(),
                frames.getLocalSymbols(),
                topLevelNodes.toArray(new LKQLNode[0]),
                source.isInteractive(),
                root.fDoc().isNone() ? "" : root.fDoc().pDenotedValue().value.trim()
            );
        }

        private Arg buildArg(Liblktlang.Argument arg) {
            if (arg.fName().isNone()) {
                return new ExprArg(loc(arg), buildExpr(arg.fValue()));
            } else {
                return new NamedArg(
                    loc(arg),
                    new Identifier(loc(arg.fName()), arg.fName().getText()),
                    buildExpr(arg.fValue())
                );
            }
        }

        private ArgList buildArgs(Liblktlang.ArgumentList args) {
            return buildArgs(
                StreamSupport.stream(args.spliterator(), false).map(this::buildArg).toList(),
                loc(args)
            );
        }

        private Annotation buildAnnotation(Liblktlang.DeclAnnotation annotation) {
            return new Annotation(
                loc(annotation),
                annotation.fName().getText(),
                annotation.fArgs().isNone() ? null : buildArgs(annotation.fArgs().fArgs())
            );
        }

        private FullDecl getFullDecl(Liblktlang.Decl decl) {
            for (var parent : decl.parents(false)) {
                if (parent instanceof FullDecl fd) return fd;
            }
            return null;
        }

        private Optional<Declaration> buildDecl(Liblktlang.Decl decl) {
            return switch (decl) {
                case Liblktlang.FunDecl funDecl -> {
                    final var name = funDecl.fSynName().getText();
                    frames.declareBinding(name);
                    // Full decl
                    final var fullDecl = getFullDecl(funDecl);

                    // Annotation
                    final var annotations = fullDecl.fDeclAnnotations();
                    final var annotation = annotations.getChildrenCount() > 0
                        ? buildAnnotation((Liblktlang.DeclAnnotation) annotations.getChild(0))
                        : null;

                    yield Optional.of(
                        new FunctionDeclaration(
                            loc(funDecl),
                            annotation,
                            frames.getBinding(name),
                            createFunExpr(
                                funDecl,
                                name,
                                fullDecl.fDoc(),
                                funDecl.fBody(),
                                funDecl.fParams()
                            )
                        )
                    );
                }
                case Liblktlang.ValDecl valDecl -> {
                    final var name = valDecl.fSynName().getText();
                    // Build expr BEFORE the name is bound
                    final var value = buildExpr(valDecl.fExpr());
                    frames.declareBinding(name);
                    yield Optional.of(
                        new ValueDeclaration(loc(valDecl), frames.getBinding(name), value)
                    );
                }
                case Liblktlang.StructDecl structDecl -> {
                    // Structs declarations are lowered to a constructor
                    final var name = structDecl.fSynName().getText();
                    frames.declareBinding(name);
                    final var slot = frames.getBinding(name);

                    final var fullDecl = getFullDecl(structDecl);
                    final var doc = fullDecl.fDoc();

                    // Build constructor formal parameters
                    final var params = new String[structDecl.fDecls().getChildrenCount()];
                    final var types = new String[params.length];
                    final var defaultVals = new Expr[params.length];

                    final var localDecls = structDecl.fDecls().iterator();
                    for (int i = 0; i < params.length; i++) {
                        final var localDecl = localDecls.next().fDecl();

                        if (localDecl instanceof Liblktlang.FieldDecl fieldDecl) {
                            params[i] = fieldDecl.fSynName().getText();
                            types[i] = fieldDecl.fDeclType().getText();
                            if (!fieldDecl.fDefaultVal().isNone()) {
                                defaultVals[i] = buildExpr(fieldDecl.fDefaultVal());
                            }
                        } else errors.unsupportedConstruction(loc(localDecl));
                    }

                    frames.enterFrame(structDecl);

                    // Build body

                    final var keys = new String[params.length + 1];
                    final var vals = new Expr[params.length + 1];

                    for (int i = 0; i < params.length; i++) {
                        keys[i] = params[i];
                        vals[i] = new ReadParameter(
                            loc(structDecl.fDecls().getChild(i)),
                            frames.getParameter(params[i])
                        );
                    }

                    keys[keys.length - 1] = Constants.STRUCT_TYPE_TAG;
                    vals[vals.length - 1] = new StringLiteral(loc(structDecl.fSynName()), name);

                    final var body = new ObjectLiteral(loc(structDecl), keys, vals);

                    final var res = new FunctionDeclaration(
                        loc(structDecl),
                        null, // no annotation supported for structs
                        slot,
                        new FunExpr(
                            loc(structDecl),
                            frames.getFrameDescriptor(),
                            frames.getClosureDescriptor(),
                            params,
                            types,
                            new TypeRef[types.length],
                            defaultVals,
                            doc.isNone() ? "" : doc.pDenotedValue().value.trim(),
                            body,
                            name
                        )
                    );

                    frames.exitFrame();
                    yield Optional.of(res);
                }
                case EnumTypeDecl enumTypeDecl -> {
                    var enumName = enumTypeDecl.fSynName().getText();
                    var variants = enumTypeDecl.fLiterals().children();
                    frames.declareBinding(enumName);
                    yield Optional.of(
                        new ValueDeclaration(
                            loc(enumTypeDecl),
                            frames.getBinding(enumName),
                            new ObjectLiteral(
                                loc(enumTypeDecl.fLiterals()),
                                Arrays.stream(variants)
                                    .map(LktNode::getText)
                                    .toArray(String[]::new),
                                Arrays.stream(variants)
                                    .map(v -> new StringLiteral(loc(v), v.getText()))
                                    .toArray(Expr[]::new)
                            )
                        )
                    );
                }
                case GenericDecl genDecl -> buildDecl(genDecl.fDecl());
                case ClassDecl _ -> Optional.empty();
                default -> throw LKQLEngineException.create(
                    "Translation for " + decl.getKind() + " not implemented"
                );
            };
        }

        private Expr buildExpr(Liblktlang.Expr expr) {
            if (expr instanceof NumLit numLit) {
                try {
                    return new LongLiteral(loc(numLit), Long.parseLong(numLit.getText()));
                } catch (NumberFormatException e) {
                    return new BigIntegerLiteral(loc(numLit), new BigInteger(numLit.getText()));
                }
            } else if (expr instanceof BigNumLit) {
                errors.invalidBigIntegerLiteral(loc(expr));
                return null;
            } else if (expr instanceof NullLit nullLit) {
                return new NullLiteral(loc(nullLit));
            } else if (expr instanceof Liblktlang.ParenExpr parenExpr) {
                return buildExpr(parenExpr.fExpr());
            } else if (expr instanceof CallExpr callExpr) {
                final Liblktlang.Expr calleeNode = callExpr.fName();

                // Special case for the "Unit()" call. This is the constructor for the "Unit" type
                // in the Lkt language.
                if (calleeNode.getText().equals("Unit")) {
                    return new UnitLiteral(loc(callExpr));
                }

                return switch (getReferencedDecl(calleeNode)) {
                    case Liblktlang.ClassDecl classDecl -> {
                        yield new ConstructorCall(
                            loc(callExpr),
                            new Identifier(loc(calleeNode), calleeNode.getText()),
                            getNodeDescription(classDecl.fSynName()),
                            buildArgs(callExpr.fArgs()),
                            errors
                        );
                    }
                    case null, default -> {
                        // In all other cases, translate the call expression to a function call
                        final Expr callee = buildExpr(callExpr.fName());
                        final ArgList arguments = buildArgs(callExpr.fArgs());
                        yield FunCallNodeGen.create(
                            loc(callExpr),
                            calleeNode instanceof Liblktlang.DotExpr dot &&
                                dot.fNullCond().pAsBool(),
                            2,
                            Arrays.stream(arguments.getArgs())
                                .map(Arg::getArgExpr)
                                .toArray(Expr[]::new),
                            Arrays.stream(arguments.getArgs())
                                .map(Arg::getArgStringName)
                                .toArray(String[]::new),
                            callee
                        );
                    }
                };
            } else if (expr instanceof GenericInstantiation genericCallExpr) {
                return buildExpr(genericCallExpr.fName());
            } else if (expr instanceof Liblktlang.BlockExpr blockExpr) {
                frames.enterFrame(blockExpr);
                var blockBody = new ArrayList<BlockBody>();
                var clauses = blockExpr.fClauses();
                for (int i = 0; i < clauses.getChildrenCount() - 1; i++) {
                    final var decl = ((Liblktlang.FullDecl) ((BlockExprClause) clauses.getChild(
                                i
                            )).fClause()).fDecl();
                    buildDecl(decl)
                        .map(d -> new BlockBodyDecl(d.getSourceSection(), d))
                        .ifPresent(blockBody::add);
                }
                final var subExpr = buildExpr(
                    (Liblktlang.Expr) blockExpr.fClauses().getChild(clauses.getChildrenCount() - 1)
                );
                frames.exitFrame();
                return new BlockExpr(loc(blockExpr), blockBody.toArray(new BlockBody[0]), subExpr);
            } else if (expr instanceof RefId id) {
                // In LKQL, true & false are keywords. In Lkt, they're just an instance of the Bool
                // enum. Waiting for more generalized handling of Lkt enums in LKQL, we'll just do
                // a manual translation here
                if (Objects.equals(id.getText(), "true")) {
                    return new BooleanLiteral(loc(id), true);
                } else if (Objects.equals(id.getText(), "false")) {
                    return new BooleanLiteral(loc(id), false);
                }

                return buildRead(id.getText(), loc(id));
            } else if (expr instanceof Isa isA) {
                // Translate the is clause node expression
                var nodeExpr = buildExpr(isA.fExpr());
                frames.enterFrame(isA);
                var pattern = buildPattern(isA.fPattern());
                frames.exitFrame();
                return IsClauseNodeGen.create(loc(isA), pattern, nodeExpr);
            } else if (expr instanceof Liblktlang.CastExpr castExpr) {
                var inner = buildExpr(castExpr.fExpr());
                var castType = getReferencedNodeClass(castExpr.fDestType());
                var isStrict = castExpr.fExcludesNull().pAsBool();
                return new CastExpr(loc(castExpr), inner, castType, isStrict);
            } else if (expr instanceof StringLit stringLit) {
                return new StringLiteral(loc(stringLit), parseStringLiteral(stringLit));
            } else if (expr instanceof Liblktlang.ArrayLiteral arrayLiteral) {
                return new ListLiteral(
                    loc(arrayLiteral),
                    Arrays.stream(arrayLiteral.fExprs().children())
                        .map(e -> buildExpr((Liblktlang.Expr) e))
                        .toList()
                        .toArray(new Expr[0])
                );
            } else if (
                expr instanceof Liblktlang.BinOp binOp &&
                (binOp.fOp() instanceof OpStreamCons || binOp.fOp() instanceof OpStreamConcat)
            ) {
                // Special case for stream constructors since the right operand is lazy
                final var head = buildExpr(binOp.fLeft());
                this.frames.enterFrame(binOp.fRight());
                final var tail = buildExpr(binOp.fRight());

                final var res = switch (binOp.fOp().getKind()) {
                    case OP_STREAM_CONS -> StreamConsNodeGen.create(
                        loc(binOp),
                        tail,
                        this.frames.getFrameDescriptor(),
                        this.frames.getClosureDescriptor(),
                        head
                    );
                    case OP_STREAM_CONCAT -> StreamConcatNodeGen.create(
                        loc(binOp),
                        tail,
                        this.frames.getFrameDescriptor(),
                        this.frames.getClosureDescriptor(),
                        head
                    );
                    default -> null;
                };

                this.frames.exitFrame();
                return res;
            } else if (expr instanceof Liblktlang.BinOp binOp) {
                final var left = buildExpr(binOp.fLeft());
                final var right = buildExpr(binOp.fRight());

                final SourceSection location = loc(binOp);

                // Create the binary operator by switching on the operator type
                return switch (binOp.fOp().getKind()) {
                    case OP_PLUS -> BinPlusNodeGen.create(location, left, right);
                    case OP_MINUS -> BinMinusNodeGen.create(location, left, right);
                    case OP_MULT -> BinMulNodeGen.create(location, left, right);
                    case OP_DIV -> BinDivNodeGen.create(location, left, right);
                    case OP_AND -> BinAndNodeGen.create(location, left, right);
                    case OP_OR -> BinOrNodeGen.create(location, left, right);
                    case OP_EQ -> BinEqNodeGen.create(location, left, right);
                    case OP_NE -> UnNotNodeGen.create(
                        location,
                        BinEqNodeGen.create(location, left, right)
                    );
                    case OP_AMP -> BinConcatNodeGen.create(location, left, right);
                    case OP_LT -> BinLtNodeGen.create(location, left, right);
                    case OP_LTE -> BinLeqNodeGen.create(location, left, right);
                    case OP_GT -> BinGtNodeGen.create(location, left, right);
                    case OP_GTE -> BinGeqNodeGen.create(location, left, right);
                    default -> null;
                };
            } else if (expr instanceof Liblktlang.UnOp unOp) {
                final var arg = buildExpr(unOp.fExpr());
                final SourceSection location = loc(unOp);
                return switch (unOp.fOp().getKind()) {
                    case OP_MINUS -> UnMinusNodeGen.create(location, arg);
                    case OP_PLUS -> UnPlusNodeGen.create(location, arg);
                    default -> null;
                };
            } else if (expr instanceof NotExpr notExpr) {
                return UnNotNodeGen.create(loc(notExpr), buildExpr(notExpr.fExpr()));
            } else if (expr instanceof Liblktlang.IfExpr ifExpr) {
                final var condExpr = buildExpr(ifExpr.fCondExpr());
                final var consExpr = buildExpr(ifExpr.fThenExpr());

                // final else branch
                var elseExpr = buildExpr(ifExpr.fElseExpr());

                // Collect elif branches
                final var alts = new ArrayDeque<ElsifBranch>();
                ifExpr.fAlternatives().forEach(alts::add);

                // Iterate from the last elif
                for (var alt : alts.reversed()) {
                    final var altCond = buildExpr(alt.fCondExpr());
                    final var altCons = buildExpr(alt.fThenExpr());
                    // last elif becomes the "else" part of the previous branch
                    elseExpr = CondExprNodeGen.create(loc(alt), altCond, altCons, elseExpr);
                }
                // now elseExpr contains all elif branches
                return CondExprNodeGen.create(loc(ifExpr), condExpr, consExpr, elseExpr);
            } else if (expr instanceof SubscriptExpr subscriptExpr) {
                return IndexingNodeGen.create(
                    loc(subscriptExpr),
                    subscriptExpr.fNullCond() instanceof NullCondQualifierPresent,
                    buildExpr(subscriptExpr.fPrefix()),
                    buildExpr(subscriptExpr.fIndex())
                );
            } else if (expr instanceof DotExpr dotExpr) {
                var loc = loc(dotExpr);
                var memberNode = dotExpr.fSuffix();
                var member = new Identifier(loc(memberNode), memberNode.getText());
                var prefix = dotExpr.fPrefix();
                return DotAccessWrapperNodeGen.create(
                    loc,
                    dotExpr.fNullCond() instanceof Liblktlang.NullCondQualifierPresent
                        ? SafeDotAccessNodeGen.create(loc, member, buildExpr(prefix))
                        : DotAccessNodeGen.create(loc, member, buildExpr(prefix))
                );
            } else if (expr instanceof MatchExpr matchExpr) {
                Expr matchVal = buildExpr(matchExpr.fMatchExpr());
                var arms = Arrays.stream(matchExpr.fBranches().children())
                    .map(b -> (PatternMatchBranch) b)
                    .map(b -> {
                        frames.enterFrame(b);
                        var pattern = buildPattern(b.fPattern());
                        var branchExpr = buildExpr(b.fExpr());
                        frames.exitFrame();
                        return new MatchArm(loc(b), pattern, branchExpr);
                    })
                    .toList()
                    .toArray(new MatchArm[0]);
                return new Match(loc(matchExpr), matchVal, arms);
            } else if (expr instanceof Liblktlang.LambdaExpr lambdaExpr) {
                return createFunExpr(
                    lambdaExpr,
                    "<anonymous>",
                    null,
                    lambdaExpr.fBody(),
                    lambdaExpr.fParams()
                );
            } else if (expr instanceof Liblktlang.Query query) {
                var source = buildExpr(query.fSource());

                this.frames.enterFrame(query);

                var pattern = buildPattern(query.fPattern());
                var guard = query.fGuard().isNone() ? null : buildExpr(query.fGuard());
                var result = query.fMapping().isNone() ? null : buildExpr(query.fMapping());

                var frameDescriptor = this.frames.getFrameDescriptor();
                var closureDescriptor = this.frames.getClosureDescriptor();

                this.frames.exitFrame();

                return QueryComprehensionNodeGen.create(
                    loc(query),
                    frameDescriptor,
                    closureDescriptor,
                    pattern,
                    guard,
                    result,
                    source
                );
            } else {
                throw LKQLEngineException.create(
                    "Translation for " + expr.getKind() + " not " + "implemented"
                );
            }
        }

        private Pattern buildPattern(Liblktlang.Pattern pattern) {
            return switch (pattern) {
                case Liblktlang.ComplexPattern structPattern when (
                    structPattern.fPattern() instanceof Liblktlang.TypePattern typePattern &&
                    typePattern.fTypeName().pReferencedDecl() instanceof
                        Liblktlang.StructDecl structDecl
                ):
                    yield buildStructPattern(structPattern, structDecl);
                case Liblktlang.ComplexPattern complexPattern:
                    Pattern result = null;

                    final Integer slot;
                    if (complexPattern.fDecl().isNone()) {
                        slot = null;
                    } else {
                        // Get the value of the binding
                        final String name = complexPattern.fDecl().fSynName().getText();
                        this.frames.declareBinding(name);
                        slot = this.frames.getBinding(name);
                    }

                    // Make simple pattern
                    if (!complexPattern.fPattern().isNone()) {
                        result = buildPattern(complexPattern.fPattern());
                    }

                    // Make extended pattern
                    if (complexPattern.fDetails().getChildrenCount() > 0) {
                        // Get the pattern details
                        final List<NodePatternDetail> details = new ArrayList<>();
                        for (var detail : complexPattern.fDetails()) {
                            if (detail instanceof Liblktlang.DestructuringPatternDetail) {
                                errors.destructuringNonStruct(loc(detail));
                            } else {
                                details.add(buildPatternDetail(detail));
                            }
                        }

                        result = new ExtendedNodePattern(
                            loc(complexPattern),
                            result,
                            details.toArray(new NodePatternDetail[0])
                        );
                    }

                    if (!complexPattern.fDecl().isNone()) {
                        // Make binding pattern
                        result = new BindingPattern(loc(complexPattern), slot, result);
                    }

                    if (!complexPattern.fPredicate().isNone()) {
                        // Make filtered pattern
                        result = new FilteredPattern(
                            loc(complexPattern),
                            result,
                            buildExpr(complexPattern.fPredicate())
                        );
                    }

                    yield result;
                case Liblktlang.NullPattern nullPattern:
                    yield new NullPattern(loc(nullPattern));
                case Liblktlang.IntegerPattern integerPattern:
                    try {
                        yield IntegerPatternNodeGen.create(
                            loc(integerPattern),
                            Integer.parseInt(integerPattern.getText())
                        );
                    } catch (NumberFormatException e) {
                        errors.invalidIntegerPattern(loc(integerPattern));
                        yield null;
                    }
                case Liblktlang.BoolPatternTrue truePattern:
                    yield BoolPatternNodeGen.create(loc(truePattern), true);
                case Liblktlang.BoolPatternFalse falsePattern:
                    yield BoolPatternNodeGen.create(loc(falsePattern), false);
                case Liblktlang.NotPattern notPattern:
                    yield new NotPattern(loc(notPattern), buildPattern(notPattern.fSubPattern()));
                case Liblktlang.TypePattern typePattern:
                    if (typePattern.fTypeName().getText().equals("BaseNode")) {
                        yield new NodeKindPattern(
                            loc(typePattern),
                            LangkitSupport.NodeInterface.class
                        );
                    }
                    yield new NodeKindPattern(
                        loc(typePattern),
                        getReferencedNodeClass(typePattern.fTypeName())
                    );
                case Liblktlang.AnyTypePattern univPattern:
                    yield new UniversalPattern(loc(univPattern));
                case Liblktlang.StringPattern stringPattern:
                    yield StringPatternNodeGen.create(
                        loc(stringPattern),
                        StringUtils.translateEscapes(stringPattern.pDenotedValue().value)
                    );
                case Liblktlang.RegexPattern regexPattern:
                    yield RegexPatternNodeGen.create(
                        loc(regexPattern),
                        regexPattern.pDenotedValue().value
                    );
                case Liblktlang.ParenPattern parenPattern:
                    yield buildPattern(parenPattern.fSubPattern());
                case Liblktlang.OrPattern orPattern:
                    yield new OrPattern(
                        loc(orPattern),
                        buildPattern(orPattern.fLeftSubPattern()),
                        buildPattern(orPattern.fRightSubPattern())
                    );
                case Liblktlang.ScopedPattern scopedPattern:
                    yield buildPattern(scopedPattern.fSubPattern());
                default:
                    throw LKQLEngineException.create(
                        "Translation for " + pattern.getKind() + " " + "not implemented"
                    );
            };
        }

        private Pattern buildStructPattern(
            Liblktlang.ComplexPattern structPattern,
            Liblktlang.StructDecl structDecl
        ) {
            final var patternDetails = structPattern.fDetails();
            final var structName = structDecl.fSynName().getText();

            final var keys = new String[patternDetails.getChildrenCount() + 1];
            final var patterns = new Pattern[keys.length];

            keys[0] = Constants.STRUCT_TYPE_TAG;
            patterns[0] = RegexPatternNodeGen.create(loc(structPattern.fPattern()), structName);

            final var fields = new ArrayList<String>(structDecl.fDecls().getChildrenCount());
            for (final var d : structDecl.fDecls()) {
                if (d.fDecl() instanceof Liblktlang.FieldDecl field) {
                    fields.add(field.fSynName().getText());
                }
                // no else clause because an exception should be raised only
                // when lowering the StructDecl itself
            }

            int fieldPatternCount = 0,
                destructuringPatternCount = 0;

            final var detailsIterator = patternDetails.iterator();
            for (int i = 1; i < patterns.length; i++) {
                final var patternDetail = detailsIterator.next();
                switch (patternDetail) {
                    case Liblktlang.FieldPatternDetail fieldPatternDetail -> {
                        final var name = fieldPatternDetail.fId().getText();
                        keys[i] = name;
                        patterns[i] = buildPattern(fieldPatternDetail.fExpectedValue());
                        fieldPatternCount++;

                        if (!fields.contains(name)) {
                            errors.noSuchFieldInStruct(structName, name, loc(fieldPatternDetail));
                        }
                    }
                    case Liblktlang.DestructuringPatternDetail destructuringPatternDetail -> {
                        patterns[i] = buildPattern(destructuringPatternDetail.fExpectedValue());
                        destructuringPatternCount++;
                    }
                    case Liblktlang.PropertyPatternDetail propertyPatternDetail -> {
                        errors.unsupportedConstruction(loc(propertyPatternDetail.fCall()));
                    }
                    default -> {
                        throw LKQLEngineException.shouldNotReachHere();
                    }
                }
            }

            if (destructuringPatternCount > 0) {
                if (fieldPatternCount > 0) {
                    // can't have both destructuring and field patterns
                    errors.bothDestructuringAndFieldDetails(loc(patternDetails));
                    return null;
                }

                if (destructuringPatternCount != fields.size()) {
                    // must destructure exactly all fields
                    errors.wrongDestructuringArity(
                        structName,
                        fields.size(),
                        destructuringPatternCount,
                        loc(patternDetails)
                    );
                    return null;
                }

                // destructuring is ok, set keys
                for (int i = 1; i < keys.length; i++) keys[i] = fields.get(i - 1);
            }

            return ObjectPatternNodeGen.create(loc(structPattern), patterns, keys, null);
        }

        private NodePatternDetail buildPatternDetail(Liblktlang.PatternDetail patternDetail) {
            return switch (patternDetail) {
                case Liblktlang.FieldPatternDetail fieldPatternDetail -> {
                    // Translate the node pattern detail fields
                    final String name = fieldPatternDetail.fId().getText();
                    final Pattern expected = buildPattern(fieldPatternDetail.fExpectedValue());

                    // Return the new node pattern field detail
                    yield NodePatternFieldNodeGen.create(loc(patternDetail), name, expected);
                }
                case Liblktlang.PropertyPatternDetail propertyPatternDetail -> {
                    // Translate the node pattern detail fields
                    final var callExpr = propertyPatternDetail.fCall();
                    final String propertyName = callExpr.fName().getText();
                    final ArgList argList = buildArgs(callExpr.fArgs());
                    final Pattern expected = buildPattern(propertyPatternDetail.fExpectedValue());

                    // Return the new node pattern property detail
                    yield NodePatternPropertyNodeGen.create(
                        loc(propertyPatternDetail),
                        propertyName,
                        Arrays.stream(argList.getArgs()).map(Arg::getArgExpr).toArray(Expr[]::new),
                        expected
                    );
                }
                default -> {
                    throw LKQLEngineException.shouldNotReachHere();
                }
            };
        }
    }

    public static boolean isBuiltin(Liblktlang.FullDecl decl) {
        return StreamSupport.stream(decl.fDeclAnnotations().spliterator(), false).anyMatch(a ->
            a.fName().getText().equals("builtin")
        );
    }

    public static TopLevelList buildLKQLNode(
        Source source,
        LangkitRoot root,
        ScriptFrames frames,
        LKQLStaticErrors errors
    ) {
        return new TranslationPass(source, frames, errors).buildRoot(root);
    }
}
