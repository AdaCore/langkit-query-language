//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.liblktlang.Liblktlang;
import java.io.IOException;
import java.lang.reflect.ParameterizedType;
import java.lang.reflect.Type;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * This class is the main entry point of the LKQL stubs generator. Its role is to take a Lkt spec
 * as input and generate a stub file from it.
 * The generated file contains information required to perform type checking on LKQL scripts that
 * use the Langkit spec generated from the input Lkt spec.
 */
public class StubsGenerator {

    public static void main(String[] args) {
        // Get script arguments
        final var outputDirectory = args[0];
        final var targetClass = args[1];

        final String baseName;

        // Load the required analysis library
        LangkitSupport.Reflection.Library analysisLib;
        try {
            var analysisLibClass = Class.forName(targetClass);
            var descriptionGetter = analysisLibClass.getMethod("getDescription");
            analysisLib = (LangkitSupport.Reflection.Library) descriptionGetter.invoke(null);
            baseName = analysisLibClass.getSimpleName().toLowerCase();
        } catch (ReflectiveOperationException e) {
            throw new RuntimeException(e);
        }

        // Get output files
        final var stubsOutputFile = Paths.get(outputDirectory).resolve(baseName + ".lkql");
        final var rewritingOutputFile = Paths.get(outputDirectory).resolve(
            baseName + "_rewriting.lkql"
        );

        // Create the string builders used to accumulate the result
        var stubContent = new StringBuilder("# lkql version: 2\n\n");
        var rewritingContent = new StringBuilder("# lkql version: 2\n\n");

        stubContent.append("import ").append(baseName).append("_rewriting as rewriting\n\n");

        // Generate enumeration types
        stubContent.append("# ===== Enumeration types =====\n\n");
        for (var enumEntry : analysisLib
            .enumMap()
            .entrySet()
            .stream()
            .sorted(Map.Entry.comparingByKey())
            .toList()) {
            emitEnum(enumEntry.getValue(), stubContent);
        }

        // Generate struct types
        stubContent.append("# ===== Structure types =====\n\n");
        for (var structEntry : analysisLib
            .structMap()
            .entrySet()
            .stream()
            .filter(e -> e.getValue().isPublic())
            .sorted(Map.Entry.comparingByKey())
            .toList()) {
            emitStruct(structEntry.getValue(), stubContent);
        }

        // Generate class for nodes
        stubContent.append("# ===== Node stubs =====\n\n");
        for (var nodeEntry : analysisLib
            .nodeMap()
            .entrySet()
            .stream()
            .sorted(Map.Entry.comparingByKey())
            .toList()) {
            emitNode(nodeEntry.getValue(), stubContent);
            emitRewriting(nodeEntry.getValue(), rewritingContent);
        }

        // Get the output file, create it if required and write the result in it
        try {
            Files.deleteIfExists(stubsOutputFile);
            Files.createFile(stubsOutputFile);
            Files.writeString(stubsOutputFile, stubContent, StandardOpenOption.WRITE);

            Files.deleteIfExists(rewritingOutputFile);
            Files.createFile(rewritingOutputFile);
            Files.writeString(rewritingOutputFile, rewritingContent, StandardOpenOption.WRITE);
        } catch (IOException e) {
            throw new RuntimeException(e);
        }

        // Finally, try to parse and type check the emitted file to make sure it is valid
        try (
            var ctx = Liblktlang.AnalysisContext.create(
                null,
                null,
                Liblktlang.UnitProvider.createFromDirectories(
                    Liblktlang.LanguageMode.LKQL,
                    new String[] { outputDirectory }
                ),
                null,
                true,
                1
            )
        ) {
            // Load prelude
            ctx.getUnitFromBuffer(Prelude.getPreludeText(), "__prelude");
            var unit = ctx.getUnitFromFile(stubsOutputFile.toString());

            // Check parsing diagnostics
            var parsingDiags = unit.getDiagnostics();
            if (parsingDiags.length > 0) {
                throw new RuntimeException(
                    "Diagnostics when parsing the \"" +
                        stubsOutputFile +
                        "\" file:\n" +
                        String.join(
                            "\n",
                            Arrays.stream(parsingDiags)
                                .map(
                                    d ->
                                        "  " + makeDiag(d.message.toString(), d.sourceLocationRange)
                                )
                                .toList()
                        )
                );
            }

            // Then check for typing diagnostics
            var typingDiags = unit
                .getRoot()
                .walk()
                .filter(Liblktlang.LktNode::pXrefEntryPoint)
                .flatMap(n -> Arrays.stream(n.pNameresDiagnostics()))
                .map(
                    d ->
                        "  " +
                        makeDiag(
                            LangkitSupport.renderSolverDiag(d),
                            d.location.getSourceLocationRange()
                        )
                )
                .toList();
            if (!typingDiags.isEmpty()) {
                throw new RuntimeException(
                    "Diagnostic when typing the \"" +
                        stubsOutputFile +
                        "\" file:\n" +
                        String.join("\n", typingDiags)
                );
            }
        }
    }

    /**
     * Util function to output the Lkt definition of the provided enumeration type in the specified
     * buffer.
     */
    private static void emitEnum(LangkitSupport.Reflection.Enum enumType, StringBuilder output) {
        // Start by emitting the doc-string if there is one
        enumType.doc().ifPresent(d -> emitDocstring(d, "", output));

        // Then emit the enumeration type
        output.append("enum ").append(enumType.clazz().getSimpleName()).append(" {\n    case ");
        for (var val : enumType.values()) {
            output.append(val.name()).append(", ");
        }
        output.append("\n}\n\n");
    }

    /**
     * Util function to output the Lkt definition of the provided struct type in the specified
     * buffer.
     */
    private static void emitStruct(
        LangkitSupport.Reflection.Struct structType,
        StringBuilder output
    ) {
        // Emit doc-string for the structure type
        structType.doc().ifPresent(d -> emitDocstring(d, "", output));

        // Then emit the structure type
        output.append("struct ").append(toLktType(structType.clazz())).append(" {\n");
        var fieldPrefix = "    ";
        for (var field : structType.fields()) {
            field.doc().ifPresent(d -> emitDocstring(d, fieldPrefix, output));
            output
                .append(fieldPrefix)
                .append(field.name())
                .append(": ")
                .append(toLktType(field.type()));
            field.defaultValue().ifPresent(v -> output.append(" = ").append(toLktLiteral(v)));
            output.append("\n\n");
        }
        output.append("}\n\n");
    }

    /** Util function to emit the Lkt stubs for the provided node type in the output buffer. */
    private static void emitNode(LangkitSupport.Reflection.Node nodeType, StringBuilder output) {
        // Start by emitting the node docstring
        nodeType.doc().ifPresent(d -> emitDocstring(d, "", output));

        // Then emit the class declaration
        output.append("class ").append(nodeType.className()).append(": ");

        // Now handle the inheritance part
        var superNodeType = nodeType.clazz().getSuperclass();
        if (superNodeType == Object.class) {
            output.append("BaseNode ");
        } else {
            output.append(toLktType(superNodeType)).append(' ');
        }

        // Handle list nodes
        if (nodeType.isListNode()) {
            final var elementClass = getElementClass(nodeType);
            // Emit special field for constructor typing
            output
                .append("implements Indexable[")
                .append(elementClass.getSimpleName())
                .append("] ");
        }

        output.append("{\n");

        // Specialize types for RootNode
        if (superNodeType == Object.class) {
            output
                .append("    @builtin @property fun parent(): ")
                .append(nodeType.className())
                .append("\n");
            output
                .append("    @builtin fun parents(include_self: Bool = true): List[")
                .append(nodeType.className())
                .append("]\n");
            output
                .append("    @builtin @property fun children(): List[")
                .append(nodeType.className())
                .append("]\n");
            output
                .append("    @builtin fun previous_sibling(): ")
                .append(nodeType.className())
                .append("\n");
            output
                .append("    @builtin fun next_sibling(): ")
                .append(nodeType.className())
                .append("\n");
        }

        // Emit the "to_rewriting" property
        output
            .append("    |\" Get a handle to this node for the rewriting API.\n")
            .append("    @builtin @property fun to_rewriting(): rewriting.")
            .append(nodeType.className())
            .append("\n\n");

        // Emit all fields and properties to represent
        nodeType
            .fieldDescriptions()
            .entrySet()
            .stream()
            .filter(e -> e.getKey().startsWith("f_") || e.getKey().startsWith("p_"))
            .filter(e -> e.getValue().javaMethod().getDeclaringClass() == nodeType.clazz())
            .sorted(Map.Entry.comparingByKey())
            .forEach(f -> emitField(f.getKey(), f.getValue(), output));

        // Finally close the node class
        output.append("}\n\n");
    }

    private static Class<?> getElementClass(LangkitSupport.Reflection.Node nodeType) {
        try {
            // get Iterator<T> from iterator() method of list node
            final var genericIteratorType = (ParameterizedType) nodeType
                .clazz()
                .getMethod("iterator")
                .getGenericReturnType();
            // get type T from Iterator<T>
            return (Class<?>) genericIteratorType.getActualTypeArguments()[0];
        } catch (NoSuchMethodException e) {
            throw new AssertionError("Could not access the element type of a list node.", e);
        }
    }

    private static void emitRewriting(
        LangkitSupport.Reflection.Node nodeType,
        StringBuilder output
    ) {
        // Start by emitting the class declaration
        output.append("class ").append(nodeType.className()).append(": ");

        // Now handle the inheritance part
        var superNodeType = nodeType.clazz().getSuperclass();
        if (superNodeType == Object.class) {
            output.append("RewritingNode ");
        } else {
            output.append(toLktType(superNodeType)).append(' ');
        }
        output.append("{\n");

        // Emit the "clone" property
        output
            .append("    @builtin @property fun clone(): ")
            .append(nodeType.className())
            .append('\n');

        // Emit all fields to represent
        nodeType
            .fieldDescriptions()
            .entrySet()
            .stream()
            .filter(e -> e.getKey().startsWith("f_"))
            .filter(e -> e.getValue().javaMethod().getDeclaringClass() == nodeType.clazz())
            .sorted(Map.Entry.comparingByKey())
            .forEach(f -> emitField(f.getKey(), f.getValue(), output));

        // Handle list nodes
        if (nodeType.isListNode()) {
            final var elementClass = getElementClass(nodeType);
            // Emit special field for constructor typing
            output
                .append("    _elements: List[")
                .append(elementClass.getSimpleName())
                .append("] = []\n");
        }

        // Handle token nodes
        if (nodeType.isTokenNode()) {
            // Emit special field for constructor typing
            output.append("    _token: String\n");
        }

        // Finally close the rewriting class
        output.append("}\n\n");
    }

    private static void emitField(
        String fieldName,
        LangkitSupport.Reflection.Field field,
        StringBuilder output
    ) {
        var fieldPrefix = "    ";

        // Start by emitting the docstring of the field
        field.doc().ifPresent(d -> emitDocstring(d, fieldPrefix, output));

        // Indent the field declaration
        output.append(fieldPrefix);

        if (fieldName.startsWith("f_")) {
            // Emit the field as a parsing one
            output.append("@parse_field ");
            if (field.isNullable()) output.append("@nullable ");
            output.append(fieldName);
        } else {
            // Declare the property with its parameters
            output.append("@external() fun ").append(fieldName).append('(');
            for (int i = 0; i < field.params().size(); i++) {
                var param = field.params().get(i);
                output.append(param.name()).append(": ").append(toLktType(param.type()));
                param.defaultValue().ifPresent(v -> output.append(" = ").append(toLktLiteral(v)));
                if (i < field.params().size() - 1) {
                    output.append(", ");
                }
            }
            output.append(')');
        }

        // Then add the field type or the function return type
        output.append(": ").append(toLktType(field.javaMethod().getReturnType())).append("\n\n");
    }

    /**
     * Emit in the specified output an LKQL docstring with the provided documentation, each line
     * being prefixed by a given prefix.
     */
    private static void emitDocstring(String documentation, String prefix, StringBuilder output) {
        // Process Ada RM link instructions
        var rmLinkPattern = Pattern.compile(":rmlink:`([^`]+)`");
        var processedDoc = rmLinkPattern
            .matcher(documentation)
            .replaceAll(m -> {
                var sectionName = m.group(1);
                var sectionRef = sectionName.replace('.', '-');
                return (
                    "[RM " +
                    sectionName +
                    "](http://www.ada-auth.org/standards/2xrm/html/RM-" +
                    sectionRef +
                    ".html)"
                );
            });

        // Process GNAT RM instructions
        var gnatRmPattern = Pattern.compile(":gnat_rm:`([^`]+)`");
        processedDoc = gnatRmPattern
            .matcher(processedDoc)
            .replaceAll(m -> {
                var sectionRef = m.group(1);
                var sectionName = sectionRef.replace('-', ' ');
                return (
                    "[GNAT RM (" +
                    sectionName +
                    ")](https://docs.adacore.com/gnat_rm-docs/html/gnat_rm/gnat_rm/gnat_language_extensions.html#" +
                    sectionRef +
                    ')'
                );
            });

        // Now process type references
        var typeRefPattern = Pattern.compile(":(typeref|ref):`([^`]+)`");
        processedDoc = typeRefPattern
            .matcher(processedDoc)
            .replaceAll(m -> "``" + m.group(2) + "``");

        // Finally, format the docstring to an LKQL block string literal
        var docLines = processedDoc.split("\n");
        for (var line : docLines) {
            var docLine = "|\" " + line;
            output.append(prefix).append(docLine.stripTrailing()).append('\n');
        }
    }

    /**
     * Get the Lkt type corresponding to the provided Java class object. This function may raise an
     * exception if the provided Java class cannot be represented in Lkt.
     */
    private static String toLktType(Class<?> clazz) {
        return switch (clazz) {
            case Object _ when clazz == boolean.class || clazz == Boolean.class -> "Bool";
            case Object _ when (
                clazz == int.class || clazz == Integer.class || clazz == BigInteger.class
            ) -> "Int";
            case Object _ when (
                clazz == String.class ||
                LangkitSupport.SymbolInterface.class.isAssignableFrom(clazz)
            ) -> "String";
            case Object _ when (
                LangkitSupport.CharInterface.class.isAssignableFrom(clazz) ||
                LangkitSupport.StructInterface.class.isAssignableFrom(clazz) ||
                LangkitSupport.EnumInterface.class.isAssignableFrom(clazz) ||
                LangkitSupport.AnalysisUnit.class.isAssignableFrom(clazz) ||
                LangkitSupport.TokenInterface.class.isAssignableFrom(clazz) ||
                LangkitSupport.NodeInterface.class.isAssignableFrom(clazz)
            ) -> clazz.getSimpleName();
            case Object _ when (
                LangkitSupport.LangkitIterator.class.isAssignableFrom(clazz)
            ) -> "Iterator[" +
            toLktType(genericArgs(clazz.getGenericInterfaces()[0]).getFirst()) +
            ']';
            case Object _ when clazz.isArray() -> "List[" + toLktType(clazz.componentType()) + ']';
            default -> throw new RuntimeException("Cannot map " + clazz + " to a Lkt type");
        };
    }

    /**
     * Turn the provided Java value to a Lkt literal, raising an exception if this is not possible.
     */
    private static String toLktLiteral(Object o) {
        return switch (o) {
            case Boolean b -> b.toString();
            case Integer i -> i.toString();
            case String s -> '"' + s + '"';
            case LangkitSupport.EnumInterface e -> toLktType(e.getClass()) +
            "." +
            e.toString().toLowerCase();
            case LangkitSupport.NodeInterface n when n.isNone() -> "null";
            default -> throw new RuntimeException(
                "Cannot get an Lkt literal from " + o + " (" + o.getClass() + ')'
            );
        };
    }

    /** Internal util to get class of actual generic arguments parametrizing the provided type. */
    private static List<Class<?>> genericArgs(Type type) {
        var res = new ArrayList<Class<?>>();
        for (var typeArg : ((ParameterizedType) type).getActualTypeArguments()) {
            res.add((Class<?>) typeArg);
        }
        return res;
    }

    /** Util function to create a textual diagnostic from information. */
    private static String makeDiag(String text, LangkitSupport.SourceLocationRange slocRange) {
        return slocRange.start.line + ":" + slocRange.start.column + ": " + text;
    }
}
