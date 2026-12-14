//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.driver.subcommands;

import com.adacore.lkql_jit.Constants;
import com.adacore.lkql_jit.driver.diagnostics.DiagnosticCollector;
import com.adacore.lkql_jit.driver.diagnostics.DiagnosticLogHandler;
import com.adacore.lkql_jit.options.LKQLOptions;
import java.io.File;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.*;
import java.util.concurrent.Callable;
import org.graalvm.launcher.AbstractLanguageLauncher;
import picocli.CommandLine;

public abstract class BaseSubcommand extends AbstractLanguageLauncher implements Callable<Integer> {

    // ----- Attributes -----

    /** Whether the current output support ANSI colors. */
    protected final boolean supportAnsi;

    /** Provide support for diagnostic collection in sub-commands. */
    protected final DiagnosticCollector diagnostics;

    /** Handle log from the Truffle engine. */
    protected final DiagnosticLogHandler logHandler;

    // ----- Constructors -----

    protected BaseSubcommand() {
        this.supportAnsi = CommandLine.Help.Ansi.AUTO.enabled();
        this.diagnostics = new DiagnosticCollector();
        this.logHandler = new DiagnosticLogHandler(diagnostics);
    }

    // ----- Instance methods -----

    /** Get the list of directories composing the `LKQL_PATH` environment variable. */
    protected List<Path> lkqlPaths() {
        final var lkqlPath = System.getenv(Constants.LKQL_PATH);
        return lkqlPath == null
            ? List.of()
            : Arrays.stream(lkqlPath.split(File.pathSeparator)).map(Paths::get).toList();
    }

    // ----- Inner classes -----

    /**
     * This class defines all "common" CLI arguments that all LKQL subcommands which wraps the LKQL
     * engine should accept.
     */
    public static class EngineArgs {

        @CommandLine.Option(
            names = { "-C", "--charset" },
            description = "Charset to use for the source decoding"
        )
        public String charset;

        @CommandLine.Option(
            names = "--missing-file-is-error",
            description = "Consider and log missing files as errors"
        )
        public Boolean missingFileIsError = false;

        @CommandLine.Option(
            names = { "-t", "--typecheck-mode" },
            description = "Whether to typecheck LKQL V2 rules (default is WARN)." +
                "%nPossible values: ${COMPLETION-CANDIDATES}"
        )
        public LKQLOptions.TypecheckingMode typecheckingMode = LKQLOptions.TypecheckingMode.WARN;

        @CommandLine.Option(
            names = { "--types-log" },
            description = "File where the observed runtime types will be logged"
        )
        public String typesLogFile;

        @CommandLine.Option(
            names = { "-v", "--verbosity" },
            description = "Level from which to show diagnostics (default is WARNING)." +
                "%nPossible values: ${COMPLETION-CANDIDATES}"
        )
        public VerbosityLevel verbosityLevel = VerbosityLevel.WARNING;

        public void fillEngineOptions(LKQLOptions.Builder optionsBuilder) {
            optionsBuilder
                .charset(charset)
                .missingFileIsError(missingFileIsError)
                .typecheckingMode(typecheckingMode)
                .typesLogFile(typesLogFile);
        }
    }

    /** This class defines all CLI arguments dedicated to GPR related argument parsing. */
    public static class GPRArgs {

        @CommandLine.Option(
            names = { "-aP" },
            description = "Add <directory> to the project search path",
            paramLabel = "<directory>"
        )
        public List<Path> ap = new ArrayList<>();

        @CommandLine.Option(
            names = { "--autoconf" },
            description = "Specify/create the main config project file name",
            paramLabel = "<file>"
        )
        public Path autoconf;

        @CommandLine.Option(
            names = { "--config" },
            description = "Specify the configuration project file name",
            paramLabel = "<file>"
        )
        public Path config;

        @CommandLine.Option(
            names = { "--db" },
            description = "Parse directory as an additional knowledge base",
            paramLabel = "<directory>"
        )
        public List<Path> db = new ArrayList<>();

        @CommandLine.Option(
            names = { "--db-" },
            description = "Do not load the standard knowledge base"
        )
        public boolean dbMinus;

        @CommandLine.Option(
            names = { "--implicit-with" },
            description = "Add the given projects as a dependency on all loaded projects",
            paramLabel = "<project>"
        )
        public List<String> implicitWith = new ArrayList<>();

        @CommandLine.Option(names = { "-eL" }, description = "Follows symlinks for project files")
        public boolean resolveLinks;

        @CommandLine.Option(names = { "--no-project" }, description = "Do not use a project file")
        public boolean noProject;

        @CommandLine.Option(
            names = { "-P" },
            description = "The project file",
            paramLabel = "<project>"
        )
        public String p;

        @CommandLine.Option(
            names = { "--root-dir" },
            description = "Root directory of obj/lib/exec to relocate",
            paramLabel = "<directory>"
        )
        public Path rootDir;

        @CommandLine.Option(
            names = { "--relocate-build-tree" },
            description = "Root obj/lib/exec dirs are current-directory or directory",
            paramLabel = "<directory>"
        )
        public Path relocateBuildTree;

        @CommandLine.Option(
            names = { "--RTS" },
            description = "Specify the Ada runtime",
            paramLabel = "<runtime>"
        )
        public String adaRts;

        @CommandLine.Option(
            names = { "--RTS:" },
            description = "Use --RTS:<lang>=<runtime> to specify the runtime for language <lang>",
            paramLabel = "<lang=runtime>"
        )
        public Map<String, String> rts = new HashMap<>();

        @CommandLine.Option(
            names = { "--src-subdirs" },
            description = "Prepend <obj>/directory to the list of source dirs for each project",
            paramLabel = "<directory>"
        )
        public Path srcSubdirs;

        @CommandLine.Option(
            names = { "--subdirs" },
            description = "Use directory as suffix to obj/lib/exec directories",
            paramLabel = "<directory>"
        )
        public Path subdirs;

        @CommandLine.Option(
            names = { "--target" },
            description = "Specify a target for cross platforms"
        )
        public String target;

        @CommandLine.Option(
            names = { "-X" },
            description = "Specify an external reference for Project Files",
            paramLabel = "<name=value>"
        )
        public Map<String, String> x;

        /** Fill the provided options builder with GPR CLI arguments parsed by this instance. */
        public void fillGPROptions(LKQLOptions.Builder optionsBuilder) {
            optionsBuilder
                .additionalProjectPaths(ap.stream().map(Path::toString).toList())
                .autoconf(autoconf == null ? null : autoconf.toString())
                .configFile(config == null ? null : config.toString())
                .additionalKnowledgeBases(db.stream().map(Path::toString).toList())
                .skipStandardKnowledgeBase(dbMinus)
                .implicitWiths(implicitWith)
                .followSymlinks(resolveLinks)
                .noProject(noProject)
                .projectFile(p)
                .rootDir(rootDir == null ? null : rootDir.toString())
                .relocateBuildTree(relocateBuildTree == null ? null : relocateBuildTree.toString())
                .adaRuntime(adaRts)
                .runtimes(rts)
                .srcSubdirs(srcSubdirs == null ? null : srcSubdirs.toString())
                .subdirs(subdirs == null ? null : subdirs.toString())
                .target(target)
                .scenarioVariables(x);
        }
    }

    // ----- Inner classes -----

    /** From which severity diagnostics should be shown. */
    public enum VerbosityLevel {
        ERROR,
        WARNING,
        INFO,
    }
}
