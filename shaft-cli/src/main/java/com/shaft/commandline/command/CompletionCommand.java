package com.shaft.commandline.command;

import picocli.AutoComplete;
import picocli.CommandLine.Command;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.io.PrintWriter;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.concurrent.Callable;

/**
 * Generates shell completion scripts for bash, zsh, fish, or powershell.
 */
@Command(mixinStandardHelpOptions = true,
        name = "completion",
        description = "Generate shell completion script (bash | zsh | fish | powershell).")
public final class CompletionCommand implements Callable<Integer> {

    @Parameters(index = "0", defaultValue = "bash", paramLabel = "SHELL",
            description = "bash | zsh | fish | powershell")
    private String shell;

    @Spec
    private CommandSpec spec;

    @Override
    public Integer call() {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        String target = shell == null ? "bash" : shell.trim().toLowerCase(Locale.ROOT);
        List<String> subcommands = new ArrayList<>();
        if (spec.parent() != null) {
            subcommands.addAll(spec.parent().subcommands().keySet());
        } else {
            subcommands.addAll(List.of("api", "browser", "call", "capture", "codegen", "completion",
                    "db", "design", "desktop", "doctor", "element", "explore", "file", "guide",
                    "healer", "mobile", "project", "report", "session", "setup", "terminal",
                    "tools", "triage"));
        }
        String joined = String.join(" ", subcommands);
        switch (target) {
            case "bash" -> out.println(AutoComplete.bash("shaft-cli",
                    spec.parent() == null ? spec.commandLine() : spec.parent().commandLine()));
            case "zsh" -> out.printf(
                    "#compdef shaft-cli%n_shaft_cli() { _arguments '1:command:(%s)'; }%ncompdef _shaft_cli shaft-cli%n",
                    joined);
            case "fish" -> {
                for (String sub : subcommands) {
                    out.printf("complete -c shaft-cli -f -n '__fish_use_subcommand' -a '%s'%n", sub);
                }
            }
            case "powershell", "pwsh" -> out.printf(
                    "Register-ArgumentCompleter -Native -CommandName shaft-cli -ScriptBlock { param($wordToComplete) @('%s') -split ' ' | Where-Object { $_ -like \"$wordToComplete*\" } }%n",
                    joined);
            default -> {
                err.println("Unsupported shell: " + shell + ". Use bash, zsh, fish, or powershell.");
                err.flush();
                return 2;
            }
        }
        out.flush();
        return 0;
    }
}
