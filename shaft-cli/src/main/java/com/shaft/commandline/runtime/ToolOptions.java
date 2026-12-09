package com.shaft.commandline.runtime;

import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Option;

/**
 * Shared options mixed into every tool-invoking command.
 */
public class ToolOptions {

    @Option(names = "--json", description = "Print the raw JSON-RPC result.")
    public boolean json;

    @Option(names = "--args", paramLabel = "JSON", description = "Tool arguments as a JSON object, e.g. --args '{\"url\":\"https://x\"}'.")
    public String argsJson = "";

    @Option(names = "--stdio-ok", description = "Allow a throwaway one-shot server when no session is running.")
    public boolean stdioOk;

    @Option(names = "--stateless", description = "Run in-process without booting a child MCP JVM when supported.")
    public boolean stateless;

    @Option(names = "--compact", description = "Render a token-lean agent envelope and persist large payloads to disk.")
    public boolean compact;

    @Option(names = "--refs-only", description = "Return only compact @eN element ref lines when inspecting UI.")
    public boolean refsOnly;

    @Option(names = "--session", paramLabel = "NAME", description = "Target a named stateful daemon session.")
    public String sessionName = "";

    @Option(names = "--auto-session", description = "Lazily start the named daemon session if none is running.")
    public boolean autoSession;

    @Option(names = "--headless", description = "Execute browser, emulator, or desktop sessions headlessly.")
    public @Nullable Boolean headless;

    @Option(names = "--headed", description = "Execute browser, emulator, or desktop sessions with a visible UI.")
    public boolean headed;
}
