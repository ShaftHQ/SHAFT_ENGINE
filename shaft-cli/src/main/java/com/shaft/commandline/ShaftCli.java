package com.shaft.commandline;

import com.shaft.commandline.command.ApiCommand;
import com.shaft.commandline.command.BrowserCommand;
import com.shaft.commandline.command.CallCommand;
import com.shaft.commandline.command.CaptureCommand;
import com.shaft.commandline.command.CodegenCommand;
import com.shaft.commandline.command.CompletionCommand;
import com.shaft.commandline.command.DashboardCommand;
import com.shaft.commandline.command.DbCommand;
import com.shaft.commandline.command.DesignCommand;
import com.shaft.commandline.command.DesktopCommand;
import com.shaft.commandline.command.DoctorCommand;
import com.shaft.commandline.command.ElementCommand;
import com.shaft.commandline.command.ExploreCommand;
import com.shaft.commandline.command.FileCommand;
import com.shaft.commandline.command.GuideCommand;
import com.shaft.commandline.command.HealerCommand;
import com.shaft.commandline.command.MobileCommand;
import com.shaft.commandline.command.ProjectCommand;
import com.shaft.commandline.command.PropertiesCommand;
import com.shaft.commandline.command.ReportCommand;
import com.shaft.commandline.command.RetroCommand;
import com.shaft.commandline.command.SessionCommand;
import com.shaft.commandline.command.SetupCommand;
import com.shaft.commandline.command.TerminalCommand;
import com.shaft.commandline.command.TestCommand;
import com.shaft.commandline.command.ToolsCommand;
import com.shaft.commandline.command.TraceCommand;
import com.shaft.commandline.command.TriageCommand;
import com.shaft.commandline.command.VisualCommand;
import picocli.CommandLine;
import picocli.CommandLine.Command;

import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.OutputStreamWriter;
import java.io.PrintWriter;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Root command for shaft-cli: a command-line client over the shaft-mcp capability set.
 */
@Command(
        name = "shaft-cli",
        mixinStandardHelpOptions = true,
        versionProvider = ShaftCli.ManifestVersionProvider.class,
        description = "Command-line client over the shaft-mcp capability set.",
        subcommands = {
                ToolsCommand.class,
                CallCommand.class,
                SessionCommand.class,
                SetupCommand.class,
                BrowserCommand.class,
                ElementCommand.class,
                MobileCommand.class,
                ApiCommand.class,
                DbCommand.class,
                DesktopCommand.class,
                TerminalCommand.class,
                FileCommand.class,
                ExploreCommand.class,
                CaptureCommand.class,
                CodegenCommand.class,
                HealerCommand.class,
                ProjectCommand.class,
                PropertiesCommand.class,
                TestCommand.class,
                TraceCommand.class,
                VisualCommand.class,
                GuideCommand.class,
                DesignCommand.class,
                DoctorCommand.class,
                ReportCommand.class,
                RetroCommand.class,
                TriageCommand.class,
                DashboardCommand.class,
                CompletionCommand.class,
                CommandLine.HelpCommand.class})
public final class ShaftCli {

    /**
     * Process entry point.
     *
     * @param args CLI arguments
     */
    public static void main(String[] args) {
        configureDefaultLog4j();
        PrintWriter out = utf8Writer(FileDescriptor.out);
        PrintWriter err = utf8Writer(FileDescriptor.err);
        CommandLine commandLine = new CommandLine(new ShaftCli()).setOut(out).setErr(err);
        System.exit(commandLine.execute(args));
    }

    /**
     * Points Log4j2 at {@code shaft-cli}'s ReportPortal-free default config unless the caller
     * already supplied {@code -Dlog4j.configurationFile} or a project-local override exists.
     */
    static void configureDefaultLog4j() {
        configureDefaultLog4j(Path.of(""));
    }

    static void configureDefaultLog4j(Path workingDirectory) {
        String existing = System.getProperty("log4j.configurationFile");
        if (existing != null && !existing.isBlank()) {
            return;
        }
        if (Files.isRegularFile(workingDirectory.resolve("src/main/resources/properties/log4j2.properties"))) {
            return;
        }
        URL resource = ShaftCli.class.getResource("/META-INF/shaft-cli/log4j2.properties");
        if (resource != null) {
            System.setProperty("log4j.configurationFile", resource.toExternalForm());
        }
    }

    private static PrintWriter utf8Writer(FileDescriptor descriptor) {
        return new PrintWriter(new OutputStreamWriter(new FileOutputStream(descriptor), StandardCharsets.UTF_8), true);
    }

    /**
     * Supplies the {@code --version} string from the jar manifest, falling back to a constant.
     */
    public static final class ManifestVersionProvider implements CommandLine.IVersionProvider {
        @Override
        public String[] getVersion() {
            String version = ShaftCli.class.getPackage().getImplementationVersion();
            return new String[]{"shaft-cli " + (version != null ? version : "(development)")};
        }
    }
}
