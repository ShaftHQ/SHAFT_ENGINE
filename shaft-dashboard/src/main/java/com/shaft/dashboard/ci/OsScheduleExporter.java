package com.shaft.dashboard.ci;

import com.shaft.dashboard.internal.DashboardJson;
import com.shaft.dashboard.internal.HostEnvSupport;
import com.shaft.dashboard.runner.TestRunner;

import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Generates portable OS-native scheduler definitions (Linux/macOS {@code crontab},
 * {@code systemd --user}, macOS {@code launchd} plist, Windows {@code schtasks}, and
 * headless {@code shaft-cli dashboard} commands) behind the {@link CiExporter} SPI.
 */
public final class OsScheduleExporter implements CiExporter {

    @Override
    public String id() {
        return "os";
    }

    @Override
    public String displayName() {
        return "OS Scheduler (cron / systemd / launchd / schtasks)";
    }

    @Override
    public ExportResult export(ExportRequest request) {
        String cleanId = CiExportSupport.safeId(request.pipelineId());
        Map<String, Object> out = buildExportMap(
                request.repoRoot(),
                request.executionPlan(),
                cleanId,
                request.pipeline(),
                request.daysOfWeek());
        String combined = "# CLI\n" + out.get("cliRunScheduleCmd")
                + "\n\n# Linux/macOS Crontab\n" + out.get("unixCrontabLine")
                + "\n\n# systemd --user\n" + out.get("systemdUserUnit")
                + "\n\n# macOS launchd plist\n" + out.get("macLaunchdPlist")
                + "\n\n# Windows schtasks\n" + out.get("windowsSchtasksCmd") + "\n";
        return new ExportResult(
                id(),
                "shaft-schedule-" + cleanId + ".txt",
                combined,
                List.of("Includes crontab, systemd --user, macOS launchd plist, and Windows schtasks"),
                out);
    }

    /**
     * Generates the structured OS scheduler map for {@link com.shaft.dashboard.scheduler.ScheduleManager}.
     *
     * @param repoRoot   repository root
     * @param testRunner test runner for plan preview
     * @param cleanId    sanitized pipeline id
     * @param pipeline   enriched pipeline map
     * @param days       normalized days of week
     * @return structured OS export map
     */
    public static Map<String, Object> export(
            Path repoRoot,
            TestRunner testRunner,
            String cleanId,
            Map<String, Object> pipeline,
            List<String> days) {
        Map<String, Object> runCfg = DashboardJson.asObjectMap(pipeline.get("runConfig"));
        boolean batchMode = Boolean.TRUE.equals(runCfg.get("batchMode"));
        Map<String, Object> previewPlan = batchMode ? testRunner.previewBatch(runCfg) : testRunner.preview(runCfg);
        return new OsScheduleExporter()
                .export(new ExportRequest(repoRoot, cleanId, pipeline, previewPlan, days, Set.of()))
                .metadata();
    }

    private static Map<String, Object> buildExportMap(
            Path repoRoot,
            Map<String, Object> previewPlan,
            String cleanId,
            Map<String, Object> pipeline,
            List<String> days) {
        String mode = DashboardJson.str(pipeline, "scheduleType", "nightly");
        String cron = CiExportSupport.cronExpression(pipeline);
        String cmdPreview = String.valueOf(previewPlan.getOrDefault("commandPreview", "mvn -B -ntp test"));
        String time = DashboardJson.str(pipeline, "timeOfDay", "02:00");
        int intervalMin = Math.max(5, DashboardJson.intVal(pipeline.get("intervalMinutes"), 360));
        String safeName = DashboardJson.str(pipeline, "name", "SHAFT_Pipeline").replaceAll("[^A-Za-z0-9_-]", "_");

        String cliRunScheduleCmd = "shaft-cli dashboard --repo \"" + repoRoot + "\" --run-schedule " + cleanId;
        String logFile = repoRoot.resolve("target/scheduled-" + cleanId + ".log").toString();
        String unixCrontab = cron + " " + cliRunScheduleCmd + " >> \"" + logFile + "\" 2>&1";
        String winTask = buildWindowsSchtasks(repoRoot, cleanId, safeName, mode, cron, time, intervalMin, days);
        String systemdUnit = buildSystemdUnit(
                repoRoot, cleanId, pipeline, mode, time, intervalMin, days, cliRunScheduleCmd);
        String launchdPlist = buildLaunchdPlist(repoRoot, cleanId, mode, time, intervalMin, days);

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("id", cleanId);
        out.put("name", pipeline.get("name"));
        out.put("cronExpression", cron);
        out.put("scheduleType", mode);
        out.put("cliRunScheduleCmd", cliRunScheduleCmd);
        out.put("cliCommand", cmdPreview);
        out.put("unixCrontabLine", unixCrontab);
        out.put("windowsSchtasksCmd", winTask);
        out.put("headlessDashboardCmd", "shaft-cli dashboard --no-open --port 18765 --repo \"" + repoRoot + "\"");
        out.put("systemdUserUnit", systemdUnit);
        out.put("macLaunchdPlist", launchdPlist);
        return out;
    }

    private static String buildWindowsSchtasks(
            Path repoRoot,
            String cleanId,
            String safeName,
            String mode,
            String cron,
            String time,
            int intervalMin,
            List<String> days) {
        String winSchedArgs;
        if ("weekly".equals(mode)) {
            String winDays = days.isEmpty() ? "SUN" : String.join(",", days);
            winSchedArgs = "/SC WEEKLY /D " + winDays + " /ST " + time;
        } else if ("interval".equals(mode)) {
            winSchedArgs = intervalMin <= 1439
                    ? "/SC MINUTE /MO " + intervalMin
                    : "/SC HOURLY /MO " + Math.max(1, Math.min(23, intervalMin / 60));
        } else {
            winSchedArgs = "/SC DAILY /ST " + time;
        }
        String cmd = "schtasks /Create " + winSchedArgs + " /TN \"SHAFT_" + safeName
                + "\" /TR \"cmd /c cd /d \\\"" + repoRoot
                + "\\\" && shaft-cli dashboard --run-schedule " + cleanId + "\" /F";
        return "cron".equals(mode)
                ? "REM Custom cron (" + cron + ") mapped to daily Windows task\n" + cmd
                : cmd;
    }

    private static String buildSystemdUnit(
            Path repoRoot,
            String cleanId,
            Map<String, Object> pipeline,
            String mode,
            String time,
            int intervalMin,
            List<String> days,
            String cliRunScheduleCmd) {
        String safeDesc = DashboardJson.str(pipeline, "name", cleanId).replaceAll("[\\r\\n]+", " ").trim();
        String timerSpec;
        if ("interval".equals(mode)) {
            timerSpec = "OnUnitActiveSec=" + intervalMin + "m";
        } else if ("weekly".equals(mode)) {
            String d = days.isEmpty()
                    ? "Sun"
                    : String.join(",", days.stream().map(OsScheduleExporter::systemdDay).toList());
            timerSpec = "OnCalendar=" + d + " *-*-* " + time + ":00";
        } else {
            timerSpec = "OnCalendar=*-*-* " + time + ":00";
        }
        String execStart = cliRunScheduleCmd.startsWith("shaft-cli ")
                ? "/usr/bin/env " + cliRunScheduleCmd
                : cliRunScheduleCmd;
        return "# ~/.config/systemd/user/shaft-dashboard-" + cleanId + ".service\n"
                + "[Unit]\nDescription=SHAFT Scheduled Pipeline (" + safeDesc + ")\n\n"
                + "[Service]\nType=oneshot\nWorkingDirectory=" + repoRoot + "\nExecStart=" + execStart + "\n\n"
                + "# ~/.config/systemd/user/shaft-dashboard-" + cleanId + ".timer\n"
                + "[Unit]\nDescription=Timer for SHAFT Pipeline (" + cleanId + ")\n\n"
                + "[Timer]\n" + timerSpec + "\nPersistent=true\n\n"
                + "[Install]\nWantedBy=timers.target";
    }

    private static String buildLaunchdPlist(
            Path repoRoot, String cleanId, String mode, String time, int intervalMin, List<String> days) {
        String[] hm = time.split(":", -1);
        int hr = Integer.parseInt(hm[0]);
        int mn = Integer.parseInt(hm[1]);
        String scheduleXml;
        if ("interval".equals(mode)) {
            scheduleXml = "  <key>StartInterval</key><integer>" + (intervalMin * 60) + "</integer>\n";
        } else if ("weekly".equals(mode)) {
            List<String> effectiveDays = days.isEmpty() ? List.of("SUN") : days;
            StringBuilder arr = new StringBuilder("  <key>StartCalendarInterval</key><array>\n");
            for (String day : effectiveDays) {
                arr.append("    <dict><key>Weekday</key><integer>").append(launchdWeekday(day))
                        .append("</integer><key>Hour</key><integer>").append(hr)
                        .append("</integer><key>Minute</key><integer>").append(mn).append("</integer></dict>\n");
            }
            arr.append("  </array>\n");
            scheduleXml = arr.toString();
        } else {
            scheduleXml = "  <key>StartCalendarInterval</key><dict><key>Hour</key><integer>" + hr
                    + "</integer><key>Minute</key><integer>" + mn + "</integer></dict>\n";
        }
        String childPath = HostEnvSupport.buildEnhancedPath(
                "macos", System.getenv("PATH"), System.getProperty("user.home", ""),
                HostEnvSupport.resolveAndroidSdk("macos"), null);
        return "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
                + "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" "
                + "\"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n"
                + "<plist version=\"1.0\"><dict>\n"
                + "  <key>Label</key><string>io.github.shafthq.dashboard." + escapeXmlAttr(cleanId) + "</string>\n"
                + "  <key>WorkingDirectory</key><string>" + escapeXmlAttr(repoRoot.toString()) + "</string>\n"
                + "  <key>EnvironmentVariables</key><dict>\n"
                + "    <key>PATH</key><string>" + escapeXmlAttr(childPath) + "</string>\n"
                + "  </dict>\n"
                + "  <key>ProgramArguments</key><array>\n"
                + "    <string>shaft-cli</string><string>dashboard</string>"
                + "<string>--run-schedule</string><string>" + escapeXmlAttr(cleanId) + "</string>\n"
                + "  </array>\n"
                + scheduleXml
                + "  <key>StandardOutPath</key><string>"
                + escapeXmlAttr(repoRoot.resolve("target/scheduled-" + cleanId + ".log").toString()) + "</string>\n"
                + "  <key>StandardErrorPath</key><string>"
                + escapeXmlAttr(repoRoot.resolve("target/scheduled-" + cleanId + ".err").toString()) + "</string>\n"
                + "</dict></plist>";
    }

    private static int launchdWeekday(String code) {
        return switch (code) {
            case "MON" -> 1;
            case "TUE" -> 2;
            case "WED" -> 3;
            case "THU" -> 4;
            case "FRI" -> 5;
            case "SAT" -> 6;
            default -> 0;
        };
    }

    private static String systemdDay(String code) {
        return switch (code) {
            case "MON" -> "Mon";
            case "TUE" -> "Tue";
            case "WED" -> "Wed";
            case "THU" -> "Thu";
            case "FRI" -> "Fri";
            case "SAT" -> "Sat";
            default -> "Sun";
        };
    }

    private static String escapeXmlAttr(String v) {
        return v.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;");
    }
}
