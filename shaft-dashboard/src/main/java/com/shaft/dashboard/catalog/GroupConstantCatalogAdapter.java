package com.shaft.dashboard.catalog;

import com.shaft.dashboard.config.ShaftDashboardConfig;
import com.shaft.dashboard.internal.DashboardJson;

import java.nio.file.Path;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Discovers TestNG group / JUnit tag constants declared in {@code *Groups*.java},
 * {@code *Tags*.java}, or {@code *Constants*.java} under {@code src/test/java/} for
 * multi-select group execution.
 */
final class GroupConstantCatalogAdapter implements TestCatalogAdapter {

    private static final Pattern STRING_CONST = Pattern.compile(
            "(?:public\\s+)?(?:static\\s+)?(?:final\\s+)?String\\s+[A-Z0-9_]+\\s*=\\s*\"([A-Za-z0-9_@.-]+)\"\\s*;");

    @Override
    public String id() {
        return "group-constants";
    }

    @Override
    public CatalogContribution discover(Path repoRoot, ShaftDashboardConfig config) {
        Set<String> groups = new LinkedHashSet<>();
        Path javaRoot = repoRoot.resolve("src/test/java");
        List<Path> files = CatalogScanSupport.findFiles(javaRoot, 12, p -> {
            String name = DashboardJson.fileNameOf(p);
            return name.endsWith(".java")
                    && (name.contains("Group") || name.contains("Tag") || name.contains("Constant"));
        });
        for (Path f : files) {
            String src = CatalogScanSupport.readQuiet(f);
            Matcher m = STRING_CONST.matcher(src);
            while (m.find()) {
                groups.add(m.group(1));
            }
        }
        return new CatalogContribution(List.of(), List.of(), List.of(), groups);
    }
}
