package com.shaft.tools.io.internal;

import com.shaft.tools.io.ReportManager;
import org.apache.logging.log4j.Level;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;

/**
 * Package-private helper for normalizing Allure JSON result/container metadata and inspecting
 * attachment references prior to report generation.
 */
final class AllureManagerJsonHelper {
    private static final ObjectMapper JSON_MAPPER = new ObjectMapper();

    private AllureManagerJsonHelper() {
    }

    static List<String> findMissingAttachments(Path resultsDirectory) {
        File[] resultFiles = listResultFiles(resultsDirectory);
        if (resultFiles == null) {
            return List.of();
        }
        Set<String> missing = new TreeSet<>();
        for (File resultFile : resultFiles) {
            collectMissingFromFile(resultsDirectory, resultFile, missing);
        }
        return List.copyOf(missing);
    }

    private static void collectMissingFromFile(Path resultsDirectory, File resultFile, Set<String> missing) {
        try {
            JsonNode root = JSON_MAPPER.readTree(resultFile);
            for (JsonNode attachments : root.findValues("attachments")) {
                collectMissingFromArray(resultsDirectory, attachments, missing);
            }
        } catch (RuntimeException e) {
            ReportManager.logDiscrete("Could not read Allure result " + resultFile.getName() + ": " + e.getMessage(),
                    Level.WARN);
        }
    }

    private static void collectMissingFromArray(Path resultsDirectory, JsonNode attachments, Set<String> missing) {
        for (JsonNode attachment : attachments) {
            String source = attachment.path("source").asString("");
            if (!source.isBlank() && !Files.isRegularFile(resultsDirectory.resolve(source))) {
                missing.add(source);
            }
        }
    }

    static List<String> findInvalidAttachmentTypes(Path resultsDirectory) {
        File[] resultFiles = listResultFiles(resultsDirectory);
        if (resultFiles == null) {
            return List.of();
        }
        Set<String> invalid = new TreeSet<>();
        for (File resultFile : resultFiles) {
            collectInvalidTypesFromFile(resultFile, invalid);
        }
        return List.copyOf(invalid);
    }

    private static void collectInvalidTypesFromFile(File resultFile, Set<String> invalid) {
        try {
            for (JsonNode attachments : JSON_MAPPER.readTree(resultFile).findValues("attachments")) {
                collectInvalidTypesFromArray(resultFile.getName(), attachments, invalid);
            }
        } catch (RuntimeException e) {
            ReportManager.logDiscrete("Could not read Allure result " + resultFile.getName() + ": " + e.getMessage(),
                    Level.WARN);
        }
    }

    private static void collectInvalidTypesFromArray(String fileName, JsonNode attachments, Set<String> invalid) {
        for (JsonNode attachment : attachments) {
            JsonNode type = attachment.path("type");
            if (type.isString() && !AttachmentTypeGuard.isMimeType(type.asString())) {
                invalid.add(fileName + ": '" + attachment.path("name").asString("?")
                        + "' -> type '" + AttachmentTypeGuard.abbreviate(type.asString()) + "'");
            }
        }
    }

    private static File[] listResultFiles(Path resultsDirectory) {
        return resultsDirectory.toFile().listFiles((directory, name) ->
                name.endsWith("-result.json") || name.endsWith("-container.json"));
    }

    static void patchMissingStatusDetailsInResults(String resultsPath) {
        File dir = new File(resultsPath);
        if (!dir.isDirectory()) {
            return;
        }
        File[] resultFiles = dir.listFiles((d, name) ->
                name.endsWith("-result.json") || name.endsWith("-container.json"));
        if (resultFiles == null) {
            return;
        }
        for (File file : resultFiles) {
            patchSingleResultFile(file);
        }
    }

    private static void patchSingleResultFile(File file) {
        try {
            String original = Files.readString(file.toPath(), StandardCharsets.UTF_8);
            String patched = patchStatusDetailsInJson(original);
            if (!patched.equals(original)) {
                Files.writeString(file.toPath(), patched, StandardCharsets.UTF_8);
            }
        } catch (IOException e) {
            ReportManager.logDiscrete("Could not patch Allure result metadata in " + file.getName() + ": " + e.getMessage());
        }
    }

    static String patchStatusDetailsInJson(String json) {
        try {
            JsonNode parsed = JSON_MAPPER.readTree(json);
            if (!(parsed instanceof ObjectNode root)) {
                return json;
            }
            boolean changed = ensureStatusDetailsMessage(root);
            changed |= normalizePackageAndClassLabels(root);
            if (root.get("steps") instanceof ArrayNode steps) {
                changed |= ensureStatusDetailsInSteps(steps);
            }
            changed |= patchFixtures(root, "befores");
            changed |= patchFixtures(root, "afters");
            return changed ? JSON_MAPPER.writeValueAsString(root) : json;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not normalize Allure JSON metadata: " + e.getMessage());
            return json;
        }
    }

    private static boolean patchFixtures(ObjectNode root, String fixtureKey) {
        if (!(root.get(fixtureKey) instanceof ArrayNode fixtureArray)) {
            return false;
        }
        boolean changed = pruneEmptyFixtures(fixtureArray);
        for (JsonNode fixtureNode : fixtureArray) {
            if (fixtureNode instanceof ObjectNode fixtureObject) {
                changed |= patchSingleFixture(fixtureObject);
            }
        }
        return changed;
    }

    private static boolean patchSingleFixture(ObjectNode fixtureObject) {
        boolean changed = ensureStatusDetailsMessage(fixtureObject);
        if (fixtureObject.get("steps") instanceof ArrayNode fixtureSteps) {
            changed |= ensureStatusDetailsInSteps(fixtureSteps);
        }
        return changed;
    }

    private static boolean normalizePackageAndClassLabels(ObjectNode root) {
        if (!(root.get("labels") instanceof ArrayNode labels)) {
            return false;
        }
        String testClass = labelValue(labels, "testClass");
        if (testClass.isBlank()) {
            testClass = classNameFromFullName(root.path("fullName").asText(""));
        }
        if (testClass.isBlank()) {
            return false;
        }
        boolean changed = ensureLabelPresent(labels, "testClass", testClass);
        String packageName = packageNameFromClassName(testClass);
        if (packageName.isBlank()) {
            return changed;
        }
        boolean updatedPackage = ensureNormalizedPackageLabel(
                labels, packageName, testClass, root.path("fullName").asText(""));
        return changed || updatedPackage;
    }

    private static boolean ensureLabelPresent(ArrayNode labels, String name, String value) {
        if (findLabel(labels, name) != null) {
            return false;
        }
        addLabel(labels, name, value);
        return true;
    }

    private static boolean ensureNormalizedPackageLabel(ArrayNode labels, String packageName, String testClass, String fullName) {
        ObjectNode packageLabel = findLabel(labels, "package");
        if (packageLabel == null) {
            addLabel(labels, "package", packageName);
            return true;
        }
        String currentPackage = packageLabel.path("value").asText("");
        if (currentPackage.isBlank() || currentPackage.equals(testClass) || currentPackage.equals(fullName)) {
            packageLabel.put("value", packageName);
            return true;
        }
        return false;
    }

    private static ObjectNode findLabel(ArrayNode labels, String name) {
        for (JsonNode label : labels) {
            if (label instanceof ObjectNode labelObject && name.equals(labelObject.path("name").asText())) {
                return labelObject;
            }
        }
        return null;
    }

    private static String labelValue(ArrayNode labels, String name) {
        ObjectNode label = findLabel(labels, name);
        return label == null ? "" : label.path("value").asText("");
    }

    private static void addLabel(ArrayNode labels, String name, String value) {
        ObjectNode label = labels.addObject();
        label.put("name", name);
        label.put("value", value);
    }

    private static String classNameFromFullName(String fullName) {
        int methodSeparator = fullName.lastIndexOf('.');
        return methodSeparator > 0 ? fullName.substring(0, methodSeparator) : "";
    }

    private static String packageNameFromClassName(String className) {
        int classSeparator = className.lastIndexOf('.');
        return classSeparator > 0 ? className.substring(0, classSeparator) : "";
    }

    private static boolean ensureStatusDetailsInSteps(ArrayNode steps) {
        boolean changed = false;
        for (JsonNode stepNode : steps) {
            if (!(stepNode instanceof ObjectNode stepObject)) {
                continue;
            }
            changed |= ensureStatusDetailsMessage(stepObject);
            if (stepObject.get("steps") instanceof ArrayNode nestedSteps) {
                changed |= ensureStatusDetailsInSteps(nestedSteps);
            }
        }
        return changed;
    }

    private static boolean pruneEmptyFixtures(ArrayNode fixtures) {
        boolean changed = false;
        for (int i = fixtures.size() - 1; i >= 0; i--) {
            if (fixtures.get(i) instanceof ObjectNode fixtureObject && isFixtureEmpty(fixtureObject)) {
                fixtures.remove(i);
                changed = true;
            }
        }
        return changed;
    }

    private static boolean isFixtureEmpty(ObjectNode fixtureObject) {
        int stepsCount = (fixtureObject.get("steps") instanceof ArrayNode s) ? s.size() : 0;
        int attachmentsCount = (fixtureObject.get("attachments") instanceof ArrayNode a) ? a.size() : 0;
        int parametersCount = (fixtureObject.get("parameters") instanceof ArrayNode p) ? p.size() : 0;
        return stepsCount == 0 && attachmentsCount == 0 && parametersCount == 0;
    }

    private static boolean ensureStatusDetailsMessage(ObjectNode node) {
        JsonNode statusDetailsNode = node.get("statusDetails");
        ObjectNode statusDetailsObject;
        boolean changed = false;
        if (statusDetailsNode instanceof ObjectNode existingObject) {
            statusDetailsObject = existingObject;
        } else {
            statusDetailsObject = node.putObject("statusDetails");
            changed = true;
        }
        JsonNode messageNode = statusDetailsObject.get("message");
        if (messageNode == null || messageNode.isNull()) {
            statusDetailsObject.put("message", "");
            changed = true;
        }
        return changed;
    }
}
