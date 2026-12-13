package com.shaft.doctor.repair;

import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RepairGuardCharacterizationTest {
    private final RepairGuard guard = new RepairGuard();

    @Test
    void allowsRepositoryWrapperAndAppendsHeadlessAndOfflineFlagsWhenMissing() {
        List<String> sanitized = guard.validationCommand(
                new DoctorRepairRequest.ValidationCommand(List.of("./mvnw", "-pl", "shaft-doctor", "test")),
                false);
        assertEquals(
                List.of("./mvnw", "-pl", "shaft-doctor", "test", "-DheadlessExecution=true", "--offline"),
                sanitized);
    }

    @Test
    void preservesNetworkAndExistingHeadlessWhenApproved() {
        List<String> sanitized = guard.validationCommand(
                new DoctorRepairRequest.ValidationCommand(List.of("mvn", "verify", "-DheadlessExecution=true")),
                true);
        assertEquals(List.of("mvn", "verify", "-DheadlessExecution=true"), sanitized);
    }

    @Test
    void compileGoalOmitsHeadlessWhileTestCompileInjectsHeadlessAndBothAddOfflineWhenDisapproved() {
        List<String> compileOnly = guard.validationCommand(
                new DoctorRepairRequest.ValidationCommand(List.of("mvn", "compile")),
                false);
        assertFalse(compileOnly.contains("-DheadlessExecution=true"));
        assertTrue(compileOnly.contains("--offline"));

        List<String> testCompile = guard.validationCommand(
                new DoctorRepairRequest.ValidationCommand(List.of("mvn", "test-compile")),
                false);
        assertTrue(testCompile.contains("-DheadlessExecution=true"));
        assertTrue(testCompile.contains("--offline"));
    }

    @Test
    void rejectsNonAllowlistedExecutablesWrappersFlagsAndDestructiveGoals() {
        List<List<String>> invalidCommands = List.of(
                List.of("bash", "test"),
                List.of("/usr/bin/mvn", "test"),
                List.of("mvn", "-f", "other/pom.xml", "test"),
                List.of("mvn", "-s", "settings.xml", "test"),
                List.of("mvn", "-gs", "global.xml", "test"),
                List.of("mvn", "-t", "toolchains.xml", "test"),
                List.of("mvn", "-Dmaven.ext.class.path=/tmp/x.jar", "test"),
                List.of("mvn", "-Dmaven.multiModuleProjectDirectory=/tmp", "test"),
                List.of("mvn", "-Prelease", "test"),
                List.of("mvn", "-DheadlessExecution=false", "test"),
                List.of("mvn", "deploy"),
                List.of("mvn", "release:prepare"),
                List.of("mvn", "scm:checkin"),
                List.of("mvn", "versions:set"),
                List.of("mvn", "clean"),
                List.of("mvn", "-pl", "../outside", "test"),
                List.of("mvn", "-Dtest=Foo;rm", "test"),
                List.of("mvn", "-B")
        );
        for (List<String> args : invalidCommands) {
            assertThrows(IllegalArgumentException.class,
                    () -> guard.validationCommand(new DoctorRepairRequest.ValidationCommand(args), false),
                    () -> "Expected rejection for: " + args);
        }
    }
}
