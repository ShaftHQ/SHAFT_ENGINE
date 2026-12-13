package com.shaft.mcp;

import com.tngtech.archunit.core.domain.JavaClasses;
import com.tngtech.archunit.core.importer.ClassFileImporter;
import com.tngtech.archunit.core.importer.ImportOption;
import org.junit.jupiter.api.Test;

import static com.tngtech.archunit.lang.syntax.ArchRuleDefinition.noClasses;
import static org.junit.jupiter.api.Assertions.assertFalse;

/**
 * #8360: enforces the boundary between {@code shaft-mcp} production code and
 * internal {@code com.shaft.*.internal..} packages.
 */
class McpArchitectureBoundaryTest {

    @Test
    void mcpProductionClassesDoNotDependOnInternalPackages() {
        JavaClasses classes = new ClassFileImporter()
                .withImportOption(ImportOption.Predefined.DO_NOT_INCLUDE_TESTS)
                .withImportOption(ImportOption.Predefined.DO_NOT_INCLUDE_JARS)
                .importPackages("com.shaft.mcp");

        // assert-justified: non-empty import ensures the ArchUnit boundary rule cannot pass vacuously
        assertFalse(classes.isEmpty(), "Expected com.shaft.mcp production classes to be imported");

        noClasses().that().resideInAPackage("com.shaft.mcp..")
                .should().dependOnClassesThat().resideInAPackage("com.shaft..internal..")
                .as("shaft-mcp must only consume public SHAFT APIs and facades, never com.shaft.*.internal..")
                .check(classes);
    }
}
