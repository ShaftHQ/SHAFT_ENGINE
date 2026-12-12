package com.shaft.mcp;

import io.modelcontextprotocol.server.McpServerFeatures;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.context.ApplicationContext;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Design doc amendment A6, "runtime index skew" drift gate: rebuilds the mechanical half of the
 * tool-index (names/services/descriptions/param schemas) straight from the live Spring-registered
 * {@code ToolCallback}/{@code @McpTool} beans via {@link ToolIndexDumper} and asserts it matches
 * {@code scripts/mcp/data/tool-index-mechanical.json}.
 *
 * <p>To regenerate after an intentional tool change, run:
 * {@code mvn -pl shaft-mcp test -Dtest=ToolIndexMechanicalDumpTest -Dshaft.toolIndex.write=true}
 * and then {@code python3 scripts/mcp/generate_tool_index.py}.
 */
@SpringBootTest(properties = {"spring.ai.mcp.server.enabled=false", "shaft.mcp.toolsets=all"})
class ToolIndexMechanicalDumpTest {

    @Autowired
    private ApplicationContext context;
    @Autowired
    private EngineService engineService;
    @Autowired
    private BrowserService browserService;
    @Autowired
    private ElementService elementService;
    @Autowired
    private MobileService mobileService;
    @Autowired
    private CaptureService captureService;
    @Autowired
    private DoctorService doctorService;
    @Autowired
    private TraceService traceService;
    @Autowired
    private HealerService healerService;
    @Autowired
    private GuideService guideService;
    @Autowired
    private ShaftProjectService shaftProjectService;
    @Autowired
    private TestAutomationService testAutomationService;
    @Autowired
    private CodingPartnerService codingPartnerService;
    @Autowired
    private AutobotService autobotService;
    @Autowired
    private PlannerService plannerService;
    @Autowired
    private InfrastructureMcpService infrastructureMcpService;
    @Autowired
    private DesignService designService;
    @Autowired
    private ApiMcpService apiMcpService;
    @Autowired
    private DatabaseMcpService databaseMcpService;
    @Autowired
    private DesktopMcpService desktopMcpService;
    @Autowired
    private TerminalFileMcpService terminalFileMcpService;
    @Autowired
    private PropertiesMcpService propertiesMcpService;
    @Autowired
    private VisualMcpService visualMcpService;
    @Autowired
    private GatewayMcpService gatewayMcpService;

    @Test
    void liveToolSchemasMatchCheckedInMechanicalIndex() throws IOException {
        List<ToolIndexEntry> liveEntries = ToolIndexDumper.dump(
                List.of(engineService, browserService, elementService, mobileService, captureService,
                        doctorService, traceService, healerService, guideService, shaftProjectService,
                        testAutomationService, codingPartnerService, autobotService, plannerService,
                        infrastructureMcpService, designService,
                        apiMcpService, databaseMcpService, desktopMcpService, terminalFileMcpService,
                        propertiesMcpService, visualMcpService, gatewayMcpService),
                annotationScannedToolSpecs());

        ObjectMapper mapper = new ObjectMapper();
        ObjectNode liveDocument = mapper.createObjectNode();
        liveDocument.put("schemaVersion", "1.0");
        liveDocument.putPOJO("tools", liveEntries);
        String liveJson = mapper.writerWithDefaultPrettyPrinter().writeValueAsString(liveDocument) + "\n";

        Path mechanicalPath = resolveMechanicalIndexPath();
        if (Boolean.getBoolean("shaft.toolIndex.write")) {
            Files.createDirectories(mechanicalPath.getParent());
            Files.writeString(mechanicalPath, liveJson, StandardCharsets.UTF_8);
            return;
        }

        String checkedInJson = readCheckedInMechanicalIndex(mechanicalPath);
        assertEquals(normalize(checkedInJson), normalize(liveJson),
                "scripts/mcp/data/tool-index-mechanical.json is out of date with the live "
                        + "Spring-registered tool schemas. Regenerate with: "
                        + "mvn -pl shaft-mcp test -Dtest=ToolIndexMechanicalDumpTest "
                        + "-Dshaft.toolIndex.write=true -- then re-run "
                        + "'python3 scripts/mcp/generate_tool_index.py' to refresh the merged index.");
    }

    private static Path resolveMechanicalIndexPath() {
        Path fromModule = Path.of("..", "scripts", "mcp", "data", "tool-index-mechanical.json");
        if (Files.isRegularFile(fromModule) || Files.isDirectory(fromModule.getParent())) {
            return fromModule.normalize();
        }
        return Path.of("scripts", "mcp", "data", "tool-index-mechanical.json");
    }

    private static String readCheckedInMechanicalIndex(Path mechanicalPath) throws IOException {
        assertTrue(Files.isRegularFile(mechanicalPath),
                "scripts/mcp/data/tool-index-mechanical.json is missing at " + mechanicalPath
                        + "; generate it with -Dshaft.toolIndex.write=true (see this test's Javadoc)");
        return Files.readString(mechanicalPath, StandardCharsets.UTF_8);
    }

    /** CRLF-insensitive: Windows checkouts materialize the committed file with CRLF line endings. */
    private static String normalize(String json) {
        return json.replace("\r\n", "\n");
    }

    @SuppressWarnings("unchecked")
    private List<McpServerFeatures.SyncToolSpecification> annotationScannedToolSpecs() {
        return (List<McpServerFeatures.SyncToolSpecification>) context.getBean("toolSpecs", List.class);
    }
}
