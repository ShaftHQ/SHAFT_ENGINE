package com.shaft.doctor.repair;

import com.shaft.doctor.retro.DurableStatePaths;
import tools.jackson.databind.DeserializationFeature;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.nio.file.Path;

final class RepairProposalStore {
    private final ObjectMapper mapper = JsonMapper.builder()
            .enable(SerializationFeature.INDENT_OUTPUT, SerializationFeature.ORDER_MAP_ENTRIES_BY_KEYS)
            .disable(DeserializationFeature.FAIL_ON_UNKNOWN_PROPERTIES)
            .build();

    RepairProposal read(Path path) {
        try {
            return mapper.readValue(path.toFile(), RepairProposal.class);
        } catch (RuntimeException exception) {
            throw new IllegalArgumentException("Doctor repair proposal could not be read.", exception);
        }
    }

    void write(Path path, RepairProposal proposal) {
        Path absolute = path.toAbsolutePath().normalize();
        Path lockDir = DurableStatePaths.resolveLocksDirForStore(absolute);
        String lockName = "doctor-repair-" + absolute.getFileName();
        DurableStatePaths.withFileLock(lockDir, lockName, () -> {
            try {
                String payload = mapper.writerWithDefaultPrettyPrinter().writeValueAsString(proposal) + "\n";
                DurableStatePaths.atomicWriteString(absolute, payload);
                return null;
            } catch (IOException exception) {
                throw new IllegalStateException("Doctor repair proposal could not be persisted.", exception);
            }
        });
    }
}
