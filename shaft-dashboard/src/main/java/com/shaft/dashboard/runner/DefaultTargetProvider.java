package com.shaft.dashboard.runner;

import com.shaft.dashboard.cloud.CloudProvider;
import com.shaft.dashboard.cloud.CloudTargetResolver;
import com.shaft.dashboard.secrets.SecretsStore;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Default {@link TargetProvider} delegating cloud targets to {@link CloudTargetResolver}.
 */
final class DefaultTargetProvider implements TargetProvider {

    private final CloudTargetResolver resolver;
    private final SecretsStore secrets;

    DefaultTargetProvider(CloudTargetResolver resolver, SecretsStore secrets) {
        this.resolver = resolver;
        this.secrets = secrets;
    }

    @Override
    public Map<String, Object> resolveTarget(Path repoRoot, String platform, String target) {
        return resolver.resolveTarget(platform, target);
    }

    @Override
    public List<String> targetSystemProperties(
            Path repoRoot, String platform, String target, Map<String, Object> params) {
        CloudProvider provider = resolver.getProvider(target);
        if (provider == null) {
            return List.of();
        }
        return provider.buildExecutionProperties(platform, params, secrets);
    }
}
