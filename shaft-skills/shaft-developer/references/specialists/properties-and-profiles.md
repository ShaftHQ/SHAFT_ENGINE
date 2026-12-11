# Properties and profiles

Use when browsing valid SHAFT `@Key` configuration properties, validating `.properties` files and target matrices, inspecting effective precedence, switching environment profiles, or setting up gitignored secret storage.

## Workflow (`shaft-cli properties`)

Run these zero-daemon stateless subcommands (`<300 ms`):

1. `shaft-cli properties list [--category <name>] [--query <text>] [--json]` — searches bundled `@Key` definitions (`470+` keys), types, defaults, and documented options.
2. `shaft-cli properties validate [--profile <env>] [--platform web|android|ios] [--execution local|browserstack|lambdatest] [--json]` — checks unknown/misspelled keys with closest-match suggestions, invalid boolean/numeric/enum values, `Platform x Execution x Device x App` matrix errors, and plaintext secrets outside gitignored files.
3. `shaft-cli properties effective [--profile <env>] [--json]` — shows resolved precedence (`JVM -D` > `profile` > `src/{main,test}/resources/properties/*` > `custom.properties` > `@DefaultValue`) with secret values masked as `***REDACTED***`.
4. `shaft-cli properties profiles [--json]` — lists environment profile folders under `src/{main,test}/resources/properties/*` and their overrides.
5. `shaft-cli properties init-secrets` — ensures `src/main/resources/secrets.properties.example`, gitignored `src/main/resources/secrets.properties`, and `.gitignore` secret entries exist before setting cloud or API tokens.

## Examples

- Validate `staging` profile properties against the Web local matrix before running tests (`shaft-cli properties validate --profile staging --platform web --execution local --json`).
- Inspect effective property precedence with secrets redacted (`shaft-cli properties effective --profile staging --json`) and scaffold gitignored secrets storage (`shaft-cli properties init-secrets`).

## Boundary

- Never commit plaintext credentials (`password`, `token`, `accessKey`, `secret`) into tracked `.properties` or `browserstack.yml` files; always keep them in gitignored `secrets.properties` or environment variables.
- Prefer CLI `shaft-cli properties` over raw file grepping or Spring Boot MCP round-trips.
