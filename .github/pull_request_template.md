## 📋 Description

> Summarize your change in one or two sentences. What does this PR do and why is it needed?

<!-- Replace this with your description -->


## Plan

> Required only for agentic PRs (body marker `<!-- chaos-engine:agentic -->` or the `agentic` label);
> optional for humans. Link the spec or list the plan steps, then one receipt line per retrieve:
> `retrieve: mempalace used`, or `retrieve: graphify skipped(<reason>)`.

retrieve:


> Agentic Done/handoff: run `python3 .chaos-engine/tool.py pre-done <status.md>` (pre-done self-review) when the PR tracks items with a status table.

## Riskiest assumption

> Required. Name the assumption and one targeted test in backticks, or write N/A.


## 🔗 Related Issue(s)

> Link any related issues (use `Closes #<number>` to auto-close on merge, or `Related to #<number>` for partial fixes).

- Closes #


## 🗂️ Type of Change

> Check all that apply.

> Apply exactly one release-note classification label to every human-authored
> PR: `breaking-change`, `enhancement`, `bug`, or `skip-release-notes`.
> `regression`, `performance`, and `deprecation` are supplemental: they pick a
> release-notes section and do not replace the required classification. The PR
> title becomes the release-notes line, so write it for SHAFT users.

- [ ] 🐛 Bug fix (non-breaking change that fixes an issue)
- [ ] 🚀 New feature (non-breaking change that adds functionality)
- [ ] 💥 Breaking change (fix or feature that would cause existing tests to fail)
- [ ] ⚡ Performance improvement
- [ ] 🔒 Security fix
- [ ] 📖 Documentation update
- [ ] ✅ Test coverage improvement
- [ ] 🔧 CI/CD or infrastructure change
- [ ] 📦 Dependency update
- [ ] 🔨 Refactor / code cleanup


## ✅ Pre-Submission Checklist

> Check the items that apply to this change and explain any unavailable
> environment-dependent validation.

- [ ] I have read the [Contributing Guide](../CONTRIBUTING.md) and this PR follows its guidelines.
- [ ] Documentation/agent-only changes pass their deterministic validators and `git diff --check`.
- [ ] Behavior changes have focused automated coverage.
- [ ] Affected tests pass: `mvn -pl shaft-engine -am test -Dtest=<AffectedTestClass> -DheadlessExecution=true -Dallure.automaticallyOpen=false`.
- [ ] Code/build changes compile once with `mvn clean install -DskipTests -Dgpg.skip`.
- [ ] New `public` methods and classes have JavaDoc comments with `@param` / `@return` / `@throws` tags.
- [ ] I have not introduced any hardcoded credentials, secrets, or sensitive data.
- [ ] I have not broken backward compatibility (or documented the breaking change above).
- [ ] UI/reporting changes include real screenshots in the Evidence section or a PR comment.


## 🧪 How to Test

> Describe the steps a reviewer can follow to verify this change works as expected.

1. 
2. 
3. 

## Evidence

> Provide the smallest evidence that proves the change: validator output, test
> results, logs, or a concise before/after. UI/reporting changes must include
> real screenshots: before/after for revamps, after-only for new UI.

<!-- Paste results or attach relevant visual evidence. -->

## Documentation Site

> Link the matching `ShaftHQ/shafthq.github.io` pull request, or explain
> concretely why this change does not require public documentation.

- Documentation PR:
- Documentation not required because:


## 📝 Additional Notes

> Anything else reviewers should know? Tricky logic, known limitations, follow-up work?

<!-- Replace this comment with any additional notes -->
