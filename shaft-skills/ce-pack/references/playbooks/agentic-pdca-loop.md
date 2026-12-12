# PDCA

Personas are phases, not agent identities. They run sequentially in the main
session. PDCA does not select an execution mode. Select one through
execution workflows (`.chaos-engine/references/execution-workflows.md`), then keep
these phases sequential inside it.

- Kevin phase plans spec, value, acceptance, risks, and any useful Mermaid or wireframe.
- Bob phase makes the smallest cross-platform change through observed TDD, or
  shepherds a bounded default-capability owner that does when orchestrating.
- Bruce reviews the actual diff and evidence for defects, ambiguity, and
  confidence, then assigns any required patch to an implementation owner.

Do not merge phases. Run Kevin -> Bob -> Bruce. Bruce covers
quality/simplicity, then intuitiveness/acceptability, inside Check.
Stop when Check accepts. Do not add a pass to fill a quota.

## Execution

Switch persona by switching main-thread phase, never by creating persona
agents, workflows, or orchestrators. Bob takes at most three implementation
rounds. Bruce judges the actual diff plus real checks, never a self-report;
hunt stubs and weakened assertions. Gaps are closed by whoever the mode says
implements. Record which phase produced each commit.

Use the canonical TDD/PDCA phase boundary (`.chaos-engine/references/tdd.md#workflow`).
The harness close is the delivery cycle ([`references/delivery-cycle.md`](https://github.com/ShaftHQ/chaosengine-harness/blob/main/harness/references/delivery-cycle.md) in the harness):
at most 3 PDCA iterations, then risk-tiered independent adversarial review (1 focused
review on scoped low-risk changes, 2 independent reviews on high-risk cross-cutting changes). Bruce's
in-session check is Check. It is not one of those two reviews, and the author
is neither reviewer. Stop when Check accepts. The cap is not a quota.
