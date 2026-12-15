# Page objects

Use when creating or refactoring reusable SHAFT page objects, component objects, locators, and user-intent methods without duplicating owners.

## Ten practices

1. Search for the existing page or component owner before creating one; extend the narrowest reusable owner. [`SELENIUM-PRACTICES`]
2. Model user-visible services and components, not every page element or test step. [`SELENIUM-PRACTICES`, `SHAFT-GUIDE`]
3. Keep locators private and stable, using the SHAFT locator builder or verified platform locator evidence. [`SHAFT-GUIDE`]
4. Inject or receive the project-standard SHAFT driver; do not create hidden sessions inside page methods. [`SELENIUM-PRACTICES`, `SHAFT-GUIDE`]
5. Name methods by intent such as `signInAs` or `addProductToCart`, and keep low-level mechanics behind that contract. [`SELENIUM-PRACTICES`]
6. Return a new page/component or `this` only when navigation or meaningful fluent composition requires it; avoid decorative chaining. [`SELENIUM-PRACTICES`]
7. Keep business assertions in tests; page objects may verify only load/readiness invariants needed to make their service reliable. [`SELENIUM-PRACTICES`, `ISTQB-CTFL`]
8. Separate reusable components when they have independent behavior and multiple consumers; prefer composition over page-object inheritance. [`SELENIUM-PRACTICES`]
9. Keep test data and environment configuration outside page objects, passing only values the user action needs. [`ISTQB-CTFL`]
10. Verify every refactor with current callers, a focused compile/test, and guardrail review; preserve public methods unless migration is explicit. [`ISTQB-CTFL`, `SHAFT-MCP`]

## Static ratchets & dead-page hygiene

- Centralize shared selectors in a dedicated locator helper (`Locators.a11y`, `Locators.byText`) and enforce a monotonic `XPATH_BASELINE` count across `src/main/java/pages` inside an offline `@Test(groups = "guard")` class so raw `By.xpath(` calls cannot silently proliferate.
- Verify every Page Object class has a concrete reference from tests or navigation graphs in that offline guard so unused/dead pages fail fast before CI.

## Valid examples

- Add `signInAs(user, password)` to an existing `LoginPage` that owns the verified email, password, and submit locators.
- Extract a reused product-card component that exposes `addToCart()` and `name()` across listing and search pages.
- Split an oversized checkout page into shipping, payment, and order-summary components while keeping the test's business assertion outside them, or bootstrap standalone `*Page.java` + thin `@Test` wiring from a recording via `shaft-cli codegen --session <path> --emit-page-object --pages-package <pkg>`.

## Boundary

- Keep a one-off interaction in the test until reuse or complexity earns an object; route locator ranking to `shaft-locator-design` and executable test assembly to `shaft-automated-test-authoring`.
