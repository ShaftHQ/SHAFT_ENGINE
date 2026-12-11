# Locator design

Use when identifying, ranking, repairing, or generating resilient SHAFT web or mobile locators from current DOM, ARIA, or accessibility-tree evidence.

## Ten practices

1. Inspect the current DOM, ARIA snapshot, or mobile accessibility tree before choosing or repairing a locator; old reports are supporting evidence only. [`SHAFT-GUIDE`, `W3C-ACT`, `APPIUM`]
2. Reuse an existing verified locator owned by the current page/component before adding another expression for the same element. [`SELENIUM-PRACTICES`]
3. For generated web code, first use a unique, stable, author-written ID through `SHAFT.GUI.Locator.hasAnyTagName().hasId(...).build()`. [`SHAFT-GUIDE`]
4. If no eligible ID exists, use the SHAFT locator builder with an ARIA role and accessible text/attributes, adding container, frame, or shadow context until unique. [`SHAFT-GUIDE`, `W3C-WCAG22`]
5. Use native relative `By.xpath(...)` only when neither a stable author ID nor usable role exists; never use absolute XPath or `SHAFT.GUI.Locator.xpath(...)`. [`SHAFT-GUIDE`, `SELENIUM-PRACTICES`]
6. Reject framework-generated IDs, positional selectors, layout classes, volatile text, and coordinates as primary identity. [`SELENIUM-PRACTICES`]
7. Keep Smart Locators only for disposable human exploration; generated or repository code must resolve to a deterministic verified locator. [`SHAFT-GUIDE`]
8. For mobile, prefer accessibility ID and platform accessibility semantics; inspect context before choosing native XML or web DOM evidence. [`APPIUM`, `ANDROID-TESTING`]
9. Prove uniqueness and actionability with `browser_open_intent`, `browser_get_page_dom`, `browser_aria_snapshot`, or `mobile_get_accessibility_tree`, then perform the intended action. [`SHAFT-MCP`, `W3C-ACT`]
10. Run `test_code_guardrails_check` and the nearest affected test; a locator is accepted only when current behavior and the resulting source both pass. [`SHAFT-MCP`, `ISTQB-CTFL`]

## Valid examples

- Build `SHAFT.GUI.Locator.hasAnyTagName().hasId("checkout-submit").build()` after proving the author-written ID is unique (or inspect live candidates via `shaft-cli capture pick-locator` / `shaft-cli capture candidates` during an active recording).
- Build `SHAFT.GUI.Locator.hasRole(Role.BUTTON).hasText("Create Account").build()` after checking the ARIA tree and action.
- Use an Appium accessibility ID for a native `Sign in` control after confirming `NATIVE_APP` context.
- Repair a stale positional XPath by inspecting the live DOM and moving the verified locator into its existing page component.

## Boundary

- This skill identifies and verifies elements; route page ownership to `shaft-page-objects`, action composition to `shaft-web-actions` or `shaft-mobile-actions`, and code insertion to `shaft-change-verification`.
- Mobile identity still follows the three locator tiers; coordinates are not a tier.

## Execution class

- A missing requested accessibility id is not a skip while the accessibility tree shows the control. Content description counts as the control being on screen. Skip only after the tree has neither the id nor the content description.
- XPath `!=` on an unset attribute drops the node. `not(@content-desc='marker' or @name='marker')` keeps it. Use `not(...)` when the platform may omit `name` or `content-desc`.
- On Android Jetpack Compose with `testTagsAsResourceId = true`, bare tags live in XML `@resource-id` without `<package>:id/` (`@content-desc` is unset and `WebElement.getAttribute("resource-id")` returns `null`); locate with `AppiumBy.androidUIAutomator("new UiSelector().resourceId(\"...\")")` or narrow `//*[@resource-id='...']`, not `By.id(...)` (#8278). When `testTag` sits on an outer container wrapper around a single input, SHAFT `type()` resolves a unique descendant `EditText` automatically, or target `/descendant-or-self::android.widget.EditText` explicitly when a container holds multiple inputs (#8297).
- Never wrap `preceding-sibling::*[1]` inside a parenthesized `(... | ...)[1]` union on Android UiAutomator2 (document-order `[1]` inverts to Row 1), and guard forward `following-sibling::*[1]` title predicates with `not(starts-with(@resource-id, ...))` plus scrolling above floating bottom overlays so occluded pruned siblings cannot match the previous row's value node (#8284).
- Avoid 4+ predicate cross-platform `By.xpath` unions (`@content-desc or @resource-id or contains(@resource-id, ':id/') or @name`) on deep Android Compose trees (10-55s per `POST /element(s)`); split Android and iOS branches via `SHAFT.GUI.Locator.mobilePlatform(androidBy, iosBy)` (#8283).
