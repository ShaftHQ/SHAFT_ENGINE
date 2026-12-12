# Mobile actions

Use when implementing SHAFT native or mobile-web sessions, context switches, taps, gestures, rotation, keyboard, or app lifecycle behavior.

Emulator cold-boot, memory pressure, and the one-device Appium rule: [mobile session policy](../mobile-session-policy.md).

## Ten practices

1. Declare platform, OS version, device/emulator, app/build, orientation, locale, permissions, and native/mobile-web scope before implementation. [`APPIUM`, `ANDROID-TESTING`]
2. Follow the project's SHAFT mobile driver setup; for MCP, initialize `mobile_native` or `mobile_web` with `driver_initialize` before mobile actions or recording. [`SHAFT-GUIDE`, `SHAFT-MCP`]
3. Inspect available contexts with `mobile_get_contexts` and switch explicitly with `mobile_switch_context`; do not apply native locators to a webview or vice versa. [`APPIUM`]
4. Tap with `driver.touch().tap(locator)`. Coordinate taps are forbidden. File silent no-ops upstream. Prefer accessibility IDs and the SHAFT locator builder. [`APPIUM`, `W3C-WCAG22`]
5. Use the smallest gesture matching intent through `driver.touch()` or exact MCP tools; bound swipes by element, container, direction, or text where possible. [`SHAFT-GUIDE`, `APPIUM`]
6. Treat rotation, keyboard actions, backgrounding, activation, permissions, and app state as explicit test steps with observable outcomes. [`ANDROID-TESTING`, `ISTQB-CTFL`]
7. Avoid sleeps; wait on visible, enabled, selected, context, or application-state evidence through SHAFT actions and assertions (use `driver.element().waitUntilEnabled(locator, Duration)` / `waitUntilDisabled(locator, Duration)` for asynchronously gated dependent controls). [`SHAFT-GUIDE`, `APPIUM`]
8. Reset app/account/device state between tests, avoid shared emulator residue, and keep credentials and capabilities outside source. [`ANDROID-TESTING`, `ISTQB-CTFL`]
9. Capture device metadata, accessibility tree, screenshot, context, and logs needed to reproduce failures without exposing private user data. [`SHAFT-REPORTING`, `APPIUM`]
10. Verify the smallest focused test on the declared device class, then expand only to the risk-based compatibility matrix. [`ANDROID-TESTING`, `ISTQB-TM`]

## Valid examples

- Initialize `mobile_native`, inspect the accessibility tree, tap an accessibility-ID login control, and assert the native success view.
- Switch from `NATIVE_APP` to a discovered `WEBVIEW_*` context before using web locators, then switch back for a system dialog.
- Use `driver.touch().swipeElementIntoView(target, TouchActions.SwipeDirection.DOWN).tap(target)` and assert the selected item.
- Rotate to landscape and back only when orientation behavior is the explicit acceptance criterion.
- Test another language with `SHAFT.Properties.mobile.set().language("ar").locale("EG")` before the driver starts (`appium:language`, `appium:locale`; also works on BrowserStack). An `adb` app-locale change is lost when Appium resets the app, and raw `System.setProperty` calls trip the test-code guardrails.
- In a native session, do not treat web-style `isEnabled()` / `isDisabled()` assertions uniformly across platforms: Android UiAutomator2 throws on missing `'disabled'` attributes (`#6821`), so read `attribute("enabled")` or poll with `driver.element().waitUntilEnabled(locator, Duration)` / `waitUntilDisabled(locator, Duration)`; on iOS SwiftUI visually disabled controls frequently still report `enabled="true"` (`G59`), so verify disabled state behaviorally (tap + negative-navigation / unchanged-screen assertion). Use `isVisible()` and `isHidden()` for visibility, or `driver.element().isDisplayedInViewport(locator)` when floating nav/tab chrome can occlude rows (`#8336`). SHAFT never sends browser-only commands (Get Title, Get URL, tag-name iframe probes, DOM scripts, Close Window) to a native session.
- Pair Appium `11.1.0` sessions with explicit `headless`/`headed` display control (`executionMode`), `mobile_open_deep_link`, `mobile_set_permissions`, and `mobile_biometric_match` rather than shell `adb` workarounds. [`APPIUM`, `SHAFT-MCP`]

## Boundary

- Do not open emulators, Inspector, devices, or visible sessions without approval; route recording to [test recording](test-recording.md) and locator ranking to [locator design](locator-design.md).


## Blank hittable observability (#7706)

- Explicit `hittable=false` still fails loud via `IosNonHittableTap` (#6908).
- When `hittable` is blank/absent and the page is unchanged, enable
  `SHAFT.Properties.flags.set().iosObserveBlankHittableTapEffect(true)` for the
  opt-in effect check / recovery / loud failure (default off).
- Consumer map/confirm triage stays in [mobile retest hygiene](mobile-retest-hygiene.md); do not
  treat an app-side inert control as a locator bug after dual evidence.

## Hittable taps (#6909)

- Record XCUITest or UiAutomator2 before choosing a gesture.
- On iOS XCUITest, `hittable=false` means the tap did not land.
- A non-hittable iOS element is not a passed tap.
- `driver.element().click(locator)` and `driver.touch().tap(locator)` share one hittable outcome.
- Do not report pass when the page source is unchanged after a non-hittable tap.

## Execution class

- A missing requested accessibility id is not a skip while the tree shows the control. Content description counts. XPath `!=` on an unset attribute drops the node. `not(...)` keeps it, for example `not(@content-desc='marker' or @name='marker')`.
- Do not tap Done or Save when the oracle is an in-memory count. That tap writes device state for later tests in the same install. Tapping it is allowed when save is the scenario.
- Do not work around tracked scroll bug #6940 with a coordinate tap, a null container, or a reversed direction. #6942 closed it; prove a nested mobile list on a device before relying on that fix. Do not claim that it did without that evidence. #6908 stays the example of a successful tap that does nothing.
- Android language proof reads visible `text`, not `content-desc`. `content-desc` may be the automation tag. A locale change is a new process: `SHAFT.Properties.mobile.set().language(...).locale(...)` before the driver starts. Emulator recycle between language cohorts follows [the mobile session policy](../mobile-session-policy.md). Do not copy an iOS label into an Android accessibility id.
- Keyboard dismissal is not an unguarded system Back. Use `hideKeyboard`. It can no-op. A no-op is not permission to press Back. After the hide, the control that must stay is still visible. A locale-only miss asks for a screenshot before a product-defect conclusion. A wrapping locale can cover a control with the keyboard.
- Optional screens use `isPresent(By, Duration)` or `waitUntilAnyPresent(Duration, By...)`. Do not use `getElementsCount` and do not catch a click. Absence is a branch, not a failure. A once-per-launch prompt is one check per session unless a measurement shows it returns on each test. A mandatory screen stays an assertion. Do not invent a second presence API (#6842).
- A screen that an asynchronous prompt can precede (OS permission, notifications, app rating after sign-in) is never checked once. Poll for the target screen with a deadline, dismiss any known prompt on every iteration, and assert the target only after the loop. Each look stays bounded (`isPresent(By, Duration)`, seconds, not the element timeout, which can exhaust the deadline and silently skip setup); this rule is about when to look (#7067). The loop ends in a loud failure, never a silent skip. When a tap fails because the screen moved on, look for the next expected screen before failing (#7085).
- Isolate tests inside one Appium session: `terminateApp`, `mobile: clearApp`, `activateApp`. Do not restart the session, the Appium server, or the emulator for isolation. iOS real devices: `removeApp`, `installApp`, `activateApp`; `mobile: clearApp` is simulator-only (#7071).
- TestNG `@SharedScreen` & `<package>` suite isolation: when running a `<package>` suite scan instead of curated `<class>` lists, ensure each `@SharedScreen` class resets or asserts its entry route cleanly (`terminateApp` / `mobile: clearApp` / `activateApp`) so earlier classes in the package do not leak screen or DataStore state into later classes (#8337).
- Device and app control goes through Appium only, never `adb`, so local and cloud (BrowserStack, LambdaTest) runs match. Permissions come from capabilities (`appium:autoGrantPermissions`, `appium:permissions`) or Appium-driven dialogs (#7071).
- Before reusing a session, probe it (page source) and replace a dead one; teardown tolerates a session that setup never created (#7085).
- Never scroll toward an optional, data-dependent element. Swipe inside its stable container, compare the visible content before and after to know the list moved, and call the element absent only when the list stops moving in both directions (#7083).
- RTL: vertical swipe directions are unchanged and horizontal ones mirror. Assert by automation id or the locale's copy, never by position or LTR text order (#7083).
- An "app keeps stopping" dialog (`android:id/aerr_close`) can vanish between the look and the tap. A vanished dialog is success; rethrow only when it is still there (#7083).
- When Jetpack Compose places `testTag` on an outer `ViewGroup`/`Box`/`Row` wrapping one editable field, `driver.element().type(locator, text)` resolves the unique descendant `android.widget.EditText` (or iOS `XCUIElementTypeTextField`/`SearchField`); when a container wraps multiple inputs, use `/descendant-or-self::android.widget.EditText` to disambiguate (#8297).
