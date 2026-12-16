# Mobile session policy

One canonical rule for emulator cold-boot, memory pressure, and the one-device Appium session. Specialists link here instead of restating it.

## Cold boot

- Cold-boot a wedged emulator with `-no-snapshot-load` when the log says the snapshot failed to load or a different renderer was configured, and when the memory cap killed qemu and left Appium recorded. A snapshot or renderer wedge, and a memory-cap kill that leaves Appium alive after qemu is gone, retries once with `-no-snapshot-load`.
- Dead, offline, or snapshot mismatch uses a cold boot (`-no-snapshot`), not a recycle between test methods.
- `-no-snapshot-save` is not a cold boot.
- Recycle cadence is pressure-or-wedge: only when the memory cap killed qemu or a snapshot or renderer wedge is detected. Do not recycle per method or between long suites. Do not recycle per test method.
- No host qemu time-versus-memory measurement was available when this cadence was chosen, so a timer was not invented.
- An emulator that is still alive while Appium is gone is not killed.
- Do not cold-boot or wipe between language cohorts when the emulator is healthy. Cold-boot belongs to the pressure-or-wedge cadence when the emulator is wedged.

## Memory pressure & AVD sizing matrix

- Managed Linux emulators run under `systemd-run --user --scope` with `MemorySwapMax=0` (`-Dshaft.android.emulator.memoryMaxGb=<n>`, `0` disables). Non-systemd hosts should enforce an equivalent cgroup or `ulimit` and refuse unbounded `qemu`.
- `mobile_toolchain_status` warns when an emulator host process exceeds `-Dshaft.android.emulator.memoryWarnGb` (default `6` GiB) so the agent can plan a cold restart.

| AVD Profile | Guest RAM & Storage (`config.ini`) | Launch Flags | Linux `MemoryMax` |
| --- | --- | --- | --- |
| Compact headless (`<= 1080x2340`, `< 3072 MB` RAM) | `hw.ramSize >= 2048`, `disk.dataPartition.size=6144M`, `hw.keyboard=yes` | `-no-window -no-audio -no-boot-anim -gpu swiftshader_indirect` (Linux) / `-gpu auto` (macOS) | `8G` (manual bounded runs: `4G–8G`) |
| Headed or high-DPI Android 16+ / large APK (`> 1080px` or `>= 3072 MB` RAM) | `hw.ramSize >= 3072`, `disk.dataPartition.size=6144M`, `hw.keyboard=yes` | Omit `-no-window` when display is present (`DISPLAY`/`WAYLAND_DISPLAY`); keep `-no-audio -no-boot-anim -gpu swiftshader_indirect` on Linux (`-gpu auto` on macOS) | `10G` (`MemorySwapMax=0`) |

## One device, one Appium

- One device has one Appium session and one Maven run.
- Prefer the SHAFT-managed Appium under `~/.local/share/shafthq/*/tools/appium/<version>` over a random global install. Start once with `--relaxed-security --base-path / --port 4723`. Reuse one process. Confirm `GET /status` before Maven. Do not start a second Appium beside a healthy one this agent owns.
- Stop the Appium this agent started when the suite ends, including after a failure. Do not stop an emulator the user asked to keep.
- The managed lease serializes processes it owns. The same rule applies to an Appium or Maven process the lease did not start: do not start a second one beside it. Do not start a second server beside a leftover the lease did not start.
- Isolate tests inside one Appium session: `terminateApp`, `mobile: clearApp`, `activateApp`. Do not restart the session, the Appium server, or the emulator for isolation. iOS real devices: `removeApp`, `installApp`, `activateApp`; `mobile: clearApp` is simulator-only (#7071).
- Before reusing a session, probe it (page source) and replace a dead one. Teardown tolerates a session that setup never created (#7085).
- Never skip `mobile: clearApp` (or iOS reinstall) when transitioning into or out of a `@MockScenario` / local mock proxy run or after a failed test attempt: `terminateApp` + `activateApp` alone preserves OkHttp HTTP disk `Cache` and Jetpack DataStore across runs (#8282).

## Local Emulator Setup & Hardware/Thermal Monitoring (#8337, #8397)

- Follow the AVD sizing matrix above: prefer `<= 1080x2340` phone AVDs under `MemoryMax=8G` for compact headless runs, and scale to `MemoryMax=10G` with `disk.dataPartition.size=6144M` and `hw.keyboard=yes` for headed or high-DPI / `>= 3072 MB` guest RAM Android 16+ AVDs; bound CPU with `-cores 2..4`, `nice -n 10`, and `taskset` when running multi-hour local suites.
- Prefer Quickboot snapshots (`-no-snapshot-save` after one clean seed) over `-no-snapshot` cold boots unless wedged; preserve `-gpu swiftshader_indirect` on Linux (even when headed) when discrete VRAM holds resident workloads (never switch blindly to `-gpu host`).
- Enforce a single running emulator (`pgrep '^qemu-system'`) and mandatory `EXIT` cleanup (`adb -s emulator-5554 emu kill`, no relaunch loops).
- Thermal guard: poll `sensors` (`Tctl` / thermal zones) pre-boot and every 30s; `SIGSTOP` the test runner above `88 C`, kill the emulator at `>= 92 C`, and wait for `< 75 C`.
