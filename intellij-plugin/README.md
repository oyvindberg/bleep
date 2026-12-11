# Bleep IntelliJ Plugin

IntelliJ IDEA integration for the [Bleep](https://bleep.build) Java, Kotlin, and
Scala build tool. Published on
[JetBrains Marketplace](https://plugins.jetbrains.com/plugin/37248-bleep).

## Features

- Auto-detect and auto-import bleep projects on first open (`bleep.yaml` +
  `ExternalSystemUnlinkedProjectAware`), no manual `setup-ide` needed
- Automatic bleep binary download (correct version for your OS/arch)
- Bleep tool window:
  - **Project Picker** — dependency-aware tree for choosing which projects to
    mount in BSP; checking a project pulls in its dependencies, unchecking
    only removes that single project
  - **Run Scripts** — run/debug bleep scripts and source generators through
    IntelliJ's normal run tooling
  - **Build Actions** — `normalize`, `update-deps`/`update-dep`,
    `templates-reapply`/`templates-generate-new`,
    `project-rename`/`project-merge-into`/`projects-move`, and more, from a
    form instead of the command line
- JSON Schema support for `bleep.yaml` (autocomplete, validation)

See [`docs/ide-setup.mdx`](../docs/ide-setup.mdx) for the user-facing guide.

## Development

### Prerequisites

- JDK 25 (required by IntelliJ Platform 2026.3; Gradle 9.1+ is needed to run on it)
- IntelliJ IDEA 2026.3+ (for testing)

### Build

```bash
cd intellij-plugin
./gradlew buildPlugin
```

The built plugin ZIP will be at: `build/distributions/bleep-intellij-plugin-X.X.X.zip`

### Run/Debug in IDE

Launch a sandboxed IntelliJ instance with the plugin loaded:

```bash
./gradlew runIde
```

This opens a fresh IntelliJ where you can test the plugin. Open a bleep project to test.

### Install from ZIP

1. Build the plugin: `./gradlew buildPlugin`
2. In IntelliJ: **Settings** → **Plugins** → **⚙️** → **Install Plugin from Disk...**
3. Select `build/distributions/bleep-intellij-plugin-X.X.X.zip`
4. Restart IntelliJ

### Reinstall after changes

```bash
./gradlew buildPlugin
# Then in IntelliJ: Settings → Plugins → ⚙️ → Install Plugin from Disk...
# Restart IntelliJ
```

Or for faster iteration during development:

```bash
./gradlew runIde
```

### Clean build

```bash
./gradlew clean buildPlugin
```

## Architecture

```
src/main/kotlin/build/bleep/intellij/
├── BleepConfig.kt               # Parse $version from bleep.yaml
├── BleepDownloader.kt           # Download bleep binary (like FetchBleepRelease.scala)
├── BleepIcons.kt                # Plugin icons
├── BleepProjectOpenProcessor.kt # ProjectOpenProcessor: offer/handle "Open as Bleep Project"
├── BleepUnlinkedProjectAware.kt # ExternalSystemUnlinkedProjectAware: auto-import on first open
├── BleepBspListener.kt          # Notifies the platform when BSP linking happens outside its own flow
├── BleepService.kt              # Project-level service, calls bleep CLI, drives BSP refresh/import
├── BleepStartupActivity.kt      # Detects a bleep project on open, reads bleep.yaml/BSP status
├── BleepProjectData.kt          # Parses `bleep extract-info` JSON (projects, groups, scripts, sourcegens)
├── BleepToolWindowFactory.kt    # Tool window: project picker, run scripts, build actions
├── BleepYamlSchemaProviderFactory.kt # JSON Schema for bleep.yaml
└── actions/
    ├── RefreshBspAction.kt     # Refresh BSP connection
    ├── SetupIdeAction.kt       # Run bleep setup-ide
    └── UnlinkGradleAction.kt   # Escape hatch: unlink another build tool, set up BSP instead
```

## How it works

1. **Detection**: `BleepProjectOpenProcessor`/`BleepUnlinkedProjectAware` check for `bleep.yaml`
   and auto-import on first open, no restart or manual step required
2. **Version**: `BleepConfig` parses just the `$version` field from `bleep.yaml`
3. **Download**: `BleepDownloader` fetches the correct bleep native binary to IntelliJ's cache
4. **Projects**: `BleepService`/`BleepProjectData` call `bleep --no-color extract-info all` to get
   projects, groups, scripts, and source generators in one shot
5. **Setup**: User picks projects in the tool window, clicks "Sync", which runs
   `bleep setup-ide [projects...]` and imports the result via
   `ExternalSystemUtil.refreshProject` + `ProjectDataManager.importData`
6. **BSP**: `.bsp/bleep.json` is the discovery file; other BSP clients (Metals, etc.) pick it up
   the same way

## Dependencies

- Requires: YAML plugin (bundled). Scala projects additionally need the Scala plugin; Java and
  Kotlin are handled by IntelliJ's own bundled support.
- Target: IntelliJ IDEA 2026.3+ (build 263)
