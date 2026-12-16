# Changelog for Livebook v0.19

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

## [v0.19.13](https://github.com/livebook-dev/livebook/tree/v0.19.13) (2026-12-16)

### Fixed

* Prevented widget assets from running scripts on the Livebook origin after notebook code evaluation (CVE-2026-151203, GHSA-qqgq-jfp9-737j)

## [v0.19.12](https://github.com/livebook-dev/livebook/tree/v0.19.12) (2026-12-08)

### Changed

* Switched from Mermaid to Pele to render diagrams in Markdown cells. Diagrams may look slightly different.

### Fixed

* Prevented HTML and SVG attachments from running scripts in the user's Livebook session when opened directly (CVE-2026-141258, GHSA-wf7x-6vrg-w474)
* Escaped HTML in Mermaid error messages to prevent a malicious diagram from running notebook code when the notebook opens (CVE-2026-144496, GHSA-gwvv-j7xr-w6f7)

## [v0.19.11](https://github.com/livebook-dev/livebook/tree/v0.19.11) (2026-11-24)

### Fixed

* (Desktop) `Mix.install/1` crashing inside Linux AppImage due to missing hex archive

## [v0.19.10](https://github.com/livebook-dev/livebook/tree/v0.19.10) (2026-09-18)

### Added

* Added `request_path` to Kino proxy conn ([#3211](https://github.com/livebook-dev/livebook/pull/3211))

### Changed

* Updated Mermaid version used for diagrams in Markdown cell

### Fixed

* Escript assets returning 404 after tmpdir cleanup ([#3207](https://github.com/livebook-dev/livebook/pull/3207))
* Fixed monospace fallback font ([#3213](https://github.com/livebook-dev/livebook/pull/3213))

## [v0.19.9](https://github.com/livebook-dev/livebook/tree/v0.19.9) (2026-08-05)

### Fixed

* Only proxy user-initiated events from JS widgets (CVE-2026-66298, GHSA-68c2-prqg-x62g)
* Validate notebook file entry names on import to prevent path traversal reads and writes (CVE-2026-66881, GHSA-r4h8-2xpq-v48g)
* Escape environment variables in app server shell instructions (CVE-2026-66297, GHSA-qpjc-w5mm-73mj)
* App server Teams ZTA allowing access when its deployment group is removed (CVE-2026-68746, GHSA-74j5-6grg-g6wj)
* Login CSRF in Teams identity callback (CVE-2026-66885, GHSA-pvvw-28fw-c6fg)

## [v0.19.8](https://github.com/livebook-dev/livebook/tree/v0.19.8) (2026-05-20)

### Added

- App folder permalinks ([#3190](https://github.com/livebook-dev/livebook/pull/3190))

### Changed

- Made user info available for personal workspaces through `Kino.Workspace` ([#3191](https://github.com/livebook-dev/livebook/pull/3191))

### Removed

- Disabled Teams org creation ([#3193](https://github.com/livebook-dev/livebook/pull/3193))

### Fixed

- Upgraded deps with known vulnerabilities ([#3192](https://github.com/livebook-dev/livebook/pull/3192))

## [v0.19.7](https://github.com/livebook-dev/livebook/tree/v0.19.7) (2026-04-22)

### Added

- Added configurable output size for cells, also applicable to apps ([#3160](https://github.com/livebook-dev/livebook/pull/3160))
- Exposed query params from a multi-session permalink via `Kino.Workspace.app_info/0` ([#3169](https://github.com/livebook-dev/livebook/pull/3169))

### Fixed

- App server to be locked while Livebook Teams connection is pending ([#3168](https://github.com/livebook-dev/livebook/pull/3168))
- Icons not loading when using `LIVEBOOK_BASE_URL_PATH`
- (Desktop) Missing macOS .livemd icons
- (Desktop) Opening .livebookdesktop.sh,.bat
- (Desktop) Missing Windows code signing
- (Desktop) Missing Windows installer icon

## [v0.19.6](https://github.com/livebook-dev/livebook/tree/v0.19.6) (2026-03-27)

### Fixed

- Some smart cells getting cleared on notebook `/dev/sync` ([#3161](https://github.com/livebook-dev/livebook/pull/3161))
- Reauthentication failures when accessing Livebook Teams apps ([#3164](https://github.com/livebook-dev/livebook/pull/3164))

## [v0.19.5](https://github.com/livebook-dev/livebook/tree/v0.19.5) (2026-03-23)

### Changed

- Cache app users authentication within a time window if Livebook Teams is down ([#3156](https://github.com/livebook-dev/livebook/pull/3156))

## [v0.19.4](https://github.com/livebook-dev/livebook/tree/v0.19.4) (2026-03-18)

### Added

- Dev endpoint for syncing changes from file ([#3154](https://github.com/livebook-dev/livebook/pull/3154), [#3155](https://github.com/livebook-dev/livebook/pull/3155))
- Dev endpoint for restamping notebooks ([#3154](https://github.com/livebook-dev/livebook/pull/3154))

### Fixed

- Fixed a few UI styling regressions

## [v0.19.3](https://github.com/livebook-dev/livebook/tree/v0.19.3) (2026-03-09)

### Added

- Link for to the current GitHub release on the settings page ([#3147](https://github.com/livebook-dev/livebook/pull/3147))
- Learn section notebook about Python integrations ([#3150](https://github.com/livebook-dev/livebook/pull/3150))

### Fixed

- (Desktop) Fixed "View logs" ([#3148](https://github.com/livebook-dev/livebook/pull/3148))
- (Desktop) Registering .livemd file associations at runtime on AppImage on Linux ([#3148](https://github.com/livebook-dev/livebook/pull/3148))
- (Desktop) Fixed xdg-open breaking on Linux inside AppImage due to injected env vars ([#3148](https://github.com/livebook-dev/livebook/pull/3148))
- (Desktop) Console window appearning when starting app on Windows ([#3148](https://github.com/livebook-dev/livebook/pull/3148))
- (Desktop) Fixed macOS x86 app expecting arm64
- Cell stale indicator missing color

## [v0.19.2](https://github.com/livebook-dev/livebook/tree/v0.19.2) (2026-03-04)

### Fixed

- Fix compatibility with OTP 27 and earlier

## [v0.19.1](https://github.com/livebook-dev/livebook/tree/v0.19.1) (2026-03-04)

### Fixed

- Fly runtime failing to start with proxy auth error on latest fly CLI ([#3145](https://github.com/livebook-dev/livebook/pull/3145))
- Compatibility of form number input with prior kino versions

## [v0.19.0](https://github.com/livebook-dev/livebook/tree/v0.19.0) (2026-03-03)

As part of this release, we reworked the desktop app to use Tauri, and we now have a Linux version of the app. The Linux support is considered in to be in beta mode, if you notice any unexpected behaviour, please let us know.

### Added

- Python intellisense ([#3133](https://github.com/livebook-dev/livebook/pull/3133))
- (Desktop) Linux build of the desktop app ([#3112](https://github.com/livebook-dev/livebook/pull/3112))
- Support for min, max and step in number inputs ([#3139](https://github.com/livebook-dev/livebook/pull/3139))
- Added `LIVEBOOK_APPS_BANNER` for configuring Livebook apps banner ([#3144](https://github.com/livebook-dev/livebook/pull/3144))

### Changed

- Extract Livebook.ZTA into its own library ([#3103](https://github.com/livebook-dev/livebook/pull/3103))
- (Desktop) Changed the underlying desktop app implementation to use Tauri ([#3112](https://github.com/livebook-dev/livebook/pull/3112))
- Formatting shortcut to `ctrl + shift + f` on Linux/Windows and `cmd + shift + f` on macOS ([#3141](https://github.com/livebook-dev/livebook/pull/3141))

### Fixed

- Documentation links to Erlang functions and types
- Pressing Home/End/PageUp/PageDown from moving the page while editing

## v0.18

The CHANGELOG for v0.18 releases can be found in the [v0.18](https://github.com/livebook-dev/livebook/tree/v0.18/CHANGELOG.md) branch.
