# Changelog for Livebook v0.18

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

## [v0.18.9](https://github.com/livebook-dev/livebook/tree/v0.18.9) (2026-12-16)

### Fixed

* Prevented widget assets from running scripts on the Livebook origin after notebook code evaluation (CVE-2026-151203, GHSA-qqgq-jfp9-737j)

## [v0.18.8](https://github.com/livebook-dev/livebook/tree/v0.18.8) (2026-12-08)

### Changed

* Switched from Mermaid to Pele to render diagrams in Markdown cells. Diagrams may look slightly different.

### Fixed

* Prevented HTML and SVG attachments from running scripts in the user's Livebook session when opened directly (CVE-2026-141258, GHSA-wf7x-6vrg-w474)
* Escaped HTML in Mermaid error messages to prevent a malicious diagram from running notebook code when the notebook opens (CVE-2026-144496, GHSA-gwvv-j7xr-w6f7)

## [v0.18.7](https://github.com/livebook-dev/livebook/tree/v0.18.7) (2026-08-05)

### Fixed

* Only proxy user-initiated events from JS widgets (CVE-2026-66298, GHSA-68c2-prqg-x62g)
* Validate notebook file entry names on import to prevent path traversal reads and writes (CVE-2026-66881, GHSA-r4h8-2xpq-v48g)
* Escape environment variables in app server shell instructions (CVE-2026-66297, GHSA-qpjc-w5mm-73mj)
* App server Teams ZTA allowing access when its deployment group is removed (CVE-2026-68746, GHSA-74j5-6grg-g6wj)
* Login CSRF in Teams identity callback (CVE-2026-66885, GHSA-pvvw-28fw-c6fg)

## [v0.18.6](https://github.com/livebook-dev/livebook/tree/v0.18.6) (2026-02-19)

### Fixed

* Fixed saving notebook to S3 file system ([#3134](https://github.com/livebook-dev/livebook/pull/3134))

## [v0.18.5](https://github.com/livebook-dev/livebook/tree/v0.18.5) (2026-02-03)

### Fixed

* File input upload in multi-node deployment ([#3130](https://github.com/livebook-dev/livebook/pull/3130))

## [v0.18.4](https://github.com/livebook-dev/livebook/tree/v0.18.4) (2026-02-02)

### Added

* Docs for configuring app servers for production ([#3120](https://github.com/livebook-dev/livebook/pull/3120))

### Changed

* Improved instructions for K8s deployment ([#3127](https://github.com/livebook-dev/livebook/pull/3127), [#3128](https://github.com/livebook-dev/livebook/pull/3128))

## [v0.18.3](https://github.com/livebook-dev/livebook/tree/v0.18.3) (2026-01-14)

### Changed

* Deployment from CLI to skip unchanged apps by default ([#3116](https://github.com/livebook-dev/livebook/pull/3116))

### Fixed

* File search input getting disabled when loading directory files
* Fixed `Node.set_cookie` usage in Phoenix integration docs ([#3114](https://github.com/livebook-dev/livebook/pull/3114))

## [v0.18.2](https://github.com/livebook-dev/livebook/tree/v0.18.2) (2025-12-15)

### Added

* Local network access within iframes ([#3107](https://github.com/livebook-dev/livebook/pull/3107))
* `--dry-run` flag to `livebook deploy` ([#3109](https://github.com/livebook-dev/livebook/pull/3109))

### Fixed

* CLI Teams deployment failing for notebooks with app folders ([#3108](https://github.com/livebook-dev/livebook/pull/3108))

## [v0.18.1](https://github.com/livebook-dev/livebook/tree/v0.18.1) (2025-12-07)

### Fixed

* Erlang packages failing to install due to old rebar3 version

## [v0.18.0](https://github.com/livebook-dev/livebook/tree/v0.18.0) (2025-12-01)

### Added

* `LIVEBOOK_IMAGE_REGISTRY_URL` env var to configure a custom Docker image registry ([#3066](https://github.com/livebook-dev/livebook/pull/3066))
* Git file storage for Teams app servers ([#3056](https://github.com/livebook-dev/livebook/pull/3056), [#3075](https://github.com/livebook-dev/livebook/pull/3075))
* New fields to `LIVEBOOK_LOG_METADATA` to support structured data in code evaluation logs ([#3077](https://github.com/livebook-dev/livebook/pull/3077), [#3078](https://github.com/livebook-dev/livebook/pull/3078))
* Support for grouping Teams apps into folders and updated apps page ([#3088](https://github.com/livebook-dev/livebook/pull/3088), [#3091](https://github.com/livebook-dev/livebook/pull/3091), [#3099](https://github.com/livebook-dev/livebook/pull/3099), [#3101](https://github.com/livebook-dev/livebook/pull/3101))
* Support for Google Workspace OIDC in Teams apps ([#3102](https://github.com/livebook-dev/livebook/pull/3102))

### Changed

* Drag-and-drop of `.csv` and `.parquet` files to generate ADBC code ([#3085](https://github.com/livebook-dev/livebook/pull/3085))

### Removed

* `LIVEBOOK_FIPS` env var using deprecated OTP API in favour of `ERL_AFLAGS="-crypto fips_mode true"` ([#3097](https://github.com/livebook-dev/livebook/pull/3097))

## v0.17

The CHANGELOG for v0.17 releases can be found in the [v0.17](https://github.com/livebook-dev/livebook/tree/v0.17/CHANGELOG.md) branch.
