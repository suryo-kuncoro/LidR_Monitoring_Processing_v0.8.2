# LidR Monitoring & Processing v0.8.3
**Publisher: Fawaid Corp.** · Windows x64 · Precision & Stability Edition

A desktop application for relative-height monitoring using globally processed dense point clouds, independent period packages and rolling comparison. Based on the v0.8.1 global engine; the experimental large-dataset tiling engine is not included.

## Build with GitHub Actions
1. Extract the FULL ZIP and upload the contents of its project folder (including hidden `.github` and `vendor/R/.gitkeep`) to the root of a GitHub repository. For a clean rebrand, use a fresh repository or replace all prior project files.
2. Open **Actions → Build Windows EXE → Run workflow**, select the branch and leave `bundle_r = true` for a self-contained build.
3. Download the artifact from the successful workflow run. It contains:
   - `LidR-Monitoring-Processing-Portable-0.8.3.exe`
   - `LidR-Monitoring-Processing-Setup-0.8.3.exe`
4. Extract the artifact, then run Portable (no installation) or Setup (per-user installation). No administrator privileges should normally be necessary; corporate application-control rules may still block unsigned executables. Fawaid Corp. is application publisher/company metadata, not an Authenticode signature.

## User workflow
- **Master Alignment (optional):** only for periods requiring correction. Review matched control residuals and independently confirm XY registration.
- **Process One Period:** input one LAS/LAZ plus permanent tree point IDs and terrain settings; save a complete period package.
- **Compare 2 Periods:** select PREV and CURR package folders. No raw LAS reload. For the next period, process only the new dataset and compare with the previous package.

Read [English Quick Start](docs/QUICK_START.md), [Scientific Notes](docs/SCIENTIFIC_NOTES.md), [Architecture](docs/ARCHITECTURE.md), [Test Plan](docs/TEST_PLAN.md) and [Build Status](docs/BUILD_STATUS.md). The in-app User Guide opens `docs/reference_tutorial.html`.

## What changed in v0.8.3
RAM estimates are informational only; the previous 70% RAM budget no longer stops registration or period processing. The signed 32-bit point-count limit, input checks and scientific algorithms remain unchanged. Completed compatible v0.8.2 period packages can be reused; interrupted checkpoints still require the original application version. The workflow includes the previously recommended SHA-256 checkout fix.

## Inherited precision and stability features
Global CSF, TIN/external DTM, normalization and P95 are retained. New: header-only point-count and RAM preflight, stricter geometry/ID and parameter checks, zero-support fix, no silent SOR failure, explicit terrain bias/raw RMSE/coverage, optional normalization and TREE_ID-batch recovery, durable console log, English UI and reports. The original v0.8.1 metrics remain readable when compatible. New manifests use `LIDR_MONITORING_PERIOD`; older applications may not recognize them. The legacy internal schema identifier is accepted solely for importing earlier packages.

## Local developer build
On a Windows x64 developer machine, install Node.js and R with required packages (or use the workflow). `npm install`, `npm test`, `npm run verify`, then `npm run dist`. To bundle R, follow the workflow's copy/install steps. Runtime dependencies: R, lidR, sf, terra, dplyr, jsonlite, RCSF. The normal build uses `--publish never`.

## Limitations
This release loads the whole point cloud globally. It rejects header counts above 2,147,483,647; much smaller data may exceed RAM. The preflight estimate is informational and does not block processing; actual out-of-memory errors can still terminate a run. Absolute height accuracy requires independent field/reference validation. No Windows EXE is supplied in the source ZIP; CI must pass before use. See build status for actual local checks.
