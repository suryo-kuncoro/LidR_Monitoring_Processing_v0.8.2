# LidR Monitoring & Processing v0.8.4
**Fawaid Corp. · Windows x64 · Disk-backed Precision & Stability**

Based on v0.8.3, with an additional bounded-memory, disk-backed engine derived from the experimental v0.9.0 source. It is a custom spatial tile catalog, not a direct call to lidR LAScatalog. Full input density is retained; configured duplicate/noise QC and the original normalized-Z/vegetation filters still apply. No downsampling or automatic DTM coarsening.

**HF3:** Consistent working LAS metadata and reuse of a completed raw split. See [HF3 instructions](docs/HOTFIX_EXTRA_BYTES.md).

**HF1:** Streaming CLI integer serialization fix. See [hotfix notes](docs/HOTFIX_STREAM_ARGS.md).

## Build Windows EXEs
1. Extract the FULL project. Copy its contents (including `.github` and hidden `.gitkeep` files) to the repository root. For a v0.8.3 repository, the PATCH contains only added/changed files. Commit the update.
2. GitHub → Actions → Build Windows EXE → Run workflow → branch → `bundle_r = true`. Start a NEW run, not a rerun of an earlier commit.
3. CI builds the streaming helper with Python, installs R/lidR, runs tests, builds Electron, checks packaged resources, and uploads the artifact. If a test fails, no EXE should be published; inspect the failing step.
4. Download the artifact from the successful run and extract:
   - `LidR-Monitoring-Processing-Portable-0.8.4.exe`
   - `LidR-Monitoring-Processing-Setup-0.8.4.exe`

Python is build-time only and the native helper is packaged. With bundled R, no separate R/Python/Node installation is intended on the target machine. Publisher metadata is not an Authenticode signature; corporate execution rules may still block unsigned EXEs.

## Processing
1. Optional Registration QC / Master Alignment: matched controls, existing fit/LOO gate, streaming transform. Both LAS headers must have a valid matching projected CRS in metres; waveform formats are unsupported by the streaming helper.
2. Process One Period: choose LARGE (default), GLOBAL, or AUTO. Verify XY and supply the correct fallback EPSG if LAS metadata is missing. LARGE streams the input in batches to non-overlapping spatial tiles, runs buffered local QC/CSF/TIN or external DTM, normalizes, computes full-circle P95/P99/Top10/20/30 from exact normalized heights, and exports the same period package contract plus tile/seam QC.
3. Compare Two Periods: use the previous/current completed packages. GLOBAL packages remain compatible subject to existing checks. LARGE requires matching engine revision, spatial/scientific parameters, terrain mode and R/package versions. GLOBAL vs LARGE is intentionally blocked; reprocess both periods if migrating. Do not mix engines just because AUTO selected them.

## Starting settings for large datasets
LARGE; tile 50 m; halo 20 m; buffered window cap 10,000,000 points; stream batch 500,000 points; DTM 0.5 m; seam P95 tolerance 0.10 m (example technical tolerance, not scientific validation). Optional nCHM off if not needed. No RAM estimate stops a run. The actual count cap limits each local load and refuses oversized windows before allocating; change tile size or cap only after reviewing memory and validation. Keep parameters fixed between periods.

Disk requirements are significant. Raw tiles preserve the input point records in uncompressed LAS; exact metric intermediates require approximately 24 bytes per retained point plus serialization overhead. For 3 billion points, raw records and exact XYZ alone can exceed 130–180 GB decimal depending on input format, before optional normalized tiles, raster files and free-space headroom. Use a spacious SSD. Failed scratch folders may remain for investigation; LARGE can restart from an operator-confirmed completed raw split in a new run folder; tile-processing checkpoints are not implemented. GLOBAL checkpoint/resume is unchanged and applies only to completed normalization checkpoints of the exact app version.

See [English Quick Start](docs/QUICK_START.md), [Scientific Notes](docs/SCIENTIFIC_NOTES.md), [Architecture](docs/ARCHITECTURE.md), [Test Plan](docs/TEST_PLAN.md), [Build Status](docs/BUILD_STATUS.md). The in-app original tutorial is a historical GLOBAL reference, not the new disk-backed procedure.

## Status
Build-ready source candidate; no Windows EXE or end-to-end R/LAZ tests executed locally. Header tests do not prove real processing of three billion points. Scientific equivalence and absolute accuracy require validation before production.

## Hotfix 2 — verified shapefile export

See [export recovery instructions](docs/HOTFIX_EXPORT.md). Both engines automatically save a small export-only checkpoint once metrics finish. The original GLOBAL normalization checkpoint option is unchanged. A failed pre-HF2 run may have recoverable metrics CSV; the standalone recovery script reconstructs SHP only, not a certified period package.
