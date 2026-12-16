# v0.8.4 HF3 — Extra Bytes and raw split recovery
Fawaid Corp. | Windows x64

## Issue
HF2 selects XYZ and Classification in LARGE mode. Incompatible Extra Bytes metadata can cause a failure at normalization or normalized LAZ export. HF3 rebuilds a consistent working header using only these selected columns, preserves source XYZ scales and offsets and checks that coordinates, classification and count do not change. It explicitly uses all points for CSF (the prior behavior when return attributes are absent). Normalized LAZ contains the processing dimensions, not original RGB, custom fields, or original elevation Zref. Raw source and raw split are not modified. Original Z is not recoverable from the normalized export alone; keep the raw file. Normalization still follows lidR, including its original Z quantization; no new rounding or downsampling is added. The exact-height RDS stores the in-memory normalized coordinates before the optional LAZ write. Extra logs distinguish normalization, intermediate save, and LAZ write. The code checks the written tile count.

## Recovery from a failed HF2 run
1. Keep the original incomplete run folder, its run_config.json, analysis.log, work_tiles/raw/tiles.csv and all raw tiles. Do not delete or change the source LAS or input files.
2. Build HF3 using GitHub Actions. Use a fresh workflow run with bundle_r enabled. The executable semantic version remains 0.8.4; the UI shows HF3.
3. Open Process One Period and select Resume Interrupted Period. Choose the **original failed run folder**, not raw/ or the parent directory.
4. Confirm reuse only if the source LAS, original inputs, settings and raw catalog are unchanged. HF2 did not record a content hash of the source at split time; the software cannot independently prove content identity. If uncertain, use a fresh run instead.
5. HF3 checks the original configuration, split log, point count, raw manifest, every tile header and the source modification time. It starts a separate new output folder and reuses the raw files read-only. Ground processing begins at tile 1; it does not resume from a partially computed tile. Keep old raw tiles until the new package is complete. Adequate free disk is required for new intermediates and outputs.
6. Verify `Reused raw split:` in the log. If checks fail, do not bypass them: use a fresh run. If a reuse run fails, select the original HF2 folder again.

## Validation
Run the mandatory GitHub Actions tests: selective read of a real synthetic Extra Bytes LAS/LAZ, simulated stale header, coordinate/CRS-preserving LAZ read-back, period metrics across tile boundaries, reuse of a completed raw split with unchanged files, and existing export recovery. Node tests and static checks run locally. R/lidR, Windows and the user's real LAS have not been executed here. The exact reported failure site is not proven by the original log. Validate results on a representative dataset before production; global and local engines remain distinct.
