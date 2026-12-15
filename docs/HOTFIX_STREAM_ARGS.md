# v0.8.4 — Streaming CLI argument hotfix (HF1)
Fawaid Corp.

## Cause
The R caller combined numeric counts with character arguments using `c()`. R may represent 1,000,000 as `1e+06`. Python argparse expects decimal integer literals for `--limit` and `--batch`.

## Fix
`stream_count_arg()` validates positive, exactly representable whole numbers and formats them with `sprintf('%.0f', x)` before character coercion. Both split and registration transform calls now use this helper. Scientific methods, input limits, app version, publisher and Windows build configuration are unchanged.

## Apply to an existing v0.8.4 repository
Extract the HF1 patch at the repository root, retaining relative paths, overwrite the included files and commit. No files need deletion. Run a NEW Build Windows EXE workflow on the updated branch, with bundle_r=true. Do not rerun the failed job on its old commit. The full ZIP is an alternative for a clean repository. EXE version remains 0.8.4.

## Verification
Local project verification and all 12 Node tests passed. A standalone Python argparse test reproduced rejection of `1e+06` and acceptance of `1000000`. The updated R regression contains explicit decimal serialization and invalid-value tests, and the existing synthetic period test still uses a 1,000,000-point limit. Rscript and laspy/lazrs are unavailable locally; these R and real LAS/LAZ tests must pass in CI before building. Windows EXEs and actual large-cloud performance have not been verified. No scientific accuracy claim is made by this hotfix.
