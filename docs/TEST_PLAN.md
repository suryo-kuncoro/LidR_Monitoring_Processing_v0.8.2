# Test plan v0.8.4
## Build gates
- Node tests: LAS headers including 3,000,000,000 count, exact range checks, GLOBAL limit, AUTO/LARGE routing, non-blocking estimated RAM.
- Python bundled helper tests: actual small LAS/LAZ split with boundary points, append count reconciliation, CRS and transform (rotation + translation), rejection of over-cap tiles, header inspect.
- R regression: parse all R files, ID/geometry checks, old period compare, LARGE mixed engine rejection, synthetic external DTM GLOBAL/LARGE boundary metrics.
- Packaged resource verifier: R scripts, R runtime when requested, streaming EXE, historical tutorial. Build fails if required tests fail.

## Mandatory real data validation
1. Use the same well-covered representative sub-area for GLOBAL and LARGE with identical scientific settings, including sloped and sparse terrain and tree buffers crossing core borders. Compare normalized P95/P99/Top metrics, point support and DTM differences (bias, MAE, RMSE, NMAD, absolute P95), seam report, RECHECK disagreement for two periods. Include sensitivity to tile size and halo; define acceptance tolerances from field/measurement requirements before testing. Local SOR may differ even with adequate neighbor halo.
2. Test generated CSF/TIN and external DTM separately. Verify ground classification and independent checkpoints/field height measurements. An external DTM fixture alone is not proof of generated DTM accuracy.
3. Test the real 1.848B input with correct CRS and disk capacity, then 3B. Record memory, disk peak, time, output counts, no duplicate ownership, ID coverage, seam QC and results. Do not claim success from header tests alone.
4. Test interruption, missing CRS, wrong CRS, insufficient disk and capped window failure. Verify failed runs are not comparable and GLOBAL checkpoint resume works separately. LARGE needs a new run after interruption before metrics completion. Test export-only recovery for both engines.
5. Check both Portable and Setup on the actual corporate Windows x64 machine; confirm no unwanted installation of runtime and correct branding.
