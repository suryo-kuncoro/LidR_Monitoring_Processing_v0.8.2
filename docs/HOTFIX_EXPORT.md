# v0.8.4 HF2 — Shapefile export and recovery

Publisher: Fawaid Corp.

This hotfix retains all scientific parameters, algorithms, full point density, both processing engines and the existing package schema. It does not claim to identify the exact cause of the reported generic GDAL Write error.

## Apply

Overwrite HF1 with the patch (or use the complete source). Run a new Build Windows EXE workflow with bundle_r enabled. The EXE version remains 0.8.4; distinguish this source by HF2.

## For a failed run produced before HF2

Keep the entire run folder. The old code wrote `metrics_<period>.csv` before attempting the shapefile. Check the number of rows, `analysis.log`, `process_console.log`, disk free space, and `shapefile/` sidecars. Do not treat an incomplete period as ready for comparison. If the GLOBAL lossless normalization checkpoint was enabled, Resume Interrupted Period can reuse it and saved metric batches after the export problem is resolved (unchanged configuration, input and runtime required).

To recover a standalone metrics shapefile without loading LAS again, open RStudio from the HF2 project root with sf, terra, and jsonlite available:

```r
source('scripts/recover_metrics_shp.R')
recover_metrics_shp('E:/path/to/period_P1_...', confirm_unchanged_tree_source=TRUE)
```

Set the confirmation to TRUE only when the original tree source is unchanged. The script reads the saved CSV, matches IDs, transforms original geometry to the original terrain CRS and writes a separate `recovered_shapefile` folder. It does not overwrite CSV or create a period manifest. A recovered SHP is not by itself a complete period package. If the original tree source changed, or metrics/terrain files are absent, do not use recovery. The reported run's exact failure still requires the raw console log and output inspection.

## For HF2 runs

The backend stores a small `export_state.rds` after all metrics finish, before export. If the writer fails, preserve this checkpoint and fix the cause (free space, permission, locks, field/geometry diagnostics). Click Resume Interrupted Period and choose the same original run folder. Export-only recovery uses saved metric and geometry data, does not reload LAS, and requires the identical config and R/package versions. Both GLOBAL and LARGE support export-only recovery; restarting interrupted LARGE point-cloud processing before metrics finish is not supported. The manifest is committed only after required outputs exist. The writer uses XY map geometry, UTF-8 DBF, staged sidecars, explicit diagnostics and read-back checks for feature count, CRS, fields and TREE_ID. CSV retains the authoritative metric values. Old layer sidecar backups are retained in staging if publishing fails after backup.

## Tests

The workflow runs R parser tests, a UTF-8/leading-zero SHP test, and a forced period export failure followed by export-only resume without the original LAS. Local environment has no Rscript or Windows runtime; those tests are required in CI before release. Node unit tests and static project checks ran locally. Real failure conditions (disk exhaustion, lock and permissions) need Windows testing.
