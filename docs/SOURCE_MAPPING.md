# Source mapping
- Historical tutorial load, QC, CSF, DTM, holdout, normalization and P95: `r/period_pipeline.R` (GLOBAL); `r/large_period.R` + `r/large_common.R` + `stream/las_stream.py` (LARGE bounded disk-backed variant).
- Registration: `r/registration_pipeline.R` and streaming transform helper, matched controls and existing fit/QC logic.
- Rolling pair/residual: `r/compare_pipeline.R`, retains P95/technical uncertainty/peer decision and SHP exports, adds compatibility guard.
- Header/ID/CRS: `src/las-preflight.js`, `r/safety_helpers.R`, streaming inspect. Config and UI in `src/renderer`.
- New tile catalog, local QC and seam diagnostic are implementation extensions rather than a claim that the tutorial's GLOBAL method is mathematically identical.
