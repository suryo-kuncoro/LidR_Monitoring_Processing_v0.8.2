# Source mapping

| Workflow | Implementation | Output |
|---|---|---|
| Registration QC and matched controls | r/registration_pipeline.R | registered LAS, controls and transform matrix, report |
| LAS header and resource checks | src/las-preflight.js; r/safety_helpers.R | validation, log |
| Global point QC, CSF/TIN, terrain holdout, normalization, P95/support | r/period_pipeline.R | period manifest, CSV/SHP, DTM, QC, optional normalized LAS/nCHM |
| Rolling two-period delta, uncertainty, peer limits, decisions, geometry | r/compare_pipeline.R | monitoring and recheck outputs, reports |
| Recovery and live logs | src/main.js, r/safety_helpers.R, r/period_pipeline.R | checkpoint files, run state and console log |
| Windows build | package.json, .github/workflows/build-windows.yml | portable and installer |

English User Guide replaces the earlier Indonesian in-app tutorial; it preserves the v0.8.1 method and describes the inherited safeguards and v0.8.3 non-blocking RAM estimate. Earlier raw tutorial files are not copied into the rebranded application.
