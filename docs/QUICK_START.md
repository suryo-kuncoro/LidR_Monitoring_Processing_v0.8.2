# English Quick Start — v0.8.4
LidR Monitoring & Processing · Fawaid Corp.

## Install / build
Use the GitHub Actions steps in README. Download the successful Windows artifact, extract, and run Portable or Setup. Use the bundled R runtime (Check Environment). The streaming helper is required for LARGE and Registration; it is built and packaged by CI.

## 01 Registration QC / Master Alignment (optional)
If XY alignment is already reliable, skip. Otherwise select target and master LAS/LAZ and paired controls with common IDs/coordinate reference. Choose translation, rigid or similarity only as justified by QC. Review control and leave-one-out residuals and the RMSE gate; registered LAS is written by a streaming transform. Manually confirm XY in the next module. Both cloud headers must have matching metric CRS; never guess CRS.

## 02 Process One Period
Select one period, LAS/LAZ, permanent TREE_ID point file, ID field, output folder and metadata. Confirm XY. Supply fallback EPSG only if original CRS is missing and you know the exact source CRS. The fallback assigns CRS; it does not reproject the cloud.

- **LARGE** (default): recommended for the reported 1.848 billion points and candidate for 3 billion. Use a 50 m core, 20 m halo, 10 million buffered-window cap and 500,000 stream batch as a starting point. Cap checks the sum of source tile counts in a window, an upper bound, not a memory estimate. If exceeded, reduce tile size while keeping halo below core size and at least tree radius; keep raster-grid alignment. Or raise the cap only if actual memory permits. Do not shrink the DTM or sample the cloud to fit RAM.
- **GLOBAL**: original in-memory pipeline for small, safely loadable clouds. The hard signed-32-bit count limit remains; estimated RAM is informational only.
- **AUTO**: deterministic header count selection, default limit 10 million; no automatic fallback after failure. Use explicit LARGE for both periods if monitoring large sites.

CSF cloth 0.5 m, class threshold 0.3 m, rigidness 2, TIN DTM 0.5 m, SOR k=10/m=3, buffer radius 2 m and minimum vegetation 0.30 m are inherited starting parameters. DTM seam tolerance 0.10 m is an example technical threshold; validate or set your own before production. Halo is not a universal guarantee of equivalence. nCHM is visual only and can be disabled; normalized LAZ export is optional. LARGE stores exact intermediate heights on disk for metric computation even if LAZ export is off. Exported normalized tiles are analysis products (XYZ/classification, not an RGB/attribute-preserving source archive).

LARGE writes raw scratch tiles, exact metric RDS, buffered terrain rasters, optional normalized LAZ tiles, output DTM, metrics CSV/SHP, tile and terrain QC, manifest and reports. Scratch is removed on successful completion. If processing fails before the metrics finish, start a new LARGE run. Both engines support export-only resume after the automatic export checkpoint is saved. Do not use a partial folder as a period package. The optional normalization recovery checkbox is GLOBAL only. See docs/HOTFIX_EXPORT.md.

## 03 Compare Two Periods
Use two completed package folders. Compare does not reload LAS. GLOBAL-to-LARGE or incompatible LARGE settings/runtime are blocked intentionally. If P4 is GLOBAL and P5 is LARGE, reprocess P4 with the same validated LARGE settings. Thereafter only process each new period and compare it with the previous compatible package. Check terrain QC and seam report before interpretation. An unavailable terrain uncertainty triggers technical review rather than NO_RECHECK. RECHECK is not a diagnosis of poor growth.
