# Build and validation status
The v0.8.4 source combines the supplied v0.8.3 and experimental v0.9.0 source, with new integration and QC. See LOCAL_CHECKS.txt for actual local tests. Rscript, lidR and laspy/lazrs are not available in the authoring environment; local R, LAS/LAZ streaming execution, PyInstaller and Windows EXE compilation have not been verified. CI runs R parsing/regressions, actual streaming split/transform tests and a small boundary/external-terrain period fixture before building. A 3-billion-point header test checks routing only, not decoding or actual performance. Even a successful small fixture does not validate local CSF/SOR/TIN accuracy. Test a representative area and real large cloud before production. No claim of production-ready accuracy or code signing.

## HF1
Streaming CLI integer serialization corrected. Local project verification, 12 Node tests, and standalone Python argparse reproduction passed. New R regression checks are included but not executed locally. See HOTFIX_STREAM_ARGS.md.


HF3: Node tests and project checks run locally; new R/LAZ and raw reuse tests require CI. Windows EXE and real 1.848-billion-point processing remain unverified.
