const fs = require('node:fs');
const path = require('node:path');
const root = path.resolve(__dirname, '..');
const required = [
  'package.json','src/main.js','src/preload.js','src/renderer/index.html','src/renderer/styles.css','src/renderer/app.js',
  'src/las-preflight.js','r/large_common.R','r/large_period.R','stream/las_stream.py','stream/requirements.txt','tests/test_stream.py','tests/test_period.R','scripts/recover_metrics_shp.R','docs/HOTFIX_EXPORT.md','r/safety_helpers.R','r/registration_pipeline.R','r/period_pipeline.R','r/compare_pipeline.R','r/check_environment.R','r/install_packages.R','assets/icon.ico',
  '.github/workflows/build-windows.yml','docs/reference_tutorial.html','docs/QUICK_START.md','docs/TEST_PLAN.md','tests/regression.R','tests/las-preflight.test.js'
];
let failed = false;
for (const item of required) {
  const full = path.join(root,item);
  if (!fs.existsSync(full) || fs.statSync(full).size === 0) { console.error(`MISSING: ${item}`); failed = true; }
  else console.log(`OK: ${item}`);
}
const assertions = [
  ['package.json','0.8.4'],['package.json','Fawaid Corp.'],['package.json','LidR Monitoring & Processing'],['package.json','--publish never'],
  ['src/renderer/index.html','Registration QC / Master Alignment'],['src/renderer/index.html','Process One Period'],['src/renderer/index.html','Compare 2 Period Packages'],['src/renderer/index.html','LIVE PROCESS LOG'],
  ['src/preload.js','validateRegistration'],['src/main.js',"return 'registration_pipeline.R'"],['src/main.js',"type:'heartbeat'"],
  ['r/registration_pipeline.R','TRANSLATION_3D'],['r/registration_pipeline.R','RIGID_3D'],['r/registration_pipeline.R','SIMILARITY_3D'],['r/registration_pipeline.R','Leave-one-out'],['r/registration_pipeline.R','registered_'],['r/registration_pipeline.R','registration_manifest.json'],
  ['r/large_common.R',"sprintf('%.0f', x)"],['r/large_period.R','stream_count_arg(lp$batch)'],['r/large_period.R','stream_count_arg(cap)'],['r/registration_pipeline.R','stream_count_arg(batch)'],['r/period_pipeline.R','period_manifest.json'],['r/period_pipeline.R','Classification!=18L'],['r/period_pipeline.R','large_period('],['r/large_period.R','metrics_one_z'],['r/compare_pipeline.R','disk-v1-exact-z'],['r/period_pipeline.R','terrain_holdout_qc'],['r/period_pipeline.R','presence_support'],
  ['r/safety_helpers.R','write_verified_shp'],['r/period_pipeline.R','export_state.rds'],['src/main.js','export_state.rds'],['r/compare_pipeline.R','T_TECH'],['r/compare_pipeline.R','NEGATIVE_HEIGHT_OUTLIER'],['r/compare_pipeline.R',"'NO_RECHECK'"],['r/compare_pipeline.R',"'RECHECK'"],['r/compare_pipeline.R','recheck_zone_'],['r/compare_pipeline.R','read_metrics_csv'],['r/compare_pipeline.R','normalize_tree_id'],['r/compare_pipeline.R','colClasses=cc'],
  ['docs/reference_tutorial.html','Rolling 2-Period'],['docs/QUICK_START.md','Master Alignment'],['src/las-preflight.js','readBigUInt64LE'],['r/period_pipeline.R','normalized.rds'],['r/compare_pipeline.R','check_geometry']
];
for (const [file,token] of assertions) {
  const text = fs.readFileSync(path.join(root,file),'utf8');
  if (!text.includes(token)) { console.error(`ASSERT FAILED: ${file} -> ${token}`); failed = true; }
  else console.log(`ASSERT OK: ${file} -> ${token}`);
}
process.exit(failed ? 1 : 0);
