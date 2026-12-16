const { app, BrowserWindow, dialog, ipcMain, shell, Menu } = require('electron');
const { spawn, spawnSync } = require('node:child_process');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const readline = require('node:readline');
const {assess} = require('./las-preflight');

const APP_NAME = 'LidR Monitoring & Processing';
const PUBLISHER = 'Fawaid Corp.';
let mainWindow = null;
let activeProcess = null;
let activeRun = null;
let heartbeatTimer = null;

function getResourcePath(...parts) {
  if (app.isPackaged) return path.join(process.resourcesPath, ...parts);
  return path.join(__dirname, '..', ...parts);
}
function getAppFile(...parts) {
  if (app.isPackaged) return path.join(app.getAppPath(), ...parts);
  return path.join(__dirname, '..', ...parts);
}
function getSettingsPath() { return path.join(app.getPath('userData'), 'settings.json'); }
function readSettings() { try { return JSON.parse(fs.readFileSync(getSettingsPath(), 'utf8')); } catch { return {}; } }
function writeSettings(settings) {
  fs.mkdirSync(path.dirname(getSettingsPath()), { recursive: true });
  fs.writeFileSync(getSettingsPath(), JSON.stringify(settings, null, 2), 'utf8');
}

function createWindow() {
  mainWindow = new BrowserWindow({
    width: 1540, height: 960, minWidth: 1180, minHeight: 760,
    show: false, backgroundColor: '#0b0f11', title: APP_NAME,
    icon: getAppFile('assets', 'icon.ico'), autoHideMenuBar: true,
    webPreferences: {
      preload: path.join(__dirname, 'preload.js'), contextIsolation: true,
      nodeIntegration: false, sandbox: true, devTools: !app.isPackaged
    }
  });
  mainWindow.loadFile(path.join(__dirname, 'renderer', 'index.html'));
  mainWindow.webContents.setWindowOpenHandler(({ url }) => {
    if (/^https?:\/\//i.test(url)) shell.openExternal(url);
    return { action: 'deny' };
  });
  mainWindow.once('ready-to-show', () => { mainWindow.show(); mainWindow.focus(); });
}

function emitToRenderer(event) {
  if (mainWindow && !mainWindow.isDestroyed()) mainWindow.webContents.send('analysis:event', event);
}
function normalizeExistingFile(filePath) {
  if (!filePath || typeof filePath !== 'string') return '';
  const resolved = path.resolve(filePath);
  return fs.existsSync(resolved) ? resolved : '';
}
function findRscriptCandidates() {
  const candidates = [];
  const bundled = getResourcePath('vendor', 'R', 'bin', 'Rscript.exe');
  if (fs.existsSync(bundled)) candidates.push(bundled);
  if (process.env.R_HOME) {
    candidates.push(path.join(process.env.R_HOME, 'bin', 'Rscript.exe'));
    candidates.push(path.join(process.env.R_HOME, 'bin', 'x64', 'Rscript.exe'));
  }
  const settings = readSettings();
  if (settings.rscriptPath) candidates.push(settings.rscriptPath);
  const roots = [
    process.env.ProgramFiles ? path.join(process.env.ProgramFiles, 'R') : null,
    process.env['ProgramFiles(x86)'] ? path.join(process.env['ProgramFiles(x86)'], 'R') : null,
    process.env.LOCALAPPDATA ? path.join(process.env.LOCALAPPDATA, 'Programs', 'R') : null
  ].filter(Boolean);
  for (const root of roots) {
    try {
      const dirs = fs.readdirSync(root, { withFileTypes: true })
        .filter((d) => d.isDirectory() && /^R-/i.test(d.name))
        .map((d) => d.name)
        .sort((a, b) => b.localeCompare(a, undefined, { numeric: true }));
      for (const dir of dirs) {
        candidates.push(path.join(root, dir, 'bin', 'Rscript.exe'));
        candidates.push(path.join(root, dir, 'bin', 'x64', 'Rscript.exe'));
      }
    } catch { /* optional */ }
  }
  try {
    const result = spawnSync('where', ['Rscript.exe'], { encoding: 'utf8', windowsHide: true });
    if (result.status === 0 && result.stdout) candidates.push(...result.stdout.split(/\r?\n/).filter(Boolean));
  } catch { /* optional */ }
  const seen = new Set();
  return candidates.map(normalizeExistingFile).filter((candidate) => {
    const key = candidate.toLowerCase();
    if (!candidate || seen.has(key)) return false;
    seen.add(key); return true;
  });
}
function getRscriptPath(requestedPath = '') {
  const requested = normalizeExistingFile(requestedPath);
  return requested || findRscriptCandidates()[0] || '';
}
function validPeriod(value) { return /^[A-Z0-9]{1,3}$/.test(String(value || '').trim().toUpperCase()); }
function fileExists(file) { return Boolean(file && typeof file === 'string' && fs.existsSync(file)); }
function positiveNumber(v) { return Number.isFinite(Number(v)) && Number(v) > 0; }

function basicPeriodValidation(config) {
  const errors = [];
  if (!config || typeof config !== 'object') return ['Invalid period configuration.'];
  const i = config.inputs || {}; const p = config.parameters || {};
  if (!fileExists(i.point_cloud) || !/\.(las|laz)$/i.test(i.point_cloud || '')) errors.push('Select a valid LAS/LAZ point cloud.');
  if (!fileExists(i.tree_points) || !/\.(shp|gpkg|geojson|json)$/i.test(i.tree_points || '')) errors.push('Select valid tree points in SHP/GPKG/GeoJSON format.');
  if (!validPeriod(p.period_code)) errors.push('Period code must contain 1–3 alphanumeric characters (e.g. P5).');
  if (!String(p.tree_id_field || '').trim()) errors.push('TREE_ID field is required.');
  if (!p.xy_alignment_confirmed) errors.push('Confirm that TREE_ID and the point cloud share the correct XY reference frame.');
  const terrain = String(p.terrain_mode || 'CSF_TIN').toUpperCase();
  if (!['CSF_TIN', 'EXTERNAL_DTM'].includes(terrain)) errors.push('Terrain mode must be CSF_TIN or EXTERNAL_DTM.');
  if (terrain === 'EXTERNAL_DTM') {
    if (!fileExists(i.external_dtm) || !/\.(tif|tiff)$/i.test(i.external_dtm || '')) errors.push('External DTM must be a valid GeoTIFF.');
  }
  if (!i.output_root) errors.push('Select an output folder.');
  const positive = [
    ['sor_k','SOR k'],['sor_m','SOR m'],['csf_cloth_resolution','CSF cloth resolution'],
    ['csf_class_threshold','CSF class threshold'],['dtm_resolution_m','DTM resolution'],
    ['buffer_radius_m','Radius buffer'],['min_veg_h_m','Minimum vegetation height'],['metrics_chunk_size','Chunk metrics'],
    ['chm_resolution_m','nCHM resolution'],['threads','CPU threads']
  ];
  for (const [key,label] of positive) if (!positiveNumber(p[key])) errors.push(`${label} must be greater than zero.`);
  if (!Number.isFinite(Number(p.min_normalized_z_m))) errors.push('Minimum normalized Z must be numeric.');
  if (![1,2,3].includes(Number(p.csf_rigidness))) errors.push('CSF rigidness must be 1, 2 or 3.');
  for (const k of ['sor_k','threads','metrics_chunk_size','holdout_seed','holdout_min_ground','holdout_max_ground']) {const v=Number(p[k]);if(!Number.isInteger(v)||v<0||v>2147483647)errors.push(`${k} must be a non-negative signed 32-bit integer.`);}
  const frac = Number(p.holdout_train_frac);
  if (!Number.isFinite(frac) || frac <= 0 || frac >= 1) errors.push('Hold-out training fraction must be between 0 and 1 (exclusive).');
  const minGround = Number(p.holdout_min_ground);
  if (!Number.isInteger(minGround) || minGround < 20) errors.push('Minimum ground hold-out must be at least 20.');
  const maxGround = Number(p.holdout_max_ground || 0);
  if (!Number.isFinite(maxGround) || maxGround < 0) errors.push('Maximum ground hold-out must be zero or positive.');
  if(p.processing_mode&&!['LARGE','GLOBAL','AUTO'].includes(p.processing_mode))errors.push('Invalid processing engine.');
  if(['LARGE','AUTO'].includes(p.processing_mode)){
    const tile=Number(p.spatial_tile_m),halo=Number(p.spatial_halo_m);
    if(!Number.isInteger(tile)||tile<=0||!Number.isFinite(halo)||halo<Number(p.buffer_radius_m)||halo>=tile)errors.push('Tile must be an integer; tree radius <= halo < tile.');
    for(const k of ['max_window_points','standard_max_points'])if(!Number.isInteger(Number(p[k]))||Number(p[k])<1000||Number(p[k])>100000000)errors.push(`${k} must be 1,000–100,000,000.`);
    if(!Number.isInteger(Number(p.stream_batch_points))||Number(p.stream_batch_points)<1||Number(p.stream_batch_points)>2000000)errors.push('Streaming batch must be 1–2,000,000.');
    if(!positiveNumber(p.seam_tolerance_m))errors.push('Seam tolerance must be positive.');
    if(p.processing_mode==='LARGE'&&p.save_checkpoint)errors.push('Checkpoint is GLOBAL only. Uncheck checkpoint for LARGE.');
  }
  const epsg = Number(p.fallback_epsg || 0);
  if (epsg && (!Number.isInteger(epsg) || epsg <= 0)) errors.push('Fallback EPSG must be a positive integer.');
  return errors;
}


function basicRegistrationValidation(config) {
  const errors = [];
  if (!config || typeof config !== 'object') return ['Invalid registration configuration.'];
  const i = config.inputs || {}; const p = config.parameters || {};
  const lasCheck = (value, label) => { if (!fileExists(value) || !/\.(las|laz)$/i.test(value || '')) errors.push(`${label} must be a valid LAS/LAZ file.`); };
  const controlCheck = (value, label) => { if (!fileExists(value) || !/\.(csv|shp|gpkg|geojson|json)$/i.test(value || '')) errors.push(`${label} must be a valid CSV/SHP/GPKG/GeoJSON file.`); };
  lasCheck(i.target_point_cloud, 'Target point cloud');
  lasCheck(i.master_point_cloud, 'Master point cloud');
  controlCheck(i.target_controls, 'Target control points');
  controlCheck(i.master_controls, 'Master control points');
  if (!i.output_root) errors.push('Select a registration output folder.');
  if (!validPeriod(p.target_period_code)) errors.push('Target period code must contain 1–3 characters.');
  if (!validPeriod(p.master_period_code)) errors.push('Master period code must contain 1–3 characters.');
  const model = String(p.transform_model || '').toUpperCase();
  if (!['TRANSLATION_3D','RIGID_3D','SIMILARITY_3D'].includes(model)) errors.push('Invalid transformation model.');
  for (const [key,label] of [['control_id_field','Control ID field'],['control_x_field','Control X field'],['control_y_field','Control Y field'],['control_z_field','Control Z field']]) {
    if (!String(p[key] || '').trim()) errors.push(`${label} is required.`);
  }
  const chunk = Number(p.las_chunk_size);
  if (!Number.isInteger(chunk) || chunk < 10000 || chunk>2147483647) errors.push('LAS transform batch must contain at least 10,000 points.');
  const gate = Number(p.max_rmse_gate_m || 0);
  if (!Number.isFinite(gate) || gate < 0) errors.push('Max RMSE gate must be zero or positive.');
  return errors;
}

function validationForTask(config, task) {
  const errors=task==='registration'?basicRegistrationValidation(config):task==='period'?basicPeriodValidation(config):basicCompareValidation(config);
  if (!errors.length && task!=='compare') {
    try { const m=assess(task==='period'?config.inputs.point_cloud:config.inputs.target_point_cloud,config.parameters,os.freemem(),task);if(m.engine!=='GLOBAL'&&!fileExists(getResourcePath('vendor','stream','las_stream.exe')))throw new Error('Bundled LAS streaming helper missing. Build via GitHub Actions.');if(m.engine==='LARGE'&&config.parameters.save_checkpoint)throw new Error('Checkpoint is GLOBAL only.'); }
    catch(e){errors.push(e.message);}
  }
  return errors;
}
function scriptForTask(task) {
  if (task === 'registration') return 'registration_pipeline.R';
  if (task === 'period') return 'period_pipeline.R';
  return 'compare_pipeline.R';
}

function manifestPath(folder) { return path.join(folder || '', 'period_manifest.json'); }
function readManifest(folder) {
  const file = manifestPath(folder);
  if (!fileExists(file)) throw new Error(`period_manifest.json not found in: ${folder}`);
  return JSON.parse(fs.readFileSync(file, 'utf8'));
}
function basicCompareValidation(config) {
  const errors = [];
  if (!config || typeof config !== 'object') return ['Invalid comparison configuration.'];
  const i = config.inputs || {};
  for (const [key,label] of [['prev_package','Previous period package'],['curr_package','Current period package']]) {
    if (!i[key] || !fs.existsSync(i[key]) || !fs.statSync(i[key]).isDirectory()) errors.push(`${label} must be a folder produced by Process One Period.`);
    else if (!fileExists(manifestPath(i[key]))) errors.push(`${label} does not contain period_manifest.json.`);
  }
  if (i.prev_package && i.curr_package && path.resolve(i.prev_package) === path.resolve(i.curr_package)) errors.push('PREV and CURR packages must be different.');
  if (!i.output_root) errors.push('Select a comparison output folder.');
  const tol=Number(config.parameters?.xy_tolerance_m??0.05);if(!Number.isFinite(tol)||tol<0)errors.push('XY tolerance must be non-negative.');
  if (!errors.length) {
    try {
      const a = readManifest(i.prev_package); const b = readManifest(i.curr_package);
      if (!validPeriod(a.period_code) || !validPeriod(b.period_code)) errors.push('Invalid period code in manifest.');
      if (String(a.period_code).toUpperCase() === String(b.period_code).toUpperCase()) errors.push('PREV and CURR period codes must differ.');
    } catch (e) { errors.push(e.message); }
  }
  return errors;
}

function createTaskRunConfig(config, task) {
  const timestamp = new Date().toISOString().replace(/[:.]/g, '-');
  const outputRoot = path.resolve(config.inputs.output_root);
  fs.mkdirSync(outputRoot, { recursive: true });
  let prefix;
  if (task === 'registration') {
    const target = String(config.parameters.target_period_code || 'TGT').trim().toUpperCase().replace(/[^A-Z0-9]/g,'').slice(0,3) || 'TGT';
    const master = String(config.parameters.master_period_code || 'MST').trim().toUpperCase().replace(/[^A-Z0-9]/g,'').slice(0,3) || 'MST';
    prefix = `registration_${target}_to_${master}`;
  } else if (task === 'period') {
    const code = String(config.parameters.period_code || 'PX').trim().toUpperCase().replace(/[^A-Z0-9]/g,'').slice(0,3) || 'PX';
    prefix = `period_${code}`;
  } else {
    let prev = 'PRE', curr = 'CUR';
    try { prev = String(readManifest(config.inputs.prev_package).period_code || prev).toUpperCase(); } catch {}
    try { curr = String(readManifest(config.inputs.curr_package).period_code || curr).toUpperCase(); } catch {}
    prefix = `compare_${prev}_${curr}`;
  }
  const runDir = path.join(outputRoot, `${prefix}_${timestamp}`);
  fs.mkdirSync(runDir, { recursive: true });
  const completeConfig = { ...config, task, app: { name: APP_NAME, publisher: PUBLISHER, version: app.getVersion(), created_at: new Date().toISOString(), run_dir: runDir } };
  const configPath = path.join(runDir, 'run_config.json');
  fs.writeFileSync(configPath, JSON.stringify(completeConfig, null, 2), 'utf8');
  return { runDir, configPath };
}

function parseEventLine(line) {
  const marker = 'APP_EVENT:'; const idx = line.indexOf(marker);
  if (idx < 0) return null;
  try { return JSON.parse(line.slice(idx + marker.length).trim()); }
  catch { return { type: 'log', level: 'warning', message: `Could not parse R event: ${line}` }; }
}
function getBackendScriptPath(scriptName) {
  const candidates = app.isPackaged
    ? [path.join(process.resourcesPath, 'r', scriptName), path.join(process.resourcesPath, 'app.asar.unpacked', 'r', scriptName)]
    : [path.join(__dirname, '..', 'r', scriptName)];
  for (const candidate of candidates) if (fs.existsSync(candidate)) return candidate;
  return { missing: true, candidates };
}
function clearHeartbeat() { if (heartbeatTimer) clearInterval(heartbeatTimer); heartbeatTimer = null; }

function runRProcess({ rscriptPath, scriptName, args = [], modeName }) {
  return new Promise((resolve, reject) => {
    if (activeProcess) return reject(new Error('An R process is already running.'));
    const resolvedScript = getBackendScriptPath(scriptName);
    if (typeof resolvedScript !== 'string') return reject(new Error(`Backend script not found. Searched: ${resolvedScript.candidates.join(' | ')}`));
    const child = spawn(rscriptPath, [resolvedScript, ...args], {
      windowsHide: true, shell: false,
      env: { ...process.env, LIDR_AVAILABLE_RAM_BYTES:String(os.freemem()), LIDR_STREAM_EXE:getResourcePath('vendor','stream','las_stream.exe'), R_DEFAULT_PACKAGES: process.env.R_DEFAULT_PACKAGES || 'datasets,utils,grDevices,graphics,stats,methods' }
    });
    const startedAt = Date.now(); let lastOutputAt = startedAt; let lastStructuredError = ''; const rawStderr = [];
    const cfgFile=args[1]; const runFolder=args[0]==='run'||args[0]==='resume'?path.dirname(cfgFile):null;
    const rawLog=runFolder?path.join(runFolder,'process_console.log'):null;
    let gotResult=false;
    const record=(state,extra={})=>{if(runFolder)try{fs.writeFileSync(path.join(runFolder,'run_state.json'),JSON.stringify({state,updated_at:new Date().toISOString(),...extra},null,2))}catch(e){emitToRenderer({type:'log',level:'warning',message:'Could not save run state: '+e.message})}};
    record('RUNNING');
    child.once('spawn',()=>{if(rawLog)try{fs.appendFileSync(rawLog,`\n--- ${modeName} ${new Date().toISOString()} ---\n`)}catch{};});
    activeProcess = child; activeRun = { modeName, pid: child.pid, startedAt };
    emitToRenderer({ type:'process', status:'started', mode:modeName, pid:child.pid, startedAt:new Date(startedAt).toISOString() });
    clearHeartbeat();
    heartbeatTimer = setInterval(() => {
      if (!activeProcess || activeProcess.pid !== child.pid) return;
      const now = Date.now();
      emitToRenderer({ type:'heartbeat', pid:child.pid, mode:modeName, elapsed_seconds:Math.floor((now-startedAt)/1000), idle_seconds:Math.floor((now-lastOutputAt)/1000), timestamp:new Date(now).toISOString() });
    }, 2000);
    const stdoutLines = readline.createInterface({ input: child.stdout });
    const stderrLines = readline.createInterface({ input: child.stderr });
    stdoutLines.on('line', (line) => {
      lastOutputAt = Date.now(); if(rawLog)try{fs.appendFileSync(rawLog,line+'\n')}catch{}; const event = parseEventLine(line);
      if(event?.type==='result'&&event.status==='success')gotResult=true;
      if (event?.type === 'fatal' && event.message) lastStructuredError = event.message;
      if (event) emitToRenderer(event); else if (line.trim()) emitToRenderer({ type:'log', level:'info', message:line, source:'stdout' });
    });
    stderrLines.on('line', (line) => {
      lastOutputAt = Date.now(); rawStderr.push(line); if(rawStderr.length>100)rawStderr.shift(); if(rawLog)try{fs.appendFileSync(rawLog,'[stderr] '+line+'\n')}catch{};
      if (line.trim()) emitToRenderer({ type:'log', level:'error', message:line, source:'stderr' });
    });
    child.on('error', (error) => {
      clearHeartbeat(); activeProcess = null; activeRun = null; record('FAILED',{message:error.message});
      emitToRenderer({ type:'process', status:'error', mode:modeName, message:error.message }); reject(error);
    });
    child.on('close', (code, signal) => {
      const wasCancelled=Boolean(child.cancelRequested);
      const success=code===0&&(!runFolder||gotResult);
      clearHeartbeat(); activeProcess = null; activeRun = null; record(wasCancelled?'CANCELLED':success?'COMPLETED':'FAILED',{code,signal});
      emitToRenderer({ type:'process', status:wasCancelled?'cancelled':success?'completed':'failed', mode:modeName, code, signal, elapsed_seconds:Math.floor((Date.now()-startedAt)/1000), stderr:rawStderr.slice(-30).join('\n') });
      if (success||wasCancelled) resolve({ code, signal });
      else reject(new Error(lastStructuredError || rawStderr.slice(-10).join('\n') || `Rscript exited with code ${code}.`));
    });
  });
}

async function selectFile(filters) {
  const result = await dialog.showOpenDialog(mainWindow, { properties:['openFile'], filters });
  return result.canceled ? '' : result.filePaths[0];
}
async function selectFolder() {
  const result = await dialog.showOpenDialog(mainWindow, { properties:['openDirectory','createDirectory'] });
  return result.canceled ? '' : result.filePaths[0];
}

ipcMain.handle('dialog:pointCloud', () => selectFile([{ name:'Point Cloud', extensions:['las','laz'] }]));
ipcMain.handle('dialog:treePoints', () => selectFile([{ name:'Spatial points', extensions:['shp','gpkg','geojson','json'] }]));
ipcMain.handle('dialog:dtm', () => selectFile([{ name:'GeoTIFF DTM', extensions:['tif','tiff'] }]));
ipcMain.handle('dialog:controls', () => selectFile([{ name:'Control Points', extensions:['csv','shp','gpkg','geojson','json'] }]));
ipcMain.handle('dialog:rscript', () => selectFile([{ name:'Rscript', extensions:['exe'] }, { name:'All files', extensions:['*'] }]));
ipcMain.handle('dialog:folder', () => selectFolder());

ipcMain.handle('app:getState', () => ({ version:app.getVersion(), settings:readSettings(), rscriptCandidates:findRscriptCandidates(), packaged:app.isPackaged, activeRun }));
ipcMain.handle('app:saveSettings', (_event, settings) => { writeSettings(settings || {}); return { ok:true }; });
ipcMain.handle('environment:detect', (_event, requestedPath) => {
  const rscriptPath = getRscriptPath(requestedPath);
  return { found:Boolean(rscriptPath), rscriptPath, candidates:findRscriptCandidates(), bundled:rscriptPath ? rscriptPath.includes(path.join('vendor','R')) : false };
});
ipcMain.handle('environment:check', async (_event, requestedPath) => {
  const rscriptPath = getRscriptPath(requestedPath); if (!rscriptPath) throw new Error('Rscript.exe not found.');
  writeSettings({ ...readSettings(), rscriptPath });
  await runRProcess({ rscriptPath, scriptName:'check_environment.R', args:[], modeName:'environment-check' });
  return { ok:true, rscriptPath };
});
ipcMain.handle('environment:installPackages', async (_event, requestedPath) => {
  const rscriptPath = getRscriptPath(requestedPath); if (!rscriptPath) throw new Error('Rscript.exe not found.');
  await runRProcess({ rscriptPath, scriptName:'install_packages.R', args:[], modeName:'package-install' }); return { ok:true };
});

async function validateTask(payload, task) {
  const config = payload?.config; const errors = validationForTask(config, task);
  if (errors.length) return { ok:false, errors };
  const rscriptPath = getRscriptPath(payload?.rscriptPath); if (!rscriptPath) return { ok:false, errors:['Rscript.exe not found.'] };
  const tempDir = fs.mkdtempSync(path.join(os.tmpdir(), `lidr-monitoring-${task}-validate-`));
  const tempConfig = { ...config, task, app:{ name:APP_NAME, publisher:PUBLISHER, version:app.getVersion(), run_dir:tempDir } };
  const configPath = path.join(tempDir, 'validate_config.json'); fs.writeFileSync(configPath, JSON.stringify(tempConfig,null,2),'utf8');
  try {
    await runRProcess({ rscriptPath, scriptName:scriptForTask(task), args:['validate', configPath], modeName:`${task}-validation` });
    return { ok:true, rscriptPath };
  } catch (error) { return { ok:false, errors:[error.message] }; }
  finally { fs.rmSync(tempDir, { recursive:true, force:true }); }
}
async function startTask(payload, task) {
  const config = payload?.config; const errors = validationForTask(config, task);
  if (errors.length) return { ok:false, errors };
  if (activeProcess) return { ok:false, errors:['A process is already running.'] };
  const rscriptPath = getRscriptPath(payload?.rscriptPath); if (!rscriptPath) return { ok:false, errors:['Rscript.exe not found.'] };
  writeSettings({ ...readSettings(), rscriptPath, [`last${task[0].toUpperCase()+task.slice(1)}Config`]:config });
  const run = createTaskRunConfig(config, task);
  if(task!=='compare'){const mem=assess(task==='period'?config.inputs.point_cloud:config.inputs.target_point_cloud,config.parameters,os.freemem(),task);emitToRenderer({type:'log',level:'info',message:`Preflight: ${mem.points.toLocaleString('en-US')} points; engine ${mem.engine}; global reference estimate ${(mem.estimated_bytes/1024**3).toFixed(2)} GiB; available ${(mem.available_bytes/1024**3).toFixed(2)} GiB (informational only; RAM estimate does not block processing).`});}
  emitToRenderer({ type:'run-created', task, runDir:run.runDir, configPath:run.configPath });
  runRProcess({ rscriptPath, scriptName:scriptForTask(task), args:['run', run.configPath], modeName:task })
    .catch((error) => emitToRenderer({ type:'fatal', task, message:error.message, runDir:run.runDir }));
  return { ok:true, runDir:run.runDir, configPath:run.configPath };
}

ipcMain.handle('registration:validate', (_event, payload) => validateTask(payload, 'registration'));
ipcMain.handle('registration:start', (_event, payload) => startTask(payload, 'registration'));
ipcMain.handle('period:validate', (_event, payload) => validateTask(payload, 'period'));
ipcMain.handle('period:start', (_event, payload) => startTask(payload, 'period'));
ipcMain.handle('period:resume', async (_event,payload)=>{
  try {
    if(activeProcess)throw new Error('A process is already running.');
    const folder=path.resolve(payload.folder||''); const configPath=path.join(folder,'run_config.json');
    const config=JSON.parse(fs.readFileSync(configPath,'utf8'));
    const exportOnly=fs.existsSync(path.join(folder,'export_state.rds'));
    if(config.task!=='period'||config.app?.version!==app.getVersion()||path.resolve(config.app?.run_dir||'')!==folder)throw new Error('Select an incomplete period run from this exact application version.');
    if(fs.existsSync(path.join(folder,'period_manifest.json')))throw new Error('This run already has a period manifest. Start a new run instead.');
    const rawMarker=path.join(folder,'work_tiles','raw','tiles.csv');
    if(!exportOnly&&fs.existsSync(rawMarker)){
      const errors=validationForTask(config,'period');if(errors.length)throw new Error(errors.join('\n'));
      const rscriptPath=getRscriptPath(payload.rscriptPath);if(!rscriptPath)throw new Error('Rscript.exe not found.');
      const choice=await dialog.showMessageBox(mainWindow,{type:'warning',buttons:['Cancel','Reuse completed raw tiles'],defaultId:0,cancelId:0,title:'Reuse raw split',message:'Restart processing from the completed raw tile catalog?',detail:'Confirm the source LAS, original inputs, settings and raw tiles are unchanged. Legacy raw tiles have no source content hash. HF3 checks the manifest and each tile header, starts a NEW run folder, and preserves the failed folder. Ground processing restarts at tile 1. Additional free disk space is required.'});
      if(choice.response!==1)throw new Error('Raw tile reuse cancelled.');
      if(activeProcess)throw new Error('A process is already running.');
      const run=createTaskRunConfig({...config,raw_reuse_from:folder},'period');
      emitToRenderer({type:'run-created',task:'period',runDir:run.runDir,configPath:run.configPath});
      runRProcess({rscriptPath,scriptName:'period_pipeline.R',args:['run',run.configPath],modeName:'period'}).catch(e=>emitToRenderer({type:'fatal',task:'period',message:e.message,runDir:run.runDir}));
      return {ok:true,runDir:run.runDir};
    }
    if(!exportOnly){
      if(!fs.existsSync(path.join(folder,'checkpoint','normalized.rds'))||!fs.existsSync(path.join(folder,'checkpoint','identity.rds')))throw new Error('No completed export or normalization checkpoint was found.');
      const errors=validationForTask(config,'period');if(errors.length)throw new Error(errors.join('\n'));
    }
    const rscriptPath=getRscriptPath(payload.rscriptPath);if(!rscriptPath)throw new Error('Rscript.exe not found.');
    emitToRenderer({type:'run-created',task:'period',runDir:folder,configPath});
    runRProcess({rscriptPath,scriptName:'period_pipeline.R',args:['resume',configPath],modeName:'period'}).catch(e=>emitToRenderer({type:'fatal',task:'period',message:e.message,runDir:folder}));
    return {ok:true,runDir:folder};
  }catch(e){return {ok:false,errors:[e.message]};}
});
ipcMain.handle('compare:validate', (_event, payload) => validateTask(payload, 'compare'));
ipcMain.handle('compare:start', (_event, payload) => startTask(payload, 'compare'));
ipcMain.handle('analysis:cancel', async () => {
  if (!activeProcess) return { ok:false, message:'No active process.' };
  const pid = activeProcess.pid; activeProcess.cancelRequested=true; clearHeartbeat();
  if (process.platform === 'win32') spawnSync('taskkill', ['/pid', String(pid), '/T', '/F'], { windowsHide:true });
  else activeProcess.kill('SIGTERM');
  return { ok:true };
});
ipcMain.handle('shell:openPath', async (_event, targetPath) => {
  if (!targetPath || !fs.existsSync(targetPath)) return 'Path not found.'; return shell.openPath(targetPath);
});
ipcMain.handle('shell:showItem', (_event, targetPath) => { if (targetPath && fs.existsSync(targetPath)) shell.showItemInFolder(targetPath); return { ok:true }; });
ipcMain.handle('help:openTutorial', async () => {
  const tutorial = app.isPackaged ? getResourcePath('docs','reference_tutorial.html') : path.join(__dirname,'..','docs','reference_tutorial.html');
  if (!fs.existsSync(tutorial)) throw new Error('User guide not found.'); return shell.openPath(tutorial);
});

app.setName(APP_NAME); app.setAppUserModelId('com.fawaidcorp.lidrmonitoring');
app.whenReady().then(() => { Menu.setApplicationMenu(null); createWindow(); app.on('activate', () => { if (BrowserWindow.getAllWindows().length === 0) createWindow(); }); });
app.on('before-quit', (event) => {
  if (!activeProcess) return; event.preventDefault(); const pid = activeProcess.pid; activeProcess.cancelRequested=true; clearHeartbeat();
  if (process.platform === 'win32') spawnSync('taskkill', ['/pid', String(pid), '/T', '/F'], { windowsHide:true }); else activeProcess.kill('SIGTERM');
  activeProcess = null; app.exit(0);
});
app.on('window-all-closed', () => { if (process.platform !== 'darwin') app.quit(); });
