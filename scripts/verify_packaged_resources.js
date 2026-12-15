const fs = require('node:fs');
const path = require('node:path');
const root = path.resolve(__dirname,'..');
const resources = path.join(root,'dist','win-unpacked','resources');
const requiredScripts = ['registration_pipeline.R','period_pipeline.R','compare_pipeline.R','check_environment.R','install_packages.R','safety_helpers.R','large_common.R','large_period.R'];
function ok(f){try{return fs.statSync(f).isFile()&&fs.statSync(f).size>0}catch{return false}}
let failed=false;
for(const name of requiredScripts){const a=path.join(resources,'r',name),b=path.join(resources,'app.asar.unpacked','r',name);console.log(`${name}: resources/r=${ok(a)?'OK':'MISSING'} | app.asar.unpacked/r=${ok(b)?'OK':'MISSING'}`);if(!ok(a)&&!ok(b))failed=true}
const tutorial=path.join(resources,'docs','reference_tutorial.html');console.log(`Tutorial: ${ok(tutorial)?'OK':'MISSING'}`);if(!ok(tutorial))failed=true;
const vendorR=path.join(resources,'vendor','R','bin','Rscript.exe');if(ok(path.join(root,'vendor','R','bin','Rscript.exe'))){console.log(`Bundled Rscript: ${ok(vendorR)?'OK':'MISSING'}`);if(!ok(vendorR))failed=true}else console.log('Bundled R: not requested for this build.');
const stream=path.join(resources,'vendor','stream','las_stream.exe');if(!ok(stream)){console.error('Bundled LAS streaming executable missing.');failed=true;}else{const r=require('node:child_process').spawnSync(stream,['check'],{encoding:'utf8',windowsHide:true});if(r.status!==0){console.error('Packaged streaming helper could not start:',r.stderr||r.error||r.stdout);failed=true;}else console.log(r.stdout.trim());}
if(failed){console.error('Packaged resources verification FAILED.');process.exit(1)}console.log('Packaged resources verification PASSED.');
