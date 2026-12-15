const fs = require('node:fs');
const os = require('node:os');
const MAX_POINTS = 2147483647n;
function readLasHeader(file) {
  const fd = fs.openSync(file, 'r');
  try {
    const h = Buffer.alloc(375); const n = fs.readSync(fd,h,0,h.length,0);
    if (n < 227 || h.toString('ascii',0,4) !== 'LASF') throw new Error('Invalid or truncated LAS/LAZ header.');
    const major=h[24], minor=h[25], headerSize=h.readUInt16LE(94), pointOffset=h.readUInt32LE(96);
    if (major !== 1 || minor > 4 || headerSize < 227 || pointOffset < headerSize || pointOffset > fs.fstatSync(fd).size) throw new Error('Invalid LAS version or header offsets.');
    const legacy=BigInt(h.readUInt32LE(107));
    if (minor===4 && (n<375 || headerSize<375)) throw new Error('Truncated LAS 1.4 header.');
    const extended=minor===4 ? h.readBigUInt64LE(247) : 0n;
    const points=extended || legacy;
    const recordLength=h.readUInt16LE(105);
    const xmin=h.readDoubleLE(187), xmax=h.readDoubleLE(179), ymin=h.readDoubleLE(203), ymax=h.readDoubleLE(195);
    if (points===0n || recordLength<20 || ![xmin,xmax,ymin,ymax].every(Number.isFinite) || xmax<xmin || ymax<ymin) throw new Error('Invalid point count, record length or XY bounds.');
    return {points, recordLength, xmin,xmax,ymin,ymax};
  } finally {fs.closeSync(fd);}
}
function assess(file, params={}, freeBytes=os.freemem(), task='period') {
  const h=readLasHeader(file);
  if(h.points>BigInt(Number.MAX_SAFE_INTEGER)) throw new Error('Point count exceeds exact numeric range.');
  const requested=String(params.processing_mode||'GLOBAL').toUpperCase();
  if(task==='period'&&!['AUTO','GLOBAL','LARGE'].includes(requested))throw new Error('Invalid engine.');
  const engine=task==='registration'?'STREAM':requested==='AUTO'?(h.points>MAX_POINTS||Number(h.points)>Number(params.standard_max_points||10000000)?'LARGE':'GLOBAL'):requested;
  if(engine==='GLOBAL'&&h.points>MAX_POINTS) throw new Error(`Input contains ${h.points.toString()} points. Global engine supports at most ${MAX_POINTS} points; select LARGE for disk-backed processing.`);
  const n=Number(h.points); const w=h.xmax-h.xmin, height=h.ymax-h.ymin;
  const cells=r=> (Math.ceil(w/r)+2)*(Math.ceil(height/r)+2);
  let grids=0;
  if(task==='period') {
    grids=cells(1)+cells(Number(params.dtm_resolution_m)||0.5);
    if(params.create_nchm!==false) grids+=cells(Number(params.chm_resolution_m)||0.1);
  }
  const estimated=n*Math.max(256,h.recordLength*8)+grids*32+512*1024**2;
  const budget=freeBytes*0.70;
  // Resource estimates are informational only. Never reject a valid header on estimated RAM.
  return {points:n, engine, estimated_bytes:estimated, available_bytes:freeBytes, budget_bytes:budget};
}
module.exports={readLasHeader,assess,MAX_POINTS};
