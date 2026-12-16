# Disk-backed spatial tile engine. Each raw point belongs to exactly one half-open core.
# Buffer is used for neighborhood processing only, never exported twice.
large_parameters <- function(p) {
  mode <- toupper(as.character(p$processing_mode %||% 'LARGE'))
  tile <- as_num(p$spatial_tile_m,50); halo <- as_num(p$spatial_halo_m,20)
  cap <- as_num(p$max_window_points,10000000); standard <- as_num(p$standard_max_points,10000000)
  batch <- as_num(p$stream_batch_points,500000)
  if(!mode%in%c('AUTO','GLOBAL','LARGE'))stop_run('Invalid processing mode.')
  if(tile<=0||tile!=floor(tile)||halo<=0||halo>=tile||halo<as_num(p$buffer_radius_m,2))stop_run('Tile must be a positive integer in metres; tree radius <= halo < tile size.')
  if(cap<1000||cap>100000000||cap!=floor(cap)||standard<1000||standard>100000000||standard!=floor(standard)||batch<1||batch>2000000||batch!=floor(batch))stop_run('Invalid point limits: window and AUTO limit 1,000–100,000,000; batch 1–2,000,000.')
  seam<-as_num(p$seam_tolerance_m,.10); if(seam<=0)stop_run('Seam tolerance must be positive.')
  list(mode=mode,tile=tile,halo=halo,cap=cap,standard=standard,batch=batch,seam=seam)
}
large_period <- function(PERIOD,idf,peer_field,tm,buffer_m,min_veg,dtm_res,train_frac,seed,min_ground,max_ground,chunk,input_n,lp) {
  tile<-lp$tile; halo<-lp$halo; cap<-lp$cap; chm_res<-as_num(p$chm_resolution_m,.1)
  if(tm=='CSF_TIN' && abs(tile/dtm_res-round(tile/dtm_res))>1e-7)stop_run('Tile size must be a multiple of DTM resolution.')
  if(as_bool(p$create_nchm,TRUE)&&abs(tile/chm_res-round(tile/chm_res))>1e-7)stop_run('Tile size must be a multiple of nCHM resolution.')
  # guard against unreasonable raster sizes per tile
  if((tile/dtm_res)^2>1e7||(as_bool(p$create_nchm,TRUE)&&(tile/chm_res)^2>1e7))stop_run('Raster window too large. Reduce tile size, retain scientific DTM resolution.')
  las_crs<-inspect_stream(inputs$point_cloud)$crs; epsg<-as_int(p$fallback_epsg,0L); if(is.na(las_crs)&&epsg>0)las_crs<-st_crs(epsg)
  require_metric_crs(las_crs,'LAS CRS (supply correct fallback EPSG if missing)')
  set_crs<-function(las) {if(is.na(st_crs(las)))st_crs(las)<-las_crs; if(!isTRUE(st_crs(las)==las_crs))stop_run('Tile CRS differs from input CRS.'); las}
  trees<-st_read(inputs$tree_points,quiet=TRUE); if(!idf%in%names(trees))stop_run('TREE_ID field not found: ',idf)
  if(!nrow(trees)||!all(as.character(st_geometry_type(trees))=='POINT')||any(st_is_empty(trees)))stop_run('Tree geometries must be non-empty POINTs.')
  trees$tree_id<-valid_ids(trees[[idf]])
  if(nzchar(peer_field)&&!peer_field%in%names(trees))stop_run('Peer field not found.')
  trees<-st_transform(trees,las_crs); coords<-st_coordinates(trees); if(nrow(coords)!=nrow(trees)||any(!is.finite(coords[,1:2])))stop_run('TREE_ID coordinates are not one-to-one.')
  pos<-as.character(p$positioning_quality %||% 'UNKNOWN'); master<-trimws(as.character(p$master_period_code %||% '')); write_log('INFO',paste('XY confirmed; positioning:',pos,'master:',master))
  ext_dtm<-NULL; if(tm=='EXTERNAL_DTM'){ext_dtm<-rast(inputs$external_dtm);ensure_dtm_crs(ext_dtm,las_crs);if(nlyr(ext_dtm)!=1)stop_run('External DTM must contain one band.')}
  scratch<-file.path(run_dir,'work_tiles'); if(dir.exists(scratch))stop_run('Scratch folder already exists. Start a new run.');dir.create(scratch)
  exact_dir<-file.path(scratch,'exact_heights');dir.create(exact_dir);seam_dir<-file.path(scratch,'terrain_overlap');dir.create(seam_dir)
  raw_dir<-file.path(scratch,'raw'); norm_dir<-file.path(run_dir,'normalized_tiles'); dir.create(norm_dir)
  dtm_tiles<-file.path(scratch,'dtm'); chm_tiles<-file.path(scratch,'chm'); dir.create(dtm_tiles); dir.create(chm_tiles)
  set_stage('load','Stream LAS/LAZ into disk tiles',5); write_log('INFO',sprintf('LARGE mode | header %.0f points | tile %.0f m | halo %.1f m | cap %.0f points',input_n,tile,halo,cap))
  write_log('INFO','Raw LAS tiles are uncompressed. Ensure adequate disk space for raw, exact metric intermediates and output. No downsampling.')
  reuse <- cfg$raw_reuse_from %||% ''
  if(nzchar(reuse)) {
    write_log('INFO','Reusing operator-confirmed completed raw split; legacy source has no content hash.')
    old_split<-large_reuse_index(reuse,cfg,tile,input_n);raw_dir<-old_split$raw;ix<-old_split$index
    write_log('INFO',sprintf('Reused raw split: %.0f points across %d tiles.',input_n,nrow(ix)))
  } else {
    stream_call(c('split',inputs$point_cloud,raw_dir,'--tile',stream_count_arg(tile),'--batch',stream_count_arg(lp$batch),'--limit',stream_count_arg(cap)))
    ix<-read.csv(file.path(raw_dir,'tiles.csv'),colClasses=c('numeric','numeric','numeric','character'),stringsAsFactors=FALSE)
  }
  if(!nrow(ix)||sum(ix$n)!=input_n||anyDuplicated(paste(ix$ix,ix$iy)))stop_run('Invalid raw tile manifest.')
  ix$path<-file.path(raw_dir,ix$file); ix$key<-paste(ix$ix,ix$iy,sep=':'); if(!all(file.exists(ix$path)))stop_run('Raw tile missing.')
  lookup<-setNames(seq_len(nrow(ix)),ix$key)
  neighbors<-function(x,y,margin=halo) { d<-ceiling(margin/tile); k<-expand.grid(x=x+seq(-d,d),y=y+seq(-d,d)); unname(na.omit(lookup[paste(k$x,k$y,sep=':')])) }
  for(j in seq_len(nrow(ix))) { ids<-neighbors(ix$ix[j],ix$iy[j]); if(sum(ix$n[ids])>cap)stop_run('Upper bound buffered tile ',ix$key[j],' = ',format(sum(ix$n[ids]),scientific=FALSE),' points; exceeds cap ',format(cap,scientific=FALSE),'. Reduce tile size or increase the window cap if memory permits. No points were discarded.') }
  # Read only bounded local files and a rectangular ROI, not the original massive file.
  read_window<-function(paths,x0,y0,x1,y1,margin) {
    if(!length(paths))return(NULL)
    # Tiny padding protects floating boundary points from reader clipping; exact core ownership is below.
    f<-sprintf('-inside %.10f %.10f %.10f %.10f',x0-margin-1e-7,y0-margin-1e-7,x1+margin+1e-7,y1+margin+1e-7)
    las<-readLAS(paths,select='xyzc',filter=f); if(is.null(las)||npoints(las)==0)return(NULL)
    if(as.numeric(npoints(las))>cap)stop_run('Window exceeds cap.')
    large_clean_las(set_crs(las))
  }
  core<-function(las,x0,y0,x1,y1)filter_poi(las,X>=x0 & X<x1 & Y>=y0 & Y<y1)
  template<-function(x0,y0,x1,y1,r)rast(xmin=x0,xmax=x1,ymin=y0,ymax=y1,resolution=r,crs=las_crs$wkt)
  count<-function(las)if(is.null(las))0 else as.numeric(npoints(las))
  # Pool held-out core residuals, not median-of-tile NMADs. Each tile trains on buffered ground.
  # Bounded per-tile sample quota prevents storing a billion residuals. Record coverage separately.
  sample_budget<-if(max_ground>0)max_ground else 200000;quota<-max(3L,as.integer(floor(sample_budget/nrow(ix))));write_log('INFO',paste('Holdout sample target:',sample_budget,'| per tile quota:',quota,'| minimum 3 per eligible tile.'))
  qc_samples<-vector('list',nrow(ix)); tile_stats<-vector('list',nrow(ix)); norm_paths<-rep('',nrow(ix)); exact_paths<-rep('',nrow(ix)); overlap_paths<-rep('',nrow(ix)); dtm_paths<-character(); chm_paths<-character()
  density_sum<-0; density_cells<-0; ground_count<-0; cleaned_count<-0; normalized_count<-0
  set_stage('ground','Buffered tile: QC / CSF / DTM / normalization',12)
  write_log('INFO','LARGE uses local SOR, CSF and TIN with halo; it is not equivalent to GLOBAL by assumption.')
  write_log('INFO','HF3 working LAS: XYZ/Classification; consistent header; CSF uses all points (photogrammetric cloud).')
  for(j in seq_len(nrow(ix))) {
    x0<-ix$ix[j]*tile; y0<-ix$iy[j]*tile; x1<-x0+tile; y1<-y0+tile; label<-sprintf('Tile %d/%d [%s]',j,nrow(ix),ix$key[j]); ids<-neighbors(ix$ix[j],ix$iy[j]);
    write_log('INFO',paste(label,'read buffered LAS')); g<-read_window(ix$path[ids],x0,y0,x1,y1,halo); if(is.null(g)||count(core(g,x0,y0,x1,y1))!=ix$n[j])stop_run(label,': core count differs from manifest.')
    if(as_bool(p$remove_duplicates,TRUE)){write_log('INFO',paste(label,'duplicate QC'));g<-filter_duplicates(g)}
    if(as_bool(p$run_noise_filter,TRUE)){write_log('INFO',paste(label,'SOR'));g<-classify_noise(g,sor(k=as_int(p$sor_k,10L),m=as_num(p$sor_m,3)));g<-filter_poi(g,Classification!=18L)}
    if(count(g)==0)stop_run(label,': window empty after QC.')
    gcore<-core(g,x0,y0,x1,y1); nc<-count(gcore); cleaned_count<-cleaned_count+nc
    if(nc==0){tile_stats[[j]]<-data.frame(tile=ix$key[j],input=ix$n[j],cleaned=0,ground=0,normalized=0,qc_n=0,qc_test=0);write_log('WARNING',paste(label,'core empty after QC'));rm(g,gcore);gc(FALSE);next}
    dens<-rasterize_density(gcore,res=1,pkg='terra'); ds<-as.numeric(terra::global(dens,'sum',na.rm=TRUE)[1,1]); dn<-as.numeric(terra::global(!is.na(dens),'sum',na.rm=TRUE)[1,1]); density_sum<-density_sum+ds; density_cells<-density_cells+dn
    rm(gcore,dens);write_log('INFO',paste(label,'CSF ground'));g<-classify_ground(g,csf(cloth_resolution=as_num(p$csf_cloth_resolution,.5),class_threshold=as_num(p$csf_class_threshold,.3),rigidness=as_int(p$csf_rigidness,2L)),last_returns=FALSE)
    gcore<-core(g,x0,y0,x1,y1); ng<-sum(gcore$Classification==2L,na.rm=TRUE);ground_count<-ground_count+ng
    # DTM layout spans full buffered window for edge context, anchored on grid at 0.
    if(tm=='CSF_TIN') {
      if(sum(g$Classification==2L,na.rm=TRUE)<3)stop_run(label,': insufficient ground. Increase halo or use a validated external DTM.')
      write_log('INFO',paste(label,'TIN terrain')); pad<-ceiling(halo/dtm_res)*dtm_res; lay<-template(x0-pad,y0-pad,x1+pad,y1+pad,dtm_res)
      dtm<-rasterize_terrain(g,res=lay,algorithm=tin(),pkg='terra'); dtm_core<-crop(dtm,ext(x0,x1,y0,y1),snap='near'); dpath<-file.path(dtm_tiles,paste0('dtm_',j,'.tif'));writeRaster(dtm_core,dpath,overwrite=TRUE,datatype='FLT8S');dtm_paths<-c(dtm_paths,dpath);ov<-file.path(seam_dir,paste0('overlap_',j,'.tif'));writeRaster(dtm,ov,overwrite=TRUE,datatype='FLT8S');overlap_paths[j]<-ov;rm(dtm_core)
    }else{dtm<-crop(ext_dtm,ext(x0-halo,x1+halo,y0-halo,y1+halo),snap='out')}
    # Sample hold-out within the core, fit TIN without those exact points.
    write_log('INFO',paste(label,'terrain QC')); gi<-which(g$Classification==2L); ci<-gi[g$X[gi]>=x0&g$X[gi]<x1&g$Y[gi]>=y0&g$Y[gi]<y1]; residual<-numeric();ntest<-0L
    if(length(ci)>=max(3,min_ground)){
      set.seed(seed+j); take<-min(length(ci),quota,max(3L,floor((1-train_frac)*length(ci)))); test<-sample(ci,take);ntest<-length(test)
      te<-cbind(g$X[test],g$Y[test]); tz<-g$Z[test]
      if(tm=='CSF_TIN'){
        train<-setdiff(gi,test); if(length(train)>sample_budget)train<-sample(train,sample_budget)
        if(length(train)>=3){tr<-LAS(data.frame(X=g$X[train],Y=g$Y[train],Z=g$Z[train],Classification=2L));st_crs(tr)<-las_crs
          dt<-tryCatch(rasterize_terrain(tr,res=lay,algorithm=tin(),pkg='terra'),error=function(e){write_log('WARNING',paste(label,'hold-out failed:',conditionMessage(e)));NULL})
          if(!is.null(dt))residual<-tz-terra::extract(dt,te)[,1];rm(tr,dt)
        }
      }else residual<-tz-terra::extract(dtm,te)[,1]
    }
    qc_samples[[j]]<-residual[is.finite(residual)]; rm(g); gc(FALSE)
    # Fail explicitly on uncovered terrain; do not silently interpret missing coverage as canopy loss.
    write_log('INFO',paste(label,'normalization')); for(s in seq.int(1,nc,by=500000)){e<-min(nc,s+499999); zz<-terra::extract(dtm,cbind(gcore$X[s:e],gcore$Y[s:e]))[,1];if(any(!is.finite(zz)))stop_run(label,': DTM does not cover all core points. Review terrain and halo.')}
    nlas<-normalize_height(gcore,dtm,add_lasattribute=FALSE); write_log('INFO',paste(label,'normalization complete')); if(count(nlas)!=nc)stop_run(label,': point count changed during normalization.'); nlas<-filter_poi(nlas,Z>=as_num(p$min_normalized_z_m,-.1)); nn<-count(nlas);normalized_count<-normalized_count+nn
    if(nn>0){
      write_log('INFO',paste(label,'save exact normalized metrics intermediate'));exact<-file.path(exact_dir,paste0('tile_',j,'.rds'));saveRDS(data.frame(X=nlas$X,Y=nlas$Y,Z=nlas$Z),exact,compress=FALSE);exact_paths[j]<-exact
      if(as_bool(p$save_normalized_laz,TRUE)){path<-file.path(norm_dir,paste0('tile_',ix$ix[j],'_',ix$iy[j],'.laz'));write_log('INFO',paste(label,'write normalized LAZ with clean header')); export_las<-large_clean_las(nlas);writeLAS(export_las,path);rm(export_las);if(read_header_count(path,FALSE)!=nn)stop_run(label,': normalized LAZ count mismatch.');norm_paths[j]<-path}
      if(as_bool(p$create_nchm,TRUE)){chm<-rasterize_canopy(nlas,res=template(x0,y0,x1,y1,chm_res),algorithm=p2r(),pkg='terra');cp<-file.path(chm_tiles,paste0('chm_',j,'.tif'));writeRaster(chm,cp,overwrite=TRUE);chm_paths<-c(chm_paths,cp);rm(chm)}
    }
    tile_stats[[j]]<-data.frame(tile=ix$key[j],input=ix$n[j],cleaned=nc,ground=ng,normalized=nn,qc_n=length(qc_samples[[j]]),qc_test=ntest);write_log('INFO',paste(label,'complete: core',format(nc,big.mark=','),'normalized',format(nn,big.mark=',')));progress_event('ground',label,12+50*j/nrow(ix),label);rm(gcore,nlas,dtm);gc(FALSE)
  }
  if(!normalized_count)stop_run('All normalized tiles are empty.');write_log('INFO',sprintf('Counts: input %.0f | cleaned %.0f | normalized %.0f',input_n,cleaned_count,normalized_count))
  stats<-bind_rows(tile_stats);tile_qc_csv<-file.path(qc_dir,'tile_qc.csv');write.csv(stats,tile_qc_csv,row.names=FALSE)
  if(sum(stats$input)!=input_n||sum(stats$normalized)!=normalized_count)stop_run('Core point accounting mismatch.')
  r<-unlist(qc_samples,use.names=FALSE);med<-if(length(r))median(r)else NA_real_;r0<-r-med
  qc_coverage<-sum(stats$ground[stats$qc_n>0])/max(1,ground_count)
  # Require QC coverage across all ground-bearing tiles, not just an apparently good subset.
  qc_valid<-length(r)>=min_ground && all(stats$qc_n[stats$ground>0]>0) && sum(stats$qc_test)==sum(stats$qc_n)
  # Compare independent terrain surfaces at the same raster cell centres in the halo overlap.
  # This is a continuity diagnostic, not a validation of absolute terrain accuracy.
  seam_rows<-list();seam_ok<-TRUE;seam_qc_csv<-''
  if(tm=='CSF_TIN'){
    for(j in which(nzchar(overlap_paths))){
      for(d in list(c(1,0),c(0,1),c(1,1),c(1,-1))){
        k<-unname(lookup[paste(ix$ix[j]+d[1],ix$iy[j]+d[2],sep=':')]);if(is.na(k)||!nzchar(overlap_paths[k]))next
        aa<-rast(overlap_paths[j]);bb<-rast(overlap_paths[k]);ee<-tryCatch(terra::intersect(ext(aa),ext(bb)),error=function(e)NULL);
        if(is.null(ee)){va<-numeric();vb<-numeric()}else{a0<-crop(aa,ee,snap='near');b0<-crop(bb,ee,snap='near');if(!isTRUE(compareGeom(a0,b0,stopOnError=FALSE)))stop_run('DTM overlap grids are not aligned.');va<-values(a0,mat=FALSE);vb<-values(b0,mat=FALSE)};delta<-va-vb;delta<-delta[is.finite(delta)];n<-length(delta);p95<-if(n)as.numeric(quantile(abs(delta),.95,names=FALSE))else NA_real_;ok<-n>0&&is.finite(p95)&&p95<=lp$seam
        seam_rows[[length(seam_rows)+1L]]<-data.frame(tile_a=ix$key[j],tile_b=ix$key[k],n_joint=n,overlap_cells=length(va),p95_abs_m=p95,rmse_m=if(n)sqrt(mean(delta^2))else NA_real_,max_abs_m=if(n)max(abs(delta))else NA_real_,tolerance_m=lp$seam,pass=ok);seam_ok<-seam_ok&&ok
      }
    }
    seam_qc_csv<-file.path(qc_dir,'terrain_seam_qc.csv');ss<-if(length(seam_rows))bind_rows(seam_rows)else data.frame(tile_a=character(),tile_b=character(),n_joint=numeric(),overlap_cells=numeric(),p95_abs_m=numeric(),rmse_m=numeric(),max_abs_m=numeric(),tolerance_m=numeric(),pass=logical());write.csv(ss,seam_qc_csv,row.names=FALSE)
    if(!seam_ok)write_log('WARNING','Terrain seam QC failed or was unavailable for a neighboring pair. Terrain NMAD withheld; Compare requires RECHECK.')
    qc_valid<-qc_valid&&seam_ok
  }
  write_log('INFO',paste('Terrain holdout samples:',length(r),'ground QC coverage:',round(qc_coverage*100,2),'%'));if(!qc_valid)write_log('WARNING','Incomplete terrain QC; uncertainty unavailable (comparison requires review).')
  tq<-data.frame(n_ground=ground_count,n_used=length(r),n_test=sum(stats$qc_test),n_valid=length(r),coverage=if(sum(stats$qc_test)>0)length(r)/sum(stats$qc_test)else NA_real_,rmse_raw=if(length(r))sqrt(mean(r^2))else NA_real_,rmse=if(qc_valid)sqrt(mean(r0^2))else NA_real_,median=med,nmad=if(qc_valid)1.4826*median(abs(r0))else NA_real_,p95_abs=if(qc_valid)as.numeric(quantile(abs(r0),.95))else NA_real_,method=if(tm=='CSF_TIN')'TILED_HOLDOUT_CSF'else'TILED_GROUND_VS_EXTERNAL',ground_qc_coverage=qc_coverage,seam_pass=if(tm=='CSF_TIN')seam_ok else NA)
  terrain_qc_csv<-file.path(qc_dir,paste0('terrain_qc_',PERIOD,'.csv'));write.csv(tq,terrain_qc_csv,row.names=FALSE)
  mosaic<-function(paths,name){if(!length(paths))return(''); f<-file.path(run_dir,name); rr<-if(length(paths)==1)rast(paths[1])else terra::vrt(paths);writeRaster(rr,f,overwrite=TRUE,wopt=list(datatype='FLT8S',gdal=c('COMPRESS=DEFLATE','BIGTIFF=YES','TILED=YES')));f}
  set_stage('terrain_qc','Terrain QC & raster export',64);dtm_generated<-tm=='CSF_TIN';dtm_path<-if(dtm_generated)mosaic(dtm_paths,paste0('DTM_',PERIOD,'.tif'))else inputs$external_dtm;chm_path<-mosaic(chm_paths,paste0('nCHM_',PERIOD,'.tif'))
  # Catalog of normalized non-overlapping cores; every TREE_ID is measured once with full circle.
  # Use explicit manifest neighbors to bound the read even on huge collections.
  set_stage('metrics','P95 per TREE_ID from exact normalized tile catalog',66)
  groups<-split(seq_len(nrow(coords)),paste(floor(coords[,1]/tile),floor(coords[,2]/tile),sep=':')); out<-vector('list',length(groups)); kk<-0L;done<-0
  for(key in names(groups)){
    kk<-kk+1L; ti<-groups[[key]]; xy<-as.numeric(strsplit(key,':',fixed=TRUE)[[1]]); x0<-xy[1]*tile;y0<-xy[2]*tile;ids<-neighbors(xy[1],xy[2],buffer_m);paths<-exact_paths[ids];paths<-paths[nzchar(paths)]
    if(sum(ix$n[ids])>cap)stop_run('Metric window exceeds cap: ',key)
    win<-if(length(paths))bind_rows(lapply(paths,function(f){d<-readRDS(f);d[d$X>=x0-buffer_m & d$X<=x0+tile+buffer_m & d$Y>=y0-buffer_m & d$Y<=y0+tile+buffer_m,,drop=FALSE]}))else data.frame(X=numeric(),Y=numeric(),Z=numeric())
    if(nrow(win)>cap)stop_run('Metric window exceeds cap.');win<-win[order(win$X),,drop=FALSE]
    lo<-findInterval(coords[ti,1]-buffer_m,win$X,left.open=TRUE)+1L;hi<-findInterval(coords[ti,1]+buffer_m,win$X)
    mm<-lapply(seq_along(ti),function(jj){k<-ti[jj];if(lo[jj]>hi[jj])return(metrics_one_z(numeric(),min_veg));rr<-seq.int(lo[jj],hi[jj]);rr<-rr[(win$X[rr]-coords[k,1])^2+(win$Y[rr]-coords[k,2])^2<=buffer_m^2];metrics_one_z(win$Z[rr],min_veg)})
    out[[kk]]<-bind_cols(data.frame(row_id=ti),bind_rows(mm));done<-done+length(ti);write_log('INFO',sprintf('Metric tile %d/%d | TREE_ID %d/%d',kk,length(groups),done,nrow(coords)));progress_event('metrics','P95 & support',66+22*done/nrow(coords));rm(win,mm);gc(FALSE)
  }
  met<-bind_rows(out);met<-met[order(met$row_id),,drop=FALSE];if(!identical(as.integer(met$row_id),seq_len(nrow(trees))))stop_run('Incomplete TREE_ID metrics.');met$row_id<-NULL
  norm_manifest<-file.path(norm_dir,'tiles.csv');write.csv(data.frame(tile=ix$key[nzchar(norm_paths)],file=basename(norm_paths[nzchar(norm_paths)]),n=stats$normalized[nzchar(norm_paths)]),norm_manifest,row.names=FALSE)
  keep_norm<-as_bool(p$save_normalized_laz,TRUE);if(!keep_norm){unlink(norm_dir,recursive=TRUE);norm_manifest<-''}
  unlink(scratch,recursive=TRUE)
  list(trees=trees,met=met,tq=tq,terrain_qc_csv=terrain_qc_csv,tile_qc_csv=tile_qc_csv,seam_qc_csv=seam_qc_csv,dtm_generated=dtm_generated,dtm_path=dtm_path,norm_path='',normalized_catalog=norm_manifest,chm_path=chm_path,avg_density=if(density_cells>0)density_sum/density_cells else NA_real_,n_ground=ground_count,pct_ground=if(cleaned_count>0)100*ground_count/cleaned_count else NA_real_,pos=pos,master=master)
}
