options(warn = 1)
source(file.path(dirname(sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])),'safety_helpers.R'),local=TRUE)

source(file.path(dirname(sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])),'large_common.R'),local=TRUE)
source(file.path(dirname(sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])),'large_period.R'),local=TRUE)

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1) args[[1]] else 'run'
config_path <- if (length(args) >= 2) args[[2]] else NA_character_

if (!requireNamespace('jsonlite', quietly = TRUE)) {
  cat('APP_EVENT:{"type":"fatal","stage":"bootstrap","message":"Package jsonlite is unavailable."}\n')
  quit(status = 10)
}
suppressPackageStartupMessages({ library(lidR); library(sf); library(terra); library(dplyr) })

`%||%` <- function(a,b) if (is.null(a) || length(a)==0 || all(is.na(a))) b else a
as_num <- function(x,d=NA_real_) { y <- suppressWarnings(as.numeric(x)); if(!length(y)||!is.finite(y[1])) d else y[1] }
as_int <- function(x,d=NA_integer_) { y <- suppressWarnings(as.integer(x)); if(!length(y)||is.na(y[1])) d else y[1] }
as_bool <- function(x,d=FALSE) { if(is.null(x)||!length(x)||is.na(x[1])) d else isTRUE(as.logical(x[1])) }
clean_period <- function(x) { x <- toupper(trimws(as.character(x %||% ''))); x <- gsub('[^A-Z0-9]','',x); if(!nzchar(x)||nchar(x)>3) stop('Period code must contain 1–3 characters.',call.=FALSE); x }
emit <- function(type,...,.list=list()) { payload <- c(list(type=type,timestamp=format(Sys.time(),'%Y-%m-%dT%H:%M:%S')),list(...),.list); cat('APP_EVENT:',jsonlite::toJSON(payload,auto_unbox=TRUE,null='null',na='null'),'\n',sep=''); try(flush(stdout()),silent=TRUE); flush.console() }
if (is.na(config_path) || !file.exists(config_path)) { emit('fatal',stage='bootstrap',message='Configuration JSON not found.'); quit(status=10) }
cfg <- jsonlite::fromJSON(config_path,simplifyVector=FALSE); inputs <- cfg$inputs %||% list(); p <- cfg$parameters %||% list()
run_dir <- normalizePath(cfg$app$run_dir %||% dirname(config_path),winslash='/',mustWork=FALSE); dir.create(run_dir,recursive=TRUE,showWarnings=FALSE)
shp_dir <- file.path(run_dir,'shapefile'); qc_dir <- file.path(run_dir,'qc'); dir.create(shp_dir,recursive=TRUE,showWarnings=FALSE); dir.create(qc_dir,recursive=TRUE,showWarnings=FALSE)
log_path <- file.path(run_dir,'analysis.log'); if(file.exists(log_path)&&mode!='resume') file.remove(log_path); current_stage <- 'bootstrap'
write_log <- function(level='INFO',message) { stamp <- format(Sys.time(),'%Y-%m-%d %H:%M:%S'); cat(sprintf('[%s] [%s] [%s] %s\n',stamp,level,current_stage,message),file=log_path,append=TRUE); emit('log',level=tolower(level),stage=current_stage,message=message) }
set_stage <- function(stage,label,progress,detail=NULL) { current_stage <<- stage; write_log('INFO',paste0('Stage: ',label)); emit('progress',stage=stage,label=label,progress=as.numeric(progress),detail=detail) }
progress_event <- function(stage,label,progress,detail=NULL) emit('progress',stage=stage,label=label,progress=as.numeric(progress),detail=detail)
stop_run <- function(...) stop(paste0(...),call.=FALSE)
file_ok <- function(x) is.character(x)&&length(x)&&nzchar(x[1])&&file.exists(x[1])
safe_write_sf <- function(x,path) write_verified_shp(x,path,write_log)
low_fence <- function(x) { x <- x[is.finite(x)]; if(length(x)<4L) return(0); max(0,as.numeric(quantile(x,.25,names=FALSE))-1.5*IQR(x)) }
top_mean <- function(z,prop) { z <- sort(z[is.finite(z)],decreasing=TRUE); if(!length(z)) return(NA_real_); mean(z[seq_len(max(1L,ceiling(length(z)*prop)))],na.rm=TRUE) }
metrics_one_z <- function(z,min_veg_h) {
  z_all<-z[is.finite(z)]; z_veg<-z_all[z_all>=min_veg_h]
  data.frame(n_all=length(z_all),n_veg=length(z_veg),veg_ratio=if(length(z_all))length(z_veg)/length(z_all)else NA_real_,p95=if(length(z_veg))as.numeric(quantile(z_veg,.95,names=FALSE))else NA_real_,p99=if(length(z_veg))as.numeric(quantile(z_veg,.99,names=FALSE))else NA_real_,top10=top_mean(z_veg,.10),top20=top_mean(z_veg,.20),top30=top_mean(z_veg,.30))
}
metrics_one_clip <- function(clip,min_veg_h) metrics_one_z(if(is.null(clip))numeric()else clip$Z,min_veg_h)
metrics_all_trees <- function(las,coords,min_veg_h,radius,chunk_size,label,p0,p1,checkpoint_dir=NULL) {
  n <- nrow(coords); out <- vector('list',n); starts <- seq.int(1L,n,by=max(1L,chunk_size))
  for(s in starts) { e <- min(n,as.numeric(s)+chunk_size-1); ix <- s:e
    batch_path<-if(!is.null(checkpoint_dir))file.path(checkpoint_dir,paste0('metrics_',s,'_',e,'.rds'))else ''
    if(nzchar(batch_path)&&file.exists(batch_path)){saved<-readRDS(batch_path);if(!is.list(saved)||length(saved)!=length(ix))stop_run('Invalid metrics checkpoint: ',batch_path);out[ix]<-saved;write_log('INFO',paste('Restored metrics batch',s,'-',e));next}
    clips <- tryCatch(clip_circle(las,xcenter=coords[ix,1],ycenter=coords[ix,2],radius=radius),error=function(err)NULL)
    if(!(is.list(clips)&&length(clips)==length(ix))) { clips <- vector('list',length(ix)); for(j in seq_along(ix)) { k<-ix[j]; clips[[j]]<-tryCatch(clip_circle(las,xcenter=coords[k,1],ycenter=coords[k,2],radius=radius),error=function(err)stop_run('Tree clipping failed for row ',k,': ',conditionMessage(err))) } }
    out[ix] <- lapply(clips,metrics_one_clip,min_veg_h=min_veg_h); if(nzchar(batch_path))atomic_rds(out[ix],batch_path); rm(clips)
    frac <- e/n; detail <- sprintf('%s: %s / %s TREE_ID (%.1f%%)',label,format(e,big.mark=','),format(n,big.mark=','),frac*100); write_log('INFO',detail); progress_event('metrics',label,p0+(p1-p0)*frac,detail)
  }
  bind_rows(out)
}
presence_support <- function(m) { cuts <- list(n_all=low_fence(m$n_all),n_veg=low_fence(m$n_veg),ratio=low_fence(m$veg_ratio)); flags <- data.frame(data_ok=is.finite(m$n_all)&m$n_all>0&m$n_all>=cuts$n_all,canopy_support=is.finite(m$p95)&is.finite(m$n_veg)&m$n_veg>0&is.finite(m$veg_ratio)&m$n_veg>=cuts$n_veg&m$veg_ratio>=cuts$ratio); list(flags=flags,cuts=cuts) }
sample_ground_df <- function(ground,max_points=0L,seed=42L) { n<-npoints(ground); if(n<=0L)return(data.frame()); idx<-if(max_points>0L&&n>max_points){set.seed(seed);sort(sample.int(n,max_points))}else seq_len(n); data.frame(X=ground$X[idx],Y=ground$Y[idx],Z=ground$Z[idx]) }
terrain_holdout_qc <- function(las_grounded,dtm_res,train_frac,seed,min_ground,max_ground) {
  ground<-filter_ground(las_grounded); n_total<-npoints(ground); empty<-function(nu=n_total)data.frame(n_ground=n_total,n_used=nu,n_test=NA_real_,n_valid=0,coverage=NA_real_,rmse_raw=NA_real_,rmse=NA_real_,median=NA_real_,nmad=NA_real_,p95_abs=NA_real_,method='HOLDOUT_CSF')
  if(n_total<min_ground)return(empty()); gdf<-sample_ground_df(ground,max_ground,seed); if(nrow(gdf)<min_ground)return(empty(nrow(gdf)))
  set.seed(seed); n_train<-max(3L,floor(train_frac*nrow(gdf))); idx<-sample(seq_len(nrow(gdf)),size=n_train); tr<-gdf[idx,,drop=FALSE]; te<-gdf[-idx,,drop=FALSE]; if(nrow(te)<3L)return(empty(nrow(gdf)))
  train_las<-LAS(data.frame(X=tr$X,Y=tr$Y,Z=tr$Z,Classification=2L)); st_crs(train_las)<-st_crs(las_grounded); dtm_train<-rasterize_terrain(train_las,res=dtm_res,algorithm=tin())
  tv<-vect(te,geom=c('X','Y'),crs=crs(dtm_train)); zhat<-extract(dtm_train,tv)[,2]; r<-te$Z-zhat; n_test<-length(r); r<-r[is.finite(r)]; if(length(r)<3L)return(empty(nrow(gdf)))
  med<-median(r); r0<-r-med; data.frame(n_ground=n_total,n_used=nrow(gdf),n_test=n_test,n_valid=length(r),coverage=length(r)/n_test,rmse_raw=sqrt(mean(r^2)),rmse=sqrt(mean(r0^2)),median=med,nmad=1.4826*median(abs(r0)),p95_abs=as.numeric(quantile(abs(r0),.95,names=FALSE)),method='HOLDOUT_CSF')
}
terrain_external_qc <- function(las_grounded,dtm,min_ground,max_ground,seed) {
  ground<-filter_ground(las_grounded); n_total<-npoints(ground); empty<-function(nu=n_total)data.frame(n_ground=n_total,n_used=nu,n_test=NA_real_,n_valid=0,coverage=NA_real_,rmse_raw=NA_real_,rmse=NA_real_,median=NA_real_,nmad=NA_real_,p95_abs=NA_real_,method='GROUND_VS_EXTERNAL')
  if(n_total<min_ground)return(empty()); gdf<-sample_ground_df(ground,max_ground,seed); v<-vect(gdf,geom=c('X','Y'),crs=crs(dtm)); zhat<-extract(dtm,v)[,2]; r<-gdf$Z-zhat; n_test<-length(r); r<-r[is.finite(r)]; if(length(r)<3L)return(empty(nrow(gdf)))
  med<-median(r); r0<-r-med; data.frame(n_ground=n_total,n_used=nrow(gdf),n_test=n_test,n_valid=length(r),coverage=length(r)/n_test,rmse_raw=sqrt(mean(r^2)),rmse=sqrt(mean(r0^2)),median=med,nmad=1.4826*median(abs(r0)),p95_abs=as.numeric(quantile(abs(r0),.95,names=FALSE)),method='GROUND_VS_EXTERNAL')
}
ensure_dtm_crs <- function(dtm,las_crs) { dc<-st_crs(crs(dtm)); if(is.na(dc))stop_run('External DTM CRS is missing.'); if(!isTRUE(las_crs==dc))stop_run('External DTM and LAS CRS must match.') }
make_report <- function(summary,preview,path) { esc<-function(x){x<-as.character(x);x<-gsub('&','&amp;',x,fixed=TRUE);x<-gsub('<','&lt;',x,fixed=TRUE);x<-gsub('>','&gt;',x,fixed=TRUE);x}; scalar<-vapply(summary,function(x)length(x)==1L&&!is.list(x),logical(1)); rows<-paste0('<tr><th>',esc(names(summary)[scalar]),'</th><td>',esc(vapply(summary[scalar],function(x)ifelse(is.null(x)||is.na(x),'',as.character(x)),character(1))),'</td></tr>',collapse=''); ph<-''; if(nrow(preview)){headrow<-paste0('<th>',esc(names(preview)),'</th>',collapse='');body<-apply(preview,1,function(r)paste0('<tr>',paste0('<td>',esc(r),'</td>',collapse=''),'</tr>'));ph<-paste0('<h2>Preview metrics</h2><table><tr>',headrow,'</tr>',paste(body,collapse=''),'</table>')}; writeLines(paste0('<!doctype html><html><head><meta charset="utf-8"><style>body{font-family:Segoe UI;background:#0b0f11;color:#e7edee;padding:28px}h1,h2{color:#e3a73f}table{border-collapse:collapse;width:100%}th,td{border:1px solid #263135;padding:7px;text-align:left}th{color:#e3a73f;background:#171f22}</style></head><body><h1>LidR Monitoring &amp; Processing — Period Package</h1><p>Fawaid Corp.</p><table>',rows,'</table>',ph,'</body></html>'),path,useBytes=TRUE) }

validate_config <- function(deep=FALSE) {
  set_stage('validation','Validate single-period inputs',2)
  if(!file_ok(inputs$point_cloud))stop_run('Point cloud not found.'); n_header<-read_header_count(inputs$point_cloud,FALSE); engine<-choose_engine(p,n_header); if(engine=='LARGE')large_parameters(p); if(engine=='LARGE'&&as_bool(p$save_checkpoint,FALSE))stop_run('Checkpoint/resume is GLOBAL only; uncheck checkpoint for LARGE.'); if(!file_ok(inputs$tree_points))stop_run('Tree points not found.'); if(!nzchar(as.character(inputs$output_root %||% '')))stop_run('Output folder is required.')
  period<-clean_period(p$period_code); idf<-trimws(as.character(p$tree_id_field %||% '')); if(!nzchar(idf))stop_run('TREE_ID field is required.'); if(!as_bool(p$xy_alignment_confirmed,FALSE))stop_run('XY alignment confirmation is required.')
  tm<-toupper(as.character(p$terrain_mode %||% 'CSF_TIN')); if(!(tm%in%c('CSF_TIN','EXTERNAL_DTM')))stop_run('Invalid terrain mode.'); if(tm=='EXTERNAL_DTM'&&!file_ok(inputs$external_dtm))stop_run('External DTM not found.')
  if(deep){ cr0<-if(engine=='LARGE')inspect_stream(inputs$point_cloud)$crs else st_crs(readLASheader(inputs$point_cloud)); if(is.na(cr0)&&as_int(p$fallback_epsg,0L)>0)cr0<-st_crs(as_int(p$fallback_epsg)); require_metric_crs(cr0,'LAS CRS (supply correct fallback EPSG if missing)'); trees<-suppressWarnings(st_read(inputs$tree_points,quiet=TRUE)); if(!(idf%in%names(trees)))stop_run('Tree ID field not found: ',idf); valid_ids(trees[[idf]]); if(!nrow(trees)||any(st_is_empty(trees))||!all(st_geometry_type(trees)=='POINT'))stop_run('Tree input must contain non-empty POINT geometries.'); peer<-trimws(as.character(p$peer_field %||% '')); if(nzchar(peer)&&!(peer%in%names(trees)))stop_run('Peer field not found: ',peer); emit('validation-result',status='success',message=paste('Period validation',period,'succeeded;',nrow(trees),'TREE_ID.')) }
  invisible(TRUE)
}


export_runtime_identity <- function() list(r=R.version.string,packages=as.list(vapply(c('lidR','sf','terra','dplyr','RCSF'),function(x)as.character(utils::packageVersion(x)),character(1))))
finish_period_export <- function(state) {
  if(!is.list(state)||!identical(state$config,cfg)||!identical(state$runtime,export_runtime_identity()))stop_run('Export checkpoint configuration or runtime changed; cannot resume.')
  if(file.exists(file.path(run_dir,'period_manifest.json')))stop_run('Period manifest already exists; refusing to overwrite completed package.')
  list2env(state,envir=environment())
  set_stage('export','Write metrics CSV and verified shapefile',90)
  metrics_csv<-file.path(run_dir,paste0('metrics_',PERIOD,'.csv'));write.csv(metrics,metrics_csv,row.names=FALSE,fileEncoding='UTF-8');write_log('INFO',paste('Metrics CSV saved:',metrics_csv,'| rows:',nrow(metrics)))
  shp_attr<-metrics%>%transmute(tree_id=tree_id,peer_grp=substr(peer_group,1,40),n_all=n_all,n_veg=n_veg,veg_ratio=veg_ratio,p95=p95,p99=p99,t10=top10,t20=top20,t30=top30,data_ok=data_ok,can_sup=canopy_support); metrics_sf<-trees%>%select(tree_id)%>%left_join(shp_attr,by='tree_id'); metrics_shp<-file.path(shp_dir,paste0('metrics_',PERIOD,'.shp'));safe_write_sf(metrics_sf,metrics_shp)
  set_stage('export','Save period package',92); support_csv<-file.path(qc_dir,paste0('presence_cuts_',PERIOD,'.csv'));write.csv(data.frame(n_all_cut=prs$cuts$n_all,n_veg_cut=prs$cuts$n_veg,veg_ratio_cut=prs$cuts$ratio),support_csv,row.names=FALSE)
  qc_plot_files<-character(0)
  if(as_bool(p$create_qc_plots,TRUE)){
    try({
      x<-metrics$p95[is.finite(metrics$p95)]
      if(length(x)>1L){f<-file.path(qc_dir,paste0('hist_p95_',PERIOD,'.png'));png(f,1600,1000,res=150);hist(x,breaks='FD',main=paste('P95 distribution',PERIOD),xlab='P95 normalized height (m)');dev.off();qc_plot_files<-c(qc_plot_files,f)}
    },silent=TRUE)
    try({
      x<-metrics$n_all[is.finite(metrics$n_all)]
      if(length(x)>1L){f<-file.path(qc_dir,paste0('hist_point_support_',PERIOD,'.png'));png(f,1600,1000,res=150);hist(x,breaks='FD',main=paste('Point Support',PERIOD),xlab='n_all points per buffer');dev.off();qc_plot_files<-c(qc_plot_files,f)}
    },silent=TRUE)
  }
  summary<-list(task='period',processing_engine=engine,publisher='Fawaid Corp.',app_version=as.character(cfg$app$version%||%'0.8.4'),run_dir=run_dir,period_code=PERIOD,tree_count=nrow(trees),input_points=input_n,density_m2=avg_density,ground_count=n_ground,ground_pct=pct_ground,terrain_mode=tm,terrain_nmad_m=as_num(tq$nmad),terrain_rmse_m=as_num(tq$rmse),terrain_p95_abs_m=as_num(tq$p95_abs),terrain_bias_m=as_num(tq$median),terrain_rmse_raw_m=as_num(tq$rmse_raw),terrain_coverage=as_num(tq$coverage),terrain_seam_pass=if(is.null(tq$seam_pass))NULL else tq$seam_pass,terrain_n_valid=as_num(tq$n_valid),p95_median=if(any(is.finite(metrics$p95)))median(metrics$p95,na.rm=TRUE)else NA_real_,data_ok_count=sum(metrics$data_ok%in%TRUE),canopy_support_count=sum(metrics$canopy_support%in%TRUE),buffer_radius_m=buffer_m,min_veg_h_m=min_veg,positioning_quality=pos,master_period_code=if(nzchar(master))master else NA_character_)
  preview<-head(metrics,25); summary$preview<-preview
  summary_path<-file.path(run_dir,'period_summary.json'); jsonlite::write_json(summary,summary_path,pretty=TRUE,auto_unbox=TRUE,na='null')
  # Explicit relative paths keep the package portable.
  manifest<-list(schema_version='1.0',package_type='LIDR_MONITORING_PERIOD',publisher='Fawaid Corp.',app_version=summary$app_version,hotfix='HF3',raw_reuse_from=cfg$raw_reuse_from %||% NULL,period_code=PERIOD,created_at=format(Sys.time(),'%Y-%m-%dT%H:%M:%S'),positioning_quality=pos,master_period_code=if(nzchar(master))master else NULL,xy_alignment_confirmed=TRUE,terrain_mode=tm,tree_id_field=idf,peer_field=if(nzchar(peer_field))peer_field else NULL,methodology=list(estimator='P95',buffer_radius_m=buffer_m,min_veg_h_m=min_veg,normalized_height=TRUE,engine=engine,large_settings=if(engine=='LARGE')list(tile_m=lp$tile,halo_m=lp$halo,seam_tolerance_m=lp$seam,algorithm_revision='disk-v1-exact-z',remove_duplicates=as_bool(p$remove_duplicates,TRUE),run_noise_filter=as_bool(p$run_noise_filter,TRUE),sor_k=as_int(p$sor_k,10L),sor_m=as_num(p$sor_m,3),csf_cloth=as_num(p$csf_cloth_resolution,.5),csf_threshold=as_num(p$csf_class_threshold,.3),csf_rigidness=as_int(p$csf_rigidness,2L),dtm_resolution_m=dtm_res,min_normalized_z_m=as_num(p$min_normalized_z_m,-.1),train_frac=train_frac,seed=seed,min_ground=min_ground,max_ground=max_ground,threads=as_int(p$threads,4L))else NULL,settings=p[c('terrain_mode','remove_duplicates','run_noise_filter','sor_k','sor_m','csf_cloth_resolution','csf_class_threshold','csf_rigidness','dtm_resolution_m','min_normalized_z_m','holdout_train_frac','holdout_seed','holdout_min_ground','holdout_max_ground')]),runtime=list(r=R.version.string,packages=as.list(vapply(c('lidR','sf','terra','dplyr','RCSF'),function(x)as.character(utils::packageVersion(x)),character(1)))),terrain_qc=list(nmad_m=summary$terrain_nmad_m,rmse_m=summary$terrain_rmse_m,p95_abs_m=summary$terrain_p95_abs_m,bias_m=as_num(tq$median),rmse_raw_m=as_num(tq$rmse_raw),coverage=as_num(tq$coverage),n_valid=as_num(tq$n_valid),seam_pass=if(is.null(tq$seam_pass))NULL else tq$seam_pass),support_cuts=list(n_all=prs$cuts$n_all,n_veg=prs$cuts$n_veg,veg_ratio=prs$cuts$ratio),files=list(metrics_csv=basename(metrics_csv),metrics_shp=file.path('shapefile',basename(metrics_shp)),period_summary=basename(summary_path),terrain_qc=file.path('qc',basename(terrain_qc_csv)),presence_cuts=file.path('qc',basename(support_csv)),dtm=if(dtm_generated)basename(dtm_path) else NULL,normalized_laz=if(nzchar(norm_path))basename(norm_path) else NULL,normalized_catalog=if(nzchar(normalized_catalog))file.path('normalized_tiles','tiles.csv')else NULL,tile_qc=if(nzchar(tile_qc_csv))file.path('qc',basename(tile_qc_csv))else NULL,seam_qc=if(nzchar(seam_qc_csv))file.path('qc',basename(seam_qc_csv))else NULL,nchm=if(nzchar(chm_path))basename(chm_path) else NULL))
  manifest_path<-file.path(run_dir,'period_manifest.json')
  report_path<-file.path(run_dir,paste0('report_period_',PERIOD,'.html'));make_report(summary,preview,report_path)
  outputs<-c(metrics_csv,metrics_shp,summary_path,manifest_path,terrain_qc_csv,support_csv,if(dtm_generated)dtm_path else '',norm_path,normalized_catalog,tile_qc_csv,seam_qc_csv,chm_path,qc_plot_files,report_path,log_path);outputs<-unique(c(outputs[nzchar(outputs)&file.exists(outputs)],manifest_path));summary$output_files<-outputs;jsonlite::write_json(summary,summary_path,pretty=TRUE,auto_unbox=TRUE,na='null')
  manifest_csv<-file.path(run_dir,'output_manifest.csv');write.csv(data.frame(file=basename(outputs),path=outputs),manifest_csv,row.names=FALSE);summary$output_files<-unique(c(outputs,manifest_csv));jsonlite::write_json(summary,summary_path,pretty=TRUE,auto_unbox=TRUE,na='null')
  required_files<-c(metrics_csv,metrics_shp,terrain_qc_csv,support_csv,dtm_path,normalized_catalog,norm_path,chm_path,summary_path,report_path,tile_qc_csv,seam_qc_csv);required_files<-required_files[nzchar(required_files)];if(!all(file.exists(required_files)))stop_run('Export recovery is missing required output files; no manifest committed.')
  tmp_manifest<-paste0(manifest_path,'.tmp');jsonlite::write_json(manifest,tmp_manifest,pretty=TRUE,auto_unbox=TRUE,na='null',digits=NA);if(!file.rename(tmp_manifest,manifest_path))stop_run('Cannot commit period manifest.')
  set_stage('complete',paste('Period package',PERIOD,'completed'),100);emit('result',task='period',status='success',runDir=run_dir,summaryPath=summary_path,reportPath=report_path,summary=summary);write_log('INFO','Period processing completed.')
}

run_pipeline <- function() {
  if(mode=='resume'&&file.exists(file.path(run_dir,'export_state.rds'))){
    set_stage('export','Recover saved metrics; no point cloud reload',89)
    finish_period_export(readRDS(file.path(run_dir,'export_state.rds')));return(invisible(TRUE))
  }
  validate_config(FALSE); PERIOD<-clean_period(p$period_code); idf<-trimws(as.character(p$tree_id_field)); peer_field<-trimws(as.character(p$peer_field %||% '')); tm<-toupper(as.character(p$terrain_mode %||% 'CSF_TIN'))
  buffer_m<-as_num(p$buffer_radius_m,2); min_veg<-as_num(p$min_veg_h_m,.30); dtm_res<-as_num(p$dtm_resolution_m,.5); train_frac<-as_num(p$holdout_train_frac,.8); seed<-as_int(p$holdout_seed,42L); min_ground<-as_int(p$holdout_min_ground,100L); max_ground<-as_int(p$holdout_max_ground,200000L); chunk<-as_int(p$metrics_chunk_size,250L); set_lidr_threads(as_int(p$threads,4L))
  input_n<-read_header_count(inputs$point_cloud,FALSE); engine<-choose_engine(p,input_n); normalized_catalog<-''; seam_qc_csv<-''; tile_qc_csv<-''; lp<-NULL
  if(!is.finite(buffer_m)||buffer_m<=0||dtm_res<=0||chunk<1||train_frac<=0||train_frac>=1||min_ground<3||max_ground<0)stop_run('Invalid processing parameters.')
  write_log('INFO',paste('Selected engine:',engine,'| Header points:',format(input_n,scientific=FALSE,big.mark=',')))
  if(engine=='LARGE'){
    if(mode=='resume')stop_run('Disk-backed resume is not supported. Start a new run.')
    lp<-large_parameters(p); z<-large_period(PERIOD,idf,peer_field,tm,buffer_m,min_veg,dtm_res,train_frac,seed,min_ground,max_ground,chunk,input_n,lp);list2env(z,envir=environment());rm(z);invisible(gc())
  }else{
  cp_dir<-file.path(run_dir,'checkpoint'); cp_on<-as_bool(p$save_checkpoint,FALSE); cp_file<-file.path(cp_dir,'normalized.rds'); cp_id<-file.path(cp_dir,'identity.rds')
  if(mode=='resume') {
    if(!cp_on||!file.exists(cp_file)||!file.exists(cp_id))stop_run('No completed normalization checkpoint.')
    set_stage('load','Verify normalization checkpoint',5)
    if(!identical(readRDS(cp_id),input_identity(inputs,p)))stop_run('Checkpoint input, parameters or runtime changed. Start a new run.')
    checkpoint<-readRDS(cp_file); if(!is.list(checkpoint)||!inherits(checkpoint$nlas,'LAS')||npoints(checkpoint$nlas)<=0)stop_run('Invalid normalization checkpoint.')
    list2env(checkpoint,envir=environment());rm(checkpoint);invisible(gc())
    if(!file.exists(terrain_qc_csv)||!file.exists(dtm_path)|| (nzchar(norm_path)&&!file.exists(norm_path)) || (nzchar(chm_path)&&!file.exists(chm_path)))stop_run('Checkpoint output files are missing. Start a new run.')
    write_log('INFO','Verified checkpoint restored. Global normalization will not be repeated.')
  } else {
    if(cp_on){dir.create(cp_dir,recursive=TRUE,showWarnings=FALSE);write_log('INFO','Fingerprinting input files for recovery; this may take time.');identity_before<-input_identity(inputs,p)}
  set_stage('load',paste('Load point cloud',PERIOD),5); write_log('INFO',paste('Point cloud:',inputs$point_cloud)); cr0<-st_crs(readLASheader(inputs$point_cloud)); if(is.na(cr0)&&as_int(p$fallback_epsg,0L)>0)cr0<-st_crs(as_int(p$fallback_epsg)); require_metric_crs(cr0,'LAS CRS (supply correct fallback EPSG if missing)'); las<-readLAS(inputs$point_cloud); if(is.null(las)||npoints(las)==0L)stop_run('Point cloud is empty or unreadable.'); if(as.numeric(npoints(las))!=input_n)stop_run('Loaded point count differs from header.'); write_log('INFO',paste('Initial point count:',format(input_n,big.mark=',')))
  epsg<-as_int(p$fallback_epsg,0L); if(is.na(st_crs(las))&&epsg>0L)st_crs(las)<-epsg; if(is.na(st_crs(las)))stop_run('LAS CRS is missing. Specify fallback EPSG.'); require_metric_crs(st_crs(las),'Point cloud CRS')
  trees<-suppressWarnings(st_read(inputs$tree_points,quiet=TRUE)); if(!(idf%in%names(trees)))stop_run('Tree ID field not found: ',idf); valid_ids(trees[[idf]]); if(!nrow(trees)||any(st_is_empty(trees))||!all(st_geometry_type(trees)=='POINT'))stop_run('Tree input must contain non-empty POINT geometries.'); trees<-st_transform(trees,st_crs(las)); trees$tree_id<-valid_ids(trees[[idf]]); if(nzchar(peer_field)&&!peer_field%in%names(trees))stop_run('Peer field not found: ',peer_field); coords<-st_coordinates(trees); if(nrow(coords)!=nrow(trees)||any(!is.finite(coords[,1:2])))stop_run('TREE_ID coordinates are not one-to-one.'); write_log('INFO',paste('TREE_ID:',nrow(trees)))
  set_stage('qc','QC point cloud',12); if(as_bool(p$remove_duplicates,TRUE)){n0<-npoints(las);write_log('INFO','Remove duplicates...');las<-filter_duplicates(las);write_log('INFO',paste('Duplicates removed:',n0-npoints(las)))}; if(as_bool(p$run_noise_filter,TRUE)){n0<-npoints(las);write_log('INFO','SOR noise filtering...');las<-tryCatch({tmp<-classify_noise(las,sor(k=as_int(p$sor_k,10L),m=as_num(p$sor_m,3)));filter_poi(tmp,Classification!=18L)},error=function(e)stop_run('Requested SOR noise filtering failed: ',conditionMessage(e),'. No silent fallback. Disable SOR explicitly only if scientifically justified.'));write_log('INFO',paste('Noise points removed:',n0-npoints(las)))}
  dens<-rasterize_density(las,res=1); avg_density<-tryCatch(as.numeric(global(dens,'mean',na.rm=TRUE)[1,1]),error=function(e)NA_real_); rm(dens); invisible(gc()); write_log('INFO',paste('Average density:',round(avg_density,2),'points/m2'))
  set_stage('registration','Audit metadata positioning / registration',20); pos<-as.character(p$positioning_quality %||% 'UNKNOWN'); master<-trimws(as.character(p$master_period_code %||% '')); write_log('INFO',paste('Positioning quality:',pos)); if(nzchar(master))write_log('INFO',paste('Master registration period (metadata):',master)); write_log('INFO','The period backend does not transform coordinates. Run Registration QC / Master Alignment if alignment has not passed QC.')
  set_stage('ground','Ground classification CSF',27); write_log('INFO','Starting CSF ground classification...'); g<-classify_ground(las,csf(cloth_resolution=as_num(p$csf_cloth_resolution,.5),class_threshold=as_num(p$csf_class_threshold,.3),rigidness=as_int(p$csf_rigidness,2L))); n_ground<-sum(g$Classification==2L,na.rm=TRUE); pct_ground<-n_ground/npoints(g)*100; rm(las); invisible(gc()); write_log('INFO',sprintf('Ground Class 2: %s (%.2f%%)',format(n_ground,big.mark=','),pct_ground)); if(n_ground==0L)stop_run('CSF produced no ground points.')
  set_stage('terrain','Build / load terrain',35); if(tm=='CSF_TIN'){write_log('INFO','rasterize_terrain TIN...');dtm<-rasterize_terrain(g,res=dtm_res,algorithm=tin());dtm_path<-file.path(run_dir,paste0('DTM_',PERIOD,'.tif'));writeRaster(dtm,dtm_path,overwrite=TRUE);dtm_generated<-TRUE}else{write_log('INFO',paste('Load external DTM:',inputs$external_dtm));dtm<-rast(inputs$external_dtm);ensure_dtm_crs(dtm,st_crs(g));dtm_path<-normalizePath(inputs$external_dtm,winslash='/',mustWork=FALSE);dtm_generated<-FALSE}
  set_stage('terrain_qc','Terrain hold-out / external ground QC',43); tq<-if(tm=='CSF_TIN')terrain_holdout_qc(g,dtm_res,train_frac,seed,min_ground,max_ground)else terrain_external_qc(g,dtm,min_ground,max_ground,seed); write_log('INFO',paste('Terrain QC:',paste(names(tq),unlist(tq[1,]),sep='=',collapse=' | '))); if(!is.finite(as_num(tq$nmad)))write_log('WARNING','Terrain uncertainty could not be estimated; comparison will require RECHECK.'); terrain_qc_csv<-file.path(qc_dir,paste0('terrain_qc_',PERIOD,'.csv'));write.csv(tq,terrain_qc_csv,row.names=FALSE)
  set_stage('normalize','Height normalization',52); write_log('INFO','Starting height normalization...'); nlas<-normalize_height(g,dtm); rm(g); invisible(gc()); nlas<-filter_poi(nlas,Z>=as_num(p$min_normalized_z_m,-.10));if(is.null(nlas)||npoints(nlas)<=0)stop_run('No points remain after normalization.'); write_log('INFO',paste('Normalized points:',format(npoints(nlas),big.mark=','))); norm_path<-''; if(as_bool(p$save_normalized_laz,TRUE)){norm_path<-file.path(run_dir,paste0(PERIOD,'_normalized.laz'));write_log('INFO','Saving normalized LAZ...');writeLAS(nlas,norm_path)}
  chm_path<-''; if(as_bool(p$create_nchm,TRUE)){write_log('INFO','Generating nCHM for visual QC...');chm<-rasterize_canopy(nlas,res=as_num(p$chm_resolution_m,.10),algorithm=p2r());chm_path<-file.path(run_dir,paste0('nCHM_',PERIOD,'.tif'));writeRaster(chm,chm_path,overwrite=TRUE);rm(chm);invisible(gc())}
  if(cp_on){
    if(!identical(identity_before,input_identity(inputs,p)))stop_run('Inputs changed during processing; checkpoint refused.')
    write_log('INFO','Saving lossless normalized R object for recovery.')
    atomic_rds(identity_before,cp_id)
    atomic_rds(list(nlas=nlas,trees=trees,coords=coords,input_n=input_n,avg_density=avg_density,n_ground=n_ground,pct_ground=pct_ground,tq=tq,terrain_qc_csv=terrain_qc_csv,dtm_path=dtm_path,dtm_generated=dtm_generated,norm_path=norm_path,chm_path=chm_path,pos=pos,master=master),cp_file)
  }
  }
  set_stage('metrics','Extract P95 and presence support',62); met<-metrics_all_trees(nlas,coords,min_veg,buffer_m,chunk,paste('Metrics',PERIOD),62,88,if(cp_on)cp_dir else NULL); rm(nlas); invisible(gc()); }
  if(nrow(met)!=nrow(trees))stop_run('Metric count differs from TREE_ID count.'); prs<-presence_support(met); metrics<-bind_cols(data.frame(tree_id=trees$tree_id,stringsAsFactors=FALSE),met,prs$flags); if(nzchar(peer_field))metrics$peer_group<-as.character(trees[[peer_field]])else metrics$peer_group<-NA_character_
  # Retain only small final export state, even when the optional normalized-LAS checkpoint is off.
  set_stage('export','Save export-only recovery checkpoint',89)
  state<-mget(c('PERIOD', 'idf', 'peer_field', 'tm', 'buffer_m', 'min_veg', 'dtm_res', 'train_frac', 'seed', 'min_ground', 'max_ground', 'input_n', 'engine', 'normalized_catalog', 'seam_qc_csv', 'tile_qc_csv', 'lp', 'trees', 'prs', 'metrics', 'avg_density', 'n_ground', 'pct_ground', 'tq', 'terrain_qc_csv', 'dtm_path', 'dtm_generated', 'norm_path', 'chm_path', 'pos', 'master'),envir=environment(),inherits=FALSE)
  state$trees<-state$trees[, 'tree_id',drop=FALSE]
  state$config<-cfg;state$runtime<-export_runtime_identity()
  export_checkpoint<-file.path(run_dir,'export_state.rds')
  atomic_rds(state,export_checkpoint)
  write_log('INFO',paste('Export-only recovery checkpoint saved:',export_checkpoint))
  finish_period_export(state)

}

status_code<-0L
withCallingHandlers(tryCatch({if(mode=='validate'){validate_config(TRUE);set_stage('complete','Period validation succeeded',100);emit('validation-result',status='success',message='Single-period inputs are valid.')}else run_pipeline()},error=function(e){status_code<<-10L;msg<-conditionMessage(e);try(cat(sprintf('[%s] [FATAL] [%s] %s\n',format(Sys.time(),'%Y-%m-%d %H:%M:%S'),current_stage,msg),file=log_path,append=TRUE),silent=TRUE);emit('fatal',stage=current_stage,message=msg,runDir=run_dir,logPath=log_path)}),warning=function(w){try(write_log('WARNING',conditionMessage(w)),silent=TRUE);invokeRestart('muffleWarning')})
quit(status=status_code)
