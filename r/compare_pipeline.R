options(warn = 1)
source(file.path(dirname(sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])),'safety_helpers.R'),local=TRUE)

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1) args[[1]] else 'run'
config_path <- if (length(args) >= 2) args[[2]] else NA_character_
if (!requireNamespace('jsonlite', quietly = TRUE)) { cat('APP_EVENT:{"type":"fatal","stage":"bootstrap","message":"Package jsonlite is unavailable."}\n'); quit(status=10) }
suppressPackageStartupMessages({ library(sf); library(dplyr) })
`%||%` <- function(a,b) if(is.null(a)||length(a)==0||all(is.na(a))) b else a
as_num <- function(x,d=NA_real_) { y<-suppressWarnings(as.numeric(x)); if(!length(y)||!is.finite(y[1]))d else y[1] }
emit <- function(type,...,.list=list()) { payload<-c(list(type=type,timestamp=format(Sys.time(),'%Y-%m-%dT%H:%M:%S')),list(...),.list);cat('APP_EVENT:',jsonlite::toJSON(payload,auto_unbox=TRUE,null='null',na='null'),'\n',sep='');try(flush(stdout()),silent=TRUE);flush.console() }
if(is.na(config_path)||!file.exists(config_path)){emit('fatal',stage='bootstrap',message='Configuration JSON not found.');quit(status=10)}
cfg<-jsonlite::fromJSON(config_path,simplifyVector=FALSE);inputs<-cfg$inputs%||%list();p<-cfg$parameters%||%list();run_dir<-normalizePath(cfg$app$run_dir%||%dirname(config_path),winslash='/',mustWork=FALSE);dir.create(run_dir,recursive=TRUE,showWarnings=FALSE);shp_dir<-file.path(run_dir,'shapefile');qc_dir<-file.path(run_dir,'qc');dir.create(shp_dir,recursive=TRUE,showWarnings=FALSE);dir.create(qc_dir,recursive=TRUE,showWarnings=FALSE);log_path<-file.path(run_dir,'analysis.log');if(file.exists(log_path))file.remove(log_path);current_stage<-'bootstrap'
write_log<-function(level='INFO',message){cat(sprintf('[%s] [%s] [%s] %s\n',format(Sys.time(),'%Y-%m-%d %H:%M:%S'),level,current_stage,message),file=log_path,append=TRUE);emit('log',level=tolower(level),stage=current_stage,message=message)}
set_stage<-function(stage,label,progress,detail=NULL){current_stage<<-stage;write_log('INFO',paste0('Stage: ',label));emit('progress',stage=stage,label=label,progress=as.numeric(progress),detail=detail)}
stop_run<-function(...)stop(paste0(...),call.=FALSE)
safe_write_sf<-function(x,path)write_verified_shp(x,path,write_log)
normalize_tree_id<-function(x,label='tree_id'){
  valid_ids(x,label)
}
read_metrics_csv<-function(path,label){
  hdr<-names(read.csv(path,nrows=0,stringsAsFactors=FALSE,check.names=FALSE))
  if(!('tree_id'%in%hdr))stop_run('tree_id not found in metrics ',label,'.')
  cc<-rep(NA_character_,length(hdr));cc[match('tree_id',hdr)]<-'character';if('peer_group'%in%hdr)cc[match('peer_group',hdr)]<-'character'
  df<-read.csv(path,stringsAsFactors=FALSE,check.names=FALSE,colClasses=cc)
  df$tree_id<-normalize_tree_id(df$tree_id,paste('metrics',label))
  required<-c('n_all','n_veg','veg_ratio','p95','p99','top10','top20','top30','data_ok','canopy_support')
  if(length(setdiff(required,names(df))))stop_run('Missing metrics fields: ',paste(setdiff(required,names(df)),collapse=', '))
  for(nm in required[1:8]){v<-df[[nm]]; if(!is.numeric(v)&&!all(is.na(v)))stop_run('Invalid numeric metrics field: ',nm);df[[nm]]<-as.numeric(v)}
  for(nm in required[9:10]){v<-df[[nm]];if(!all(is.na(v)|v%in%c(TRUE,FALSE,'TRUE','FALSE')))stop_run('Invalid logical metrics field: ',nm);df[[nm]]<-as.logical(v)}
  if(any(df$n_all<0|df$n_veg<0|df$n_veg>df$n_all,na.rm=TRUE))stop_run('Invalid point counts in ',label)
  if(any(df$veg_ratio<0|df$veg_ratio>1,na.rm=TRUE))stop_run('Invalid vegetation ratio in ',label)
  df$data_ok<-df$data_ok%in%TRUE & is.finite(df$n_all)&df$n_all>0
  df$canopy_support<-df$canopy_support%in%TRUE & df$data_ok & is.finite(df$p95)&is.finite(df$n_veg)&df$n_veg>0

  df
}
manifest_file<-function(folder)file.path(folder,'period_manifest.json')
read_manifest<-function(folder){f<-manifest_file(folder);if(!file.exists(f))stop_run('period_manifest.json not found: ',folder);jsonlite::fromJSON(f,simplifyVector=TRUE)}
resolve_file<-function(folder,rel){if(is.null(rel)||!length(rel)||is.na(rel[1])||!nzchar(rel[1]))return('');file.path(folder,rel[1])}
safe_spread<-function(v){v<-v[is.finite(v)];if(length(v)<2L)return(NA_real_);max(v)-min(v)}
safe_neg<-function(v){v<-v[is.finite(v)];if(!length(v))return(0L);sum(v<0)}
upper_fence<-function(x){x<-x[is.finite(x)];if(length(x)<4L)return(Inf);as.numeric(quantile(x,.75,names=FALSE))+1.5*IQR(x)}
make_report<-function(summary,preview,path){esc<-function(x){x<-as.character(x);x<-gsub('&','&amp;',x,fixed=TRUE);x<-gsub('<','&lt;',x,fixed=TRUE);x<-gsub('>','&gt;',x,fixed=TRUE);x};scalar<-vapply(summary,function(x)length(x)==1L&&!is.list(x),logical(1));rows<-paste0('<tr><th>',esc(names(summary)[scalar]),'</th><td>',esc(vapply(summary[scalar],function(x)ifelse(is.null(x)||is.na(x),'',as.character(x)),character(1))),'</td></tr>',collapse='');ph<-'';if(nrow(preview)){hr<-paste0('<th>',esc(names(preview)),'</th>',collapse='');bd<-apply(preview,1,function(r)paste0('<tr>',paste0('<td>',esc(r),'</td>',collapse=''),'</tr>'));ph<-paste0('<h2>Preview decision</h2><table><tr>',hr,'</tr>',paste(bd,collapse=''),'</table>')};writeLines(paste0('<!doctype html><html><head><meta charset="utf-8"><style>body{font-family:Segoe UI;background:#0b0f11;color:#e7edee;padding:28px}h1,h2{color:#e3a73f}table{border-collapse:collapse;width:100%}th,td{border:1px solid #263135;padding:7px;text-align:left}th{color:#e3a73f;background:#171f22}</style></head><body><h1>LidR Monitoring &amp; Processing — Compare 2 Periods</h1><p>Fawaid Corp.</p><p>Operational output: RECHECK / NO_RECHECK. Detailed status retained for audit.</p><table>',rows,'</table>',ph,'</body></html>'),path,useBytes=TRUE)}

check_geometry<-function(prev_shp,curr_shp,ids_a,ids_b){
  a<-st_read(prev_shp,quiet=TRUE)%>%select(tree_id);b<-st_read(curr_shp,quiet=TRUE)%>%select(tree_id)
  require_metric_crs(st_crs(a),'PREV geometry CRS');require_metric_crs(st_crs(b),'CURR geometry CRS');if(!isTRUE(st_crs(a)==st_crs(b)))stop_run('Metrics SHP CRS differs.')
  a$tree_id<-valid_ids(a$tree_id,'PREV geometry');b$tree_id<-valid_ids(b$tree_id,'CURR geometry')
  if(!setequal(a$tree_id,ids_a)||!setequal(b$tree_id,ids_b))stop_run('CSV and SHP TREE_ID sets differ within a package. No geometry join was made.')
  if(any(st_is_empty(a))||any(st_is_empty(b))||!all(st_geometry_type(a)=='POINT')||!all(st_geometry_type(b)=='POINT'))stop_run('Metrics geometry must contain non-empty POINTs.')
  common<-intersect(a$tree_id,b$tree_id);if(!length(common))stop_run('No common TREE_ID between periods.')
  ca<-st_coordinates(a)[match(common,a$tree_id),1:2,drop=FALSE];cb<-st_coordinates(b)[match(common,b$tree_id),1:2,drop=FALSE];d<-sqrt(rowSums((ca-cb)^2))
  tol<-as_num(p$xy_tolerance_m,.05);if(!is.finite(tol)||tol<0)stop_run('XY tolerance must be a non-negative number.')
  if(any(!is.finite(d)))stop_run('Non-finite tree coordinates.')
  write_log('INFO',sprintf('Matched TREE_ID: %s; maximum XY displacement %.4f m; tolerance %.4f m.',length(common),max(d),tol))
  if(any(d>tol))stop_run('TREE_ID geometry exceeds XY tolerance: ',sum(d>tol),' matched trees. Correct the common tree reference before comparing.')
  if(length(common)!=length(union(ids_a,ids_b)))write_log('WARNING','TREE_ID sets differ across periods. Missing-period IDs are retained and marked RECHECK.')
  list(prev=a,curr=b,displacement=data.frame(tree_id=common,xy_shift_m=d))
}

validate_config<-function(deep=FALSE){
  set_stage('validation','Validate two period packages',3)
  a<-as.character(inputs$prev_package%||%''); b<-as.character(inputs$curr_package%||%'')
  if(!dir.exists(a))stop_run('PREV package folder not found.'); if(!dir.exists(b))stop_run('CURR package folder not found.')
  if(normalizePath(a,winslash='/',mustWork=FALSE)==normalizePath(b,winslash='/',mustWork=FALSE))stop_run('PREV and CURR packages must be different.')
  ma<-read_manifest(a); mb<-read_manifest(b)
  if(is.null(ma$package_type)||is.null(mb$package_type)||!ma$package_type%in%c('SAWITHEIGHT_PERIOD','LIDR_MONITORING_PERIOD')||!mb$package_type%in%c('SAWITHEIGHT_PERIOD','LIDR_MONITORING_PERIOD'))stop_run('Invalid period package folder.')
  if(toupper(ma$period_code)==toupper(mb$period_code))stop_run('PREV and CURR period codes must differ.')
  prev_metrics<-resolve_file(a,ma$files$metrics_csv); prev_shp<-resolve_file(a,ma$files$metrics_shp)
  curr_metrics<-resolve_file(b,mb$files$metrics_csv); curr_shp<-resolve_file(b,mb$files$metrics_shp)
  if(!file.exists(prev_metrics)||!file.exists(prev_shp))stop_run('PREV metrics CSV/SHP is incomplete.')
  if(!file.exists(curr_metrics)||!file.exists(curr_shp))stop_run('CURR metrics CSV/SHP is incomplete.')
  bp<-as_num(ma$methodology$buffer_radius_m); bc<-as_num(mb$methodology$buffer_radius_m); vhp<-as_num(ma$methodology$min_veg_h_m); vhc<-as_num(mb$methodology$min_veg_h_m)
  if(!isTRUE(all.equal(bp,bc,tolerance=1e-9)))stop_run('Buffer radii differ. Reprocess with consistent parameters.')
  if(!isTRUE(all.equal(vhp,vhc,tolerance=1e-9)))stop_run('Minimum vegetation heights differ. Reprocess with consistent parameters.')
  if(!isTRUE(ma$xy_alignment_confirmed)||!isTRUE(mb$xy_alignment_confirmed))stop_run('Both packages require confirmed XY alignment.')
  if(!identical(ma$methodology$estimator,'P95')||!identical(mb$methodology$estimator,'P95'))stop_run('Both packages must use the P95 estimator.')
  if(!isTRUE(ma$methodology$normalized_height)||!isTRUE(mb$methodology$normalized_height))stop_run('Both packages must contain normalized-height metrics.')
  if(!all(is.finite(c(bp,bc,vhp,vhc))))stop_run('Missing buffer/vegetation settings in manifest.')
  ea<-ma$methodology$engine %||% 'GLOBAL'; eb<-mb$methodology$engine %||% 'GLOBAL'
  if(!ea%in%c('GLOBAL','LARGE')||!eb%in%c('GLOBAL','LARGE')||!identical(ea,eb))stop_run('Processing engines differ or are unsupported. Reprocess both periods using the same validated engine.')
  if(ea=='LARGE'){if(is.null(ma$methodology$large_settings)||is.null(mb$methodology$large_settings)||!identical(ma$methodology$large_settings$algorithm_revision,'disk-v1-exact-z')||!isTRUE(all.equal(ma$methodology$large_settings,mb$methodology$large_settings,tolerance=1e-9)))stop_run('LARGE scientific settings or engine revision differ. Reprocess both periods consistently.');if(!identical(ma$terrain_mode,mb$terrain_mode))stop_run('LARGE comparison requires the same terrain mode.');if(is.null(ma$methodology$settings)||is.null(mb$methodology$settings))stop_run('LARGE processing settings are missing.')}
  if(!is.null(ma$methodology$settings)&&!is.null(mb$methodology$settings)){
    # Per-period terrain mode may legitimately differ; report it, but require common processing settings.
    keys<-c('remove_duplicates','run_noise_filter','sor_k','sor_m','min_normalized_z_m','csf_cloth_resolution','csf_class_threshold','csf_rigidness','dtm_resolution_m','holdout_train_frac','holdout_seed','holdout_min_ground','holdout_max_ground')
    for(k in keys)if(!isTRUE(all.equal(ma$methodology$settings[[k]],mb$methodology$settings[[k]],tolerance=1e-9)))stop_run('Incompatible processing setting: ',k)
  }else write_log('WARNING','Legacy package: full settings cannot be verified. Review original run_config.json manually.')
  if(!identical(ma$terrain_mode,mb$terrain_mode))write_log('WARNING','Terrain methods differ between periods. Review terrain QC before interpretation.')
  if(ea=='LARGE'&&(is.null(ma$runtime)||is.null(mb$runtime)||!identical(ma$runtime,mb$runtime)))stop_run('LARGE packages require matching R/package versions. Reprocess with the same validated runtime.');if(!is.null(ma$runtime)&&!is.null(mb$runtime)&&!identical(ma$runtime,mb$runtime))write_log('WARNING','R/package versions differ. Validate comparability before interpreting changes.')
  if(deep){aa<-read_metrics_csv(prev_metrics,'PREV');bb<-read_metrics_csv(curr_metrics,'CURR');check_geometry(prev_shp,curr_shp,aa$tree_id,bb$tree_id)}
  if(deep)emit('validation-result',status='success',message=paste('Package',ma$period_code,'and',mb$period_code,'valid for comparison.'))
  invisible(TRUE)
}

run_pipeline<-function(){
  validate_config(FALSE);prev_dir<-normalizePath(inputs$prev_package,winslash='/',mustWork=TRUE);curr_dir<-normalizePath(inputs$curr_package,winslash='/',mustWork=TRUE);mp<-read_manifest(prev_dir);mc<-read_manifest(curr_dir);PREV<-toupper(mp$period_code);CURR<-toupper(mc$period_code)
  set_stage('load','Load period packages',8);write_log('INFO',paste('PREV package:',prev_dir));write_log('INFO',paste('CURR package:',curr_dir));write_log('INFO',paste('Compare:',PREV,'→',CURR))
  prev_csv<-resolve_file(prev_dir,mp$files$metrics_csv);curr_csv<-resolve_file(curr_dir,mc$files$metrics_csv);prev_shp<-resolve_file(prev_dir,mp$files$metrics_shp);curr_shp<-resolve_file(curr_dir,mc$files$metrics_shp)
  a<-read_metrics_csv(prev_csv,'PREV');b<-read_metrics_csv(curr_csv,'CURR');geom<-check_geometry(prev_shp,curr_shp,a$tree_id,b$tree_id);write.csv(geom$displacement,file.path(qc_dir,'tree_xy_qc.csv'),row.names=FALSE)
  write_log('INFO',paste('TREE_ID PREV:',nrow(a),'| CURR:',nrow(b),'| type: character/character'))
  set_stage('join','Join TREE_ID and calculate multi-metric deltas',20);ra<-c('n_all','n_veg','veg_ratio','p95','p99','top10','top20','top30','data_ok','canopy_support','peer_group');for(nm in ra){if(!(nm%in%names(a)))a[[nm]]<-NA;if(!(nm%in%names(b)))b[[nm]]<-NA};names(a)[names(a)%in%ra]<-paste0(names(a)[names(a)%in%ra],'_prev');names(b)[names(b)%in%ra]<-paste0(names(b)[names(b)%in%ra],'_curr');pair<-full_join(a,b,by='tree_id')
  pair<-pair%>%mutate(d_p95=p95_curr-p95_prev,d_p99=p99_curr-p99_prev,d_t10=top10_curr-top10_prev,d_t20=top20_curr-top20_prev,d_t30=top30_curr-top30_prev)
  pair$metric_spread<-apply(pair[,c('d_p95','d_t10','d_t20','d_t30')],1,safe_spread);pair$n_negative<-apply(pair[,c('d_p95','d_t10','d_t20','d_t30')],1,safe_neg);spread_cut<-upper_fence(pair$metric_spread);pair$metric_disagree<-is.finite(pair$metric_spread)&pair$metric_spread>spread_cut
  set_stage('uncertainty','Technical uncertainty proxy',38);sigma_prev<-as_num(mp$terrain_qc$nmad_m);sigma_curr<-as_num(mc$terrain_qc$nmad_m);T_TERRAIN<-if(is.finite(sigma_prev)&&is.finite(sigma_curr))sqrt(sigma_prev^2+sigma_curr^2)else NA_real_;T_METRIC<-if(any(is.finite(pair$metric_spread)))as.numeric(quantile(pair$metric_spread,.95,na.rm=TRUE,names=FALSE))else NA_real_;tt<-c(T_TERRAIN,T_METRIC);tt<-tt[is.finite(tt)];T_TECH<-if(length(tt))max(tt)else NA_real_;write_log('INFO',paste('T_TERRAIN =',ifelse(is.finite(T_TERRAIN),round(T_TERRAIN,4),'NA'),'m'));write_log('INFO',paste('T_METRIC =',ifelse(is.finite(T_METRIC),round(T_METRIC,4),'NA'),'m'));write_log('INFO',paste('T_TECH =',ifelse(is.finite(T_TECH),round(T_TECH,4),'NA'),'m'))
  set_stage('peer','Peer-based lower residual limits',55);peer_prev<-if('peer_group_prev'%in%names(pair))pair$peer_group_prev else rep(NA_character_,nrow(pair));use_peer<-sum(!is.na(peer_prev)&nzchar(peer_prev))>=4L;if(use_peer){pair$peer<-as.character(peer_prev);peer_source<-as.character(mp$peer_field%||%'peer_group')}else{vh<-pair$p95_prev[is.finite(pair$p95_prev)];if(length(vh)>=4L){q<-quantile(vh,probs=c(.25,.5,.75),na.rm=TRUE,names=FALSE);br<-unique(c(-Inf,q,Inf));if(length(br)>=3L&&all(is.finite(br[is.finite(br)]))){pair$peer<-as.character(cut(pair$p95_prev,breaks=br,include.lowest=TRUE,labels=FALSE))}else pair$peer<-'1'}else pair$peer<-'1';peer_source<-'P95_PREV_QUARTILE'};write_log('INFO',paste('Peer source:',peer_source))
  eligible<-pair$canopy_support_prev%in%TRUE & pair$canopy_support_curr%in%TRUE & !pair$metric_disagree & is.finite(pair$d_p95);pls<-list();for(g in unique(pair$peer)){x<-pair$d_p95[eligible&pair$peer==g];x<-x[is.finite(x)];if(!length(x))next;q1<-as.numeric(quantile(x,.25,names=FALSE));q3<-as.numeric(quantile(x,.75,names=FALSE));iq<-IQR(x);lp<-if(length(x)>=4L&&is.finite(iq))q1-1.5*iq else NA_real_;lr<-if(is.finite(lp)&&is.finite(T_TECH))min(lp,-T_TECH)else NA_real_;pls[[length(pls)+1L]]<-data.frame(peer=as.character(g),q1=q1,q3=q3,iqr=iq,lower_peer=lp,n_peer=length(x),lower_residual=lr)};peer_limits<-if(length(pls))bind_rows(pls)else data.frame(peer=character(),q1=numeric(),q3=numeric(),iqr=numeric(),lower_peer=numeric(),n_peer=integer(),lower_residual=numeric());pair<-left_join(pair,peer_limits,by='peer');peer_csv<-file.path(qc_dir,paste0('peer_limits_',PREV,'_',CURR,'.csv'));write.csv(peer_limits,peer_csv,row.names=FALSE)
  set_stage('decision','Decision logic → RECHECK / NO_RECHECK',72);status<-rep('REVIEW',nrow(pair));cond<-!(pair$data_ok_curr%in%TRUE);status[cond]<-'TECH_DATA_GAP_CURRENT';cond<-status=='REVIEW'&!(pair$data_ok_prev%in%TRUE);status[cond]<-'TECH_DATA_GAP_PREVIOUS';cond<-status=='REVIEW'&pair$canopy_support_prev%in%TRUE&!(pair$canopy_support_curr%in%TRUE)&pair$data_ok_curr%in%TRUE;status[cond]<-'CANOPY_LOSS_OR_RECONSTRUCTION';cond<-status=='REVIEW'&!(pair$canopy_support_prev%in%TRUE)&!(pair$canopy_support_curr%in%TRUE)&pair$data_ok_prev%in%TRUE&pair$data_ok_curr%in%TRUE;status[cond]<-'NO_CANOPY_SUPPORT_BOTH';cond<-status=='REVIEW'&pair$metric_disagree%in%TRUE;status[cond]<-'TECH_METRIC_DISAGREEMENT';cond<-status=='REVIEW'&pair$canopy_support_prev%in%TRUE&pair$canopy_support_curr%in%TRUE&is.finite(pair$lower_residual)&is.finite(pair$d_p95)&pair$d_p95<pair$lower_residual&pair$n_negative>=3L;status[cond]<-'NEGATIVE_HEIGHT_OUTLIER';cond<-status=='REVIEW'&pair$canopy_support_prev%in%TRUE&pair$canopy_support_curr%in%TRUE&is.finite(T_TECH)&is.finite(pair$d_p95)&abs(pair$d_p95)<=T_TECH;status[cond]<-'STABLE_NO_DETECTABLE_CHANGE';cond<-status=='REVIEW'&pair$canopy_support_curr%in%TRUE;status[cond]<-'PRESENT_NO_HARD_RESIDUAL';if(!is.finite(T_TECH)||!is.finite(T_TERRAIN)){cond<-status%in%c('STABLE_NO_DETECTABLE_CHANGE','PRESENT_NO_HARD_RESIDUAL');status[cond]<-'TECH_UNCERTAINTY_UNAVAILABLE'};pair$status_detail<-status;pair$recommendation<-ifelse(status%in%c('STABLE_NO_DETECTABLE_CHANGE','PRESENT_NO_HARD_RESIDUAL'),'NO_RECHECK','RECHECK');pair$residual_flag<-pair$recommendation=='RECHECK';write_log('INFO',paste('RECHECK:',sum(pair$residual_flag),'| NO_RECHECK:',sum(!pair$residual_flag)));sc<-sort(table(pair$status_detail),decreasing=TRUE);write_log('INFO',paste('Detail:',paste(names(sc),as.integer(sc),sep='=',collapse=' | ')))
  pair_csv<-file.path(run_dir,paste0('comparison_',PREV,'_',CURR,'.csv'));write.csv(pair,pair_csv,row.names=FALSE,fileEncoding='UTF-8');write_log('INFO',paste('Comparison CSV saved:',pair_csv))
  set_stage('geometry','Build monitoring & recheck geometry',84);sf_prev<-geom$prev;sf_curr<-geom$curr;base_geom<-sf_curr;miss<-setdiff(sf_prev$tree_id,sf_curr$tree_id);if(length(miss))base_geom<-rbind(base_geom,sf_prev[sf_prev$tree_id%in%miss,,drop=FALSE]);attr<-pair%>%transmute(tree_id=as.character(tree_id),p95_prev=p95_prev,p95_curr=p95_curr,d_p95=d_p95,d_p99=d_p99,d_t10=d_t10,d_t20=d_t20,d_t30=d_t30,sprd=metric_spread,nneg=n_negative,can_p=canopy_support_prev,can_c=canopy_support_curr,ttech=T_TECH,status=status_detail,rekom=recommendation,res_flag=residual_flag);pair_sf<-left_join(base_geom,attr,by='tree_id');monitor_shp<-file.path(shp_dir,paste0('monitoring_',PREV,'_',CURR,'.shp'));safe_write_sf(pair_sf,monitor_shp)
  recheck_point<-pair_sf[pair_sf$rekom=='RECHECK',,drop=FALSE];recheck_point_path<-'';recheck_buffer_path<-'';recheck_zone_path<-'';zone_csv<-'';zone_count<-0L;if(nrow(recheck_point)>0L){recheck_point_path<-file.path(shp_dir,paste0('recheck_point_',PREV,'_',CURR,'.shp'));safe_write_sf(recheck_point,recheck_point_path);buffer_m<-as_num(mc$methodology$buffer_radius_m,2);rb<-st_buffer(recheck_point,dist=buffer_m);recheck_buffer_path<-file.path(shp_dir,paste0('recheck_buffer_',PREV,'_',CURR,'.shp'));safe_write_sf(rb,recheck_buffer_path);zg<-st_union(rb);zg<-suppressWarnings(st_cast(zg,'POLYGON'));rz<-st_sf(ZONE_ID=seq_along(zg),geometry=zg);hit<-st_intersects(rz,recheck_point);rz$N_TREE<-lengths(hit);rz$REKOM<-'RECHECK';rz$REASON<-vapply(hit,function(ix){if(!length(ix))return('');paste(sort(unique(recheck_point$status[ix])),collapse='|')},character(1));rz$AREA_M2<-as.numeric(st_area(rz));recheck_zone_path<-file.path(shp_dir,paste0('recheck_zone_',PREV,'_',CURR,'.shp'));rz_shp<-rz;rz_shp$REASON<-substr(rz_shp$REASON,1,254);safe_write_sf(rz_shp,recheck_zone_path);zone_csv<-file.path(run_dir,paste0('recheck_zone_',PREV,'_',CURR,'.csv'));write.csv(st_drop_geometry(rz),zone_csv,row.names=FALSE);zone_count<-nrow(rz)}
  qc_plot_files<-character(0)
  try({
    x<-pair$d_p95[is.finite(pair$d_p95)]
    if(length(x)>1L){f<-file.path(qc_dir,paste0('hist_delta_p95_',PREV,'_',CURR,'.png'));png(f,1600,1000,res=150);hist(x,breaks='FD',main=paste('Delta P95',PREV,'to',CURR),xlab='Delta P95 (m)');abline(v=0,lty=2);if(is.finite(T_TECH))abline(v=c(-T_TECH,T_TECH),lty=3);dev.off();qc_plot_files<-c(qc_plot_files,f)}
  },silent=TRUE)
  set_stage('export','Export comparison package',94);pair_csv<-file.path(run_dir,paste0('comparison_',PREV,'_',CURR,'.csv'));write.csv(pair,pair_csv,row.names=FALSE);detail_counts<-as.list(as.integer(sc));names(detail_counts)<-names(sc);preview<-head(pair[,c('tree_id','p95_prev','p95_curr','d_p95','status_detail','recommendation'),drop=FALSE],25);summary<-list(task='compare',publisher='Fawaid Corp.',app_version=as.character(cfg$app$version%||%'0.8.4'),run_dir=run_dir,prev_period_code=PREV,curr_period_code=CURR,tree_count=nrow(pair),t_terrain_m=T_TERRAIN,t_metric_m=T_METRIC,t_tech_m=T_TECH,metric_spread_cut_m=spread_cut,peer_source=peer_source,delta_p95_median=if(any(is.finite(pair$d_p95)))median(pair$d_p95,na.rm=TRUE)else NA_real_,recheck_count=sum(pair$recommendation=='RECHECK'),no_recheck_count=sum(pair$recommendation=='NO_RECHECK'),recheck_pct=round(mean(pair$recommendation=='RECHECK')*100,2),zone_count=zone_count,status_detail_counts=detail_counts,preview=preview)
  summary_path<-file.path(run_dir,'comparison_summary.json');jsonlite::write_json(summary,summary_path,pretty=TRUE,auto_unbox=TRUE,na='null');report_path<-file.path(run_dir,paste0('report_compare_',PREV,'_',CURR,'.html'));make_report(summary,preview,report_path);outputs<-c(pair_csv,monitor_shp,peer_csv,file.path(qc_dir,'tree_xy_qc.csv'),recheck_point_path,recheck_buffer_path,recheck_zone_path,zone_csv,qc_plot_files,summary_path,report_path,log_path);outputs<-unique(outputs[nzchar(outputs)&file.exists(outputs)]);manifest<-file.path(run_dir,'output_manifest.csv');write.csv(data.frame(file=basename(outputs),path=outputs),manifest,row.names=FALSE);summary$output_files<-unique(c(outputs,manifest));jsonlite::write_json(summary,summary_path,pretty=TRUE,auto_unbox=TRUE,na='null');set_stage('complete',paste('Comparison',PREV,'→',CURR,'completed'),100);emit('result',task='compare',status='success',runDir=run_dir,summaryPath=summary_path,reportPath=report_path,summary=summary);write_log('INFO','Comparison completed.')
}
status_code<-0L
withCallingHandlers(tryCatch({if(mode=='validate'){validate_config(TRUE);set_stage('complete','Comparison validation succeeded',100);emit('validation-result',status='success',message='Both period packages are valid for comparison.')}else run_pipeline()},error=function(e){status_code<<-10L;msg<-conditionMessage(e);try(cat(sprintf('[%s] [FATAL] [%s] %s\n',format(Sys.time(),'%Y-%m-%d %H:%M:%S'),current_stage,msg),file=log_path,append=TRUE),silent=TRUE);emit('fatal',stage=current_stage,message=msg,runDir=run_dir,logPath=log_path)}),warning=function(w){try(write_log('WARNING',conditionMessage(w)),silent=TRUE);invokeRestart('muffleWarning')})
quit(status=status_code)
