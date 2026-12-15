options(warn=1)
suppressPackageStartupMessages({library(jsonlite);library(sf);library(dplyr)})
source('r/safety_helpers.R')
source('r/large_common.R')
# CLI integers must remain decimal strings even when R prefers scientific notation.
old_scipen <- getOption('scipen'); options(scipen=-999)
counts <- c(1, 300, 500000, 1000000, 10000000, 2147483648, 3000000000)
stopifnot(identical(vapply(counts, stream_count_arg, character(1)),
  c('1','300','500000','1000000','10000000','2147483648','3000000000')))
for (bad in list(NA_real_, Inf, 0, -1, 1.5, 2^53, c(1,2)))
  stopifnot(inherits(try(stream_count_arg(bad), silent=TRUE), 'try-error'))
stopifnot(identical(c('--tile',stream_count_arg(100),'--batch',stream_count_arg(500000),'--limit',stream_count_arg(1000000)),
  c('--tile','100','--batch','500000','--limit','1000000')))
options(scipen=old_scipen)
stopifnot(identical(valid_ids(c('001','002')),c('001','002')))
stopifnot(inherits(try(valid_ids(c('001',' 001')),silent=TRUE),'try-error'))
stopifnot(inherits(try(valid_ids(c('')),silent=TRUE),'try-error'))
root<-tempfile('lidr-regression-');dir.create(root);on.exit_dummy<-NULL
test_sf<-st_as_sf(data.frame(tree_id=c('0001','0002'),peer_grp=c('Blok \u00e9','A'),p95=c(1.25,NA_real_),x=c(500000,500002),y=c(9300000,9300000)),coords=c('x','y'),crs=32748)
write_verified_shp(test_sf,file.path(root,'export_test.shp'))
check_sf<-st_read(file.path(root,'export_test.shp'),quiet=TRUE)
stopifnot(identical(check_sf$tree_id,c('0001','0002')),isTRUE(all.equal(check_sf$p95,test_sf$p95)))
cp<-file.path(root,'checkpoint.rds');atomic_rds(list(a=1:3),cp);stopifnot(identical(readRDS(cp),list(a=1:3)))
stopifnot(inherits(try(atomic_rds(1,cp),silent=TRUE),'try-error'))
# Parse each backend before running.
for(f in list.files('r',pattern='[.]R$',full.names=TRUE))parse(f)
parse('scripts/recover_metrics_shp.R')
mk_pkg<-function(code,old=FALSE,shift=0){
  dir<-file.path(root,code);dir.create(dir);dir.create(file.path(dir,'shapefile'))
  ids<-as.character(1:5);h<-c(1,1.2,1.3,1.4,NA_real_)
  d<-data.frame(tree_id=ids,n_all=c(100,100,100,100,0),n_veg=c(50,50,50,50,0),veg_ratio=c(.5,.5,.5,.5,NA),p95=h,p99=h+.02,top10=h+.01,top20=h,top30=h-.01,data_ok=TRUE,canopy_support=c(TRUE,TRUE,TRUE,TRUE,FALSE),peer_group='A')
  write.csv(d,file.path(dir,'metrics.csv'),row.names=FALSE)
  g<-st_as_sf(data.frame(tree_id=if(old)as.integer(ids)else ids,x=500000+seq_along(ids)*10+shift,y=9300000),coords=c('x','y'),crs=32748)
  st_write(g,file.path(dir,'shapefile','metrics.shp'),quiet=TRUE)
  m<-list(package_type=if(old)'SAWITHEIGHT_PERIOD'else 'LIDR_MONITORING_PERIOD',period_code=code,xy_alignment_confirmed=TRUE,terrain_mode='CSF_TIN',methodology=list(estimator='P95',buffer_radius_m=2,min_veg_h_m=.3,normalized_height=TRUE),terrain_qc=list(nmad_m=.02),files=list(metrics_csv='metrics.csv',metrics_shp='shapefile/metrics.shp'))
  write_json(m,file.path(dir,'period_manifest.json'),auto_unbox=TRUE,pretty=TRUE);dir
}
a<-mk_pkg('P1',TRUE);b<-mk_pkg('P2');c<-mk_pkg('P3',shift=.2)
run_compare<-function(curr,expected,expected_message='XY tolerance'){
  dest<-tempfile('compare-',tmpdir=root);dir.create(dest);cfg<-list(task='compare',app=list(version='0.8.4',run_dir=dest),inputs=list(prev_package=a,curr_package=curr,output_root=root),parameters=list(xy_tolerance_m=.05));f<-file.path(dest,'run_config.json');write_json(cfg,f,auto_unbox=TRUE)
  exe<-file.path(R.home('bin'),if(.Platform$OS.type=='windows')'Rscript.exe'else'Rscript');log<-suppressWarnings(system2(exe,shQuote(c('r/compare_pipeline.R','run',f)),stdout=TRUE,stderr=TRUE));status<-attr(log,'status');if(is.null(status))status<-0L
  if(status!=expected){cat(paste(log,collapse='\n'));stop('Unexpected compare exit status: ',status)}
  if(expected==0L){d<-read.csv(file.path(dest,'comparison_P1_P2.csv'),stringsAsFactors=FALSE);stopifnot(nrow(d)==5,d$recommendation[5]=='RECHECK',all(d$recommendation[1:4]=='NO_RECHECK'));stopifnot(file.exists(file.path(dest,'qc','tree_xy_qc.csv')))}
  else stopifnot(any(grepl(expected_message,log,fixed=TRUE)))
}
run_compare(b,0L);run_compare(c,10L)
# Mixed engine must never silently enter the monitoring decision stage.
f<-file.path(b,'period_manifest.json');m<-fromJSON(f,simplifyVector=FALSE);m$methodology$engine<-'LARGE';m$methodology$large_settings<-list(algorithm_revision='disk-v1-exact-z',tile_m=50,halo_m=20);write_json(m,f,auto_unbox=TRUE,pretty=TRUE)
run_compare(b,10L,'Processing engines differ')
cat('R regression checks passed.\n')
unlink(root,recursive=TRUE)
