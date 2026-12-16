suppressPackageStartupMessages({library(lidR);library(sf);library(terra);library(jsonlite)})
root<-tempfile('large period ');dir.create(root)
# A point buffer crossing x=500100: 4 canopy points, all z=2 m above ground.
x<-seq(500090,500110,by=.5);y<-seq(9200000,9200020,by=.5);g<-expand.grid(X=x,Y=y);g$Z<-10;g$Classification<-2L
crown<-data.frame(X=c(500099.5,500099.75,500100,500100.5),Y=9200010,Z=12,Classification=1L)
las<-LAS(rbind(g,crown));st_crs(las)<-32748
# Exercise the selective-read path against real custom dimensions, as found in SfM files.
las<-add_lasattribute(las,seq_len(npoints(las)),'SfMConfidence','Synthetic confidence')
f<-file.path(root,'input.laz');writeLAS(las,f)
source('r/large_common.R')
# Simulate an orphaned Extra Bytes descriptor explicitly; keep the original XYZ scales.
probe<-readLAS(f);probe@data[['SfMConfidence']]<-NULL
fixed<-large_clean_las(probe);stopifnot(identical(fixed$X,probe$X),identical(fixed$Y,probe$Y),identical(fixed$Z,probe$Z),is.null(fixed@header@VLR$Extra_Bytes),isTRUE(st_crs(fixed)==st_crs(probe)))
probe_out<-file.path(root,'clean_header.laz');writeLAS(fixed,probe_out);check<-readLAS(probe_out)
stopifnot(npoints(check)==npoints(las),isTRUE(st_crs(check)==st_crs(las)),isTRUE(all.equal(check$X,las$X,tolerance=0)),isTRUE(all.equal(check$Y,las$Y,tolerance=0)),isTRUE(all.equal(check$Z,las$Z,tolerance=0)))
trees<-st_as_sf(data.frame(TREE_ID=c('0001','0002'),x=c(500100,500106),y=c(9200010,9200010)),coords=c('x','y'),crs=32748);shp<-file.path(root,'trees.shp');st_write(trees,shp,quiet=TRUE)
r<-rast(xmin=500080,xmax=500120,ymin=9199990,ymax=9200030,resolution=.5,crs=st_crs(32748)$wkt);values(r)<-10;dtm<-file.path(root,'dtm.tif');writeRaster(r,dtm)
run<-file.path(root,'out');dir.create(run);cfg<-list(app=list(run_dir=run,version='0.8.4'),inputs=list(point_cloud=f,tree_points=shp,output_root=root,external_dtm=dtm),parameters=list(period_code='P1',tree_id_field='TREE_ID',xy_alignment_confirmed=TRUE,terrain_mode='EXTERNAL_DTM',processing_mode='LARGE',spatial_tile_m=100,spatial_halo_m=20,max_window_points=1000000,stream_batch_points=300,buffer_radius_m=2,min_veg_h_m=.3,run_noise_filter=FALSE,remove_duplicates=FALSE,holdout_min_ground=20,holdout_max_ground=2000,create_nchm=FALSE,create_qc_plots=FALSE,save_normalized_laz=TRUE,threads=1))
cf<-file.path(run,'config.json');write_json(cfg,cf,auto_unbox=TRUE)
rc<-system2(file.path(R.home('bin'),'Rscript.exe'),args=c('r/period_pipeline.R','run',shQuote(cf)),stdout='',stderr='');stopifnot(rc==0)
m<-read.csv(file.path(run,'metrics_P1.csv'),colClasses=c(tree_id='character'));stopifnot(nrow(m)==2,m$tree_id[1]=='0001',m$n_veg[1]==4,abs(m$p95[1]-2)<.01,m$n_veg[2]==0)
q<-read.csv(file.path(run,'qc','tile_qc.csv'));stopifnot(sum(q$input)==npoints(las),sum(q$normalized)==npoints(las));stopifnot(file.exists(file.path(run,'period_manifest.json')))
manifest<-fromJSON(file.path(run,'period_manifest.json'));stopifnot(manifest$methodology$engine=='LARGE',manifest$methodology$large_settings$algorithm_revision=='disk-v1-exact-z')
# Test reuse of a completed legacy raw split in a fresh folder. No re-split or modification of old tiles.
legacy<-file.path(root,'legacy');dir.create(file.path(legacy,'work_tiles'),recursive=TRUE)
legacy_cfg<-cfg;legacy_cfg$task<-'period';legacy_cfg$app$run_dir<-legacy;write_json(legacy_cfg,file.path(legacy,'run_config.json'),auto_unbox=TRUE)
raw<-file.path(legacy,'work_tiles','raw');lines<-system2(Sys.getenv('LIDR_STREAM_EXE'),shQuote(c('split',f,raw,'--tile','100','--batch','300','--limit','1000000')),stdout=TRUE,stderr=TRUE)
stopifnot(is.null(attr(lines,'status')));writeLines(lines,file.path(legacy,'analysis.log'));before<-tools::md5sum(list.files(raw,full.names=TRUE))
reuse_run<-file.path(root,'reuse');dir.create(reuse_run);reuse_cfg<-legacy_cfg;reuse_cfg$app$run_dir<-reuse_run;reuse_cfg$raw_reuse_from<-legacy;reuse_cf<-file.path(reuse_run,'run_config.json');write_json(reuse_cfg,reuse_cf,auto_unbox=TRUE)
rc<-system2(file.path(R.home('bin'),'Rscript.exe'),args=c('r/period_pipeline.R','run',shQuote(reuse_cf)),stdout='',stderr='');stopifnot(rc==0,identical(before,tools::md5sum(list.files(raw,full.names=TRUE))))
reuse_m<-read.csv(file.path(reuse_run,'metrics_P1.csv'),colClasses=c(tree_id='character'));stopifnot(isTRUE(all.equal(m,reuse_m,tolerance=1e-9)))
stopifnot(any(grepl('Reused raw split:',readLines(file.path(reuse_run,'analysis.log')),fixed=TRUE)))
# Exercise GLOBAL on the same small cloud; compare exact metrics for a fixed external DTM.
run2<-file.path(root,'global');dir.create(run2);cfg$app$run_dir<-run2;cfg$parameters$processing_mode<-'GLOBAL';cf2<-file.path(run2,'config.json');write_json(cfg,cf2,auto_unbox=TRUE)
# Force a destination collision after metrics, then recover without the source point cloud.
dir.create(file.path(run2,'shapefile','metrics_P1.shp'),recursive=TRUE)
rc<-system2(file.path(R.home('bin'),'Rscript.exe'),args=c('r/period_pipeline.R','run',shQuote(cf2)),stdout='',stderr='');stopifnot(rc!=0,file.exists(file.path(run2,'export_state.rds')),file.exists(file.path(run2,'metrics_P1.csv')),!file.exists(file.path(run2,'period_manifest.json')))
unlink(file.path(run2,'shapefile','metrics_P1.shp'),recursive=TRUE)
unlink(f)
rc<-system2(file.path(R.home('bin'),'Rscript.exe'),args=c('r/period_pipeline.R','resume',shQuote(cf2)),stdout='',stderr='');stopifnot(rc==0,file.exists(file.path(run2,'period_manifest.json')))

m2<-read.csv(file.path(run2,'metrics_P1.csv'),colClasses=c(tree_id='character'));stopifnot(isTRUE(all.equal(m[c('tree_id','n_all','n_veg','p95','p99','top10','top20','top30')],m2[c('tree_id','n_all','n_veg','p95','p99','top10','top20','top30')],tolerance=1e-9)))
cat('LARGE period tile boundary and fixed-terrain GLOBAL metric consistency test passed.\n');unlink(root,recursive=TRUE)
