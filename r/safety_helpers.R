# Read fixed public header without constructing a LAS object.
read_header_count <- function(path, enforce_limit=TRUE) {
  con <- file(path,'rb'); on.exit(close(con)); h <- readBin(con,'raw',n=375L)
  if(length(h)<227L || rawToChar(h[1:4])!='LASF') stop('Invalid LAS/LAZ header.',call.=FALSE)
  u <- function(offset,n) sum(as.numeric(h[offset+seq_len(n)])*256^(seq_len(n)-1))
  major <- u(24,1); minor <- u(25,1); hs <- u(94,2); offset <- u(96,4)
  if(major!=1 || minor>4 || hs<227 || offset<hs || offset>file.info(path)$size) stop('Invalid LAS version or header offsets.',call.=FALSE)
  legacy <- u(107,4); count <- legacy
  if(minor==4) {if(length(h)<375L||hs<375)stop('Truncated LAS 1.4 header.',call.=FALSE); lo<-u(247,4);hi<-u(251,4); if(hi>0||lo>0)count<-hi*4294967296+lo}
  if(!is.finite(count)||count<=0||count>2^53-1)stop('Empty or invalid point cloud.',call.=FALSE)
  if(enforce_limit&&count>2147483647)stop('Point count exceeds the global engine signed 32-bit limit. Select LARGE or use smaller datasets.',call.=FALSE)
  if(.Machine$sizeof.pointer!=8)stop('A 64-bit R runtime is required.',call.=FALSE)
  count
}
valid_ids <- function(x,label='TREE_ID') {
  x<-trimws(as.character(x)); if(!length(x)||any(is.na(x)|!nzchar(x)))stop(paste(label,'contains missing/blank IDs.'),call.=FALSE)
  if(anyDuplicated(x))stop(paste(label,'contains duplicate IDs.'),call.=FALSE)
  if(any(nchar(x,type='bytes')>254L))stop(paste(label,'exceeds Shapefile DBF text width (254 bytes).'),call.=FALSE)
  x
}
require_metric_crs <- function(x,label='CRS') {
  if(is.na(x)||isTRUE(sf::st_is_longlat(x)))stop(paste(label,'must be a projected CRS in metres.'),call.=FALSE)
  unit<-tolower(as.character(x$units_gdal)); if(length(unit)!=1L||is.na(unit)||!unit%in%c('metre','meter','metres','meters','m'))stop(paste(label,'must use metres.'),call.=FALSE)
  invisible(TRUE)
}
atomic_rds <- function(x,path) {
  tmp<-paste0(path,'.tmp'); on.exit(unlink(tmp),add=TRUE)
  saveRDS(x,tmp,compress=FALSE)
  if(file.exists(path))stop('Checkpoint already exists; refusing overwrite.',call.=FALSE)
  if(!file.rename(tmp,path))stop('Cannot commit checkpoint.',call.=FALSE)
}
# Full content digests (including shapefile sidecars) and runtime versions bind a checkpoint to exact inputs.
input_identity <- function(inputs,parameters) {
  paths<-c(inputs$point_cloud,inputs$tree_points)
  if(identical(parameters$terrain_mode,'EXTERNAL_DTM'))paths<-c(paths,inputs$external_dtm)
  if(tolower(tools::file_ext(inputs$tree_points))=='shp') {
    stem<-tools::file_path_sans_ext(basename(inputs$tree_points)); parent<-dirname(inputs$tree_points)
    candidates<-list.files(parent,full.names=TRUE); paths<-c(paths,candidates[tolower(tools::file_path_sans_ext(basename(candidates)))==tolower(stem)&tolower(tools::file_ext(candidates))%in%c('shp','dbf','shx','prj','cpg','qpj')])
  }
  paths<-sort(unique(normalizePath(paths,winslash='/',mustWork=TRUE))); digests<-tools::md5sum(paths)
  if(anyNA(digests))stop('Unable to fingerprint checkpoint inputs.',call.=FALSE)
  list(inputs=as.list(digests),parameters=parameters,r=R.version.string,packages=as.list(vapply(c('lidR','sf','terra','dplyr','RCSF'),function(x)as.character(utils::packageVersion(x)),character(1))))
}
