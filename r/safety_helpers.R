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

# Write a new layer into a staging directory on the destination volume. Preserve
# all GDAL diagnostics and verify the reopened layer before publishing sidecars.
write_verified_shp <- function(x, path, log=function(level,text) base::message(text)) {
  fail <- function(...) stop(paste0(...),call.=FALSE)
  if (!inherits(x,'sf') || !nrow(x)) fail('Shapefile has no features: ',path)
  if (is.na(sf::st_crs(x)) || any(sf::st_is_empty(x))) fail('Missing CRS or empty geometry: ',path)
  if (dir.exists(path)) fail('Shapefile destination is a directory: ',path)
  parent <- dirname(path)
  if (!dir.exists(parent) && !dir.create(parent,recursive=TRUE)) fail('Cannot create output directory: ',parent)
  # Export map geometry in XY. Heights remain in the full-precision CSV.
  x <- sf::st_zm(x,drop=TRUE,what='ZM')
  attrs <- sf::st_drop_geometry(x)
  if(any(nchar(names(attrs),type='bytes')>10L) || anyDuplicated(tolower(names(attrs)))) fail('Invalid or duplicate DBF field names: ',path)
  for(n in names(attrs)) {
    v <- attrs[[n]]
    if(is.factor(v)) v <- as.character(v)
    if(is.character(v)) {
      v <- enc2utf8(v)
      if(any(nchar(v,type='bytes')>254L,na.rm=TRUE)) fail('DBF text exceeds 254 bytes in field ',n,': ',path)
    }
    if(is.numeric(v) && any(!is.na(v)&!is.finite(v))) {
      log('WARNING',paste('Non-finite numeric values exported as NULL in SHP field',n,'; CSV unchanged.'))
      v[!is.finite(v)] <- NA
    }
    x[[n]] <- v
  }
  if('tree_id'%in%names(x)) x$tree_id <- valid_ids(x$tree_id,'Shapefile TREE_ID')
  stem <- tools::file_path_sans_ext(basename(path))
  stage <- tempfile('.shp-stage-',tmpdir=parent)
  if(!dir.create(stage)) fail('Cannot create shapefile staging directory: ',parent)
  committed <- FALSE
  on.exit(if(committed || !dir.exists(file.path(stage,'backup'))) unlink(stage,recursive=TRUE) else log('WARNING',paste('Prior sidecar backup retained in',stage)),add=TRUE)
  staged <- file.path(stage,basename(path))
  log('INFO',paste('Writing',nrow(x),'features to',path))
  warnings <- character()
  tryCatch(withCallingHandlers(sf::st_write(x,staged,driver='ESRI Shapefile',append=FALSE,quiet=FALSE,layer_options='ENCODING=UTF-8'),warning=function(w){
    warnings <<- c(warnings,conditionMessage(w)); log('WARNING',paste('GDAL:',conditionMessage(w))); invokeRestart('muffleWarning')
  }),error=function(e) fail('Shapefile write failed: ',path,' | ',conditionMessage(e),if(length(warnings))paste0(' | GDAL: ',paste(unique(warnings),collapse=' | '))else '', ' | Check free disk space, folder permissions and GIS file locks.'))
  if(length(warnings)) fail('Shapefile writer reported warnings; output not committed: ',paste(unique(warnings),collapse=' | '))
  check <- function(p) {
    base <- tools::file_path_sans_ext(p)
    required <- paste0(base,c('.shp','.shx','.dbf','.prj','.cpg'))
    if(!all(file.exists(required))||any(file.info(required)$size<=0)) fail('Missing or empty shapefile sidecar: ',p)
    y <- sf::st_read(p,quiet=TRUE)
    if(nrow(y)!=nrow(x)||!isTRUE(sf::st_crs(y)==sf::st_crs(x))||!all(names(attrs)%in%names(y))||any(sf::st_is_empty(y))) fail('Shapefile read-back verification failed: ',p)
    if('tree_id'%in%names(x)&&!identical(enc2utf8(as.character(y$tree_id)),enc2utf8(as.character(x$tree_id)))) fail('TREE_ID changed during SHP export: ',p)
    if(all(sf::st_geometry_type(x)=='POINT')) {
      a<-sf::st_coordinates(x);b<-sf::st_coordinates(y)
      if(!identical(dim(a),dim(b))||any(!is.finite(b))||any(abs(a-b)>1e-8))fail('Point XY changed during SHP export: ',p)
    }
    invisible(TRUE)
  }
  check(staged)
  # Remove only sidecars for this exact layer. A locked output fails explicitly.
  existing <- list.files(parent,all.files=TRUE,full.names=TRUE)
  existing <- existing[tolower(tools::file_path_sans_ext(basename(existing)))==tolower(stem)&tolower(tools::file_ext(existing))%in%c('shp','shx','dbf','prj','cpg','qpj','sbn','sbx','qix')]
  if(length(existing)) {
    backup <- file.path(stage,'backup');dir.create(backup)
    if(!all(file.copy(existing,backup))) fail('Cannot back up previous SHP sidecars: ',path)
    if(any(!file.remove(existing))) fail('Cannot replace existing SHP sidecars. Close ArcGIS/QGIS: ',path)
  }
  files <- list.files(stage,full.names=TRUE);files <- files[!dir.exists(files)]
  if(!all(file.copy(files,parent,overwrite=FALSE))) fail('Cannot publish shapefile sidecars: ',path,' | Check disk space and write permissions.')
  check(path)
  committed <- TRUE
  log('INFO',paste('Verified shapefile:',path,'| features:',nrow(x)))
  invisible(path)
}
