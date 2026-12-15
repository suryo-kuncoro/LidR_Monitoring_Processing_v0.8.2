# Recover only the metrics shapefile from a failed pre-HF2 period run.
# Run from the project root in RStudio, using the ORIGINAL unchanged tree source.
# This deliberately does not manufacture a period manifest or certify the package.
source('r/safety_helpers.R')
recover_metrics_shp <- function(run_dir, confirm_unchanged_tree_source=FALSE) {
  if(!isTRUE(confirm_unchanged_tree_source)) stop('Confirm that the original TREE_ID source has not changed since processing.',call.=FALSE)
  cfg_path <- file.path(run_dir,'run_config.json')
  cfg <- jsonlite::fromJSON(cfg_path,simplifyVector=FALSE)
  p <- cfg$parameters; inputs <- cfg$inputs
  period <- toupper(as.character(p$period_code))
  if(length(period)!=1L||is.na(period)||!grepl('^[A-Z0-9]{1,3}$',period)) stop('Invalid period code.')
  f <- file.path(run_dir,paste0('metrics_',period,'.csv'))
  hdr <- names(read.csv(f,nrows=0,check.names=FALSE))
  required <- c('tree_id','peer_group','n_all','n_veg','veg_ratio','p95','p99','top10','top20','top30','data_ok','canopy_support')
  if(!all(required%in%hdr)) stop('Metrics CSV is missing required columns.')
  cc <- rep(NA_character_,length(hdr));cc[match(c('tree_id','peer_group'),hdr)] <- 'character'
  m <- read.csv(f,colClasses=cc,check.names=FALSE,stringsAsFactors=FALSE)
  m$tree_id <- valid_ids(m$tree_id,'Metrics TREE_ID')
  trees <- sf::st_read(inputs$tree_points,quiet=TRUE)
  if(!p$tree_id_field%in%names(trees)) stop('Original TREE_ID field not found.')
  ids <- valid_ids(trees[[p$tree_id_field]],'Original TREE_ID')
  if(nrow(m)!=nrow(trees)||!setequal(ids,m$tree_id)) stop('CSV and original TREE_ID sets differ. Do not recover by row order.')
  if(any(sf::st_is_empty(trees))||!all(sf::st_geometry_type(trees)=='POINT')) stop('Original tree input must contain non-empty points.')
  dtm_file <- if(identical(p$terrain_mode,'EXTERNAL_DTM')) inputs$external_dtm else file.path(run_dir,paste0('DTM_',period,'.tif'))
  if(!file.exists(dtm_file)) stop('Original terrain raster is unavailable; cannot verify target CRS.')
  target <- sf::st_crs(terra::crs(terra::rast(dtm_file)))
  require_metric_crs(target,'Original terrain CRS')
  trees <- sf::st_transform(trees,target)
  xy <- sf::st_coordinates(trees); if(any(!is.finite(xy[,1:2]))) stop('Non-finite tree coordinates.')
  m <- m[match(ids,m$tree_id),,drop=FALSE]
  a <- data.frame(tree_id=m$tree_id,peer_grp=substr(m$peer_group,1,40),n_all=m$n_all,n_veg=m$n_veg,veg_ratio=m$veg_ratio,p95=m$p95,p99=m$p99,t10=m$top10,t20=m$top20,t30=m$top30,data_ok=m$data_ok,can_sup=m$canopy_support,stringsAsFactors=FALSE)
  out <- sf::st_sf(a,geometry=sf::st_geometry(trees))
  path <- file.path(run_dir,'recovered_shapefile',paste0('metrics_',period,'.shp'))
  write_verified_shp(out,path)
  message('Recovered ',nrow(out),' metrics features: ',path)
  message('Recovery only. No period manifest created. Validate the original run before comparison.')
  invisible(path)
}
