# Serialize integer-valued CLI arguments before c() coerces them to character.
# sprintf avoids scientific notation and preserves whole counts beyond int32.
stream_count_arg <- function(x) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < 1 || x > 2^53 - 1 || x != floor(x))
    stop('Streaming count must be a positive, exactly representable whole number.', call.=FALSE)
  sprintf('%.0f', x)
}
# Native streaming helper: only bounded batches are decoded.
stream_call <- function(args) {
  exe <- Sys.getenv('LIDR_STREAM_EXE',unset='')
  if(!nzchar(exe)||!file.exists(exe)) stop('Bundled LAS streaming helper not found. Use the GitHub Windows build.',call.=FALSE)
  prior<-Sys.getenv('LIDR_STREAM_LOG',unset='');on.exit(Sys.setenv(LIDR_STREAM_LOG=prior),add=TRUE);Sys.setenv(LIDR_STREAM_LOG=log_path)
  rc <- system2(exe,args=vapply(as.character(args),shQuote,character(1)),stdout='',stderr='')
  if(!identical(as.integer(rc),0L))stop('Streaming operation failed. Review STREAM log; partial output is not a valid package.',call.=FALSE)
  invisible(TRUE)
}
inspect_stream <- function(path) {
  tmp<-tempfile('las-header-',fileext='.json');on.exit(unlink(tmp),add=TRUE)
  stream_call(c('inspect',path,tmp));x<-jsonlite::fromJSON(tmp,simplifyVector=FALSE)
  n<-as.numeric(x$points);if(!is.finite(n)||n<=0||n>2^53-1||n!=read_header_count(path,FALSE))stop('Streaming header count mismatch.',call.=FALSE)
  cr<-if(is.null(x$crs_wkt))sf::st_crs(NA)else sf::st_crs(x$crs_wkt)
  list(n=n,crs=cr,scales=x$scales)
}
choose_engine <- function(p,n) {
  e<-toupper(as.character(p$processing_mode %||% 'GLOBAL'))
  if(!e%in%c('GLOBAL','AUTO','LARGE'))stop_run('Invalid processing engine.')
  if(e=='AUTO') e<-if(n>as_num(p$standard_max_points,10000000)||n>2147483647)'LARGE' else 'GLOBAL'
  if(e=='GLOBAL'&&n>2147483647)stop_run('GLOBAL point count exceeds signed 32-bit limit. Select LARGE.')
  e
}

# LARGE deliberately operates on XYZ and Classification, not arbitrary LAS Extra Bytes.
# Build a consistent working/export header from the columns that actually exist.
# Explicit source scales and offsets avoid LAS()'s default coordinate quantization.
# Original files and raw tiles remain untouched.
large_clean_las <- function(las) {
  if (!inherits(las, 'LAS') || lidR::npoints(las) < 1) stop('Expected a nonempty LAS tile.',call.=FALSE)
  needed <- c('X','Y','Z','Classification')
  if (!all(needed %in% names(las))) stop('Missing required XYZ/Classification columns.',call.=FALSE)
  d <- data.frame(X=las$X,Y=las$Y,Z=las$Z,Classification=as.integer(las$Classification))
  if (anyNA(d$Classification) || any(d$Classification<0L | d$Classification>255L)) stop('Invalid LAS classification.',call.=FALSE)
  h <- rlas::header_create(d)
  old <- las@header@PHB
  for (axis in c('X','Y','Z')) {
    for (suffix in c(' scale factor',' offset')) {
      key <- paste0(axis,suffix); val <- old[[key]]
      if (length(val)!=1L || !is.finite(val) || (suffix==' scale factor' && val<=0)) stop('Invalid LAS coordinate encoding: ',key,call.=FALSE)
      h[[key]] <- val
    }
    q <- (d[[axis]]-h[[paste0(axis,' offset')]])/h[[paste0(axis,' scale factor')]]
    if (any(!is.finite(q)) || any(round(q) < -2147483648 | round(q) > 2147483647)) stop('XYZ does not fit original LAS scale/offset.',call.=FALSE)
  }
  # Format 0 contains the selected standard fields. Preserve support for extended
  # classification codes by using format 6 when necessary (no custom dimensions).
  if (any(d$Classification>31L)) {
    h[['Point Data Format ID']] <- 6L
    h[['Point Data Record Length']] <- 30L
    h[['Version Minor']] <- 4L
    h[['Header Size']] <- 375L
    h[['Offset to point data']] <- 375L
    h[['Number of points by return']] <- rep(0L,15L)
  }
  cr <- sf::st_crs(las)
  if (h[['Version Minor']] == 4L || is.na(cr$epsg)) {
    h[['Version Minor']] <- 4L
    h[['Header Size']] <- 375L
    h[['Offset to point data']] <- 375L
    h[['Number of points by return']] <- rep(0L,15L)
    h[['Global Encoding']][['WKT']] <- TRUE
  }
  out <- lidR::LAS(d,header=h,check=FALSE,index=las@index)
  out <- sf::`st_crs<-`(out,cr)
  if (!isTRUE(sf::st_crs(out)==cr)) stop('Working LAS CRS reconstruction failed.',call.=FALSE)
  if (lidR::npoints(out)!=lidR::npoints(las) ||
      !identical(out$X,las$X) || !identical(out$Y,las$Y) || !identical(out$Z,las$Z) ||
      !identical(as.integer(out$Classification),as.integer(las$Classification)))
    stop('Working LAS header reconstruction changed point data.',call.=FALSE)
  out
}

# A legacy HF2 raw catalog has a completion marker but no original content hash.
# Reuse is explicitly approved by the operator. Verify its recorded config, counts,
# expected names, completion log, and raw file headers; never modify the old folder.
large_reuse_index <- function(prior, cfg, tile, input_n) {
  prior <- normalizePath(prior,winslash='/',mustWork=TRUE)
  old <- jsonlite::fromJSON(file.path(prior,'run_config.json'),simplifyVector=FALSE)
  if (!identical(old$task,'period') || !identical(old$inputs,cfg$inputs) || !identical(old$parameters,cfg$parameters) ||
      file.exists(file.path(prior,'period_manifest.json'))) stop_run('Raw catalog reuse requires the original incomplete period and identical inputs/settings.')
  raw <- file.path(prior,'work_tiles','raw'); manifest <- file.path(raw,'tiles.csv')
  if (!file.exists(manifest)) stop_run('Raw split completion marker is missing.')
  ix <- read.csv(manifest,colClasses=c('numeric','numeric','numeric','character'),stringsAsFactors=FALSE)
  if (!identical(names(ix),c('ix','iy','n','file')) || !nrow(ix) || anyNA(ix) ||
      any(!is.finite(ix$ix)|!is.finite(ix$iy)|!is.finite(ix$n)) || any(ix$n<=0|ix$n!=floor(ix$n)|ix$ix!=floor(ix$ix)|ix$iy!=floor(ix$iy)) ||
      sum(ix$n)!=input_n || anyDuplicated(paste(ix$ix,ix$iy)) ||
      !identical(ix$file,sprintf('tile_%.0f_%.0f.las',ix$ix,ix$iy))) stop_run('Invalid legacy raw tile manifest.')
  loglines <- readLines(file.path(prior,'analysis.log'),warn=FALSE)
  marker <- sprintf('Split complete: %.0f points across %d tiles',input_n,nrow(ix))
  if (!any(grepl(marker,gsub(',', '',loglines,fixed=TRUE),fixed=TRUE))) stop_run('Original completed split could not be verified in analysis.log.')
  if (is.na(file.info(cfg$inputs$point_cloud)$mtime) || file.info(cfg$inputs$point_cloud)$mtime > file.info(manifest)$mtime) stop_run('Source LAS is newer than the raw tile manifest. Re-split required.')
  paths <- file.path(raw,ix$file)
  if (!all(file.exists(paths))) stop_run('Missing raw tiles. Re-split required.')
  write_log('INFO',sprintf('Verifying %.0f existing raw tile headers; the source LAS is not re-read.',nrow(ix)))
  for (j in seq_len(nrow(ix))) {
    if (read_header_count(paths[j],FALSE)!=ix$n[j]) stop_run('Raw tile count mismatch: ',ix$file[j])
    if(j%%1000L==0L)write_log('INFO',sprintf('Raw tile headers checked: %d/%d',j,nrow(ix)))
  }
  list(raw=raw,index=ix)
}
