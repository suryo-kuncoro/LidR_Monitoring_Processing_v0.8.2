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
