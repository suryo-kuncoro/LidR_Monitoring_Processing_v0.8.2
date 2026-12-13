options(warn = 1)
json_string <- function(x) encodeString(as.character(x), quote = '"')
emit <- function(type, message, level = 'info', progress = NULL) {
  fields <- c(paste0('"type":', json_string(type)), paste0('"level":', json_string(level)), paste0('"message":', json_string(message)))
  if (!is.null(progress)) fields <- c(fields, paste0('"progress":', as.numeric(progress)))
  cat('APP_EVENT:{', paste(fields, collapse = ','), '}\n', sep = ''); flush.console()
}
required <- c('jsonlite', 'lidR', 'terra', 'sf', 'dplyr', 'RCSF')
minor <- paste(R.version$major, strsplit(R.version$minor, '\\.')[[1]][1], sep = '.')
local_appdata <- Sys.getenv('LOCALAPPDATA', unset = '')
user_lib <- Sys.getenv('R_LIBS_USER', unset = '')
if (!nzchar(user_lib) || grepl('%', user_lib, fixed = TRUE)) user_lib <- if (nzchar(local_appdata)) file.path(local_appdata, 'R', 'win-library', minor) else file.path(path.expand('~'), 'R', 'win-library', minor)
dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(user_lib)) { emit('fatal', paste('Cannot create user library:', user_lib), 'error'); quit(status = 2) }
.libPaths(c(user_lib, .libPaths()))
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (!length(missing)) { emit('package-install', 'All required R packages are available.', 'success', 100); quit(status = 0) }
if (getRversion() < '4.4.0' && 'lidR' %in% missing) {
  emit('fatal', 'lidR is unavailable in this legacy R installation. Use a supported R runtime or the self-contained build.', 'error')
  quit(status = 3)
}
repos <- c(RLIDAR = 'https://r-lidar.r-universe.dev', CRAN = 'https://cloud.r-project.org')
emit('package-install', paste('Packages to install:', paste(missing, collapse = ', ')), 'info', 5)
ok <- TRUE
for (i in seq_along(missing)) {
  pkg <- missing[i]; pct <- 5 + round((i - 1) / length(missing) * 85)
  emit('package-install', paste('Installing', pkg, '...'), 'info', pct)
  tryCatch(utils::install.packages(pkg, lib = user_lib, repos = repos, dependencies = c('Depends','Imports','LinkingTo'), type = .Platform$pkgType), error = function(e) { ok <<- FALSE; emit('log', paste('Failed to install', pkg, ':', conditionMessage(e)), 'error') })
}
still_missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (!ok || length(still_missing)) { emit('fatal', paste('Installation incomplete:', paste(still_missing, collapse = ', ')), 'error'); quit(status = 4) }
emit('package-install', 'All required R packages were installed.', 'success', 100)
quit(status = 0)
