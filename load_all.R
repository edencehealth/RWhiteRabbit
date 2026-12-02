# Load RWhiteRabbit without installing it.
#
#   pkg_dir <- "C:/path/to/RWhiteRabbit"      # folder containing this file
#   source(file.path(pkg_dir, "load_all.R"))
#
# If pkg_dir is not set, the folder of this file is used when it can be
# determined (source() from RStudio or Rscript), otherwise the working directory.
# Useful where install.packages() from a local folder is not allowed.
local({
  `%||%` <- function(a, b) if (is.null(a)) b else a
  dir <- if (exists("pkg_dir", envir = globalenv())) get("pkg_dir", envir = globalenv()) else NULL
  if (is.null(dir)) {
    this_file <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL) %||%
      tryCatch(sys.frames()[[1]]$ofile, error = function(e) NULL)
    dir <- if (!is.null(this_file)) dirname(normalizePath(this_file)) else getwd()
  }
  if (!file.exists(file.path(dir, "DESCRIPTION")) || !dir.exists(file.path(dir, "R")))
    stop("RWhiteRabbit package folder not found at '", dir,
         "'. Set pkg_dir <- \"<path to RWhiteRabbit>\" before sourcing load_all.R.")
  for (f in sort(list.files(file.path(dir, "R"), pattern = "\\.[Rr]$", full.names = TRUE)))
    sys.source(f, envir = globalenv())
  message("RWhiteRabbit loaded from ", dir)
})
