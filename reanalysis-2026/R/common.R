options(stringsAsFactors = FALSE)

analysis_root <- normalizePath(
  Sys.getenv("SAAMI_REANALYSIS_ROOT", file.path(getwd(), "reanalysis-2026")),
  mustWork = FALSE
)
repo_root <- normalizePath(dirname(analysis_root), mustWork = TRUE)

extra_lib <- Sys.getenv("SAAMI_R_LIB", unset = "")
if (nzchar(extra_lib)) {
  .libPaths(c(extra_lib, .libPaths()))
}

output_root <- file.path(analysis_root, "outputs")
output_dirs <- file.path(
  output_root,
  c("data", "strand", "bison", "specification-curves", "figures", "logs")
)
invisible(lapply(c(analysis_root, output_root, output_dirs), dir.create,
  recursive = TRUE, showWarnings = FALSE
))

scale_2sd <- function(x) {
  s <- stats::sd(x, na.rm = TRUE)
  if (!is.finite(s) || s == 0) {
    stop("Cannot scale a constant or entirely missing variable.")
  }
  (x - mean(x, na.rm = TRUE)) / (2 * s)
}

scale_1sd <- function(x) {
  s <- stats::sd(as.numeric(x), na.rm = TRUE)
  if (!is.finite(s) || s == 0) {
    stop("Cannot scale a constant or entirely missing variable.")
  }
  (x - mean(as.numeric(x), na.rm = TRUE)) / s
}

write_csv <- function(x, path) {
  utils::write.csv(x, path, row.names = FALSE, na = "")
  invisible(path)
}

write_lines <- function(x, path) {
  writeLines(enc2utf8(x), path, useBytes = TRUE)
  invisible(path)
}

pkg_version_or_na <- function(pkg) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    as.character(utils::packageVersion(pkg))
  } else {
    NA_character_
  }
}

capture_warnings <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = unique(warnings))
}
