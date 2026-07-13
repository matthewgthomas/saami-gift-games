cran <- c(
  "brms", "cmdstanr", "data.table", "dplyr", "ggplot2", "jsonlite",
  "lme4", "MASS", "posterior", "remotes", "survival", "tidyr"
)
repos <- c(
  CRAN = "https://cloud.r-project.org",
  Stan = "https://stan-dev.r-universe.dev"
)
missing <- cran[!vapply(cran, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = repos)

if (!requireNamespace("STRAND", quietly = TRUE)) {
  remotes::install_github("ctross/STRAND@beauty_in_the_dissonance")
}
if (!requireNamespace("bisonR", quietly = TRUE)) {
  remotes::install_github("JHart96/bisonR@main")
}
if (is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE))) {
  cmdstanr::install_cmdstan(cores = max(1L, parallel::detectCores() - 1L))
}
