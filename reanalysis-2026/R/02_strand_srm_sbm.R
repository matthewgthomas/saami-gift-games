source(file.path("reanalysis-2026", "R", "common.R"))

if (!requireNamespace("STRAND", quietly = TRUE)) {
  stop("STRAND is not installed. Run R/00_install_packages.R first.")
}
if (!requireNamespace("cmdstanr", quietly = TRUE)) {
  stop("cmdstanr is not installed. Run R/00_install_packages.R first.")
}
suppressPackageStartupMessages(library(STRAND))

cmdstan_path <- Sys.getenv("CMDSTAN", unset = "")
if (nzchar(cmdstan_path)) cmdstanr::set_cmdstan_path(cmdstan_path)
if (is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE))) {
  stop("CmdStan is unavailable. Install it with cmdstanr::install_cmdstan().")
}

input <- readRDS(file.path(output_root, "data", "strand-input.rds"))

strand_dat <- STRAND::make_strand_data(
  outcome = list(Gift = input$outcome),
  block_covariates = input$blocks,
  individual_covariates = NULL,
  dyadic_covariates = list(
    RelatednessZ = input$relatedness_z,
    SameSiidaZ = input$same_siida_z
  ),
  mask = list(Gift = input$mask),
  outcome_mode = "bernoulli",
  link_mode = "logit",
  directed = TRUE,
  check_data_organization = TRUE,
  check_standardization = TRUE
)

chains <- as.integer(Sys.getenv("SAAMI_CHAINS", "4"))
warmup <- as.integer(Sys.getenv("SAAMI_WARMUP", "1000"))
sampling <- as.integer(Sys.getenv("SAAMI_SAMPLING", "1000"))
parallel_chains <- min(chains, as.integer(Sys.getenv("SAAMI_PARALLEL_CHAINS", as.character(chains))))
refresh <- as.integer(Sys.getenv("SAAMI_REFRESH", "100"))

mcmc_settings <- list(
  seed = 20260710,
  chains = chains,
  parallel_chains = parallel_chains,
  refresh = refresh,
  iter_warmup = warmup,
  iter_sampling = sampling,
  max_treedepth = 14,
  adapt_delta = 0.99,
  chain_method = "vectorized",
  cores = parallel_chains,
  init = 1
)

message("Fitting STRAND SRM + observed-siida stochastic block model...")
fit_sbm <- STRAND::fit_block_plus_social_relations_model(
  data = strand_dat,
  block_regression = ~ Siida,
  focal_regression = ~ 1,
  target_regression = ~ 1,
  dyad_regression = ~ RelatednessZ,
  mode = "mcmc",
  return_predicted_network = FALSE,
  mcmc_parameters = mcmc_settings
)

sbm_csv_dir <- file.path(output_root, "strand", "srm-sbm-cmdstan")
save_full <- identical(Sys.getenv("SAAMI_SAVE_FULL_OBJECTS", "0"), "1")
if (save_full) {
  dir.create(sbm_csv_dir, recursive = TRUE, showWarnings = FALSE)
  fit_sbm$fit$save_output_files(dir = sbm_csv_dir, basename = "srm-sbm")
  saveRDS(fit_sbm, file.path(output_root, "strand", "srm-sbm-fit.rds"), compress = FALSE)
}

res_sbm <- STRAND::summarize_strand_results(fit_sbm, HPDI = 0.95)
if (save_full) {
  saveRDS(res_sbm, file.path(output_root, "strand", "srm-sbm-summary.rds"), compress = TRUE)
}

sbm_table <- STRAND::strand_caterpillar_plot(
  res_sbm,
  submodels = c(
    "Focal effects: Out-degree", "Target effects: In-degree",
    "Dyadic effects", "Other estimates"
  ),
  normalized = FALSE,
  only_slopes = FALSE,
  export_as_table = TRUE
)
write_csv(sbm_table, file.path(output_root, "strand", "srm-sbm-parameter-summary.csv"))
write_csv(fit_sbm$fit$summary(), file.path(output_root, "strand", "srm-sbm-cmdstan-summary.csv"))
write_lines(capture.output(fit_sbm$fit$diagnostic_summary()),
  file.path(output_root, "strand", "srm-sbm-diagnostics.txt")
)

gift_block_sets <- res_sbm$samples$srm_model_samples$block_parameters
n_siida <- nlevels(input$blocks$Siida)
candidate <- which(vapply(gift_block_sets, function(x) {
  d <- dim(x)
  length(d) == 3L && d[2] == n_siida && d[3] == n_siida
}, logical(1)))

if (length(candidate)) {
  block_draws <- gift_block_sets[[candidate[1]]]
  within_draws <- rowMeans(vapply(seq_len(n_siida), function(k) block_draws[, k, k], numeric(dim(block_draws)[1])))
  off_diag <- which(row(matrix(seq_len(n_siida^2), n_siida, n_siida)) !=
    col(matrix(seq_len(n_siida^2), n_siida, n_siida)), arr.ind = TRUE)
  between_draws <- rowMeans(vapply(seq_len(nrow(off_diag)), function(k) {
    block_draws[, off_diag[k, 1], off_diag[k, 2]]
  }, numeric(dim(block_draws)[1])))
  contrast_draws <- within_draws - between_draws

  block_summary <- data.frame(
    estimand = c("mean within-siida block effect", "mean between-siida block effect", "within minus between"),
    median = c(stats::median(within_draws), stats::median(between_draws), stats::median(contrast_draws)),
    mean = c(mean(within_draws), mean(between_draws), mean(contrast_draws)),
    lower_95 = c(
      stats::quantile(within_draws, 0.025), stats::quantile(between_draws, 0.025),
      stats::quantile(contrast_draws, 0.025)
    ),
    upper_95 = c(
      stats::quantile(within_draws, 0.975), stats::quantile(between_draws, 0.975),
      stats::quantile(contrast_draws, 0.975)
    ),
    posterior_probability_positive = c(
      mean(within_draws > 0), mean(between_draws > 0), mean(contrast_draws > 0)
    )
  )
  write_csv(block_summary, file.path(output_root, "strand", "srm-sbm-within-between-contrast.csv"))

  mean_block_matrix <- apply(block_draws, c(2, 3), mean)
  dimnames(mean_block_matrix) <- list(levels(input$blocks$Siida), levels(input$blocks$Siida))
  block_matrix_long <- as.data.frame(as.table(mean_block_matrix))
  names(block_matrix_long) <- c("giver_siida", "recipient_siida", "posterior_mean_log_odds")
  write_csv(block_matrix_long, file.path(output_root, "strand", "srm-sbm-block-matrix.csv"))
} else {
  write_lines("Could not identify the siida block-draw array in the STRAND summary object.",
    file.path(output_root, "strand", "srm-sbm-block-contrast-error.txt")
  )
}

message("Fitting direct STRAND SRM contrast model...")
fit_srm <- STRAND::fit_social_relations_model(
  data = strand_dat,
  focal_regression = ~ 1,
  target_regression = ~ 1,
  dyad_regression = ~ RelatednessZ + SameSiidaZ,
  mode = "mcmc",
  return_predicted_network = FALSE,
  mcmc_parameters = mcmc_settings
)

srm_csv_dir <- file.path(output_root, "strand", "srm-direct-cmdstan")
if (save_full) {
  dir.create(srm_csv_dir, recursive = TRUE, showWarnings = FALSE)
  fit_srm$fit$save_output_files(dir = srm_csv_dir, basename = "srm-direct")
  saveRDS(fit_srm, file.path(output_root, "strand", "srm-direct-fit.rds"), compress = FALSE)
}

res_srm <- STRAND::summarize_strand_results(fit_srm, HPDI = 0.95)
if (save_full) {
  saveRDS(res_srm, file.path(output_root, "strand", "srm-direct-summary.rds"), compress = TRUE)
}
srm_table <- STRAND::strand_caterpillar_plot(
  res_srm,
  submodels = c(
    "Focal effects: Out-degree", "Target effects: In-degree",
    "Dyadic effects", "Other estimates"
  ),
  normalized = FALSE,
  only_slopes = FALSE,
  export_as_table = TRUE
)
write_csv(srm_table, file.path(output_root, "strand", "srm-direct-parameter-summary.csv"))
write_csv(fit_srm$fit$summary(), file.path(output_root, "strand", "srm-direct-cmdstan-summary.csv"))
write_lines(capture.output(fit_srm$fit$diagnostic_summary()),
  file.path(output_root, "strand", "srm-direct-diagnostics.txt")
)

run_metadata <- data.frame(
  item = c("STRAND", "cmdstanr", "CmdStan", "chains", "warmup_per_chain", "sampling_per_chain", "seed"),
  value = c(
    pkg_version_or_na("STRAND"), pkg_version_or_na("cmdstanr"),
    as.character(cmdstanr::cmdstan_version()), chains, warmup, sampling, 20260710
  )
)
write_csv(run_metadata, file.path(output_root, "strand", "run-metadata.csv"))

message("STRAND models completed.")
