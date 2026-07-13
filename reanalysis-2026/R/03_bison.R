source(file.path("reanalysis-2026", "R", "common.R"))

required <- c("bisonR", "brms", "cmdstanr", "posterior")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing packages: ", paste(missing, collapse = ", "))
suppressPackageStartupMessages(library(bisonR))

cmdstan_path <- Sys.getenv("CMDSTAN", unset = "")
if (nzchar(cmdstan_path)) cmdstanr::set_cmdstan_path(cmdstan_path)
if (is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE))) {
  stop("CmdStan is unavailable. Install it with cmdstanr::install_cmdstan().")
}

dyads <- utils::read.csv(file.path(output_root, "data", "observed-giver-dyads.csv"))
all_ids <- sort(unique(c(dyads$Ego, dyads$Alter)))
dyads$Ego <- factor(dyads$Ego, levels = all_ids)
dyads$Alter <- factor(dyads$Alter, levels = all_ids)
dyads$duration <- 1L

fit_conjugate_edge_model <- function(edge_prior) {
  priors <- bisonR::get_default_priors("binary_conjugate")
  priors$edge <- edge_prior
  bisonR::bison_model(
    (GiftGiven | duration) ~ dyad(Ego, Alter),
    data = dyads,
    model_type = "binary_conjugate",
    directed = TRUE,
    priors = priors,
    mc_cores = 4,
    iter_sampling = 1000
  )
}

message("Fitting BISoN conjugate edge models...")
fit_edge_sparse <- fit_conjugate_edge_model("beta(1, 20)")
fit_edge_weak <- fit_conjugate_edge_model("beta(1, 1)")

# bisonR 0.4.6 adds reverse, unobserved directed dyads to its index but the
# conjugate sampler returns draws only for observed dyads. Restricting the
# index to the observed part makes the official bison_mice() propagation step
# dimensionally consistent without treating unobserved sender rows as zeroes.
restrict_to_observed_directed_edges <- function(fit) {
  n_observed_edges <- ncol(fit$edge_samples)
  stopifnot(
    fit$directed,
    length(levels(fit$model_info$row_dyad_ids)) == n_observed_edges,
    identical(as.integer(levels(fit$model_info$row_dyad_ids)), seq_len(n_observed_edges))
  )
  fit$num_dyads <- n_observed_edges
  fit$dyad_to_idx <- fit$dyad_to_idx[seq_len(n_observed_edges), , drop = FALSE]
  fit$dyad_names <- fit$dyad_names[seq_len(n_observed_edges)]
  fit$model_info$num_dyads <- n_observed_edges
  fit$model_info$dyad_to_idx <- fit$dyad_to_idx
  fit$model_info$dyad_names <- fit$dyad_names
  fit
}

fit_edge_analytic <- restrict_to_observed_directed_edges(fit_edge_sparse)

summarize_observed_edges <- function(fit, prior_label) {
  samples <- stats::plogis(fit$edge_samples)
  edge_id <- as.integer(fit$model_info$row_dyad_ids)
  stopifnot(length(edge_id) == nrow(dyads), max(edge_id) <= ncol(samples))
  summaries <- data.frame(
    edge_id = seq_len(ncol(samples)),
    median = apply(samples, 2, stats::median),
    lower_90 = apply(samples, 2, stats::quantile, probs = 0.05),
    upper_90 = apply(samples, 2, stats::quantile, probs = 0.95),
    mean = colMeans(samples)
  )
  out <- cbind(
    dyads[c("Ego", "Alter", "GiftGiven", "r_legacy_zero", "RelatednessMissing", "SameSiida")],
    summaries[match(edge_id, summaries$edge_id), c("median", "lower_90", "upper_90", "mean")]
  )
  out$prior <- prior_label
  out
}

edge_sparse <- summarize_observed_edges(fit_edge_sparse, "beta(1,20)")
edge_weak <- summarize_observed_edges(fit_edge_weak, "beta(1,1)")
edge_summaries <- rbind(edge_sparse, edge_weak)
write_csv(edge_summaries, file.path(output_root, "bison", "observed-edge-posterior-summaries.csv"))

prior_sensitivity <- do.call(rbind, lapply(split(edge_summaries, edge_summaries$prior), function(x) {
  do.call(rbind, lapply(split(x, x$GiftGiven), function(y) {
    data.frame(
      prior = y$prior[1], observed_gift = y$GiftGiven[1], n = nrow(y),
      median_edge_probability = stats::median(y$median),
      median_interval_width = stats::median(y$upper_90 - y$lower_90)
    )
  }))
}))
write_csv(prior_sensitivity, file.path(output_root, "bison", "edge-prior-sensitivity.csv"))

run_pooled <- identical(Sys.getenv("SAAMI_BISON_RUN_POOLED", "0"), "1")
edge_sampling <- as.integer(Sys.getenv("SAAMI_BISON_EDGE_SAMPLING", "1000"))
edge_warmup <- as.integer(Sys.getenv("SAAMI_BISON_EDGE_WARMUP", "1000"))
if (run_pooled) {
  edge_priors <- bisonR::get_default_priors("binary")
  edge_priors$edge <- "normal(-3.5, 1.5)"
  edge_priors$random_mean <- "normal(-3.5, 1)"
  edge_priors$random_std <- "half-normal(1)"
  message("Fitting BISoN partially pooled Stan edge sensitivity model...")
  fit_edge_pooled <- bisonR::bison_model(
    (GiftGiven | duration) ~ dyad(Ego, Alter),
    data = dyads,
    model_type = "binary",
    directed = TRUE,
    partial_pooling = TRUE,
    priors = edge_priors,
    refresh = 100,
    mc_cores = 4,
    iter_sampling = edge_sampling,
    iter_warmup = edge_warmup
  )
  pooled_csv_dir <- file.path(output_root, "bison", "edge-model-cmdstan")
  save_full <- identical(Sys.getenv("SAAMI_SAVE_FULL_OBJECTS", "0"), "1")
  if (save_full) {
    dir.create(pooled_csv_dir, recursive = TRUE, showWarnings = FALSE)
    fit_edge_pooled$fit$save_output_files(dir = pooled_csv_dir, basename = "bison-edge")
    saveRDS(fit_edge_pooled, file.path(output_root, "bison", "edge-model-pooled-fit.rds"), compress = FALSE)
  }
  write_csv(fit_edge_pooled$fit$summary(), file.path(output_root, "bison", "edge-model-cmdstan-summary.csv"))
  write_lines(capture.output(fit_edge_pooled$fit$diagnostic_summary()),
    file.path(output_root, "bison", "edge-model-diagnostics.txt")
  )
}

# A previously attempted pooled sensitivity is retained only as a diagnostic
# artifact. E-BFMI below 0.30 is treated as a hard exclusion criterion.
pooled_diag_path <- file.path(output_root, "bison", "edge-model-diagnostics.txt")
if (file.exists(pooled_diag_path)) {
  diagnostic_text <- paste(readLines(pooled_diag_path, warn = FALSE), collapse = " ")
  ebfmi_match <- regmatches(
    diagnostic_text,
    regexpr("\\$ebfmi.*", diagnostic_text)
  )
  ebfmi_values <- as.numeric(regmatches(
    ebfmi_match,
    gregexpr("[0-9]+\\.[0-9]+", ebfmi_match)
  )[[1]])
  pooled_status <- data.frame(
    sensitivity = "partially pooled Stan BISoN edge model",
    status = if (length(ebfmi_values) && any(ebfmi_values < 0.30)) "excluded" else "review required",
    criterion = "all chain E-BFMI >= 0.30",
    observed_ebfmi = paste(format(ebfmi_values, digits = 4), collapse = "; "),
    reason = if (length(ebfmi_values) && any(ebfmi_values < 0.30)) {
      "Severely low E-BFMI despite zero divergences and zero treedepth hits"
    } else {
      "Diagnostic file present but exclusion criterion was not triggered"
    }
  )
  write_csv(pooled_status, file.path(output_root, "bison", "pooled-stan-sensitivity-status.csv"))
}

num_draws <- as.integer(Sys.getenv("SAAMI_BISON_DRAWS", "20"))
chains <- as.integer(Sys.getenv("SAAMI_BISON_CHAINS", "2"))
iter <- as.integer(Sys.getenv("SAAMI_BISON_ITER", "1500"))
warmup <- as.integer(Sys.getenv("SAAMI_BISON_WARMUP", "750"))

regression_data <- dyads[c("Ego", "Alter", "Relatedness2SD", "SameSiida2SD")]
regression_formula <- bison(edge_weight(Ego, Alter)) ~
  Relatedness2SD + SameSiida2SD + (1 | Ego) + (1 | Alter)
regression_priors <- c(
  brms::prior(normal(0, 1), class = b),
  brms::prior(student_t(3, 0, 2.5), class = sigma),
  brms::prior(student_t(3, 0, 2.5), class = sd)
)

message("Fitting BISoN downstream regression with network uncertainty propagation...")
fit_regression <- bisonR::bison_brm(
  regression_formula,
  fit_edge_analytic,
  regression_data,
  num_draws = num_draws,
  z_score = FALSE,
  cores = min(4L, chains),
  chains = chains,
  iter = iter,
  warmup = warmup,
  seed = 20260710,
  refresh = 0,
  prior = regression_priors,
  control = list(adapt_delta = 0.99, max_treedepth = 12)
)
saveRDS(fit_regression, file.path(output_root, "bison", "dyadic-regression-fit.rds"), compress = FALSE)

fixed <- as.data.frame(brms::fixef(fit_regression, probs = c(0.025, 0.975)))
fixed$parameter <- rownames(fixed)
rownames(fixed) <- NULL
fixed <- fixed[c("parameter", setdiff(names(fixed), "parameter"))]
write_csv(fixed, file.path(output_root, "bison", "dyadic-regression-fixed-effects.csv"))
write_lines(capture.output(summary(fit_regression)),
  file.path(output_root, "bison", "dyadic-regression-summary.txt")
)

draws <- posterior::as_draws_df(fit_regression)
coef_names <- c("b_Relatedness2SD", "b_SameSiida2SD")
hypothesis_summary <- do.call(rbind, lapply(coef_names, function(nm) {
  x <- draws[[nm]]
  data.frame(
    parameter = nm,
    median = stats::median(x),
    mean = mean(x),
    lower_95 = stats::quantile(x, 0.025),
    upper_95 = stats::quantile(x, 0.975),
    posterior_probability_positive = mean(x > 0)
  )
}))
same_draws <- draws$b_SameSiida2SD
kin_draws <- draws$b_Relatedness2SD
hypothesis_summary <- rbind(
  hypothesis_summary,
  data.frame(
    parameter = "b_SameSiida2SD_minus_b_Relatedness2SD",
    median = stats::median(same_draws - kin_draws),
    mean = mean(same_draws - kin_draws),
    lower_95 = stats::quantile(same_draws - kin_draws, 0.025),
    upper_95 = stats::quantile(same_draws - kin_draws, 0.975),
    posterior_probability_positive = mean(same_draws - kin_draws > 0)
  )
)
write_csv(hypothesis_summary, file.path(output_root, "bison", "hypothesis-summary.csv"))

run_metadata <- data.frame(
  item = c(
    "bisonR", "brms", "cmdstanr", "CmdStan", "edge_model_primary", "edge_prior_primary",
    "pooled_stan_sensitivity_run", "edge_sampling_if_pooled", "edge_warmup_if_pooled", "network_draws_propagated",
    "chains_per_imputation", "iterations", "warmup", "seed"
  ),
  value = c(
    pkg_version_or_na("bisonR"), pkg_version_or_na("brms"), pkg_version_or_na("cmdstanr"),
    as.character(cmdstanr::cmdstan_version()), "analytic beta-binomial", "beta(1,20)",
    run_pooled, edge_sampling, edge_warmup, num_draws, chains, iter, warmup, 20260710
  )
)
write_csv(run_metadata, file.path(output_root, "bison", "run-metadata.csv"))

message("BISoN analysis completed.")
