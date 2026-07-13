source(file.path("reanalysis-2026", "R", "common.R"))

required <- c("ggplot2", "lme4", "survival", "MASS")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing packages: ", paste(missing, collapse = ", "))
suppressPackageStartupMessages(library(survival))

dyads <- utils::read.csv(file.path(output_root, "data", "observed-giver-dyads.csv"))
nodes <- utils::read.csv(file.path(output_root, "data", "node-analysis-data.csv"))
dyads$Ego <- factor(dyads$Ego)
dyads$Alter <- factor(dyads$Alter)
dyads$AlterSex <- factor(dyads$AlterSex)
nodes$Sex <- factor(nodes$Sex)
nodes$Leader <- factor(nodes$Leader)

kin_rules <- list(
  any_documented_kin = function(x) x > 0,
  second_cousin_or_closer = function(x) x >= 0.03125,
  first_cousin_or_closer = function(x) x >= 0.125,
  first_degree = function(x) x >= 0.5
)

control_sets <- list(
  unadjusted = character(),
  dyadic = c("Relatedness2SD", "SameSiida2SD"),
  dyadic_and_recipient = c("Relatedness2SD", "SameSiida2SD", "AlterSex", "AlterHerd2SD")
)

dependence_specs <- data.frame(
  dependence = c("giver fixed effects", "giver random intercept", "crossed giver/recipient"),
  link = c("logit", "logit", "logit"),
  stringsAsFactors = FALSE
)
dependence_specs <- rbind(
  dependence_specs,
  data.frame(
    dependence = c("giver random intercept", "crossed giver/recipient"),
    link = c("probit", "probit"),
    stringsAsFactors = FALSE
  )
)

fit_age_spec <- function(dat, dependence, link, controls) {
  rhs <- c("AgeDiffDecade", controls)
  needed <- unique(c("GiftGiven", "Ego", "Alter", rhs))
  model_dat <- dat[stats::complete.cases(dat[needed]), needed, drop = FALSE]
  if (!nrow(model_dat) || sum(model_dat$GiftGiven) < 2L) stop("Too few analyzable gifts.")

  if (dependence == "giver fixed effects") {
    form <- stats::as.formula(paste(
      "GiftGiven ~", paste(rhs, collapse = " + "), "+ survival::strata(Ego)"
    ))
    fit <- survival::clogit(form, data = model_dat, method = "efron")
    tab <- summary(fit)$coefficients
    est <- tab["AgeDiffDecade", "coef"]
    se <- tab["AgeDiffDecade", "se(coef)"]
    singular <- FALSE
  } else {
    random <- if (dependence == "giver random intercept") {
      "(1 | Ego)"
    } else {
      "(1 | Ego) + (1 | Alter)"
    }
    form <- stats::as.formula(paste(
      "GiftGiven ~", paste(rhs, collapse = " + "), "+", random
    ))
    fit <- lme4::glmer(
      form,
      data = model_dat,
      family = stats::binomial(link = link),
      control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
    )
    tab <- summary(fit)$coefficients
    est <- tab["AgeDiffDecade", "Estimate"]
    se <- tab["AgeDiffDecade", "Std. Error"]
    singular <- lme4::isSingular(fit, tol = 1e-4)
  }

  multiplier <- if (link == "probit") 1.6 else 1
  c(
    estimate = est * multiplier,
    std_error = se * multiplier,
    conf_low = (est - 1.96 * se) * multiplier,
    conf_high = (est + 1.96 * se) * multiplier,
    p_value = 2 * stats::pnorm(abs(est / se), lower.tail = FALSE),
    n = nrow(model_dat),
    gifts = sum(model_dat$GiftGiven),
    givers = length(unique(model_dat$Ego)),
    singular = as.numeric(singular)
  )
}

age_rows <- list()
i <- 0L
for (kin_name in names(kin_rules)) {
  kin_dat <- dyads[kin_rules[[kin_name]](dyads$r) & !is.na(dyads$AgeDiffDecade), ]
  for (control_name in names(control_sets)) {
    for (j in seq_len(nrow(dependence_specs))) {
      dep <- dependence_specs$dependence[j]
      link <- dependence_specs$link[j]
      if (dep == "giver fixed effects" && link != "logit") next
      i <- i + 1L
      warnings <- character()
      error <- NA_character_
      ans <- tryCatch(
        withCallingHandlers(
          fit_age_spec(kin_dat, dep, link, control_sets[[control_name]]),
          warning = function(w) {
            warnings <<- c(warnings, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) {
          error <<- conditionMessage(e)
          rep(NA_real_, 9)
        }
      )
      age_rows[[i]] <- data.frame(
        specification = i,
        kin_definition = kin_name,
        controls = control_name,
        dependence = dep,
        link = link,
        estimate = ans["estimate"],
        std_error = ans["std_error"],
        conf_low = ans["conf_low"],
        conf_high = ans["conf_high"],
        p_value = ans["p_value"],
        n = ans["n"],
        gifts = ans["gifts"],
        givers = ans["givers"],
        singular = as.logical(ans["singular"]),
        warnings = paste(unique(warnings), collapse = " | "),
        error = error,
        stringsAsFactors = FALSE
      )
    }
  }
}

age_specs <- do.call(rbind, age_rows)
age_specs$direction_supports_younger <- age_specs$estimate < 0
age_specs$interval_excludes_zero_younger <- age_specs$conf_high < 0
age_specs$valid <- is.finite(age_specs$estimate)
age_specs$order <- rank(age_specs$estimate, ties.method = "first", na.last = "keep")
write_csv(age_specs, file.path(output_root, "specification-curves", "younger-kin-specifications.csv"))

age_valid <- age_specs[age_specs$valid, ]
age_valid <- age_valid[order(age_valid$estimate), ]
age_valid$curve_position <- seq_len(nrow(age_valid))
age_summary <- data.frame(
  outcome = "Gift given among eligible kin dyads",
  focal_effect = "Recipient age minus giver age, per decade; negative favors younger recipients",
  attempted_specifications = nrow(age_specs),
  valid_specifications = nrow(age_valid),
  median_logit_equivalent_estimate = stats::median(age_valid$estimate),
  min_estimate = min(age_valid$estimate),
  max_estimate = max(age_valid$estimate),
  proportion_negative = mean(age_valid$direction_supports_younger),
  proportion_interval_below_zero = mean(age_valid$interval_excludes_zero_younger),
  singular_fit_proportion = mean(age_valid$singular, na.rm = TRUE)
)
write_csv(age_summary, file.path(output_root, "specification-curves", "younger-kin-summary.csv"))

p_age <- ggplot2::ggplot(age_valid, ggplot2::aes(x = curve_position, y = estimate)) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, linetype = "dashed", color = "#5f6368") +
  ggplot2::geom_linerange(ggplot2::aes(ymin = conf_low, ymax = conf_high, color = kin_definition), alpha = 0.7) +
  ggplot2::geom_point(ggplot2::aes(color = kin_definition, shape = dependence), size = 2) +
  ggplot2::scale_color_manual(
    values = c(
    any_documented_kin = "#2f5d7c", second_cousin_or_closer = "#9c6b00",
    first_cousin_or_closer = "#b44b4b", first_degree = "#61734b"
    ),
    labels = c(
      any_documented_kin = "Any documented kin", second_cousin_or_closer = "Second cousin or closer",
      first_cousin_or_closer = "First cousin or closer", first_degree = "First-degree kin"
    )
  ) +
  ggplot2::scale_shape_discrete(labels = c(
    `crossed giver/recipient` = "Crossed", `giver fixed effects` = "Giver fixed",
    `giver random intercept` = "Giver random"
  )) +
  ggplot2::labs(
    title = "Specification curve: preference for younger kin",
    subtitle = "Logit-equivalent coefficient for a 10-year increase in recipient age; negative values support the prediction",
    x = "Specifications ordered by estimate", y = "Coefficient (95% CI)",
    color = "Kin definition", shape = "Dependence model"
  ) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom",
    legend.box = "vertical", axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank()
  ) +
  ggplot2::guides(
    color = ggplot2::guide_legend(nrow = 2, byrow = TRUE),
    shape = ggplot2::guide_legend(nrow = 1, byrow = TRUE)
  )

ggplot2::ggsave(file.path(output_root, "figures", "younger-kin-specification-curve.png"), p_age,
  width = 10, height = 6.5, dpi = 180
)
if (requireNamespace("svglite", quietly = TRUE)) {
  ggplot2::ggsave(file.path(output_root, "figures", "younger-kin-specification-curve.svg"), p_age,
    width = 10, height = 6.5
  )
}

recipient_control_sets <- list(
  unadjusted = character(),
  sex = "Sex",
  sex_and_leadership = c("Sex", "Leader"),
  full = c("Sex", "Leader", "Herd2SD", "Interviewed")
)
recipient_families <- c("poisson", "negative binomial")
recipient_rows <- list()
i <- 0L

for (family_name in recipient_families) {
  for (control_name in names(recipient_control_sets)) {
    i <- i + 1L
    rhs <- c("AgeDecadeCentered", recipient_control_sets[[control_name]])
    needed <- c("InDegree", rhs)
    model_dat <- nodes[stats::complete.cases(nodes[needed]), needed, drop = FALSE]
    form <- stats::as.formula(paste("InDegree ~", paste(rhs, collapse = " + ")))
    warnings <- character()
    error <- NA_character_
    tab <- tryCatch(
      withCallingHandlers({
        fit <- if (family_name == "poisson") {
          stats::glm(form, data = model_dat, family = stats::poisson())
        } else {
          MASS::glm.nb(form, data = model_dat)
        }
        summary(fit)$coefficients
      }, warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
      error = function(e) {
        error <<- conditionMessage(e)
        NULL
      }
    )
    if (is.null(tab) || !"AgeDecadeCentered" %in% rownames(tab)) {
      est <- se <- p <- NA_real_
    } else {
      est <- tab["AgeDecadeCentered", "Estimate"]
      se <- tab["AgeDecadeCentered", "Std. Error"]
      p <- tab["AgeDecadeCentered", ncol(tab)]
    }
    recipient_rows[[i]] <- data.frame(
      specification = i,
      family = family_name,
      controls = control_name,
      estimate = est,
      std_error = se,
      conf_low = est - 1.96 * se,
      conf_high = est + 1.96 * se,
      rate_ratio = exp(est),
      rate_ratio_low = exp(est - 1.96 * se),
      rate_ratio_high = exp(est + 1.96 * se),
      p_value = p,
      n = nrow(model_dat),
      gifts = sum(model_dat$InDegree),
      warnings = paste(unique(warnings), collapse = " | "),
      error = error,
      stringsAsFactors = FALSE
    )
  }
}

recipient_specs <- do.call(rbind, recipient_rows)
write_csv(recipient_specs, file.path(output_root, "specification-curves", "recipient-age-specifications.csv"))
recipient_valid <- recipient_specs[is.finite(recipient_specs$estimate), ]
recipient_valid <- recipient_valid[order(recipient_valid$rate_ratio), ]
recipient_valid$curve_position <- seq_len(nrow(recipient_valid))
recipient_summary <- data.frame(
  outcome = "Number of gifts received",
  focal_effect = "Recipient age, per decade",
  attempted_specifications = nrow(recipient_specs),
  valid_specifications = nrow(recipient_valid),
  min_rate_ratio = min(recipient_valid$rate_ratio),
  median_rate_ratio = stats::median(recipient_valid$rate_ratio),
  max_rate_ratio = max(recipient_valid$rate_ratio),
  proportion_interval_excludes_one = mean(recipient_valid$rate_ratio_low > 1 | recipient_valid$rate_ratio_high < 1)
)
write_csv(recipient_summary, file.path(output_root, "specification-curves", "recipient-age-summary.csv"))

p_recipient <- ggplot2::ggplot(recipient_valid, ggplot2::aes(x = curve_position, y = rate_ratio)) +
  ggplot2::geom_hline(yintercept = 1, linewidth = 0.4, linetype = "dashed", color = "#5f6368") +
  ggplot2::geom_linerange(ggplot2::aes(ymin = rate_ratio_low, ymax = rate_ratio_high, color = family), linewidth = 0.8) +
  ggplot2::geom_point(ggplot2::aes(color = family, shape = controls), size = 2.5) +
  ggplot2::scale_color_manual(values = c(poisson = "#2f5d7c", `negative binomial` = "#b44b4b")) +
  ggplot2::labs(
    title = "Specification curve: recipient age and gifts received",
    subtitle = "Rate ratio for a 10-year increase in recipient age",
    x = "Specifications ordered by estimate", y = "Rate ratio (95% CI)",
    color = "Count model", shape = "Adjustment set"
  ) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom",
    legend.box = "vertical", axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank()
  )

ggplot2::ggsave(file.path(output_root, "figures", "recipient-age-specification-curve.png"), p_recipient,
  width = 9, height = 5.5, dpi = 180
)
if (requireNamespace("svglite", quietly = TRUE)) {
  ggplot2::ggsave(file.path(output_root, "figures", "recipient-age-specification-curve.svg"), p_recipient,
    width = 9, height = 5.5
  )
}

# Simonsohn et al. (2020) global permutation inference ----------------------
# Their inferential specification curve shuffles the focal predictor under the
# null, re-estimates every specification, and compares three curve-level
# statistics: median effect, number in the dominant direction, and number both
# significant and in the dominant direction. Here age difference is shuffled
# within giver among age-observed kin dyads, preserving giver-specific age
# distributions, outcomes, row sums, and every other observed variable.

n_permutations <- as.integer(Sys.getenv("SAAMI_SPEC_PERMUTATIONS", "500"))
available_cores <- parallel::detectCores()
requested_cores <- as.integer(Sys.getenv("SAAMI_SPEC_PERMUTATION_CORES", "4"))
if (!is.finite(requested_cores)) requested_cores <- 1L
if (!is.finite(available_cores)) available_cores <- requested_cores
permutation_cores <- max(1L, min(requested_cores, available_cores))
permutation_seed <- as.integer(Sys.getenv("SAAMI_SPEC_PERMUTATION_SEED", "20260711"))
if (!is.finite(n_permutations) || n_permutations < 1L) {
  stop("SAAMI_SPEC_PERMUTATIONS must be a positive integer.")
}

refit_younger_curve <- function(dat) {
  out <- vector("list", nrow(age_specs))
  for (k in seq_len(nrow(age_specs))) {
    spec <- age_specs[k, ]
    kin_dat <- dat[
      kin_rules[[spec$kin_definition]](dat$r) & !is.na(dat$AgeDiffDecade),
    ]
    warnings <- character()
    ans <- tryCatch(
      suppressMessages(withCallingHandlers(
        fit_age_spec(
          kin_dat, spec$dependence, spec$link,
          control_sets[[spec$controls]]
        ),
        warning = function(w) {
          warnings <<- c(warnings, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )),
      error = function(e) rep(NA_real_, 9)
    )
    out[[k]] <- data.frame(
      specification = spec$specification,
      estimate = ans["estimate"],
      p_value = ans["p_value"],
      valid = is.finite(ans["estimate"]),
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out)
}

permute_age_difference_within_giver <- function(dat) {
  eligible <- !is.na(dat$r) & dat$r > 0 & !is.na(dat$AgeDiffDecade)
  index_by_giver <- split(which(eligible), dat$Ego[eligible], drop = TRUE)
  for (idx in index_by_giver) {
    if (length(idx) > 1L) dat$AgeDiffDecade[idx] <- sample(dat$AgeDiffDecade[idx])
  }
  dat
}

refit_recipient_curve <- function(dat) {
  out <- vector("list", nrow(recipient_specs))
  for (k in seq_len(nrow(recipient_specs))) {
    spec <- recipient_specs[k, ]
    rhs <- c("AgeDecadeCentered", recipient_control_sets[[spec$controls]])
    needed <- c("InDegree", rhs)
    model_dat <- dat[stats::complete.cases(dat[needed]), needed, drop = FALSE]
    form <- stats::as.formula(paste("InDegree ~", paste(rhs, collapse = " + ")))
    tab <- tryCatch(
      suppressWarnings({
        fit <- if (spec$family == "poisson") {
          stats::glm(form, data = model_dat, family = stats::poisson())
        } else {
          MASS::glm.nb(form, data = model_dat)
        }
        summary(fit)$coefficients
      }),
      error = function(e) NULL
    )
    if (is.null(tab) || !"AgeDecadeCentered" %in% rownames(tab)) {
      est <- p <- NA_real_
    } else {
      est <- tab["AgeDecadeCentered", "Estimate"]
      p <- tab["AgeDecadeCentered", ncol(tab)]
    }
    out[[k]] <- data.frame(
      specification = spec$specification,
      estimate = est,
      p_value = p,
      valid = is.finite(est),
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out)
}

permute_recipient_age <- function(dat) {
  idx <- which(!is.na(dat$AgeDecadeCentered))
  dat$AgeDecadeCentered[idx] <- sample(dat$AgeDecadeCentered[idx])
  dat
}

curve_global_statistics <- function(estimates, p_values, expected_sign = -1) {
  keep <- is.finite(estimates)
  estimates <- estimates[keep]
  p_values <- p_values[keep]
  positive_share <- mean(estimates >= 0)
  dominant_sign <- if (positive_share >= 0.5) 1 else -1
  oriented <- estimates * dominant_sign
  expected <- estimates * expected_sign
  c(
    valid_specifications = length(estimates),
    dominant_sign = dominant_sign,
    median_dominant = stats::median(oriented),
    dominant_count = sum(oriented >= 0),
    significant_dominant_count = sum(oriented > 0 & is.finite(p_values) & p_values < 0.05),
    median_expected = stats::median(expected),
    expected_count = sum(expected > 0),
    significant_expected_count = sum(expected > 0 & is.finite(p_values) & p_values < 0.05)
  )
}

global_test_table <- function(observed, null, curve_label) {
  statistic_names <- c(
    "median_dominant", "dominant_count", "significant_dominant_count",
    "median_expected", "expected_count", "significant_expected_count"
  )
  directions <- c(
    rep("two-sided, oriented to each curve's dominant sign", 3),
    rep("one-sided, negative age effect predicted", 3)
  )
  do.call(rbind, lapply(seq_along(statistic_names), function(k) {
    nm <- statistic_names[k]
    x <- null[[nm]]
    obs <- unname(observed[nm])
    greater <- sum(x > obs, na.rm = TRUE)
    equal <- sum(x == obs, na.rm = TRUE)
    data.frame(
      curve = curve_label,
      statistic = nm,
      direction = directions[k],
      observed = obs,
      null_median = stats::median(x, na.rm = TRUE),
      null_lower_95 = stats::quantile(x, 0.025, na.rm = TRUE),
      null_upper_95 = stats::quantile(x, 0.975, na.rm = TRUE),
      p_mid = (greater + 0.5 * equal) / length(x),
      p_plus_one = (1 + sum(x >= obs, na.rm = TRUE)) / (length(x) + 1),
      permutations = length(x),
      stringsAsFactors = FALSE
    )
  }))
}

null_envelope <- function(permutation_estimates, expected_sign = -1) {
  permutation_ids <- sort(unique(permutation_estimates$permutation))
  oriented_curves <- lapply(permutation_ids, function(id) {
    x <- permutation_estimates$estimate[permutation_estimates$permutation == id]
    x <- x[is.finite(x)]
    dominant_sign <- if (mean(x >= 0) >= 0.5) 1 else -1
    sort(x * dominant_sign)
  })
  n_rank <- min(vapply(oriented_curves, length, integer(1)))
  mat <- do.call(rbind, lapply(oriented_curves, function(x) x[seq_len(n_rank)]))
  data.frame(
    rank = seq_len(n_rank),
    null_lower_95 = apply(mat, 2, stats::quantile, probs = 0.025),
    null_median = apply(mat, 2, stats::median),
    null_upper_95 = apply(mat, 2, stats::quantile, probs = 0.975)
  )
}

null_envelope_raw <- function(permutation_estimates) {
  permutation_ids <- sort(unique(permutation_estimates$permutation))
  curves <- lapply(permutation_ids, function(id) {
    x <- permutation_estimates$estimate[permutation_estimates$permutation == id]
    sort(x[is.finite(x)])
  })
  n_rank <- min(vapply(curves, length, integer(1)))
  mat <- do.call(rbind, lapply(curves, function(x) x[seq_len(n_rank)]))
  data.frame(
    rank = seq_len(n_rank),
    null_lower_95 = apply(mat, 2, stats::quantile, probs = 0.025),
    null_median = apply(mat, 2, stats::median),
    null_upper_95 = apply(mat, 2, stats::quantile, probs = 0.975)
  )
}

set.seed(permutation_seed)
permutation_seeds <- sample.int(.Machine$integer.max, n_permutations)
recipient_permutation_seeds <- sample.int(.Machine$integer.max, n_permutations)
summarize_permutations_only <- identical(
  Sys.getenv("SAAMI_SPEC_SUMMARIZE_ONLY", "0"), "1"
)

younger_permutation_path <- file.path(
  output_root, "specification-curves", "younger-kin-permutation-estimates.csv"
)
if (summarize_permutations_only) {
  younger_permutations <- utils::read.csv(younger_permutation_path)
  n_permutations <- length(unique(younger_permutations$permutation))
  permutation_seeds <- vapply(
    split(younger_permutations$seed, younger_permutations$permutation),
    function(x) x[1], numeric(1)
  )
} else {
  message("Running ", n_permutations, " global permutations for the younger-kin curve...")
  younger_permutations <- parallel::mclapply(
    seq_len(n_permutations),
    function(b) {
      set.seed(permutation_seeds[b])
      ans <- refit_younger_curve(permute_age_difference_within_giver(dyads))
      ans$permutation <- b
      ans$seed <- permutation_seeds[b]
      ans
    },
    mc.cores = permutation_cores,
    mc.preschedule = TRUE,
    mc.set.seed = FALSE
  )
  younger_permutations <- do.call(rbind, younger_permutations)
  write_csv(younger_permutations, younger_permutation_path)
}

younger_counts <- table(younger_permutations$permutation)
younger_all_valid <- tapply(
  younger_permutations$valid, younger_permutations$permutation, all
)
complete_younger_ids <- as.integer(names(younger_counts)[
  younger_counts == nrow(age_specs) & younger_all_valid[names(younger_counts)]
])
younger_permutations_complete <- younger_permutations[
  younger_permutations$permutation %in% complete_younger_ids,
]
if (length(complete_younger_ids) < n_permutations) {
  warning(
    n_permutations - length(complete_younger_ids),
    " younger-kin null curves were excluded because at least one specification failed."
  )
}

observed_younger_stats <- curve_global_statistics(age_specs$estimate, age_specs$p_value)
younger_null_split <- split(
  younger_permutations_complete,
  younger_permutations_complete$permutation
)
younger_null_stats <- do.call(rbind, lapply(names(younger_null_split), function(id) {
  x <- younger_null_split[[id]]
  out <- as.data.frame(as.list(curve_global_statistics(x$estimate, x$p_value)))
  out$permutation <- as.integer(id)
  out$seed <- x$seed[1]
  out
}))
write_csv(younger_null_stats,
  file.path(output_root, "specification-curves", "younger-kin-global-permutation-null.csv")
)
younger_global <- global_test_table(
  observed_younger_stats, younger_null_stats, "younger-kin dyadic curve"
)
write_csv(younger_global,
  file.path(output_root, "specification-curves", "younger-kin-global-permutation-test.csv")
)

younger_envelope <- null_envelope(younger_permutations_complete)
write_csv(younger_envelope,
  file.path(output_root, "specification-curves", "younger-kin-global-null-envelope.csv")
)
younger_envelope_raw <- null_envelope_raw(younger_permutations_complete)
write_csv(younger_envelope_raw,
  file.path(output_root, "specification-curves", "younger-kin-global-null-envelope-raw.csv")
)
younger_observed_raw <- data.frame(
  rank = seq_len(sum(age_specs$valid)),
  observed = sort(age_specs$estimate[age_specs$valid])
)
younger_envelope_plot <- merge(younger_envelope_raw, younger_observed_raw, by = "rank", all.x = TRUE)
younger_full_range <- range(
  younger_envelope_plot[c("null_lower_95", "null_upper_95")],
  na.rm = TRUE
)
p_younger_global <- ggplot2::ggplot(younger_envelope_plot, ggplot2::aes(x = rank)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = null_lower_95, ymax = null_upper_95), fill = "#d9dde2") +
  ggplot2::geom_line(ggplot2::aes(y = null_median), color = "#5f6368", linetype = "dashed") +
  ggplot2::geom_point(ggplot2::aes(y = observed), color = "#2f5d7c", size = 1.5) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.35, color = "#7a1f1f") +
  ggplot2::labs(
    title = "Younger-kin specification curve against the permutation null",
    subtitle = paste0(
      "Observed estimates (blue); null median (dashed) and 95% envelope from ",
      length(complete_younger_ids), " complete within-giver age permutations"
    ),
    x = "Specifications ordered by observed estimate",
    y = "Logit-equivalent age coefficient per decade",
    caption = paste0(
      "Negative values support preferential giving to younger kin. Focused y-axis; ",
      "the full rank-wise null envelope ranges from ",
      format(round(younger_full_range[1], 2), nsmall = 2), " to ",
      format(round(younger_full_range[2], 2), nsmall = 2), ".\n",
      "Global dominant-sign mid-p: median = ",
      format(round(younger_global$p_mid[younger_global$statistic == "median_dominant"], 3), nsmall = 3),
      "; sign count = ",
      format(round(younger_global$p_mid[younger_global$statistic == "dominant_count"], 3), nsmall = 3),
      "; significant sign count = ",
      format(round(younger_global$p_mid[younger_global$statistic == "significant_dominant_count"], 3), nsmall = 3), "."
    )
  ) +
  ggplot2::coord_cartesian(ylim = c(-0.75, 0.75)) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    plot.caption = ggplot2::element_text(hjust = 0, color = "#5f6368")
  )
ggplot2::ggsave(
  file.path(output_root, "figures", "younger-kin-global-permutation.png"),
  p_younger_global, width = 9, height = 5.5, dpi = 180
)

recipient_permutation_path <- file.path(
  output_root, "specification-curves", "recipient-age-permutation-estimates.csv"
)
if (summarize_permutations_only) {
  recipient_permutations <- utils::read.csv(recipient_permutation_path)
  recipient_permutation_seeds <- vapply(
    split(recipient_permutations$seed, recipient_permutations$permutation),
    function(x) x[1], numeric(1)
  )
} else {
  message("Running ", n_permutations, " global permutations for the recipient-age curve...")
  recipient_permutations <- parallel::mclapply(
    seq_len(n_permutations),
    function(b) {
      set.seed(recipient_permutation_seeds[b])
      ans <- refit_recipient_curve(permute_recipient_age(nodes))
      ans$permutation <- b
      ans$seed <- recipient_permutation_seeds[b]
      ans
    },
    mc.cores = permutation_cores,
    mc.preschedule = TRUE,
    mc.set.seed = FALSE
  )
  recipient_permutations <- do.call(rbind, recipient_permutations)
  write_csv(recipient_permutations, recipient_permutation_path)
}

recipient_counts <- table(recipient_permutations$permutation)
recipient_all_valid <- tapply(
  recipient_permutations$valid, recipient_permutations$permutation, all
)
complete_recipient_ids <- as.integer(names(recipient_counts)[
  recipient_counts == nrow(recipient_specs) & recipient_all_valid[names(recipient_counts)]
])
recipient_permutations_complete <- recipient_permutations[
  recipient_permutations$permutation %in% complete_recipient_ids,
]

observed_recipient_stats <- curve_global_statistics(recipient_specs$estimate, recipient_specs$p_value)
recipient_null_split <- split(
  recipient_permutations_complete,
  recipient_permutations_complete$permutation
)
recipient_null_stats <- do.call(rbind, lapply(names(recipient_null_split), function(id) {
  x <- recipient_null_split[[id]]
  out <- as.data.frame(as.list(curve_global_statistics(x$estimate, x$p_value)))
  out$permutation <- as.integer(id)
  out$seed <- x$seed[1]
  out
}))
write_csv(recipient_null_stats,
  file.path(output_root, "specification-curves", "recipient-age-global-permutation-null.csv")
)
recipient_global <- global_test_table(
  observed_recipient_stats, recipient_null_stats, "recipient-age count curve"
)
write_csv(recipient_global,
  file.path(output_root, "specification-curves", "recipient-age-global-permutation-test.csv")
)

recipient_envelope <- null_envelope(recipient_permutations_complete)
write_csv(recipient_envelope,
  file.path(output_root, "specification-curves", "recipient-age-global-null-envelope.csv")
)
recipient_envelope_raw <- null_envelope_raw(recipient_permutations_complete)
write_csv(recipient_envelope_raw,
  file.path(output_root, "specification-curves", "recipient-age-global-null-envelope-raw.csv")
)
recipient_observed_raw <- data.frame(
  rank = seq_len(nrow(recipient_valid)),
  observed = sort(recipient_specs$estimate)
)
recipient_envelope_plot <- merge(recipient_envelope_raw, recipient_observed_raw, by = "rank", all.x = TRUE)
p_recipient_global <- ggplot2::ggplot(recipient_envelope_plot, ggplot2::aes(x = rank)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = null_lower_95, ymax = null_upper_95), fill = "#d9dde2") +
  ggplot2::geom_line(ggplot2::aes(y = null_median), color = "#5f6368", linetype = "dashed") +
  ggplot2::geom_point(ggplot2::aes(y = observed), color = "#2f5d7c", size = 2) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.35, color = "#7a1f1f") +
  ggplot2::labs(
    title = "Recipient-age specification curve against the permutation null",
    subtitle = paste0(
      "Observed estimates (blue); null median (dashed) and 95% envelope from ",
      length(complete_recipient_ids), " recipient-age permutations"
    ),
    x = "Specifications ordered by observed estimate",
    y = "Log rate ratio per recipient decade",
    caption = paste0(
      "Negative values indicate fewer gifts received at older ages.\n",
      "Global dominant-sign mid-p: median = ",
      format(round(recipient_global$p_mid[recipient_global$statistic == "median_dominant"], 3), nsmall = 3),
      "; sign count = ",
      format(round(recipient_global$p_mid[recipient_global$statistic == "dominant_count"], 3), nsmall = 3),
      "; significant sign count = ",
      format(round(recipient_global$p_mid[recipient_global$statistic == "significant_dominant_count"], 3), nsmall = 3), "."
    )
  ) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    plot.caption = ggplot2::element_text(hjust = 0, color = "#5f6368")
  )
ggplot2::ggsave(
  file.path(output_root, "figures", "recipient-age-global-permutation.png"),
  p_recipient_global, width = 8, height = 5, dpi = 180
)

permutation_metadata <- data.frame(
  item = c(
    "method", "permutations_attempted", "younger_kin_complete_curves",
    "recipient_age_complete_curves", "seed", "cores", "younger_kin_null",
    "recipient_age_null", "global_statistics", "discrete_p_value"
  ),
  value = c(
    "Simonsohn-Simmons-Nelson global permutation test",
    n_permutations, length(complete_younger_ids), length(complete_recipient_ids),
    permutation_seed, permutation_cores,
    "shuffle AgeDiffDecade within giver among age-observed r>0 dyads",
    "shuffle observed AgeDecadeCentered values across recipients",
    "median; dominant-sign count; significant dominant-sign count",
    "mid-p with half weight for exact ties; plus-one p also reported"
  )
)
write_csv(permutation_metadata,
  file.path(output_root, "specification-curves", "global-permutation-metadata.csv")
)

message("Specification curves complete: ", nrow(age_valid), " valid younger-kin specifications and ",
  nrow(recipient_valid), " recipient-age specifications; global permutation tests used ",
  length(complete_younger_ids), " and ", length(complete_recipient_ids),
  " complete null curves, respectively.")
