
options(stringsAsFactors = FALSE)

combined_env_flag <- function(name, default = FALSE) {
  value <- tolower(Sys.getenv(name, unset = if (default) "true" else "false"))
  value %in% c("1", "true", "t", "yes", "y")
}

RUN_SIMULATION <- combined_env_flag("RUN_SIMULATION", FALSE)
RUN_EMPIRICAL <- combined_env_flag("RUN_EMPIRICAL", FALSE)
COMBINED_SKIP_INSTALL <- combined_env_flag("COMBINED_SKIP_INSTALL", FALSE)

# Libraries

combined_install_if_missing <- function(pkg, skip_install = FALSE) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    return(invisible(TRUE))
  }

  if (skip_install) {
    stop(sprintf("Package '%s' is required but not installed.", pkg), call. = FALSE)
  }

  message(sprintf("Installing missing package: %s", pkg))

  if (pkg == "cmdstanr") {
    repos <- c("https://mc-stan.org/r-packages/", getOption("repos"))
    install.packages("cmdstanr", repos = repos)
  } else if (pkg == "ordbetareg") {
    try(utils::install.packages("ordbetareg", repos = "https://cloud.r-project.org"), silent = TRUE)
    if (!requireNamespace("ordbetareg", quietly = TRUE)) {
      if (!requireNamespace("remotes", quietly = TRUE)) {
        utils::install.packages("remotes", repos = "https://cloud.r-project.org")
      }
      remotes::install_github("saudiwin/ordbetareg")
    }
  } else {
    utils::install.packages(pkg, repos = "https://cloud.r-project.org")
  }

  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Package '%s' could not be installed.", pkg), call. = FALSE)
  }

  invisible(TRUE)
}

combined_load_required_packages <- function(skip_install = FALSE) {
  pkgs <- c(
    "cmdstanr", "tidyverse", "ggplot2", "gt", "kableExtra",
    "furrr", "future", "posterior", "bayesplot", "readr",
    "dplyr", "tidyr", "purrr", "scales", "gridExtra",
    "brms", "ordbetareg", "loo", "stringr", "tibble"
  )

  invisible(lapply(pkgs, combined_install_if_missing, skip_install = skip_install))

  suppressPackageStartupMessages({
    library(cmdstanr)
    library(tidyverse)
    library(ggplot2)
    library(gt)
    library(kableExtra)
    library(furrr)
    library(future)
    library(posterior)
    library(bayesplot)
    library(readr)
    library(dplyr)
    library(tidyr)
    library(purrr)
    library(scales)
    library(gridExtra)
    library(brms)
    library(ordbetareg)
    library(loo)
    library(stringr)
    library(tibble)
  })
}

combined_ensure_cmdstan <- function(skip_install = FALSE) {
  cmdstan_path <- tryCatch(cmdstanr::cmdstan_path(), error = function(e) NULL)
  if (!is.null(cmdstan_path) && nzchar(cmdstan_path)) {
    return(invisible(cmdstan_path))
  }

  if (skip_install) {
    stop("CmdStan is required but not installed.", call. = FALSE)
  }

  message("CmdStan not found. Installing CmdStan.")
  cmdstanr::install_cmdstan(cores = max(1L, parallel::detectCores() - 1L), overwrite = FALSE)
  cmdstanr::cmdstan_path()
}

if (RUN_SIMULATION || RUN_EMPIRICAL) {
  combined_load_required_packages(skip_install = COMBINED_SKIP_INSTALL)
  combined_ensure_cmdstan(skip_install = COMBINED_SKIP_INSTALL)
  Sys.setenv(SIM_SKIP_INSTALL = "true", EMPIRICAL_SKIP_INSTALL = "true")
}

# simulation 
local({
options(stringsAsFactors = FALSE)

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || all(is.na(x))) {
    y
  } else {
    x
  }
}

env_string <- function(name, default) {
  value <- Sys.getenv(name, unset = default)
  if (!nzchar(value)) {
    default
  } else {
    value
  }
}

env_flag <- function(name, default = FALSE) {
  value <- tolower(Sys.getenv(name, unset = if (default) "true" else "false"))
  value %in% c("1", "true", "t", "yes", "y")
}

env_int <- function(name, default) {
  value <- Sys.getenv(name, unset = "")
  if (!nzchar(value)) {
    as.integer(default)
  } else {
    as.integer(value)
  }
}

env_num <- function(name, default) {
  value <- Sys.getenv(name, unset = "")
  if (!nzchar(value)) {
    as.numeric(default)
  } else {
    as.numeric(value)
  }
}

env_int_vector <- function(name, default) {
  value <- Sys.getenv(name, unset = "")
  if (!nzchar(value)) {
    return(as.integer(default))
  }

  as.integer(trimws(strsplit(value, ",", fixed = TRUE)[[1]]))
}

detect_available_cores <- function() {
  cores <- suppressWarnings(as.integer(future::availableCores()))
  cores <- cores[is.finite(cores)]
  if (length(cores) == 0L) {
    return(1L)
  }

  max(1L, min(cores))
}

install_if_missing <- function(pkg, skip_install = FALSE) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    return(invisible(TRUE))
  }

  if (skip_install) {
    stop(sprintf("Package '%s' is required but not installed.", pkg), call. = FALSE)
  }

  message(sprintf("Installing missing package: %s", pkg))

  if (pkg == "cmdstanr") {
    repos <- c("https://mc-stan.org/r-packages/", getOption("repos"))
    install.packages("cmdstanr", repos = repos)
  } else if (pkg == "ordbetareg") {
    try(utils::install.packages("ordbetareg", repos = "https://cloud.r-project.org"), silent = TRUE)
    if (!requireNamespace("ordbetareg", quietly = TRUE)) {
      if (!requireNamespace("remotes", quietly = TRUE)) {
        utils::install.packages("remotes", repos = "https://cloud.r-project.org")
      }
      remotes::install_github("saudiwin/ordbetareg")
    }
  } else {
    utils::install.packages(pkg, repos = "https://cloud.r-project.org")
  }

  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Package '%s' could not be installed.", pkg), call. = FALSE)
  }

  invisible(TRUE)
}

load_required_packages <- function(skip_install = FALSE) {
  required_packages <- c(
    "cmdstanr",
    "tidyverse",
    "ggplot2",
    "gt",
    "kableExtra",
    "furrr",
    "future",
    "posterior",
    "bayesplot"
  )

  invisible(lapply(required_packages, install_if_missing, skip_install = skip_install))

  suppressPackageStartupMessages({
    library(cmdstanr)
    library(tidyverse)
    library(ggplot2)
    library(gt)
    library(kableExtra)
    library(furrr)
    library(future)
    library(posterior)
    library(bayesplot)
  })
}

ensure_cmdstan <- function(skip_install = FALSE) {
  cmdstan_path <- tryCatch(cmdstanr::cmdstan_path(), error = function(e) NULL)
  if (!is.null(cmdstan_path) && nzchar(cmdstan_path)) {
    return(invisible(cmdstan_path))
  }

  if (skip_install) {
    stop("CmdStan is required but not installed.", call. = FALSE)
  }

  message("CmdStan not found. Installing CmdStan.")
  cmdstanr::install_cmdstan(cores = max(1L, parallel::detectCores() - 1L), overwrite = FALSE)
  cmdstanr::cmdstan_path()
}

create_output_dirs <- function(working_dir) {
  paths <- list(
    working_dir = working_dir,
    tables = file.path(working_dir, "tables"),
    figures = file.path(working_dir, "figures"),
    diagnostics = file.path(working_dir, "diagnostics"),
    rds_objects = file.path(working_dir, "rds_objects"),
    sbc = file.path(working_dir, "sbc")
  )

  invisible(purrr::walk(paths, dir.create, recursive = TRUE, showWarnings = FALSE))

  checkpoint_root <- file.path(paths$rds_objects, "checkpoints")
  dir.create(checkpoint_root, recursive = TRUE, showWarnings = FALSE)
  paths$checkpoints <- checkpoint_root
  paths
}

theme_thesis <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold"),
      plot.title = ggplot2::element_text(face = "bold")
    )
}

build_true_parameters <- function() {
  report_params <- c(
    beta_gender = -0.30,
    beta_spirit = 0.40,
    beta_purpose = 0.25,
    beta_close = 0.20,
    phi = 3.00,
    sigma_center = 0.20,
    k1_base = -3.10,
    k2_base = 2.25,
    k1_gender_shift = 0.40,
    k2_gender_shift = -0.30
  )

  derived_params <- c(
    k1_male = report_params[["k1_base"]] + report_params[["k1_gender_shift"]],
    k2_male = report_params[["k2_base"]] + report_params[["k2_gender_shift"]]
  )

  gap_base <- report_params[["k2_base"]] - report_params[["k1_base"]]
  gap_male <- derived_params[["k2_male"]] - derived_params[["k1_male"]]

  if (gap_base <= 0 || gap_male <= 0) {
    stop("Cutpoints must satisfy k1 < k2 for both genders.", call. = FALSE)
  }

  internal_params <- c(
    beta_gender = report_params[["beta_gender"]],
    beta_spirit = report_params[["beta_spirit"]],
    beta_purpose = report_params[["beta_purpose"]],
    beta_close = report_params[["beta_close"]],
    phi = report_params[["phi"]],
    delta1 = report_params[["k1_base"]],
    delta2 = log(gap_base),
    k1_gender_shift = report_params[["k1_gender_shift"]],
    gap_gender_shift = log(gap_male / gap_base)
  )

  parameter_lookup <- tibble::tibble(
    parameter = names(report_params),
    label = c(
      "beta_gender",
      "beta_spirit",
      "beta_purpose",
      "beta_close",
      "phi",
      "sigma_center",
      "k1_base",
      "k2_base",
      "k1_gender_shift",
      "k2_gender_shift"
    ),
    true_value = unname(report_params)
  )

  true_param_table <- tibble::tribble(
    ~parameter, ~description, ~true_value,
    "beta_gender", "Gender coefficient", report_params[["beta_gender"]],
    "beta_spirit", "Spirituality coefficient", report_params[["beta_spirit"]],
    "beta_purpose", "Sense of purpose coefficient", report_params[["beta_purpose"]],
    "beta_close", "Closeness to God coefficient", report_params[["beta_close"]],
    "phi", "Beta precision", report_params[["phi"]],
    "sigma_center", "Center random-intercept SD", report_params[["sigma_center"]],
    "k1_base", "Female lower cutpoint", report_params[["k1_base"]],
    "k2_base", "Female upper cutpoint", report_params[["k2_base"]],
    "k1_gender_shift", "Male minus female lower cutpoint shift", report_params[["k1_gender_shift"]],
    "k2_gender_shift", "Male minus female upper cutpoint shift", report_params[["k2_gender_shift"]],
    "k1_male", "Derived male lower cutpoint", derived_params[["k1_male"]],
    "k2_male", "Derived male upper cutpoint", derived_params[["k2_male"]]
  )

  list(
    report = report_params,
    internal = internal_params,
    derived = derived_params,
    lookup = parameter_lookup,
    table = true_param_table
  )
}

estimate_boundary_rates <- function(true_params, n_draws = 200000L, seed = 20260310L) {
  set.seed(seed)

  gender <- rbinom(n_draws, size = 1L, prob = 0.5)
  spirituality <- rnorm(n_draws)
  sense_of_purpose <- rnorm(n_draws)
  closeness_to_god <- rnorm(n_draws)
  center_effect <- rnorm(n_draws, mean = 0, sd = true_params[["sigma_center"]])

  eta <- true_params[["beta_gender"]] * gender +
    true_params[["beta_spirit"]] * spirituality +
    true_params[["beta_purpose"]] * sense_of_purpose +
    true_params[["beta_close"]] * closeness_to_god +
    center_effect

  k1 <- true_params[["k1_base"]] + true_params[["k1_gender_shift"]] * gender
  k2 <- true_params[["k2_base"]] + true_params[["k2_gender_shift"]] * gender

  p_zero <- 1 - plogis(eta - k1)
  p_one <- plogis(eta - k2)

  tibble::tibble(
    expected_zero_rate = mean(p_zero),
    expected_one_rate = mean(p_one),
    expected_boundary_rate = mean(p_zero + p_one),
    expected_continuous_rate = mean(1 - p_zero - p_one)
  )
}

write_true_parameter_tables <- function(true_param_table, tables_dir) {
  csv_path <- file.path(tables_dir, "table_4_1_true_params.csv")
  gt_path <- file.path(tables_dir, "table_4_1_true_params_gt.html")
  kable_path <- file.path(tables_dir, "table_4_1_true_params_kable.html")
  sass_cache_dir <- file.path(tables_dir, ".sass-cache")

  dir.create(sass_cache_dir, recursive = TRUE, showWarnings = FALSE)
  old_sass_cache <- getOption("sass.cache")
  options(sass.cache = sass_cache_dir)
  on.exit(options(sass.cache = old_sass_cache), add = TRUE)

  readr::write_csv(true_param_table, csv_path)

  gt_table <- true_param_table |>
    gt::gt() |>
    gt::tab_header(title = "Table 4.1. True DGP Parameter Values") |>
    gt::fmt_number(columns = "true_value", decimals = 3)

  writeLines(gt::as_raw_html(gt_table), con = gt_path, useBytes = TRUE)

  kable_obj <- true_param_table |>
    kableExtra::kbl(
      format = "html",
      caption = "Table 4.1. True DGP Parameter Values",
      digits = 3
    ) |>
    kableExtra::kable_styling(full_width = FALSE)

  writeLines(as.character(kable_obj), con = kable_path, useBytes = TRUE)

  invisible(list(csv = csv_path, gt = gt_path, kable = kable_path))
}

estimate_runtime_hours <- function(sample_sizes, n_reps, iter_warmup, iter_sampling, chains, workers, parallel_chains) {
  reference_minutes <- 5.0
  iteration_factor <- (iter_warmup + iter_sampling) / 2000
  chain_factor <- chains / max(1, parallel_chains)
  size_factor <- (sample_sizes / 500)^0.8
  total_minutes <- sum(reference_minutes * iteration_factor * chain_factor * size_factor) * n_reps / max(1, workers)

  c(lower = total_minutes / 60 * 0.75, upper = total_minutes / 60 * 1.50)
}

make_replicate_seed <- function(base_seed, sample_size, replicate_id, offset = 0L) {
  as.integer(base_seed + sample_size * 1000L + replicate_id + offset)
}

build_cluster_template <- function(empirical_data_path = NULL) {
  default_centers <- tibble::tibble(
    center_id = seq_len(48L),
    weight = rep(1 / 48, 48L)
  )

  if (is.null(empirical_data_path) || !file.exists(empirical_data_path)) {
    return(default_centers)
  }

  raw_data <- tryCatch(
    readr::read_csv(empirical_data_path, show_col_types = FALSE, progress = FALSE),
    error = function(e) NULL
  )

  if (is.null(raw_data) || !"fcpid_anon" %in% names(raw_data)) {
    return(default_centers)
  }

  cluster_template <- raw_data |>
    dplyr::count(fcpid_anon, name = "n_center") |>
    dplyr::arrange(fcpid_anon) |>
    dplyr::mutate(
      center_id = dplyr::row_number(),
      weight = n_center / sum(n_center)
    ) |>
    dplyr::select(center_id, weight)

  if (!nrow(cluster_template)) {
    return(default_centers)
  }

  cluster_template
}

generate_replicate_data <- function(sample_size, replicate_id, true_params, base_seed, cluster_template) {
  set.seed(make_replicate_seed(base_seed, sample_size, replicate_id))

  center_id <- sample(
    x = cluster_template$center_id,
    size = sample_size,
    replace = TRUE,
    prob = cluster_template$weight
  )
  n_centers <- max(cluster_template$center_id)
  center_effects <- rnorm(n_centers, mean = 0, sd = true_params[["sigma_center"]])
  gender <- rbinom(sample_size, size = 1L, prob = 0.5)
  spirituality <- rnorm(sample_size)
  sense_of_purpose <- rnorm(sample_size)
  closeness_to_god <- rnorm(sample_size)

  eta <- true_params[["beta_gender"]] * gender +
    true_params[["beta_spirit"]] * spirituality +
    true_params[["beta_purpose"]] * sense_of_purpose +
    true_params[["beta_close"]] * closeness_to_god +
    center_effects[center_id]

  mu <- plogis(eta)
  k1 <- true_params[["k1_base"]] + true_params[["k1_gender_shift"]] * gender
  k2 <- true_params[["k2_base"]] + true_params[["k2_gender_shift"]] * gender

  p_zero <- 1 - plogis(eta - k1)
  p_one <- plogis(eta - k2)
  p_cont <- 1 - p_zero - p_one

  if (any(p_cont <= 0)) {
    stop("Continuous probability became non-positive in the DGP.", call. = FALSE)
  }

  u <- runif(sample_size)

  y <- numeric(sample_size)
  zero_index <- u < p_zero
  one_index <- (!zero_index) & (u < (p_zero + p_one))
  beta_index <- !(zero_index | one_index)

  y[zero_index] <- 0
  y[one_index] <- 1
  y[beta_index] <- rbeta(
    n = sum(beta_index),
    shape1 = mu[beta_index] * true_params[["phi"]],
    shape2 = (1 - mu[beta_index]) * true_params[["phi"]]
  )

  tibble::tibble(
    y = y,
    center_id = center_id,
    gender = gender,
    spirituality = spirituality,
    sense_of_purpose = sense_of_purpose,
    closeness_to_god = closeness_to_god,
    eta = eta,
    mu = mu,
    p_zero = p_zero,
    p_one = p_one,
    p_cont = p_cont
  )
}

build_stan_data <- function(sim_data) {
  list(
    N = nrow(sim_data),
    J = max(sim_data$center_id),
    y = sim_data$y,
    center_id = as.integer(sim_data$center_id),
    gender = as.integer(sim_data$gender),
    spirituality = sim_data$spirituality,
    sense_of_purpose = sim_data$sense_of_purpose,
    closeness_to_god = sim_data$closeness_to_god
  )
}

ordered_beta_stan_code <- function() {
  paste(
    "functions {",
    "  real ordered_beta_gender_lpdf(real y, real eta, real phi, real k1, real k2) {",
    "    if (y <= 0) {",
    "      return log1m_inv_logit(eta - k1);",
    "    } else if (y >= 1) {",
    "      return log_inv_logit(eta - k2);",
    "    }",
    "    return log_diff_exp(log_inv_logit(eta - k1), log_inv_logit(eta - k2)) +",
    "      beta_lpdf(y | inv_logit(eta) * phi, (1 - inv_logit(eta)) * phi);",
    "  }",
    "}",
    "data {",
    "  int<lower=1> N;",
    "  int<lower=1> J;",
    "  vector<lower=0, upper=1>[N] y;",
    "  array[N] int<lower=1, upper=J> center_id;",
    "  array[N] int<lower=0, upper=1> gender;",
    "  vector[N] spirituality;",
    "  vector[N] sense_of_purpose;",
    "  vector[N] closeness_to_god;",
    "}",
    "parameters {",
    "  real beta_gender;",
    "  real beta_spirit;",
    "  real beta_purpose;",
    "  real beta_close;",
    "  real delta1;",
    "  real delta2;",
    "  real k1_gender_shift;",
    "  real gap_gender_shift;",
    "  vector[J] z_center;",
    "  real<lower=0> sigma_center;",
    "  real<lower=0> phi;",
    "}",
    "transformed parameters {",
    "  vector[N] eta;",
    "  vector[N] k1;",
    "  vector[N] k2;",
    "  vector[J] center_re;",
    "  center_re = z_center * sigma_center;",
    "  for (n in 1:N) {",
    "    eta[n] = beta_gender * gender[n] +",
    "      beta_spirit * spirituality[n] +",
    "      beta_purpose * sense_of_purpose[n] +",
    "      beta_close * closeness_to_god[n] +",
    "      center_re[center_id[n]];",
    "    k1[n] = delta1 + k1_gender_shift * gender[n];",
    "    k2[n] = k1[n] + exp(delta2 + gap_gender_shift * gender[n]);",
    "  }",
    "}",
    "model {",
    "  beta_gender ~ normal(0, 2.5);",
    "  beta_spirit ~ normal(0, 2.5);",
    "  beta_purpose ~ normal(0, 2.5);",
    "  beta_close ~ normal(0, 2.5);",
    "  delta1 ~ normal(0, 5);",
    "  delta2 ~ normal(0, 5);",
    "  k1_gender_shift ~ normal(0, 2);",
    "  gap_gender_shift ~ normal(0, 2);",
    "  z_center ~ normal(0, 1);",
    "  sigma_center ~ exponential(1);",
    "  phi ~ exponential(1);",
    "  for (n in 1:N) {",
    "    target += ordered_beta_gender_lpdf(y[n] | eta[n], phi, k1[n], k2[n]);",
    "  }",
    "}",
    "generated quantities {",
    "  real k1_base = delta1;",
    "  real k2_base = delta1 + exp(delta2);",
    "  real k1_male = delta1 + k1_gender_shift;",
    "  real k2_male = k1_male + exp(delta2 + gap_gender_shift);",
    "  real k2_gender_shift = k2_male - k2_base;",
    "  real center_sd = sigma_center;",
    "  vector[N] log_lik;",
    "  for (n in 1:N) {",
    "    log_lik[n] = ordered_beta_gender_lpdf(y[n] | eta[n], phi, k1[n], k2[n]);",
    "  }",
    "}",
    sep = "\n"
  )
}

write_stan_model <- function(stan_file) {
  writeLines(ordered_beta_stan_code(), con = stan_file)
  invisible(stan_file)
}

compile_stan_model <- function(stan_file) {
  model <- cmdstanr::cmdstan_model(stan_file = stan_file, quiet = TRUE)
  list(stan_file = stan_file, exe_file = model$exe_file())
}

empty_parameter_summary <- function(parameter_lookup) {
  tibble::tibble(
    parameter = parameter_lookup$parameter,
    posterior_mean = NA_real_,
    posterior_sd = NA_real_,
    q05 = NA_real_,
    q95 = NA_real_,
    true_value = parameter_lookup$true_value,
    bias = NA_real_,
    covered = NA,
    rank = NA_real_,
    ndraws = NA_real_
  )
}

summarise_posterior_draws <- function(draws_array, parameter_lookup) {
  draws_df <- posterior::as_draws_df(draws_array)

  purrr::map_dfr(parameter_lookup$parameter, function(param_name) {
    values <- draws_df[[param_name]]
    true_value <- parameter_lookup$true_value[parameter_lookup$parameter == param_name]

    tibble::tibble(
      parameter = param_name,
      posterior_mean = mean(values),
      posterior_sd = stats::sd(values),
      q05 = stats::quantile(values, probs = 0.05, names = FALSE),
      q95 = stats::quantile(values, probs = 0.95, names = FALSE),
      true_value = true_value,
      bias = mean(values) - true_value,
      covered = stats::quantile(values, probs = 0.05, names = FALSE) <= true_value &&
        true_value <= stats::quantile(values, probs = 0.95, names = FALSE),
      rank = sum(values < true_value),
      ndraws = length(values)
    )
  })
}

extract_fit_diagnostics <- function(fit, reported_parameters) {
  diag_tbl <- posterior::summarise_draws(
    fit$draws(variables = reported_parameters),
    posterior::rhat,
    posterior::ess_bulk,
    posterior::ess_tail
  )
  names(diag_tbl) <- sub("^posterior::", "", names(diag_tbl))

  diagnostic_summary <- tryCatch(
    fit$diagnostic_summary(quiet = TRUE),
    error = function(e) list(num_divergent = NA_real_)
  )

  divergences <- suppressWarnings(sum(unlist(diagnostic_summary[["num_divergent"]]), na.rm = TRUE))
  if (!is.finite(divergences)) {
    divergences <- NA_real_
  }

  all_rhat_lt_1_01 <- nrow(diag_tbl) > 0 &&
    all(!is.na(diag_tbl$rhat)) &&
    all(diag_tbl$rhat < 1.01)

  min_bulk_ess <- if (all(is.na(diag_tbl$ess_bulk))) NA_real_ else min(diag_tbl$ess_bulk, na.rm = TRUE)
  min_tail_ess <- if (all(is.na(diag_tbl$ess_tail))) NA_real_ else min(diag_tbl$ess_tail, na.rm = TRUE)

  converged <- isTRUE(all_rhat_lt_1_01) &&
    is.finite(min_bulk_ess) &&
    min_bulk_ess > 400 &&
    is.finite(divergences) &&
    divergences == 0

  list(
    all_rhat_lt_1_01 = all_rhat_lt_1_01,
    min_bulk_ess = min_bulk_ess,
    min_tail_ess = min_tail_ess,
    divergences = divergences,
    converged = converged
  )
}

fit_single_replicate <- function(sample_size, replicate_id, config, true_params, model_paths, parameter_lookup, checkpoint_dir) {
  checkpoint_file <- file.path(checkpoint_dir, sprintf("rep_%03d.rds", replicate_id))
  if (file.exists(checkpoint_file)) {
    return(readRDS(checkpoint_file))
  }

  start_time <- Sys.time()
  sim_data <- generate_replicate_data(
    sample_size = sample_size,
    replicate_id = replicate_id,
    true_params = true_params,
    base_seed = config$seed,
    cluster_template = config$cluster_template
  )
  stan_data <- build_stan_data(sim_data)

  result <- tryCatch(
    {
      model <- cmdstanr::cmdstan_model(
        stan_file = model_paths$stan_file,
        exe_file = model_paths$exe_file,
        compile = FALSE,
        quiet = TRUE
      )

      fit <- model$sample(
        data = stan_data,
        seed = make_replicate_seed(config$seed, sample_size, replicate_id, offset = 500000L),
        chains = config$chains,
        parallel_chains = config$parallel_chains,
        iter_warmup = config$iter_warmup,
        iter_sampling = config$iter_sampling,
        adapt_delta = config$adapt_delta,
        max_treedepth = config$max_treedepth,
        refresh = config$refresh,
        show_messages = FALSE,
        show_exceptions = FALSE
      )

      draws_array <- fit$draws(variables = parameter_lookup$parameter, format = "draws_array")
      parameter_summary <- summarise_posterior_draws(draws_array, parameter_lookup)
      fit_diagnostics <- extract_fit_diagnostics(fit, parameter_lookup$parameter)

      list(
        sample_size = sample_size,
        replicate_id = replicate_id,
        status = "ok",
        error_message = NA_character_,
        runtime_seconds = as.numeric(difftime(Sys.time(), start_time, units = "secs")),
        empirical_zero_rate = mean(sim_data$y == 0),
        empirical_one_rate = mean(sim_data$y == 1),
        posterior_summary = parameter_summary,
        diagnostics = fit_diagnostics,
        draws = draws_array
      )
    },
    error = function(e) {
      list(
        sample_size = sample_size,
        replicate_id = replicate_id,
        status = "error",
        error_message = conditionMessage(e),
        runtime_seconds = as.numeric(difftime(Sys.time(), start_time, units = "secs")),
        empirical_zero_rate = mean(sim_data$y == 0),
        empirical_one_rate = mean(sim_data$y == 1),
        posterior_summary = empty_parameter_summary(parameter_lookup),
        diagnostics = list(
          all_rhat_lt_1_01 = FALSE,
          min_bulk_ess = NA_real_,
          min_tail_ess = NA_real_,
          divergences = NA_real_,
          converged = FALSE
        ),
        draws = NULL
      )
    }
  )

  saveRDS(result, checkpoint_file)
  result
}

load_checkpoint_results <- function(checkpoint_dir) {
  checkpoint_files <- list.files(checkpoint_dir, pattern = "^rep_[0-9]+\\.rds$", full.names = TRUE)
  if (length(checkpoint_files) == 0L) {
    return(list())
  }

  replicate_ids <- readr::parse_number(basename(checkpoint_files))
  checkpoint_files <- checkpoint_files[order(replicate_ids)]
  lapply(checkpoint_files, readRDS)
}

save_combined_results <- function(sample_size, checkpoint_dir, output_dir) {
  results <- load_checkpoint_results(checkpoint_dir)
  output_file <- file.path(output_dir, sprintf("sim_results_N%d.rds", sample_size))
  saveRDS(results, output_file)
  results
}

flatten_master_summary <- function(all_results) {
  if (length(all_results) == 0L) {
    return(tibble::tibble())
  }

  purrr::map_dfr(all_results, function(result) {
    tibble::tibble(
      sample_size = result$sample_size,
      replicate_id = result$replicate_id,
      status = result$status,
      error_message = result$error_message,
      runtime_seconds = result$runtime_seconds,
      empirical_zero_rate = result$empirical_zero_rate,
      empirical_one_rate = result$empirical_one_rate,
      all_rhat_lt_1_01 = result$diagnostics$all_rhat_lt_1_01,
      min_bulk_ess = result$diagnostics$min_bulk_ess,
      min_tail_ess = result$diagnostics$min_tail_ess,
      divergences = result$diagnostics$divergences,
      converged = result$diagnostics$converged
    )
  }) |>
    dplyr::arrange(sample_size, replicate_id)
}

flatten_parameter_results <- function(all_results) {
  if (length(all_results) == 0L) {
    return(tibble::tibble())
  }

  purrr::map_dfr(all_results, function(result) {
    summary_tbl <- result$posterior_summary
    if (nrow(summary_tbl) == 0L) {
      return(NULL)
    }

    summary_tbl |>
      dplyr::mutate(
        sample_size = result$sample_size,
        replicate_id = result$replicate_id,
        status = result$status,
        converged = result$diagnostics$converged,
        all_rhat_lt_1_01 = result$diagnostics$all_rhat_lt_1_01,
        min_bulk_ess = result$diagnostics$min_bulk_ess,
        min_tail_ess = result$diagnostics$min_tail_ess,
        divergences = result$diagnostics$divergences
      )
  }) |>
    dplyr::arrange(sample_size, replicate_id, parameter)
}

run_sample_size <- function(sample_size, config, true_params, model_paths, parameter_lookup, paths) {
  message(sprintf("Starting sample size N=%s", format(sample_size, big.mark = ",")))

  checkpoint_dir <- file.path(paths$checkpoints, paste0("N", sample_size))
  dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)

  existing_results <- load_checkpoint_results(checkpoint_dir)
  completed_ids <- purrr::map_int(existing_results, "replicate_id")
  all_ids <- seq_len(config$n_reps)
  missing_ids <- setdiff(all_ids, completed_ids)

  if (length(missing_ids) == 0L) {
    message(sprintf("All %d replicates already available for N=%d", config$n_reps, sample_size))
    return(save_combined_results(sample_size, checkpoint_dir, paths$rds_objects))
  }

  batches <- split(missing_ids, ceiling(seq_along(missing_ids) / config$batch_size))

  for (batch_ids in batches) {
    batch_results <- furrr::future_map(
      batch_ids,
      fit_single_replicate,
      sample_size = sample_size,
      config = config,
      true_params = true_params,
      model_paths = model_paths,
      parameter_lookup = parameter_lookup,
      checkpoint_dir = checkpoint_dir,
      .options = furrr::furrr_options(
        seed = TRUE,
        packages = c("cmdstanr", "posterior", "tibble", "readr")
      )
    )

    purrr::walk(batch_results, function(res) {
      status_label <- if (res$status == "ok") {
        if (isTRUE(res$diagnostics$converged)) "converged" else "fit completed"
      } else {
        "failed"
      }

      message(sprintf(
        "Replicate %d/%d for N=%d complete [%s]",
        res$replicate_id,
        config$n_reps,
        sample_size,
        status_label
      ))
    })

    combined <- save_combined_results(sample_size, checkpoint_dir, paths$rds_objects)
    message(sprintf(
      "Checkpoint saved for N=%d (%d/%d replicates available)",
      sample_size,
      length(combined),
      config$n_reps
    ))
  }

  save_combined_results(sample_size, checkpoint_dir, paths$rds_objects)
}

compute_convergence_table <- function(master_summary, sample_sizes) {
  master_summary |>
    dplyr::group_by(sample_size) |>
    dplyr::summarise(
      total_replicates = dplyr::n(),
      successful_fits = sum(status == "ok", na.rm = TRUE),
      failed_fits = sum(status != "ok", na.rm = TRUE),
      converged_replicates = sum(converged, na.rm = TRUE),
      convergence_rate_pct = 100 * converged_replicates / total_replicates,
      .groups = "drop"
    ) |>
    tidyr::complete(
      sample_size = sample_sizes,
      fill = list(
        total_replicates = 0,
        successful_fits = 0,
        failed_fits = 0,
        converged_replicates = 0,
        convergence_rate_pct = NA_real_
      )
    ) |>
    dplyr::arrange(sample_size)
}

compute_recovery_tables <- function(parameter_results, sample_sizes, parameter_lookup) {
  converged_results <- parameter_results |>
    dplyr::filter(converged)

  bias_table <- converged_results |>
    dplyr::group_by(sample_size, parameter) |>
    dplyr::summarise(
      mean_bias = mean(posterior_mean - true_value, na.rm = TRUE),
      n_converged = dplyr::n(),
      .groups = "drop"
    ) |>
    tidyr::complete(
      sample_size = sample_sizes,
      parameter = parameter_lookup$parameter,
      fill = list(mean_bias = NA_real_, n_converged = 0L)
    ) |>
    dplyr::arrange(sample_size, parameter)

  rmse_table <- converged_results |>
    dplyr::group_by(sample_size, parameter) |>
    dplyr::summarise(
      rmse = sqrt(mean((posterior_mean - true_value)^2, na.rm = TRUE)),
      n_converged = dplyr::n(),
      .groups = "drop"
    ) |>
    tidyr::complete(
      sample_size = sample_sizes,
      parameter = parameter_lookup$parameter,
      fill = list(rmse = NA_real_, n_converged = 0L)
    ) |>
    dplyr::arrange(sample_size, parameter)

  coverage_table <- converged_results |>
    dplyr::group_by(sample_size, parameter) |>
    dplyr::summarise(
      coverage_rate = mean(covered, na.rm = TRUE),
      n_converged = dplyr::n(),
      .groups = "drop"
    ) |>
    tidyr::complete(
      sample_size = sample_sizes,
      parameter = parameter_lookup$parameter,
      fill = list(coverage_rate = NA_real_, n_converged = 0L)
    ) |>
    dplyr::arrange(sample_size, parameter)

  list(bias = bias_table, rmse = rmse_table, coverage = coverage_table)
}

run_sbc_uniformity_tests <- function(sbc_ranks) {
  sbc_ranks |>
    dplyr::group_by(sample_size, parameter) |>
    dplyr::group_modify(function(.x, .y) {
      valid_ranks <- .x$rank[is.finite(.x$rank)]
      ndraws <- unique(.x$ndraws[is.finite(.x$ndraws)])

      if (length(valid_ranks) < 10L || length(ndraws) != 1L) {
        return(tibble::tibble(
          n_ranks = length(valid_ranks),
          n_bins = NA_integer_,
          chisq_statistic = NA_real_,
          p_value = NA_real_
        ))
      }

      bins <- min(20L, max(5L, floor(length(valid_ranks) / 5L)))
      breaks <- seq(-0.5, ndraws + 0.5, length.out = bins + 1L)
      rank_bins <- cut(valid_ranks, breaks = breaks, include.lowest = TRUE, ordered_result = TRUE)
      counts <- as.numeric(table(rank_bins))
      test <- suppressWarnings(stats::chisq.test(counts, p = rep(1 / length(counts), length(counts))))

      tibble::tibble(
        n_ranks = length(valid_ranks),
        n_bins = bins,
        chisq_statistic = unname(test$statistic),
        p_value = unname(test$p.value)
      )
    }) |>
    dplyr::ungroup() |>
    dplyr::arrange(sample_size, parameter)
}

plot_convergence_rates <- function(convergence_table, figure_path) {
  plot_data <- convergence_table |>
    dplyr::mutate(sample_size_factor = factor(sample_size, levels = sample_size))

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = sample_size_factor, y = convergence_rate_pct)) +
    ggplot2::geom_col(fill = "#295D8A") +
    ggplot2::labs(
      title = "Figure 4.1. Convergence Rates by Sample Size",
      x = "Sample size (N)",
      y = "Convergence rate (%)"
    ) +
    ggplot2::coord_cartesian(ylim = c(0, 100)) +
    theme_thesis()

  ggplot2::ggsave(filename = figure_path, plot = p, width = 8, height = 5)
}

plot_bias_trends <- function(bias_table, parameter_lookup, figure_path) {
  plot_data <- bias_table |>
    dplyr::left_join(parameter_lookup, by = "parameter")

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = sample_size, y = mean_bias, group = label)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_line(color = "#A33B20") +
    ggplot2::geom_point(color = "#A33B20", size = 2) +
    ggplot2::facet_wrap(~label, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = sort(unique(plot_data$sample_size)), labels = scales::comma) +
    ggplot2::labs(
      title = "Figure 4.2. Bias Trends Across Sample Size",
      x = "Sample size (N)",
      y = "Mean bias"
    ) +
    theme_thesis()

  ggplot2::ggsave(filename = figure_path, plot = p, width = 11, height = 7)
}

plot_rmse_trends <- function(rmse_table, parameter_lookup, figure_path) {
  plot_data <- rmse_table |>
    dplyr::left_join(parameter_lookup, by = "parameter")

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = sample_size, y = rmse, group = label)) +
    ggplot2::geom_line(color = "#2C7C59") +
    ggplot2::geom_point(color = "#2C7C59", size = 2) +
    ggplot2::facet_wrap(~label, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = sort(unique(plot_data$sample_size)), labels = scales::comma) +
    ggplot2::labs(
      title = "Figure 4.3. RMSE Across Sample Size",
      x = "Sample size (N)",
      y = "RMSE"
    ) +
    theme_thesis()

  ggplot2::ggsave(filename = figure_path, plot = p, width = 11, height = 7)
}

plot_coverage_rates <- function(coverage_table, parameter_lookup, figure_path) {
  plot_data <- coverage_table |>
    dplyr::left_join(parameter_lookup, by = "parameter")

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = sample_size, y = coverage_rate, group = label)) +
    ggplot2::geom_hline(yintercept = 0.90, linetype = "dashed", color = "grey50") +
    ggplot2::geom_line(color = "#6B4C9A") +
    ggplot2::geom_point(color = "#6B4C9A", size = 2) +
    ggplot2::facet_wrap(~label, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = sort(unique(plot_data$sample_size)), labels = scales::comma) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(
      title = "Figure 4.4. Coverage Rates by Parameter and Sample Size",
      x = "Sample size (N)",
      y = "Coverage rate"
    ) +
    theme_thesis()

  ggplot2::ggsave(filename = figure_path, plot = p, width = 11, height = 7)
}

plot_sbc_histograms <- function(sbc_ranks, parameter_lookup, sample_size_focus, figure_path) {
  plot_data <- sbc_ranks |>
    dplyr::filter(sample_size == sample_size_focus, is.finite(rank)) |>
    dplyr::left_join(parameter_lookup, by = "parameter")

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = rank)) +
    ggplot2::geom_histogram(bins = 20, fill = "#295D8A", color = "white") +
    ggplot2::facet_wrap(~label, scales = "free_y") +
    ggplot2::labs(
      title = sprintf("Figure 4.5. SBC Rank Histograms for N = %s", format(sample_size_focus, big.mark = ",")),
      x = "Rank of true value within posterior draws",
      y = "Frequency"
    ) +
    theme_thesis()

  ggplot2::ggsave(filename = figure_path, plot = p, width = 11, height = 7)
}

plot_trace_diagnostics <- function(all_results, sample_sizes, parameter_lookup, output_path) {
  result_index <- purrr::set_names(
    all_results,
    purrr::map_chr(all_results, ~paste(.x$sample_size, .x$replicate_id, sep = "_"))
  )

  selected_keys <- purrr::map(sample_sizes, function(sample_size) {
    candidates <- purrr::keep(all_results, ~ .x$sample_size == sample_size && !is.null(.x$draws))
    if (length(candidates) == 0L) {
      return(character(0))
    }

    candidate_tbl <- tibble::tibble(
      sample_size = purrr::map_int(candidates, "sample_size"),
      replicate_id = purrr::map_int(candidates, "replicate_id"),
      converged = purrr::map_lgl(candidates, ~isTRUE(.x$diagnostics$converged))
    ) |>
      dplyr::arrange(dplyr::desc(converged), replicate_id) |>
      dplyr::slice_head(n = 3) |>
      dplyr::mutate(key = paste(sample_size, replicate_id, sep = "_"))

    candidate_tbl$key
  }) |>
    unlist(use.names = FALSE)

  grDevices::pdf(output_path, width = 12, height = 8)
  on.exit(grDevices::dev.off(), add = TRUE)

  if (length(selected_keys) == 0L) {
    grid::grid.newpage()
    grid::grid.text("No successful posterior draws were available for trace plots.")
    return(invisible(NULL))
  }

  bayesplot::color_scheme_set("mix-blue-red")

  for (key in selected_keys) {
    result <- result_index[[key]]
    trace_plot <- bayesplot::mcmc_trace(
      result$draws,
      pars = parameter_lookup$parameter,
      facet_args = list(ncol = 3)
    ) +
      ggplot2::ggtitle(sprintf(
        "Trace diagnostics: N = %s, replicate %03d",
        format(result$sample_size, big.mark = ","),
        result$replicate_id
      )) +
      theme_thesis()

    print(trace_plot)
  }

  invisible(NULL)
}

main <- function() {
  skip_install <- env_flag("SIM_SKIP_INSTALL", default = FALSE)
  load_required_packages(skip_install = skip_install)
  ensure_cmdstan(skip_install = skip_install)

  available_cores <- detect_available_cores()
  default_workers <- max(1L, min(4L, floor(available_cores / 2L)))
  workers <- env_int("SIM_WORKERS", default_workers)
  workers <- max(1L, workers)

  chains <- env_int("SIM_CHAINS", 4L)
  parallel_chains_default <- max(1L, min(chains, floor(available_cores / workers)))

  config <- list(
    seed = env_int("SIM_SEED", 20260310L),
    sample_sizes = env_int_vector("SIM_SAMPLE_SIZES", c(100L, 250L, 500L, 1000L, 2000L)),
    n_reps = env_int("SIM_N_REPS", 100L),
    chains = chains,
    iter_warmup = env_int("SIM_ITER_WARMUP", 1000L),
    iter_sampling = env_int("SIM_ITER_SAMPLING", 1000L),
    adapt_delta = env_num("SIM_ADAPT_DELTA", 0.95),
    max_treedepth = env_int("SIM_MAX_TREEDEPTH", 12L),
    workers = workers,
    parallel_chains = env_int("SIM_PARALLEL_CHAINS", parallel_chains_default),
    batch_size = env_int("SIM_BATCH_SIZE", workers),
    refresh = env_int("SIM_REFRESH", 0L)
  )

  working_dir <- env_string(
    "SIM_WORKING_DIR",
    "/Users/JNyando/Library/CloudStorage/OneDrive-CompassionInternational/Thesis Work/Simulation/Clustered Ordered Beta Simulation Outputs"
  )
  empirical_data_path <- env_string(
    "SIM_EMPIRICAL_DATA_PATH",
    "/Users/JNyando/Library/CloudStorage/OneDrive-CompassionInternational/Thesis Work/Empirical Analysis/Clean Data/Compassion_International_Data_Cleaned.csv"
  )

  dir.create(working_dir, recursive = TRUE, showWarnings = FALSE)
  working_dir <- normalizePath(working_dir, winslash = "/", mustWork = FALSE)
  setwd(working_dir)

  paths <- create_output_dirs(working_dir)
  true_params <- build_true_parameters()
  config$cluster_template <- build_cluster_template(empirical_data_path)

  runtime_estimate <- estimate_runtime_hours(
    sample_sizes = config$sample_sizes,
    n_reps = config$n_reps,
    iter_warmup = config$iter_warmup,
    iter_sampling = config$iter_sampling,
    chains = config$chains,
    workers = config$workers,
    parallel_chains = config$parallel_chains
  )

  message("Using custom cmdstanr Stan code because ordbetareg v0.8 assumes global cutpoints.")
  message(sprintf("Working directory: %s", working_dir))
  message(sprintf(
    "Clustered DGP uses %d empirical centers from: %s",
    nrow(config$cluster_template),
    empirical_data_path
  ))
  message(sprintf(
    "Expected runtime (rough heuristic): %.1f to %.1f hours",
    runtime_estimate[["lower"]],
    runtime_estimate[["upper"]]
  ))
  message(sprintf(
    "Configuration: sample sizes = %s; replicates per N = %d; chains = %d; warmup = %d; sampling = %d; workers = %d; parallel_chains = %d",
    paste(config$sample_sizes, collapse = ", "),
    config$n_reps,
    config$chains,
    config$iter_warmup,
    config$iter_sampling,
    config$workers,
    config$parallel_chains
  ))

  boundary_check <- estimate_boundary_rates(true_params$report, seed = config$seed)
  expected_boundary_total <- boundary_check$expected_boundary_rate
  message(sprintf(
    "DGP pre-flight check: expected zero rate = %.3f, expected one rate = %.3f, expected total boundary rate = %.3f",
    boundary_check$expected_zero_rate,
    boundary_check$expected_one_rate,
    expected_boundary_total
  ))
  if (expected_boundary_total < 0.15 || expected_boundary_total > 0.20) {
    warning(
      paste(
        "The supplied true cutpoints do not reproduce the requested total boundary range of 15% to 20% under the stated covariate distributions.",
        "The script proceeds with the current true values and records this mismatch."
      ),
      call. = FALSE
    )
  }

  write_true_parameter_tables(true_params$table, paths$tables)
  readr::write_csv(boundary_check, file.path(paths$diagnostics, "dgp_boundary_check.csv"))
  readr::write_csv(config$cluster_template, file.path(paths$diagnostics, "cluster_template.csv"))
  saveRDS(true_params, file.path(paths$rds_objects, "true_parameters.rds"))
  saveRDS(config$cluster_template, file.path(paths$rds_objects, "cluster_template.rds"))

  stan_file <- file.path(paths$rds_objects, "modified_gender_specific_ordered_beta_clustered.stan")
  write_stan_model(stan_file)
  model_paths <- compile_stan_model(stan_file)

  if (config$workers > 1L) {
    future::plan(future::multisession, workers = config$workers)
  } else {
    future::plan(future::sequential)
  }
  on.exit(future::plan(future::sequential), add = TRUE)

  per_n_results <- vector("list", length(config$sample_sizes))
  names(per_n_results) <- as.character(config$sample_sizes)

  for (sample_size in config$sample_sizes) {
    per_n_results[[as.character(sample_size)]] <- run_sample_size(
      sample_size = sample_size,
      config = config,
      true_params = true_params$report,
      model_paths = model_paths,
      parameter_lookup = true_params$lookup,
      paths = paths
    )
  }

  all_results <- unname(unlist(per_n_results, recursive = FALSE))
  master_summary <- flatten_master_summary(all_results)
  parameter_results <- flatten_parameter_results(all_results)
  sbc_ranks <- parameter_results |>
    dplyr::filter(status == "ok") |>
    dplyr::select(sample_size, replicate_id, parameter, rank, ndraws, converged)

  convergence_table <- compute_convergence_table(master_summary, config$sample_sizes)
  recovery_tables <- compute_recovery_tables(parameter_results, config$sample_sizes, true_params$lookup)
  sbc_chisq_table <- run_sbc_uniformity_tests(sbc_ranks)

  readr::write_csv(master_summary, file.path(paths$tables, "master_simulation_summary.csv"))
  readr::write_csv(master_summary, file.path(paths$diagnostics, "convergence_log.csv"))

  readr::write_csv(convergence_table, file.path(paths$tables, "table_4_2_convergence.csv"))
  readr::write_csv(recovery_tables$bias, file.path(paths$tables, "table_4_3_bias.csv"))
  readr::write_csv(recovery_tables$rmse, file.path(paths$tables, "table_4_4_rmse.csv"))
  readr::write_csv(recovery_tables$coverage, file.path(paths$tables, "table_4_5_coverage.csv"))
  readr::write_csv(sbc_chisq_table, file.path(paths$tables, "table_4_6_sbc_chisq.csv"))

  readr::write_csv(sbc_ranks, file.path(paths$sbc, "sbc_rank_statistics_all.csv"))
  invisible(purrr::walk(config$sample_sizes, function(sample_size) {
    sbc_subset <- sbc_ranks |>
      dplyr::filter(sample_size == !!sample_size)
    readr::write_csv(
      sbc_subset,
      file.path(paths$sbc, sprintf("sbc_rank_statistics_N%d.csv", sample_size))
    )
  }))

  plot_convergence_rates(
    convergence_table,
    file.path(paths$figures, "fig_4_1_convergence_rates.pdf")
  )
  plot_bias_trends(
    recovery_tables$bias,
    true_params$lookup,
    file.path(paths$figures, "fig_4_2_bias_trends.pdf")
  )
  plot_rmse_trends(
    recovery_tables$rmse,
    true_params$lookup,
    file.path(paths$figures, "fig_4_3_rmse_trends.pdf")
  )
  plot_coverage_rates(
    recovery_tables$coverage,
    true_params$lookup,
    file.path(paths$figures, "fig_4_4_coverage.pdf")
  )
  sbc_focus_n <- if (2000L %in% config$sample_sizes) 2000L else max(config$sample_sizes)

  plot_sbc_histograms(
    sbc_ranks,
    true_params$lookup,
    sample_size_focus = sbc_focus_n,
    figure_path = file.path(paths$figures, "fig_4_5_sbc_histograms.pdf")
  )
  plot_trace_diagnostics(
    all_results,
    config$sample_sizes,
    true_params$lookup,
    file.path(paths$diagnostics, "trace_plots_sample.pdf")
  )

  message("Simulation study script finished.")
  invisible(
    list(
      master_summary = master_summary,
      convergence_table = convergence_table,
      bias_table = recovery_tables$bias,
      rmse_table = recovery_tables$rmse,
      coverage_table = recovery_tables$coverage,
      sbc_chisq_table = sbc_chisq_table
    )
  )
}


assign("run_clustered_simulation_study", main, envir = .GlobalEnv)
})

### Real Dataset
local({

options(stringsAsFactors = FALSE)

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || all(is.na(x))) y else x
}

env_string <- function(name, default) {
  value <- Sys.getenv(name, unset = default)
  if (!nzchar(value)) default else value
}

env_flag <- function(name, default = FALSE) {
  value <- tolower(Sys.getenv(name, unset = if (default) "true" else "false"))
  value %in% c("1", "true", "t", "yes", "y")
}

env_int <- function(name, default) {
  value <- Sys.getenv(name, unset = "")
  if (!nzchar(value)) as.integer(default) else as.integer(value)
}

env_num <- function(name, default) {
  value <- Sys.getenv(name, unset = "")
  if (!nzchar(value)) as.numeric(default) else as.numeric(value)
}

install_if_missing <- function(pkg, skip_install = FALSE) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    return(invisible(TRUE))
  }

  if (skip_install) {
    stop(sprintf("Package '%s' is required but not installed.", pkg), call. = FALSE)
  }

  message(sprintf("Installing missing package: %s", pkg))

  if (pkg == "cmdstanr") {
    repos <- c("https://mc-stan.org/r-packages/", getOption("repos"))
    install.packages("cmdstanr", repos = repos)
  } else if (pkg == "ordbetareg") {
    try(utils::install.packages("ordbetareg", repos = "https://cloud.r-project.org"), silent = TRUE)
    if (!requireNamespace("ordbetareg", quietly = TRUE)) {
      if (!requireNamespace("remotes", quietly = TRUE)) {
        utils::install.packages("remotes", repos = "https://cloud.r-project.org")
      }
      remotes::install_github("saudiwin/ordbetareg")
    }
  } else {
    utils::install.packages(pkg, repos = "https://cloud.r-project.org")
  }

  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Package '%s' could not be installed.", pkg), call. = FALSE)
  }

  invisible(TRUE)
}

load_required_packages <- function(skip_install = FALSE) {
  pkgs <- c(
    "readr",
    "dplyr",
    "tidyr",
    "purrr",
    "ggplot2",
    "scales",
    "gridExtra",
    "gt",
    "kableExtra",
    "brms",
    "ordbetareg",
    "cmdstanr",
    "posterior",
    "bayesplot",
    "loo",
    "stringr",
    "tibble"
  )

  invisible(lapply(pkgs, install_if_missing, skip_install = skip_install))

  suppressPackageStartupMessages({
    library(readr)
    library(dplyr)
    library(tidyr)
    library(purrr)
    library(ggplot2)
    library(scales)
    library(gridExtra)
    library(gt)
    library(kableExtra)
    library(brms)
    library(ordbetareg)
    library(cmdstanr)
    library(posterior)
    library(bayesplot)
    library(loo)
    library(stringr)
    library(tibble)
  })
}

ensure_cmdstan <- function(skip_install = FALSE) {
  cmdstan_path <- tryCatch(cmdstanr::cmdstan_path(), error = function(e) NULL)
  if (!is.null(cmdstan_path) && nzchar(cmdstan_path)) {
    return(invisible(cmdstan_path))
  }

  if (skip_install) {
    stop("CmdStan is required but not installed.", call. = FALSE)
  }

  message("CmdStan not found. Installing CmdStan.")
  cmdstanr::install_cmdstan(cores = max(1L, parallel::detectCores() - 1L), overwrite = FALSE)
  cmdstanr::cmdstan_path()
}

create_output_dirs <- function(output_root) {
  paths <- list(
    output_root = output_root,
    tables = file.path(output_root, "tables"),
    figures = file.path(output_root, "figures"),
    diagnostics = file.path(output_root, "diagnostics"),
    model_objects = file.path(output_root, "model_objects"),
    data = file.path(output_root, "data")
  )

  invisible(purrr::walk(paths, dir.create, recursive = TRUE, showWarnings = FALSE))
  paths
}

theme_thesis <- function(base_family = "serif") {
  ggplot2::theme_minimal(base_size = 11, base_family = base_family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", hjust = 0.5),
      axis.title = ggplot2::element_text(face = "bold"),
      legend.title = ggplot2::element_text(face = "bold"),
      strip.text = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank()
    )
}

save_plot_bundle <- function(plot_obj, path_base, width = 8, height = 5) {
  ggplot2::ggsave(paste0(path_base, ".png"), plot = plot_obj, width = width, height = height, dpi = 300)
  ggplot2::ggsave(paste0(path_base, ".pdf"), plot = plot_obj, width = width, height = height)
}

save_table_png <- function(df, title, output_path, base_family = "serif", width = 11) {
  row_count <- max(nrow(df), 1L)
  device_height <- max(3.2, 1.35 + 0.34 * (row_count + 1))

  table_theme <- gridExtra::ttheme_minimal(
    base_size = 10,
    base_family = base_family,
    colhead = list(
      fg_params = list(fontface = "bold", col = "white", fontsize = 10.5),
      bg_params = list(fill = rep("#274C77", ncol(df)), col = "#274C77")
    ),
    core = list(
      fg_params = list(col = "#1F1F1F", fontsize = 9.5),
      bg_params = list(fill = rep(c("#F7F3EE", "#FFFFFF"), length.out = row_count), col = "#D6D1C4")
    )
  )

  table_grob <- gridExtra::tableGrob(as.data.frame(df, stringsAsFactors = FALSE), rows = NULL, theme = table_theme)
  title_grob <- grid::textGrob(
    title,
    x = 0.5,
    hjust = 0.5,
    gp = grid::gpar(fontfamily = base_family, fontsize = 12, fontface = "bold", col = "#1F1F1F")
  )

  grDevices::png(output_path, width = width, height = device_height, units = "in", res = 300)
  grid::grid.newpage()
  gridExtra::grid.arrange(title_grob, table_grob, heights = c(0.11, 0.89))
  grDevices::dev.off()
}

save_table_bundle <- function(df, title, base_name, tables_dir, base_family = "serif", digits = 3) {
  csv_path <- file.path(tables_dir, paste0(base_name, ".csv"))
  html_path <- file.path(tables_dir, paste0(base_name, "_gt.html"))
  png_path <- file.path(tables_dir, paste0(base_name, ".png"))

  readr::write_csv(df, csv_path)

  sass_cache_dir <- file.path(tables_dir, ".sass-cache")
  dir.create(sass_cache_dir, recursive = TRUE, showWarnings = FALSE)
  old_sass_cache <- getOption("sass.cache")
  options(sass.cache = sass_cache_dir)
  on.exit(options(sass.cache = old_sass_cache), add = TRUE)

  gt_table <- gt::gt(df) |>
    gt::tab_header(title = title)

  numeric_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (length(numeric_cols)) {
    gt_table <- gt::fmt_number(gt_table, columns = numeric_cols, decimals = digits)
  }

  writeLines(gt::as_raw_html(gt_table), con = html_path, useBytes = TRUE)
  save_table_png(df, title = title, output_path = png_path, base_family = base_family)

  invisible(list(csv = csv_path, html = html_path, png = png_path))
}

skewness_stat <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3L) {
    return(NA_real_)
  }
  m <- mean(x)
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) {
    return(0)
  }
  (n / ((n - 1) * (n - 2))) * sum(((x - m) / s)^3)
}

kurtosis_stat <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 4L) {
    return(NA_real_)
  }
  m <- mean(x)
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) {
    return(0)
  }
  term1 <- (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * sum(((x - m) / s)^4)
  term2 <- (3 * (n - 1)^2) / ((n - 2) * (n - 3))
  term1 - term2
}

prepare_analysis_data <- function(data_path) {
  resolve_column_name <- function(data_names, candidates) {
    matched <- candidates[candidates %in% data_names]
    if (!length(matched)) NA_character_ else matched[[1]]
  }

  required_columns <- c(
    "analysisid_anon",
    "female",
    "gender_label",
    "fcpid_anon",
    "gic_mdas_fid",
    "gic_mdas_trans",
    "ya_clar_meaning_index"
  )

  raw_data <- readr::read_csv(data_path, show_col_types = FALSE, progress = FALSE)
  outcome_col <- resolve_column_name(names(raw_data), c("WHO-5 Well Being Index", "WHO.5.Well.Being.Index"))
  who5_100_col <- resolve_column_name(names(raw_data), c("hlth_who_mental", "WHO-5 Mental Health Score"))

  missing_columns <- setdiff(required_columns, names(raw_data))
  if (length(missing_columns) || is.na(outcome_col)) {
    if (is.na(outcome_col)) {
      missing_columns <- c(missing_columns, "WHO-5 outcome column")
    }
    stop(sprintf("Missing required columns: %s", paste(missing_columns, collapse = ", ")), call. = FALSE)
  }

  analysis_data <- raw_data |>
    dplyr::transmute(
      respondent_id = analysisid_anon,
      who5 = as.numeric(.data[[outcome_col]]),
      who5_100 = if (!is.na(who5_100_col)) as.numeric(.data[[who5_100_col]]) else as.numeric(.data[[outcome_col]]) * 100,
      female = as.integer(female),
      gender = factor(gender_label, levels = c("Female", "Male")),
      male = ifelse(as.integer(female) == 1L, 0L, 1L),
      center_raw = factor(fcpid_anon),
      faith_identity = as.numeric(gic_mdas_fid),
      transcendence = as.numeric(gic_mdas_trans),
      meaning_index = as.numeric(ya_clar_meaning_index)
    ) |>
    tidyr::drop_na()

  analysis_data <- analysis_data |>
    dplyr::mutate(
      center_id = factor(center_raw),
      center_index = as.integer(center_id),
      faith_identity_z = as.numeric(scale(faith_identity)),
      transcendence_z = as.numeric(scale(transcendence)),
      meaning_index_z = as.numeric(scale(meaning_index)),
      boundary_group = dplyr::case_when(
        who5 == 0 ~ "Zero",
        who5 == 1 ~ "One",
        TRUE ~ "Interior"
      ),
      boundary_group = factor(boundary_group, levels = c("Zero", "One", "Interior"))
    ) |>
    dplyr::select(-center_raw)

  analysis_data
}

make_who5_summary_table <- function(data) {
  summarise_group <- function(df, label) {
    tibble::tibble(
      group = label,
      n = nrow(df),
      n_centers = dplyr::n_distinct(df$center_id),
      mean = mean(df$who5_100),
      median = stats::median(df$who5_100),
      sd = stats::sd(df$who5_100),
      iqr = stats::IQR(df$who5_100),
      skewness = skewness_stat(df$who5_100),
      kurtosis = kurtosis_stat(df$who5_100),
      prop_zero = mean(df$who5 == 0),
      prop_one = mean(df$who5 == 1)
    )
  }

  dplyr::bind_rows(
    summarise_group(data, "Overall"),
    summarise_group(dplyr::filter(data, gender == "Female"), "Female"),
    summarise_group(dplyr::filter(data, gender == "Male"), "Male")
  )
}

make_covariate_summary_table <- function(data) {
  bind_rows(
    data |>
      dplyr::group_by(gender) |>
      dplyr::summarise(
        variable = "Faith identity",
        mean = mean(faith_identity),
        sd = stats::sd(faith_identity),
        median = stats::median(faith_identity),
        iqr = stats::IQR(faith_identity),
        .groups = "drop"
      ),
    data |>
      dplyr::group_by(gender) |>
      dplyr::summarise(
        variable = "Transcendence",
        mean = mean(transcendence),
        sd = stats::sd(transcendence),
        median = stats::median(transcendence),
        iqr = stats::IQR(transcendence),
        .groups = "drop"
      ),
    data |>
      dplyr::group_by(gender) |>
      dplyr::summarise(
        variable = "Meaning index",
        mean = mean(meaning_index),
        sd = stats::sd(meaning_index),
        median = stats::median(meaning_index),
        iqr = stats::IQR(meaning_index),
        .groups = "drop"
      )
  ) |>
    dplyr::arrange(variable, gender)
}

make_boundary_table <- function(data) {
  data |>
    dplyr::group_by(gender) |>
    dplyr::summarise(
      n = dplyr::n(),
      zeros = sum(who5 == 0),
      ones = sum(who5 == 1),
      total_boundary = sum(who5 %in% c(0, 1)),
      prop_zero = mean(who5 == 0),
      prop_one = mean(who5 == 1),
      prop_boundary = mean(who5 %in% c(0, 1)),
      .groups = "drop"
    )
}

plot_who5_distribution <- function(data) {
  ggplot2::ggplot(data, ggplot2::aes(x = who5_100)) +
    ggplot2::geom_histogram(binwidth = 4, fill = "#355070", color = "white", boundary = 0) +
    ggplot2::geom_vline(xintercept = c(0, 100), linetype = "dashed", color = "#B23A48") +
    ggplot2::labs(
      title = "Distribution of WHO-5 Well-Being Index",
      x = "WHO-5 Well-Being Index (0-100)",
      y = "Count"
    ) +
    theme_thesis()
}

plot_boundary_by_gender <- function(boundary_table) {
  plot_data <- boundary_table |>
    dplyr::select(gender, prop_zero, prop_one) |>
    tidyr::pivot_longer(cols = c(prop_zero, prop_one), names_to = "boundary", values_to = "proportion") |>
    dplyr::mutate(boundary = dplyr::recode(boundary, prop_zero = "Zero", prop_one = "One"))

  ggplot2::ggplot(plot_data, ggplot2::aes(x = gender, y = proportion, fill = boundary)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.7), width = 0.6) +
    ggplot2::scale_fill_manual(values = c("Zero" = "#B23A48", "One" = "#2A9D8F")) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(
      title = "Boundary Observations by Gender",
      x = "Gender",
      y = "Proportion",
      fill = "Boundary"
    ) +
    theme_thesis()
}

plot_gender_density <- function(data) {
  ggplot2::ggplot(
    dplyr::filter(data, who5 > 0, who5 < 1),
    ggplot2::aes(x = who5_100, fill = gender, color = gender)
  ) +
    ggplot2::geom_density(alpha = 0.25, linewidth = 0.8) +
    ggplot2::scale_fill_manual(values = c("Female" = "#C45A73", "Male" = "#2F5D8A")) +
    ggplot2::scale_color_manual(values = c("Female" = "#C45A73", "Male" = "#2F5D8A")) +
    ggplot2::labs(
      title = "Gender-Stratified Density Comparison",
      x = "WHO-5 Well-Being Index (0-100)",
      y = "Density",
      fill = "Gender",
      color = "Gender"
    ) +
    theme_thesis()
}

modified_ordbeta_clustered_stan_code <- function(variable_phi = FALSE) {
  phi_parameters <- if (!variable_phi) {
    c(
      "  real<lower=0> phi;"
    )
  } else {
    c(
      "  real phi_intercept;",
      "  real phi_male;",
      "  real phi_faith_identity;",
      "  real phi_transcendence;",
      "  real phi_meaning_index;"
    )
  }

  phi_transformed <- if (!variable_phi) {
    c("  vector[N] phi_vec = rep_vector(phi, N);")
  } else {
    c(
      "  vector[N] phi_vec;",
      "  for (n in 1:N) {",
      "    phi_vec[n] = exp(",
      "      phi_intercept +",
      "      phi_male * male[n] +",
      "      phi_faith_identity * faith_identity_z[n] +",
      "      phi_transcendence * transcendence_z[n] +",
      "      phi_meaning_index * meaning_index_z[n]",
      "    );",
      "  }"
    )
  }

  phi_priors <- if (!variable_phi) {
    c("  phi ~ exponential(1);")
  } else {
    c(
      "  phi_intercept ~ normal(0, 1.5);",
      "  phi_male ~ normal(0, 1);",
      "  phi_faith_identity ~ normal(0, 1);",
      "  phi_transcendence ~ normal(0, 1);",
      "  phi_meaning_index ~ normal(0, 1);"
    )
  }

  phi_generated <- if (!variable_phi) {
    c("  real mean_phi = phi;")
  } else {
    c("  real mean_phi = mean(phi_vec);")
  }

  stan_lines <- c(
    "functions {",
    "  real ordered_beta_gender_lpdf(real y, real eta, real phi, real k1, real k2) {",
    "    if (y <= 0) {",
    "      return log1m_inv_logit(eta - k1);",
    "    } else if (y >= 1) {",
    "      return log_inv_logit(eta - k2);",
    "    }",
    "    return log_diff_exp(log_inv_logit(eta - k1), log_inv_logit(eta - k2)) +",
    "      beta_lpdf(y | inv_logit(eta) * phi, (1 - inv_logit(eta)) * phi);",
    "  }",
    "}",
    "data {",
    "  int<lower=1> N;",
    "  int<lower=1> J;",
    "  vector<lower=0, upper=1>[N] y;",
    "  array[N] int<lower=1, upper=J> center_id;",
    "  array[N] int<lower=0, upper=1> male;",
    "  vector[N] faith_identity_z;",
    "  vector[N] transcendence_z;",
    "  vector[N] meaning_index_z;",
    "}",
    "parameters {",
    "  real beta_male;",
    "  real beta_faith_identity;",
    "  real beta_transcendence;",
    "  real beta_meaning_index;",
    "  real delta1;",
    "  real delta2;",
    "  real k1_gender_shift;",
    "  real gap_gender_shift;",
    "  vector[J] z_center;",
    "  real<lower=0> sigma_center;",
    phi_parameters,
    "}",
    "transformed parameters {",
    "  vector[N] eta;",
    "  vector[N] k1;",
    "  vector[N] k2;",
    "  vector[J] center_re;",
    phi_transformed,
    "  center_re = z_center * sigma_center;",
    "  for (n in 1:N) {",
    "    eta[n] = beta_male * male[n] +",
    "      beta_faith_identity * faith_identity_z[n] +",
    "      beta_transcendence * transcendence_z[n] +",
    "      beta_meaning_index * meaning_index_z[n] +",
    "      center_re[center_id[n]];",
    "    k1[n] = delta1 + k1_gender_shift * male[n];",
    "    k2[n] = k1[n] + exp(delta2 + gap_gender_shift * male[n]);",
    "  }",
    "}",
    "model {",
    "  beta_male ~ normal(0, 2.5);",
    "  beta_faith_identity ~ normal(0, 2.5);",
    "  beta_transcendence ~ normal(0, 2.5);",
    "  beta_meaning_index ~ normal(0, 2.5);",
    "  delta1 ~ normal(0, 5);",
    "  delta2 ~ normal(0, 5);",
    "  k1_gender_shift ~ normal(0, 2);",
    "  gap_gender_shift ~ normal(0, 2);",
    "  z_center ~ normal(0, 1);",
    "  sigma_center ~ exponential(1);",
    phi_priors,
    "  for (n in 1:N) {",
    "    target += ordered_beta_gender_lpdf(y[n] | eta[n], phi_vec[n], k1[n], k2[n]);",
    "  }",
    "}",
    "generated quantities {",
    "  real k1_base = delta1;",
    "  real k2_base = delta1 + exp(delta2);",
    "  real k1_male = delta1 + k1_gender_shift;",
    "  real k2_male = k1_male + exp(delta2 + gap_gender_shift);",
    "  real k2_gender_shift = k2_male - k2_base;",
    phi_generated,
    "  vector[N] log_lik;",
    "  for (n in 1:N) {",
    "    log_lik[n] = ordered_beta_gender_lpdf(y[n] | eta[n], phi_vec[n], k1[n], k2[n]);",
    "  }",
    "}"
  )

  paste(stan_lines, collapse = "\n")
}

write_and_compile_modified_model <- function(stan_file, variable_phi = FALSE) {
  writeLines(modified_ordbeta_clustered_stan_code(variable_phi = variable_phi), con = stan_file)
  model <- cmdstanr::cmdstan_model(stan_file = stan_file, quiet = TRUE)
  list(stan_file = stan_file, exe_file = model$exe_file(), variable_phi = variable_phi)
}

build_modified_data_list <- function(data) {
  list(
    N = nrow(data),
    J = dplyr::n_distinct(data$center_index),
    y = data$who5,
    center_id = as.integer(data$center_index),
    male = as.integer(data$male),
    faith_identity_z = data$faith_identity_z,
    transcendence_z = data$transcendence_z,
    meaning_index_z = data$meaning_index_z
  )
}

fit_modified_model <- function(data, model_paths, config, seed_offset = 0L) {
  model <- cmdstanr::cmdstan_model(
    stan_file = model_paths$stan_file,
    exe_file = model_paths$exe_file,
    compile = FALSE,
    quiet = TRUE
  )

  model$sample(
    data = build_modified_data_list(data),
    seed = config$seed + seed_offset,
    chains = config$chains,
    parallel_chains = config$parallel_chains,
    iter_warmup = config$iter_warmup,
    iter_sampling = config$iter_sampling,
    adapt_delta = config$adapt_delta,
    max_treedepth = config$max_treedepth,
    refresh = 0,
    show_messages = FALSE,
    show_exceptions = FALSE
  )
}

fit_original_ordbeta <- function(data, config) {
  base_formula <- brms::bf(
    who5 ~ 0 + male + faith_identity_z + transcendence_z + meaning_index_z + (1 | center_id)
  )

  tryCatch(
    ordbetareg::ordbetareg(
      formula = base_formula,
      data = data,
      true_bounds = c(0, 1),
      coef_prior_mean = 0,
      coef_prior_SD = 2.5,
      phi_prior = 1,
      chains = config$chains,
      iter = config$iter_warmup + config$iter_sampling,
      warmup = config$iter_warmup,
      seed = config$seed + 1000L,
      backend = "cmdstanr",
      cores = config$parallel_chains,
      refresh = 0,
      control = list(adapt_delta = config$adapt_delta)
    ),
    error = function(e) {
      fallback_formula <- brms::bf(
        who5 ~ male + faith_identity_z + transcendence_z + meaning_index_z + (1 | center_id)
      )
      ordbetareg::ordbetareg(
        formula = fallback_formula,
        data = data,
        true_bounds = c(0, 1),
        coef_prior_mean = 0,
        coef_prior_SD = 2.5,
        phi_prior = 1,
        chains = config$chains,
        iter = config$iter_warmup + config$iter_sampling,
        warmup = config$iter_warmup,
        seed = config$seed + 1000L,
        backend = "cmdstanr",
        cores = config$parallel_chains,
        refresh = 0,
        control = list(adapt_delta = config$adapt_delta)
      )
    }
  )
}

select_draw_indices <- function(n_draws, max_draws, seed = 20260311L) {
  if (n_draws <= max_draws) {
    seq_len(n_draws)
  } else {
    set.seed(seed)
    sort(sample.int(n_draws, size = max_draws))
  }
}

extract_modified_draws_df <- function(fit, max_draws = NULL, seed = 20260311L) {
  draws_df <- posterior::as_draws_df(fit$draws())
  if (is.null(max_draws)) {
    return(draws_df)
  }
  draws_df[select_draw_indices(nrow(draws_df), max_draws, seed = seed), , drop = FALSE]
}

summarise_modified_parameters <- function(fit) {
  parameter_map <- c(
    beta_male = "Male effect",
    beta_faith_identity = "Faith identity effect",
    beta_transcendence = "Transcendence effect",
    beta_meaning_index = "Meaning index effect",
    sigma_center = "Center random-intercept SD",
    phi = "Precision (phi)",
    mean_phi = "Mean precision",
    k1_base = "Female lower cutpoint",
    k2_base = "Female upper cutpoint",
    k1_gender_shift = "Male lower cutpoint shift",
    k2_gender_shift = "Male upper cutpoint shift",
    k1_male = "Male lower cutpoint",
    k2_male = "Male upper cutpoint"
  )

  available <- posterior::variables(fit$draws())
  target_vars <- names(parameter_map)[names(parameter_map) %in% available]

  draws <- fit$draws(variables = target_vars)
  draws_df <- posterior::as_draws_df(draws)
  diagnostics <- posterior::summarise_draws(draws, posterior::rhat, posterior::ess_bulk, posterior::ess_tail) |>
    dplyr::rename_with(~sub("^posterior::", "", .x)) |>
    dplyr::rename(parameter = variable)

  purrr::map_dfr(target_vars, function(param) {
    values <- draws_df[[param]]
    tibble::tibble(
      parameter = param,
      posterior_mean = mean(values),
      posterior_sd = stats::sd(values),
      q05 = stats::quantile(values, 0.05),
      q50 = stats::quantile(values, 0.50),
      q95 = stats::quantile(values, 0.95)
    )
  }) |>
    dplyr::left_join(diagnostics, by = "parameter") |>
    dplyr::mutate(description = parameter_map[parameter]) |>
    dplyr::select(parameter, description, posterior_mean, posterior_sd, q05, q50, q95, rhat, ess_bulk, ess_tail)
}

summarise_variable_phi_parameters <- function(fit) {
  parameter_map <- c(
    phi_intercept = "Dispersion intercept",
    phi_male = "Dispersion: male",
    phi_faith_identity = "Dispersion: faith identity",
    phi_transcendence = "Dispersion: transcendence",
    phi_meaning_index = "Dispersion: meaning index",
    mean_phi = "Average implied phi"
  )

  draws <- fit$draws(variables = names(parameter_map))
  draws_df <- posterior::as_draws_df(draws)
  diagnostics <- posterior::summarise_draws(draws, posterior::rhat, posterior::ess_bulk) |>
    dplyr::rename_with(~sub("^posterior::", "", .x)) |>
    dplyr::rename(parameter = variable)

  purrr::map_dfr(names(parameter_map), function(param) {
    values <- draws_df[[param]]
    tibble::tibble(
      parameter = param,
      posterior_mean = mean(values),
      posterior_sd = stats::sd(values),
      q05 = stats::quantile(values, 0.05),
      q50 = stats::quantile(values, 0.50),
      q95 = stats::quantile(values, 0.95)
    )
  }) |>
    dplyr::left_join(diagnostics, by = "parameter") |>
    dplyr::mutate(description = parameter_map[parameter]) |>
    dplyr::select(parameter, description, posterior_mean, posterior_sd, q05, q50, q95, rhat, ess_bulk)
}

summarise_original_parameters <- function(fit) {
  draws_df <- posterior::as_draws_df(fit)
  all_names <- names(draws_df)

  keep <- all_names[
    grepl("^b_", all_names) |
      grepl("^sd_.*__Intercept$", all_names) |
      grepl("cutzero", all_names) |
      grepl("cutone", all_names) |
      all_names %in% c("phi")
  ]

  diagnostics <- posterior::summarise_draws(fit, posterior::rhat, posterior::ess_bulk, posterior::ess_tail) |>
    dplyr::rename_with(~sub("^posterior::", "", .x)) |>
    dplyr::rename(parameter = variable) |>
    dplyr::filter(parameter %in% keep)

  summary_tbl <- purrr::map_dfr(keep, function(param) {
    values <- draws_df[[param]]
    tibble::tibble(
      parameter = param,
      posterior_mean = mean(values),
      posterior_sd = stats::sd(values),
      q05 = stats::quantile(values, 0.05),
      q50 = stats::quantile(values, 0.50),
      q95 = stats::quantile(values, 0.95)
    )
  }) |>
    dplyr::left_join(diagnostics, by = "parameter")

  raw_map <- c(
    b_male = "Male effect",
    b_faith_identity_z = "Faith identity effect",
    b_transcendence_z = "Transcendence effect",
    b_meaning_index_z = "Meaning index effect",
    phi = "Precision (phi)"
  )

  summary_tbl <- summary_tbl |>
    dplyr::mutate(
      description = dplyr::case_when(
        parameter %in% names(raw_map) ~ raw_map[parameter],
        grepl("^sd_.*__Intercept$", parameter) ~ "Center random-intercept SD",
        grepl("cutzero", parameter) ~ "Lower cutpoint parameter",
        grepl("cutone", parameter) ~ "Upper cutpoint gap parameter",
        TRUE ~ parameter
      )
    )

  cutzero_name <- keep[grepl("cutzero", keep)][1] %||% NA_character_
  cutone_name <- keep[grepl("cutone", keep)][1] %||% NA_character_

  if (is.character(cutzero_name) && is.character(cutone_name) &&
      !is.na(cutzero_name) && !is.na(cutone_name) &&
      cutzero_name %in% names(draws_df) && cutone_name %in% names(draws_df)) {
    lower_cut <- plogis(draws_df[[cutzero_name]])
    upper_cut <- plogis(draws_df[[cutzero_name]] + exp(draws_df[[cutone_name]]))

    derived_tbl <- tibble::tibble(
      parameter = c("derived_lower_cutpoint", "derived_upper_cutpoint"),
      description = c("Lower cutpoint (response scale)", "Upper cutpoint (response scale)"),
      posterior_mean = c(mean(lower_cut), mean(upper_cut)),
      posterior_sd = c(stats::sd(lower_cut), stats::sd(upper_cut)),
      q05 = c(stats::quantile(lower_cut, 0.05), stats::quantile(upper_cut, 0.05)),
      q50 = c(stats::quantile(lower_cut, 0.50), stats::quantile(upper_cut, 0.50)),
      q95 = c(stats::quantile(lower_cut, 0.95), stats::quantile(upper_cut, 0.95)),
      rhat = NA_real_,
      ess_bulk = NA_real_,
      ess_tail = NA_real_
    )

    summary_tbl <- dplyr::bind_rows(summary_tbl, derived_tbl)
  }

  summary_tbl |>
    dplyr::select(parameter, description, posterior_mean, posterior_sd, q05, q50, q95, rhat, ess_bulk, ess_tail)
}

extract_fit_quality <- function(fit, model_label) {
  if (inherits(fit, "CmdStanMCMC")) {
    draws <- fit$draws()
    diag_tbl <- posterior::summarise_draws(draws, posterior::rhat, posterior::ess_bulk) |>
      dplyr::rename_with(~sub("^posterior::", "", .x))
    diagnostic_summary <- fit$diagnostic_summary(quiet = TRUE)
    divergences <- suppressWarnings(sum(unlist(diagnostic_summary[["num_divergent"]]), na.rm = TRUE))
    tibble::tibble(
      model = model_label,
      max_rhat = max(diag_tbl$rhat, na.rm = TRUE),
      min_bulk_ess = min(diag_tbl$ess_bulk, na.rm = TRUE),
      divergences = divergences
    )
  } else {
    fit_summary <- summary(fit)
    tibble::tibble(
      model = model_label,
      max_rhat = max(c(fit_summary$fixed[, "Rhat"], unlist(lapply(fit_summary$random, function(x) x[, "Rhat"]))), na.rm = TRUE),
      min_bulk_ess = min(c(fit_summary$fixed[, "Bulk_ESS"], unlist(lapply(fit_summary$random, function(x) x[, "Bulk_ESS"]))), na.rm = TRUE),
      divergences = sum(brms::nuts_params(fit)$Parameter == "divergent__" & brms::nuts_params(fit)$Value > 0, na.rm = TRUE)
    )
  }
}

compute_modified_components <- function(draws_df, data, use_new_center = FALSE, seed = 20260311L) {
  n_draws <- nrow(draws_df)
  n_obs <- nrow(data)
  if (n_draws == 0L || n_obs == 0L) {
    return(list(p_zero = numeric(), p_cont = numeric(), p_one = numeric(), e_y = numeric()))
  }

  set.seed(seed)

  sum_zero <- numeric(n_draws)
  sum_cont <- numeric(n_draws)
  sum_one <- numeric(n_draws)
  sum_ey <- numeric(n_draws)

  for (i in seq_len(n_obs)) {
    if (use_new_center) {
      center_effect <- stats::rnorm(n_draws, mean = 0, sd = draws_df$sigma_center)
    } else {
      center_effect <- draws_df[[sprintf("center_re[%d]", data$center_index[i])]]
    }

    eta <- draws_df$beta_male * data$male[i] +
      draws_df$beta_faith_identity * data$faith_identity_z[i] +
      draws_df$beta_transcendence * data$transcendence_z[i] +
      draws_df$beta_meaning_index * data$meaning_index_z[i] +
      center_effect

    mu <- plogis(eta)
    k1 <- draws_df$k1_base + draws_df$k1_gender_shift * data$male[i]
    k2 <- draws_df$k2_base + draws_df$k2_gender_shift * data$male[i]
    p_zero <- 1 - plogis(eta - k1)
    p_one <- plogis(eta - k2)
    p_cont <- pmax(1 - p_zero - p_one, 0)
    e_y <- p_one + p_cont * mu

    sum_zero <- sum_zero + p_zero
    sum_cont <- sum_cont + p_cont
    sum_one <- sum_one + p_one
    sum_ey <- sum_ey + e_y
  }

  list(
    p_zero = sum_zero / n_obs,
    p_cont = sum_cont / n_obs,
    p_one = sum_one / n_obs,
    e_y = sum_ey / n_obs
  )
}

compute_modified_effect_draws <- function(draws_df, data, covariate, delta = 1, subset_gender = NULL) {
  working_data <- data
  if (!is.null(subset_gender)) {
    working_data <- dplyr::filter(working_data, gender == subset_gender)
  }

  if (!nrow(working_data)) {
    return(list(e_y = numeric(), p_zero = numeric(), p_cont = numeric(), p_one = numeric()))
  }

  modified_data <- working_data
  modified_data[[covariate]] <- modified_data[[covariate]] + delta

  baseline <- compute_modified_components(draws_df, working_data)
  shifted <- compute_modified_components(draws_df, modified_data)

  list(
    e_y = shifted$e_y - baseline$e_y,
    p_zero = shifted$p_zero - baseline$p_zero,
    p_cont = shifted$p_cont - baseline$p_cont,
    p_one = shifted$p_one - baseline$p_one
  )
}

compute_original_effect_draws <- function(fit, data, covariate, delta = 1, ndraws = NULL, seed = 20260311L) {
  shifted_data <- data
  shifted_data[[covariate]] <- shifted_data[[covariate]] + delta

  epred_base <- brms::posterior_epred(fit, newdata = data, ndraws = ndraws, seed = seed)
  epred_shift <- brms::posterior_epred(fit, newdata = shifted_data, ndraws = ndraws, seed = seed + 1L)

  if (length(dim(epred_base)) == 3L) {
    epred_base <- epred_base[, , 1]
  }
  if (length(dim(epred_shift)) == 3L) {
    epred_shift <- epred_shift[, , 1]
  }

  rowMeans(epred_shift - epred_base)
}

summarise_effect_vector <- function(effect_draws, model, covariate, component = "E(y)", gender = NA_character_) {
  tibble::tibble(
    model = model,
    covariate = covariate,
    gender = gender,
    component = component,
    posterior_mean = mean(effect_draws),
    posterior_sd = stats::sd(effect_draws),
    q05 = stats::quantile(effect_draws, 0.05),
    q50 = stats::quantile(effect_draws, 0.50),
    q95 = stats::quantile(effect_draws, 0.95)
  )
}

compute_modified_marginal_effects_table <- function(draws_df, data) {
  covariates <- c("faith_identity_z", "transcendence_z", "meaning_index_z")
  cov_labels <- c(
    faith_identity_z = "Faith identity",
    transcendence_z = "Transcendence",
    meaning_index_z = "Meaning index"
  )
  component_labels <- c(e_y = "E(y)", p_zero = "P(y = 0)", p_cont = "P(0 < y < 1)", p_one = "P(y = 1)")

  purrr::map_dfr(c("Female", "Male"), function(g_label) {
    purrr::map_dfr(covariates, function(covariate) {
      effects <- compute_modified_effect_draws(draws_df, data, covariate, subset_gender = g_label)
      purrr::map_dfr(names(effects), function(component_name) {
        summarise_effect_vector(
          effect_draws = effects[[component_name]],
          model = "Modified ordered beta",
          covariate = cov_labels[[covariate]],
          component = component_labels[[component_name]],
          gender = g_label
        )
      })
    })
  })
}

compute_model_comparison_effects <- function(original_fit, modified_draws_df, data, ndraws_original) {
  covariates <- c("faith_identity_z", "transcendence_z", "meaning_index_z")
  cov_labels <- c(
    faith_identity_z = "Faith identity",
    transcendence_z = "Transcendence",
    meaning_index_z = "Meaning index"
  )

  list(
    original = purrr::set_names(
      purrr::map(covariates, ~compute_original_effect_draws(original_fit, data, .x, ndraws = ndraws_original)),
      cov_labels[covariates]
    ),
    modified = purrr::set_names(
      purrr::map(covariates, ~compute_modified_effect_draws(modified_draws_df, data, .x)$e_y),
      cov_labels[covariates]
    )
  )
}

compute_m_s_error_tables <- function(effect_draws, best_model_name) {
  covariates <- names(effect_draws[[best_model_name]])
  model_label_map <- c(
    original = "Original ordered beta",
    modified = "Modified ordered beta"
  )

  m_error_table <- purrr::map_dfr(covariates, function(covariate) {
    ref_median <- stats::median(effect_draws[[best_model_name]][[covariate]])
    purrr::map_dfr(names(effect_draws), function(model_name) {
      draws <- effect_draws[[model_name]][[covariate]]
      tibble::tibble(
        covariate = covariate,
        model = model_label_map[[model_name]],
        m_error = abs(mean(draws)) / max(abs(ref_median), 1e-6)
      )
    })
  })

  s_error_table <- purrr::map_dfr(covariates, function(covariate) {
    ref_median <- stats::median(effect_draws[[best_model_name]][[covariate]])
    ref_sign <- sign(ref_median)
    purrr::map_dfr(names(effect_draws), function(model_name) {
      draws <- effect_draws[[model_name]][[covariate]]
      tibble::tibble(
        covariate = covariate,
        model = model_label_map[[model_name]],
        s_error = mean(sign(draws) != ref_sign)
      )
    })
  })

  list(m_error = m_error_table, s_error = s_error_table)
}

simulate_modified_posterior_predict <- function(draws_df, data, use_new_center = FALSE, seed = 20260311L) {
  n_draws <- nrow(draws_df)
  n_obs <- nrow(data)
  if (n_draws == 0L || n_obs == 0L) {
    return(matrix(numeric(), nrow = 0, ncol = 0))
  }

  set.seed(seed)
  yrep <- matrix(NA_real_, nrow = n_draws, ncol = n_obs)
  has_variable_phi <- all(c("phi_intercept", "phi_male", "phi_faith_identity", "phi_transcendence", "phi_meaning_index") %in% names(draws_df))

  for (s in seq_len(n_draws)) {
    if (use_new_center) {
      center_effect <- stats::rnorm(n_obs, mean = 0, sd = draws_df$sigma_center[s])
    } else {
      center_effect <- vapply(data$center_index, function(j) draws_df[[sprintf("center_re[%d]", j)]][s], numeric(1))
    }

    eta <- draws_df$beta_male[s] * data$male +
      draws_df$beta_faith_identity[s] * data$faith_identity_z +
      draws_df$beta_transcendence[s] * data$transcendence_z +
      draws_df$beta_meaning_index[s] * data$meaning_index_z +
      center_effect

    mu <- plogis(eta)
    k1 <- draws_df$k1_base[s] + draws_df$k1_gender_shift[s] * data$male
    k2 <- draws_df$k2_base[s] + draws_df$k2_gender_shift[s] * data$male
    p_zero <- 1 - plogis(eta - k1)
    p_one <- plogis(eta - k2)
    p_cont <- pmax(1 - p_zero - p_one, 0)

    if (has_variable_phi) {
      phi_vec <- exp(
        draws_df$phi_intercept[s] +
          draws_df$phi_male[s] * data$male +
          draws_df$phi_faith_identity[s] * data$faith_identity_z +
          draws_df$phi_transcendence[s] * data$transcendence_z +
          draws_df$phi_meaning_index[s] * data$meaning_index_z
      )
    } else {
      phi_vec <- rep(draws_df$phi[s], n_obs)
    }

    u <- stats::runif(n_obs)
    draw_values <- numeric(n_obs)
    zero_idx <- u < p_zero
    one_idx <- (!zero_idx) & (u < (p_zero + p_one))
    beta_idx <- !(zero_idx | one_idx)
    draw_values[zero_idx] <- 0
    draw_values[one_idx] <- 1
    if (any(beta_idx)) {
      draw_values[beta_idx] <- stats::rbeta(
        sum(beta_idx),
        shape1 = pmax(mu[beta_idx] * phi_vec[beta_idx], 1e-6),
        shape2 = pmax((1 - mu[beta_idx]) * phi_vec[beta_idx], 1e-6)
      )
    }
    yrep[s, ] <- draw_values
  }

  yrep
}

compute_prediction_interval_coverage <- function(yrep, observed) {
  interval_low <- apply(yrep, 2, stats::quantile, probs = 0.05)
  interval_high <- apply(yrep, 2, stats::quantile, probs = 0.95)
  mean(observed >= interval_low & observed <= interval_high)
}

compute_modified_loo <- function(fit) {
  log_lik_draws <- fit$draws(variables = "log_lik", format = "draws_matrix")
  loo::loo(log_lik_draws)
}

summarise_loo_object <- function(loo_obj, model_label) {
  pareto_k_values <- loo::pareto_k_values(loo_obj)
  tibble::tibble(
    model = model_label,
    elpd_loo = as.numeric(loo_obj$estimates["elpd_loo", "Estimate"]),
    se_elpd = as.numeric(loo_obj$estimates["elpd_loo", "SE"]),
    looic = as.numeric(loo_obj$estimates["looic", "Estimate"]),
    pareto_k_gt_0_7_pct = 100 * mean(pareto_k_values > 0.7, na.rm = TRUE)
  )
}

build_model_comparison_summary <- function(loo_table, coverage_table, fit_quality_table, m_error_table, s_error_table) {
  avg_m <- m_error_table |>
    dplyr::group_by(model) |>
    dplyr::summarise(mean_abs_distance_from_1 = mean(abs(m_error - 1)), .groups = "drop")

  avg_s <- s_error_table |>
    dplyr::group_by(model) |>
    dplyr::summarise(mean_s_error = mean(s_error), .groups = "drop")

  loo_table |>
    dplyr::left_join(coverage_table, by = "model") |>
    dplyr::left_join(fit_quality_table, by = "model") |>
    dplyr::left_join(avg_m, by = "model") |>
    dplyr::left_join(avg_s, by = "model") |>
    dplyr::arrange(dplyr::desc(elpd_loo))
}

make_cutpoint_interpretation_table <- function(modified_param_table) {
  modified_param_table |>
    dplyr::filter(parameter %in% c("k1_base", "k2_base", "k1_male", "k2_male")) |>
    dplyr::select(description, posterior_mean, q05, q95)
}

plot_parameter_intervals <- function(parameter_table, title_text) {
  plot_data <- parameter_table |>
    dplyr::filter(!parameter %in% c("k1_male", "k2_male")) |>
    dplyr::mutate(description = factor(description, levels = rev(unique(description))))

  ggplot2::ggplot(plot_data, ggplot2::aes(x = posterior_mean, y = description)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = q05, xmax = q95), width = 0.2, color = "#355070", orientation = "y") +
    ggplot2::geom_point(color = "#B23A48", size = 2.5) +
    ggplot2::labs(
      title = title_text,
      x = "Posterior mean and 90% credible interval",
      y = NULL
    ) +
    theme_thesis()
}

plot_loo_comparison <- function(loo_table) {
  plot_data <- loo_table |>
    dplyr::mutate(model = factor(model, levels = model[order(elpd_loo)]))

  ggplot2::ggplot(plot_data, ggplot2::aes(x = elpd_loo, y = model)) +
    ggplot2::geom_point(color = "#355070", size = 3) +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = elpd_loo - se_elpd, xmax = elpd_loo + se_elpd),
      width = 0.15,
      color = "#355070",
      orientation = "y"
    ) +
    ggplot2::labs(
      title = "PSIS-LOO Cross-Validation Comparison",
      x = "ELPD (higher is better)",
      y = NULL
    ) +
    theme_thesis()
}

plot_modified_marginal_effects <- function(marginal_effects_table) {
  plot_data <- marginal_effects_table |>
    dplyr::filter(component == "E(y)") |>
    dplyr::mutate(
      covariate = factor(covariate, levels = rev(unique(covariate)))
    )

  ggplot2::ggplot(plot_data, ggplot2::aes(x = posterior_mean, y = covariate, color = gender)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = q05, xmax = q95), width = 0.15, position = ggplot2::position_dodge(width = 0.4), orientation = "y") +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.4), size = 2.5) +
    ggplot2::scale_color_manual(values = c("Female" = "#C45A73", "Male" = "#2F5D8A")) +
    ggplot2::labs(
      title = "Marginal Effects Decomposition for the Modified Ordered Beta Model",
      x = "Average marginal effect on E(y) for a +1 SD change",
      y = NULL,
      color = "Gender"
    ) +
    theme_thesis()
}

plot_posterior_predictive_profiles <- function(profile_predictions) {
  ggplot2::ggplot(profile_predictions, ggplot2::aes(x = who5_100, fill = profile)) +
    ggplot2::geom_histogram(binwidth = 4, color = "white", alpha = 0.85, boundary = 0) +
    ggplot2::facet_wrap(~profile, ncol = 2) +
    ggplot2::scale_fill_manual(values = c(
      "Female, Low spirituality" = "#C45A73",
      "Female, High spirituality" = "#E09F3E",
      "Male, Low spirituality" = "#2F5D8A",
      "Male, High spirituality" = "#2A9D8F"
    )) +
    ggplot2::labs(
      title = "Posterior Predictive Distribution for Key Profiles",
      x = "Predicted WHO-5 Well-Being Index (0-100)",
      y = "Frequency",
      fill = "Profile"
    ) +
    theme_thesis()
}

plot_variable_dispersion <- function(variable_phi_table) {
  plot_data <- variable_phi_table |>
    dplyr::filter(parameter != "mean_phi") |>
    dplyr::mutate(description = factor(description, levels = rev(description)))

  ggplot2::ggplot(plot_data, ggplot2::aes(x = posterior_mean, y = description)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = q05, xmax = q95), width = 0.2, color = "#355070", orientation = "y") +
    ggplot2::geom_point(color = "#B23A48", size = 2.5) +
    ggplot2::labs(
      title = "Variable Dispersion Assessment",
      x = "Log-phi coefficient (posterior mean and 90% CI)",
      y = NULL
    ) +
    theme_thesis()
}

write_diagnostic_note <- function(lines, diagnostics_dir) {
  writeLines(lines, con = file.path(diagnostics_dir, "run_notes.txt"))
}

main <- function() {
  skip_install <- env_flag("EMPIRICAL_SKIP_INSTALL", FALSE)
  load_required_packages(skip_install = skip_install)
  ensure_cmdstan(skip_install = skip_install)

  empirical_root <- env_string(
    "EMPIRICAL_ROOT",
    "/Users/JNyando/Library/CloudStorage/OneDrive-CompassionInternational/Thesis Work/Empirical Analysis"
  )
  data_path <- env_string(
    "EMPIRICAL_DATA_PATH",
    file.path(empirical_root, "Clean Data", "Compassion_International_Data_Cleaned.csv")
  )
  output_root <- env_string(
    "EMPIRICAL_OUTPUT_DIR",
    file.path(empirical_root, "WHO5 Clustered Ordered Beta Outputs")
  )

  quick_test <- env_flag("EMPIRICAL_QUICK_TEST", FALSE)
  chains <- if (quick_test) 2L else env_int("EMPIRICAL_CHAINS", 4L)
  iter_warmup <- if (quick_test) 250L else env_int("EMPIRICAL_ITER_WARMUP", 1000L)
  iter_sampling <- if (quick_test) 250L else env_int("EMPIRICAL_ITER_SAMPLING", 1000L)
  parallel_chains <- min(chains, max(1L, parallel::detectCores()))
  draw_subset <- if (quick_test) 250L else env_int("EMPIRICAL_DRAW_SUBSET", 1000L)

  config <- list(
    seed = env_int("EMPIRICAL_SEED", 20260311L),
    chains = chains,
    iter_warmup = iter_warmup,
    iter_sampling = iter_sampling,
    adapt_delta = env_num("EMPIRICAL_ADAPT_DELTA", 0.95),
    max_treedepth = env_int("EMPIRICAL_MAX_TREEDEPTH", 12L),
    parallel_chains = parallel_chains,
    draw_subset = draw_subset
  )

  set.seed(config$seed)
  dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
  output_root <- normalizePath(output_root, winslash = "/", mustWork = FALSE)
  paths <- create_output_dirs(output_root)

  message("empirical dataset.")
  analysis_data <- prepare_analysis_data(data_path)
  readr::write_csv(analysis_data, file.path(paths$data, "who5_clustered_modeling_dataset.csv"))

  message("Descriptive statistics and exploratory figures.")
  who5_summary_table <- make_who5_summary_table(analysis_data)
  covariate_summary_table <- make_covariate_summary_table(analysis_data)
  boundary_table <- make_boundary_table(analysis_data)

  save_table_bundle(
    who5_summary_table,
    title = "WHO-5 Summary Statistics",
    base_name = "T01_WHO5_Summary_Statistics",
    tables_dir = paths$tables
  )
  save_table_bundle(
    covariate_summary_table,
    title = "Covariate Summary Statistics by Gender",
    base_name = "T02_Covariate_Summary_By_Gender",
    tables_dir = paths$tables
  )
  save_table_bundle(
    boundary_table,
    title = "Boundary Observations by Gender",
    base_name = "T03_Boundary_Observations_By_Gender",
    tables_dir = paths$tables
  )

  save_plot_bundle(
    plot_who5_distribution(analysis_data),
    file.path(paths$figures, "F01_Distribution_of_WHO5_Well_Being_Index")
  )
  save_plot_bundle(
    plot_boundary_by_gender(boundary_table),
    file.path(paths$figures, "F02_Boundary_Observations_by_Gender")
  )
  save_plot_bundle(
    plot_gender_density(analysis_data),
    file.path(paths$figures, "F03_Gender_Stratified_Density_Comparison")
  )

  message("Modified ordered beta Stan models.")
  modified_stan_file <- file.path(paths$model_objects, "modified_clustered_ordered_beta.stan")
  modified_vphi_stan_file <- file.path(paths$model_objects, "modified_clustered_ordered_beta_variable_phi.stan")
  modified_model_paths <- write_and_compile_modified_model(modified_stan_file, variable_phi = FALSE)
  modified_vphi_model_paths <- write_and_compile_modified_model(modified_vphi_stan_file, variable_phi = TRUE)

  timings <- list()

  message("Original ordered beta regression.")
  t0 <- Sys.time()
  original_fit <- fit_original_ordbeta(analysis_data, config)
  timings$original_seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  saveRDS(original_fit, file.path(paths$model_objects, "original_clustered_ordbeta_fit.rds"))
  original_parameter_table <- summarise_original_parameters(original_fit)
  save_table_bundle(
    original_parameter_table,
    title = "Original Ordered Beta Regression Parameter Estimates",
    base_name = "T04_Original_Ordered_Beta_Parameter_Estimates",
    tables_dir = paths$tables
  )
  save_plot_bundle(
    plot_parameter_intervals(original_parameter_table, "Original Ordered Beta Regression"),
    file.path(paths$figures, "F04_Original_Ordered_Beta_Parameters"),
    width = 8,
    height = 6
  )

  message("Modified ordered beta regression.")
  t0 <- Sys.time()
  modified_fit <- fit_modified_model(analysis_data, modified_model_paths, config, seed_offset = 2000L)
  timings$modified_seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  saveRDS(modified_fit, file.path(paths$model_objects, "modified_clustered_ordbeta_fit.rds"))
  modified_parameter_table <- summarise_modified_parameters(modified_fit)
  save_table_bundle(
    modified_parameter_table,
    title = "Modified Ordered Beta Regression Parameter Estimates",
    base_name = "T05_Modified_Ordered_Beta_Parameter_Estimates",
    tables_dir = paths$tables
  )
  save_table_bundle(
    make_cutpoint_interpretation_table(modified_parameter_table),
    title = "Modified Model Cutpoint Interpretation",
    base_name = "T06_Modified_Cutpoint_Interpretation",
    tables_dir = paths$tables
  )
  save_plot_bundle(
    plot_parameter_intervals(modified_parameter_table, "Modified Ordered Beta Regression"),
    file.path(paths$figures, "F05_Modified_Ordered_Beta_Parameters"),
    width = 8,
    height = 6
  )

  message("PSIS-LOO model comparison and predictive coverage.")
  original_loo <- loo::loo(original_fit)
  modified_loo <- compute_modified_loo(modified_fit)

  loo_table <- dplyr::bind_rows(
    summarise_loo_object(original_loo, "Original ordered beta"),
    summarise_loo_object(modified_loo, "Modified ordered beta")
  ) |>
    dplyr::arrange(dplyr::desc(elpd_loo)) |>
    dplyr::mutate(
      delta_elpd = elpd_loo - max(elpd_loo),
      se_delta = se_elpd
    )

  modified_draws_df <- extract_modified_draws_df(modified_fit, max_draws = config$draw_subset, seed = config$seed)
  yrep_original <- brms::posterior_predict(original_fit, ndraws = config$draw_subset, seed = config$seed)
  yrep_modified <- simulate_modified_posterior_predict(modified_draws_df, analysis_data, seed = config$seed)

  coverage_table <- tibble::tibble(
    model = c("Original ordered beta", "Modified ordered beta"),
    coverage_rate = c(
      compute_prediction_interval_coverage(yrep_original, analysis_data$who5),
      compute_prediction_interval_coverage(yrep_modified, analysis_data$who5)
    )
  )

  message("M-errors and S-errors from average marginal effects.")
  best_model_name <- if (loo_table$model[1] == "Modified ordered beta") "modified" else "original"
  comparison_effects <- compute_model_comparison_effects(
    original_fit = original_fit,
    modified_draws_df = modified_draws_df,
    data = analysis_data,
    ndraws_original = config$draw_subset
  )
  error_tables <- compute_m_s_error_tables(comparison_effects, best_model_name = best_model_name)

  fit_quality_table <- dplyr::bind_rows(
    extract_fit_quality(original_fit, "Original ordered beta"),
    extract_fit_quality(modified_fit, "Modified ordered beta")
  )

  comparison_summary_table <- build_model_comparison_summary(
    loo_table = loo_table,
    coverage_table = coverage_table,
    fit_quality_table = fit_quality_table,
    m_error_table = error_tables$m_error,
    s_error_table = error_tables$s_error
  )

  save_table_bundle(
    loo_table,
    title = "PSIS-LOO Model Comparison",
    base_name = "T07_PSIS_LOO_Model_Comparison",
    tables_dir = paths$tables
  )
  save_table_bundle(
    error_tables$m_error,
    title = "M-Errors Comparison",
    base_name = "T08_M_Error_Comparison",
    tables_dir = paths$tables
  )
  save_table_bundle(
    error_tables$s_error,
    title = "S-Errors Comparison",
    base_name = "T09_S_Error_Comparison",
    tables_dir = paths$tables
  )
  save_table_bundle(
    coverage_table,
    title = "Predictive Coverage Rates",
    base_name = "T10_Predictive_Coverage",
    tables_dir = paths$tables
  )
  save_table_bundle(
    comparison_summary_table,
    title = "Model Comparison Summary",
    base_name = "T11_Model_Comparison_Summary",
    tables_dir = paths$tables
  )
  save_plot_bundle(
    plot_loo_comparison(loo_table),
    file.path(paths$figures, "F06_PSIS_LOO_Comparison"),
    width = 8,
    height = 5
  )

  message("Stage 8: Marginal effects decomposition for the modified model.")
  modified_marginal_effects_table <- compute_modified_marginal_effects_table(modified_draws_df, analysis_data)
  save_table_bundle(
    modified_marginal_effects_table,
    title = "Modified Ordered Beta Marginal Effects Decomposition",
    base_name = "T12_Modified_Marginal_Effects_Decomposition",
    tables_dir = paths$tables
  )
  save_plot_bundle(
    plot_modified_marginal_effects(modified_marginal_effects_table),
    file.path(paths$figures, "F07_Modified_Marginal_Effects"),
    width = 9,
    height = 6
  )

  message("Posterior predictive distributions for key profiles.")
  profile_data <- tibble::tibble(
    respondent_id = c("F_low", "F_high", "M_low", "M_high"),
    gender = factor(c("Female", "Female", "Male", "Male"), levels = c("Female", "Male")),
    male = c(0L, 0L, 1L, 1L),
    center_id = factor(rep(levels(analysis_data$center_id)[1], 4), levels = levels(analysis_data$center_id)),
    center_index = rep(1L, 4),
    faith_identity = NA_real_,
    transcendence = NA_real_,
    meaning_index = NA_real_,
    faith_identity_z = c(-1, 1, -1, 1),
    transcendence_z = c(-1, 1, -1, 1),
    meaning_index_z = c(0, 0, 0, 0),
    who5 = NA_real_,
    who5_100 = NA_real_,
    boundary_group = factor("Interior", levels = levels(analysis_data$boundary_group))
  ) |>
    dplyr::mutate(
      profile = c(
        "Female, Low spirituality",
        "Female, High spirituality",
        "Male, Low spirituality",
        "Male, High spirituality"
      )
    )

  profile_yrep <- simulate_modified_posterior_predict(modified_draws_df, profile_data, use_new_center = TRUE, seed = config$seed + 50L)
  profile_predictions <- purrr::map_dfr(seq_len(nrow(profile_data)), function(i) {
    tibble::tibble(
      profile = profile_data$profile[i],
      who5_100 = 100 * profile_yrep[, i]
    )
  })
  readr::write_csv(profile_predictions, file.path(paths$data, "posterior_predictive_profiles.csv"))
  save_plot_bundle(
    plot_posterior_predictive_profiles(profile_predictions),
    file.path(paths$figures, "F08_Posterior_Predictive_Distribution"),
    width = 9,
    height = 6
  )

  message("Variable dispersion assessment.")
  t0 <- Sys.time()
  variable_phi_fit <- fit_modified_model(analysis_data, modified_vphi_model_paths, config, seed_offset = 3000L)
  timings$variable_phi_seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  saveRDS(variable_phi_fit, file.path(paths$model_objects, "modified_clustered_ordbeta_variable_phi_fit.rds"))
  variable_phi_table <- summarise_variable_phi_parameters(variable_phi_fit)
  variable_phi_loo <- compute_modified_loo(variable_phi_fit)
  dispersion_assessment_table <- variable_phi_table |>
    dplyr::mutate(model = "Modified ordered beta with variable phi")
  dispersion_fit_table <- tibble::tibble(
    model = c("Modified ordered beta", "Modified ordered beta with variable phi"),
    elpd_loo = c(
      loo_table$elpd_loo[loo_table$model == "Modified ordered beta"],
      as.numeric(variable_phi_loo$estimates["elpd_loo", "Estimate"])
    ),
    se_elpd = c(
      loo_table$se_elpd[loo_table$model == "Modified ordered beta"],
      as.numeric(variable_phi_loo$estimates["elpd_loo", "SE"])
    ),
    mean_phi = c(
      modified_parameter_table$posterior_mean[modified_parameter_table$parameter == "mean_phi"] %||% modified_parameter_table$posterior_mean[modified_parameter_table$parameter == "phi"],
      variable_phi_table$posterior_mean[variable_phi_table$parameter == "mean_phi"]
    )
  )

  save_table_bundle(
    dispersion_assessment_table,
    title = "Variable Dispersion Assessment",
    base_name = "T13_Variable_Dispersion_Assessment",
    tables_dir = paths$tables
  )
  save_table_bundle(
    dispersion_fit_table,
    title = "Dispersion Model Fit Comparison",
    base_name = "T14_Dispersion_Model_Fit_Comparison",
    tables_dir = paths$tables
  )
  save_plot_bundle(
    plot_variable_dispersion(variable_phi_table),
    file.path(paths$figures, "F09_Variable_Dispersion_Assessment"),
    width = 8,
    height = 5.5
  )

  readr::write_csv(loo_table, file.path(paths$data, "loo_table_raw.csv"))
  readr::write_csv(coverage_table, file.path(paths$data, "coverage_table_raw.csv"))
  readr::write_csv(error_tables$m_error, file.path(paths$data, "m_error_table_raw.csv"))
  readr::write_csv(error_tables$s_error, file.path(paths$data, "s_error_table_raw.csv"))

  note_lines <- c(
    sprintf("Run timestamp: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    sprintf("Data path: %s", data_path),
    sprintf("Output root: %s", output_root),
    sprintf("N observations: %d", nrow(analysis_data)),
    sprintf("N centers: %d", dplyr::n_distinct(analysis_data$center_id)),
    sprintf("Quick test mode: %s", quick_test),
    sprintf("Original model runtime (seconds): %.2f", timings$original_seconds),
    sprintf("Modified model runtime (seconds): %.2f", timings$modified_seconds),
    sprintf("Variable-phi model runtime (seconds): %.2f", timings$variable_phi_seconds),
    sprintf("Best LOO model: %s", loo_table$model[1]),
    sprintf("Reference model for M-errors and S-errors: %s", stringr::str_to_title(best_model_name))
  )
  write_diagnostic_note(note_lines, paths$diagnostics)
  writeLines(utils::capture.output(sessionInfo()), con = file.path(paths$diagnostics, "session_info.txt"))

  message("empirical analysis complete.")
}


assign("run_clustered_empirical_analysis", main, envir = .GlobalEnv)
})

if (!RUN_SIMULATION && !RUN_EMPIRICAL) {
  message("Set RUN_SIMULATION=true and/or RUN_EMPIRICAL=true before running this file.")
}

if (RUN_SIMULATION) {
  message("simulation study...")
  run_clustered_simulation_study()
}

if (RUN_EMPIRICAL) {
  message("empirical analysis...")
  run_clustered_empirical_analysis()
}
