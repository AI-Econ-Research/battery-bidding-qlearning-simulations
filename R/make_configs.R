# Generate planned config files for fixed-lambda tests and info_lambda-learning.
# The generated config files are plain R scripts. Each one creates a `config`
# object by modifying default_config(project_root), so a formal run is fully
# reproducible from its config file.
# Usage from project root:
#   Rscript R/make_configs.R
# Or from RStudio:
#   source("R/make_configs.R")

options(scipen = 999)

find_project_root <- function() {
  wd <- normalizePath(getwd(), mustWork = TRUE)
  candidates <- unique(c(
    wd,
    dirname(wd),
    file.path(wd, ".."),
    file.path(wd, "..", "..")
  ))
  candidates <- normalizePath(candidates, mustWork = FALSE)
  for (cand in candidates) {
    if (file.exists(file.path(cand, "R", "fast_qlearning_core_revised.R")) &&
        dir.exists(file.path(cand, "input"))) {
      return(normalizePath(cand, mustWork = TRUE))
    }
  }
  if (basename(wd) == "R") return(dirname(wd))
  stop("Cannot locate project root. Please set working directory to the project root or the R folder.")
}

root <- find_project_root()
cat("Project root:", root, "\n")
source(file.path(root, "R", "fast_qlearning_core_revised.R"))

config_dir <- file.path(root, "configs", "generated")
dir.create(config_dir, recursive = TRUE, showWarnings = FALSE)

lambda_grid <- c(0, 3000, 6000, 9000, 12000, 15000)
init_states <- c("empty", "half", "full", "asym")
info_modes <- c(level = "current_level_heuristic", action = "prev_action_heuristic")

write_config <- function(path, run_id, info_mode, init_state, info_lambda = 0,
                         lambda_learning = FALSE, counterfactual_mode = "none",
                         iterations = 5000000L, seed = 1L) {
  # In fixed-lambda runs, lambda is a scalar parameter. In lambda-learning runs,
  # the lambda grid is part of the Q state/action choice at hour 1.
  lambda_line <- if (lambda_learning) {
    "lambda_learning = TRUE,\n  lambda_set = c(0, 3000, 6000, 9000, 12000, 15000),"
  } else {
    sprintf("lambda_learning = FALSE,\n  info_lambda = %s,", info_lambda)
  }
  txt <- sprintf('config <- modifyList(default_config(project_root), list(
  run_id = "%s",
  delta = 1,
  iterations = %dL,
  summary_every = 1000L,
  check_every = 1000L,
  save_every = 10000L,
  plot_every = 50000L,
  milestone_iterations = c(1500000L, 3000000L, 5000000L),
  early_stop = FALSE,
  min_iterations_before_stop = 1500000L,
  convergence_tol = 0.0001,
  convergence_patience = 50000L,
  seed = %dL,
  init_state = "%s",
  info_mode = "%s",
  %s
  counterfactual_mode = "%s",
  plot_profit_ylim = NULL
))', run_id, iterations, seed, init_state, info_mode, lambda_line, counterfactual_mode)
  writeLines(txt, path, useBytes = TRUE)
}

# Fixed-lambda range tests, no counterfactual.
# 2 information structures x 4 initial states x 6 lambda values = 48 configs.
for (info_name in names(info_modes)) {
  for (init_state in init_states) {
    for (lam in lambda_grid) {
      run_id <- sprintf("FIX_%s_%s_lam%d_nocf_seed001", info_name, init_state, lam)
      write_config(file.path(config_dir, paste0(run_id, ".R")), run_id, info_modes[[info_name]], init_state, lam, FALSE, "none")
    }
  }
}

# Main info_lambda-learning tests, no counterfactual and counterfactual.
# 2 information structures x 4 initial states x 2 counterfactual settings = 16 configs.
for (info_name in names(info_modes)) {
  for (init_state in init_states) {
    run_id <- sprintf("LL_%s_%s_lam0-15000_nocf_seed001", info_name, init_state)
    write_config(file.path(config_dir, paste0(run_id, ".R")), run_id, info_modes[[info_name]], init_state, 0, TRUE, "none")
    run_id_cf <- sprintf("LL_%s_%s_lam0-15000_cf_seed001", info_name, init_state)
    write_config(file.path(config_dir, paste0(run_id_cf, ".R")), run_id_cf, info_modes[[info_name]], init_state, 0, TRUE, "monotone_signaware")
  }
}

message(sprintf("Generated configs in %s", config_dir))
