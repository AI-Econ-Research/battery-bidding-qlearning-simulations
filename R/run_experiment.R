# Usage:
#   Rscript R/run_experiment.R configs/generated/FIX_level_empty_lam0_nocf_seed001.R
# The config file must define an object named config.
#
# This is the command-line entry point for one formal run. It deliberately keeps
# all experiment details in the config file so cloud jobs can run many configs
# with the same script.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L) stop("Please provide a config file path.")
config_file <- normalizePath(args[[1L]], mustWork = TRUE)
cfg_dir <- dirname(config_file)
possible_roots <- c(cfg_dir, file.path(cfg_dir, ".."), file.path(cfg_dir, "..", ".."))
project_root <- NULL
for (pr in possible_roots) {
  # Locate project root from the config path. This lets the script work whether
  # it is launched from the project root, R folder, or configs folder.
  prn <- normalizePath(pr, mustWork = FALSE)
  if (file.exists(file.path(prn, "R", "fast_qlearning_core_revised.R"))) {
    project_root <- prn
    break
  }
}
if (is.null(project_root)) stop("Cannot locate project root from config path.")

source(file.path(project_root, "R", "fast_qlearning_core_revised.R"))
source(config_file)
if (!exists("config")) stop("Config file must define object `config`.")
config$config_file <- config_file

tryCatch({
  run_learning_fast(config)
}, error = function(e) {
  # Make failed cloud jobs diagnosable: write the error into the same log folder
  # that successful jobs use, then rethrow the error for the scheduler.
  run_id <- if (!is.null(config$run_id)) config$run_id else "unknown_run"
  out_root <- config$output_root %||% file.path(project_root, "outputs")
  log_dir <- file.path(out_root, run_id, "logs")
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  cat(sprintf("ERROR_TIME=%s\nERROR_MESSAGE=%s\n", as.character(Sys.time()), conditionMessage(e)),
      file = file.path(log_dir, "run_log.txt"), append = TRUE)
  stop(e)
})
