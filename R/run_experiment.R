# Usage:
#   Rscript R/run_experiment.R configs/generated/BASE_empty_lam0_nocf_seed001.R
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
completed_marker <- file.path(
  config$output_root %||% file.path(project_root, "outputs"),
  config$run_id,
  "COMPLETED.ok"
)
if (file.exists(completed_marker)) {
  marker_lines <- readLines(completed_marker, warn = FALSE)
  marker_value <- function(key) {
    prefix <- paste0(key, "=")
    hit <- marker_lines[startsWith(marker_lines, prefix)]
    if (length(hit) == 0L) return(NA_character_)
    substring(hit[[1L]], nchar(prefix) + 1L)
  }
  marker_version <- suppressWarnings(as.integer(marker_value("transition_semantics_version")))
  marker_iterations <- suppressWarnings(as.integer(marker_value("iterations_completed")))
  marker_signature <- marker_value("model_signature_md5")
  expected_signature <- model_signature_md5(config)
  marker_valid <- identical(marker_version, as.integer(TRANSITION_SEMANTICS_VERSION)) &&
    is.finite(marker_iterations) &&
    marker_iterations >= as.integer(config$iterations) &&
    identical(marker_signature, expected_signature)
  if (isTRUE(marker_valid)) {
    message(sprintf("SKIP_COMPLETED %s", config$run_id))
    quit(save = "no", status = 0L)
  }
  message(sprintf(
    "IGNORE_INCOMPATIBLE_COMPLETED %s: marker does not match current model/input/config.",
    config$run_id
  ))
  unlink(completed_marker)
}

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
