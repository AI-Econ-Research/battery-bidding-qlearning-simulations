# Helper for running one formal config from RStudio Console.
# Change CONFIG_FILE to the config you want to run, then Source this file.

options(scipen = 999)

CONFIG_FILE <- "configs/generated/FIX_level_empty_lam0_nocf_seed001.R"

find_project_root <- function() {
  wd <- normalizePath(getwd(), mustWork = TRUE)
  candidates <- unique(c(wd, dirname(wd), file.path(wd, ".."), file.path(wd, "..", "..")))
  candidates <- normalizePath(candidates, mustWork = FALSE)
  for (cand in candidates) {
    if (file.exists(file.path(cand, "R", "fast_qlearning_core_revised.R")) &&
        dir.exists(file.path(cand, "input")) && dir.exists(file.path(cand, "configs"))) {
      return(normalizePath(cand, mustWork = TRUE))
    }
  }
  if (basename(wd) == "R") return(dirname(wd))
  stop("Cannot locate project root. Please set working directory to the project root or the R folder.")
}

project_root <- find_project_root()
cat("Project root:", project_root, "
")
config_file <- file.path(project_root, CONFIG_FILE)
if (!file.exists(config_file)) stop(sprintf("Config file not found: %s", config_file))

source(file.path(project_root, "R", "fast_qlearning_core_revised.R"))
source(config_file)
config$config_file <- config_file
run_learning_fast(config)
