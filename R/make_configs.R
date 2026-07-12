# Generate the 66 fixed-lambda formal experiments.
# Design:
#   2 learning rules (no CF / monotone sign-aware CF)
# x 3 initial inventories (empty / half / full)
# x [1 common lambda=0 baseline + 2 information modes x 5 positive lambdas]
# = 66 non-duplicated configurations.

options(scipen = 999)

find_project_root <- function() {
  wd <- normalizePath(getwd(), mustWork = TRUE)
  candidates <- unique(c(wd, dirname(wd), file.path(wd, ".."), file.path(wd, "..", "..")))
  candidates <- normalizePath(candidates, mustWork = FALSE)
  for (cand in candidates) {
    if (file.exists(file.path(cand, "R", "fast_qlearning_core_revised.R")) &&
        dir.exists(file.path(cand, "input"))) {
      return(normalizePath(cand, mustWork = TRUE))
    }
  }
  if (basename(wd) == "R") return(dirname(wd))
  stop("Cannot locate project root.")
}

root <- find_project_root()
source(file.path(root, "R", "fast_qlearning_core_revised.R"))
config_dir <- file.path(root, "configs", "generated")
dir.create(config_dir, recursive = TRUE, showWarnings = FALSE)
unlink(list.files(config_dir, pattern = "[.]R$", full.names = TRUE))

positive_lambdas <- c(3000, 6000, 9000, 12000, 15000)
init_states <- c("empty", "half", "full")
info_modes <- c(action = "prev_action_heuristic", level = "current_level_heuristic")
cf_modes <- c(nocf = "none", cf = "monotone_signaware")

write_config <- function(path, run_id, info_mode, init_state, info_lambda,
                         counterfactual_mode, iterations = 1500000L, seed = 1L) {
  txt <- sprintf('config <- modifyList(default_config(project_root), list(
  run_id = "%s",
  delta = 1,
  iterations = %dL,
  summary_every = 10000L,
  check_every = 10000L,
  save_every = 10000L,
  plot_every = 10000L,
  milestone_iterations = integer(0),
  early_stop = FALSE,
  seed = %dL,
  init_state = "%s",
  info_mode = "%s",
  lambda_learning = FALSE,
  info_lambda = %s,
  counterfactual_mode = "%s",
  resume = TRUE,
  checkpoint_compress = FALSE,
  plot_profit_ylim = NULL
))', run_id, iterations, seed, init_state, info_mode, info_lambda, counterfactual_mode)
  writeLines(txt, path, useBytes = TRUE)
}

for (init_state in init_states) {
  for (cf_name in names(cf_modes)) {
    run_id <- sprintf("BASE_%s_lam0_%s_seed001", init_state, cf_name)
    write_config(
      file.path(config_dir, paste0(run_id, ".R")), run_id, "none", init_state,
      0, cf_modes[[cf_name]]
    )
    for (info_name in names(info_modes)) {
      for (lam in positive_lambdas) {
        run_id <- sprintf("FIX_%s_%s_lam%d_%s_seed001", info_name, init_state, lam, cf_name)
        write_config(
          file.path(config_dir, paste0(run_id, ".R")), run_id,
          info_modes[[info_name]], init_state, lam, cf_modes[[cf_name]]
        )
      }
    }
  }
}

files <- list.files(config_dir, pattern = "[.]R$", full.names = TRUE)
if (length(files) != 66L) stop(sprintf("Expected 66 configs, generated %d.", length(files)))
# Regenerate the five cloud task lists and the complete list.
group_dir <- file.path(root, "configs", "groups")
dir.create(group_dir, recursive = TRUE, showWarnings = FALSE)
relative_files <- file.path("configs", "generated", basename(files))
relative_files <- sort(relative_files)
writeLines(relative_files, file.path(group_dir, "all_66.txt"))

select_group <- function(pattern, exclude = NULL) {
  x <- relative_files[grepl(pattern, relative_files)]
  if (!is.null(exclude)) x <- x[!grepl(exclude, x)]
  sort(x)
}
writeLines(
  select_group("empty_.*_nocf_"),
  file.path(group_dir, "cloud_task_01_empty_nocf.txt")
)
writeLines(
  select_group("empty_.*_cf_", exclude = "_nocf_"),
  file.path(group_dir, "cloud_task_02_empty_cf.txt")
)
writeLines(
  sort(c(
    select_group("half_.*_nocf_"),
    select_group("full_.*_nocf_")
  )),
  file.path(group_dir, "cloud_task_03_half_full_nocf.txt")
)
writeLines(
  select_group("half_.*_cf_", exclude = "_nocf_"),
  file.path(group_dir, "cloud_task_04_half_cf.txt")
)
writeLines(
  select_group("full_.*_cf_", exclude = "_nocf_"),
  file.path(group_dir, "cloud_task_05_full_cf.txt")
)

message(sprintf("Generated 66 configs and five cloud task lists in %s", root))
