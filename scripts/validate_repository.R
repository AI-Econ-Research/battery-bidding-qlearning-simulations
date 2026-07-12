root <- normalizePath(getwd(), mustWork = TRUE)
core_file <- file.path(root, "R", "fast_qlearning_core_revised.R")
if (!file.exists(core_file)) stop("Run this validation from the repository root.")

r_files <- list.files(
  c(
    file.path(root, "R"), file.path(root, "configs"),
    file.path(root, "tests"), file.path(root, "scripts")
  ),
  pattern = "[.]R$",
  recursive = TRUE,
  full.names = TRUE
)
invisible(lapply(r_files, parse))

source(core_file)
base <- default_config(root)
stopifnot(
  identical(as.numeric(base$delta), 1),
  identical(as.integer(base$iterations), 1500000L),
  identical(as.integer(base$summary_every), 10000L),
  identical(as.integer(base$check_every), 10000L),
  identical(as.integer(base$save_every), 10000L),
  identical(as.integer(base$plot_every), 10000L),
  !isTRUE(base$early_stop),
  isTRUE(base$resume),
  !isTRUE(base$lambda_learning),
  identical(as.integer(TRANSITION_SEMANTICS_VERSION), 10L)
)

formal_configs <- sort(list.files(
  file.path(root, "configs", "generated"),
  pattern = "[.]R$",
  full.names = TRUE
))
if (length(formal_configs) != 66L) {
  stop(sprintf("Expected 66 formal configurations, found %d.", length(formal_configs)))
}

meta <- lapply(formal_configs, function(path) {
  e <- new.env(parent = globalenv())
  e$project_root <- root
  e$default_config <- default_config
  sys.source(path, envir = e)
  cfg <- e$config
  stopifnot(
    identical(as.integer(cfg$iterations), 1500000L),
    identical(as.numeric(cfg$delta), 1),
    identical(as.integer(cfg$summary_every), 10000L),
    identical(as.integer(cfg$check_every), 10000L),
    identical(as.integer(cfg$save_every), 10000L),
    identical(as.integer(cfg$plot_every), 10000L),
    !isTRUE(cfg$early_stop),
    isTRUE(cfg$resume),
    !isTRUE(cfg$lambda_learning),
    cfg$init_state %in% c("empty", "half", "full"),
    cfg$counterfactual_mode %in% c("none", "monotone_signaware")
  )
  data.frame(
    init_state = cfg$init_state,
    cf = cfg$counterfactual_mode != "none",
    info_mode = cfg$info_mode,
    lambda = as.numeric(cfg$info_lambda),
    stringsAsFactors = FALSE
  )
})
meta <- do.call(rbind, meta)
stopifnot(
  all(table(meta$init_state) == 22L),
  all(table(meta$cf) == 33L),
  sum(meta$lambda == 0) == 6L,
  !any(meta$lambda == 0 & meta$info_mode != "none")
)

group_dir <- file.path(root, "configs", "groups")
group_files <- c(
  file.path(group_dir, "all_66.txt"),
  file.path(group_dir, sprintf(
    "cloud_task_%02d_%s.txt", 1:5,
    c("empty_nocf", "empty_cf", "half_full_nocf", "half_cf", "full_cf")
  ))
)
if (!all(file.exists(group_files))) stop("One or more configuration task lists are missing.")
read_group <- function(path) {
  x <- trimws(readLines(path, warn = FALSE))
  x[nzchar(x) & !startsWith(x, "#")]
}
all_group <- read_group(group_files[[1L]])
cloud_group <- unlist(lapply(group_files[-1L], read_group), use.names = FALSE)
relative_configs <- file.path("configs", "generated", basename(formal_configs))
stopifnot(
  length(all_group) == 66L,
  !anyDuplicated(all_group),
  setequal(all_group, relative_configs),
  length(cloud_group) == 66L,
  !anyDuplicated(cloud_group),
  setequal(cloud_group, all_group)
)

cat(sprintf(
  "Validated %d R files, 66 formal configurations, five task lists, finite-day semantics version %d, and delta = %.1f.\n",
  length(r_files), TRANSITION_SEMANTICS_VERSION, base$delta
))
