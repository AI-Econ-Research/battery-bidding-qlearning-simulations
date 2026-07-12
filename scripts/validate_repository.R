options(warn = 2)

root <- normalizePath(getwd(), mustWork = TRUE)
core_file <- file.path(root, "R", "fast_qlearning_core_revised.R")
if (!file.exists(core_file)) stop("Run this script from the project root.")

r_files <- list.files(
  c(file.path(root, "R"), file.path(root, "configs"),
    file.path(root, "tests"), file.path(root, "scripts")),
  pattern = "[.]R$", recursive = TRUE, full.names = TRUE
)
invisible(lapply(r_files, parse))
source(core_file)

core_text <- paste(readLines(core_file, warn = FALSE), collapse = "\n")
if (!grepl("TRANSITION_SEMANTICS_VERSION <- 10L", core_text, fixed = TRUE)) {
  stop("Unexpected transition semantics version")
}
if (!grepl("future <- 0", core_text, fixed = TRUE) ||
    !grepl("future_bound <- 0", core_text, fixed = TRUE)) {
  stop("Finite-horizon terminal continuation is missing")
}
if (grepl("make_cf_envelope_cache", core_text, fixed = TRUE) ||
    grepl("make_state_value_cache", core_text, fixed = TRUE)) {
  stop("A forbidden whole-Q CF cache is present")
}
if (!grepl("price_lower_labels", core_text, fixed = TRUE) ||
    !grepl("price_upper_labels", core_text, fixed = TRUE)) {
  stop("Monotone compatible price-state sets are missing")
}
if (!grepl("write_live_profit_output", core_text, fixed = TRUE)) {
  stop("Live 10,000-iteration profit output is missing")
}

base <- default_config(root)
stopifnot(
  identical(as.integer(base$iterations), 1500000L),
  identical(as.numeric(base$delta), 1),
  identical(as.integer(base$summary_every), 10000L),
  identical(as.integer(base$check_every), 10000L),
  identical(as.integer(base$save_every), 10000L),
  identical(as.integer(base$plot_every), 10000L),
  !isTRUE(base$early_stop),
  isTRUE(base$resume),
  !isTRUE(base$lambda_learning),
  identical(as.integer(TRANSITION_SEMANTICS_VERSION), 10L)
)

# Real market payoff table.
actions_file <- file.path(root, "input", "actions.csv")
if (!file.exists(actions_file)) stop("Missing input/actions.csv")
actions <- read.csv(actions_file, sep = ";", stringsAsFactors = FALSE)
needed <- c("time", "A1", "A2", "Ar", "price", "profit1", "profit2", "profitr", "welfare_tot")
if (!all(needed %in% names(actions))) stop("actions.csv has an invalid schema")
if (nrow(actions) != 24L * 9L^3L) stop("actions.csv must contain 17,496 rows")
if (length(unique(actions$time)) != 24L) stop("actions.csv must contain 24 hours")
if (length(unique(actions$A1)) != 9L || length(unique(actions$A2)) != 9L ||
    length(unique(actions$Ar)) != 9L) stop("actions.csv must contain 9 actions per agent")
combo_key <- paste(actions$time, actions$A1, actions$A2, actions$Ar, sep = "|")
if (anyDuplicated(combo_key) || length(unique(combo_key)) != 24L * 9L^3L) {
  stop("actions.csv must contain every hour-action combination exactly once")
}
if (any(!is.finite(as.matrix(actions[, c("price", "profit1", "profit2", "profitr", "welfare_tot")]))) ) {
  stop("actions.csv contains non-finite market outcomes")
}
expected_a <- sprintf("ita_%d", 1:9)
expected_b <- sprintf("itb_%d", 1:9)
expected_r <- sprintf("itr_%d", 1:9)
if (!identical(unique(actions$A1), expected_a) ||
    !identical(unique(actions$A2), expected_b) ||
    !identical(unique(actions$Ar), expected_r)) {
  stop("Action labels/order in actions.csv do not match the Q action grid")
}

# The candidate-price state sets are based on numerical cluster centers, while
# the original K-means labels used by Q are preserved.
market_check <- build_market(modifyList(base, list(actions_file = actions_file)))
for (h in seq_len(market_check$H)) {
  centers <- market_check$arrays$price_centers[[h]]
  lower <- market_check$arrays$price_lower_labels[[h]]
  upper <- market_check$arrays$price_upper_labels[[h]]

  for (k in seq_along(centers)) {
    if (any(centers[lower[[k]]] > centers[[k]] + 1e-12)) {
      stop(sprintf("Invalid lower-price label set at hour %d, label %d", h, k))
    }
    if (any(centers[upper[[k]]] < centers[[k]] - 1e-12)) {
      stop(sprintf("Invalid upper-price label set at hour %d, label %d", h, k))
    }
  }
}

# The release archive must not contain stale results or checkpoints.
forbidden <- list.files(
  root,
  pattern = "([.]rds$|[.]png$|COMPLETED[.]ok$|INVALID_FINAL_POLICY[.]flag$)",
  recursive = TRUE, full.names = TRUE
)
if (length(forbidden) > 0L) {
  stop(sprintf("Release contains stale runtime artifacts: %s", paste(forbidden, collapse = ", ")))
}

# Formal configurations.
formal_configs <- sort(list.files(
  file.path(root, "configs", "generated"), pattern = "[.]R$", full.names = TRUE
))
if (length(formal_configs) != 66L) {
  stop(sprintf("Expected 66 formal configurations, found %d", length(formal_configs)))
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
    file = basename(path), init_state = cfg$init_state,
    cf = cfg$counterfactual_mode != "none", info_mode = cfg$info_mode,
    lambda = as.numeric(cfg$info_lambda), stringsAsFactors = FALSE
  )
})
meta <- do.call(rbind, meta)
if (!all(table(meta$init_state) == 22L)) stop("Each initial state must have 22 configs")
if (!all(table(meta$cf) == 33L)) stop("CF and no-CF must each have 33 configs")
if (sum(meta$lambda == 0) != 6L) stop("Expected six state-by-CF lambda-zero baselines")
if (any(meta$lambda == 0 & meta$info_mode != "none")) stop("Lambda-zero baseline must use info_mode=none")
positive <- meta[meta$lambda > 0, ]
if (!all(positive$lambda %in% c(3000, 6000, 9000, 12000, 15000))) {
  stop("Unexpected positive lambda")
}
if (!all(positive$info_mode %in% c("prev_action_heuristic", "current_level_heuristic"))) {
  stop("Unexpected information mode")
}

# Group lists cover the intended experiments exactly.
group_dir <- file.path(root, "configs", "groups")
all_file <- file.path(group_dir, "all_66.txt")
if (!file.exists(all_file)) stop("Missing configs/groups/all_66.txt")
read_group <- function(path) {
  x <- trimws(readLines(path, warn = FALSE))
  x[nzchar(x) & !grepl("^#", x)]
}
all_group <- read_group(all_file)
if (length(all_group) != 66L || anyDuplicated(all_group)) stop("all_66.txt must contain 66 unique configs")
if (!setequal(normalizePath(file.path(root, all_group)), normalizePath(formal_configs))) {
  stop("all_66.txt does not match configs/generated")
}
cloud_files <- file.path(group_dir, sprintf("cloud_task_%02d_%s.txt", 1:5,
  c("empty_nocf", "empty_cf", "half_full_nocf", "half_cf", "full_cf")))
if (!all(file.exists(cloud_files))) stop("One or more cloud task lists are missing")
cloud <- unlist(lapply(cloud_files, read_group), use.names = FALSE)
if (length(cloud) != 66L || anyDuplicated(cloud) || !setequal(cloud, all_group)) {
  stop("The five cloud task lists must cover all 66 configs exactly once")
}

# GAMS physical-cycle files.
gams_root <- file.path(root, "gams_benchmarks")
expected_gams <- unlist(lapply(c("empty", "half", "full"), function(state) {
  file.path(gams_root, state, sprintf("%s_%s.gms", c("PPC", "Cournot", "Cartel"), state))
}))
if (!all(file.exists(expected_gams))) stop("One or more of the nine GAMS benchmark files are missing")
for (path in expected_gams) {
  z <- paste(readLines(path, warn = FALSE), collapse = "\n")
  if (!grepl("lev\\('t_24',i\\) - b\\('t_24',i\\) =e= init_lev\\(i\\)", z)) {
    stop(sprintf("Missing physical-cycle equation in %s", path))
  }
  if (!grepl("terminal_max_abs_gap", z, fixed = TRUE)) {
    stop(sprintf("Missing terminal diagnostic in %s", path))
  }
}

# Optional imported benchmark lines must match the new semantics.
benchmark_file <- file.path(root, "input", "benchmarks", "benchmark_lines_by_state.csv")
if (file.exists(benchmark_file)) {
  b <- read.csv(benchmark_file, stringsAsFactors = FALSE)
  required <- c("init_state", "terminal_rule", "delta", "PPC", "Cournot", "Cartel")
  if (!all(required %in% names(b))) stop("Imported benchmark file has invalid schema")
  if (!setequal(b$init_state, c("empty", "half", "full")) ||
      any(b$terminal_rule != "physical_cycle") || any(as.numeric(b$delta) != 1)) {
    stop("Imported benchmark file is incompatible with the formal Q experiments")
  }
}

cat(sprintf(
  paste0(
    "PASS: %d R files parsed; real actions.csv validated (17,496 rows); ",
    "66 fixed-lambda configs validated; five cloud groups cover all runs; ",
    "nine physical-cycle GAMS files validated.\n"
  ),
  length(r_files)
))
