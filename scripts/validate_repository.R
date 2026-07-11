root <- normalizePath(getwd(), mustWork = TRUE)
core_file <- file.path(root, "R", "fast_qlearning_core_revised.R")
if (!file.exists(core_file)) stop("Run this validation from the repository root.")

r_files <- list.files(
  c(file.path(root, "R"), file.path(root, "configs"), file.path(root, "tests"), file.path(root, "scripts")),
  pattern = "[.]R$",
  recursive = TRUE,
  full.names = TRUE
)
invisible(lapply(r_files, parse))

source(core_file)
config <- default_config(root)
expected_delta <- 1
if (!isTRUE(all.equal(config$delta, expected_delta, tolerance = 0))) {
  stop(sprintf("Unexpected hourly discount factor: %.12f", config$delta))
}

formal_configs <- list.files(
  file.path(root, "configs", "generated"),
  pattern = "[.]R$",
  full.names = TRUE
)
if (length(formal_configs) != 64L) {
  stop(sprintf("Expected 64 formal configurations, found %d.", length(formal_configs)))
}

cat(sprintf("Validated %d R files, 64 formal configurations, and delta = %.1f.\n",
            length(r_files), config$delta))
