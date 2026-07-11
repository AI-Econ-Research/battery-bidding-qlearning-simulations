# Generate deterministic, visibly synthetic inputs for public code testing.
# These values are not research data and must not be used as empirical results.

options(scipen = 999)

find_project_root <- function() {
  wd <- normalizePath(getwd(), mustWork = TRUE)
  candidates <- unique(c(wd, dirname(wd), file.path(wd, "..")))
  candidates <- normalizePath(candidates, mustWork = FALSE)
  for (candidate in candidates) {
    if (file.exists(file.path(candidate, "R", "fast_qlearning_core_revised.R"))) {
      return(normalizePath(candidate, mustWork = TRUE))
    }
  }
  stop("Cannot locate the repository root. Run this script from the repository root or R directory.")
}

root <- find_project_root()
input_dir <- file.path(root, "input")
benchmark_dir <- file.path(input_dir, "benchmarks")
dir.create(benchmark_dir, recursive = TRUE, showWarnings = FALSE)

hours <- sprintf("t_%d", seq_len(24L))
action_ids <- seq_len(9L)

grid <- expand.grid(
  time = hours,
  A1 = sprintf("ita_%d", action_ids),
  A2 = sprintf("itb_%d", action_ids),
  Ar = sprintf("itr_%d", action_ids),
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)

hour_index <- match(grid$time, hours)
fraction_a <- (match(grid$A1, sprintf("ita_%d", action_ids)) - 5) / 4
fraction_b <- (match(grid$A2, sprintf("itb_%d", action_ids)) - 5) / 4
fraction_r <- (match(grid$Ar, sprintf("itr_%d", action_ids)) - 5) / 4

base_price <- 45 + 4 * sin(2 * pi * (hour_index - 1) / 24) +
  2 * cos(4 * pi * (hour_index - 1) / 24)
net_discharge <- fraction_a + fraction_b + fraction_r
interaction <- fraction_a * fraction_b + fraction_a * fraction_r + fraction_b * fraction_r

grid$price <- base_price - 1.5 * net_discharge + 0.02 * interaction
grid$profit1 <- 1000 * fraction_a * grid$price - 100 * fraction_a^2
grid$profit2 <- 980 * fraction_b * grid$price - 105 * fraction_b^2
grid$profitr <- 960 * fraction_r * grid$price - 110 * fraction_r^2
grid$welfare_tot <- 200000 - 500 * (grid$price - 45)^2 -
  50 * (fraction_a^2 + fraction_b^2 + fraction_r^2)

actions_path <- file.path(input_dir, "actions.csv")
write.table(
  grid,
  file = actions_path,
  sep = ";",
  row.names = FALSE,
  col.names = TRUE,
  quote = FALSE
)

benchmarks <- data.frame(
  init_state = c("empty", "half", "full", "asym"),
  terminal_rule = "physical_cycle",
  delta = 1,
  PPC = c(0, 10000, 20000, 12000),
  Cournot = c(1000, 11000, 21000, 13000),
  Cartel = c(2000, 12000, 22000, 14000),
  source = "synthetic_fixture",
  notes = "Synthetic plot annotation only; not a research benchmark.",
  stringsAsFactors = FALSE
)
benchmark_path <- file.path(benchmark_dir, "benchmark_lines_by_state.csv")
write.csv(benchmarks, benchmark_path, row.names = FALSE)

cat(sprintf("Generated synthetic actions: %s rows\n", nrow(grid)))
cat(sprintf("Actions file: %s\n", file.path("input", basename(actions_path))))
cat(sprintf("Benchmark file: %s\n", file.path("input", "benchmarks", basename(benchmark_path))))
