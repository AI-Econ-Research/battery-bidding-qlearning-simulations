# Import the nine solved physical-cycle GAMS benchmark CSV files.
# Run from the project root with:
#   source("R/import_gams_benchmarks.R")
# or:
#   Rscript R/import_gams_benchmarks.R

find_project_root <- function() {
  candidates <- character(0)

  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0L) {
    script <- normalizePath(
      sub("^--file=", "", file_arg[[1L]]),
      winslash = "/", mustWork = TRUE
    )
    candidates <- c(candidates, dirname(dirname(script)))
  }

  for (i in rev(seq_len(sys.nframe()))) {
    ofile <- sys.frame(i)$ofile
    if (!is.null(ofile) && nzchar(ofile)) {
      script <- normalizePath(ofile, winslash = "/", mustWork = TRUE)
      candidates <- c(candidates, dirname(dirname(script)))
      break
    }
  }

  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  candidates <- unique(c(candidates, wd, dirname(wd)))

  for (candidate in candidates) {
    if (
      file.exists(file.path(candidate, "R", "fast_qlearning_core_revised.R")) &&
      dir.exists(file.path(candidate, "gams_benchmarks"))
    ) {
      return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
    }
  }

  stop("Cannot locate the project root. Set the working directory to the project root and retry.")
}

root <- find_project_root()
gams_root <- file.path(root, "gams_benchmarks")
out_dir <- file.path(root, "input", "benchmarks")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

states <- c("empty", "half", "full")
models <- c("PPC", "Cournot", "Cartel")

read_metric <- function(path) {
  x <- read.csv(path, stringsAsFactors = FALSE)
  if (!all(c("metric", "value") %in% names(x))) {
    stop(sprintf("Invalid benchmark file: %s", path))
  }
  setNames(as.numeric(x$value), x$metric)
}

expected <- unlist(lapply(states, function(state) {
  file.path(
    gams_root, state,
    sprintf("benchmark_%s_%s.csv", models, state)
  )
}), use.names = FALSE)

missing <- expected[!file.exists(expected)]
if (length(missing) > 0L) {
  stop(paste0(
    "Missing GAMS outputs:\n",
    paste0(" - ", missing, collapse = "\n"),
    "\nRun all nine GAMS models first."
  ))
}

rows <- lapply(states, function(state) {
  values <- setNames(numeric(length(models)), models)

  for (model in models) {
    path <- file.path(
      gams_root, state,
      sprintf("benchmark_%s_%s.csv", model, state)
    )
    m <- read_metric(path)

    required <- c("solvestat", "modelstat", "terminal_max_abs_gap", "profit_total")
    if (!all(required %in% names(m))) {
      stop(sprintf("Missing metrics in %s", path))
    }
    if (m[["solvestat"]] != 1 || !(m[["modelstat"]] %in% c(1, 2))) {
      stop(sprintf("GAMS solve failed: %s", path))
    }
    if (!is.finite(m[["terminal_max_abs_gap"]]) || m[["terminal_max_abs_gap"]] > 1e-6) {
      stop(sprintf("Terminal inventory closure failed: %s", path))
    }

    values[[model]] <- m[["profit_total"]]
  }

  data.frame(
    init_state = state,
    terminal_rule = "physical_cycle",
    delta = 1,
    PPC = values[["PPC"]],
    Cournot = values[["Cournot"]],
    Cartel = values[["Cartel"]],
    source = "GAMS physical-cycle benchmark",
    stringsAsFactors = FALSE
  )
})

out <- do.call(rbind, rows)
out_path <- file.path(out_dir, "benchmark_lines_by_state.csv")
write.csv(out, out_path, row.names = FALSE)
cat(sprintf("Wrote %s\n", out_path))
print(out)
