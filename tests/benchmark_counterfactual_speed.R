args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
this_file <- if (length(file_arg) > 0L) {
  sub("^--file=", "", file_arg[[1L]])
} else {
  "tests/benchmark_counterfactual_speed.R"
}
root <- normalizePath(file.path(dirname(this_file), ".."), mustWork = TRUE)
source(file.path(root, "R", "fast_qlearning_core_revised.R"))

trailing <- commandArgs(trailingOnly = TRUE)
iterations <- if (length(trailing) > 0L) as.integer(trailing[[1L]]) else 1000L
if (!is.finite(iterations) || iterations < 1L) stop("iterations must be positive")

output_root <- tempfile("fastcf_benchmark_")
dir.create(output_root, recursive = TRUE)
on.exit(unlink(output_root, recursive = TRUE, force = TRUE), add = TRUE)

results <- lapply(c("empty", "half", "full"), function(initial_state) {
  config <- modifyList(default_config(root), list(
    run_id = paste0("benchmark_", initial_state),
    output_root = output_root,
    benchmark_lines_file = NULL,
    iterations = iterations,
    summary_every = iterations,
    check_every = iterations,
    save_every = iterations,
    plot_every = iterations,
    milestone_iterations = integer(0L),
    early_stop = FALSE,
    resume = FALSE,
    seed = 1L,
    init_state = initial_state,
    info_mode = "none",
    lambda_learning = FALSE,
    info_lambda = 0,
    counterfactual_mode = "monotone_signaware",
    delta = 1
  ))

  run_error <- NULL
  wall <- system.time(
    result <- tryCatch(
      run_learning_fast(config),
      error = function(e) {
        run_error <<- conditionMessage(e)
        NULL
      }
    )
  )[["elapsed"]]
  if (is.null(result)) {
    # Short timing runs may not yet have learned a valid greedy policy. The
    # kernel writes its summary before the formal end-of-run validity check, so
    # timing remains available without weakening that check in production.
    summary_file <- file.path(
      output_root, config$run_id, "tables", "summary_final.csv"
    )
    if (!file.exists(summary_file)) stop(run_error)
    training <- tail(read.csv(summary_file)$elapsed_sec, 1L)
  } else {
    training <- tail(result$summary$elapsed_sec, 1L)
  }
  data.frame(
    init_state = initial_state,
    iterations = iterations,
    training_seconds = training,
    wall_seconds = wall,
    projected_hours_1500000 = training / iterations * 1500000 / 3600,
    stringsAsFactors = FALSE
  )
})

results <- do.call(rbind, results)
print(results, row.names = FALSE, digits = 4)
