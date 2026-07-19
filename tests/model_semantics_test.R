args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
this_file <- if (length(file_arg) > 0L) {
  sub("^--file=", "", file_arg[[1L]])
} else {
  "tests/model_semantics_test.R"
}
root <- normalizePath(file.path(dirname(this_file), ".."), mustWork = TRUE)
source(file.path(root, "R", "fast_qlearning_core_revised.R"))

step <- 0.25
fracs <- action_fractions(9L, step)
idle <- zero_action_index(9L, step)
spec <- list(L = 10, step = step, n_actions = 9L, penalty = -10000000, W = 1)

# Submitted actions and clipped physical execution remain distinct.
partial <- update_level(level = 0.5, action_idx = 9L, step = step, L = 10)
stopifnot(
  partial$violation == -1L,
  partial$submitted_action_idx == 9L,
  partial$submitted_frac == 1,
  partial$executed_action_idx == 7L,
  partial$executed_frac == 0.5,
  partial$level == 0
)

# The terminal map permits preterminal boundary experimentation but guarantees
# exact physical closure at hour 24.
empty_map <- make_terminal_action_map(spec, initial_level = 0, H = 24L, fracs = fracs)
stopifnot(9L %in% terminal_actions_at(empty_map, 1L, level_index(0, step, 10)))
stopifnot(identical(
  terminal_actions_at(empty_map, 24L, level_index(0, step, 10)),
  idle
))

for (initial_level in c(0, 5, 10)) {
  action_map <- make_terminal_action_map(spec, initial_level, 24L, fracs)
  reachable <- level_index(initial_level, step, 10)

  for (h in seq_len(24L)) {
    next_reachable <- integer(0L)

    for (li in reachable) {
      level <- (li - 1L) * step

      for (action_idx in terminal_actions_at(action_map, h, li)) {
        tr <- update_level(level, action_idx, step, 10)

        if (h == 24L) {
          stopifnot(
            tr$violation == 0L,
            abs(tr$level - initial_level) <= 1e-9
          )
        } else {
          stopifnot(length(action_map[[h + 1L]][[tr$index]]) > 0L)
        }

        next_reachable <- c(next_reachable, tr$index)
      }
    }

    reachable <- unique(next_reachable)
  }

  stopifnot(identical(reachable, level_index(initial_level, step, 10)))
}

# A finite 24-hour model has no Bellman continuation after the closing action.
q_terminal <- array(1000, dim = c(25L, 3L, 3L, 3L, 1L, 3L))
stopifnot(
  continuation_value(
    q_terminal, h = 24L, H = 24L,
    next_prev_action = 1L, next_price_idx = 1L,
    next_level_idx = 1L, lambda_idx = 1L,
    reset_prev_action = 1L, reset_price_idx = 1L,
    reset_level_idx = 1L
  ) == 0
)

# Price labels are ordered by their numerical centers without relabeling the Q
# price-state dimension.
centers <- c(40, 20, 30)
ordered <- order(centers)
rank <- integer(length(centers))
rank[ordered] <- seq_along(ordered)
lower <- lapply(
  seq_along(centers),
  function(k) as.integer(ordered[seq_len(rank[[k]])])
)
upper <- lapply(
  seq_along(centers),
  function(k) as.integer(ordered[seq.int(rank[[k]], length(centers))])
)
stopifnot(
  identical(lower[[1L]], c(2L, 3L, 1L)),
  identical(lower[[3L]], c(2L, 3L)),
  identical(upper[[3L]], c(3L, 1L))
)

# Monotone CF uses one vectorized slice over compatible price labels and future
# actions. It does not query a candidate market price.
H2 <- 2L
step2 <- 0.5
fracs2 <- action_fractions(5L, step2)
idle2 <- zero_action_index(5L, step2)
spec2 <- list(L = 2, step = step2, n_actions = 5L, penalty = -100, W = 1)
map2 <- make_terminal_action_map(spec2, initial_level = 1, H = H2, fracs = fracs2)

q2 <- array(0, dim = c(H2 + 1L, 5L, 3L, 5L, 1L, 5L))
s2 <- q_array_strides(q2)

# Chosen action is +1 (index 5). Candidate +0.5 (index 4) means lower supply
# and positive volume, so current-price profit is a lower bound. Candidate price
# states are the actual label and all numerically higher labels.
current_level <- 1
chosen <- 5L
candidate <- 4L
level_idx_now <- level_index(current_level, step2, 2)
candidate_level_idx <- level_index(0.5, step2, 2)
future_actions <- terminal_actions_at(map2, 2L, candidate_level_idx)

# Actual label 2 has compatible high-price labels c(2,3). Set their continuation
# values to 2 and 8, so the lower continuation bound is 2.
q2[q_index6(
  2L, candidate, 2L, candidate_level_idx, 1L,
  future_actions, s2
)] <- 2
q2[q_index6(
  2L, candidate, 3L, candidate_level_idx, 1L,
  future_actions, s2
)] <- 8

candidate_cell <- q_index6(
  1L, idle2, 1L, level_idx_now, 1L, candidate, s2
)
q2[[candidate_cell]] <- 0

price_lower <- list(1L, c(1L, 2L), c(1L, 2L, 3L))
price_upper <- list(c(1L, 2L, 3L), c(2L, 3L), 3L)

cf2 <- counterfactual_updates(
  q2, s2, h = 1L, prev_action = idle2, old_price_idx = 1L,
  next_price_idx = 2L, level_idx = level_idx_now, lambda_idx = 1L,
  current_level = current_level, chosen_action = chosen,
  reference_action = chosen, chosen_violation = 0L, actual_price = 10,
  specs_i = spec2, alpha = 0.5, delta = 1,
  config = list(counterfactual_mode = "monotone_signaware"),
  fracs = fracs2, H = H2,
  reset_prev_action = idle2, reset_price_idx = 1L,
  reset_level_idx = level_idx_now,
  eligible_actions = terminal_actions_at(map2, 1L, level_idx_now),
  terminal_action_map = map2,
  reset_actions = terminal_actions_at(map2, 1L, level_idx_now),
  price_lower_labels = price_lower,
  price_upper_labels = price_upper
)
pos2 <- match(candidate_cell, cf2$idx)
# Target lower bound = 10*0.5 + 2 = 7; alpha=.5 moves 0 to 3.5.
stopifnot(!is.na(pos2), abs(cf2$value[[pos2]] - 3.5) <= 1e-12)

# For a lower Q bound, continuation is min over price-state value functions,
# where each price-state value is first max over next actions. It is not the
# minimum over all individual price-action Q cells.
H3 <- 3L
map3 <- make_terminal_action_map(spec2, initial_level = 1, H = H3, fracs = fracs2)
q_bound <- array(0, dim = c(H3 + 1L, 5L, 3L, 5L, 1L, 5L))
s_bound <- q_array_strides(q_bound)
future_actions3 <- terminal_actions_at(map3, 2L, candidate_level_idx)

q_bound[q_index6(
  2L, candidate, 2L, candidate_level_idx, 1L,
  future_actions3, s_bound
)] <- c(2, 100, 1, 0, -1)
q_bound[q_index6(
  2L, candidate, 3L, candidate_level_idx, 1L,
  future_actions3, s_bound
)] <- c(3, 4, 5, 6, 7)

candidate_bound_cell <- q_index6(
  1L, idle2, 1L, level_idx_now, 1L, candidate, s_bound
)
q_bound[[candidate_bound_cell]] <- 0

cf_bound <- counterfactual_updates(
  q_bound, s_bound, h = 1L, prev_action = idle2, old_price_idx = 1L,
  next_price_idx = 2L, level_idx = level_idx_now, lambda_idx = 1L,
  current_level = current_level, chosen_action = chosen,
  reference_action = chosen, chosen_violation = 0L, actual_price = 10,
  specs_i = spec2, alpha = 0.5, delta = 1,
  config = list(counterfactual_mode = "monotone_signaware"),
  fracs = fracs2, H = H3,
  reset_prev_action = idle2, reset_price_idx = 1L,
  reset_level_idx = level_idx_now,
  eligible_actions = terminal_actions_at(map3, 1L, level_idx_now),
  terminal_action_map = map3,
  reset_actions = terminal_actions_at(map3, 1L, level_idx_now),
  price_lower_labels = price_lower,
  price_upper_labels = price_upper
)
pos_bound <- match(candidate_bound_cell, cf_bound$idx)
# Price-state maxima are 100 and 7; lower continuation bound is min(100,7)=7.
# Target lower bound = 10*0.5 + 7 = 12; alpha=.5 moves 0 to 6.
stopifnot(!is.na(pos_bound), abs(cf_bound$value[[pos_bound]] - 6) <= 1e-12)

# At the terminal hour the same CF has future=0 regardless of large hour-1 Q.
q3 <- array(1000, dim = c(H2 + 1L, 5L, 3L, 5L, 1L, 5L))
s3 <- q_array_strides(q3)
terminal_level_idx <- level_index(1, step2, 2)
terminal_candidate <- idle2
terminal_chosen <- 4L
terminal_cell <- q_index6(
  2L, idle2, 1L, terminal_level_idx, 1L, terminal_candidate, s3
)
q3[[terminal_cell]] <- -10
cf3 <- counterfactual_updates(
  q3, s3, h = 2L, prev_action = idle2, old_price_idx = 1L,
  next_price_idx = 2L, level_idx = terminal_level_idx, lambda_idx = 1L,
  current_level = 1, chosen_action = terminal_chosen,
  reference_action = terminal_chosen, chosen_violation = 0L,
  actual_price = 10, specs_i = spec2, alpha = 0.5, delta = 1,
  config = list(counterfactual_mode = "monotone_signaware"),
  fracs = fracs2, H = H2,
  reset_prev_action = idle2, reset_price_idx = 1L,
  reset_level_idx = terminal_level_idx,
  eligible_actions = terminal_actions_at(map2, 2L, terminal_level_idx),
  terminal_action_map = map2,
  reset_actions = terminal_actions_at(map2, 1L, terminal_level_idx),
  price_lower_labels = price_lower,
  price_upper_labels = price_upper
)
# Merely reaching the terminal branch must not read the large hour-1 values.
stopifnot(all(is.finite(cf3$value)))

# A violating submitted action receives boundary inference only.
qv <- array(0, dim = c(25L, 9L, 3L, 41L, 1L, 9L))
sv <- q_array_strides(qv)
chosen_violation_cell <- q_index6(
  1L, idle, 1L, level_index(0.5, step, 10), 1L, 8L, sv
)
qv[[chosen_violation_cell]] <- spec$penalty
cfv <- counterfactual_updates(
  qv, sv, h = 1L, prev_action = idle, old_price_idx = 1L,
  next_price_idx = 2L, level_idx = level_index(0.5, step, 10),
  lambda_idx = 1L, current_level = 0.5, chosen_action = 8L,
  reference_action = 7L, chosen_violation = -1L, actual_price = 10,
  specs_i = spec, alpha = 0.5, delta = 1,
  config = list(counterfactual_mode = "monotone_signaware"),
  fracs = fracs, H = 24L,
  reset_prev_action = idle, reset_price_idx = 1L, reset_level_idx = 1L,
  eligible_actions = seq_len(9L), terminal_action_map = empty_map,
  reset_actions = terminal_actions_at(empty_map, 1L, 1L),
  price_lower_labels = price_lower,
  price_upper_labels = price_upper
)
more_extreme_cell <- q_index6(
  1L, idle, 1L, level_index(0.5, step, 10), 1L, 9L, sv
)
stopifnot(
  more_extreme_cell %in% cfv$idx,
  !(chosen_violation_cell %in% cfv$idx)
)

# Checkpoint replacement keeps a readable fallback.
checkpoint_path <- tempfile("checkpoint_semantics_", fileext = ".rds")
on.exit(unlink(c(
  checkpoint_path,
  paste0(checkpoint_path, ".previous"),
  paste0(checkpoint_path, ".tmp")
)), add = TRUE)
save_rds_replace(list(version = 1L), checkpoint_path, compress = FALSE)
save_rds_replace(list(version = 2L), checkpoint_path, compress = FALSE)
unlink(checkpoint_path)
fallback <- read_checkpoint_with_fallback(checkpoint_path)
stopifnot(
  grepl("[.]previous$", fallback$source),
  identical(fallback$object$version, 1L)
)

cat("Model semantics test passed.\n")
