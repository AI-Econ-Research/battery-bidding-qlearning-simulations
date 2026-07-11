args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
this_file <- if (length(file_arg) > 0L) sub("^--file=", "", file_arg[[1L]]) else "tests/model_semantics_test.R"
root <- normalizePath(file.path(dirname(this_file), ".."), mustWork = TRUE)
source(file.path(root, "R", "fast_qlearning_core_revised.R"))

step <- 0.25
fracs <- action_fractions(9L, step)
idle <- zero_action_index(9L, step)

# A submitted action controls the current market lookup and next period's
# previous-action information. Inventory follows the clipped physical action.
empty_discharge <- update_level(level = 0, action_idx = 9L, step = step, L = 10)
stopifnot(
  empty_discharge$violation == -1L,
  empty_discharge$submitted_action_idx == 9L,
  empty_discharge$submitted_frac == 1,
  empty_discharge$executed_action_idx == idle,
  empty_discharge$executed_frac == 0,
  empty_discharge$level == 0
)

partial_discharge <- update_level(level = 0.5, action_idx = 9L, step = step, L = 10)
stopifnot(
  partial_discharge$violation == -1L,
  partial_discharge$submitted_action_idx == 9L,
  partial_discharge$executed_action_idx == 7L,
  partial_discharge$executed_frac == 0.5,
  partial_discharge$level == 0
)

full_charge <- update_level(level = 10, action_idx = 1L, step = step, L = 10)
stopifnot(
  full_charge$violation == 1L,
  full_charge$submitted_action_idx == 1L,
  full_charge$executed_action_idx == idle,
  full_charge$executed_frac == 0,
  full_charge$level == 10
)

# Players know the terminal inventory rule. The admissible set removes actions
# that cannot be repaired in the remaining hours, and hour 24 contains only the
# physically feasible action that returns inventory exactly to its initial level.
spec <- list(L = 10, step = step, n_actions = 9L, penalty = -100, W = 1)
terminal_map <- make_terminal_action_map(spec, initial_level = 5, H = 24L, fracs = fracs)
stopifnot(
  identical(terminal_actions_at(terminal_map, 24L, level_index(6, step, 10)), 9L),
  identical(terminal_actions_at(terminal_map, 24L, level_index(5, step, 10)), idle),
  identical(terminal_actions_at(terminal_map, 24L, level_index(4, step, 10)), 1L),
  identical(terminal_actions_at(terminal_map, 23L, level_index(7, step, 10)), 9L),
  length(terminal_map[[23L]][[level_index(8, step, 10)]]) == 0L
)

# Exhaust every level reachable under the known terminal rule. Every allowed
# intermediate transition must leave at least one continuation, and every
# allowed hour-24 action must be feasible and close inventory exactly.
for (initial_level in c(0, 5, 10)) {
  action_map <- make_terminal_action_map(
    spec, initial_level = initial_level, H = 24L, fracs = fracs
  )
  reachable <- level_index(initial_level, step, 10)
  for (h in seq_len(24L)) {
    next_reachable <- integer(0L)
    for (li in reachable) {
      allowed <- terminal_actions_at(action_map, h, li)
      level <- (li - 1L) * step
      for (action_idx in allowed) {
        transition <- update_level(level, action_idx, step, 10)
        if (h == 24L) {
          stopifnot(
            transition$violation == 0L,
            abs(transition$level - initial_level) <= 1e-9
          )
        } else {
          stopifnot(length(action_map[[h + 1L]][[transition$index]]) > 0L)
        }
        next_reachable <- c(next_reachable, transition$index)
      }
    }
    reachable <- unique(next_reachable)
  }
  stopifnot(identical(reachable, level_index(initial_level, step, 10)))
}

# A realized violation is penalized first, but configured counterfactual
# inference still runs. Here action 8 violates at an empty battery and action 9
# receives the inferred more-extreme boundary penalty.
empty_map <- make_terminal_action_map(spec, initial_level = 0, H = 24L, fracs = fracs)
eligible_empty_h1 <- terminal_actions_at(empty_map, 1L, level_index(0, step, 10))
q_cf <- array(0, dim = c(25L, 9L, 1L, 41L, 1L, 9L))
strides_cf <- q_array_strides(q_cf)
chosen_cell <- q_index6(1L, idle, 1L, 1L, 1L, 8L, strides_cf)
q_cf[[chosen_cell]] <- spec$penalty
cf <- counterfactual_updates(
  q_cf, strides_cf, h = 1L, prev_action = idle, old_price_idx = 1L,
  next_price_idx = 1L, level_idx = 1L, lambda_idx = 1L,
  current_level = 0, chosen_action = 8L, actual_price = 10,
  specs_i = spec, alpha = 0.5, delta = 0.99,
  config = list(counterfactual_mode = "penalty_only"), fracs = fracs,
  H = 24L, reset_prev_action = idle, reset_price_idx = 1L,
  reset_level_idx = 1L, eligible_actions = eligible_empty_h1,
  terminal_action_map = empty_map, reset_actions = eligible_empty_h1
)
more_extreme_cell <- q_index6(1L, idle, 1L, 1L, 1L, 9L, strides_cf)
position <- match(more_extreme_cell, cf$idx)
stopifnot(!is.na(position), cf$value[[position]] == spec$penalty)

# Within-day continuation uses the submitted previous action, even when its
# physical execution was clipped. Day-end continuation reads hour 1 at the
# complete initial state.
q <- array(0, dim = c(25L, 3L, 2L, 3L, 2L, 3L))
q[2L, 2L, 2L, 3L, 1L, ] <- c(4, 7, 5)
q[2L, 3L, 2L, 3L, 1L, ] <- c(40, 70, 50)
q[1L, 2L, 1L, 1L, , ] <- matrix(c(10, 20, 30, 60, 90, 80), nrow = 2L, byrow = TRUE)
within_day <- continuation_value(
  q, h = 1L, H = 24L, next_prev_action = 3L, next_price_idx = 2L,
  next_level_idx = 3L, lambda_idx = 1L, reset_prev_action = 2L,
  reset_price_idx = 1L, reset_level_idx = 1L
)
day_end <- continuation_value(
  q, h = 24L, H = 24L, next_prev_action = 3L, next_price_idx = 2L,
  next_level_idx = 3L, lambda_idx = 1L, reset_prev_action = 2L,
  reset_price_idx = 1L, reset_level_idx = 1L
)
stopifnot(within_day == 70, day_end == 90)

# The shared transition stores submitted actions before the terminal hour. It
# accepts a day-end reset only after physical inventories have actually closed.
day_start <- list(
  prev_actions = c(a = 2L, b = 2L, r = 2L),
  price_idx = 1L,
  levels = list(a = 0, b = 0, r = 1),
  level_idx = c(a = 1L, b = 1L, r = 2L),
  prev_fracs = list(a = 0, b = 0, r = 0)
)
updates <- list(
  a = update_level(0, 3L, 1, 1),
  b = update_level(0, 3L, 1, 1),
  r = update_level(1, 3L, 1, 1)
)
middle <- advance_observed_state(
  day_start, updates, next_price_idx = 2L, h = 1L, H = 24L,
  day_start = day_start
)
stopifnot(
  all(middle$prev_actions == 3L),
  all(unlist(middle$prev_fracs) == 1),
  middle$levels$a == 0,
  middle$levels$b == 0,
  middle$levels$r == 0,
  middle$price_idx == 2L
)
closing_updates <- list(
  a = update_level(middle$levels$a, 2L, 1, 1),
  b = update_level(middle$levels$b, 2L, 1, 1),
  r = update_level(middle$levels$r, 1L, 1, 1)
)
reset <- advance_observed_state(
  middle, closing_updates, next_price_idx = 2L, h = 24L, H = 24L,
  day_start = day_start
)
stopifnot(identical(reset, day_start))

# Greedy integration: hour 1 submits infeasible discharge from empty inventory.
# Hour 2 proves that the Q state stored submitted action 3, not executed idle 2.
# Hour 3 is forced to discharge the energy charged at hour 2, closes inventory,
# and its market profits are included in the daily total.
H <- 3L
n_actions <- 3L
base_array <- array(0, dim = c(H, n_actions, n_actions, n_actions))
profit_a <- profit_b <- profit_r <- base_array
profit_a[3L, 3L, 3L, 3L] <- 1
profit_b[3L, 3L, 3L, 3L] <- 2
profit_r[3L, 3L, 3L, 3L] <- 3
market <- list(
  H = H,
  n_price = 1L,
  action_counts = c(n_actions, n_actions, n_actions),
  arrays = list(
    price = base_array,
    profit1 = profit_a,
    profit2 = profit_b,
    profitr = profit_r,
    welfare = base_array,
    price_index = array(1L, dim = dim(base_array))
  )
)
config <- list(
  step_a = 1, step_b = 1, step_r = 1,
  W_a = 1, W_b = 1, W_r = 1,
  L_a = 1, L_b = 1, L_r = 1,
  alpha_a = 0.5, alpha_b = 0.5, alpha_r = 0.5,
  temp_a = 1, temp_b = 1, temp_r = 1,
  penalization_a = -100, penalization_b = -100, penalization_r = -100,
  init_a = "zero", init_b = "zero", init_r = "zero",
  init_state = "empty", info_mode = "none", lambda_learning = FALSE
)
make_test_q <- function() {
  out <- array(0, dim = c(H + 1L, n_actions, 1L, 2L, 1L, n_actions))
  out[1L, , , , , 3L] <- 10
  out[2L, 2L, , , , 2L] <- 20
  out[2L, 3L, , , , 1L] <- 10
  out
}
sim <- simulate_policy_fast(
  list(a = make_test_q(), b = make_test_q(), r = make_test_q()),
  market, config, lambda_values = 0
)
stopifnot(
  all(sim$hourly_policy[, c("action_idx_A", "action_idx_B", "action_idx_R")] == c(3L, 1L, 3L)),
  all(sim$hourly_policy[1L, c("executed_action_idx_A", "executed_action_idx_B", "executed_action_idx_R")] == 2L),
  all(sim$hourly_policy[3L, c("level_A_after", "level_B_after", "level_R_after")] == 0),
  all(sim$hourly_policy[3L, c("level_A_next_state", "level_B_next_state", "level_R_next_state")] == 0),
  sim$total_profit == 6,
  identical(sim$final_next_state, sim$day_start_state)
)

cat("Model semantics test passed.\n")
