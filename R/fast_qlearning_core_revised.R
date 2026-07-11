# Revised fast Q-learning kernel for storage-market experiments.
#
# This is the annotated fastcf version. The economic logic is intentionally kept
# identical to the verified formal-run code:
#   - same state variables;
#   - same action set and inventory transition;
#   - same epsilon-style exploration probability exp(-temp * iter);
#   - same Q update and optional counterfactual update;
#   - same convergence and checkpoint rules.
#
# The main implementation change is computational: counterfactual updates return
# only the Q-cell indices and new values that must be written, instead of copying
# and returning a full Q array. This avoids R's copy-on-modify cost.
#
# Q-table dimensions are:
#   [hour, previous own action, previous price cluster, current level,
#    lambda index, current action].
#
# Exogenous regime switching is not used in this 6.29 formal package; all
# experiments use a single market environment read from input/actions.csv.
# Base R only.

options(scipen = 999)

# Null-coalescing helper: use y only when x is NULL.
`%||%` <- function(x, y) if (is.null(x)) y else x

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

save_rds_replace <- function(object, path, compress = FALSE) {
  # Write beside the destination and atomically replace it. Besides protecting
  # interrupted runs, unlinking the old path before rename safely breaks any
  # hard link to a previously completed final checkpoint.
  temporary <- paste0(path, ".tmp")
  if (file.exists(temporary)) unlink(temporary)
  saveRDS(object, temporary, compress = compress)
  if (file.exists(path)) unlink(path)
  if (!file.rename(temporary, path)) {
    copied <- file.copy(temporary, path, overwrite = TRUE)
    unlink(temporary)
    if (!isTRUE(copied)) stop(sprintf("Failed to replace RDS file: %s", path))
  }
  invisible(path)
}

fmt_iter_suffix <- function(iter) {
  if (iter %% 10000L == 0L) paste0(iter / 10000L, "w") else paste0(iter)
}

parse_bool <- function(x) {
  if (is.logical(x)) return(isTRUE(x))
  tolower(as.character(x)) %in% c("true", "t", "1", "yes", "y")
}

safe_sd_standardize <- function(x) {
  s <- stats::sd(x)
  if (!is.finite(s) || s < 1e-12) return(rep(0, length(x)))
  (x - mean(x)) / s
}

sample_index <- function(prob) {
  sample.int(length(prob), size = 1L, prob = prob)
}

sample_excluding <- function(n, excluded) {
  # Uniformly sample from 1:n except `excluded` without allocating setdiff().
  draw <- sample.int(n - 1L, size = 1L)
  if (draw >= excluded) draw + 1L else draw
}

action_fractions <- function(n_actions, step) {
  # Original action labels correspond to fractions from -1 to +1.
  # Negative values charge the battery, positive values discharge.
  (seq_len(n_actions) - 1) * step - 1
}

action_label_from_frac <- function(frac) {
  ifelse(frac < -1e-12, "charge", ifelse(frac > 1e-12, "discharge", "idle"))
}

level_count <- function(L, step) {
  as.integer(round(L / step)) + 1L
}

level_index <- function(level, step, L) {
  idx <- as.integer(round(level / step)) + 1L
  max(1L, min(level_count(L, step), idx))
}

zero_action_index <- function(n_actions, step) {
  idx <- which.min(abs(action_fractions(n_actions, step)))
  as.integer(idx[1L])
}

agent_specs <- function(config, action_counts) {
  # Collect all agent-specific constants in one object so the learning loop can
  # treat A, B, and R symmetrically.
  list(
    a = list(name = "a", profit = "profit1", prefix = "ita", step = config$step_a,
             W = config$W_a, L = config$L_a, alpha = config$alpha_a,
             temp = config$temp_a, penalty = config$penalization_a,
             n_actions = action_counts[[1L]], init = config$init_a %||% "random",
             action_sd = stats::sd(action_fractions(action_counts[[1L]], config$step_a)),
             action_z = safe_sd_standardize(action_fractions(action_counts[[1L]], config$step_a))),
    b = list(name = "b", profit = "profit2", prefix = "itb", step = config$step_b,
             W = config$W_b, L = config$L_b, alpha = config$alpha_b,
             temp = config$temp_b, penalty = config$penalization_b,
             n_actions = action_counts[[2L]], init = config$init_b %||% "random",
             action_sd = stats::sd(action_fractions(action_counts[[2L]], config$step_b)),
             action_z = safe_sd_standardize(action_fractions(action_counts[[2L]], config$step_b))),
    r = list(name = "r", profit = "profitr", prefix = "itr", step = config$step_r,
             W = config$W_r, L = config$L_r, alpha = config$alpha_r,
             temp = config$temp_r, penalty = config$penalization_r,
             n_actions = action_counts[[3L]], init = config$init_r %||% "zero",
             action_sd = stats::sd(action_fractions(action_counts[[3L]], config$step_r)),
             action_z = safe_sd_standardize(action_fractions(action_counts[[3L]], config$step_r)))
  )
}

read_actions_file <- function(file) {
  x <- read.csv(file = file, header = TRUE, sep = ";", stringsAsFactors = FALSE)
  needed <- c("time", "A1", "A2", "Ar", "price", "profit1", "profit2", "profitr", "welfare_tot")
  missing <- setdiff(needed, names(x))
  if (length(missing) > 0L) stop(sprintf("Missing columns in actions file: %s", paste(missing, collapse = ", ")))
  x
}

build_market <- function(config) {
  # Convert the long actions.csv payoff table into dense arrays indexed by
  # (hour, action_A, action_B, action_R). This removes repeated dataframe
  # filtering inside the learning loop.
  if (is.null(config$actions_file)) stop("config$actions_file is required.")
  x <- read_actions_file(config$actions_file)
  hours <- unique(x$time)
  hour_num <- as.integer(gsub("[^0-9]", "", hours))
  if (all(is.finite(hour_num))) hours <- hours[order(hour_num)]

  a_labels <- unique(x$A1)
  b_labels <- unique(x$A2)
  r_labels <- unique(x$Ar)
  H <- length(hours)
  n_a <- length(a_labels); n_b <- length(b_labels); n_r <- length(r_labels)
  n_price <- as.integer(config$n_price %||% 12L)

  price <- array(NA_real_, c(H, n_a, n_b, n_r))
  profit1 <- array(NA_real_, c(H, n_a, n_b, n_r))
  profit2 <- array(NA_real_, c(H, n_a, n_b, n_r))
  profitr <- array(NA_real_, c(H, n_a, n_b, n_r))
  welfare <- array(NA_real_, c(H, n_a, n_b, n_r))
  price_index <- array(NA_integer_, c(H, n_a, n_b, n_r))
  price_centers <- vector("list", H)

  h_idx <- match(x$time, hours)
  a_idx <- match(x$A1, a_labels)
  b_idx <- match(x$A2, b_labels)
  r_idx <- match(x$Ar, r_labels)
  loc <- cbind(h_idx, a_idx, b_idx, r_idx)
  price[loc] <- x$price
  profit1[loc] <- x$profit1
  profit2[loc] <- x$profit2
  profitr[loc] <- x$profitr
  welfare[loc] <- x$welfare_tot

  for (h in seq_len(H)) {
    # Prices are observed as discrete clusters, following the original code's
    # imperfect-monitoring state representation.
    prices_h <- as.vector(price[h, , , ])
    prices_unique <- unique(prices_h)
    set.seed((config$seed %||% 1L) + h)
    km <- kmeans(
      x = prices_unique,
      centers = min(n_price, length(prices_unique)),
      iter.max = as.integer(config$kmeans_iter %||% 1000L),
      nstart = as.integer(config$kmeans_nstart %||% 10L)
    )
    centers <- as.vector(km$centers)
    price_centers[[h]] <- centers
    nearest <- vapply(prices_h, function(p) which.min(abs(centers - p)), integer(1L))
    price_index[h, , , ] <- array(nearest, dim = c(n_a, n_b, n_r))
  }

  list(
    H = H, n_price = n_price, hours = hours,
    action_labels = list(a = a_labels, b = b_labels, r = r_labels),
    action_counts = c(n_a, n_b, n_r), raw = x,
    arrays = list(price = price, profit1 = profit1, profit2 = profit2,
                  profitr = profitr, welfare = welfare,
                  price_index = price_index, price_centers = price_centers)
  )
}

lambda_values_from_config <- function(config) {
  # Fixed-lambda experiments have a single heuristic weight. Lambda-learning
  # experiments add lambda as a learned discrete choice at hour 1.
  if (isTRUE(config$lambda_learning)) {
    as.numeric(config$lambda_set %||% c(0, 3000, 6000, 9000, 12000, 15000))
  } else {
    as.numeric(config$info_lambda %||% 0)
  }
}

make_q_array <- function(H, n_prev, n_price, n_levels, n_lambda, n_actions,
                         init = "random", terminal_mode = "zero") {
  # Q[h, previous_action, previous_price, current_level, lambda, action].
  # The legacy H+1 layer remains zero; day-end updates now return directly to
  # the next day's hour-1 initial state instead of using this terminal layer.
  dims <- c(H + 1L, n_prev, n_price, n_levels, n_lambda, n_actions)
  if (identical(init, "zero")) {
    q <- array(0, dim = dims)
  } else {
    q <- array(runif(prod(dims)), dim = dims)
  }
  if (identical(terminal_mode, "zero")) q[H + 1L, , , , , ] <- 0
  q
}

make_q_tables <- function(config, market, lambda_values) {
  specs <- agent_specs(config, market$action_counts)
  terminal_mode <- config$terminal_mode %||% "zero"
  n_lambda <- length(lambda_values)
  list(
    a = make_q_array(market$H, specs$a$n_actions, market$n_price,
                     level_count(specs$a$L, specs$a$step), n_lambda, specs$a$n_actions,
                     specs$a$init, terminal_mode),
    b = make_q_array(market$H, specs$b$n_actions, market$n_price,
                     level_count(specs$b$L, specs$b$step), n_lambda, specs$b$n_actions,
                     specs$b$init, terminal_mode),
    r = make_q_array(market$H, specs$r$n_actions, market$n_price,
                     level_count(specs$r$L, specs$r$step), n_lambda, specs$r$n_actions,
                     specs$r$init, terminal_mode)
  )
}

q_array_strides <- function(q_agent) {
  # R arrays are column-major. These strides map a 6-dimensional Q coordinate
  # to a single linear index without constructing matrix(cell, nrow = 1).
  d <- dim(q_agent)
  c(1, cumprod(d)[seq_len(length(d) - 1L)])
}

q_index6 <- function(i1, i2, i3, i4, i5, i6, strides) {
  # Linear index for Q[i1, i2, i3, i4, i5, i6]. The function is vectorized in
  # any argument that is a vector, which is useful for updating many actions.
  1 + (i1 - 1) * strides[[1L]] +
    (i2 - 1) * strides[[2L]] +
    (i3 - 1) * strides[[3L]] +
    (i4 - 1) * strides[[4L]] +
    (i5 - 1) * strides[[5L]] +
    (i6 - 1) * strides[[6L]]
}

initial_levels_from_config <- function(config, specs) {
  # Four initial inventory states used in the formal design:
  # empty, half, full, and asymmetric.
  init_state <- config$init_state %||% "empty"
  if (identical(init_state, "empty")) {
    levels <- list(a = 0, b = 0, r = 0)
  } else if (identical(init_state, "half")) {
    levels <- list(a = 0.5 * specs$a$L, b = 0.5 * specs$b$L, r = 0.5 * specs$r$L)
  } else if (identical(init_state, "full")) {
    levels <- list(a = specs$a$L, b = specs$b$L, r = specs$r$L)
  } else if (identical(init_state, "asym")) {
    levels <- list(a = 0, b = 0.5 * specs$b$L, r = specs$r$L)
  } else {
    stop(sprintf("Unknown init_state: %s", init_state))
  }
  levels
}

initial_state <- function(specs, market, config) {
  # State at the beginning of every daily episode. Previous action is idle;
  # previous price is the price generated by all agents choosing idle at hour 1.
  zero_a <- zero_action_index(specs$a$n_actions, specs$a$step)
  zero_b <- zero_action_index(specs$b$n_actions, specs$b$step)
  zero_r <- zero_action_index(specs$r$n_actions, specs$r$step)
  p0 <- market$arrays$price_index[1L, zero_a, zero_b, zero_r]
  levels <- initial_levels_from_config(config, specs)
  list(
    prev_actions = c(a = zero_a, b = zero_b, r = zero_r),
    price_idx = as.integer(p0),
    levels = levels,
    level_idx = c(
      a = level_index(levels$a, specs$a$step, specs$a$L),
      b = level_index(levels$b, specs$b$step, specs$b$L),
      r = level_index(levels$r, specs$r$step, specs$r$L)
    ),
    prev_fracs = list(a = 0, b = 0, r = 0)
  )
}

heuristic_enabled <- function(config, h) {
  # Previous-action information is not available at the first hour of the day.
  mode <- config$info_mode %||% "none"
  if (identical(mode, "none")) return(FALSE)
  if (identical(mode, "prev_action_heuristic") && h == 1L) return(FALSE)
  TRUE
}

heuristic_z <- function(agent_name, action_fracs, prev_fracs, levels, specs, config, h) {
  # Public-information heuristic before multiplying by lambda.
  # The returned vector has one entry per current action.
  mode <- config$info_mode %||% "none"
  if (!heuristic_enabled(config, h)) return(rep(0, length(action_fracs)))

  eta <- as.numeric(config$info_eta %||% 1)
  other_names <- switch(
    agent_name,
    a = c("b", "r"),
    b = c("a", "r"),
    r = c("a", "b"),
    stop(sprintf("Unknown agent_name: %s", agent_name))
  )
  s_opp <- 0
  for (nm in other_names) {
    if (identical(mode, "prev_action_heuristic")) {
      # Positive previous action means previous discharge. The public signal is interpreted
      # as lower current residual discharge capacity, hence lower supply pressure.
      s_j <- -eta * prev_fracs[[nm]]
    } else if (identical(mode, "current_level_heuristic")) {
      # Current level before choosing the action. High level means high potential supply.
      s_j <- eta * (2 * (levels[[nm]] / specs[[nm]]$L) - 1)
    } else {
      stop(sprintf("Unknown info_mode: %s", mode))
    }
    s_opp <- s_opp + s_j / length(other_names)
  }
  scaled_sd <- abs(s_opp) * specs[[agent_name]]$action_sd
  if (!is.finite(scaled_sd) || scaled_sd < 1e-12) return(rep(0, length(action_fracs)))
  -sign(s_opp) * specs[[agent_name]]$action_z
}

score_for_lambda <- function(q_values, lambda_value, agent_name, action_fracs,
                             prev_fracs, levels, specs, config, h) {
  # Action score = learned Q value + lambda * public-information heuristic.
  q_values + lambda_value * heuristic_z(agent_name, action_fracs, prev_fracs, levels, specs, config, h)
}

choose_action_fixed_lambda <- function(q_values, lambda_value, agent_name, action_fracs,
                                       prev_fracs, levels, specs, config, iter, h,
                                       explore_prob = NULL) {
  # With fixed lambda, the agent chooses among actions only.
  # Exploration probability follows the original exp(-temp * iter) schedule.
  score <- score_for_lambda(q_values, lambda_value, agent_name, action_fracs, prev_fracs, levels, specs, config, h)
  optimal <- which.max(score)
  selected <- optimal
  if (is.null(explore_prob)) explore_prob <- exp(-specs[[agent_name]]$temp * iter)
  if (runif(1L) < explore_prob && length(q_values) > 1L) {
    selected <- sample_excluding(length(q_values), optimal)
  }
  as.integer(selected)
}

choose_lambda_action_pair <- function(q_matrix_lambda_action, lambda_values, agent_name, action_fracs,
                                      prev_fracs, levels, specs, config, iter, h,
                                      explore_prob = NULL) {
  # In lambda-learning runs, hour 1 chooses a pair (lambda, action) from the
  # Cartesian product of lambda grid and action grid. Later hours keep the
  # chosen lambda and choose actions conditional on it.
  heuristic <- heuristic_z(agent_name, action_fracs, prev_fracs, levels, specs, config, h)
  score_mat <- q_matrix_lambda_action + outer(lambda_values, heuristic)
  score_vec <- as.vector(t(score_mat))
  optimal_vec <- which.max(score_vec)
  selected_vec <- optimal_vec
  if (is.null(explore_prob)) explore_prob <- exp(-specs[[agent_name]]$temp * iter)
  if (runif(1L) < explore_prob && length(score_vec) > 1L) {
    selected_vec <- sample_excluding(length(score_vec), optimal_vec)
  }
  n_actions <- ncol(score_mat)
  li <- ((selected_vec - 1L) %/% n_actions) + 1L
  ai <- ((selected_vec - 1L) %% n_actions) + 1L
  c(lambda_idx = as.integer(li), action_idx = as.integer(ai))
}

update_level <- function(level, action_idx, step, L) {
  # Inventory transition. A positive action discharges, so the stored level
  # falls. A violation clips the level to the physical boundary and is later
  # penalized in Q.
  frac <- (action_idx - 1) * step - 1
  new_level <- level - frac
  violation <- 0L
  if (new_level > L) {
    new_level <- L; violation <- 1L
  } else if (new_level < 0) {
    new_level <- 0; violation <- -1L
  }
  list(level = new_level, index = level_index(new_level, step, L), violation = violation)
}

counterfactual_updates <- function(q_agent, strides, h, prev_action, old_price_idx, next_price_idx,
                                   level_idx, lambda_idx, current_level, chosen_action,
                                   actual_price, specs_i, alpha, delta, config, fracs,
                                   H, reset_prev_action, reset_price_idx, reset_level_idx) {
  # Compute optional counterfactual updates for one agent at one hour.
  #
  # Important equivalence point:
  #   The old implementation directly modified q_agent inside this function and
  #   returned the full Q array. This version computes exactly the same target
  #   cells and values, but returns only (idx, value). The caller then writes
  #   q[idx] <- value. This avoids copying a large Q array on every call.
  #
  # Modes:
  #   none                 -> no extra update.
  #   penalty_only         -> propagate infeasible-boundary penalties.
  #   monotone_signaware   -> penalty propagation plus sign-aware monotone
  #                           counterfactual bound updates.
  mode <- config$counterfactual_mode %||% "none"
  if (identical(mode, "none")) return(list(idx = numeric(0), value = numeric(0)))

  actions <- seq_len(specs_i$n_actions)
  candidates <- actions[actions != chosen_action]
  if (length(candidates) == 0L) return(list(idx = numeric(0), value = numeric(0)))

  chosen_frac <- fracs[[chosen_action]]
  cand_fracs <- fracs[candidates]
  raw_levels <- current_level - cand_fracs
  violations <- integer(length(candidates))
  violations[raw_levels > specs_i$L] <- 1L
  violations[raw_levels < 0] <- -1L

  idx_out <- numeric(0)
  value_out <- numeric(0)

  same_side <- sign(cand_fracs) == sign(chosen_frac) & abs(cand_fracs) >= abs(chosen_frac)
  penalty_mask <- violations != 0L & same_side
  if (any(penalty_mask)) {
    # If an action with the same sign and at least the same magnitude violates
    # the physical inventory boundary, assign the same penalty to those more
    # extreme infeasible actions.
    penalty_actions <- candidates[penalty_mask]
    idx_out <- c(
      idx_out,
      q_index6(h, prev_action, old_price_idx, level_idx, lambda_idx, penalty_actions, strides)
    )
    value_out <- c(value_out, rep(specs_i$penalty, length(penalty_actions)))
  }

  if (!identical(mode, "monotone_signaware")) {
    return(list(idx = idx_out, value = value_out))
  }

  ok <- which(violations == 0L)
  if (length(ok) == 0L) {
    return(list(idx = idx_out, value = value_out))
  }

  clamped_levels <- raw_levels[ok]
  next_level_idx <- pmax(
    1L,
    pmin(level_count(specs_i$L, specs_i$step), as.integer(round(clamped_levels / specs_i$step)) + 1L)
  )
  ok_actions <- candidates[ok]
  ok_fracs <- cand_fracs[ok]

  for (k in seq_along(ok_actions)) {
    # For feasible counterfactual actions, reuse the realized price as the
    # counterfactual bound. Within a day, continuation uses the state implied by
    # the alternative action; after hour 24, it uses the next day's initial state.
    a2 <- ok_actions[[k]]
    current_idx <- q_index6(h, prev_action, old_price_idx, level_idx, lambda_idx, a2, strides)
    if (h == H) {
      # A completed 24-hour day returns to the next day's initial state.
      # All lambda choices are available again at hour 1.
      future <- max(q_agent[1L, reset_prev_action, reset_price_idx, reset_level_idx, , ])
    } else {
      future_idx <- q_index6(
        h + 1L, a2, next_price_idx, next_level_idx[[k]], lambda_idx, actions, strides
      )
      future <- max(q_agent[future_idx])
    }
    cf_profit <- actual_price * ok_fracs[[k]] * specs_i$W
    target <- cf_profit + delta * future
    old <- q_agent[[current_idx]]
    # Sign-aware monotone bound:
    # If action supply increases, true price weakly falls. For positive volume,
    # current-price profit is an upper bound; for negative volume it is a lower
    # bound. The direction reverses when action supply decreases.
    more_supply <- ok_fracs[[k]] > chosen_frac
    positive_volume <- ok_fracs[[k]] >= 0
    upper_bound <- (more_supply && positive_volume) || (!more_supply && !positive_volume)
    should_update <- (upper_bound && old > target) || (!upper_bound && old < target)
    if (should_update) {
      idx_out <- c(idx_out, current_idx)
      value_out <- c(value_out, (1 - alpha) * old + alpha * target)
    }
  }
  list(idx = idx_out, value = value_out)
}

calibration_values <- function(market) {
  # Scale erreur by typical absolute profit magnitudes so convergence is
  # comparable across agents with different payoff scales.
  c(
    a = mean(abs(market$raw$profit1)),
    b = mean(abs(market$raw$profit2)),
    r = mean(abs(market$raw$profitr))
  )
}

standardized_erreur <- function(q, q_memory, market, calibration) {
  # Convergence diagnostic: average absolute Q-table change since last check,
  # normalized by agent-specific payoff scale and number of hours.
  H <- market$H
  err <- numeric(3L); names(err) <- c("a", "b", "r")
  for (nm in c("a", "b", "r")) {
    # Form the difference once, then retain the original hour-by-hour mean order.
    # This is numerically identical to slicing and subtracting the Q arrays 24
    # separate times, while avoiding repeated large temporary allocations.
    difference <- abs(q[[nm]] - q_memory[[nm]])
    dim(difference) <- c(H + 1L, length(difference) / (H + 1L))
    err[[nm]] <- sum(vapply(
      seq_len(H),
      function(h) mean(difference[h, ]),
      numeric(1L)
    ))
  }
  mean(c(
    err[["a"]] / (calibration[["a"]] * H),
    err[["b"]] / (calibration[["b"]] * H),
    err[["r"]] / (calibration[["r"]] * H)
  ))
}

simulate_policy_fast <- function(q_tables, market, config, lambda_values) {
  # Greedy policy evaluation used for summary tables and plots.
  # iter = Inf removes exploration while keeping the same action scoring code.
  specs <- agent_specs(config, market$action_counts)
  st <- initial_state(specs, market, config)
  H <- market$H
  gains <- c(a = 0, b = 0, r = 0)
  welfare <- 0
  action_idx_path <- matrix(NA_integer_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  action_frac_path <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  levels_before <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  levels_after <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  prices <- numeric(H)
  profits <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  violations_table <- matrix(0L, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  lambda_idx <- c(a = 1L, b = 1L, r = 1L)
  lambda_values_chosen <- c(a = lambda_values[[1L]], b = lambda_values[[1L]], r = lambda_values[[1L]])

  action_fracs <- list(
    a = action_fractions(specs$a$n_actions, specs$a$step),
    b = action_fractions(specs$b$n_actions, specs$b$step),
    r = action_fractions(specs$r$n_actions, specs$r$step)
  )

  for (h in seq_len(H)) {
    chosen <- integer(3L); names(chosen) <- c("a", "b", "r")
    for (nm in c("a", "b", "r")) {
      if (isTRUE(config$lambda_learning) && h == 1L) {
        # At hour 1, lambda-learning agents select both lambda and action.
        qmat <- q_tables[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], , , drop = FALSE]
        qmat <- matrix(qmat, nrow = length(lambda_values), byrow = FALSE)
        pair <- choose_lambda_action_pair(qmat, lambda_values, nm, action_fracs[[nm]], st$prev_fracs, st$levels, specs, config, iter = Inf, h = h)
        lambda_idx[[nm]] <- pair[["lambda_idx"]]
        lambda_values_chosen[[nm]] <- lambda_values[[lambda_idx[[nm]]]]
        chosen[[nm]] <- pair[["action_idx"]]
      } else {
        # At later hours, lambda is fixed for the day and only action is chosen.
        qv <- q_tables[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], lambda_idx[[nm]], ]
        chosen[[nm]] <- choose_action_fixed_lambda(qv, lambda_values_chosen[[nm]], nm, action_fracs[[nm]],
                                                   st$prev_fracs, st$levels, specs, config, iter = Inf, h = h)
      }
    }
    action_idx_path[h, ] <- chosen
    for (nm in c("a", "b", "r")) {
      action_frac_path[h, nm] <- action_fracs[[nm]][[chosen[[nm]]]]
      levels_before[h, nm] <- st$levels[[nm]]
    }

    arr <- market$arrays
    prof <- c(
      a = arr$profit1[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]],
      b = arr$profit2[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]],
      r = arr$profitr[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]]
    )
    price_realized <- arr$price[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]]
    price_new_idx <- arr$price_index[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]]
    welfare <- welfare + arr$welfare[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]]

    for (nm in c("a", "b", "r")) {
      upd <- update_level(st$levels[[nm]], chosen[[nm]], specs[[nm]]$step, specs[[nm]]$L)
      if (upd$violation != 0L) prof[[nm]] <- 0
      violations_table[h, nm] <- upd$violation
      st$levels[[nm]] <- upd$level
      st$level_idx[[nm]] <- upd$index
      levels_after[h, nm] <- upd$level
      st$prev_fracs[[nm]] <- action_fracs[[nm]][[chosen[[nm]]]]
      st$prev_actions[[nm]] <- chosen[[nm]]
    }
    st$price_idx <- price_new_idx
    gains <- gains + prof
    prices[h] <- price_realized
    profits[h, ] <- prof
  }

  hourly <- data.frame(
    hour = seq_len(H),
    action_idx_A = action_idx_path[, "a"], action_idx_B = action_idx_path[, "b"], action_idx_R = action_idx_path[, "r"],
    action_frac_A = action_frac_path[, "a"], action_frac_B = action_frac_path[, "b"], action_frac_R = action_frac_path[, "r"],
    action_label_A = action_label_from_frac(action_frac_path[, "a"]),
    action_label_B = action_label_from_frac(action_frac_path[, "b"]),
    action_label_R = action_label_from_frac(action_frac_path[, "r"]),
    level_A_before = levels_before[, "a"], level_B_before = levels_before[, "b"], level_R_before = levels_before[, "r"],
    level_A_after = levels_after[, "a"], level_B_after = levels_after[, "b"], level_R_after = levels_after[, "r"],
    price = prices,
    profit_A = profits[, "a"], profit_B = profits[, "b"], profit_R = profits[, "r"],
    total_profit = rowSums(profits),
    violate_A = violations_table[, "a"], violate_B = violations_table[, "b"], violate_R = violations_table[, "r"],
    lambda_A = lambda_values_chosen[["a"]], lambda_B = lambda_values_chosen[["b"]], lambda_R = lambda_values_chosen[["r"]]
  )

  list(gains = gains, total_profit = sum(gains), welfare = welfare,
       hourly_policy = hourly, lambda_values = lambda_values_chosen)
}

read_benchmark_lines <- function(config) {
  # Optional benchmark lines used only for plotting and comparison tables.
  # Missing benchmark files do not stop a run.
  file <- config$benchmark_lines_file %||% file.path(dirname(config$actions_file), "benchmarks", "benchmark_lines_by_state.csv")
  init_state <- config$init_state %||% "empty"
  out <- c(PPC = NA_real_, Cournot = NA_real_, Cartel = NA_real_)
  if (!file.exists(file)) return(out)
  x <- tryCatch(read.csv(file, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(x) || !("init_state" %in% names(x))) return(out)
  row <- x[x$init_state == init_state, , drop = FALSE]
  if (nrow(row) == 0L) return(out)
  get_num <- function(nm) {
    if (!(nm %in% names(row))) return(NA_real_)
    suppressWarnings(as.numeric(row[[nm]][1L]))
  }
  c(PPC = get_num("PPC"), Cournot = get_num("Cournot"), Cartel = get_num("Cartel"))
}

profit_ylim_from_benchmark <- function(config, benchmark_lines) {
  # State-specific profit window. Width is 400,000; upper bound is Cartel + 50,000.
  # This keeps Cartel close to the top while allowing different states to have shifted windows.
  if (!is.null(config$plot_profit_ylim) && length(config$plot_profit_ylim) == 2L &&
      all(is.finite(as.numeric(config$plot_profit_ylim)))) {
    return(as.numeric(config$plot_profit_ylim))
  }
  cartel <- suppressWarnings(as.numeric(benchmark_lines[["Cartel"]]))
  if (is.finite(cartel)) {
    upper <- ceiling((cartel + 50000) / 10000) * 10000
    lower <- upper - 400000
    return(c(lower, upper))
  }
  c(-200000, 200000)
}

plot_profit_path <- function(summary, file, title, ylim, benchmark_lines = NULL) {
  png(file, width = 1400, height = 900, res = 140)
  on.exit(dev.off(), add = TRUE)
  plot(summary$iter, summary$total_profit, type = "l", lwd = 2,
       xlab = "Iteration", ylab = "Total profit", main = title,
       xaxt = "n", ylim = ylim)
  ticks <- pretty(summary$iter, n = 5)
  ticks <- ticks[ticks >= min(summary$iter) & ticks <= max(summary$iter)]
  axis(1, at = ticks, labels = format(ticks, scientific = FALSE, big.mark = ","))
  legend_names <- "Q-learning"
  legend_lty <- 1
  legend_lwd <- 2
  legend_col <- 1
  if (!is.null(benchmark_lines)) {
    b <- benchmark_lines[is.finite(benchmark_lines)]
    if (length(b) > 0L) {
      cols <- seq(2, length.out = length(b))
      i <- 1L
      for (nm in names(b)) {
        abline(h = b[[nm]], lty = 2, lwd = 2, col = cols[[i]])
        legend_names <- c(legend_names, nm)
        legend_lty <- c(legend_lty, 2)
        legend_lwd <- c(legend_lwd, 2)
        legend_col <- c(legend_col, cols[[i]])
        i <- i + 1L
      }
    }
  }
  legend("topleft", legend = legend_names, lty = legend_lty, lwd = legend_lwd, col = legend_col, bty = "n")
  grid()
}

plot_path_base <- function(x, y, file, title, ylab, ylim = NULL) {
  png(file, width = 1400, height = 900, res = 140)
  on.exit(dev.off(), add = TRUE)
  if (is.null(ylim)) ylim <- range(y, na.rm = TRUE)
  plot(x, y, type = "l", lwd = 2, xlab = "Iteration", ylab = ylab,
       main = title, xaxt = "n", ylim = ylim)
  ticks <- pretty(x, n = 5)
  ticks <- ticks[ticks >= min(x) & ticks <= max(x)]
  axis(1, at = ticks, labels = format(ticks, scientific = FALSE, big.mark = ","))
  grid()
}

plot_hourly_matrix <- function(hourly, cols, file, title, ylab, ylim = NULL) {
  png(file, width = 1400, height = 900, res = 140)
  on.exit(dev.off(), add = TRUE)
  mat <- as.matrix(hourly[, cols])
  if (is.null(ylim)) ylim <- range(mat, na.rm = TRUE)
  matplot(hourly$hour, mat, type = "l", lty = 1, lwd = 2, xlab = "Hour", ylab = ylab,
          main = title, ylim = ylim, xaxt = "n")
  axis(1, at = hourly$hour, labels = hourly$hour)
  legend("topright", legend = c("A", "B", "R"), lty = 1, lwd = 2, col = 1:3, bty = "n")
  grid()
}

write_latest_outputs <- function(result_state, suffix = "latest") {
  # Write human-readable artifacts: summary tables, hourly policy table, lambda
  # summaries, and figures. This is intentionally outside the inner learning
  # loop and runs only at save/plot milestones.
  out <- result_state$out_dirs
  config <- result_state$config
  run_id <- config$run_id
  summary <- result_state$summary
  lambda_share_over_time <- result_state$lambda_share_over_time

  write.csv(summary, file.path(out$tables, paste0("summary_", suffix, ".csv")), row.names = FALSE)
  if (nrow(lambda_share_over_time) > 0L) {
    write.csv(lambda_share_over_time, file.path(out$tables, paste0("lambda_share_over_time_", suffix, ".csv")), row.names = FALSE)
  }
  if (isTRUE(config$lambda_learning)) {
    lambda_summary <- lambda_summary_table(
      result_state$lambda_counts_total_by_agent,
      result_state$lambda_counts_last_window_by_agent,
      result_state$lambda_values
    )
    write.csv(lambda_summary, file.path(out$tables, paste0("lambda_learning_summary_", suffix, ".csv")), row.names = FALSE)
  }

  sim <- result_state$last_sim
  if (!is.null(sim)) {
    write.csv(sim$hourly_policy, file.path(out$tables, paste0("hourly_policy_table_", suffix, ".csv")), row.names = FALSE)
    plot_hourly_matrix(sim$hourly_policy, c("action_frac_A", "action_frac_B", "action_frac_R"),
                       file.path(out$figures, paste0(run_id, "_action_path_", suffix, ".png")),
                       paste0(run_id, " action path"), "Action fraction", ylim = c(-1, 1))
    Lmax <- max(config$L_a, config$L_b, config$L_r)
    plot_hourly_matrix(sim$hourly_policy, c("level_A_after", "level_B_after", "level_R_after"),
                       file.path(out$figures, paste0(run_id, "_level_path_", suffix, ".png")),
                       paste0(run_id, " level path"), "Level", ylim = c(0, Lmax))
    plot_path_base(sim$hourly_policy$hour, sim$hourly_policy$price,
                   file.path(out$figures, paste0(run_id, "_price_path_", suffix, ".png")),
                   paste0(run_id, " price path"), "Price")
  }

  if (nrow(summary) > 0L) {
    benchmark_lines <- read_benchmark_lines(config)
    write.csv(data.frame(benchmark = names(benchmark_lines), value = as.numeric(benchmark_lines)),
              file.path(out$tables, paste0("benchmark_lines_used_", suffix, ".csv")), row.names = FALSE)
    profit_ylim <- profit_ylim_from_benchmark(config, benchmark_lines)
    plot_profit_path(summary,
                     file.path(out$figures, paste0(run_id, "_profit_path_", suffix, ".png")),
                     paste0(run_id, " total profit"),
                     ylim = profit_ylim,
                     benchmark_lines = benchmark_lines)
    # Backup auto-scale figure for diagnosing trajectories outside the fixed state-specific window.
    auto_ylim <- range(c(summary$total_profit, benchmark_lines[is.finite(benchmark_lines)]), na.rm = TRUE)
    if (length(auto_ylim) == 2L && all(is.finite(auto_ylim)) && any(summary$total_profit < profit_ylim[1] | summary$total_profit > profit_ylim[2], na.rm = TRUE)) {
      pad <- max(1, diff(auto_ylim) * 0.05)
      plot_profit_path(summary,
                       file.path(out$figures, paste0(run_id, "_profit_path_", suffix, "_auto.png")),
                       paste0(run_id, " total profit auto scale"),
                       ylim = c(auto_ylim[1] - pad, auto_ylim[2] + pad),
                       benchmark_lines = benchmark_lines)
    }
    plot_path_base(summary$iter, summary$erreur,
                   file.path(out$figures, paste0(run_id, "_erreur_path_", suffix, ".png")),
                   paste0(run_id, " erreur"), "Standardized erreur")
  }

  if (nrow(lambda_share_over_time) > 0L) {
    png(file.path(out$figures, paste0(run_id, "_lambda_share_over_time_", suffix, ".png")), width = 1400, height = 900, res = 140)
    lambda_cols <- grep("^lambda_.*_share$", names(lambda_share_over_time), value = TRUE)
    matplot(lambda_share_over_time$iter, as.matrix(lambda_share_over_time[, lambda_cols]), type = "l", lty = 1, lwd = 2,
            xlab = "Iteration", ylab = "Share", main = paste0(run_id, " lambda share over time"), ylim = c(0, 1), xaxt = "n")
    ticks <- pretty(lambda_share_over_time$iter, n = 5)
    axis(1, at = ticks, labels = format(ticks, scientific = FALSE, big.mark = ","))
    legend("right", legend = gsub("lambda_|_share", "", lambda_cols), lty = 1, lwd = 2, col = seq_along(lambda_cols), bty = "n")
    grid()
    dev.off()
  }
}

lambda_summary_table <- function(lambda_counts_total_by_agent, lambda_counts_window_by_agent, lambda_values) {
  # Summarize which lambda values were chosen overall and in the most recent
  # reporting window. The final-window mode is the reported equilibrium lambda.
  agents <- rownames(lambda_counts_total_by_agent)
  out <- data.frame(agent = agents, equilibrium_lambda = NA_real_, modal_lambda_final_window = NA_real_)
  for (li in seq_along(lambda_values)) {
    out[[paste0("lambda_", lambda_values[[li]], "_share_total")]] <- NA_real_
    out[[paste0("lambda_", lambda_values[[li]], "_share_final_window")]] <- NA_real_
  }
  for (ai in seq_along(agents)) {
    total <- lambda_counts_total_by_agent[ai, ]
    final <- lambda_counts_window_by_agent[ai, ]
    out$equilibrium_lambda[ai] <- lambda_values[[which.max(final)]]
    out$modal_lambda_final_window[ai] <- lambda_values[[which.max(final)]]
    if (sum(total) > 0) {
      for (li in seq_along(lambda_values)) out[ai, paste0("lambda_", lambda_values[[li]], "_share_total")] <- total[[li]] / sum(total)
    }
    if (sum(final) > 0) {
      for (li in seq_along(lambda_values)) out[ai, paste0("lambda_", lambda_values[[li]], "_share_final_window")] <- final[[li]] / sum(final)
    }
  }
  out
}

setup_output_dirs <- function(config) {
  # Each config writes into outputs/<run_id>/ with separate subfolders for
  # reproducibility artifacts, tables, figures, checkpoints, and logs.
  out_root <- config$output_root %||% "outputs"
  run_id <- config$run_id %||% paste0("run_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  base <- file.path(out_root, run_id)
  dirs <- list(
    base = base,
    config = file.path(base, "config"),
    tables = file.path(base, "tables"),
    figures = file.path(base, "figures"),
    checkpoints = file.path(base, "checkpoints"),
    logs = file.path(base, "logs")
  )
  invisible(lapply(dirs, ensure_dir))
  dirs
}

run_learning_fast <- function(config) {
  # Main training entry point. It creates the market arrays and Q tables, then
  # runs repeated daily episodes. Each episode resets physical state according
  # to init_state, but Q tables persist and learn across episodes.
  set.seed(config$seed %||% 1L)
  config$lambda_learning <- parse_bool(config$lambda_learning %||% FALSE)
  config$resume <- parse_bool(config$resume %||% FALSE)
  delta <- as.numeric(config$delta %||% 0.9991585747)
  if (length(delta) != 1L || !is.finite(delta) || delta < 0 || delta >= 1) {
    stop("config$delta must be one finite number in [0, 1).")
  }
  config$delta <- delta
  lambda_values <- lambda_values_from_config(config)
  if (length(lambda_values) == 0L) stop("lambda_values cannot be empty.")

  market <- build_market(config)
  specs <- agent_specs(config, market$action_counts)
  q <- make_q_tables(config, market, lambda_values)
  q_memory <- q
  calibration <- calibration_values(market)

  out_dirs <- setup_output_dirs(config)
  run_id <- config$run_id
  log_file <- file.path(out_dirs$logs, "run_log.txt")
  cat(sprintf("run_id=%s\nstart_time=%s\n", run_id, as.character(Sys.time())), file = log_file, append = FALSE)
  cat(sprintf("config_file=%s\n", config$config_file %||% "NA"), file = log_file, append = TRUE)
  saveRDS(config, file.path(out_dirs$config, "config.rds"))

  compteur_lim <- as.integer(config$iterations %||% 10000L)
  summary_every <- as.integer(config$summary_every %||% 1000L)
  check_every <- as.integer(config$check_every %||% summary_every)
  save_every <- as.integer(config$save_every %||% summary_every)
  plot_every <- as.integer(config$plot_every %||% summary_every)
  # Convergence / stopping rule for formal runs:
  # 1) 1,500,000 iterations is a hard milestone and cannot be stopped before.
  # 2) After the milestone, early stopping is allowed only if erreur remains below
  #    convergence_tol for convergence_patience consecutive iterations.
  early_stop <- parse_bool(config$early_stop %||% FALSE)
  convergence_tol <- as.numeric(config$convergence_tol %||% (config$tolerance %||% 0))
  min_iterations_before_stop <- as.integer(config$min_iterations_before_stop %||% 1500000L)
  convergence_patience <- as.integer(config$convergence_patience %||% 0L)
  consecutive_below_tol_iters <- 0L
  stopped_by_convergence <- FALSE
  milestone_iterations <- as.integer(config$milestone_iterations %||% c(1500000L, 3000000L, 5000000L))
  milestone_iterations <- milestone_iterations[milestone_iterations <= compteur_lim]
  cat(sprintf("early_stop=%s\nconvergence_tol=%s\nmin_iterations_before_stop=%s\nconvergence_patience=%s\n",
              early_stop, convergence_tol, min_iterations_before_stop, convergence_patience),
      file = log_file, append = TRUE)

  action_fracs <- list(
    # Precompute action fractions once. This avoids recreating the same vector
    # in every hour/agent update and also fixes the interpretation of action
    # indices throughout the run.
    a = action_fractions(specs$a$n_actions, specs$a$step),
    b = action_fractions(specs$b$n_actions, specs$b$step),
    r = action_fractions(specs$r$n_actions, specs$r$step)
  )

  summary <- data.frame(
    iter = integer(0), elapsed_sec = numeric(0), erreur = numeric(0),
    gain_A = numeric(0), gain_B = numeric(0), gain_R = numeric(0),
    total_profit = numeric(0), welfare = numeric(0), price_mean = numeric(0),
    price_min = numeric(0), price_max = numeric(0),
    violate_A_count = integer(0), violate_B_count = integer(0), violate_R_count = integer(0),
    consecutive_below_tol_iters = integer(0)
  )
  lambda_share_over_time <- data.frame()
  lambda_counts_total_by_agent <- matrix(0, nrow = 3L, ncol = length(lambda_values), dimnames = list(c("A", "B", "R"), as.character(lambda_values)))
  lambda_counts_window_by_agent <- lambda_counts_total_by_agent
  lambda_counts_last_window_by_agent <- lambda_counts_total_by_agent
  last_error <- NA_real_
  last_sim <- NULL
  start_iter <- 1L

  latest_ckpt <- file.path(out_dirs$checkpoints, "checkpoint_latest.rds")
  if (isTRUE(config$resume) && file.exists(latest_ckpt)) {
    # Resume restores Q tables, diagnostics, lambda counters, and random seed.
    # This makes interrupted long runs continue from the exact same state.
    ck <- readRDS(latest_ckpt)
    q <- ck$q; q_memory <- ck$q_memory; summary <- ck$summary
    lambda_share_over_time <- ck$lambda_share_over_time
    lambda_counts_total_by_agent <- ck$lambda_counts_total_by_agent
    lambda_counts_window_by_agent <- ck$lambda_counts_window_by_agent
    lambda_counts_last_window_by_agent <- ck$lambda_counts_last_window_by_agent %||% lambda_counts_window_by_agent
    last_error <- ck$last_error
    consecutive_below_tol_iters <- ck$consecutive_below_tol_iters %||% 0L
    if (!is.null(ck$random_seed)) .Random.seed <<- ck$random_seed
    start_iter <- as.integer(ck$iter_completed) + 1L
    cat(sprintf("resume_from_iter=%s\n", ck$iter_completed), file = log_file, append = TRUE)
  }

  q_strides <- lapply(q, q_array_strides)
  start_time <- proc.time()[["elapsed"]]

  for (iter in seq(from = start_iter, to = compteur_lim)) {
    # One iteration is one 24-hour daily episode.
    st <- initial_state(specs, market, config)
    day_start <- st
    lambda_idx <- c(a = 1L, b = 1L, r = 1L)
    lambda_chosen <- c(a = lambda_values[[1L]], b = lambda_values[[1L]], r = lambda_values[[1L]])
    explore_prob <- c(
      a = exp(-specs$a$temp * iter),
      b = exp(-specs$b$temp * iter),
      r = exp(-specs$r$temp * iter)
    )

    for (h in seq_len(market$H)) {
      chosen <- integer(3L); names(chosen) <- c("a", "b", "r")

      for (nm in c("a", "b", "r")) {
        # Step 1: choose action, and possibly choose lambda at hour 1.
        if (isTRUE(config$lambda_learning) && h == 1L) {
          qmat <- q[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], , , drop = FALSE]
          qmat <- matrix(qmat, nrow = length(lambda_values), byrow = FALSE)
          pair <- choose_lambda_action_pair(qmat, lambda_values, nm, action_fracs[[nm]], st$prev_fracs,
                                            st$levels, specs, config, iter, h, explore_prob[[nm]])
          lambda_idx[[nm]] <- pair[["lambda_idx"]]
          lambda_chosen[[nm]] <- lambda_values[[lambda_idx[[nm]]]]
          chosen[[nm]] <- pair[["action_idx"]]
        } else {
          qv <- q[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], lambda_idx[[nm]], ]
          chosen[[nm]] <- choose_action_fixed_lambda(qv, lambda_chosen[[nm]], nm, action_fracs[[nm]],
                                                     st$prev_fracs, st$levels, specs, config, iter, h,
                                                     explore_prob[[nm]])
        }
      }

      if (isTRUE(config$lambda_learning) && h == 1L) {
        # Count selected lambdas for final reporting. Counts are not used to
        # update Q; they are diagnostics only.
        lambda_counts_total_by_agent["A", lambda_idx[["a"]]] <- lambda_counts_total_by_agent["A", lambda_idx[["a"]]] + 1
        lambda_counts_total_by_agent["B", lambda_idx[["b"]]] <- lambda_counts_total_by_agent["B", lambda_idx[["b"]]] + 1
        lambda_counts_total_by_agent["R", lambda_idx[["r"]]] <- lambda_counts_total_by_agent["R", lambda_idx[["r"]]] + 1
        lambda_counts_window_by_agent["A", lambda_idx[["a"]]] <- lambda_counts_window_by_agent["A", lambda_idx[["a"]]] + 1
        lambda_counts_window_by_agent["B", lambda_idx[["b"]]] <- lambda_counts_window_by_agent["B", lambda_idx[["b"]]] + 1
        lambda_counts_window_by_agent["R", lambda_idx[["r"]]] <- lambda_counts_window_by_agent["R", lambda_idx[["r"]]] + 1
      }

      arr <- market$arrays
      # Step 2: realize payoffs and price from the market payoff arrays.
      prof <- c(
        a = arr$profit1[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]],
        b = arr$profit2[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]],
        r = arr$profitr[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]]
      )
      price_realized <- arr$price[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]]
      price_new_idx <- arr$price_index[h, chosen[["a"]], chosen[["b"]], chosen[["r"]]]

      upd <- list(); violations <- integer(3L); names(violations) <- c("a", "b", "r")
      old_level <- st$levels; old_level_idx <- st$level_idx; old_prev_actions <- st$prev_actions
      old_price_idx <- st$price_idx

      for (nm in c("a", "b", "r")) {
        # Step 3: compute next inventory states before writing Q updates.
        upd[[nm]] <- update_level(st$levels[[nm]], chosen[[nm]], specs[[nm]]$step, specs[[nm]]$L)
        violations[[nm]] <- upd[[nm]]$violation
      }

      for (nm in c("a", "b", "r")) {
        # Step 4: standard Q update for the realized action.
        if (h == market$H) {
          # The state after hour 24 is the same as the next day's initial state.
          # At hour 1, endogenous-lambda runs may choose any lambda again.
          future <- max(q[[nm]][
            1L, day_start$prev_actions[[nm]], day_start$price_idx,
            day_start$level_idx[[nm]], ,
          ])
        } else {
          future <- max(q[[nm]][h + 1L, chosen[[nm]], price_new_idx, upd[[nm]]$index, lambda_idx[[nm]], ])
        }
        cell_idx <- q_index6(
          h, old_prev_actions[[nm]], old_price_idx, old_level_idx[[nm]],
          lambda_idx[[nm]], chosen[[nm]], q_strides[[nm]]
        )
        old_q <- q[[nm]][[cell_idx]]
        new_q <- (1 - specs[[nm]]$alpha) * old_q + specs[[nm]]$alpha * (prof[[nm]] + delta * future)
        if (violations[[nm]] != 0L) new_q <- specs[[nm]]$penalty
        q[[nm]][[cell_idx]] <- new_q

        if (all(violations == 0L) || identical(config$counterfactual_mode %||% "none", "penalty_only")) {
          # Step 5: optional counterfactual update. The helper returns only the
          # cells that should change, then this line writes those values in one
          # small indexed assignment.
          cf <- counterfactual_updates(
            q[[nm]], q_strides[[nm]], h, old_prev_actions[[nm]], old_price_idx, price_new_idx,
            old_level_idx[[nm]], lambda_idx[[nm]], old_level[[nm]], chosen[[nm]],
            price_realized, specs[[nm]], specs[[nm]]$alpha, delta, config, action_fracs[[nm]],
            market$H, day_start$prev_actions[[nm]], day_start$price_idx,
            day_start$level_idx[[nm]]
          )
          if (length(cf$idx) > 0L) q[[nm]][cf$idx] <- cf$value
        }
      }

      for (nm in c("a", "b", "r")) {
        # Step 6: advance the observed state used by the next hour.
        st$levels[[nm]] <- upd[[nm]]$level
        st$level_idx[[nm]] <- upd[[nm]]$index
        st$prev_actions[[nm]] <- chosen[[nm]]
        st$prev_fracs[[nm]] <- action_fracs[[nm]][[chosen[[nm]]]]
      }
      st$price_idx <- price_new_idx
    }

    if (iter %% check_every == 0L) {
      # Check convergence by comparing Q to its snapshot at the previous check.
      last_error <- standardized_erreur(q, q_memory, market, calibration)
      q_memory <- q
      if (early_stop && convergence_tol > 0 && is.finite(last_error) && last_error < convergence_tol) {
        consecutive_below_tol_iters <- consecutive_below_tol_iters + check_every
      } else {
        consecutive_below_tol_iters <- 0L
      }
    }

    if (iter %% summary_every == 0L || iter == compteur_lim) {
      # Evaluate the greedy policy and append a compact summary row.
      sim <- simulate_policy_fast(q, market, config, lambda_values)
      last_sim <- sim
      hp <- sim$hourly_policy
      summary[nrow(summary) + 1L, ] <- list(
        iter = iter,
        elapsed_sec = proc.time()[["elapsed"]] - start_time,
        erreur = last_error,
        gain_A = sim$gains[["a"]], gain_B = sim$gains[["b"]], gain_R = sim$gains[["r"]],
        total_profit = sim$total_profit, welfare = sim$welfare,
        price_mean = mean(hp$price), price_min = min(hp$price), price_max = max(hp$price),
        violate_A_count = sum(hp$violate_A != 0), violate_B_count = sum(hp$violate_B != 0), violate_R_count = sum(hp$violate_R != 0),
        consecutive_below_tol_iters = consecutive_below_tol_iters
      )

      if (isTRUE(config$lambda_learning)) {
        # Lambda shares are reported over the most recent summary window.
        total_window <- sum(lambda_counts_window_by_agent)
        row <- data.frame(iter = iter)
        for (li in seq_along(lambda_values)) {
          row[[paste0("lambda_", lambda_values[[li]], "_share")]] <- if (total_window > 0) sum(lambda_counts_window_by_agent[, li]) / total_window else NA_real_
        }
        for (ag in rownames(lambda_counts_window_by_agent)) {
          for (li in seq_along(lambda_values)) {
            row[[paste0("lambda_", lambda_values[[li]], "_share_", ag)]] <- if (sum(lambda_counts_window_by_agent[ag, ]) > 0) lambda_counts_window_by_agent[ag, li] / sum(lambda_counts_window_by_agent[ag, ]) else NA_real_
          }
        }
        lambda_share_over_time <- rbind(lambda_share_over_time, row)
        lambda_counts_last_window_by_agent <- lambda_counts_window_by_agent
        lambda_counts_window_by_agent[] <- 0
      }

      message(sprintf("iter=%s elapsed=%.2fs profit=%.2f erreur=%s below_tol_iters=%s", format(iter, scientific = FALSE),
                      tail(summary$elapsed_sec, 1L), sim$total_profit,
                      ifelse(is.na(last_error), "NA", sprintf("%.6g", last_error)),
                      consecutive_below_tol_iters))
      cat(sprintf("iter=%s elapsed=%.2fs profit=%.2f erreur=%s below_tol_iters=%s\n", format(iter, scientific = FALSE),
                  tail(summary$elapsed_sec, 1L), sim$total_profit,
                  ifelse(is.na(last_error), "NA", sprintf("%.6g", last_error)),
                  consecutive_below_tol_iters), file = log_file, append = TRUE)
    }

    if (iter %% save_every == 0L || iter == compteur_lim || iter %in% milestone_iterations) {
      # Save full state so long jobs can be resumed and milestone policies can
      # be inspected even if the run continues beyond the milestone.
      state <- list(config = config, q = q, q_memory = q_memory, summary = summary,
                    lambda_share_over_time = lambda_share_over_time,
                    lambda_counts_total_by_agent = lambda_counts_total_by_agent,
                    lambda_counts_window_by_agent = lambda_counts_window_by_agent,
                    lambda_counts_last_window_by_agent = lambda_counts_last_window_by_agent,
                    last_error = last_error, last_sim = last_sim,
                    consecutive_below_tol_iters = consecutive_below_tol_iters,
                    stopped_by_convergence = stopped_by_convergence,
                    iter_completed = iter, random_seed = .Random.seed,
                    out_dirs = out_dirs, lambda_values = lambda_values)
      save_rds_replace(
        state,
        file.path(out_dirs$checkpoints, "checkpoint_latest.rds"),
        compress = isTRUE(config$checkpoint_compress %||% FALSE)
      )
      if (iter %in% milestone_iterations) {
        suffix <- fmt_iter_suffix(iter)
        # The milestone state is byte-for-byte the latest checkpoint just
        # serialized above. Copy that file instead of serializing the same Q
        # tables a second time.
        copied <- file.copy(
          file.path(out_dirs$checkpoints, "checkpoint_latest.rds"),
          file.path(out_dirs$checkpoints, paste0("checkpoint_", suffix, ".rds")),
          overwrite = TRUE
        )
        if (!isTRUE(copied)) stop("Failed to copy milestone checkpoint.")
        write_latest_outputs(state, suffix = suffix)
      }
      if (iter %% plot_every == 0L || iter == compteur_lim) write_latest_outputs(state, suffix = "latest")
    }

    if (early_stop && convergence_tol > 0 && iter >= min_iterations_before_stop &&
        is.finite(last_error) && last_error < convergence_tol &&
        consecutive_below_tol_iters >= convergence_patience) {
      # Formal runs cannot stop before min_iterations_before_stop. After that,
      # they stop only after a stable window below the tolerance.
      stopped_by_convergence <- TRUE
      cat(sprintf("STOP_BY_CONVERGENCE iter=%s erreur=%s consecutive_below_tol_iters=%s\n",
                  iter, last_error, consecutive_below_tol_iters),
          file = log_file, append = TRUE)
      message(sprintf("STOP_BY_CONVERGENCE iter=%s erreur=%.6g consecutive_below_tol_iters=%s",
                      iter, last_error, consecutive_below_tol_iters))
      break
    }
  }

  final_iter <- if (exists("iter")) iter else 0L
  final_suffix <- fmt_iter_suffix(final_iter)
  final_state <- list(config = config, q = q, q_memory = q_memory, summary = summary,
                      lambda_share_over_time = lambda_share_over_time,
                      lambda_counts_total_by_agent = lambda_counts_total_by_agent,
                      lambda_counts_window_by_agent = lambda_counts_window_by_agent,
                      lambda_counts_last_window_by_agent = lambda_counts_last_window_by_agent,
                      last_error = last_error, last_sim = last_sim,
                      consecutive_below_tol_iters = consecutive_below_tol_iters,
                      stopped_by_convergence = stopped_by_convergence,
                      iter_completed = final_iter, random_seed = .Random.seed,
                      out_dirs = out_dirs, lambda_values = lambda_values)
  final_checkpoint <- file.path(out_dirs$checkpoints, "checkpoint_final.rds")
  if (!stopped_by_convergence && final_iter == compteur_lim && file.exists(latest_ckpt)) {
    # The natural final iteration was already saved as checkpoint_latest inside
    # the loop. Reuse those exact bytes instead of serializing the same large Q
    # state twice. Fall back to a regular copy where hard links are unavailable.
    if (file.exists(final_checkpoint)) unlink(final_checkpoint)
    linked <- file.link(latest_ckpt, final_checkpoint)
    if (!isTRUE(linked)) file.copy(latest_ckpt, final_checkpoint, overwrite = TRUE)
  } else {
    save_rds_replace(
      final_state,
      final_checkpoint,
      compress = isTRUE(config$checkpoint_compress %||% FALSE)
    )
  }
  write_latest_outputs(final_state, suffix = final_suffix)
  write_latest_outputs(final_state, suffix = "final")
  if (isTRUE(config$lambda_learning)) {
    lambda_summary <- lambda_summary_table(lambda_counts_total_by_agent, lambda_counts_last_window_by_agent, lambda_values)
    write.csv(lambda_summary, file.path(out_dirs$tables, paste0("lambda_learning_summary_", final_suffix, ".csv")), row.names = FALSE)
    write.csv(lambda_summary, file.path(out_dirs$tables, "lambda_learning_summary_final.csv"), row.names = FALSE)
  }
  cat(sprintf("end_time=%s\niterations_completed=%s\nlast_erreur=%s\nstopped_by_convergence=%s\nconsecutive_below_tol_iters=%s\n",
              as.character(Sys.time()), final_iter, last_error, stopped_by_convergence, consecutive_below_tol_iters),
      file = log_file, append = TRUE)
  invisible(final_state)
}

default_config <- function(root = ".") {
  # Defaults are intentionally conservative and match the formal package.
  # Generated config files override only the experimental dimensions.
  list(
    run_id = "test_run",
    actions_file = file.path(root, "input", "actions.csv"),
    benchmark_lines_file = file.path(root, "input", "benchmarks", "benchmark_lines_by_state.csv"),
    output_root = file.path(root, "outputs"),
    n_price = 12L,
    W_a = 3840, W_b = 3830, W_r = 3830,
    L_a = 10, L_b = 10, L_r = 10,
    step_a = 1 / 4, step_b = 1 / 4, step_r = 1 / 4,
    penalization_a = -10000000, penalization_b = -10000000, penalization_r = -10000000,
    alpha_a = 0.65, alpha_b = 0.65, alpha_r = 0.65,
    delta = 0.9991585747,
    checkpoint_compress = FALSE,
    temp_a = 0.000005, temp_b = 0.000005, temp_r = 0.000005,
    terminal_mode = "zero",
    iterations = 5000000L, summary_every = 1000L, check_every = 1000L,
    save_every = 10000L, plot_every = 50000L,
    milestone_iterations = c(1500000L, 3000000L, 5000000L),
    tolerance = 0,
    early_stop = TRUE,
    min_iterations_before_stop = 1500000L,
    convergence_tol = 0.0001,
    convergence_patience = 50000L,
    seed = 1L,
    init_a = "random", init_b = "random", init_r = "zero",
    init_state = "empty",
    info_mode = "none",
    info_lambda = 0,
    info_eta = 1,
    lambda_learning = FALSE,
    lambda_set = c(0, 3000, 6000, 9000, 12000, 15000),
    counterfactual_mode = "none",
    resume = FALSE,
    plot_profit_ylim = NULL
  )
}
