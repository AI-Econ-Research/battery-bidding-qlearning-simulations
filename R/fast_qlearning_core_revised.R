# Revised fast Q-learning kernel for storage-market experiments.
#
# This is the annotated fastcf version. It retains the original state and
# epsilon-style exploration structure while making terminal feasibility,
# boundary information, counterfactual ordering, and checkpoint compatibility
# explicit.
# Submitted actions remain the previous-action signal even when inventory is
# boundary-clipped. Prices, profits, welfare, and price-state transitions use
# the clipped physical execution. Realized boundary penalties are protected
# from later profit counterfactuals, hour 24 physically returns inventory to
# its start, and the Bellman continuation after hour 24 is zero.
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

TRANSITION_SEMANTICS_VERSION <- 10L

# Null-coalescing helper: use y only when x is NULL.
`%||%` <- function(x, y) if (is.null(x)) y else x

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

save_rds_replace <- function(object, path, compress = FALSE) {
  # Serialize to a temporary file, preserve the last readable checkpoint as a
  # rename-only fallback, and then promote the new file. Renames on the same
  # filesystem are cheap and avoid copying the large Q arrays.
  temporary <- paste0(path, ".tmp")
  previous <- paste0(path, ".previous")
  if (file.exists(temporary)) unlink(temporary)
  saveRDS(object, temporary, compress = compress)
  size <- file.info(temporary)$size
  if (!is.finite(size) || size <= 0) {
    stop(sprintf("Checkpoint serialization produced an empty file: %s", temporary))
  }

  if (file.exists(previous)) unlink(previous)
  if (file.exists(path)) {
    moved_old <- file.rename(path, previous)
    if (!isTRUE(moved_old)) {
      copied_old <- file.copy(path, previous, overwrite = TRUE)
      if (!isTRUE(copied_old)) {
        unlink(temporary)
        stop(sprintf("Failed to preserve previous checkpoint: %s", path))
      }
      unlink(path)
    }
  }

  promoted <- file.rename(temporary, path)
  if (!isTRUE(promoted)) {
    promoted <- file.copy(temporary, path, overwrite = TRUE)
    unlink(temporary)
  }
  if (!isTRUE(promoted)) {
    if (file.exists(previous) && !file.exists(path)) file.rename(previous, path)
    stop(sprintf("Failed to promote checkpoint: %s", path))
  }
  invisible(path)
}

read_checkpoint_with_fallback <- function(path) {
  # Prefer the latest checkpoint. If it is absent or unreadable after an
  # interrupted filesystem operation, fall back to the previous or completed
  # temporary serialization.
  candidates <- c(path, paste0(path, ".previous"), paste0(path, ".tmp"))
  errors <- character(0)
  for (candidate in candidates[file.exists(candidates)]) {
    value <- tryCatch(readRDS(candidate), error = function(e) e)
    if (!inherits(value, "error")) {
      return(list(object = value, source = candidate))
    }
    errors <- c(errors, sprintf("%s: %s", candidate, conditionMessage(value)))
  }
  if (length(errors) > 0L) {
    stop(sprintf("No readable checkpoint found. %s", paste(errors, collapse = " | ")))
  }
  NULL
}

checkpoint_model_signature <- function(config) {
  # Fields that determine the learned state/action values. Iteration and output
  # frequencies are intentionally excluded so a valid checkpoint can be
  # continued to a larger fixed iteration budget when necessary.
  fields <- c(
    "seed", "init_state", "info_mode", "info_lambda", "info_eta",
    "counterfactual_mode", "delta", "n_price",
    "W_a", "W_b", "W_r", "L_a", "L_b", "L_r",
    "step_a", "step_b", "step_r",
    "penalization_a", "penalization_b", "penalization_r",
    "alpha_a", "alpha_b", "alpha_r",
    "temp_a", "temp_b", "temp_r",
    "init_a", "init_b", "init_r", "terminal_mode",
    "lambda_learning"
  )
  values <- lapply(fields, function(name) config[[name]])
  names(values) <- fields
  actions_md5 <- if (!is.null(config$actions_file) && file.exists(config$actions_file)) {
    unname(tools::md5sum(config$actions_file))
  } else {
    NA_character_
  }
  c(values, list(
    actions_md5 = actions_md5,
    transition_semantics_version = TRANSITION_SEMANTICS_VERSION
  ))
}

model_signature_md5 <- function(config) {
  # Stable compact identifier used in completion markers. The full signature
  # remains stored in checkpoints for field-level compatibility checks.
  temporary <- tempfile("model_signature_", fileext = ".rds")
  on.exit(unlink(temporary), add = TRUE)
  saveRDS(checkpoint_model_signature(config), temporary, version = 2, compress = FALSE)
  unname(tools::md5sum(temporary))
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

make_terminal_action_map <- function(spec_i, initial_level, H, fracs, tolerance = 1e-9) {
  # Terminal inventory is a known hard rule, while ordinary storage-boundary
  # violations remain learnable through penalties. The map is computed
  # backward:
  #   * before hour H, a submitted action may cross a contemporaneous storage
  #     bound; inventory is clipped, and the action remains admissible only if
  #     the clipped next inventory still has a continuation to the target;
  #   * at hour H, the submitted action must itself be physically feasible and
  #     land exactly on the initial inventory.
  #
  # The exact recursion is precomputed once and the hot loop only reads integer
  # action-index vectors, preserving the accelerated implementation.
  levels <- (seq_len(level_count(spec_i$L, spec_i$step)) - 1L) * spec_i$step
  n_levels <- length(levels)
  out <- vector("list", H)

  out[[H]] <- vector("list", n_levels)
  for (li in seq_len(n_levels)) {
    raw_next <- levels[[li]] - fracs
    allowed <- raw_next >= -tolerance &
      raw_next <= spec_i$L + tolerance &
      abs(raw_next - initial_level) <= tolerance
    out[[H]][[li]] <- as.integer(which(allowed))
  }

  if (H > 1L) {
    for (h in seq.int(H - 1L, 1L, by = -1L)) {
      out[[h]] <- vector("list", n_levels)
      for (li in seq_len(n_levels)) {
        raw_next <- levels[[li]] - fracs
        clipped_next <- pmax(0, pmin(spec_i$L, raw_next))
        next_idx <- pmax(
          1L,
          pmin(n_levels, as.integer(round(clipped_next / spec_i$step)) + 1L)
        )
        has_continuation <- vapply(
          next_idx,
          function(idx) length(out[[h + 1L]][[idx]]) > 0L,
          logical(1L)
        )
        out[[h]][[li]] <- as.integer(which(has_continuation))
      }
    }
  }
  out
}

terminal_actions_at <- function(action_map, h, level_idx) {
  actions <- action_map[[h]][[level_idx]]
  if (length(actions) == 0L) {
    stop(sprintf("No action can satisfy the terminal inventory rule at hour %s and level index %s.",
                 h, level_idx))
  }
  actions
}

make_cf_transition_map <- function(spec_i, H, fracs, terminal_action_map,
                                   tolerance = 1e-9) {
  # Precompute every inventory/action fact used by counterfactual updating.
  # These facts are deterministic: they depend only on the physical storage
  # grid and the known terminal-return rule, never on learned Q values.
  levels <- (seq_len(level_count(spec_i$L, spec_i$step)) - 1L) * spec_i$step
  out <- vector("list", H)

  for (h in seq_len(H)) {
    out[[h]] <- vector("list", length(levels))
    for (level_idx in seq_along(levels)) {
      current_level <- levels[[level_idx]]
      # Some grid states cannot reach the required terminal inventory in the
      # remaining hours. They are unreachable in training and therefore have
      # no transition plan.
      eligible <- terminal_action_map[[h]][[level_idx]]
      by_chosen <- vector("list", length(fracs))
      if (length(eligible) == 0L) {
        out[[h]][[level_idx]] <- by_chosen
        next
      }

      for (chosen_action in eligible) {
        candidates <- eligible[eligible != chosen_action]
        if (length(candidates) == 0L) {
          by_chosen[[chosen_action]] <- list(
            penalty_if_chosen_violates = integer(0L),
            penalty_if_chosen_feasible = integer(0L),
            feasible_actions = integer(0L),
            next_level_idx = integer(0L),
            more_supply = logical(0L),
            upper_bound = logical(0L),
            profit_coefficient = numeric(0L)
          )
          next
        }

        candidate_fracs <- fracs[candidates]
        raw_levels <- current_level - candidate_fracs
        violations <- integer(length(candidates))
        violations[raw_levels > spec_i$L + tolerance] <- 1L
        violations[raw_levels < -tolerance] <- -1L

        chosen_frac <- fracs[[chosen_action]]
        chosen_raw_level <- current_level - chosen_frac
        chosen_violation <- if (chosen_raw_level > spec_i$L + tolerance) {
          1L
        } else if (chosen_raw_level < -tolerance) {
          -1L
        } else {
          0L
        }

        more_extreme <-
          sign(candidate_fracs) == sign(chosen_frac) &
          abs(candidate_fracs) >= abs(chosen_frac) &
          violations == chosen_violation

        feasible_pos <- which(violations == 0L)
        feasible_actions <- candidates[feasible_pos]
        feasible_fracs <- candidate_fracs[feasible_pos]
        feasible_levels <- raw_levels[feasible_pos]
        next_level_idx <- pmax(
          1L,
          pmin(
            length(levels),
            as.integer(round(feasible_levels / spec_i$step)) + 1L
          )
        )
        more_supply <- feasible_fracs > chosen_frac
        positive_volume <- feasible_fracs >= 0

        by_chosen[[chosen_action]] <- list(
          # When the submitted action violates, only the same-direction,
          # more-extreme violating actions inherit its boundary penalty.
          penalty_if_chosen_violates = as.integer(candidates[more_extreme]),
          # When the submitted action is feasible, every counterfactual action
          # known to violate the physical boundary receives the known penalty.
          penalty_if_chosen_feasible = as.integer(candidates[violations != 0L]),
          feasible_actions = as.integer(feasible_actions),
          next_level_idx = as.integer(next_level_idx),
          more_supply = more_supply,
          upper_bound = (more_supply & positive_volume) |
            (!more_supply & !positive_volume),
          profit_coefficient = feasible_fracs * spec_i$W
        )
      }
      out[[h]][[level_idx]] <- by_chosen
    }
  }
  out
}

make_cf_future_offset_map <- function(strides, terminal_action_map, H,
                                      n_levels, price_lower_labels,
                                      price_upper_labels) {
  # Precompute Cartesian-product linear-index offsets for every possible
  # candidate next level and observed price label. The hot loop then needs only
  # one scalar base index plus this small integer vector.
  out <- vector("list", H)
  if (H <= 1L) return(out)

  for (h in seq_len(H - 1L)) {
    out[[h]] <- vector("list", n_levels)
    for (next_level_idx in seq_len(n_levels)) {
      future_actions <- terminal_action_map[[h + 1L]][[next_level_idx]]
      if (length(future_actions) == 0L) next
      action_offsets <- (future_actions - 1L) * strides[[6L]]
      by_price <- vector("list", length(price_lower_labels[[h]]))

      make_offsets <- function(labels) {
        price_offsets <- (labels - 1L) * strides[[3L]]
        list(
          offsets = as.integer(
            # Column-major order lets the hot loop attach matrix dimensions
            # without asking matrix(..., byrow = TRUE) to reorder the values.
            rep.int(price_offsets, times = length(action_offsets)) +
              rep(action_offsets, each = length(price_offsets))
          ),
          n_price = length(price_offsets),
          n_action = length(action_offsets)
        )
      }

      for (price_idx in seq_along(by_price)) {
        by_price[[price_idx]] <- list(
          lower = make_offsets(price_lower_labels[[h]][[price_idx]]),
          upper = make_offsets(price_upper_labels[[h]][[price_idx]])
        )
      }
      out[[h]][[next_level_idx]] <- by_price
    }
  }
  out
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
  price_lower_labels <- vector("list", H)
  price_upper_labels <- vector("list", H)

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

    # K-means labels are arbitrary. Keep the original labels used by Q, but
    # precompute their numerical price ordering once. For an observed label k,
    # lower/upper lists contain all labels whose centers are respectively no
    # greater/no smaller than center[k].
    ordered_labels <- order(centers)
    label_rank <- integer(length(centers))
    label_rank[ordered_labels] <- seq_along(ordered_labels)
    price_lower_labels[[h]] <- lapply(
      seq_along(centers),
      function(k) as.integer(ordered_labels[seq_len(label_rank[[k]])])
    )
    price_upper_labels[[h]] <- lapply(
      seq_along(centers),
      function(k) as.integer(ordered_labels[seq.int(label_rank[[k]], length(centers))])
    )

    nearest <- vapply(prices_h, function(p) which.min(abs(centers - p)), integer(1L))
    price_index[h, , , ] <- array(nearest, dim = c(n_a, n_b, n_r))
  }

  list(
    H = H, n_price = n_price, hours = hours,
    action_labels = list(a = a_labels, b = b_labels, r = r_labels),
    action_counts = c(n_a, n_b, n_r), raw = x,
    arrays = list(price = price, profit1 = profit1, profit2 = profit2,
                  profitr = profitr, welfare = welfare,
                  price_index = price_index, price_centers = price_centers,
                  price_lower_labels = price_lower_labels,
                  price_upper_labels = price_upper_labels)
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
  # The H+1 layer is the zero terminal value. The hour-H action still
  # physically closes inventory, but its Bellman continuation is zero.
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

max_col_first_numeric <- function(x) {
  # max.col() spends most of its time rechecking ties.method and coercing its
  # argument. CF constructs a numeric matrix immediately before this call, so
  # use the same base-R C routine with ties.method = "first" (code 2).
  # tests/model_semantics_test.R verifies exact agreement with max.col().
  .Internal(max.col(x, 2L))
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
                                       explore_prob = NULL, eligible_actions = NULL) {
  # With fixed lambda, the agent chooses among actions only.
  # Exploration probability follows the original exp(-temp * iter) schedule.
  if (is.null(eligible_actions)) eligible_actions <- seq_along(q_values)
  if (length(eligible_actions) == 0L) stop("eligible_actions cannot be empty.")
  score <- score_for_lambda(q_values, lambda_value, agent_name, action_fracs, prev_fracs, levels, specs, config, h)
  optimal <- eligible_actions[[which.max(score[eligible_actions])]]
  selected <- optimal
  if (is.null(explore_prob)) explore_prob <- exp(-specs[[agent_name]]$temp * iter)
  if (explore_prob > 0 && runif(1L) < explore_prob &&
      length(eligible_actions) > 1L) {
    optimal_position <- match(optimal, eligible_actions)
    selected_position <- sample_excluding(length(eligible_actions), optimal_position)
    selected <- eligible_actions[[selected_position]]
  }
  as.integer(selected)
}

choose_lambda_action_pair <- function(q_matrix_lambda_action, lambda_values, agent_name, action_fracs,
                                      prev_fracs, levels, specs, config, iter, h,
                                      explore_prob = NULL, eligible_actions = NULL) {
  # In lambda-learning runs, hour 1 chooses a pair (lambda, action) from the
  # Cartesian product of lambda grid and action grid. Later hours keep the
  # chosen lambda and choose actions conditional on it.
  heuristic <- heuristic_z(agent_name, action_fracs, prev_fracs, levels, specs, config, h)
  score_mat <- q_matrix_lambda_action + outer(lambda_values, heuristic)
  score_vec <- as.vector(t(score_mat))
  n_actions <- ncol(score_mat)
  if (is.null(eligible_actions)) eligible_actions <- seq_len(n_actions)
  if (length(eligible_actions) == 0L) stop("eligible_actions cannot be empty.")
  lambda_offsets <- (seq_along(lambda_values) - 1L) * n_actions
  eligible_pairs <- as.integer(
    rep(lambda_offsets, each = length(eligible_actions)) +
      rep(eligible_actions, times = length(lambda_values))
  )
  optimal_vec <- eligible_pairs[[which.max(score_vec[eligible_pairs])]]
  selected_vec <- optimal_vec
  if (is.null(explore_prob)) explore_prob <- exp(-specs[[agent_name]]$temp * iter)
  if (explore_prob > 0 && runif(1L) < explore_prob &&
      length(eligible_pairs) > 1L) {
    optimal_position <- match(optimal_vec, eligible_pairs)
    selected_position <- sample_excluding(length(eligible_pairs), optimal_position)
    selected_vec <- eligible_pairs[[selected_position]]
  }
  li <- ((selected_vec - 1L) %/% n_actions) + 1L
  ai <- ((selected_vec - 1L) %% n_actions) + 1L
  c(lambda_idx = as.integer(li), action_idx = as.integer(ai))
}

update_level <- function(level, action_idx, step, L) {
  # A submitted action is retained as the public previous-action signal and as
  # the Q cell to penalize when infeasible. Inventory follows the clipped
  # `executed_frac`; the caller uses `executed_action_idx` for market price,
  # profit, welfare, and the next price state.
  submitted_frac <- (action_idx - 1) * step - 1
  raw_level <- level - submitted_frac
  new_level <- raw_level
  violation <- 0L
  if (new_level > L) {
    new_level <- L; violation <- 1L
  } else if (new_level < 0) {
    new_level <- 0; violation <- -1L
  }
  executed_frac <- level - new_level
  # Map the clipped physical movement back to the action grid used in output.
  n_actions <- as.integer(round(2 / step)) + 1L
  executed_action_idx <- as.integer(round((executed_frac + 1) / step)) + 1L
  executed_action_idx <- max(1L, min(n_actions, executed_action_idx))
  list(
    level = new_level,
    index = level_index(new_level, step, L),
    violation = violation,
    raw_level = raw_level,
    submitted_action_idx = as.integer(action_idx),
    submitted_frac = submitted_frac,
    executed_frac = executed_frac,
    executed_action_idx = executed_action_idx
  )
}

continuation_value <- function(q_agent, h, H, next_prev_action, next_price_idx,
                               next_level_idx, lambda_idx, reset_prev_action,
                               reset_price_idx, reset_level_idx,
                               next_actions = NULL, reset_actions = NULL) {
  # Within the day, the continuation state contains the submitted previous
  # action, including a penalized boundary violation. Hour H is the terminal
  # decision of a finite 24-hour episode, so V_{H+1}=0.
  if (is.null(next_actions)) next_actions <- seq_len(dim(q_agent)[[6L]])
  if (h == H) return(0)
  max(q_agent[
    h + 1L, next_prev_action, next_price_idx, next_level_idx,
    lambda_idx, next_actions
  ])
}

advance_observed_state <- function(st, updates, next_price_idx, h, H, day_start,
                                   tolerance = 1e-9) {
  # This is the checked reference transition used by evaluation and tests; the
  # training hot loop inlines the same assignments for speed.
  # The post-hour-24 next state is exactly the full initial state, including
  # idle previous actions, zero previous-action signals, price, and inventory.
  if (h == H) {
    terminal_gap <- max(vapply(
      c("a", "b", "r"),
      function(nm) abs(updates[[nm]]$level - day_start$levels[[nm]]),
      numeric(1L)
    ))
    if (terminal_gap > tolerance) {
      stop(sprintf("Hour-%s inventory does not return to its initial level (max gap %.12g).",
                   H, terminal_gap))
    }
    return(day_start)
  }
  for (nm in c("a", "b", "r")) {
    st$levels[[nm]] <- updates[[nm]]$level
    st$level_idx[[nm]] <- updates[[nm]]$index
    st$prev_actions[[nm]] <- updates[[nm]]$submitted_action_idx
    st$prev_fracs[[nm]] <- updates[[nm]]$submitted_frac
  }
  st$price_idx <- next_price_idx
  st
}

counterfactual_updates <- function(q_agent, strides, h, prev_action,
                                   old_price_idx, next_price_idx, level_idx,
                                   lambda_idx, chosen_violation, actual_price,
                                   specs_i, alpha, delta, config, transition_plan,
                                   future_offset_map,
                                   penalty_tolerance = 1e-9) {
  # Sparse counterfactual update with all physical/action transitions and
  # Cartesian-product index offsets precomputed outside the learning loop.
  mode <- config$counterfactual_mode %||% "none"
  if (identical(mode, "none") || is.null(transition_plan)) {
    return(list(idx = integer(0L), value = numeric(0L)))
  }

  if (chosen_violation != 0L) {
    # A violating agent learns only its boundary information: the chosen cell
    # is penalized by the realized update, and same-direction, more-extreme
    # violating candidates inherit that penalty. No profit CF is applied.
    penalty_actions <- transition_plan$penalty_if_chosen_violates
    if (length(penalty_actions) == 0L) {
      return(list(idx = integer(0L), value = numeric(0L)))
    }
    result <- list(
      idx = q_index6(
        h, prev_action, old_price_idx, level_idx, lambda_idx,
        penalty_actions, strides
      ),
      value = rep(specs_i$penalty, length(penalty_actions))
    )
    q_agent <- NULL
    return(result)
  }

  # Physical infeasibility is deterministic and known. Even when the submitted
  # action is feasible, every infeasible counterfactual action receives the
  # boundary penalty without needing to be tried first.
  penalty_actions <- transition_plan$penalty_if_chosen_feasible
  if (length(penalty_actions) > 0L) {
    idx_out <- q_index6(
      h, prev_action, old_price_idx, level_idx, lambda_idx,
      penalty_actions, strides
    )
    value_out <- rep(specs_i$penalty, length(penalty_actions))
  } else {
    idx_out <- integer(0L)
    value_out <- numeric(0L)
  }

  if (!identical(mode, "monotone_signaware")) {
    result <- list(idx = idx_out, value = value_out)
    q_agent <- NULL
    return(result)
  }

  feasible_actions <- transition_plan$feasible_actions
  if (length(feasible_actions) == 0L) {
    result <- list(idx = idx_out, value = value_out)
    q_agent <- NULL
    return(result)
  }

  current_idx <- q_index6(
    h, prev_action, old_price_idx, level_idx, lambda_idx,
    feasible_actions, strides
  )
  old_values <- q_agent[current_idx]
  active <- which(
    !is.finite(old_values) |
      old_values > specs_i$penalty + penalty_tolerance
  )

  if (length(active) > 0L) {
    for (k in active) {
      upper_bound <- transition_plan$upper_bound[[k]]
      if (h == dim(q_agent)[[1L]] - 1L) {
        future_bound <- 0
      } else {
        offset_plan <- future_offset_map[[h]][[
          transition_plan$next_level_idx[[k]]
        ]][[next_price_idx]][[
          if (transition_plan$more_supply[[k]]) "lower" else "upper"
        ]]
        future_base <- q_index6(
          h + 1L, feasible_actions[[k]], 1L,
          transition_plan$next_level_idx[[k]], lambda_idx, 1L, strides
        )
        future_values <- q_agent[future_base + offset_plan$offsets]

        if (upper_bound) {
          future_bound <- max(future_values)
        } else if (offset_plan$n_action == 1L) {
          future_bound <- min(future_values)
        } else {
          price_action_values <- future_values
          dim(price_action_values) <- c(
            offset_plan$n_price, offset_plan$n_action
          )
          best_action <- max_col_first_numeric(price_action_values)
          future_bound <- min(price_action_values[
            cbind(seq_len(offset_plan$n_price), best_action)
          ])
        }
      }

      target_bound <- actual_price *
        transition_plan$profit_coefficient[[k]] + delta * future_bound
      old <- old_values[[k]]
      should_update <- (upper_bound && old > target_bound) ||
        (!upper_bound && old < target_bound)

      if (should_update) {
        idx_out <- c(idx_out, current_idx[[k]])
        value_out <- c(
          value_out,
          (1 - alpha) * old + alpha * target_bound
        )
      }
    }
  }

  # Explicitly release the formal reference before sparse caller-side writeback.
  # This is essential in base R: otherwise each non-empty update can duplicate
  # the complete Q array despite returning only indices and values.
  q_agent <- NULL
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
  day_start <- st
  H <- market$H
  gains <- c(a = 0, b = 0, r = 0)
  welfare <- 0
  action_idx_path <- matrix(NA_integer_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  action_frac_path <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  executed_action_idx_path <- matrix(NA_integer_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  executed_action_frac_path <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  levels_before <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  levels_post_action <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
  levels_next_state <- matrix(NA_real_, nrow = H, ncol = 3L, dimnames = list(NULL, c("a", "b", "r")))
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
  terminal_maps <- list(
    a = make_terminal_action_map(specs$a, day_start$levels$a, H, action_fracs$a),
    b = make_terminal_action_map(specs$b, day_start$levels$b, H, action_fracs$b),
    r = make_terminal_action_map(specs$r, day_start$levels$r, H, action_fracs$r)
  )

  for (h in seq_len(H)) {
    chosen <- integer(3L); names(chosen) <- c("a", "b", "r")
    for (nm in c("a", "b", "r")) {
      eligible_actions <- terminal_actions_at(terminal_maps[[nm]], h, st$level_idx[[nm]])
      if (isTRUE(config$lambda_learning) && h == 1L) {
        # At hour 1, lambda-learning agents select both lambda and action.
        qmat <- q_tables[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], , , drop = FALSE]
        qmat <- matrix(qmat, nrow = length(lambda_values), byrow = FALSE)
        pair <- choose_lambda_action_pair(
          qmat, lambda_values, nm, action_fracs[[nm]], st$prev_fracs,
          st$levels, specs, config, iter = Inf, h = h,
          eligible_actions = eligible_actions
        )
        lambda_idx[[nm]] <- pair[["lambda_idx"]]
        lambda_values_chosen[[nm]] <- lambda_values[[lambda_idx[[nm]]]]
        chosen[[nm]] <- pair[["action_idx"]]
      } else {
        # At later hours, lambda is fixed for the day and only action is chosen.
        qv <- q_tables[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], lambda_idx[[nm]], ]
        chosen[[nm]] <- choose_action_fixed_lambda(
          qv, lambda_values_chosen[[nm]], nm, action_fracs[[nm]],
          st$prev_fracs, st$levels, specs, config, iter = Inf, h = h,
          eligible_actions = eligible_actions
        )
      }
    }
    action_idx_path[h, ] <- chosen
    for (nm in c("a", "b", "r")) {
      action_frac_path[h, nm] <- action_fracs[[nm]][[chosen[[nm]]]]
      levels_before[h, nm] <- st$levels[[nm]]
    }

    updates <- list()
    executed <- integer(3L); names(executed) <- c("a", "b", "r")
    for (nm in c("a", "b", "r")) {
      updates[[nm]] <- update_level(
        st$levels[[nm]], chosen[[nm]], specs[[nm]]$step, specs[[nm]]$L
      )
      violations_table[h, nm] <- updates[[nm]]$violation
      executed[[nm]] <- updates[[nm]]$executed_action_idx
      executed_action_idx_path[h, nm] <- updates[[nm]]$executed_action_idx
      executed_action_frac_path[h, nm] <- updates[[nm]]$executed_frac
      levels_post_action[h, nm] <- updates[[nm]]$level
    }

    arr <- market$arrays
    prof <- c(
      a = arr$profit1[h, executed[["a"]], executed[["b"]], executed[["r"]]],
      b = arr$profit2[h, executed[["a"]], executed[["b"]], executed[["r"]]],
      r = arr$profitr[h, executed[["a"]], executed[["b"]], executed[["r"]]]
    )
    price_realized <- arr$price[h, executed[["a"]], executed[["b"]], executed[["r"]]]
    price_new_idx <- arr$price_index[h, executed[["a"]], executed[["b"]], executed[["r"]]]
    welfare <- welfare + arr$welfare[h, executed[["a"]], executed[["b"]], executed[["r"]]]
    st <- advance_observed_state(st, updates, price_new_idx, h, H, day_start)
    for (nm in c("a", "b", "r")) levels_next_state[h, nm] <- st$levels[[nm]]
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
    executed_action_idx_A = executed_action_idx_path[, "a"],
    executed_action_idx_B = executed_action_idx_path[, "b"],
    executed_action_idx_R = executed_action_idx_path[, "r"],
    executed_action_frac_A = executed_action_frac_path[, "a"],
    executed_action_frac_B = executed_action_frac_path[, "b"],
    executed_action_frac_R = executed_action_frac_path[, "r"],
    executed_action_label_A = action_label_from_frac(executed_action_frac_path[, "a"]),
    executed_action_label_B = action_label_from_frac(executed_action_frac_path[, "b"]),
    executed_action_label_R = action_label_from_frac(executed_action_frac_path[, "r"]),
    level_A_before = levels_before[, "a"], level_B_before = levels_before[, "b"], level_R_before = levels_before[, "r"],
    level_A_after = levels_post_action[, "a"], level_B_after = levels_post_action[, "b"], level_R_after = levels_post_action[, "r"],
    level_A_next_state = levels_next_state[, "a"], level_B_next_state = levels_next_state[, "b"],
    level_R_next_state = levels_next_state[, "r"],
    price = prices,
    profit_A = profits[, "a"], profit_B = profits[, "b"], profit_R = profits[, "r"],
    total_profit = rowSums(profits),
    violate_A = violations_table[, "a"], violate_B = violations_table[, "b"], violate_R = violations_table[, "r"],
    lambda_A = lambda_values_chosen[["a"]], lambda_B = lambda_values_chosen[["b"]], lambda_R = lambda_values_chosen[["r"]]
  )

  list(gains = gains, total_profit = sum(gains), welfare = welfare,
       hourly_policy = hourly, lambda_values = lambda_values_chosen,
       day_start_state = day_start, final_next_state = st)
}

read_benchmark_lines <- function(config) {
  # Optional benchmark lines used only for plotting and comparison tables.
  # Missing benchmark files do not stop a run.
  file <- config$benchmark_lines_file %||% file.path(dirname(config$actions_file), "benchmarks", "benchmark_lines_by_state.csv")
  init_state <- config$init_state %||% "empty"
  out <- c(PPC = NA_real_, Cournot = NA_real_, Cartel = NA_real_)
  if (!file.exists(file)) return(out)
  x <- tryCatch(read.csv(file, stringsAsFactors = FALSE), error = function(e) NULL)
  required <- c("init_state", "terminal_rule", "delta")
  if (is.null(x) || !all(required %in% names(x))) return(out)
  row_delta <- suppressWarnings(as.numeric(x$delta))
  row <- x[
    x$init_state == init_state &
      x$terminal_rule == "physical_cycle" &
      is.finite(row_delta) & abs(row_delta - as.numeric(config$delta %||% 1)) <= 1e-12,
    , drop = FALSE
  ]
  if (nrow(row) == 0L) return(out)
  get_num <- function(nm) {
    if (!(nm %in% names(row))) return(NA_real_)
    suppressWarnings(as.numeric(row[[nm]][1L]))
  }
  c(PPC = get_num("PPC"), Cournot = get_num("Cournot"), Cartel = get_num("Cartel"))
}

profit_ylim_from_benchmark <- function(config, benchmark_lines) {
  # Fixed state-specific windows agreed for the formal experiment. A config
  # override remains available for diagnostics.
  if (!is.null(config$plot_profit_ylim) &&
      length(config$plot_profit_ylim) == 2L &&
      all(is.finite(as.numeric(config$plot_profit_ylim)))) {
    return(as.numeric(config$plot_profit_ylim))
  }

  switch(
    config$init_state %||% "empty",
    empty = c(-80000, 180000),
    half = c(-80000, 180000),
    full = c(-80000, 70000),
    c(-80000, 180000)
  )
}

live_profit_ylim <- function(config, benchmark_lines, summary) {
  # Start from the formal window, but expand a live diagnostic plot if an
  # abnormal path leaves that range so the problem remains visible.
  base <- profit_ylim_from_benchmark(config, benchmark_lines)
  observed <- c(
    as.numeric(summary$total_profit),
    as.numeric(benchmark_lines)
  )
  observed <- observed[is.finite(observed)]
  if (length(observed) == 0L) return(base)

  lower <- min(base[[1L]], floor((min(observed) - 10000) / 10000) * 10000)
  upper <- max(base[[2L]], ceiling((max(observed) + 10000) / 10000) * 10000)
  c(lower, upper)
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

write_live_profit_output <- function(result_state) {
  # Lightweight monitoring only: overwrite one CSV and one PNG every plot
  # interval. No hourly-policy or milestone files are created here.
  out <- result_state$out_dirs
  config <- result_state$config
  run_id <- config$run_id
  summary <- result_state$summary
  if (nrow(summary) == 0L) return(invisible(NULL))

  write.csv(
    summary,
    file.path(out$base, "summary_live.csv"),
    row.names = FALSE
  )

  benchmark_lines <- read_benchmark_lines(config)
  plot_profit_path(
    summary,
    file.path(out$base, paste0(run_id, "_profit_path_live.png")),
    paste0(run_id, " total profit (live)"),
    ylim = live_profit_ylim(config, benchmark_lines, summary),
    benchmark_lines = benchmark_lines
  )
  invisible(NULL)
}

write_latest_outputs <- function(result_state, suffix = "latest") {
  # Canonical milestone/final outputs. Live monitoring is handled separately
  # by write_live_profit_output(), which overwrites one CSV and one figure.
  out <- result_state$out_dirs
  config <- result_state$config
  run_id <- config$run_id
  summary <- result_state$summary
  lambda_share_over_time <- result_state$lambda_share_over_time

  write.csv(summary, file.path(out$tables, paste0("summary_", suffix, ".csv")), row.names = FALSE)
  if (nrow(lambda_share_over_time) > 0L) {
    write.csv(
      lambda_share_over_time,
      file.path(out$tables, paste0("lambda_share_over_time_", suffix, ".csv")),
      row.names = FALSE
    )
  }
  if (isTRUE(config$lambda_learning)) {
    lambda_summary <- lambda_summary_table(
      result_state$lambda_counts_total_by_agent,
      result_state$lambda_counts_last_window_by_agent,
      result_state$lambda_values
    )
    write.csv(
      lambda_summary,
      file.path(out$tables, paste0("lambda_learning_summary_", suffix, ".csv")),
      row.names = FALSE
    )
  }

  sim <- result_state$last_sim
  if (!is.null(sim)) {
    write.csv(
      sim$hourly_policy,
      file.path(out$tables, paste0("hourly_policy_table_", suffix, ".csv")),
      row.names = FALSE
    )
  }

  if (nrow(summary) > 0L) {
    benchmark_lines <- read_benchmark_lines(config)
    write.csv(
      data.frame(benchmark = names(benchmark_lines), value = as.numeric(benchmark_lines)),
      file.path(out$tables, paste0("benchmark_lines_used_", suffix, ".csv")),
      row.names = FALSE
    )
    if (identical(suffix, "final")) {
      profit_ylim <- profit_ylim_from_benchmark(config, benchmark_lines)
      plot_profit_path(
        summary,
        file.path(out$figures, paste0(run_id, "_profit_path_final.png")),
        paste0(run_id, " total profit"),
        ylim = profit_ylim,
        benchmark_lines = benchmark_lines
      )
    }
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

final_policy_validation <- function(sim, tolerance = 1e-9) {
  if (is.null(sim) || is.null(sim$hourly_policy)) {
    return(data.frame(
      check = "final_policy_available", value = 0, passed = FALSE,
      stringsAsFactors = FALSE
    ))
  }
  hp <- sim$hourly_policy
  last <- nrow(hp)
  initial <- unlist(sim$day_start_state$levels[c("a", "b", "r")], use.names = FALSE)
  terminal <- as.numeric(hp[last, c("level_A_after", "level_B_after", "level_R_after")])
  violations <- sum(as.matrix(hp[, c("violate_A", "violate_B", "violate_R")]) != 0L)
  reset_equal <- isTRUE(all.equal(sim$final_next_state, sim$day_start_state, tolerance = tolerance))
  data.frame(
    check = c(
      "terminal_max_abs_gap",
      "final_greedy_boundary_violation_count",
      "final_next_state_equals_day_start"
    ),
    value = c(max(abs(terminal - initial)), violations, as.numeric(reset_equal)),
    passed = c(
      max(abs(terminal - initial)) <= tolerance,
      violations == 0L,
      reset_equal
    ),
    stringsAsFactors = FALSE
  )
}

cleanup_completed_outputs <- function(out_dirs) {
  # During a long run, *_latest tables are useful for monitoring. Once the run
  # is completed, keep only the canonical *_final tables and one final figure.
  stale_tables <- list.files(
    out_dirs$tables,
    pattern = "(_latest|_[0-9]+w)[.]csv$",
    full.names = TRUE
  )
  if (length(stale_tables) > 0L) unlink(stale_tables)
  stale_checkpoint_helpers <- c(
    file.path(out_dirs$checkpoints, "checkpoint_latest.rds.tmp"),
    file.path(out_dirs$checkpoints, "checkpoint_latest.rds.previous")
  )
  unlink(stale_checkpoint_helpers[file.exists(stale_checkpoint_helpers)])

  live_files <- c(
    file.path(out_dirs$base, "summary_live.csv"),
    file.path(
      out_dirs$base,
      paste0(basename(out_dirs$base), "_profit_path_live.png")
    )
  )
  unlink(live_files[file.exists(live_files)])
  invisible(TRUE)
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
  # runs repeated daily episodes. Every episode starts and physically ends at
  # init_state, while Q tables persist and learn across episodes.
  set.seed(config$seed %||% 1L)
  config$lambda_learning <- parse_bool(config$lambda_learning %||% FALSE)
  if (isTRUE(config$lambda_learning)) {
    stop("Endogenous lambda learning is disabled in the current fixed-lambda experiment release.")
  }
  config$resume <- parse_bool(config$resume %||% FALSE)
  config$transition_semantics_version <- TRANSITION_SEMANTICS_VERSION
  delta <- as.numeric(config$delta %||% 1)
  if (length(delta) != 1L || !is.finite(delta) || delta < 0 || delta > 1) {
    stop("config$delta must be one finite number in [0, 1].")
  }
  config$delta <- delta
  config$model_signature <- checkpoint_model_signature(config)
  config$model_signature_md5 <- model_signature_md5(config)
  lambda_values <- lambda_values_from_config(config)
  if (length(lambda_values) == 0L) stop("lambda_values cannot be empty.")

  market <- build_market(config)
  specs <- agent_specs(config, market$action_counts)
  q <- make_q_tables(config, market, lambda_values)
  q_memory <- q
  calibration <- calibration_values(market)

  out_dirs <- setup_output_dirs(config)
  run_id <- config$run_id
  # A previously invalid final policy may be resumed with a deliberately larger
  # iteration budget. Clear only the stale validity flag; checkpoints remain.
  stale_invalid_flag <- file.path(out_dirs$base, "INVALID_FINAL_POLICY.flag")
  if (file.exists(stale_invalid_flag)) unlink(stale_invalid_flag)
  log_file <- file.path(out_dirs$logs, "run_log.txt")
  cat(sprintf("run_id=%s\nstart_time=%s\n", run_id, as.character(Sys.time())), file = log_file, append = FALSE)
  cat(sprintf("config_file=%s\n", config$config_file %||% "NA"), file = log_file, append = TRUE)
  cat(sprintf("transition_semantics_version=%s\n", TRANSITION_SEMANTICS_VERSION),
      file = log_file, append = TRUE)
  cat(sprintf("cf_engine=precomputed_linear_index_no_global_cache\n"),
      file = log_file, append = TRUE)
  saveRDS(config, file.path(out_dirs$config, "config.rds"))
  if (!is.null(config$config_file) && file.exists(config$config_file)) {
    file.copy(
      config$config_file,
      file.path(out_dirs$config, basename(config$config_file)),
      overwrite = TRUE
    )
  }

  compteur_lim <- as.integer(config$iterations %||% 10000L)
  summary_every <- as.integer(config$summary_every %||% 10000L)
  check_every <- as.integer(config$check_every %||% summary_every)
  save_every <- as.integer(config$save_every %||% summary_every)
  plot_every <- as.integer(config$plot_every %||% summary_every)
  # Convergence / stopping rule for formal runs:
  # 1) 1,500,000 iterations is a hard milestone and cannot be stopped before.
  # 2) After the milestone, early stopping is allowed only if erreur remains below
  #    convergence_tol for convergence_patience consecutive iterations.
  early_stop <- parse_bool(config$early_stop %||% FALSE)
  # With V_{H+1}=0 this is a finite-horizon Bellman recursion. Delta=1 means
  # no within-day discounting and does not create a cross-day value cycle.
  convergence_tol <- as.numeric(config$convergence_tol %||% (config$tolerance %||% 0))
  min_iterations_before_stop <- as.integer(config$min_iterations_before_stop %||% 1500000L)
  convergence_patience <- as.integer(config$convergence_patience %||% 0L)
  consecutive_below_tol_iters <- 0L
  stopped_by_convergence <- FALSE
  milestone_iterations <- as.integer(config$milestone_iterations %||% c(500000L, 1000000L, 1500000L))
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

  episode_start_state <- initial_state(specs, market, config)
  terminal_maps <- list(
    a = make_terminal_action_map(
      specs$a, episode_start_state$levels$a, market$H, action_fracs$a
    ),
    b = make_terminal_action_map(
      specs$b, episode_start_state$levels$b, market$H, action_fracs$b
    ),
    r = make_terminal_action_map(
      specs$r, episode_start_state$levels$r, market$H, action_fracs$r
    )
  )
  reset_actions <- list(
    a = terminal_actions_at(terminal_maps$a, 1L, episode_start_state$level_idx[["a"]]),
    b = terminal_actions_at(terminal_maps$b, 1L, episode_start_state$level_idx[["b"]]),
    r = terminal_actions_at(terminal_maps$r, 1L, episode_start_state$level_idx[["r"]])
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
  checkpoint_loaded <- if (isTRUE(config$resume)) {
    read_checkpoint_with_fallback(latest_ckpt)
  } else {
    NULL
  }
  if (!is.null(checkpoint_loaded)) {
    # Resume restores Q tables, diagnostics, lambda counters, and random seed.
    # This makes interrupted long runs continue from the exact same state.
    ck <- checkpoint_loaded$object
    checkpoint_version <- as.integer(ck$config$transition_semantics_version %||% 1L)
    if (!identical(checkpoint_version, TRANSITION_SEMANTICS_VERSION)) {
      stop(sprintf(
        paste0("Checkpoint transition semantics version %s is incompatible with version %s. ",
               "Start a fresh run because previous-action or terminal-cycle rules changed."),
        checkpoint_version, TRANSITION_SEMANTICS_VERSION
      ))
    }
    checkpoint_delta <- as.numeric(ck$config$delta %||% NA_real_)
    if (length(checkpoint_delta) != 1L || !isTRUE(all.equal(checkpoint_delta, delta))) {
      stop(sprintf(
        "Checkpoint delta %s is incompatible with requested delta %s. Start a fresh run.",
        checkpoint_delta, delta
      ))
    }
    checkpoint_signature <- ck$config$model_signature %||% NULL
    if (is.null(checkpoint_signature) ||
        !isTRUE(all.equal(
          checkpoint_signature, config$model_signature,
          check.attributes = FALSE
        ))) {
      stop(
        "Checkpoint model signature does not match the requested experiment. ",
        "Use a new run_id or remove the incompatible checkpoint."
      )
    }
    q <- ck$q; q_memory <- ck$q_memory; summary <- ck$summary
    lambda_share_over_time <- ck$lambda_share_over_time
    lambda_counts_total_by_agent <- ck$lambda_counts_total_by_agent
    lambda_counts_window_by_agent <- ck$lambda_counts_window_by_agent
    lambda_counts_last_window_by_agent <- ck$lambda_counts_last_window_by_agent %||% lambda_counts_window_by_agent
    last_error <- ck$last_error
    last_sim <- ck$last_sim %||% NULL
    stopped_by_convergence <- ck$stopped_by_convergence %||% FALSE
    consecutive_below_tol_iters <- ck$consecutive_below_tol_iters %||% 0L
    if (!is.null(ck$random_seed)) .Random.seed <<- ck$random_seed
    start_iter <- as.integer(ck$iter_completed) + 1L
    cat(sprintf(
      "resume_from_iter=%s\nresume_checkpoint=%s\n",
      ck$iter_completed, checkpoint_loaded$source
    ), file = log_file, append = TRUE)
  }

  q_strides <- lapply(q, q_array_strides)
  counterfactual_mode <- config$counterfactual_mode %||% "none"
  if (!identical(counterfactual_mode, "none")) {
    # Inventory transitions and compatible-price Cartesian indices are fixed
    # throughout a run. Building them once removes the same nested R work from
    # every agent-hour counterfactual update without changing its bounds.
    cf_transition_maps <- list(
      a = make_cf_transition_map(
        specs$a, market$H, action_fracs$a, terminal_maps$a
      ),
      b = make_cf_transition_map(
        specs$b, market$H, action_fracs$b, terminal_maps$b
      ),
      r = make_cf_transition_map(
        specs$r, market$H, action_fracs$r, terminal_maps$r
      )
    )
    cf_future_offset_maps <- list(
      a = make_cf_future_offset_map(
        q_strides$a, terminal_maps$a, market$H,
        level_count(specs$a$L, specs$a$step),
        market$arrays$price_lower_labels,
        market$arrays$price_upper_labels
      ),
      b = make_cf_future_offset_map(
        q_strides$b, terminal_maps$b, market$H,
        level_count(specs$b$L, specs$b$step),
        market$arrays$price_lower_labels,
        market$arrays$price_upper_labels
      ),
      r = make_cf_future_offset_map(
        q_strides$r, terminal_maps$r, market$H,
        level_count(specs$r$L, specs$r$step),
        market$arrays$price_lower_labels,
        market$arrays$price_upper_labels
      )
    )
  } else {
    cf_transition_maps <- cf_future_offset_maps <- list(
      a = NULL, b = NULL, r = NULL
    )
  }
  start_time <- proc.time()[["elapsed"]]

  if (start_iter <= compteur_lim) {
    for (iter in seq.int(from = start_iter, to = compteur_lim)) {
      # One iteration is one 24-hour daily episode.
    st <- episode_start_state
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
      eligible_by_agent <- list()

      for (nm in c("a", "b", "r")) {
        # Step 1: choose action, and possibly choose lambda at hour 1.
        eligible_by_agent[[nm]] <- terminal_actions_at(
          terminal_maps[[nm]], h, st$level_idx[[nm]]
        )
        if (isTRUE(config$lambda_learning) && h == 1L) {
          qmat <- q[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], , , drop = FALSE]
          qmat <- matrix(qmat, nrow = length(lambda_values), byrow = FALSE)
          pair <- choose_lambda_action_pair(
            qmat, lambda_values, nm, action_fracs[[nm]], st$prev_fracs,
            st$levels, specs, config, iter, h, explore_prob[[nm]],
            eligible_actions = eligible_by_agent[[nm]]
          )
          lambda_idx[[nm]] <- pair[["lambda_idx"]]
          lambda_chosen[[nm]] <- lambda_values[[lambda_idx[[nm]]]]
          chosen[[nm]] <- pair[["action_idx"]]
        } else {
          qv <- q[[nm]][h, st$prev_actions[[nm]], st$price_idx, st$level_idx[[nm]], lambda_idx[[nm]], ]
          chosen[[nm]] <- choose_action_fixed_lambda(
            qv, lambda_chosen[[nm]], nm, action_fracs[[nm]],
            st$prev_fracs, st$levels, specs, config, iter, h,
            explore_prob[[nm]], eligible_actions = eligible_by_agent[[nm]]
          )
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

      # Step 2: convert submitted actions into clipped physical execution.
      # The submitted action is still the action-information signal and the Q
      # cell that is penalized when infeasible. Market price, profit, welfare,
      # and the next price state are generated by physically executed actions.
      upd <- list(); violations <- integer(3L); names(violations) <- c("a", "b", "r")
      executed <- integer(3L); names(executed) <- c("a", "b", "r")
      old_level <- st$levels; old_level_idx <- st$level_idx; old_prev_actions <- st$prev_actions
      old_price_idx <- st$price_idx

      for (nm in c("a", "b", "r")) {
        upd[[nm]] <- update_level(
          st$levels[[nm]], chosen[[nm]], specs[[nm]]$step, specs[[nm]]$L
        )
        violations[[nm]] <- upd[[nm]]$violation
        executed[[nm]] <- upd[[nm]]$executed_action_idx
      }

      arr <- market$arrays
      prof <- c(
        a = arr$profit1[h, executed[["a"]], executed[["b"]], executed[["r"]]],
        b = arr$profit2[h, executed[["a"]], executed[["b"]], executed[["r"]]],
        r = arr$profitr[h, executed[["a"]], executed[["b"]], executed[["r"]]]
      )
      price_realized <- arr$price[h, executed[["a"]], executed[["b"]], executed[["r"]]]
      price_new_idx <- arr$price_index[h, executed[["a"]], executed[["b"]], executed[["r"]]]
      if (h == market$H) {
        terminal_gap <- max(vapply(
          c("a", "b", "r"),
          function(nm) abs(upd[[nm]]$level - day_start$levels[[nm]]),
          numeric(1L)
        ))
        if (terminal_gap > 1e-9) {
          stop(sprintf("Hour-%s inventory closure failed (max gap %.12g).",
                       market$H, terminal_gap))
        }
      }
      for (nm in c("a", "b", "r")) {
        # Step 4: standard Q update for the realized action.
        if (h == market$H) {
          # Finite 24-hour episode: the closing action earns its current profit,
          # but there is no Bellman continuation into the next training episode.
          future <- 0
        } else {
          next_actions <- terminal_actions_at(
            terminal_maps[[nm]], h + 1L, upd[[nm]]$index
          )
          future <- max(q[[nm]][
            h + 1L, chosen[[nm]], price_new_idx,
            upd[[nm]]$index, lambda_idx[[nm]], next_actions
          ])
        }
        cell_idx <- q_index6(
          h, old_prev_actions[[nm]], old_price_idx, old_level_idx[[nm]],
          lambda_idx[[nm]], chosen[[nm]], q_strides[[nm]]
        )
        old_q <- q[[nm]][[cell_idx]]
        new_q <- (1 - specs[[nm]]$alpha) * old_q + specs[[nm]]$alpha * (prof[[nm]] + delta * future)
        if (violations[[nm]] != 0L) new_q <- specs[[nm]]$penalty
        q[[nm]][[cell_idx]] <- new_q

        # Step 5: optional counterfactual update. It runs after the realized Q
        # cell has received either its ordinary update or its boundary penalty.
        # Because the market observation is generated by executed actions,
        # nonviolating agents may use it even if another agent violated. A
        # violating agent receives boundary inference only, and penalty cells
        # are locked against later profit CF.
        if (!identical(counterfactual_mode, "none")) {
          transition_plan <- cf_transition_maps[[nm]][[h]][[
            old_level_idx[[nm]]
          ]][[chosen[[nm]]]]

          if (violations[[nm]] != 0L) {
            # The realized cell was penalized above. A violating agent also
            # learns that same-direction, more-extreme actions violate, but it
            # receives no profit counterfactual for its other alternatives.
            penalty_actions <- transition_plan$penalty_if_chosen_violates
            if (length(penalty_actions) > 0L) {
              penalty_idx <- q_index6(
                h, old_prev_actions[[nm]], old_price_idx,
                old_level_idx[[nm]], lambda_idx[[nm]], penalty_actions,
                q_strides[[nm]]
              )
              q[[nm]][penalty_idx] <- specs[[nm]]$penalty
            }
          } else {
            # Known physically infeasible alternatives receive the boundary
            # penalty even though the submitted action itself was feasible.
            penalty_actions <- transition_plan$penalty_if_chosen_feasible
            if (length(penalty_actions) > 0L) {
              penalty_idx <- q_index6(
                h, old_prev_actions[[nm]], old_price_idx,
                old_level_idx[[nm]], lambda_idx[[nm]], penalty_actions,
                q_strides[[nm]]
              )
              q[[nm]][penalty_idx] <- specs[[nm]]$penalty
            }

            if (identical(counterfactual_mode, "monotone_signaware")) {
              feasible_actions <- transition_plan$feasible_actions
              if (length(feasible_actions) > 0L) {
                current_idx <- q_index6(
                  h, old_prev_actions[[nm]], old_price_idx,
                  old_level_idx[[nm]], lambda_idx[[nm]], feasible_actions,
                  q_strides[[nm]]
                )
                old_values <- q[[nm]][current_idx]
                active <- which(
                  !is.finite(old_values) |
                    old_values > specs[[nm]]$penalty + 1e-9
                )

                for (k in active) {
                  upper_bound <- transition_plan$upper_bound[[k]]
                  if (h == market$H) {
                    future_bound <- 0
                  } else {
                    offset_plan <- cf_future_offset_maps[[nm]][[h]][[
                      transition_plan$next_level_idx[[k]]
                    ]][[price_new_idx]][[
                      if (transition_plan$more_supply[[k]]) "lower" else "upper"
                    ]]
                    future_base <- q_index6(
                      h + 1L, feasible_actions[[k]], 1L,
                      transition_plan$next_level_idx[[k]], lambda_idx[[nm]],
                      1L, q_strides[[nm]]
                    )
                    future_values <- q[[nm]][
                      future_base + offset_plan$offsets
                    ]

                    if (upper_bound) {
                      future_bound <- max(future_values)
                    } else if (offset_plan$n_action == 1L) {
                      future_bound <- min(future_values)
                    } else {
                      dim(future_values) <- c(
                        offset_plan$n_price, offset_plan$n_action
                      )
                      best_action <- max_col_first_numeric(future_values)
                      future_bound <- min(future_values[
                        cbind(seq_len(offset_plan$n_price), best_action)
                      ])
                    }
                  }

                  target_bound <- price_realized *
                    transition_plan$profit_coefficient[[k]] +
                    delta * future_bound
                  old <- old_values[[k]]
                  should_update <-
                    (upper_bound && old > target_bound) ||
                    (!upper_bound && old < target_bound)
                  if (should_update) {
                    q[[nm]][[current_idx[[k]]]] <-
                      (1 - specs[[nm]]$alpha) * old +
                      specs[[nm]]$alpha * target_bound
                  }
                }
              }
            }
          }
        }
      }

      # Step 6: advance with physically executed actions. This branch is
      # intentionally inlined in the hot loop; advance_observed_state() is the
      # checked reference implementation used by greedy evaluation and tests.
      if (h == market$H) {
        st <- day_start
      } else {
        for (nm in c("a", "b", "r")) {
          st$levels[[nm]] <- upd[[nm]]$level
          st$level_idx[[nm]] <- upd[[nm]]$index
          st$prev_actions[[nm]] <- chosen[[nm]]
          st$prev_fracs[[nm]] <- action_fracs[[nm]][[chosen[[nm]]]]
        }
        st$price_idx <- price_new_idx
      }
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
      if (iter %% plot_every == 0L || iter == compteur_lim) {
        write_live_profit_output(state)
      }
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
  } else {
    # A checkpoint may have reached the requested iteration limit immediately
    # before an interruption that prevented final output/marker creation.
    iter <- start_iter - 1L
    message(sprintf(
      "Checkpoint already reached iteration limit (%s); regenerating final outputs.",
      iter
    ))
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
  write_latest_outputs(final_state, suffix = "final")
  validity <- final_policy_validation(final_state$last_sim)
  write.csv(
    validity,
    file.path(out_dirs$tables, "final_policy_validation.csv"),
    row.names = FALSE
  )
  if (!all(validity$passed)) {
    completed_marker <- file.path(out_dirs$base, "COMPLETED.ok")
    if (file.exists(completed_marker)) unlink(completed_marker)
    writeLines(
      c(
        "The final greedy policy failed at least one formal validity check.",
        capture.output(print(validity))
      ),
      file.path(out_dirs$base, "INVALID_FINAL_POLICY.flag")
    )
    stop(
      "Final greedy policy failed formal validity checks. ",
      "Inspect tables/final_policy_validation.csv and continue training only ",
      "after deliberately increasing the iteration budget."
    )
  }
  cleanup_completed_outputs(out_dirs)
  if (isTRUE(config$lambda_learning)) {
    lambda_summary <- lambda_summary_table(lambda_counts_total_by_agent, lambda_counts_last_window_by_agent, lambda_values)
    write.csv(lambda_summary, file.path(out_dirs$tables, paste0("lambda_learning_summary_", final_suffix, ".csv")), row.names = FALSE)
    write.csv(lambda_summary, file.path(out_dirs$tables, "lambda_learning_summary_final.csv"), row.names = FALSE)
  }
  cat(sprintf("end_time=%s\niterations_completed=%s\nlast_erreur=%s\nstopped_by_convergence=%s\nconsecutive_below_tol_iters=%s\n",
              as.character(Sys.time()), final_iter, last_error, stopped_by_convergence, consecutive_below_tol_iters),
      file = log_file, append = TRUE)
  invalid_marker <- file.path(out_dirs$base, "INVALID_FINAL_POLICY.flag")
  if (file.exists(invalid_marker)) unlink(invalid_marker)
  writeLines(
    c(
      sprintf("run_id=%s", run_id),
      sprintf("iterations_completed=%s", final_iter),
      sprintf("transition_semantics_version=%s", TRANSITION_SEMANTICS_VERSION),
      sprintf("model_signature_md5=%s", config$model_signature_md5),
      "final_policy_validation=PASS",
      sprintf("completed_at=%s", as.character(Sys.time()))
    ),
    file.path(out_dirs$base, "COMPLETED.ok")
  )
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
    delta = 1,
    checkpoint_compress = FALSE,
    temp_a = 0.000005, temp_b = 0.000005, temp_r = 0.000005,
    terminal_mode = "zero",
    iterations = 1500000L, summary_every = 10000L, check_every = 10000L,
    save_every = 10000L, plot_every = 10000L,
    milestone_iterations = integer(0),
    tolerance = 0,
    early_stop = FALSE,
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
    resume = TRUE,
    plot_profit_ylim = NULL
  )
}
