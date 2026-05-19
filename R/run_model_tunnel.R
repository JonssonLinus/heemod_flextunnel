complete_tunnel_time_limit <- function(tunnel_time_limit, group_names, strategy_names, cycles) {
  uniform <- FALSE

  if (is.numeric(tunnel_time_limit) &&
      length(tunnel_time_limit) == 1 &&
      is.null(names(tunnel_time_limit))) {
    uniform <- TRUE
    stopifnot(
      tunnel_time_limit <= cycles,
      tunnel_time_limit > 0,
      !is.na(tunnel_time_limit),
      is.wholenumber(tunnel_time_limit)
    )
    cycles <- tunnel_time_limit
  }

  defaults <- lapply(strategy_names, function(x) {
    setNames(rep(cycles, length(group_names)), group_names)
  })
  defaults <- setNames(defaults, strategy_names)

  if (is.null(tunnel_time_limit) || uniform) {
    return(defaults)
  }

  check_limit <- function(x, cycles) {
    if (is.null(names(x))) {
      stop("'tunnel_time_limit' must be named.", call. = FALSE)
    }
    if (anyDuplicated(names(x))) {
      stop("'tunnel_time_limit' names must be unique.", call. = FALSE)
    }
    if (any(!names(x) %in% group_names)) {
      bad <- names(x)[!names(x) %in% group_names]
      stop(
        sprintf(
          "Some 'tunnel_time_limit' names are not tunnel group names: %s.",
          paste(bad, collapse = ", ")
        ),
        call. = FALSE
      )
    }
    stopifnot(!is.na(x), x > 0, x <= cycles, is.wholenumber(x))
  }

  if (is.numeric(tunnel_time_limit)) {
    check_limit(tunnel_time_limit, cycles)
    for (i in seq_along(defaults)) {
      defaults[[i]][names(tunnel_time_limit)] <- tunnel_time_limit
    }
    return(defaults)
  }

  if (is.list(tunnel_time_limit)) {
    if (any(!names(tunnel_time_limit) %in% strategy_names)) {
      bad <- names(tunnel_time_limit)[!names(tunnel_time_limit) %in% strategy_names]
      stop(
        sprintf(
          "Some 'tunnel_time_limit' names are not strategy names: %s.",
          paste(bad, collapse = ", ")
        ),
        call. = FALSE
      )
    }
    for (strategy_name in names(tunnel_time_limit)) {
      check_limit(tunnel_time_limit[[strategy_name]], cycles)
      defaults[[strategy_name]][names(tunnel_time_limit[[strategy_name]])] <-
        tunnel_time_limit[[strategy_name]]
    }
    return(defaults)
  }

  stop("'Incorrect 'tunnel_time_limit' type.", call. = FALSE)
}

detect_tunnel_time_usage <- function(strategy, parameters, tunnel_groups) {
  i_parameters <- interpolate(parameters)
  expr_list <- as_expr_list(i_parameters)
  transition <- interpolate(strategy$transition, more = expr_list)
  states <- interpolate(strategy$states, more = expr_list)

  tm <- matrix(transition, byrow = TRUE, ncol = get_matrix_order(transition))
  state_names <- get_state_names(transition)

  used_groups <- names(Filter(identity, lapply(tunnel_groups, function(member_states) {
    state_hit <- any(vapply(states[member_states], state_uses_tunnel_time, logical(1)))
    row_hit <- any(vapply(member_states, function(state_name) {
      row_idx <- match(state_name, state_names)
      any(vapply(tm[row_idx, ], quo_uses_tunnel_time, logical(1)))
    }, logical(1)))
    state_hit || row_hit
  })))

  used_groups
}

validate_tunnel_groups_against_states <- function(tunnel_groups, state_names) {
  grouped_states <- unlist(tunnel_groups, use.names = FALSE)
  missing_states <- setdiff(grouped_states, state_names)

  if (length(missing_states)) {
    stop(
      sprintf(
        "Tunnel groups reference unknown states: %s.",
        paste(missing_states, collapse = ", ")
      ),
      call. = FALSE
    )
  }
}

state_uses_tunnel_time <- function(state) {
  any(vapply(state$.dots, quo_uses_tunnel_time, logical(1)))
}

interpolate_strategy_parameters <- function(strategy, parameters) {
  i_parameters <- interpolate(parameters)
  expr_list <- as_expr_list(i_parameters)

  strategy$transition <- interpolate(strategy$transition, more = expr_list)
  strategy$states <- interpolate(strategy$states, more = expr_list)
  strategy
}

quo_uses_tunnel_time <- function(x) {
  "tunnel_time" %in% all.vars(get_expr(x))
}

substitute_tunnel_time <- function(x, value) {
  interp(x, tunnel_time = value)
}

group_level_names <- function(group_name, state_name, levels) {
  sprintf(".%s__%s_%i", group_name, state_name, levels)
}

expand_grouped_transition <- function(transition, group_name, member_states, limit) {
  old_state_names <- get_state_names(transition)
  validate_tunnel_groups_against_states(list(x = member_states), old_state_names)

  levels <- seq_len(limit + 1L)
  pseudo_names <- lapply(member_states, function(state_name) {
    group_level_names(group_name, state_name, levels)
  })
  names(pseudo_names) <- member_states

  new_state_names <- unlist(lapply(old_state_names, function(state_name) {
    if (state_name %in% member_states) pseudo_names[[state_name]] else state_name
  }), use.names = FALSE)

  old_size <- get_matrix_order(transition)
  old_matrix <- matrix(transition, byrow = TRUE, ncol = old_size)
  new_size <- length(new_state_names)
  new_matrix <- matrix(list(quo(0)), nrow = new_size, ncol = new_size)
  rownames(new_matrix) <- new_state_names
  colnames(new_matrix) <- new_state_names

  for (i in seq_along(old_state_names)) {
    source_name <- old_state_names[[i]]
    source_grouped <- source_name %in% member_states

    for (j in seq_along(old_state_names)) {
      target_name <- old_state_names[[j]]
      target_grouped <- target_name %in% member_states
      expr <- old_matrix[[i, j]]

      if (!source_grouped && quo_uses_tunnel_time(expr)) {
        stop(
          sprintf(
            paste(
              "Found 'tunnel_time' in transitions out of state '%s',",
              "but that state is not part of tunnel group '%s'."
            ),
            source_name, group_name
          ),
          call. = FALSE
        )
      }

      if (!source_grouped && !target_grouped) {
        new_matrix[[source_name, target_name]] <- expr
      } else if (!source_grouped && target_grouped) {
        new_matrix[[source_name, pseudo_names[[target_name]][[1L]]]] <- expr
      } else if (source_grouped && !target_grouped) {
        for (level in levels) {
          new_matrix[[pseudo_names[[source_name]][[level]], target_name]] <-
            substitute_tunnel_time(expr, level)
        }
      } else {
        for (level in levels) {
          next_level <- min(level + 1L, length(levels))
          new_matrix[[pseudo_names[[source_name]][[level]], pseudo_names[[target_name]][[next_level]]]] <-
            substitute_tunnel_time(expr, level)
        }
      }
    }
  }

  define_transition_(as_quosures(t(new_matrix)), new_state_names)
}

expand_grouped_state_list <- function(states, group_name, member_states, limit) {
  levels <- seq_len(limit + 1L)
  state_value_names <- get_state_value_names(states[[member_states[[1]]]])
  zero_starting <- setNames(as.list(rep(0, length(state_value_names))), state_value_names) %>%
    as_quosures()

  out <- list()
  for (state_name in names(states)) {
    if (!(state_name %in% member_states)) {
      out[[state_name]] <- states[[state_name]]
      next
    }

    state_obj <- states[[state_name]]
    expanded_names <- group_level_names(group_name, state_name, levels)

    for (i in levels) {
      out[[expanded_names[[i]]]] <- list(
        .dots = substitute_dots(state_obj$.dots, list(tunnel_time = i)),
        starting_values = if (i == 1L) {
          substitute_dots(state_obj$starting_values, list(tunnel_time = i))
        } else {
          zero_starting
        }
      )
      class(out[[expanded_names[[i]]]]) <- class(state_obj)
    }
  }

  structure(out, class = class(states))
}

expand_grouped_init_like <- function(x, tunnel_groups, limits) {
  out <- list()

  for (state_name in names(x)) {
    group_name <- names(which(vapply(tunnel_groups, function(states) {
      state_name %in% states
    }, logical(1))))

    if (!length(group_name)) {
      out[[state_name]] <- x[[state_name]]
      next
    }

    levels <- seq_len(limits[[group_name]] + 1L)
    expanded_names <- group_level_names(group_name, state_name, levels)
    out[[expanded_names[[1L]]]] <- x[[state_name]]
    for (i in levels[-1L]) {
      out[[expanded_names[[i]]]] <- quo(0)
    }
  }

  structure(out, class = class(x))
}

build_group_expansion_map <- function(tunnel_groups, limits) {
  out <- list()
  for (group_name in names(tunnel_groups)) {
    levels <- seq_len(limits[[group_name]] + 1L)
    for (state_name in tunnel_groups[[group_name]]) {
      out[[state_name]] <- group_level_names(group_name, state_name, levels)
    }
  }
  out
}

format_tunnel_group_message <- function(group_name, member_states) {
  sprintf("%s [%s]", group_name, paste(member_states, collapse = ", "))
}

recollapse_grouped_counts <- function(count_table, tunnel_groups, limits) {
  out <- count_table

  for (group_name in names(tunnel_groups)) {
    levels <- seq_len(limits[[group_name]] + 1L)
    for (state_name in tunnel_groups[[group_name]]) {
      pseudo_names <- group_level_names(group_name, state_name, levels)
      present <- intersect(pseudo_names, names(out))
      if (!length(present)) {
        next
      }
      out[[state_name]] <- rowSums(out[present])
      out <- out[-which(names(out) %in% present)]
    }
  }

  out
}

postprocess_grouped_tunnel_result <- function(result,
                                              original_strategy_list,
                                              original_init,
                                              original_inflow,
                                              original_state_time_limit,
                                              used_tunnel_groups,
                                              limits_by_strategy) {
  old_class <- class(result)
  class(result) <- NULL

  eval_strategy_list <- result[["eval_strategy_list"]]

  for (strategy_name in names(eval_strategy_list)) {
    eval_strategy_list[[strategy_name]]$counts <- recollapse_grouped_counts(
      eval_strategy_list[[strategy_name]]$counts,
      tunnel_groups = used_tunnel_groups,
      limits = limits_by_strategy[[strategy_name]]
    )
  }

  result[["eval_strategy_list"]] <- eval_strategy_list
  result[["uneval_strategy_list"]] <- original_strategy_list
  result[["init"]] <- original_init
  result[["inflow"]] <- original_inflow
  result[["state_time_limit"]] <- original_state_time_limit
  class(result) <- old_class
  result
}

rewrite_named_state_time_limit <- function(x, state_expansion_map) {
  if (is.null(x) || is.null(names(x))) {
    return(x)
  }

  out <- numeric()
  for (state_name in names(x)) {
    if (!is.null(state_expansion_map[[state_name]])) {
      out[state_expansion_map[[state_name]]] <- rep(unname(x[[state_name]]), length(state_expansion_map[[state_name]]))
    } else {
      out[state_name] <- unname(x[[state_name]])
    }
  }
  out
}

rewrite_state_time_limit <- function(state_time_limit, state_expansion_map) {
  if (is.null(state_time_limit)) {
    return(NULL)
  }
  if (is.numeric(state_time_limit) &&
      length(state_time_limit) == 1 &&
      is.null(names(state_time_limit))) {
    return(state_time_limit)
  }
  if (is.numeric(state_time_limit)) {
    return(rewrite_named_state_time_limit(state_time_limit, state_expansion_map))
  }
  if (is.list(state_time_limit)) {
    out <- state_time_limit
    for (strategy_name in names(out)) {
      out[[strategy_name]] <- rewrite_named_state_time_limit(out[[strategy_name]], state_expansion_map)
    }
    return(out)
  }

  state_time_limit
}

rewrite_state_time_limit_by_strategy <- function(state_time_limit, expansion_maps, strategy_names) {
  if (is.null(state_time_limit)) {
    return(NULL)
  }
  if (is.numeric(state_time_limit) &&
      length(state_time_limit) == 1 &&
      is.null(names(state_time_limit))) {
    return(state_time_limit)
  }
  if (is.numeric(state_time_limit)) {
    out <- lapply(strategy_names, function(strategy_name) {
      rewrite_named_state_time_limit(state_time_limit, expansion_maps[[strategy_name]])
    })
    return(setNames(out, strategy_names))
  }
  if (is.list(state_time_limit)) {
    out <- state_time_limit
    for (strategy_name in names(out)) {
      out[[strategy_name]] <- rewrite_named_state_time_limit(
        out[[strategy_name]],
        expansion_maps[[strategy_name]]
      )
    }
    return(out)
  }

  state_time_limit
}

warn_on_grouped_starting_values <- function(strategy, tunnel_groups, strategy_name) {
  grouped_states <- unlist(tunnel_groups, use.names = FALSE)
  states <- strategy$states[grouped_states]

  has_nonzero <- any(vapply(states, function(state) {
    any(vapply(state$starting_values, function(x) {
      expr <- get_expr(x)
      !identical(expr, 0) && !identical(expr, quote(0))
    }, logical(1)))
  }, logical(1)))

  if (has_nonzero) {
    warning(
      sprintf(
        paste(
          "%s: grouped tunnel expansion keeps 'starting_values' only on the first",
          "tunnel level for grouped states.",
          "Starting values on transitions between grouped states are therefore not represented exactly."
        ),
        strategy_name
      ),
      call. = FALSE
    )
  }
}

expand_one_grouped_strategy <- function(strategy, tunnel_groups, limits, strategy_name) {
  state_names <- get_state_names(strategy)
  validate_tunnel_groups_against_states(tunnel_groups, state_names)
  warn_on_grouped_starting_values(strategy, tunnel_groups, strategy_name)

  out <- strategy
  for (group_name in names(tunnel_groups)) {
    member_states <- tunnel_groups[[group_name]]
    out$transition <- expand_grouped_transition(out$transition, group_name, member_states, limits[[group_name]])
    out$states <- expand_grouped_state_list(out$states, group_name, member_states, limits[[group_name]])
  }

  out
}
