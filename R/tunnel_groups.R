#' Define Grouped Tunnel States
#'
#' Declare sets of states that should share a common tunnel counter.
#' When patients move between states within the same group, the
#' `tunnel_time` counter continues instead of resetting.
#'
#' @param ... Named character vectors of state names.
#'
#' @return An object of class `tunnel_groups`.
#' @export
define_tunnel_groups <- function(...) {
  groups <- list(...)

  if (!length(groups)) {
    stop("At least one tunnel group must be supplied.", call. = FALSE)
  }
  if (is.null(names(groups)) || any(names(groups) == "")) {
    stop("Tunnel groups must be named.", call. = FALSE)
  }
  if (anyDuplicated(names(groups))) {
    stop("Tunnel group names must be unique.", call. = FALSE)
  }

  groups <- lapply(groups, function(states) {
    states <- as.character(states)
    states <- stats::setNames(states, NULL)

    if (!length(states)) {
      stop("Tunnel groups cannot be empty.", call. = FALSE)
    }
    if (anyNA(states) || any(states == "")) {
      stop("Tunnel group state names must be non-missing strings.", call. = FALSE)
    }
    if (anyDuplicated(states)) {
      stop("State names within a tunnel group must be unique.", call. = FALSE)
    }

    states
  })

  all_states <- unlist(groups, use.names = FALSE)
  if (anyDuplicated(all_states)) {
    duplicated_states <- unique(all_states[duplicated(all_states)])
    stop(
      sprintf(
        "States cannot appear in more than one tunnel group: %s.",
        paste(duplicated_states, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  structure(groups, class = "tunnel_groups")
}

as_tunnel_groups <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (inherits(x, "tunnel_groups")) {
    return(x)
  }
  if (is.list(x)) {
    return(do.call(define_tunnel_groups, x))
  }

  stop("'tunnel_groups' must be NULL, a named list, or a tunnel_groups object.", call. = FALSE)
}
