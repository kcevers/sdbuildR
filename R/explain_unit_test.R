# ==============================================================================
# EXPLAIN A FAILED UNIT TEST
# ==============================================================================

# For each comparison: the one that holds when it does not, the same one with its
# sides swapped, and how to describe it.
.comparisons <- data.frame(
  row.names = c("<", "<=", ">", ">=", "==", "!="),
  opposite = c(">=", ">", "<=", "<", "!=", "=="),
  swapped = c(">", ">=", "<", "<=", "==", "!="),
  crosses = c("falls below", "drops to", "exceeds", "reaches", "equals", "differs from"),
  is = c("less than", "at most", "greater than", "at least", "equal to", "different from"),
  extreme = c("Lowest", "Lowest", "Highest", "Highest", "Closest", "Largest difference")
)


#' Explain why a unit test failed
#'
#' Finds the part of the expression that does not hold, and says for which
#' variable, when, and by how much, e.g. "infected first reaches 100 at time 2.45
#' (100.5). Highest: 80113 at time 7.74."
#'
#' @param expr Parsed test expression that evaluated to `FALSE`.
#' @param env Environment in which it was evaluated.
#' @param times Saved times of the simulation.
#' @returns Character vector with one element per failing part, or `NULL` if the
#'   expression has a form that cannot be explained.
#' @noRd
.explain_failure <- function(expr, env, times) {
  tryCatch(suppressWarnings(.explain(expr, env, times)), error = function(e) NULL)
}


#' Explain an expression that evaluates to a single `FALSE`
#' @noRd
.explain <- function(e, env, times) {
  e <- .strip_parens(e)
  fn <- called_function(e)

  if (fn == "isTRUE") {
    return(.explain(e[[2L]], env, times))
  }
  if (fn == "!") {
    e <- .negate(e[[2L]])
    return(if (called_function(e) != "!") .explain(e, env, times))
  }
  if (fn %in% c("&&", "&", "||", "|")) {
    failing <- Filter(function(part) {
      isFALSE(tryCatch(eval(part, env), error = function(e) NULL))
    }, as.list(e)[-1L])
    return(unlist(lapply(failing, function(part) {
      .explain(part, env, times) %||% paste0(.expr_text(part), " is FALSE.")
    })))
  }
  if (fn %in% c("all", "any")) {
    return(unlist(lapply(.values_args(e), .explain_vector, fn, env, times)))
  }
  if (fn %in% rownames(.comparisons)) {
    e <- .variable_first(e, env)
    op <- called_function(e)
    # max(x) < 1 is the same as all(x < 1), and max(x) > 1 as any(x > 1)
    if (called_function(e[[2L]]) %in% c("max", "min")) {
      upper <- op %in% c("<", "<=")
      if (upper || op %in% c(">", ">=")) {
        how <- if (upper == (called_function(e[[2L]]) == "max")) "all" else "any"
        e[[2L]] <- as.call(c(quote(c), .values_args(e[[2L]])))
        return(.explain_vector(e, how, env, times))
      }
    }
    return(.explain_comparison(e, "all", env, times))
  }
  NULL
}


#' Explain why `all(e)` or `any(e)` is `FALSE`
#'
#' @param how "all" or "any".
#' @returns `NULL` if `e` holds, or cannot be explained.
#' @noRd
.explain_vector <- function(e, how, env, times) {
  e <- .strip_parens(e)
  if (called_function(e) == "!") e <- .negate(e[[2L]])
  is_comparison <- called_function(e) %in% rownames(.comparisons)
  if (is_comparison) e <- .variable_first(e, env)

  # Explain each variable of c(x, y) >= 0, and each side of x >= 0 & y >= 0
  parts <- if (called_function(e) == c(all = "&", any = "|")[[how]]) as.list(e)[-1L] else .split_c(e, env)
  if (length(parts) > 1L) {
    return(unlist(lapply(parts, .explain_vector, how, env, times)))
  }
  e <- parts[[1L]]

  failing <- which(!eval(e, env))
  if (length(failing) == 0L) {
    return(NULL)
  }
  if (is_comparison) {
    return(.explain_comparison(e, how, env, times))
  }

  # Any other condition: the values of its variables where it first fails
  at <- .times_of(e, env, times)
  if (how == "any" || is.null(at)) {
    return(NULL)
  }
  i <- match(at[[failing[[1L]]]], times)
  vars <- Filter(function(v) length(env[[v]]) == length(times), all.vars(e))
  values <- vapply(vars, function(v) paste(v, "is", .format_value(env[[v]][[i]])), character(1))
  paste0(
    .expr_text(e), " first fails at time ", format(times[[i]], digits = 7),
    if (length(values)) paste0(", where ", paste(values, collapse = " and ")), "."
  )
}


#' Explain why a comparison does not hold for all, or any, of its values
#' @noRd
.explain_comparison <- function(e, how, env, times) {
  op <- called_function(e)
  x <- eval(e[[2L]], env)
  limit <- eval(e[[3L]], env)
  if (!is.numeric(x) || !is.numeric(limit)) {
    return(NULL)
  }
  name <- .expr_text(e[[2L]])
  limit_name <- .expr_text(e[[3L]])
  limit_is_number <- length(all.vars(e[[3L]])) == 0L

  if (length(x) == 1L && length(limit) == 1L) {
    return(paste0(
      name, " is ", .format_value(x, limit), ", not ", .comparisons[op, "is"], " ", limit_name,
      if (!limit_is_number) paste0(" (", .format_value(limit, x), ")"), "."
    ))
  }

  at <- .times_of(e, env, times)
  limit_varies <- length(limit) > 1L
  n <- max(length(x), length(limit))
  x <- rep_len(x, n)
  limit <- rep_len(limit, n)
  gap <- abs(x - limit)

  # What should not have happened (all), or should have (any)
  event <- if (how == "all") .comparisons[op, "opposite"] else op
  value <- function(i) {
    if (event == "!=") {
      return(.format_value(gap[[i]]))
    }
    paste0(
      .format_value(x[[i]], limit[[i]]),
      if (!limit_is_number) paste0(" versus ", .format_value(limit[[i]], x[[i]]))
    )
  }
  when <- function(i) if (!is.null(at)) paste0(" at time ", format(at[[i]], digits = 7))

  if (how == "all") {
    failing <- which(!eval(e, env))
    first <- failing[[1L]]
    worst <- setdiff(failing[which.max(gap[failing])], first)
    extreme <- if (limit_varies) "Largest difference" else .comparisons[event, "extreme"]
    out <- paste0(
      name, " first ", .comparisons[event, "crosses"], " ", limit_name, when(first),
      " (", if (event == "!=") "by ", value(first), ")."
    )
  } else {
    worst <- if (event != "!=") which.min(gap)
    extreme <- if (limit_varies) "Closest" else .comparisons[event, "extreme"]
    out <- paste0(name, " never ", .comparisons[event, "crosses"], " ", limit_name, ".")
  }
  if (length(worst) == 1L) {
    out <- paste0(out, " ", extreme, ": ", value(worst), when(worst), ".")
  }
  out
}


#' Time of each value of an expression
#'
#' @returns Numeric vector with one time per value, or `NULL` if the values do not
#'   correspond to times.
#' @noRd
.times_of <- function(e, env, times) {
  e <- .strip_parens(e)
  n <- length(eval(e, env))
  fn <- called_function(e)

  out <- if (is.symbol(e)) {
    times
  } else if (fn == "diff") {
    .times_of(e[[2L]], env, times)[-1L]
  } else if (fn %in% c("[", "head", "tail")) {
    # Take the same subset of the times
    all_times <- .times_of(e[[2L]], env, times)
    if (!is.null(all_times)) {
      e[[2L]] <- all_times
      eval(e, env)
    }
  } else if (is.call(e) && !fn %in% c("sort", "rev", "order", "sample")) {
    args <- lapply(as.list(e)[-1L], function(arg) {
      tryCatch(.times_of(arg, env, times), error = function(e) NULL)
    })
    Find(function(arg) length(arg) == n, args)
  }
  if (length(out) == n) out
}


#' Opposite of a condition
#' @noRd
.negate <- function(e) {
  e <- .strip_parens(e)
  fn <- called_function(e)
  if (fn == "!") {
    e <- e[[2L]]
  } else if (fn %in% rownames(.comparisons)) {
    e[[1L]] <- as.name(.comparisons[fn, "opposite"])
  } else if (fn %in% c("all", "any") && length(e) == 2L) {
    e[[1L]] <- as.name(if (fn == "all") "any" else "all")
    e[[2L]] <- .negate(e[[2L]])
  } else {
    e <- call("!", e)
  }
  e
}


#' Put the side of a comparison with the variable, or that varies in time, first
#' @noRd
.variable_first <- function(e, env) {
  varies <- function(side) length(eval(side, env)) > 1L
  if (length(all.vars(e[[2L]])) == 0L || (!varies(e[[2L]]) && varies(e[[3L]]))) {
    e <- call(.comparisons[called_function(e), "swapped"], e[[3L]], e[[2L]])
  }
  e
}


#' Split a condition on `c(x, y)` into one on `x` and one on `y`
#' @noRd
.split_c <- function(e, env) {
  fn <- called_function(e)
  if (fn == "c") {
    return(do.call(c, lapply(unname(as.list(e)[-1L]), .split_c, env)))
  }
  elementwise <- c("(", "!", "abs", "is.finite", "is.infinite", "is.na", "is.nan")
  if (fn %in% elementwise || (fn %in% rownames(.comparisons) && length(eval(e[[3L]], env)) == 1L)) {
    return(lapply(.split_c(e[[2L]], env), function(part) {
      e[[2L]] <- part
      e
    }))
  }
  list(e)
}


.strip_parens <- function(e) {
  while (called_function(e) == "(") e <- e[[2L]]
  e
}

# Arguments of all(), any(), max() or min(), without `na.rm`
.values_args <- function(e) {
  args <- as.list(e)[-1L]
  unname(args[!rlang::names2(args) %in% "na.rm"])
}

.expr_text <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")

# Four digits, or as many as it takes to tell `x` from `limit`
.format_value <- function(x, limit = x) {
  for (digits in 4:17) {
    out <- format(x, digits = digits)
    if (!is.finite(x) || x == limit || out != format(limit, digits = digits)) break
  }
  out
}
