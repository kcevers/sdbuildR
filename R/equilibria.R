# ==============================================================================
# Equilibria
# ==============================================================================
# equilibria(), phase_plane() and bifurcations() need the model as a function: the
# change in the stocks in a given state. The first part of this file makes it.
# nleqslv finds the equilibria, deSolve the paths in a phase plane, and
# BifurcationKit.jl the bifurcations.
#
# In all three, users give the range of each stock. There are no good grounds for a
# default, and with one, users could think that what lies outside it does not exist.


# --- The model as a function --------------------------------------------------

#' Prepare a model for model_function()
#'
#' @inheritParams update.stockflow
#' @param call Environment of the function that the user called.
#' @returns The model, with the code that simulate() uses in R.
#' @noRd
prepare_analysis <- function(object, call = rlang::caller_env()) {
  object <- sim_settings(object, language = "R", only_stocks = TRUE)
  object <- pre_assemble_components(object)
  check_summary_diagnostics(object, call = call)
  if (!any(object[["variables"]][["type"]] == "stock")) {
    cli::cli_abort("The model has no stocks.", call = call)
  }
  object[["assemble"]][["ode"]] <- compile_ode(object, only_stocks = TRUE)
  object
}


#' The change in the stocks as a function of their values
#'
#' @param object Stock-and-flow model, from prepare_analysis().
#' @param conditions Named list with other values for constants and initial values.
#' @returns List with `change(x)`, a function of a named vector with all stocks; the
#'   initial values, `init`; and the `constants`.
#' @noRd
model_function <- function(object, conditions = NULL) {
  env <- setup_runs(object, 1L, conditions)[[1L]]
  if (inherits(env, "error")) {
    problem <- describe_simulation_error(env, object)
    cli::cli_abort(c("x" = "The constants or initial values cannot be computed.", "i" = "{problem}"), call = NULL)
  }
  eval(parse(text = object[["assemble"]][["ode"]], keep.source = FALSE), env)

  ode <- env[[P[["ode_func_name"]]]]
  constants <- env[[P[["parameter_name"]]]]
  init <- env[[P[["initial_value_name"]]]]
  start <- get(P[["times_name"]], envir = env)[[1L]]
  list(
    change = function(x) {
      stats::setNames(ode(start, x[names(init)], constants)[[1L]], names(init))
    },
    init = init, constants = constants
  )
}


# --- What can move, and within which range ------------------------------------

#' Groups of stocks of which the total never changes
#'
#' Nothing flows in or out of them, such as susceptible + infected + recovered.
#'
#' @inheritParams update.stockflow
#' @returns List with a character vector of names per group.
#' @noRd
fixed_totals <- function(object) {
  stocks <- get_variables_by_type(object, "stock")[["name"]]
  flows <- get_variables_by_type(object, "flow")
  from <- match(flows[["from"]], stocks)
  to <- match(flows[["to"]], stocks)

  # Give stocks that are connected by a flow the same number
  group <- seq_along(stocks)
  for (i in which(!is.na(from) & !is.na(to))) {
    group[group == group[[to[[i]]]]] <- group[[from[[i]]]]
  }
  open <- group[stats::na.omit(c(from[is.na(to)], to[is.na(from)]))]
  groups <- split(stocks, group)
  groups <- groups[!names(groups) %in% open]
  unname(groups[lengths(groups) > 1L])
}


#' Check the range of each stock
#'
#' A stock with one value in `range` is held at that value. Of stocks with a fixed
#' total, one follows from the others. The analyses need only the rest: the free
#' stocks.
#'
#' @inheritParams equilibria
#' @inheritParams prepare_analysis
#' @returns List with the names of all `stocks`, in the order of `range`, and of the
#'   `free` ones, with their range in `lower` and `upper`; the values of the stocks that
#'   are `held`; the groups of stocks with a fixed total in `totals`, and the stock of
#'   each group that `follows`; and the ranges, `range`.
#' @noRd
analysis_system <- function(object, range, call = rlang::caller_env()) {
  stocks <- get_variables_by_type(object, "stock")[["name"]]
  # The results have a column for each stock and constant, next to these
  taken <- c(
    "stability", "type", "kind", "eigenvalues", "stable", "curve", "piece", "period",
    "stock", "path", "own", "change_1", "change_2"
  )
  taken <- intersect(object[["variables"]][["name"]], taken)
  if (length(taken) > 0L) {
    cli::cli_abort(c(
      "x" = "The results have a column called {.val {taken}}, so no variable of the model can have that name.",
      ">" = "Rename it with {.fn change_name}."
    ), call = call)
  }

  range <- check_range(object, range, call = call)
  is_held <- lengths(range) == 1L
  held <- names(range)[is_held]

  # In each group, the stock without a range follows from the others, or else the last
  totals <- Filter(function(group) !any(group %in% held), fixed_totals(object))
  missing <- setdiff(stocks, names(range))
  follows <- vapply(totals, function(group) {
    last(c(intersect(names(range), group), intersect(group, missing)))
  }, character(1))

  if (length(setdiff(missing, follows)) > 0L) {
    example <- paste0(setdiff(stocks, follows), " = c(lowest, highest)", collapse = ", ")
    cli::cli_abort(c(
      "x" = "Give the range of each stock in which to search.",
      ">" = "For example: {.code range = list({example})}.",
      "i" = "One value instead of two holds a stock at that value."
    ), call = call)
  }
  free <- setdiff(names(range), c(held, follows))
  if (length(free) == 0L) {
    cli::cli_abort("At least one stock needs a range, but all are held at one value.", call = call)
  }

  list(
    stocks = c(names(range), setdiff(stocks, names(range))),
    free = free,
    lower = vapply(range[free], `[[`, numeric(1), 1L),
    upper = vapply(range[free], `[[`, numeric(1), 2L),
    held = vapply(range[is_held], as.numeric, numeric(1)),
    totals = totals, follows = follows,
    range = range[!is_held]
  )
}


#' Check a list with ranges
#'
#' @inheritParams analysis_system
#' @param with_constants Can `range` also have constants?
#' @returns `range`, as a list with one or two numbers per name.
#' @noRd
check_range <- function(object, range, with_constants = FALSE, call = rlang::caller_env()) {
  if (is.null(range)) {
    return(list())
  }
  check_named_list(range, "range", "range = list(x = c(0, 1))", call = call)
  stocks <- get_variables_by_type(object, "stock")[["name"]]
  constants <- get_variables_by_type(object, "constant")[["name"]]
  not_allowed <- setdiff(names(range), c(stocks, if (with_constants) constants))
  if (length(not_allowed) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg range} can only contain stocks{if (with_constants) ' and constants'} of the model, not {.val {not_allowed}}.",
      ">" = if (any(not_allowed %in% constants)) "Use {.arg conditions} to change the value of a constant.",
      "i" = "Stocks: {.val {stocks}}.",
      "i" = if (with_constants) "Constants: {.val {constants}}."
    ), call = call)
  }
  ok <- vapply(range, function(r) {
    is.numeric(r) && all(is.finite(r)) && (length(r) == 1L || (length(r) == 2L && r[[1L]] < r[[2L]]))
  }, logical(1))
  if (!all(ok)) {
    cli::cli_abort(c(
      "x" = "The range of {.val {names(range)[!ok]}} must be its lowest and highest value.",
      ">" = "For example: {.code {names(range)[!ok][[1L]]} = c(0, 1)}."
    ), call = call)
  }
  range
}


#' Check that an argument is a list with a unique name for each element
#' @noRd
check_named_list <- function(x, arg, example, call = rlang::caller_env()) {
  names <- names(x)
  if (!is.list(x) || is.null(names) || !all(nzchar(names)) || anyDuplicated(names) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg {arg}} must be a list in which each element has its own name.",
      ">" = "For example: {.code {example}}."
    ), call = call)
  }
  invisible(x)
}


#' Check the conditions of an analysis
#'
#' @inheritParams analysis_system
#' @param conditions Named list with values of constants and initial values, or `NULL`.
#' @param one Must each variable have one value?
#' @returns Data frame with a row per combination of values.
#' @noRd
analysis_conditions <- function(object, conditions, one = FALSE, call = rlang::caller_env()) {
  if (length(conditions) == 0L) {
    return(data.frame(row.names = 1L))
  }
  check_named_list(conditions, "conditions", "conditions = list(k = 1)", call = call)
  allowed <- object[["variables"]][["name"]][object[["variables"]][["type"]] %in% c("constant", "stock")]
  unknown <- setdiff(names(conditions), allowed)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg conditions} can only contain constants and stocks of the model, not {.val {unknown}}.",
      "i" = "Available: {.val {allowed}}."
    ), call = call)
  }
  ok <- vapply(conditions, function(x) {
    is.numeric(x) && length(x) >= 1L && all(is.finite(x)) && (!one || length(x) == 1L)
  }, logical(1))
  if (!all(ok)) {
    cli::cli_abort(
      "{.val {names(conditions)[!ok]}} in {.arg conditions} must have {if (one) 'one value' else 'numbers as values'}.",
      call = call
    )
  }
  expand.grid(conditions, KEEP.OUT.ATTRS = FALSE)
}


#' Check that an argument is a whole number of at least 1
#' @noRd
check_count <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || !isTRUE(x >= 1 && x == round(x))) {
    cli::cli_abort("{.arg {arg}} must be a whole number of at least 1.", call = call)
  }
  invisible(x)
}


#' The change in the free stocks as a function of their values
#'
#' @inheritParams model_function
#' @param system List from analysis_system().
#' @returns List with `all(u)`, which gives the values of all stocks from those of the
#'   free ones; `change(u)`, which gives the change in the free stocks, or `NA` where the
#'   model cannot be computed; and the initial values, `init`.
#' @noRd
free_function <- function(object, system, conditions = NULL) {
  model <- model_function(object, conditions)
  total <- vapply(system[["totals"]], function(group) sum(model[["init"]][group]), numeric(1))
  free <- system[["free"]]
  state <- model[["init"]]
  state[names(system[["held"]])] <- system[["held"]]

  all_stocks <- function(u) {
    state[free] <- u
    for (i in seq_along(total)) {
      follows <- system[["follows"]][[i]]
      state[[follows]] <- total[[i]] - sum(state[setdiff(system[["totals"]][[i]], follows)])
    }
    state
  }
  missing <- stats::setNames(rep(NA_real_, length(free)), free)
  list(
    all = all_stocks,
    change = function(u) {
      tryCatch(suppressWarnings(model[["change"]](all_stocks(u))[free]), error = function(e) missing)
    },
    # With the error, if there is one
    try_change = function(u) model[["change"]](all_stocks(u))[free],
    init = model[["init"]]
  )
}


#' Stop if chance changes the model, and tell if time does
#'
#' @inheritParams free_function
#' @inheritParams prepare_analysis
#' @noRd
check_autonomous <- function(object, system, conditions = NULL, call = rlang::caller_env()) {
  # Not at round numbers, as noise is often multiplied by something that is zero there
  states <- lapply(c(0.371, 0.583, 0.829), function(part) {
    system[["lower"]] + part * (system[["upper"]] - system[["lower"]])
  })
  problem <- NULL
  compute <- function(seed) {
    withr::with_seed(seed, {
      model <- free_function(object, system, conditions)
      lapply(states, function(u) {
        tryCatch(suppressWarnings(model[["try_change"]](u)), error = function(e) {
          problem <<- conditionMessage(e)
          NULL
        })
      })
    })
  }
  first <- compute(1)
  if (all(vapply(first, is.null, logical(1)))) {
    cli::cli_abort(c("x" = "The model cannot be computed in this range.", "i" = "{problem}"), call = call)
  }
  if (!identical(first, compute(2)) || !identical(first, compute(3))) {
    cli::cli_abort(c(
      "x" = "This model depends on chance, so it has no equilibria.",
      ">" = "Set the noise to zero first, for example with {.code conditions = list(sigma = 0)}."
    ), call = call)
  }

  vars <- object[["variables"]]
  eqns <- vars[["eqn"]][vars[["type"]] %in% c("flow", "aux")]
  if (P[["time_name"]] %in% all.names(parse(text = eqns, keep.source = FALSE))) {
    cli::cli_inform(c("!" = "The equations of this model change with time. They are used as they are at the start of the simulation."))
  }
  invisible(NULL)
}


# --- Finding equilibria -------------------------------------------------------

#' Slopes of a function: how each result depends on each value
#'
#' @param f Function of a numeric vector.
#' @param x Where to compute the slopes. All values are in parts of their range.
#' @returns Matrix with a row per result, and a column per value.
#' @noRd
slopes <- function(f, x) {
  columns <- vapply(seq_along(x), function(j) {
    h <- 1e-5 * max(1e-2, abs(x[[j]]))
    (f(replace(x, j, x[[j]] + h)) - f(replace(x, j, x[[j]] - h))) / (2 * h)
  }, numeric(length(x)))
  matrix(columns, length(x))
}


#' Stability of an equilibrium
#'
#' @param values Eigenvalues.
#' @returns Data frame with `stability` and `type`.
#' @noRd
stability_of <- function(values) {
  zero <- 1e-6 * max(Mod(values), 1e-300)
  up <- any(Re(values) > zero)
  down <- any(Re(values) < -zero)
  data.frame(
    stability = if (up) "unstable" else if (all(Re(values) < -zero)) "stable" else "undecided",
    type = if (up && down) "saddle" else if (any(abs(Im(values)) > zero)) "spiral" else "node"
  )
}


#' Typical change in the free stocks, in parts of their range
#'
#' @param change Function from free_function().
#' @param states Matrix with a state per row, in parts of the range.
#' @inheritParams free_function
#' @noRd
typical_change <- function(change, states, system) {
  width <- system[["upper"]] - system[["lower"]]
  size <- apply(states, 1L, function(z) max(abs(change(system[["lower"]] + z * width) / width)))
  speed <- stats::median(size, na.rm = TRUE)
  if (is.finite(speed) && speed > 0) speed else 1
}


#' Find the equilibria for one set of conditions
#'
#' @inheritParams free_function
#' @inheritParams equilibria
#' @returns List with `states`, a matrix with an equilibrium per row and a column per
#'   free stock; `values`, the eigenvalues of each; the `model`, from free_function(); and
#'   `infinite`: are there infinitely many?
#' @noRd
search_equilibria <- function(object, system, conditions, n_starts) {
  model <- free_function(object, system, conditions)
  d <- length(system[["free"]])
  lower <- system[["lower"]]
  width <- system[["upper"]] - lower

  # In parts of the range, from 0 to 1
  starts <- withr::with_seed(1, {
    starts <- matrix(stats::runif(n_starts * d), n_starts)
    # Many equilibria have a stock at zero: use that in some of the states
    zero <- -lower / width
    for (j in which(zero >= 0 & zero <= 1)) {
      at_zero <- seq_len(n_starts) > n_starts / 2 & stats::runif(n_starts) < 0.4
      starts[at_zero, j] <- zero[[j]]
    }
    starts
  })
  speed <- typical_change(model[["change"]], starts, system)
  f <- function(z) {
    out <- unname(model[["change"]](lower + z * width) / width / speed)
    # nleqslv goes back a step if a state cannot be computed
    replace(out, !is.finite(out), 1e10)
  }
  found <- suppressWarnings(nleqslv::searchZeros(starts, f,
    control = list(ftol = 1e-10, allowSingular = TRUE, maxit = 60)
  ))[["x"]]
  found <- if (is.null(found)) matrix(0, 0L, d) else matrix(found, ncol = d)

  equilibria <- lapply(seq_len(nrow(found)), function(i) refine_equilibrium(f, found[i, ]))
  equilibria <- Filter(Negate(is.null), equilibria)
  # Each once
  unique <- list()
  for (new in equilibria) {
    known <- vapply(unique, function(old) max(abs(old[["z"]] - new[["z"]])) < 1e-4, logical(1))
    if (!any(known)) unique <- c(unique, list(new))
  }

  states <- t(vapply(unique, function(e) {
    u <- lower + e[["z"]] * width
    ifelse(abs(u) < 1e-10 * width, 0, u)
  }, numeric(d)))
  list(
    states = matrix(states, ncol = d),
    values = lapply(unique, function(e) as.complex(e[["values"]] * speed)),
    model = model,
    infinite = sum(vapply(unique, `[[`, logical(1), "singular")) > 10L
  )
}


#' Make an equilibrium more precise
#'
#' @param f Function of a state, in parts of the range.
#' @param z State close to an equilibrium.
#' @returns List with the equilibrium, `z`; its eigenvalues, `values`; and `singular`:
#'   does the model also not change when it moves away in some direction? `NULL` if it is
#'   not an equilibrium, or not in the range.
#' @noRd
refine_equilibrium <- function(f, z) {
  result <- suppressWarnings(nleqslv::nleqslv(z, f,
    method = "Newton",
    control = list(ftol = 1e-14, xtol = 1e-14, allowSingular = TRUE)
  ))
  if (max(abs(result[["fvec"]])) <= max(abs(f(z)))) z <- result[["x"]]
  J <- slopes(f, z)
  if (!all(is.finite(J))) {
    return(NULL)
  }
  # At an equilibrium, a next step would be tiny
  s <- svd(J)
  step <- max(abs(crossprod(s[["u"]], f(z))) / pmax(s[["d"]], 1e-5 * max(s[["d"]])))
  # Without any change, the step is 0 / 0
  if (max(s[["d"]]) == 0) step <- if (all(f(z) == 0)) 0 else Inf
  if (step > 1e-6 || any(z < -1e-7 | z > 1 + 1e-7)) {
    return(NULL)
  }
  list(
    z = z, values = eigen(J, only.values = TRUE)[["values"]],
    singular = min(s[["d"]]) <= 1e-6 * max(s[["d"]])
  )
}


#' Find equilibria
#'
#' Find the states in which the stocks of a model no longer change, and whether the
#' model returns to them after a small push.
#'
#' Not all equilibria may be found. The search starts from `n_starts` random states in
#' the range, and goes from each to an equilibrium close by. An equilibrium that is
#' reached from few states can be missed, mostly in models with many stocks or many
#' equilibria. So a result is no proof that there are no others. To check, use a higher
#' `n_starts` or a smaller range, and see whether more are found. Equilibria outside the
#' range are never shown.
#'
#' If nothing flows into or out of a group of stocks, such as the susceptible, infected
#' and recovered people in a closed population, their total stays what it is at the
#' start. One of these stocks then follows from the others, and can be left out of
#' `range`.
#'
#' A model with noise has no equilibria, so set the noise to zero first. In a model
#' that changes with time, the equations are used as they are at the start of the
#' simulation.
#'
#' @inheritParams update.stockflow
#' @param range Named list with the lowest and highest value of each stock, e.g.
#'   `list(prey = c(0, 100), predator = c(0, 50))`. One value instead of two holds a stock
#'   at that value.
#' @param conditions Named list with other values for constants, e.g.
#'   `list(alpha = 0.5)`. With several values, the equilibria are given for each; with
#'   several constants, for each combination. A stock in `conditions` gets another
#'   initial value, which only matters if it is part of a fixed total. Defaults to `NULL`
#'   to use the values in the model.
#' @param n_starts Number of states to search from. Defaults to 300.
#'
#' @returns Data frame with a row per equilibrium: the values in `conditions` (initial
#'   values as `initial_` and the name of the stock), the value of each stock, and
#'   \describe{
#'     \item{stability}{`"stable"` if the model returns to the equilibrium after a small
#'       push, `"unstable"` if it moves away, and `"undecided"` if this cannot be told from
#'       the slopes at the equilibrium, as in a model that is at a bifurcation.}
#'     \item{type}{`"node"`; `"spiral"` if the model circles around the equilibrium while it
#'       moves towards or away from it; or `"saddle"` if it moves towards it from some
#'       directions and away from it in others.}
#'     \item{eigenvalues}{List with the eigenvalues of the slopes at the equilibrium.}
#'   }
#' @export
#' @concept analysis
#' @seealso [phase_plane()], [bifurcations()], [plot.equilibria_stockflow()]
#'
#' @examples
#' sfm <- stockflow("predator_prey")
#' equilibria(sfm, range = list(prey = c(0, 100), predator = c(0, 100)))
#'
#' # The equilibria for several values of a constant. The noise in this model is set
#' # to zero.
#' sfm <- stockflow("cusp")
#' eq <- equilibria(sfm,
#'   range = list(x = c(-3, 3)),
#'   conditions = list(sigma = 0, a = seq(-2, 2, by = 0.25))
#' )
#' plot(eq)
#'
equilibria <- function(object, range, conditions = NULL, n_starts = 300) {
  check_stockflow(object)
  if (missing(range)) range <- NULL
  check_count(n_starts, "n_starts")
  object <- prepare_analysis(object)
  system <- analysis_system(object, range)
  grid <- analysis_conditions(object, conditions)
  check_autonomous(object, system, as.list(grid[1L, , drop = FALSE]))
  equilibria_grid(object, system, grid, n_starts)
}


#' Find the equilibria for each row of a grid
#'
#' @inheritParams search_equilibria
#' @param grid Data frame from analysis_conditions().
#' @returns Data frame of class `equilibria_stockflow`.
#' @noRd
equilibria_grid <- function(object, system, grid, n_starts) {
  infinite <- FALSE
  stocks <- system[["stocks"]]
  # The columns of the stocks have the equilibria, so their initial values need another name
  columns <- grid
  is_stock <- names(grid) %in% stocks
  names(columns)[is_stock] <- paste0("initial_", names(grid)[is_stock])
  out <- lapply(seq_len(nrow(grid)), function(i) {
    found <- search_equilibria(object, system, as.list(grid[i, , drop = FALSE]), n_starts)
    infinite <<- infinite || found[["infinite"]]
    states <- lapply(seq_len(nrow(found[["states"]])), function(k) {
      found[["model"]][["all"]](found[["states"]][k, ])[stocks]
    })
    states <- matrix(as.numeric(unlist(states)), ncol = length(stocks), byrow = TRUE, dimnames = list(NULL, stocks))

    # A stock that follows from the others can have a range too
    inside <- rep(TRUE, nrow(states))
    for (s in intersect(system[["follows"]], names(system[["range"]]))) {
      limits <- system[["range"]][[s]] + c(-1e-7, 1e-7) * diff(system[["range"]][[s]])
      inside <- inside & states[, s] >= limits[[1L]] & states[, s] <= limits[[2L]]
    }
    order <- do.call(order, lapply(stocks, function(s) states[, s]))
    order <- order[inside[order]]

    stability <- do.call(rbind, c(
      list(data.frame(stability = character(), type = character())),
      lapply(found[["values"]], stability_of)
    ))
    out <- cbind(
      columns[rep(i, length(order)), , drop = FALSE],
      as.data.frame(states[order, , drop = FALSE]), stability[order, ]
    )
    out[["eigenvalues"]] <- found[["values"]][order]
    out
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  structure(out,
    class = c("equilibria_stockflow", "data.frame"),
    object = object, system = system, infinite = infinite, n_starts = n_starts,
    varied = names(columns)[vapply(columns, function(x) length(unique(x)) > 1L, logical(1))]
  )
}


#' The range that was searched, as text
#' @noRd
range_text <- function(system) {
  range <- vapply(system[["range"]], function(r) paste(signif(r, 4L), collapse = " to "), character(1))
  held <- system[["held"]]
  paste(c(
    paste(names(range), "from", range),
    if (length(held) > 0L) paste(names(held), "held at", signif(held, 4L))
  ), collapse = ", ")
}


#' Print equilibria
#'
#' @param x Data frame from [equilibria()].
#' @param n Largest number of equilibria to print. Defaults to 30.
#' @param digits Number of digits. Defaults to 4.
#' @param ... Additional arguments (unused)
#'
#' @returns Invisibly returns `x`
#' @export
#' @concept analysis
print.equilibria_stockflow <- function(x, n = 30, digits = 4, ...) {
  system <- attr(x, "system")
  # A selection of rows or columns
  if (is.null(system)) {
    return(NextMethod())
  }
  total <- nrow(x)
  infinite <- isTRUE(attr(x, "infinite"))
  cli::cli_h1(if (infinite) "Equilibria" else "Equilibria ({total})")
  if (total == 0L) {
    cli::cli_alert_info("No equilibria found.")
  } else {
    if (infinite) {
      cli::cli_alert_info("There are infinitely many equilibria, on a line or a surface. These are some of them:")
      n <- min(n, 5)
    }
    # A condition with one value is the same in all rows
    fixed <- setdiff(names(x)[seq_len(match(system[["stocks"]][[1L]], names(x)) - 1L)], attr(x, "varied"))
    shown <- as.data.frame(unclass(x)[setdiff(names(x), c(fixed, "eigenvalues"))])
    if (length(fixed) > 0L) {
      cli::cli_text("With {paste(fixed, '=', signif(vapply(fixed, function(name) x[[name]][[1L]], numeric(1)), 4L))}:")
    }
    print(shown[seq_len(min(n, total)), , drop = FALSE], digits = digits, right = FALSE)
    if (total > n && !infinite) {
      cli::cli_text("... and {total - n} more. Use {.code print(x, n = {total})} to print all.")
    }
  }
  cli::cli_text("Searched {range_text(system)}. There may be equilibria that were not found.")
  invisible(x)
}


#' Plot equilibria for several values of a constant
#'
#' Show how the equilibria depend on a constant. Each point is an equilibrium: filled if
#' it is stable, and open if it is not. [bifurcations()] draws lines instead of points,
#' and finds the exact values at which equilibria appear, disappear or change
#' stability.
#'
#' @param x Data frame from [equilibria()], with several values of one constant.
#' @param stock Stock on the vertical axis. Defaults to the first stock in `range`.
#' @inheritParams plot.simulate_stockflow
#' @param ... Optional parameters: `main`, `sub`, `xlab`, `ylab`, `xlim` and `ylim`.
#'
#' @returns Plotly object
#' @export
#' @concept analysis
#' @seealso [equilibria()]
#' @method plot equilibria_stockflow
#'
#' @examples
#' eq <- equilibria(stockflow("cusp"),
#'   range = list(x = c(-3, 3)),
#'   conditions = list(sigma = 0, a = seq(-2, 2, by = 0.25))
#' )
#' plot(eq)
#'
plot.equilibria_stockflow <- function(x, stock = NULL,
                                      font_family = getOption("sdbuildR.font_family", default = "stix-two-text"),
                                      font_size = 16, show_legend = TRUE, format_label = TRUE, ...) {
  system <- attr(x, "system")
  varied <- attr(x, "varied")
  if (is.null(system) || length(varied) != 1L) {
    cli::cli_abort(c(
      "x" = "This plot needs equilibria for several values of one constant.",
      ">" = "For example: {.code equilibria(object, range, conditions = list(k = seq(0, 1, 0.1)))}."
    ))
  }
  stock <- check_plot_stock(stock, system)
  validate_plot_params(
    show_legend = show_legend, font_family = font_family,
    font_size = font_size, format_label = format_label
  )
  object <- attr(x, "object")
  label <- model_label_lookup(object, format_label)
  dots <- list(...)
  params <- extract_plot_params(dots, list(
    main = object[["meta"]][["name"]], sub = "", xlab = label(varied), ylab = label(stock)
  ))

  pl <- plotly::plot_ly()
  for (stable in c(TRUE, FALSE)) {
    d <- x[(x[["stability"]] == "stable") == stable, , drop = FALSE]
    if (nrow(d) == 0L) next
    pl <- plotly::add_trace(pl,
      x = d[[varied]], y = d[[stock]], type = "scatter", mode = "markers",
      name = if (stable) "Stable equilibrium" else "Equilibrium, not stable",
      marker = list(size = 7, color = if (stable) "black" else "white", line = list(color = "black", width = 1)),
      text = paste(d[["stability"]], d[["type"]]), hoverinfo = "text+x+y", cliponaxis = FALSE
    )
  }
  finish_analysis_plot(pl, params, dots, font_family, font_size, show_legend)
}


# --- Shared by the plots of equilibria, phase planes and bifurcations ---------

# Also different for people who are colour-blind
.analysis_colors <- c("#0072B2", "#D55E00")

#' Check the stock on the vertical axis
#' @noRd
check_plot_stock <- function(stock, system, call = rlang::caller_env()) {
  if (is.null(stock)) {
    return(system[["free"]][[1L]])
  }
  if (!is.character(stock) || length(stock) != 1L || !stock %in% system[["free"]]) {
    cli::cli_abort("{.arg stock} must be one of {.or {.val {system[['free']]}}}.", call = call)
  }
  stock
}


#' Put a row of missing values between groups, so that plotly does not connect them
#' @noRd
separate_groups <- function(df, group) {
  do.call(rbind, lapply(split(df, group, drop = TRUE), function(d) rbind(d, NA)))
}


#' Title, axes, legend and font of the plot of an analysis
#'
#' @param params,dots Finalized parameters from extract_plot_params(), and `list(...)`.
#' @param xlim,ylim Default range of the axes, or `NULL`.
#' @inheritParams plot.simulate_stockflow
#' @noRd
finish_analysis_plot <- function(pl, params, dots, font_family, font_size, show_legend,
                                 xlim = NULL, ylim = NULL) {
  axis <- function(title, range) {
    list(
      title = title, range = unname(range), zeroline = FALSE, showline = TRUE,
      linecolor = "#888888", gridcolor = "#EEEEEE", ticks = "outside"
    )
  }
  theme <- plotly_theme(font_family = font_family, font_size = font_size)
  pl <- plotly::layout(pl,
    title = plot_title(params[["main"]], params[["sub"]], font_size),
    xaxis = axis(params[["xlab"]], dots[["xlim"]] %||% xlim),
    yaxis = axis(params[["ylab"]], dots[["ylim"]] %||% ylim),
    showlegend = show_legend, legend = theme[["legend"]],
    font = theme[["font"]], margin = theme[["margin"]]
  )
  apply_webfont(set_plotly_export_format(pl), font_family)
}
