# ==============================================================================
# Phase planes
# ==============================================================================
# phase_plane() computes everything in the units of the model; the plot method only
# draws. See equilibria.R for the model as a function.


#' Make a phase plane
#'
#' Show how a model with two stocks moves: each point in the plane is a state of the
#' model, with one stock on each axis. [Plot][plot.phase_plane_stockflow()] the result to
#' see
#' * the nullclines: the lines on which one of the stocks does not change;
#' * the equilibria, where the nullclines of both stocks cross (see [equilibria()]);
#' * the path of your model from its initial values, and paths from other starting points;
#' * arrows with the direction in which the model moves.
#'
#' A phase plane needs two stocks that can move. In a model with more stocks, hold the
#' others at one value, e.g. `range = list(x = c(0, 1), y = c(0, 1), z = 0.5)`. The plane
#' then shows how the model would move if these stocks never changed. If stocks have a
#' fixed total, one of them follows from the others (see [equilibria()]), so a model
#' such as SIR with three stocks also has a phase plane.
#'
#' As in [equilibria()], an equilibrium can be missed. Every place where the two
#' nullclines cross is an equilibrium, so the plot shows whether one is missing.
#'
#' @inheritParams equilibria
#' @param range Named list with the lowest and highest value of each stock, which are
#'   also the limits of the axes. The first stock is on the horizontal axis. One value
#'   instead of two holds a stock at that value.
#' @param conditions Named list with other values for constants or initial values, with
#'   one value for each, e.g. `list(alpha = 0.5)`. Defaults to `NULL` to use the values in
#'   the model.
#' @param paths Other starting points from which to simulate: the number of starting
#'   points along each axis, or a data frame with a column for each of the two stocks and
#'   a row per starting point. Use `0` for none. Defaults to 4, which gives 16 paths.
#' @param n_starts Number of states from which to search for equilibria. Defaults to 300.
#'
#' @returns Object of class `phase_plane_stockflow`, which is a list containing:
#' \describe{
#'   \item{stocks}{Names of the two stocks.}
#'   \item{equilibria}{Data frame with the equilibria (see [equilibria()]).}
#'   \item{nullclines}{Data frame with the lines on which each `stock` does not change. A
#'     line can consist of several pieces.}
#'   \item{paths}{Data frame with the values of the stocks over time. `own` is `TRUE` for
#'     the path from the initial values of the model.}
#'   \item{arrows}{Data frame with states, and the change in the stocks in each.}
#'   \item{object}{The model.}
#' }
#' @export
#' @concept analysis
#' @seealso [equilibria()], [bifurcations()], [plot.phase_plane_stockflow()]
#'
#' @examples
#' sfm <- stockflow("predator_prey")
#' pp <- phase_plane(sfm, range = list(prey = c(0, 100), predator = c(0, 100)))
#' pp
#' plot(pp)
#'
#' @examplesIf Sys.getenv("NOT_CRAN") == "true"
#' # In this model of a neuron, more input gives repeated spikes
#' sfm <- stockflow("fitzhugh_nagumo")
#' range <- list(voltage = c(-3, 3), recovery = c(-2, 3))
#' plot(phase_plane(sfm, range, conditions = list(input_current = 0)))
#' plot(phase_plane(sfm, range, conditions = list(input_current = 0.8)))
#'
#' # The total number of people never changes, so two of the three stocks are enough
#' sfm <- stockflow("sir")
#' plot(phase_plane(sfm, range = list(susceptible = c(0, 1e5), infected = c(0, 1e5))))
#'
phase_plane <- function(object, range, conditions = NULL, paths = 4, n_starts = 300) {
  check_stockflow(object)
  if (missing(range)) range <- NULL
  check_count(n_starts, "n_starts")
  object <- prepare_analysis(object)
  system <- analysis_system(object, range)
  free <- system[["free"]]
  if (length(free) != 2L) {
    cli::cli_abort(c(
      "x" = "A phase plane needs two stocks that can move, but here {length(free)} can: {.val {free}}.",
      ">" = if (length(free) > 2L) "Hold the others at one value, for example {.code range = list(..., {free[[3L]]} = 0)}."
    ))
  }
  grid <- analysis_conditions(object, conditions, one = TRUE)
  conditions <- as.list(grid)
  model <- free_function(object, system, conditions)
  starts <- path_starts(paths, system)
  check_autonomous(object, system, conditions)

  # The path of the model itself is the last one
  starts <- rbind(starts, unname(model[["init"]][free]))
  settings <- object[["sim_settings"]]
  duration <- as.numeric(settings[["stop"]]) - as.numeric(settings[["start"]])
  paths <- lapply(seq_len(nrow(starts)), function(i) {
    path <- follow_path(model, system, starts[i, ], duration)
    if (is.null(path)) {
      return(NULL)
    }
    cbind(path = i, own = i == nrow(starts), path)
  })

  structure(
    list(
      stocks = free,
      equilibria = equilibria_grid(object, system, grid, n_starts),
      nullclines = nullclines(model, system),
      paths = do.call(rbind, paths),
      arrows = plane_arrows(model, system),
      conditions = conditions,
      system = system,
      object = object
    ),
    class = "phase_plane_stockflow"
  )
}


#' Starting points of the other paths
#'
#' @inheritParams phase_plane
#' @inheritParams free_function
#' @inheritParams prepare_analysis
#' @returns Matrix with a starting point per row.
#' @noRd
path_starts <- function(paths, system, call = rlang::caller_env()) {
  free <- system[["free"]]
  if (is.data.frame(paths) || is.matrix(paths)) {
    paths <- as.data.frame(paths)
    ok <- all(free %in% names(paths)) && all(vapply(paths[intersect(free, names(paths))], is.numeric, logical(1)))
    if (!ok || anyNA(paths[free])) {
      cli::cli_abort("{.arg paths} must have the columns {.val {free}}, with a number in each row.", call = call)
    }
    return(unname(as.matrix(paths[free])))
  }
  if (!is.numeric(paths) || !isTRUE(all(paths == 0))) check_count(paths, "paths", call = call)
  parts <- (seq_len(paths) - 0.5) / max(paths, 1)
  at <- lapply(free, function(s) system[["lower"]][[s]] + parts * (system[["upper"]][[s]] - system[["lower"]][[s]]))
  unname(as.matrix(expand.grid(at)))
}


#' Follow the model from a state, until it leaves the plane
#'
#' @param model List from free_function().
#' @param from Starting point.
#' @param duration How long to follow it.
#' @inheritParams free_function
#' @returns Data frame with the `time` and both stocks, or `NULL` if it cannot be followed.
#' @noRd
follow_path <- function(model, system, from, duration) {
  # Just past the axes. A path that starts outside them is followed until it goes further
  room <- 0.1 * (system[["upper"]] - system[["lower"]])
  lowest <- pmin(system[["lower"]], from) - room
  highest <- pmax(system[["upper"]], from) + room
  leaves <- function(t, u, p) min((u - lowest) / room, (highest - u) / room)

  out <- NULL
  utils::capture.output(
    out <- tryCatch(
      suppressWarnings(deSolve::ode(
        from, seq(0, duration, length.out = 3001L),
        function(t, u, p) list(unname(model[["change"]](u))), NULL,
        method = "lsoda", rootfun = leaves
      )),
      error = function(e) NULL
    )
  )
  if (!is.null(out)) out <- out[stats::complete.cases(unclass(out)[, 1:3, drop = FALSE]), 1:3, drop = FALSE]
  if (is.null(out) || nrow(out) < 2L) {
    return(NULL)
  }
  # Points at most 0.3% of the plane apart where that is possible, and none in between
  moved <- abs(diff(out[, 2:3, drop = FALSE])) %*% diag(1 / (10 * room))
  part <- floor(c(0, cumsum(apply(moved, 1L, max))) / 0.003)
  out <- out[!duplicated(part) | seq_along(part) == length(part), , drop = FALSE]
  stats::setNames(as.data.frame(unclass(out)), c("time", system[["free"]]))
}


#' The lines on which each stock does not change
#'
#' @inheritParams follow_path
#' @param n Number of states along each axis at which to compute the change.
#' @returns Data frame with the `stock` that does not change, the `piece` of its line,
#'   and the values of both stocks.
#' @noRd
nullclines <- function(model, system, n = 121L) {
  free <- system[["free"]]
  # Until just past the axes, as a nullcline is often at zero
  axes <- lapply(free, function(s) {
    past <- 0.4 * (system[["upper"]][[s]] - system[["lower"]][[s]]) / n
    seq(system[["lower"]][[s]] - past, system[["upper"]][[s]] + past, length.out = n)
  })
  states <- as.matrix(expand.grid(axes))
  change <- apply(states, 1L, model[["change"]])

  lines <- lapply(1:2, function(j) {
    # Without a warning if the stock never changes
    pieces <- suppressWarnings(
      grDevices::contourLines(axes[[1L]], axes[[2L]], matrix(change[j, ], n), levels = 0)
    )
    lapply(seq_along(pieces), function(i) {
      df <- data.frame(free[[j]], i, pieces[[i]][["x"]], pieces[[i]][["y"]])
      stats::setNames(df, c("stock", "piece", free))
    })
  })
  empty <- stats::setNames(data.frame(character(), integer(), numeric(), numeric()), c("stock", "piece", free))
  do.call(rbind, c(list(empty), unlist(lines, recursive = FALSE)))
}


#' The change in the stocks at some states
#'
#' @inheritParams nullclines
#' @returns Data frame with both stocks, and the change in each in `change_1` and
#'   `change_2`.
#' @noRd
plane_arrows <- function(model, system, n = 16L) {
  states <- path_starts(n, system)
  change <- t(apply(states, 1L, model[["change"]]))
  stats::setNames(as.data.frame(cbind(states, change)), c(system[["free"]], "change_1", "change_2"))
}


#' Print a phase plane
#'
#' @param x Object from [phase_plane()].
#' @param ... Optional parameters for [print.equilibria_stockflow()].
#'
#' @returns Invisibly returns `x`
#' @export
#' @concept analysis
print.phase_plane_stockflow <- function(x, ...) {
  cli::cli_h1("Phase Plane: {x[['stocks']][[1L]]} and {x[['stocks']][[2L]]}")
  held <- x[["system"]][["held"]]
  if (length(held) > 0L) {
    cli::cli_text("Held at one value: {paste(names(held), '=', signif(held, 4L))}")
  }
  print(x[["equilibria"]], ...)
  cli::cli_text("Use {.fn plot} to see the plane.")
  invisible(x)
}


#' Plot a phase plane
#'
#' @param x Object from [phase_plane()].
#' @param colors Colours of the two nullclines. A named vector sets those of the stocks
#'   in its names, e.g. `c(prey = "darkgreen")`. Defaults to `NULL` for blue and orange.
#' @inheritParams plot.simulate_stockflow
#' @param ... Optional parameters: `main`, `sub`, `xlab`, `ylab`, `xlim` and `ylim`.
#'
#' @returns Plotly object
#' @export
#' @concept analysis
#' @seealso [phase_plane()]
#' @method plot phase_plane_stockflow
#'
#' @examples
#' pp <- phase_plane(stockflow("predator_prey"),
#'   range = list(prey = c(0, 100), predator = c(0, 100))
#' )
#' plot(pp)
#'
plot.phase_plane_stockflow <- function(x, colors = NULL,
                                       font_family = getOption("sdbuildR.font_family", default = "stix-two-text"),
                                       font_size = 16, show_legend = TRUE, format_label = TRUE, ...) {
  validate_plot_params(
    show_legend = show_legend, colors = colors, font_family = font_family,
    font_size = font_size, format_label = format_label
  )
  stocks <- x[["stocks"]]
  object <- x[["object"]]
  held <- x[["system"]][["held"]]
  label <- model_label_lookup(object, format_label)
  dots <- list(...)
  params <- extract_plot_params(dots, list(
    main = object[["meta"]][["name"]], sub = "", xlab = label(stocks[[1L]]), ylab = label(stocks[[2L]])
  ))
  if (is.null(names(colors))) {
    colors <- stats::setNames(generate_colors(2L, colors %||% .analysis_colors), stocks)
  } else {
    named <- resolve_colors(colors, "Dark 2", stocks)
    colors <- ifelse(stocks %in% names(colors), named, .analysis_colors)
    names(colors) <- stocks
  }

  pl <- add_direction_arrows(plotly::plot_ly(), x)

  # The paths
  for (own in c(FALSE, TRUE)) {
    d <- x[["paths"]][x[["paths"]][["own"]] == own, ]
    if (is.null(d) || nrow(d) == 0L) next
    first <- d[1L, ]
    d <- separate_groups(d, d[["path"]])
    name <- if (own) "Your model" else "Other starting points"
    if (own && length(held) > 0L) name <- paste0(name, ", with ", paste(label(names(held)), "=", signif(held, 3L), collapse = ", "))
    pl <- plotly::add_trace(pl,
      x = d[[stocks[[1L]]]], y = d[[stocks[[2L]]]], type = "scatter", mode = "lines", name = name,
      line = list(color = if (own) "#222222" else "#8A8A8A", width = if (own) 2.5 else 1.2),
      text = paste("Time", signif(d[["time"]], 3L)), hoverinfo = "text+x+y"
    )
    if (own) {
      pl <- plotly::add_trace(pl,
        x = first[[stocks[[1L]]]], y = first[[stocks[[2L]]]], type = "scatter", mode = "markers",
        name = "Start of your model",
        marker = list(size = 13, symbol = "triangle-up", color = "#009E73", line = list(color = "white", width = 1)),
        hoverinfo = "name+x+y", cliponaxis = FALSE
      )
    }
  }

  # The nullclines
  for (j in 1:2) {
    d <- x[["nullclines"]][x[["nullclines"]][["stock"]] == stocks[[j]], ]
    if (nrow(d) == 0L) next
    d <- separate_groups(d, d[["piece"]])
    pl <- plotly::add_trace(pl,
      x = d[[stocks[[1L]]]], y = d[[stocks[[2L]]]], type = "scatter", mode = "lines",
      name = paste(label(stocks[[j]]), "does not change"),
      line = list(color = colors[[j]], width = 2.5, dash = if (j == 1L) "solid" else "dash"), hoverinfo = "name"
    )
  }

  # The equilibria
  for (stable in c(TRUE, FALSE)) {
    d <- x[["equilibria"]]
    d <- d[(d[["stability"]] == "stable") == stable, , drop = FALSE]
    if (nrow(d) == 0L) next
    pl <- plotly::add_trace(pl,
      x = d[[stocks[[1L]]]], y = d[[stocks[[2L]]]], type = "scatter", mode = "markers",
      name = if (stable) "Stable equilibrium" else "Equilibrium, not stable",
      marker = list(size = 12, color = if (stable) "black" else "white", line = list(color = "black", width = 2)),
      text = paste(d[["stability"]], d[["type"]]), hoverinfo = "text+x+y", cliponaxis = FALSE
    )
  }

  finish_analysis_plot(pl, params, dots, font_family, font_size, show_legend,
    xlim = x[["system"]][["range"]][[stocks[[1L]]]], ylim = x[["system"]][["range"]][[stocks[[2L]]]]
  )
}


#' Add arrows with the direction in which a model moves
#'
#' All arrows have the same length, as the speed often differs too much to show.
#'
#' @param pl Plotly object.
#' @param x Object from [phase_plane()].
#' @noRd
add_direction_arrows <- function(pl, x) {
  arrows <- x[["arrows"]]
  width <- x[["system"]][["upper"]] - x[["system"]][["lower"]]
  dx <- arrows[["change_1"]] / width[[1L]]
  dy <- arrows[["change_2"]] / width[[2L]]
  size <- sqrt(dx^2 + dy^2)
  moves <- is.finite(size) & size > 0
  if (!any(moves)) {
    return(pl)
  }
  arrows <- arrows[moves, ]
  dx <- dx[moves] / size[moves] * 0.022
  dy <- dy[moves] / size[moves] * 0.022

  # A point of each arrow, `along` its direction and `across` it
  point <- function(along, across) {
    rbind(
      x = arrows[[1L]] + width[[1L]] * (along * dx - across * dy),
      y = arrows[[2L]] + width[[2L]] * (along * dy + across * dx)
    )
  }
  gap <- matrix(NA_real_, 2L, nrow(arrows), dimnames = list(c("x", "y"), NULL))
  points <- list(point(-1, 0), point(1, 0), point(0.3, 0.4), point(1, 0), point(0.3, -0.4), gap)
  line <- function(axis) as.vector(do.call(rbind, lapply(points, function(p) p[axis, ])))
  plotly::add_trace(pl,
    x = line("x"), y = line("y"), type = "scatter", mode = "lines",
    line = list(color = "#C4C4C4", width = 1), hoverinfo = "skip", name = "Direction", showlegend = FALSE
  )
}
