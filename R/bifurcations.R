# ==============================================================================
# Bifurcations
# ==============================================================================
# BifurcationKit.jl follows the equilibria of a model as a constant changes, and
# finds the bifurcations on the way. It is an extra of the Julia environment (see
# julia_extras()). The Julia side is ext/BifurcationsExt.jl in SystemDynamicsBuildR.jl:
# it gets the same model code as simulate(), and writes what it finds to csv files.
#
# Julia works with stocks and constants in parts of their range: 0 is the lowest and
# 1 the highest value. So a model with one stock in millions and another below 1 is as
# easy as any other. read_bifurcations() goes back to the units of the model.


#' Find bifurcations
#'
#' Find the values of a constant at which the behaviour of a model changes in kind:
#' where equilibria appear, disappear or change stability. Many models with a sudden
#' and lasting change, such as a collapse that does not reverse when its cause is taken
#' away, have such a value.
#'
#' This needs Julia, and a part of the Julia environment that is not installed by
#' default. Install it once with `install_julia_env(extras = "bifurcations")`. The
#' first use in an R session takes some seconds longer, as Julia has to load it.
#'
#' The equilibria are followed with the Julia package BifurcationKit.jl (Veltz, 2020).
#' If you use this function in a publication, please also cite BifurcationKit.jl.
#'
#' @section Not all bifurcations may be found:
#' BifurcationKit.jl follows the equilibria that [equilibria()] finds at `n_values`
#' values of the constant. If a branch of equilibria is missed there, its bifurcations
#' are missed too. So a result is no proof that there are no others. To check, use a
#' higher `n_values` or `n_starts`, or a smaller range, and see whether more are found.
#'
#' With two constants, a curve starts from a bifurcation of the first constant, at the
#' value that the second has in the model. Without a bifurcation there, no curve is
#' found. Only saddle-node and Hopf bifurcations are followed.
#'
#' @section Types of bifurcation:
#' * `"saddle-node"`: two equilibria, usually one stable and one unstable, meet and
#'   disappear.
#' * `"transcritical"`: two equilibria cross and exchange their stability.
#' * `"pitchfork"`: one equilibrium becomes three.
#' * `"Hopf"`: an equilibrium becomes unstable (or stable) and a cycle starts there, in
#'   which the stocks go up and down forever. In `kind`, `"supercritical"` means that this
#'   cycle is stable, so the model starts to follow it with small swings;
#'   `"subcritical"` means that it is unstable, so the model moves to something further
#'   away.
#' * `"other"`: another type, or a type that could not be determined.
#'
#' @inheritParams equilibria
#' @param range Named list with the lowest and highest value of each stock, and of the
#'   constant to change, e.g. `list(prey = c(0, 100), alpha = c(0, 1))`. With two
#'   constants, the bifurcations of the first are followed as the second changes too.
#'   One value instead of two holds a stock at that value.
#' @param conditions Named list with other values for the other constants, with one value
#'   for each, e.g. `list(sigma = 0)`. Defaults to `NULL` to use the values in the model.
#' @param cycles If `TRUE`, also follow the cycles that start at Hopf bifurcations.
#'   Defaults to `FALSE`.
#' @param n_values Number of values of the constant at which to search for equilibria to
#'   follow. Defaults to 11.
#' @param n_starts Number of states from which to search for equilibria at each of these
#'   values. Defaults to 30.
#' @param quiet If `TRUE`, suppress informational messages, e.g. about starting Julia.
#'   Defaults to `FALSE`.
#'
#' @returns Object of class `bifurcations_stockflow`, which is a list containing:
#' \describe{
#'   \item{points}{Data frame with the `type` and `kind` of each bifurcation, the value of
#'     the constant, and the stocks that can move.}
#'   \item{equilibria}{Data frame with the equilibria that were followed, and whether they
#'     are `stable`. Each `curve` can consist of several pieces within the range.}
#'   \item{cycles}{Data frame with the lowest and highest value of the stocks in each
#'     cycle, its `period`, and whether it is `stable`.}
#'   \item{curves}{Data frame with the values of both constants at which there is a
#'     bifurcation, if `range` has two constants.}
#'   \item{not_located, not_followed}{Values of the constant near which bifurcations may be
#'     missing, because two branches are too close together, or because equilibria could
#'     not be followed.}
#'   \item{log}{Messages of BifurcationKit.jl.}
#'   \item{object}{The model.}
#' }
#' @export
#' @concept analysis
#' @seealso [equilibria()], [phase_plane()], [plot.bifurcations_stockflow()],
#'   [install_julia_env()]
#' @references Veltz, R. (2020). *BifurcationKit.jl*. <https://hal.science/hal-02902346>
#'
#' @examples
#' \dontrun{
#' # Once
#' install_julia_env(extras = "bifurcations")
#'
#' # With b = 2, there are two stable equilibria for values of a around 0
#' sfm <- stockflow("cusp")
#' b <- bifurcations(sfm,
#'   range = list(x = c(-3, 3), a = c(-3, 3)),
#'   conditions = list(sigma = 0)
#' )
#' b
#' plot(b)
#'
#' # How this depends on b
#' b <- bifurcations(sfm,
#'   range = list(x = c(-3, 3), a = c(-3, 3), b = c(-1, 3)),
#'   conditions = list(sigma = 0)
#' )
#' plot(b)
#'
#' # The input at which a neuron starts and stops to spike, and the size of the spikes
#' b <- bifurcations(stockflow("fitzhugh_nagumo"),
#'   range = list(voltage = c(-3, 3), recovery = c(-2, 3), input_current = c(0, 2)),
#'   cycles = TRUE
#' )
#' plot(b)
#' }
bifurcations <- function(object, range, conditions = NULL, cycles = FALSE,
                         n_values = 11, n_starts = 30, quiet = FALSE) {
  check_stockflow(object)
  if (missing(range)) range <- NULL
  check_count(n_values, "n_values")
  check_count(n_starts, "n_starts")
  if (!rlang::is_bool(cycles)) {
    cli::cli_abort("{.arg cycles} must be {.code TRUE} or {.code FALSE}.")
  }
  in_julia <- sim_settings(object, language = "Julia")
  object <- prepare_analysis(object)

  # The constants to change
  range <- check_range(object, range, with_constants = TRUE)
  is_varied <- names(range) %in% get_variables_by_type(object, "constant")[["name"]]
  varied <- range[is_varied]
  if (!length(varied) %in% 1:2 || any(lengths(varied) != 2L)) {
    cli::cli_abort(c(
      "x" = "{.arg range} must have the lowest and highest value of one or two constants.",
      ">" = "For example: {.code range = list(x = c(0, 1), k = c(0, 2))}, for a stock {.code x} and a constant {.code k}.",
      "i" = "Constants: {.val {get_variables_by_type(object, 'constant')[['name']]}}."
    ))
  }
  system <- analysis_system(object, range[!is_varied])
  conditions <- as.list(analysis_conditions(object, conditions, one = TRUE))
  both <- intersect(names(varied), names(conditions))
  if (length(both) > 0L) {
    cli::cli_abort("{.val {both}} cannot be in both {.arg range} and {.arg conditions}.")
  }
  check_autonomous(object, system, c(lapply(varied, `[[`, 1L), conditions))

  now <- model_function(object, conditions)[["constants"]][names(varied)]
  second <- second_constant(varied, now)
  starts <- branch_starts(object, system, varied, conditions, n_values, n_starts)

  use_julia_extra("bifurcations", quiet = quiet)
  dir <- tempfile("bifurcations")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  follow_branches(in_julia, system, varied, conditions, starts, second, cycles, dir)

  found <- read_bifurcations(dir, system, varied, starts)
  structure(
    c(found, list(
      varied = varied, now = unlist(now), conditions = conditions, cycles_asked = cycles,
      system = system, object = object
    )),
    class = "bifurcations_stockflow"
  )
}


#' The value of the second constant while the first one changes
#'
#' @param varied List with the range of one or two constants.
#' @param now List with their values in the model.
#' @inheritParams prepare_analysis
#' @returns Number, in parts of the range.
#' @noRd
second_constant <- function(varied, now, call = rlang::caller_env()) {
  if (length(varied) == 1L) {
    return(0)
  }
  name <- names(varied)[[2L]]
  part <- (now[[name]] - varied[[name]][[1L]]) / diff(varied[[name]])
  if (part < 0 || part > 1) {
    cli::cli_abort(c(
      "x" = "The range of {.val {name}} must contain its value in the model, {signif(now[[name]], 4L)}.",
      "i" = "The bifurcations of {.val {names(varied)[[1L]]}} are followed from there."
    ), call = call)
  }
  part
}


#' Equilibria at some values of the constant, to follow from there
#'
#' @inheritParams bifurcations
#' @inheritParams free_function
#' @inheritParams second_constant
#' @returns List with `states`, a matrix with the value of the constant and of the free
#'   stocks per row, all in parts of their range; and `speed`, the typical change.
#' @noRd
branch_starts <- function(object, system, varied, conditions, n_values, n_starts, call = rlang::caller_env()) {
  name <- names(varied)[[1L]]
  lower <- system[["lower"]]
  width <- system[["upper"]] - lower
  # Not at round numbers, as bifurcations are often there
  parts <- (seq_len(n_values) - 0.487) / n_values
  values <- varied[[1L]][[1L]] + parts * diff(varied[[1L]])

  states <- lapply(seq_along(values), function(i) {
    at <- c(stats::setNames(list(values[[i]]), name), conditions)
    found <- search_equilibria(object, system, at, n_starts)
    if (found[["infinite"]]) {
      cli::cli_abort(c(
        "x" = "There are infinitely many equilibria at {name} = {signif(values[[i]], 4L)}, so they cannot be followed.",
        "i" = "Is there a stock that never changes? Hold it at one value in {.arg range}."
      ), call = call)
    }
    n <- nrow(found[["states"]])
    cbind(rep(parts[[i]], n), t((t(found[["states"]]) - lower) / width))
  })
  states <- do.call(rbind, states)
  if (nrow(states) == 0L) {
    cli::cli_abort(c(
      "x" = "No equilibria were found in this range, so there is nothing to follow.",
      ">" = "Try a wider range of the stocks, or a higher {.arg n_starts}."
    ), call = call)
  }

  middle <- c(stats::setNames(list(values[[(n_values + 1) %/% 2]]), name), conditions)
  sample <- withr::with_seed(1, matrix(stats::runif(100L * length(width)), 100L))
  change <- free_function(object, system, middle)[["change"]]
  list(states = states, speed = typical_change(change, sample, system))
}


#' Follow the equilibria in Julia
#'
#' @param object Stock-and-flow model, with Julia as its language.
#' @inheritParams branch_starts
#' @param starts List from branch_starts().
#' @param second Number from second_constant().
#' @param cycles Also follow cycles?
#' @param dir Folder for the results.
#' @noRd
follow_branches <- function(object, system, varied, conditions, starts, second, cycles, dir,
                            call = rlang::caller_env()) {
  # The constants to change are among the values that the code reads
  code <- julia_script(object, as.data.frame(c(lapply(varied, `[[`, 1L), conditions)))
  settings <- object[["sim_settings"]]
  stocks <- get_variables_by_type(code[["object"]], "stock")[["name"]]
  # As lists, or a single number would not be a vector in Julia
  numbers <- function(x) as.list(unname(as.numeric(x)))
  index <- function(names) numbers(match(names, stocks))
  group <- vapply(stocks, function(s) {
    max(0L, which(vapply(system[["totals"]], function(total) s %in% total, logical(1))))
  }, integer(1))

  tryCatch(
    julia_call(
      "SystemDynamicsBuildR.bifurcations", code[["model"]], code[["setup"]],
      numbers(code[["values"]][["values"]]), numbers(match(names(varied), code[["values"]][["names"]])),
      numbers(vapply(varied, `[[`, numeric(1), 1L)), numbers(vapply(varied, `[[`, numeric(1), 2L)),
      length(stocks), index(system[["free"]]), numbers(system[["lower"]]),
      numbers(system[["upper"]] - system[["lower"]]), index(names(system[["held"]])),
      numbers(system[["held"]]), numbers(group), index(system[["follows"]]), starts[["speed"]],
      numbers(c(settings[["start"]], settings[["stop"]], settings[["dt"]])),
      numbers(starts[["states"]]), second, cycles, normalizePath(dir, winslash = "/")
    ),
    error = function(e) {
      # Julia adds many lines about where it happened
      problem <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1L]]
      problem <- utils::head(problem[nzchar(trimws(problem))], 5L)
      cli::cli_abort(c(
        "x" = "The model could not be analysed in Julia.",
        "i" = "{paste(problem, collapse = ' ')}"
      ), call = call)
    }
  )
  invisible(NULL)
}


#' Read what Julia found, in the units of the model
#'
#' @inheritParams follow_branches
#' @returns List with the data frames of bifurcations().
#' @noRd
read_bifurcations <- function(dir, system, varied, starts) {
  free <- system[["free"]]
  first <- names(varied)[[1L]]
  lower <- c(vapply(varied, `[[`, numeric(1), 1L), system[["lower"]])
  width <- c(vapply(varied, diff, numeric(1)), system[["upper"]] - system[["lower"]])

  read <- function(file, prefix = "") {
    path <- file.path(dir, file)
    header <- strsplit(readLines(path, 1L), ",", fixed = TRUE)[[1L]]
    # Text also if a column is empty
    text <- intersect(header, c("type", "kind", "stable"))
    x <- utils::read.csv(path, colClasses = stats::setNames(rep("character", length(text)), text))
    if ("stable" %in% text) x[["stable"]] <- x[["stable"]] == "true"

    # The columns p and q are the constants, and u1, u2, ... the stocks
    julia <- c(c("p", "q")[seq_along(varied)], paste0(rep(if (nzchar(prefix[[1L]])) prefix else "u", each = length(free)), seq_along(free)))
    name <- c(names(varied), paste0(rep(ifelse(nzchar(prefix), c(low = "lowest_", high = "highest_")[prefix], ""), each = length(free)), free))
    variable <- c(names(varied), rep(free, length(prefix)))
    present <- julia %in% names(x)
    x <- cut_at_edges(x, julia[present])
    for (i in which(present)) {
      x[[julia[[i]]]] <- lower[[variable[[i]]]] + x[[julia[[i]]]] * width[[variable[[i]]]]
    }
    names(x)[match(julia[present], names(x))] <- name[present]
    x[["q"]] <- NULL
    rownames(x) <- NULL
    x
  }

  points <- read("points.csv")
  points <- points[order(points[[first]]), , drop = FALSE]
  rownames(points) <- NULL

  # Is each equilibrium that Julia started from on one of the curves?
  curves <- utils::read.csv(file.path(dir, "curves.csv"))
  curves <- t(as.matrix(curves[c("p", paste0("u", seq_along(free)))]))
  followed <- apply(starts[["states"]], 1L, function(start) {
    ncol(curves) > 0L && min(apply(abs(curves - start), 2L, max)) < 0.02
  })
  log <- readLines(file.path(dir, "log.txt"))
  not_located <- as.numeric(sub("NOT LOCATED,", "", grep("^NOT LOCATED,", log, value = TRUE), fixed = TRUE))
  value <- function(part) unname(lower[[first]] + part * width[[first]])

  list(
    points = points,
    equilibria = read("curves.csv"),
    cycles = read("cycles.csv", c("low", "high")),
    curves = if (length(varied) == 2L) read("two.csv"),
    not_located = value(unique(signif(not_located, 3L))),
    not_followed = value(unique(starts[["states"]][!followed, 1L])),
    log = log
  )
}


#' Keep what is between 0 and 1
#'
#' A curve that leaves the range is cut at the edge. If it comes back, that is a new
#' piece.
#'
#' @param x Data frame, with its points in order if it has a column `curve`.
#' @param columns Names of the columns that have to be between 0 and 1.
#' @returns `x`, with a column `piece` if it has a column `curve`.
#' @noRd
cut_at_edges <- function(x, columns) {
  is_curve <- !is.null(x[["curve"]])
  edge <- if (is_curve) 1e-9 else 1e-6
  inside <- rowSums(x[columns] < -edge | x[columns] > 1 + edge) == 0
  if (!is_curve || nrow(x) == 0L) {
    return(x[inside, , drop = FALSE])
  }

  n <- nrow(x)
  same_curve <- x[["curve"]][-1L] == x[["curve"]][-n]
  crossing <- which(same_curve & inside[-1L] != inside[-n])
  if (length(crossing) == 0L) {
    x[["piece"]] <- cumsum(c(TRUE, !same_curve))
    return(x[inside, , drop = FALSE])
  }

  # Between a point inside and one outside: the point where the curve crosses the edge
  within <- ifelse(inside[crossing], crossing, crossing + 1L)
  beyond <- ifelse(inside[crossing], crossing + 1L, crossing)
  a <- as.matrix(x[within, columns, drop = FALSE])
  b <- as.matrix(x[beyond, columns, drop = FALSE])
  part <- ifelse(b > 1, (1 - a) / (b - a), ifelse(b < 0, a / (a - b), 1))
  part <- pmax(0, apply(part, 1L, min))
  part <- pmin(1, part)
  ends <- x[within, ]
  ends[columns] <- a + part * (b - a)

  # A piece starts where a curve starts, or comes back into the range
  sorted <- order(c(seq_len(n), crossing + 0.5))
  starts <- c(TRUE, !same_curve, !inside[crossing])[sorted]
  kept <- c(inside, rep(TRUE, length(crossing)))[sorted]
  out <- rbind(x, ends)[sorted, ]
  out[["piece"]] <- cumsum(starts)
  out[kept, , drop = FALSE]
}


#' Print bifurcations
#'
#' @param x Object from [bifurcations()].
#' @param digits Number of digits. Defaults to 5.
#' @param ... Additional arguments (unused)
#'
#' @returns Invisibly returns `x`
#' @export
#' @concept analysis
print.bifurcations_stockflow <- function(x, digits = 5, ...) {
  points <- x[["points"]]
  varied <- x[["varied"]]
  first <- names(varied)[[1L]]

  cli::cli_h1("Bifurcations ({nrow(points)})")
  if (nrow(points) == 0L) {
    cli::cli_alert_info("No bifurcations found.")
  } else {
    if (!any(nzchar(points[["kind"]]))) points[["kind"]] <- NULL
    print(points, digits = digits, right = FALSE)
  }
  looked <- vapply(varied, function(v) paste(signif(v, 4L), collapse = " to "), character(1))
  looked <- paste(names(varied), "from", looked, collapse = " and ")
  cli::cli_text("Looked at {looked}, with {range_text(x[['system']])}. There may be bifurcations that were not found.")

  if (length(x[["not_located"]]) > 0L) {
    cli::cli_alert_warning("Near {first} = {signif(x[['not_located']], 4L)}, two branches are too close together to follow. Try a smaller range.")
  }
  if (length(x[["not_followed"]]) > 0L) {
    cli::cli_alert_warning("Not all equilibria at {first} = {signif(x[['not_followed']], 3L)} could be followed, so bifurcations may be missing. See {.code $log} for the errors.")
  }
  if (x[["cycles_asked"]] && nrow(x[["cycles"]]) == 0L && any(points[["type"]] == "Hopf")) {
    cli::cli_alert_warning("The cycles could not be followed. See {.code $log} for the errors.")
  }
  if (length(varied) == 2L) {
    second <- names(varied)[[2L]]
    if (nrow(x[["curves"]]) == 0L) {
      cli::cli_alert_warning("There are no curves. They start from a saddle-node or Hopf bifurcation at {second} = {signif(x[['now']][[second]], 4L)}, its value in the model, and none was found. Try the two constants in the other order.")
    }
    if (any(points[["type"]] %in% c("transcritical", "pitchfork"))) {
      cli::cli_alert_info("With two constants, only saddle-node and Hopf bifurcations are followed.")
    }
  }
  invisible(x)
}


#' Plot bifurcations
#'
#' With one constant, show the equilibria for each of its values: solid lines are stable
#' equilibria, and dashed lines are not. The bifurcations are marked. If cycles were
#' followed, dots show the lowest and highest value of the stock in each.
#'
#' With two constants, show the values of both at which there is a bifurcation. These
#' lines divide the plane into areas in which the model behaves in different ways.
#'
#' @param x Object from [bifurcations()].
#' @param stock Stock on the vertical axis, for a result with one constant. Defaults to
#'   the first stock in `range`.
#' @inheritParams plot.simulate_stockflow
#' @param ... Optional parameters: `main`, `sub`, `xlab`, `ylab`, `xlim` and `ylim`.
#'
#' @returns Plotly object
#' @export
#' @concept analysis
#' @seealso [bifurcations()]
#' @method plot bifurcations_stockflow
#'
#' @examples
#' \dontrun{
#' b <- bifurcations(stockflow("cusp"),
#'   range = list(x = c(-3, 3), a = c(-3, 3)),
#'   conditions = list(sigma = 0)
#' )
#' plot(b)
#' }
plot.bifurcations_stockflow <- function(x, stock = NULL,
                                        font_family = getOption("sdbuildR.font_family", default = "stix-two-text"),
                                        font_size = 16, show_legend = TRUE, format_label = TRUE, ...) {
  validate_plot_params(
    show_legend = show_legend, font_family = font_family,
    font_size = font_size, format_label = format_label
  )
  varied <- x[["varied"]]
  two <- length(varied) == 2L
  stock <- check_plot_stock(stock, x[["system"]])
  label <- model_label_lookup(x[["object"]], format_label)
  dots <- list(...)
  params <- extract_plot_params(dots, list(
    main = x[["object"]][["meta"]][["name"]], sub = "", xlab = label(names(varied)[[1L]]),
    ylab = label(if (two) names(varied)[[2L]] else stock)
  ))
  pl <- if (two) plot_two_constants(x) else plot_one_constant(x, stock)
  finish_analysis_plot(pl, params, dots, font_family, font_size, show_legend,
    xlim = varied[[1L]], ylim = if (two) varied[[2L]]
  )
}


#' Name of a type of bifurcation, for the legend
#' @noRd
bifurcation_label <- function(type) {
  paste0(toupper(substr(type, 1L, 1L)), substring(type, 2L), " bifurcation")
}


#' @noRd
plot_two_constants <- function(x) {
  first <- names(x[["varied"]])[[1L]]
  second <- names(x[["varied"]])[[2L]]
  colors <- c("saddle-node" = .analysis_colors[[1L]], Hopf = .analysis_colors[[2L]])
  dash <- c("saddle-node" = "solid", Hopf = "dash")

  pl <- plotly::plot_ly()
  for (type in intersect(names(colors), x[["curves"]][["type"]])) {
    d <- x[["curves"]][x[["curves"]][["type"]] == type, ]
    d <- separate_groups(d, d[["piece"]])
    pl <- plotly::add_trace(pl,
      x = d[[first]], y = d[[second]], type = "scatter", mode = "lines", name = bifurcation_label(type),
      line = list(color = colors[[type]], width = 2.5, dash = dash[[type]])
    )
  }
  now <- x[["now"]]
  plotly::add_trace(pl,
    x = now[[1L]], y = now[[2L]], type = "scatter", mode = "markers",
    name = paste0("Your model now (", paste(names(now), "=", signif(now, 3L), collapse = ", "), ")"),
    marker = list(color = "black", size = 9)
  )
}


#' @noRd
plot_one_constant <- function(x, stock) {
  first <- names(x[["varied"]])[[1L]]
  pl <- plotly::plot_ly()

  # The equilibria. A line changes where the stability does
  for (stable in c(TRUE, FALSE)) {
    runs <- lapply(split(x[["equilibria"]], x[["equilibria"]][["piece"]]), function(d) {
      run <- cumsum(c(TRUE, diff(d[["stable"]]) != 0))
      lapply(unique(run[d[["stable"]] == stable]), function(r) {
        # Until the first point of the next run, so that there is no gap
        rows <- range(which(run == r)) + c(0L, 1L)
        rbind(d[seq(rows[[1L]], min(nrow(d), rows[[2L]])), ], NA)
      })
    })
    d <- do.call(rbind, unlist(runs, recursive = FALSE))
    if (is.null(d)) next
    pl <- plotly::add_trace(pl,
      x = d[[first]], y = d[[stock]], type = "scatter", mode = "lines",
      name = if (stable) "Stable equilibrium" else "Equilibrium, not stable",
      line = list(
        color = if (stable) "black" else "#888888",
        width = if (stable) 2.5 else 1.5, dash = if (stable) "solid" else "dash"
      )
    )
  }

  for (stable in c(TRUE, FALSE)) {
    d <- x[["cycles"]][x[["cycles"]][["stable"]] == stable, ]
    if (nrow(d) == 0L) next
    pl <- plotly::add_trace(pl,
      x = rep(d[[first]], 2L), y = c(d[[paste0("lowest_", stock)]], d[[paste0("highest_", stock)]]),
      type = "scatter", mode = "markers",
      name = paste(if (stable) "Stable cycle" else "Unstable cycle", "(lowest and highest)"),
      text = paste("Period", signif(rep(d[["period"]], 2L), 4L)), hoverinfo = "text+x+y",
      marker = list(
        size = 5, color = if (stable) .analysis_colors[[2L]] else "white",
        line = list(color = .analysis_colors[[2L]], width = 1)
      )
    )
  }

  symbols <- c("saddle-node" = "circle", transcritical = "x", pitchfork = "diamond", Hopf = "square", other = "star")
  for (type in intersect(names(symbols), x[["points"]][["type"]])) {
    d <- x[["points"]][x[["points"]][["type"]] == type, ]
    pl <- plotly::add_trace(pl,
      x = d[[first]], y = d[[stock]], type = "scatter", mode = "markers", name = bifurcation_label(type),
      cliponaxis = FALSE,
      marker = list(size = 11, symbol = symbols[[type]], color = .analysis_colors[[1L]], line = list(color = "white", width = 1))
    )
  }
  pl
}
