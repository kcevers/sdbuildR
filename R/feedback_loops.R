#' Find feedback loops
#'
#' List the feedback loops of a model. A feedback loop is a path along which a
#' variable influences itself, such as `infected -> new_infections -> infected`.
#'
#' An arrow means that the first variable is in the equation of the second, or that
#' the first is a flow into or out of the second. The equation of a stock is its
#' initial value, which is only used at the start, so it is not part of a loop.
#'
#' The loops are not labelled as reinforcing (positive) or balancing (negative), as
#' this can change during a simulation. For example, a growing population can
#' reinforce its own growth when it is small, and limit it when it is large.
#'
#' @inheritParams update.stockflow
#' @param name Only list loops through this variable. With several variables, only
#'   loops through all of them. Defaults to `NULL` for all loops.
#' @param max_length Only list loops of at most this number of different variables.
#'   Defaults to `NULL` for all loops, or, in models with more than 1,000 loops, the
#'   shortest ones. Use `Inf` to list all loops of such a model, which can take long.
#'
#' @returns Data frame with the feedback loops from short to long. `loop` starts and ends
#'   with the same variable, to show that the loop is closed. `variables` is the number
#'   of different variables in the loop.
#' @concept build
#' @export
#' @seealso [dependencies()]
#'
#' @examples
#' sfm <- stockflow("predator_prey")
#' feedback_loops(sfm)
#'
#' # Only loops through both stocks
#' feedback_loops(sfm, name = c(predator, prey))
#'
feedback_loops <- function(object, name = NULL, max_length = NULL) {
  name <- .name_expr_to_char(rlang::enexpr(name), rlang::caller_env())
  check_stockflow(object)

  if (!is.null(name)) {
    name <- .validate_name_arg(name)
    .check_in_model(name, get_model_var(object))
  }
  if (!is.null(max_length) && !(is.numeric(max_length) && length(max_length) == 1L && isTRUE(max_length >= 1))) {
    cli::cli_abort("{.arg max_length} must be a number of at least 1.")
  }

  loops <- .find_loops(.links(object), max_length)
  loops <- Filter(function(loop) all(name %in% loop), loops)

  # Start each loop at its first stock, in the order of the model
  vars <- object[["variables"]]
  positions <- vars[["name"]][order(vars[["type"]] != "stock")]
  loops <- lapply(loops, function(loop) {
    start <- which.min(match(loop, positions))
    c(loop[start:length(loop)], loop[seq_len(start)])
  })
  start <- vapply(loops, function(loop) match(loop[[1L]], positions), integer(1))
  text <- vapply(loops, paste, character(1), collapse = " -> ")

  out <- data.frame(loop = text, variables = lengths(loops) - 1L)
  out <- out[order(out[["variables"]], start, text, method = "radix"), ]
  rownames(out) <- NULL
  structure(out, class = c("feedback_loops_stockflow", "data.frame"))
}


#' Links between the variables that change during a simulation
#'
#' @inheritParams update.stockflow
#' @returns Data frame with a row per link: `from` influences `to`.
#' @noRd
.links <- function(object) {
  vars <- object[["variables"]]
  stocks <- vars[["name"]][vars[["type"]] == "stock"]
  computed <- vars[["name"]][vars[["type"]] %in% c("flow", "aux", "lookup")]

  # Without the names of functions: a lookup that is called, as in effect(x), only
  # passes on the influence of x, not that of its source
  deps <- .dependencies(object, only_model_var = FALSE)
  deps <- deps[names(deps) %in% computed]
  links <- data.frame(
    from = as.character(unlist(deps, use.names = FALSE)),
    to = rep(as.character(names(deps)), lengths(deps))
  )
  links <- links[links[["from"]] %in% c(stocks, computed), ]

  flows <- vars[vars[["type"]] == "flow", ]
  flow_links <- data.frame(
    from = rep(flows[["name"]], 2L),
    to = c(flows[["to"]], flows[["from"]])
  )
  unique(rbind(links, flow_links[flow_links[["to"]] %in% stocks, ]))
}


#' Find all paths that return to where they started
#'
#' @param links Data frame from `.links()`.
#' @param max_length Largest number of variables in a loop, or `NULL` for the shortest
#'   loops up to `limit`.
#' @param limit Largest number of loops if `max_length` is `NULL`.
#' @returns List with a character vector of variable names per loop.
#' @noRd
.find_loops <- function(links, max_length = NULL, limit = 1000L) {
  if (nrow(links) == 0L) {
    return(list())
  }
  graph <- igraph::graph_from_data_frame(links)
  cycles <- function(min, max) {
    lapply(igraph::simple_cycles(graph, min = min, max = max)[["vertices"]], names)
  }
  if (!is.null(max_length)) {
    return(cycles(NULL, if (is.finite(max_length)) max_length))
  }

  # From short to long, as the number of loops can explode in large models
  loops <- list()
  for (n in seq_len(max(igraph::components(graph, mode = "strong")[["csize"]]))) {
    new <- cycles(n, n)
    if (length(loops) > 0L && length(loops) + length(new) > limit) {
      cli::cli_inform(c(
        "!" = "This model has more than {format(limit, big.mark = ',')} feedback loops. Only loops of at most {max(lengths(loops))} variables are listed.",
        ">" = "Use {.arg max_length} to list longer loops."
      ))
      break
    }
    loops <- c(loops, new)
  }
  loops
}


#' Print feedback loops
#'
#' @param x Data frame from [feedback_loops()].
#' @param n Largest number of loops to print.
#' @param ... Additional arguments (unused)
#'
#' @returns Invisibly returns `x`
#' @export
#' @concept build
print.feedback_loops_stockflow <- function(x, n = 25, ...) {
  if (!"loop" %in% names(x)) {
    return(NextMethod())
  }
  total <- nrow(x)
  cli::cli_h1("Feedback Loops ({total})")
  if (total == 0L) {
    cli::cli_alert_info("No feedback loops.")
    return(invisible(x))
  }
  shown <- x[["loop"]][seq_len(min(n, total))]
  cli::cli_ol(shown)
  if (total > length(shown)) {
    cli::cli_text("... and {total - length(shown)} more. Use {.code print(x, n = {total})} to print all.")
  }
  invisible(x)
}
