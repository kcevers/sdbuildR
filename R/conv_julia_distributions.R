# ==============================================================================
# R -> Julia: random numbers, distributions, sequences and samples
# ==============================================================================
# R functions that are not a call of one Julia function with the same arguments. These
# translations get the Julia code of the arguments from fill_r_defaults(): a list with
# R's names, in which an argument without a value is NULL.


#' Translate a distribution function to Julia, e.g. rnorm(), dnorm(), pnorm() or qnorm()
#'
#' @param arg List with the Julia code of the arguments, from `fill_r_defaults()`.
#' @param R_func Name of the R function. Its first letter says what it gives: random
#'   numbers (r), the density (d), the cumulative probability (p) or a quantile (q).
#' @param distribution Julia's name of the distribution.
#'
#' @returns String with Julia code.
#' @noRd
conv_distribution <- function(arg, R_func, distribution) {
  kind <- substr(R_func, 1L, 1L)
  options <- c("log", "log.p", "lower.tail")
  # The number of random numbers, or where to evaluate the distribution
  first <- arg[[1L]]
  parameters <- distribution_parameters(arg[!names(arg) %in% options][-1L], R_func)
  distribution <- sprintf("%s(%s)", distribution, paste(parameters, collapse = ", "))

  if (kind == "r") {
    # One random number is a number, not a vector
    n <- if (first != "1.0") paste0(", ", julia_integer(first))
    return(paste0("rand(", distribution, n, ")"))
  }

  is_logical <- vapply(arg[names(arg) %in% options], function(x) x %in% c("true", "false"), NA)
  if (!all(is_logical)) {
    .ast_unsupported(sprintf(
      "Argument `%s` of `%s()` must be TRUE or FALSE in Julia equations.", names(is_logical)[!is_logical][1L], R_func
    ))
  }
  log <- "true" %in% c(arg[["log"]], arg[["log.p"]])
  upper <- "false" %in% arg[["lower.tail"]]
  julia_func <- switch(kind,
    d = paste0(if (log) "log", "pdf"),
    p = paste0(if (log) "log", if (upper) "c", "cdf"),
    q = if (log) paste0("invlog", if (upper) "c", "cdf") else paste0(if (upper) "c", "quantile")
  )
  sprintf("Distributions.%s.(%s, %s)", julia_func, distribution, first)
}


#' The parameters of a distribution, as Julia takes them
#'
#' @param arg List with the Julia code of the parameters in R.
#' @inheritParams conv_distribution
#' @returns List with the Julia code of the parameters.
#' @noRd
distribution_parameters <- function(arg, R_func) {
  if (!arg[["ncp"]] %||% "0.0" %in% c("0.0", "nothing")) {
    .ast_unsupported(sprintf("Argument `ncp` of `%s()` is not supported in Julia equations.", R_func))
  }
  arg[["ncp"]] <- NULL

  switch(substring(R_func, 2L),
    # Julia takes the scale, which is 1 / rate
    exp = list(sprintf("1 / (%s)", arg[["rate"]])),
    gamma = list(arg[["shape"]], arg[["scale"]] %||% sprintf("1 / (%s)", arg[["rate"]])),
    nbinom = {
      if (is.null(arg[["prob"]]) == is.null(arg[["mu"]])) {
        .ast_unsupported(sprintf("`%s()` needs either the argument `prob` or `mu`.", R_func))
      }
      size <- arg[["size"]]
      list(size, arg[["prob"]] %||% sprintf("(%s) ./ ((%s) .+ (%s))", size, size, arg[["mu"]]))
    },
    multinom = list(julia_integer(arg[["size"]]), arg[["prob"]]),
    arg
  )
}


#' Translate seq(), seq.int(), seq_along() or seq_len() to Julia
#'
#' @inheritParams conv_distribution
#' @returns String with Julia code.
#' @noRd
conv_seq <- function(arg, R_func) {
  if (R_func == "seq_along") {
    return(sprintf("range(1, length(%s))", arg[["along.with"]]))
  }
  if (R_func == "seq_len") {
    return(sprintf("range(1, %s)", julia_integer(arg[["length.out"]])))
  }

  from <- arg[["from"]]
  to <- arg[["to"]]
  by <- arg[["by"]]
  # As in R, a length that is not a whole number is rounded up
  n <- if (!is.null(arg[["along.with"]])) {
    sprintf("length(%s)", arg[["along.with"]])
  } else if (!is.null(arg[["length.out"]])) {
    sprintf("ceil(Int, %s)", arg[["length.out"]])
  }

  if (!is.null(n)) {
    if (!is.null(from) && !is.null(to)) {
      # Julia does not take a length of 1 for two different values
      return(if (n == "ceil(Int, 1.0)") from else sprintf("range(%s, %s, %s)", from, to, n))
    }
    start <- if (is.null(to)) paste0("start=", from %||% "1.0") else paste0("stop=", to)
    return(sprintf("range(; %s, step=%s, length=%s)", start, by %||% "1.0", n))
  }

  # seq(5) is seq(1, 5)
  if (is.null(to) && is.null(by)) {
    to <- from
    from <- NULL
  }
  from <- from %||% "1.0"
  to <- to %||% "1.0"
  if (is.null(by)) {
    # R counts down if needed
    known <- suppressWarnings(as.numeric(c(from, to)))
    by <- if (anyNA(known)) sprintf("(%s <= %s ? 1.0 : -1.0)", from, to) else if (known[1L] <= known[2L]) "1.0" else "-1.0"
  }
  sprintf("range(%s, %s, step=%s)", from, to, by)
}


#' Translate sample() or sample.int() to Julia
#'
#' @inheritParams conv_distribution
#' @returns String with Julia code.
#' @noRd
conv_sample <- function(arg, R_func) {
  x <- arg[["x"]]
  # sample(5) is sample(1:5)
  n <- arg[["n"]] %||% (if (grepl("^[0-9.]+$", x)) x)
  if (!is.null(n)) x <- sprintf("range(1, %s)", julia_integer(n))
  size <- arg[["size"]] %||% n %||% sprintf("length(%s)", x)
  if (!is.null(arg[["prob"]])) x <- sprintf("%s, StatsBase.pweights(%s)", x, arg[["prob"]])

  # One value is that value, not a vector
  if (size == "1.0") {
    return(sprintf("StatsBase.sample(%s)", x))
  }
  sprintf("StatsBase.sample(%s, %s, replace=%s)", x, julia_integer(size), arg[["replace"]])
}


#' Translate paste0() to Julia
#'
#' `paste0()` joins its arguments element by element, and with `collapse` also the
#' elements of the result.
#'
#' @param arg Character vector with the Julia code of the arguments, with the names in
#'   the call (`""` for an argument without).
#'
#' @returns String with Julia code
#' @noRd
conv_paste <- function(arg) {
  # The parts are the arguments without a name
  parts <- sprintf("string.(%s)", paste(arg[!nzchar(names(arg))], collapse = ", "))
  collapse <- arg[names(arg) == "collapse"]
  if (length(collapse) == 0L || collapse == "nothing") {
    return(parts)
  }
  # vcat() as join() would separate the characters of a single string
  sprintf("join(vcat(%s), %s)", parts, collapse)
}
