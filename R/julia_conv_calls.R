# ==============================================================================
# AST function-call emission for R -> Julia conversion
# ==============================================================================

#' Emit a Julia function call, with the Julia function of the syntax table
#' @noRd
emit_julia_call <- function(node, fname, args, var_names) {
  # The model's own functions take precedence, as in R: with a custom function
  # named beta, beta() is the model's and base::beta() R's
  own <- is.name(node[[1L]]) && fname %in% attr(var_names, "functions")
  syntax_row <- if (!own) find_julia_syntax_row(node, fname)
  if (!is.null(syntax_row)) {
    args <- match_r_args(node, fname)
  }
  arg_strings <- emit_julia_call_args(args, var_names)

  if (is.null(syntax_row)) {
    # Unknown function (user custom func, graphical function reference, or a
    # passthrough like return()): emit verbatim so later substitution applies.
    is_named <- nzchar(names(arg_strings))
    if (any(is_named) && fname %in% var_names) {
      .ast_unsupported(
        sprintf(
          "`%s()` is called with the named argument `%s`, which Julia does not support.",
          fname, names(arg_strings)[is_named][[1L]]
        ),
        "Give the arguments without names, in the order of the function's definition."
      )
    }
    arg_strings[is_named] <- paste0(names(arg_strings), " = ", arg_strings)[is_named]
    return(paste0(fname, "(", paste(arg_strings, collapse = ", "), ")"))
  }

  emit_mapped_julia_call(syntax_row, arg_strings)
}


#' Arguments of a call to an R function, matched as R does
#'
#' @returns List of arguments in the order of the function's definition, with
#'   their names, e.g. `x = 8, base = 2` for `log(base = 2, 8)`.
#' @noRd
match_r_args <- function(node, fname) {
  definition <- r_definition(fname)
  if (is.null(definition)) {
    return(as.list(node)[-1L])
  }
  matched <- tryCatch(match.call(definition, node), error = function(e) {
    # What R says is wrong, e.g. "unused argument (y = 3)"
    .ast_unsupported(
      sprintf("Invalid arguments for `%s()`: %s.", fname, conditionMessage(e)),
      paste0("Allowed arguments: ", toString(paste0("`", setdiff(names(formals(definition)), "..."), "`")), ".")
    )
  })
  as.list(matched)[-1L]
}


# R functions that have their arguments in a method
.r_definitions <- list(
  seq = function(from = NULL, to = NULL, by = NULL, length.out = NULL, along.with = NULL) NULL,
  rep = function(x, times = 1, length.out = -1, each = 1) NULL, # -1 is not used, see r_rep()
  diff = function(x, lag = 1, differences = 1) NULL
)
.r_definitions[["seq.int"]] <- .r_definitions[["seq"]]


#' The arguments of an R function, as a function without a body
#'
#' @inheritParams r_function
#' @returns Function, or `NULL` if there is no such function.
#' @noRd
r_definition <- function(name) {
  definition <- .r_definitions[[name]] %||% r_function(name)
  if (is.null(definition)) {
    return(NULL)
  }
  definition <- args(definition)
  # Optional arguments without a default: R checks whether they are given
  optional <- c("ncp", "mu", if (endsWith(name, "nbinom")) "prob", if (startsWith(name, "sample")) "size")
  optional <- intersect(names(formals(definition)), optional)
  if (length(optional) > 0L) formals(definition)[optional] <- list(NULL)
  definition
}


#' Add R's default values to the arguments of a call
#'
#' For a Julia function that takes all arguments of the R function in the same order.
#'
#' @param arg Julia code of the arguments, from `emit_julia_call_args()`.
#' @param fname Name of the R function.
#' @returns List with the Julia code of all arguments of the R function, in the order of
#'   its definition. An argument without a value is `NULL`: one that is optional, or of
#'   which the default depends on other arguments, such as `scale = 1 / rate`.
#' @noRd
fill_r_defaults <- function(arg, fname) {
  default <- as.list(formals(r_definition(fname)))
  is_required <- vapply(default, identical, NA, quote(expr = ))
  missing <- setdiff(names(default)[is_required], names(arg))
  if (length(missing) > 0L) {
    .ast_unsupported(sprintf("Missing required argument for `%s()`: `%s`.", fname, missing[1L]))
  }

  values <- stats::setNames(vector("list", length(default)), names(default))
  values[!is_required] <- lapply(default[!is_required], function(x) {
    if (!is.null(x) && length(all.vars(x)) == 0L) emit_julia_node(x, character(0))
  })
  values[names(arg)] <- as.list(arg)
  values
}


#' The R function that an equation calls
#'
#' Not a function with the same name that the user defined, or of a package that
#' the user attached.
#'
#' @param name Name of the function.
#' @returns The function of sdbuildR, stats or base, or `NULL`.
#' @noRd
r_function <- function(name) {
  get0(name, asNamespace("sdbuildR"), mode = "function", inherits = FALSE) %||%
    get0(name, asNamespace("stats"), mode = "function")
}


#' Find the row of the table of Julia functions for a call
#'
#' By the name of the function, or its full name such as `stringr::str_to_title`
#' (`call_name()` strips the package).
#'
#' @returns List, or `NULL` if the function is not in the table.
#' @noRd
find_julia_syntax_row <- function(node, fname) {
  full_name <- paste(deparse(node[[1L]]), collapse = "")
  row <- which(syntax_julia[["R"]] %in% c(fname, full_name))
  if (length(row) > 0L) as.list(syntax_julia[row[1L], ])
}


#' Recursively emit arguments for a Julia call
#' @returns Character vector with the code of each argument, named by the names
#'   in the call (`""` for an argument without).
#' @noRd
emit_julia_call_args <- function(args, var_names) {
  if ("na.rm" %in% names(args)) {
    .ast_unsupported("Argument `na.rm` is not supported in Julia equations.", "Use `na.omit(x)` instead.")
  }
  emitted <- vapply(args, emit_julia_node, character(1), var_names = var_names)
  stats::setNames(emitted, names(args) %||% rep("", length(args)))
}


#' Emit a known mapped Julia function call
#'
#' @param x Row of the table of Julia functions, from `find_julia_syntax_row()`.
#' @param arg Julia code of the arguments, from `emit_julia_call_args()`.
#' @noRd
emit_mapped_julia_call <- function(x, arg) {
  fname <- x[["R"]]
  if (x[["syntax"]] == "syntax_paste") {
    return(conv_paste(arg))
  }

  arg <- if (x[["fill_defaults"]]) fill_r_defaults(arg, fname) else check_r_positions(arg, fname)
  switch(x[["syntax"]],
    syntaxD = return(conv_distribution(arg, fname, x[["julia"]])),
    syntax_seq = return(conv_seq(arg, fname)),
    syntax_sample = return(conv_sample(arg, fname)),
    # sapply(X, FUN)
    syntax_map = arg <- rev(arg)
  )

  if (fname == "set.seed") arg[[1L]] <- julia_integer(arg[[1L]])

  # Arguments are given by position, so one without a value is needed before others
  has_value <- !vapply(arg, is.null, NA)
  arg[!has_value] <- "nothing"
  arg <- unlist(arg, use.names = FALSE)[seq_len(max(0L, which(has_value)))]
  if (nzchar(x[["add_second_arg"]])) arg <- c(arg, x[["add_second_arg"]])
  sprintf("%s%s(%s)", x[["julia"]], if (x[["add_broadcast"]]) "." else "", paste(arg, collapse = ", "))
}


#' Write the function of `sapply()`, `vapply()` or `Filter()` out in full
#'
#' As `sapply(x, function(i) f(i, 2))` for `sapply(x, f, 2)`, such that the call of `f`
#' is translated like any other: `ceiling()` has another name in Julia, for example.
#'
#' @param node Call of one of these functions.
#' @param fname Its name.
#' @returns Call of `sapply()` or `Filter()` with two arguments.
#' @noRd
simplify_julia_map <- function(node, fname) {
  args <- as.list(match.call(r_function(fname), node))[-1L]
  parts <- if (fname == "Filter") c("f", "x") else c("X", "FUN")
  if (!all(parts %in% names(args))) {
    .ast_unsupported(sprintf("`%s()` needs a vector and a function.", fname))
  }
  settings <- intersect(names(args), c("simplify", "USE.NAMES"))
  if (length(settings) > 0L) {
    .ast_unsupported(sprintf("Argument `%s` of `%s()` is not supported in Julia equations.", settings[1L], fname))
  }

  which_fun <- if (fname == "Filter") "f" else "FUN"
  fun <- args[[which_fun]]
  if (is.character(fun)) fun <- as.name(fun)
  extra <- args[!names(args) %in% c(parts, "FUN.VALUE")]
  written_out <- is.call(fun) && identical(fun[[1L]], quote(`function`))
  if (written_out && length(extra) > 0L) {
    # In the order of the function, as Julia only has positions
    definition <- as.function(c(as.list(fun[[2L]]), list(NULL)))
    extra <- as.list(match.call(definition, as.call(c(list(quote(f), quote(sdbuildR_i)), extra))))[-c(1L, 2L)]
    if (!identical(names(extra), names(formals(definition))[seq_along(extra) + 1L])) {
      .ast_unsupported(sprintf("The extra arguments of `%s()` have to be the first arguments of its function, after the values.", fname))
    }
    names(extra) <- NULL
    fun <- call("(", fun)
  }
  if (!written_out || length(extra) > 0L) {
    body <- as.call(c(list(fun, quote(sdbuildR_i)), extra))
    fun <- call("function", as.pairlist(alist(sdbuildR_i = )), body)
  }
  if (fname == "Filter") call("Filter", fun, args[["x"]]) else call("sapply", args[["X"]], fun)
}


#' Check that the arguments of a call can be given by position
#'
#' For the functions of which the default values are not written out: Julia would take
#' `na.last` in `sort(x, na.last = TRUE)` for the second argument of `sort()`.
#'
#' @inheritParams fill_r_defaults
#' @returns `arg`.
#' @noRd
check_r_positions <- function(arg, fname) {
  definition <- r_definition(fname)
  if (is.null(definition)) {
    return(arg)
  }
  known <- names(formals(definition))
  given <- names(arg)[nzchar(names(arg))]
  unknown <- setdiff(given, known[seq_along(given)])
  # Any names are fine in, e.g., cbind(a = x, b = y)
  if (length(unknown) > 0L && known[1L] != "...") {
    .ast_unsupported(sprintf("Argument `%s` of `%s()` is not supported in Julia equations.", unknown[1L], fname))
  }
  arg
}
