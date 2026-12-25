# ==============================================================================
# Export a model as LaTeX equations
# ==============================================================================
# export_latex_() writes a stockflow model as a system of equations: the rate of
# change of each stock, the definitions of flows, auxiliaries and functions, and
# the initial values and constants. Equations are translated by walking R's
# parse tree, as convert_eqn_ast_julia() does for Julia. Anything without a
# LaTeX rule is written as a named function, so every equation translates.


#' Write a model as LaTeX equations
#'
#' @param object Model of class stockflow.
#' @param symbols `NULL`, `"label"`, or a named character vector of LaTeX
#'   symbols for some or all variables (see export_model()).
#' @param call Environment of the user-facing function, for error messages.
#' @returns Character string with up to three `align*` environments: the rates
#'   of change, the definitions, and the initial values and constants.
#' @noRd
export_latex_ <- function(object, symbols = NULL, call = rlang::caller_env()) {
  df <- object[["variables"]]
  for (col in c("name", "type", "eqn", "label", "to", "from", "source")) {
    if (!col %in% names(df)) df[[col]] <- rep("", nrow(df))
  }
  if (!"non_negative" %in% names(df)) df[["non_negative"]] <- rep(FALSE, nrow(df))

  is_input <- df[["type"]] == "constant" &
    vapply(df[["eqn"]], latex_is_input_signal, logical(1))
  has_source <- df[["type"]] == "lookup" & !is.na(df[["source"]]) &
    nzchar(df[["source"]])
  # Variables written as functions: custom functions, lookups without a source,
  # and input signals (which equations call as input(t))
  is_fun <- df[["type"]] == "func" | (df[["type"]] == "lookup" & !has_source) |
    is_input

  vars <- latex_symbol_table(df, symbols, is_fun, call = call)

  # vars: symbols of the model's variables; local: argument names inside a
  # function definition; used: the sdbuildR helpers the equations call
  env <- list(vars = vars, local = character(), used = new.env())

  start <- suppressWarnings(as.numeric(object[["sim_settings"]][["start"]]))
  if (length(start) != 1L || is.na(start)) start <- 0

  # --- Rates of change of the stocks ----------------------------------------
  flows <- df[df[["type"]] == "flow", , drop = FALSE]
  stock_rows <- character()
  for (i in which(df[["type"]] == "stock")) {
    nm <- df[["name"]][i]
    inflows <- vars[flows[["name"]][!is.na(flows[["to"]]) & flows[["to"]] == nm]]
    outflows <- vars[flows[["name"]][!is.na(flows[["from"]]) & flows[["from"]] == nm]]
    rhs <- paste(inflows, collapse = " + ")
    if (length(outflows) > 0L) {
      rhs <- paste0(rhs, if (nzchar(rhs)) " - " else "-", paste(outflows, collapse = " - "))
    }
    if (!nzchar(rhs)) rhs <- "0"
    if (isTRUE(as.logical(df[["non_negative"]][i]))) {
      rhs <- paste0(rhs, " \\qquad (", vars[[nm]], " \\geq 0)")
    }
    stock_rows <- c(stock_rows, paste0(latex_derivative(vars[[nm]]), " &= ", rhs))
  }

  # --- Definitions: flows, auxiliaries, functions -----------------------------
  def_rows <- character()
  for (i in which(df[["type"]] %in% c("flow", "aux"))) {
    rel <- latex_relation(df[["eqn"]][i])
    rhs <- latex_eqn(df[["eqn"]][i], env)
    if (df[["type"]][i] == "flow" && isTRUE(as.logical(df[["non_negative"]][i]))) {
      rhs <- paste0("\\max", latex_paren(paste0("0, ", rhs)))
    }
    def_rows <- c(def_rows, paste0(vars[[df[["name"]][i]]], " &", rel, " ", rhs))
  }
  for (i in which(has_source)) {
    def_rows <- c(def_rows, paste0(
      vars[[df[["name"]][i]]], " &= ",
      latex_lookup_text(df, i, latex_symbol(df[["source"]][i], env))
    ))
  }
  for (i in which(is_input)) {
    def_rows <- c(def_rows, paste0(
      vars[[df[["name"]][i]]], "(t) &= ",
      latex_input_signal(str2lang(df[["eqn"]][i]), env)
    ))
  }
  for (i in which(df[["type"]] == "func")) {
    def_rows <- c(def_rows, latex_func_definition(df[["eqn"]][i], vars[[df[["name"]][i]]], env))
  }
  for (i in which(df[["type"]] == "lookup" & !has_source)) {
    def_rows <- c(def_rows, paste0(
      vars[[df[["name"]][i]]], "(x) &= ", latex_lookup_text(df, i, "x")
    ))
  }
  # The sdbuildR helpers the equations used (hill(), ricker(), ...), defined in
  # general form with their argument names
  for (h in intersect(names(.latex_helpers), ls(env[["used"]]))) {
    def_rows <- c(def_rows, latex_helper_definition(h))
  }

  # --- Initial values and constants -------------------------------------------
  value_rows <- character()
  for (i in which(df[["type"]] == "stock")) {
    value_rows <- c(value_rows, paste0(
      vars[[df[["name"]][i]]], latex_paren(latex_number(start)), " &",
      latex_relation(df[["eqn"]][i]), " ", latex_eqn(df[["eqn"]][i], env)
    ))
  }
  for (i in which(df[["type"]] == "constant" & !is_input)) {
    value_rows <- c(value_rows, paste0(
      vars[[df[["name"]][i]]], " &", latex_relation(df[["eqn"]][i]), " ",
      latex_eqn(df[["eqn"]][i], env)
    ))
  }

  block <- function(rows) {
    if (length(rows) == 0L) {
      return(NULL)
    }
    paste0("\\begin{align*}\n", paste(rows, collapse = " \\\\\n"), "\n\\end{align*}")
  }
  paste(c(block(stock_rows), block(def_rows), block(value_rows)), collapse = "\n\n")
}


# ------------------------------------------------------------------------------
# Symbols
# ------------------------------------------------------------------------------

.latex_greek <- c(
  "alpha", "beta", "gamma", "delta", "epsilon", "varepsilon", "zeta", "eta",
  "theta", "vartheta", "iota", "kappa", "lambda", "mu", "nu", "xi", "pi",
  "rho", "sigma", "tau", "upsilon", "phi", "varphi", "chi", "psi", "omega",
  "Gamma", "Delta", "Theta", "Lambda", "Xi", "Pi", "Sigma", "Upsilon", "Phi",
  "Psi", "Omega"
)


#' Escape text for \text{}, \mathit{} or \operatorname{}
#' @noRd
latex_escape_text <- function(x) {
  x <- gsub("\\", "\\textbackslash ", x, fixed = TRUE)
  x <- gsub("([{}$&#%_])", "\\\\\\1", x)
  x <- gsub("^", "\\textasciicircum ", x, fixed = TRUE)
  gsub("~", "\\textasciitilde ", x, fixed = TRUE)
}


#' A LaTeX symbol made from an R name
#'
#' A single letter stays as it is and a Greek letter's name becomes the letter
#' (`beta` is \beta). Such a symbol followed by digits or by `_` and a short
#' suffix gets a subscript (`a0` is a_0, `k_in` is k_in, `beta_1` is \beta_1).
#' Other names are written in full, in italics for variables (`energy`) and
#' upright for functions (`hill`).
#'
#' @param nm R name.
#' @param fun Whether the name is that of a function.
#' @noRd
latex_name_symbol <- function(nm, fun = FALSE) {
  letter <- function(b) {
    if (b %in% .latex_greek) {
      return(paste0("\\", b))
    }
    if (grepl("^[A-Za-z]$", b)) {
      return(b)
    }
    NULL
  }
  s <- letter(nm)
  if (!is.null(s)) {
    return(s)
  }

  m <- regmatches(nm, regexec("^([A-Za-z]+)_?([0-9]+)$", nm))[[1L]]
  if (length(m) == 0L) {
    m <- regmatches(nm, regexec("^([A-Za-z]+)_([A-Za-z][A-Za-z0-9]*)$", nm))[[1L]]
  }
  if (length(m) == 3L) {
    b <- letter(m[2L])
    if (!is.null(b)) {
      sub <- m[3L]
      sub <- if (grepl("^[0-9]+$", sub)) {
        sub
      } else if (!is.null(letter(sub))) {
        letter(sub)
      } else {
        paste0("\\mathrm{", sub, "}")
      }
      return(paste0(b, "_{", sub, "}"))
    }
  }

  if (fun) {
    paste0("\\operatorname{", latex_escape_text(nm), "}")
  } else {
    paste0("\\mathit{", latex_escape_text(nm), "}")
  }
}


#' The LaTeX symbol of each model variable
#'
#' @param df The model's variables.
#' @param symbols `NULL`, `"label"` or a named character vector (see
#'   export_model()).
#' @param is_fun Which variables are written as functions.
#' @returns Named character vector: names are variable names.
#' @noRd
latex_symbol_table <- function(df, symbols, is_fun, call = rlang::caller_env()) {
  nm <- df[["name"]]
  out <- stats::setNames(
    vapply(seq_along(nm), function(i) latex_name_symbol(nm[i], fun = is_fun[i]), character(1)),
    nm
  )
  if (is.null(symbols)) {
    return(out)
  }

  if (is.character(symbols) && length(symbols) == 1L && is.null(names(symbols)) &&
    identical(unname(symbols), "label")) {
    lab <- df[["label"]]
    keep <- !is_fun & !is.na(lab) & nzchar(lab)
    out[keep] <- paste0("\\text{", latex_escape_text(lab[keep]), "}")
    return(out)
  }

  if (!is.character(symbols) || is.null(names(symbols)) ||
    anyNA(names(symbols)) || any(!nzchar(names(symbols))) || anyNA(symbols)) {
    cli::cli_abort(c(
      "{.arg symbols} must be {.code \"label\"} or a named character vector.",
      "i" = "For example: {.code symbols = c(energy = \"E\", demands = \"D\")}."
    ), call = call)
  }

  unknown <- setdiff(names(symbols), nm)
  if (length(unknown) > 0L) {
    bullets <- vapply(unknown, function(u) {
      s <- closest_name(u, nm)
      if (is.null(s)) {
        cli::format_inline("{.val {u}} is not a variable in the model.")
      } else {
        cli::format_inline("{.val {u}} is not a variable in the model. Did you mean {.val {s}}?")
      }
    }, character(1))
    cli::cli_abort(c(
      "Can't use all of {.arg symbols}.",
      stats::setNames(bullets, rep("x", length(bullets)))
    ), call = call)
  }

  out[names(symbols)] <- symbols
  out
}


#' LaTeX for a name in an equation
#' @noRd
latex_symbol <- function(nm, env) {
  if (nm %in% env[["local"]]) {
    return(latex_name_symbol(nm))
  }
  if (nm %in% names(env[["vars"]])) {
    return(env[["vars"]][[nm]])
  }
  if (nm %in% c(P[["time_name"]], "times")) {
    return("t")
  }
  if (identical(nm, P[["timestep_name"]])) {
    return("\\Delta t")
  }
  switch(nm,
    T = "\\mathrm{TRUE}",
    F = "\\mathrm{FALSE}",
    `Inf` = "\\infty",
    latex_name_symbol(nm)
  )
}


#' d(symbol)/dt
#' @noRd
latex_derivative <- function(sym) {
  # A thin space after d when the symbol is a word (d energy, not denergy)
  sep <- if (grepl("^\\\\(mathit|mathrm|text|operatorname)", sym)) "\\," else ""
  paste0("\\frac{d", sep, sym, "}{dt}")
}


# ------------------------------------------------------------------------------
# Equations
# ------------------------------------------------------------------------------

#' Format a number
#' @noRd
latex_number <- function(x) {
  if (is.logical(x)) {
    return(if (is.na(x)) "\\mathrm{NA}" else if (x) "\\mathrm{TRUE}" else "\\mathrm{FALSE}")
  }
  if (is.na(x)) {
    return("\\mathrm{NA}")
  }
  if (is.infinite(x)) {
    return(if (x > 0) "\\infty" else "-\\infty")
  }
  s <- trimws(formatC(x, digits = 15, format = "g"))
  if (grepl("e", s, fixed = TRUE)) {
    parts <- strsplit(s, "e", fixed = TRUE)[[1L]]
    ex <- as.integer(parts[2L])
    s <- if (parts[1L] == "1") {
      paste0("10^{", ex, "}")
    } else {
      paste0(parts[1L], " \\times 10^{", ex, "}")
    }
  }
  s
}


#' `=`, or `\sim` for an equation that is a single random draw
#' @noRd
latex_relation <- function(eqn) {
  node <- tryCatch(str2lang(eqn), error = function(e) NULL)
  while (is.call(node) && identical(node[[1L]], as.name("("))) node <- node[[2L]]
  if (is.call(node) && is.symbol(node[[1L]]) &&
    as.character(node[[1L]]) %in% c(names(.latex_distributions), "rbool")) {
    return("\\sim")
  }
  "="
}


#' Translate one R equation
#' @noRd
latex_eqn <- function(eqn, env) {
  if (is.na(eqn) || !nzchar(trimws(eqn))) {
    return("0")
  }
  parsed <- tryCatch(parse(text = eqn, keep.source = FALSE), error = function(e) NULL)
  if (is.null(parsed) || length(parsed) == 0L) {
    return(paste0("\\text{", latex_escape_text(eqn), "}"))
  }
  node <- if (length(parsed) == 1L) parsed[[1L]] else as.call(c(as.name("{"), as.list(parsed)))
  latex_node(node, env, "top")
}


#' Put brackets around LaTeX, sized to it
#'
#' \left( and \right) only around tall content (fractions, cases): elsewhere
#' they add a gap after a function name, as in hill (x).
#' @noRd
latex_paren <- function(x, open = "(", close = ")") {
  if (grepl("\\\\frac|\\\\begin\\{cases\\}|\\\\left", x)) {
    paste0("\\left", open, x, "\\right", close)
  } else {
    paste0(open, x, close)
  }
}


#' Whether a node is a call to one of `fnames`
#' @noRd
latex_is_call <- function(node, fnames) {
  is.call(node) && is.symbol(node[[1L]]) && as.character(node[[1L]]) %in% fnames
}


#' Whether a node needs no parentheses as the base of a power
#'
#' Names, numbers, indexing and function calls written as f(x), but not exp(),
#' which is written as a power, or if/else, which is written as cases.
#' @noRd
latex_is_atomic <- function(node) {
  if (is.symbol(node)) {
    return(TRUE)
  }
  if (rlang::is_syntactic_literal(node)) {
    # Numbers latex_number() writes as a power of ten are not
    return(!is.numeric(node) || is.na(node) || node == 0 || (node >= 1e-4 && node < 1e15))
  }
  if (!is.call(node) || !is.symbol(node[[1L]])) {
    return(FALSE)
  }
  fname <- as.character(node[[1L]])
  if (fname == "exp") {
    # exp(1) is written as e
    return(length(node) == 2L && (identical(node[[2L]], 1) || identical(node[[2L]], 1L)))
  }
  fname %in% c("[", "[[") ||
    (grepl("^[A-Za-z.][A-Za-z0-9._]*$", fname) &&
      !fname %in% c("if", "ifelse", "function", "factorial"))
}


#' Whether a fraction appears anywhere in a node
#' @noRd
latex_has_fraction <- function(node) {
  if (!is.call(node)) {
    return(FALSE)
  }
  if (latex_is_call(node, "/")) {
    return(TRUE)
  }
  any(vapply(as.list(node)[-1L], latex_has_fraction, logical(1)))
}


.latex_relations <- c(
  "==" = "=", "!=" = "\\neq", "<" = "<", ">" = ">", "<=" = "\\leq",
  ">=" = "\\geq", "&" = "\\land", "&&" = "\\land", "|" = "\\lor",
  "||" = "\\lor", "%in%" = "\\in", "%%" = "\\bmod"
)

# Functions with a LaTeX operator of their own
.latex_named_functions <- c(
  sin = "\\sin", cos = "\\cos", tan = "\\tan", asin = "\\arcsin",
  acos = "\\arccos", atan = "\\arctan", sinh = "\\sinh", cosh = "\\cosh",
  tanh = "\\tanh", min = "\\min", max = "\\max", pmin = "\\min",
  pmax = "\\max", log10 = "\\log_{10}", log2 = "\\log_{2}",
  gamma = "\\Gamma", sign = "\\operatorname{sgn}"
)

# Random draws: their name in LaTeX and the arguments shown, in order. The
# variance is shown for the normal distributions, as is usual.
.latex_distributions <- list(
  runif = list(tex = "\\mathcal{U}", args = c("min", "max")),
  rnorm = list(tex = "\\mathcal{N}", args = c("mean", "sd"), square = "sd"),
  rlnorm = list(tex = "\\operatorname{Lognormal}", args = c("meanlog", "sdlog"), square = "sdlog"),
  rexp = list(tex = "\\operatorname{Exp}", args = "rate"),
  rpois = list(tex = "\\operatorname{Pois}", args = "lambda"),
  rbinom = list(tex = "\\operatorname{Bin}", args = c("size", "prob")),
  rbeta = list(tex = "\\operatorname{Beta}", args = c("shape1", "shape2")),
  rgamma = list(tex = "\\operatorname{Gamma}", args = c("shape", "rate"))
)

# sdbuildR's equation helpers, written as named functions and defined in
# general form below the equations. `body` is the formula R computes (see
# R/sdbuildR_custom_func.R).
.latex_helpers <- list(
  hill = list(
    name = "hill", args = c("x", "slope", "midpoint", "upper"),
    body = "upper * x^slope / (midpoint^slope + x^slope)"
  ),
  ricker = list(
    name = "ricker", args = c("x", "location", "upper", "shape"),
    body = "upper * (x / location * exp(1 - x / location))^shape"
  ),
  # ricker() given a and b instead of location and upper
  ricker_ab = list(
    name = "ricker", args = c("x", "a", "b", "shape"),
    body = "a * x^shape * exp(-b * x)"
  ),
  logistic = list(
    name = "logistic", args = c("x", "slope", "midpoint", "upper"),
    body = "upper / (1 + exp(-slope * (x - midpoint)))"
  ),
  sigmoid = list(
    name = "sigmoid", args = c("x", "slope", "midpoint", "upper"),
    body = "upper / (1 + exp(-slope * (x - midpoint)))"
  ),
  expit = list(name = "expit", args = "x", body = "1 / (1 + exp(-x))"),
  logit = list(name = "logit", args = "p", body = "log(p / (1 - p))")
)


#' The arguments of a call, matched to a function's formals
#'
#' @param fill Whether to fill in the defaults of arguments not given.
#' @returns Named list of nodes in the order of the formals, or the call's own
#'   arguments if they can't be matched.
#' @noRd
latex_match_args <- function(node, fun, fill = FALSE) {
  mc <- tryCatch(match.call(fun, node), error = function(e) NULL)
  if (is.null(mc)) {
    return(as.list(node)[-1L])
  }
  given <- as.list(mc)[-1L]
  fmls <- formals(fun)
  out <- list()
  for (a in names(fmls)) {
    if (a %in% names(given)) {
      out[a] <- list(given[[a]])
    } else if (fill && !identical(fmls[[a]], quote(expr = )) && !is.null(fmls[[a]])) {
      out[a] <- list(fmls[[a]])
    }
  }
  out
}


#' Recursively translate a parsed R node
#'
#' @param ctx Where the node is: `"top"` (a whole equation), `"arg"` (a function
#'   argument), `"frac"` (a numerator or denominator), `"exponent"`, `"base"`
#'   (the base of a power) or `"default"`. Parentheses written in the equation
#'   are dropped where the layout already groups (fractions, exponents,
#'   arguments) and kept elsewhere.
#' @noRd
latex_node <- function(node, env, ctx = "default") {
  emit <- function(x, ctx = "default") latex_node(x, env, ctx)
  args_tex <- function(args) {
    paste(vapply(args, emit, character(1), ctx = "arg"), collapse = ", ")
  }

  if (is.null(node)) {
    return("")
  }
  if (rlang::is_syntactic_literal(node)) {
    if (is.character(node)) {
      return(paste0("\\text{\"", latex_escape_text(node), "\"}"))
    }
    s <- latex_number(node)
    if (ctx == "base" && !latex_is_atomic(node)) s <- latex_paren(s)
    return(s)
  }
  if (is.symbol(node)) {
    return(latex_symbol(as.character(node), env))
  }
  fname <- if (is.call(node) && is.symbol(node[[1L]])) as.character(node[[1L]]) else NULL
  if (is.null(fname)) {
    return(paste0("\\text{", latex_escape_text(paste(deparse(node), collapse = " ")), "}"))
  }
  args <- as.list(node)[-1L]

  # Parentheses written in the equation
  if (fname == "(") {
    inner <- args[[1L]]
    if (ctx %in% c("top", "arg", "frac", "exponent")) {
      return(emit(inner, ctx))
    }
    if (latex_is_atomic(inner) || (ctx == "default" && latex_is_call(inner, c("/", "(")))) {
      return(emit(inner, ctx))
    }
    return(latex_paren(emit(inner)))
  }

  # The base of a power gets parentheses unless it is a name, number or f(x)
  if (ctx == "base" && !latex_is_atomic(node)) {
    return(latex_paren(emit(node)))
  }

  n <- length(args)

  # --- Operators ------------------------------------------------------------
  if (n == 2L && fname == "^") {
    return(paste0(emit(args[[1L]], "base"), "^{", emit(args[[2L]], "exponent"), "}"))
  }
  if (n == 2L && fname == "/") {
    return(paste0("\\frac{", emit(args[[1L]], "frac"), "}{", emit(args[[2L]], "frac"), "}"))
  }
  if (n == 2L && fname == "*") {
    return(paste0(emit(args[[1L]]), " \\cdot ", emit(args[[2L]])))
  }
  if (n == 2L && fname %in% c("+", "-")) {
    return(paste0(emit(args[[1L]]), " ", fname, " ", emit(args[[2L]])))
  }
  if (n == 1L && fname %in% c("+", "-")) {
    return(paste0(if (fname == "-") "-" else "", emit(args[[1L]])))
  }
  if (n == 1L && fname == "!") {
    return(paste0("\\lnot ", emit(args[[1L]])))
  }
  if (n == 2L && fname %in% names(.latex_relations)) {
    return(paste0(emit(args[[1L]]), " ", .latex_relations[[fname]], " ", emit(args[[2L]])))
  }
  if (n == 2L && fname == "%/%") {
    return(paste0(
      "\\left\\lfloor \\frac{", emit(args[[1L]], "frac"), "}{",
      emit(args[[2L]], "frac"), "} \\right\\rfloor"
    ))
  }
  if (n == 2L && fname == "%REM%") {
    return(paste0("\\operatorname{rem}", latex_paren(args_tex(args))))
  }
  if (n == 2L && fname == ":") {
    return(paste0(emit(args[[1L]]), ", \\ldots, ", emit(args[[2L]])))
  }
  if (fname %in% c("[", "[[")) {
    return(paste0(emit(args[[1L]], "base"), latex_paren(args_tex(args[-1L]), "[", "]")))
  }

  # --- Control flow ---------------------------------------------------------
  if (fname == "{") {
    stmts <- vapply(args, emit, character(1), ctx = "top")
    return(paste(stmts, collapse = ";\\quad "))
  }
  if (fname %in% c("<-", "=", "<<-") && n == 2L) {
    return(paste0(emit(args[[1L]]), " = ", emit(args[[2L]], "top")))
  }
  if (fname == "return" && n == 1L) {
    return(emit(args[[1L]], ctx))
  }
  if (fname == "if" || (fname == "ifelse" && n == 3L)) {
    return(latex_cases(node, env))
  }
  if (fname == "function") {
    return("\\text{function}")
  }

  # --- Functions ------------------------------------------------------------
  # A model variable called as a function: a custom function, a lookup, or an
  # input signal such as input(t)
  if (fname %in% names(env[["vars"]]) && !fname %in% env[["local"]]) {
    return(paste0(env[["vars"]][[fname]], latex_paren(args_tex(args))))
  }

  if (fname == "exp" && n == 1L) {
    arg <- args[[1L]]
    if (identical(arg, 1) || identical(arg, 1L)) {
      return("e")
    }
    if (latex_has_fraction(arg)) {
      return(paste0("\\exp", latex_paren(emit(arg, "arg"))))
    }
    return(paste0("e^{", emit(arg, "exponent"), "}"))
  }
  if (fname == "sqrt" && n == 1L) {
    return(paste0("\\sqrt{", emit(args[[1L]], "arg"), "}"))
  }
  if (fname == "abs" && n == 1L) {
    return(latex_paren(emit(args[[1L]], "arg"), "|", "|"))
  }
  if (fname == "floor" && n == 1L) {
    return(latex_paren(emit(args[[1L]], "arg"), "\\lfloor ", " \\rfloor"))
  }
  if (fname == "ceiling" && n == 1L) {
    return(latex_paren(emit(args[[1L]], "arg"), "\\lceil ", " \\rceil"))
  }
  if (fname == "log") {
    # log() is a primitive, which match.call() can't match against
    a <- latex_match_args(node, function(x, base) NULL)
    if (!is.null(a[["base"]])) {
      return(paste0("\\log_{", emit(a[["base"]], "exponent"), "}", latex_paren(emit(a[["x"]], "arg"))))
    }
    return(paste0("\\ln", latex_paren(args_tex(args))))
  }
  if (fname == "log1p" && n == 1L) {
    return(paste0("\\ln", latex_paren(paste0("1 + ", emit(args[[1L]])))))
  }
  if (fname == "factorial" && n == 1L) {
    return(paste0(emit(args[[1L]], "base"), "!"))
  }
  if (fname == "choose" && n == 2L) {
    return(paste0("\\binom{", emit(args[[1L]], "arg"), "}{", emit(args[[2L]], "arg"), "}"))
  }
  if (fname == "nonnegative" && n == 1L) {
    return(paste0("\\max", latex_paren(paste0("0, ", emit(args[[1L]], "arg")))))
  }
  if (fname %in% names(.latex_named_functions)) {
    return(paste0(.latex_named_functions[[fname]], latex_paren(args_tex(args))))
  }

  if (fname %in% names(.latex_distributions)) {
    return(latex_distribution(node, fname, env))
  }
  if (fname == "rbool" && n == 1L) {
    return(paste0("\\operatorname{Bernoulli}", latex_paren(emit(args[[1L]], "arg"))))
  }

  if (fname %in% names(.latex_helpers) && fname != "ricker_ab") {
    fun <- get(fname, envir = asNamespace("sdbuildR"))
    a <- latex_match_args(node, fun, fill = TRUE)
    key <- fname
    if (fname == "ricker" && (!is.null(a[["a"]]) || !is.null(a[["b"]]))) key <- "ricker_ab"
    a <- a[intersect(.latex_helpers[[key]][["args"]], names(a))]
    assign(key, TRUE, envir = env[["used"]])
    return(paste0("\\operatorname{", .latex_helpers[[key]][["name"]], "}", latex_paren(args_tex(a))))
  }

  # Input signals and other functions whose first argument is the times
  if (fname %in% c("step", "pulse", "ramp", "seasonal")) {
    a <- latex_match_args(node, get(fname, envir = asNamespace("sdbuildR")))
    a[["times"]] <- NULL
    return(paste0("\\operatorname{", fname, "}", latex_paren(args_tex(a))))
  }

  # Anything else: a named function
  if (!grepl("^[A-Za-z.][A-Za-z0-9._]*$", fname)) {
    return(paste0("\\text{", latex_escape_text(paste(deparse(node), collapse = " ")), "}"))
  }
  paste0(latex_name_symbol(fname, fun = TRUE), latex_paren(args_tex(args)))
}


#' if/else or ifelse() as cases
#' @noRd
latex_cases <- function(node, env) {
  rows <- character()
  repeat {
    args <- as.list(node)[-1L]
    rows <- c(rows, paste0(
      latex_node(args[[2L]], env, "top"), " & \\text{if } ", latex_node(args[[1L]], env, "top")
    ))
    if (length(args) < 3L) {
      break
    }
    otherwise <- args[[3L]]
    while (latex_is_call(otherwise, c("(", "{")) && length(otherwise) == 2L) otherwise <- otherwise[[2L]]
    if (latex_is_call(otherwise, "if") || (latex_is_call(otherwise, "ifelse") && length(otherwise) == 4L)) {
      node <- otherwise
      next
    }
    rows <- c(rows, paste0(latex_node(otherwise, env, "top"), " & \\text{otherwise}"))
    break
  }
  paste0("\\begin{cases} ", paste(rows, collapse = " \\\\ "), " \\end{cases}")
}


#' A random draw as its distribution, e.g. runif(1) as U(0, 1)
#' @noRd
latex_distribution <- function(node, fname, env) {
  spec <- .latex_distributions[[fname]]
  fun <- get(fname, envir = asNamespace("stats"))
  a <- latex_match_args(node, fun, fill = TRUE)
  # rgamma() given a scale instead of a rate
  given <- names(latex_match_args(node, fun))
  if (fname == "rgamma" && "scale" %in% given && !"rate" %in% given) {
    a[["rate"]] <- call("/", 1, a[["scale"]])
  }
  parts <- vapply(spec[["args"]], function(arg) {
    x <- a[[arg]]
    if (is.null(x)) {
      return(latex_name_symbol(arg))
    }
    if (identical(arg, spec[["square"]])) {
      if (is.numeric(x) && length(x) == 1L) {
        return(latex_number(x^2))
      }
      return(paste0(latex_node(x, env, "base"), "^{2}"))
    }
    latex_node(x, env, "arg")
  }, character(1))
  paste0(spec[["tex"]], latex_paren(paste(parts, collapse = ", ")))
}


#' The general definition of an sdbuildR helper, e.g. hill(x, slope, ...) = ...
#' @noRd
latex_helper_definition <- function(key) {
  h <- .latex_helpers[[key]]
  env <- list(vars = character(), local = h[["args"]], used = new.env())
  lhs <- paste0(
    "\\operatorname{", h[["name"]], "}",
    latex_paren(paste(vapply(h[["args"]], latex_name_symbol, character(1)), collapse = ", "))
  )
  paste0(lhs, " &= ", latex_node(str2lang(h[["body"]]), env, "top"))
}


#' The definition of a custom function, e.g. f(x) = ...
#' @noRd
latex_func_definition <- function(eqn, sym, env) {
  node <- tryCatch(str2lang(eqn), error = function(e) NULL)
  if (!latex_is_call(node, "function")) {
    return(paste0(sym, " &= ", latex_eqn(eqn, env)))
  }
  fmls <- names(node[[2L]])
  body <- node[[3L]]
  while (latex_is_call(body, "{") && length(body) == 2L) body <- body[[2L]]
  local_env <- env
  local_env[["local"]] <- c(env[["local"]], fmls)
  lhs <- paste0(sym, latex_paren(paste(vapply(fmls, latex_name_symbol, character(1)), collapse = ", ")))
  paste0(lhs, " &= ", latex_node(body, local_env, "top"))
}


#' A lookup table in words, with its points
#'
#' @param i Row of the lookup in `df`.
#' @param x_tex LaTeX for what the lookup is applied to.
#' @noRd
latex_lookup_text <- function(df, i, x_tex) {
  get_pts <- function(col) {
    v <- df[[col]][[i]]
    if (is.list(v)) v <- v[[1L]]
    as.numeric(v)
  }
  xs <- get_pts("xpts")
  ys <- get_pts("ypts")
  pts <- paste0("(", vapply(xs, latex_number, character(1)), ", ",
    vapply(ys, latex_number, character(1)), ")")
  if (length(pts) > 8L) {
    pts <- c(pts[1:4], "\\ldots", pts[length(pts) - 1:0])
  }
  interp <- df[["interpolation"]][i]
  how <- if (identical(interp, "constant")) "step function of " else "linear interpolation of "
  extrap <- df[["extrapolation"]][i]
  range <- paste0("[", latex_number(min(xs)), ", ", latex_number(max(xs)), "]")
  outside <- if (identical(extrap, "NA")) {
    paste0("\\text{; undefined outside } ", range)
  } else {
    paste0("\\text{; constant outside } ", range)
  }
  paste0(
    "\\text{", how, "} ", x_tex, " \\text{ through } ",
    paste(pts, collapse = ", "), outside
  )
}


#' Whether a constant's equation is an input signal (step(), pulse(), ...)
#' @noRd
latex_is_input_signal <- function(eqn) {
  node <- tryCatch(str2lang(eqn), error = function(e) NULL)
  latex_is_call(node, c("step", "pulse", "ramp", "seasonal"))
}


#' An input signal as a function of time
#' @noRd
latex_input_signal <- function(node, env) {
  fname <- as.character(node[[1L]])
  fun <- get(fname, envir = asNamespace("sdbuildR"))
  a <- latex_match_args(node, fun, fill = TRUE)
  tx <- function(x, ctx = "top") latex_node(x, env, ctx)
  is_num <- function(x, val = NULL) {
    is.numeric(x) && length(x) == 1L && (is.null(val) || x == val)
  }
  add <- function(x, y) if (is_num(x) && is_num(y)) x + y else call("+", x, y)
  scale <- function(height, rest) {
    if (is_num(height, 1)) rest else paste0(tx(height), " \\cdot ", rest)
  }
  cases <- function(rows) paste0("\\begin{cases} ", paste(rows, collapse = " \\\\ "), " \\end{cases}")

  switch(fname,
    step = cases(c(
      paste0("0 & t < ", tx(a[["start"]])),
      paste0(tx(a[["height"]]), " & t \\geq ", tx(a[["start"]]))
    )),
    pulse = if (is.null(a[["repeat_interval"]])) {
      cases(c(
        paste0(
          tx(a[["height"]]), " & ", tx(a[["start"]]), " \\leq t < ",
          tx(add(a[["start"]], a[["width"]]))
        ),
        "0 & \\text{otherwise}"
      ))
    } else {
      cases(c(
        paste0(
          tx(a[["height"]]), " & t \\geq ", tx(a[["start"]]), " \\text{ and } ",
          latex_paren(paste0("t - ", tx(a[["start"]]))), " \\bmod ",
          tx(a[["repeat_interval"]], "base"), " < ", tx(a[["width"]])
        ),
        "0 & \\text{otherwise}"
      ))
    },
    ramp = {
      from_start <- if (is_num(a[["start"]], 0)) "t" else paste0("t - ", tx(a[["start"]]))
      duration <- if (is_num(a[["start"]]) && is_num(a[["finish"]])) {
        latex_number(a[["finish"]] - a[["start"]])
      } else {
        paste0(tx(a[["finish"]]), " - ", tx(a[["start"]]))
      }
      cases(c(
        paste0("0 & t < ", tx(a[["start"]])),
        paste0(
          scale(a[["height"]], paste0("\\frac{", from_start, "}{", duration, "}")),
          " & ", tx(a[["start"]]), " \\leq t < ", tx(a[["finish"]])
        ),
        paste0(tx(a[["height"]]), " & t \\geq ", tx(a[["finish"]]))
      ))
    },
    seasonal = {
      shifted <- if (is_num(a[["shift"]], 0)) "t" else latex_paren(paste0("t - ", tx(a[["shift"]])))
      paste0("\\cos", latex_paren(paste0(
        "\\frac{2\\pi ", shifted, "}{", tx(a[["period"]], "frac"), "}"
      )))
    }
  )
}
