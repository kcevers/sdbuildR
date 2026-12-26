# ==============================================================================
# AST-based R -> Julia equation translation
# ==============================================================================
# Translates an R equation to Julia by walking R's parse tree and emitting Julia
# directly. Function calls are mapped with the table syntax_julia (see
# julia_conv_calls.R). Anything it cannot translate is an error that names the
# construct.


#' Translate one R equation to Julia via its parse tree
#'
#' @param eqn Length-1 character R equation.
#' @param var_names Character vector of model variable names.
#' @returns Julia string. Several statements are translated one per line.
#' @noRd
convert_eqn_ast_julia <- function(eqn, var_names) {
  parsed <- parse(text = eqn, keep.source = FALSE)
  stmts <- vapply(parsed, emit_julia_node, character(1), var_names = var_names)
  paste(stmts, collapse = "\n")
}


#' Stop with an error for R code that has no Julia translation
#'
#' @param problem What cannot be translated.
#' @param hint How to rewrite it, if there is a way.
#' @noRd
.ast_unsupported <- function(problem, hint = NULL) {
  # The text may quote code with braces, which cli would interpolate
  escape <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
  cli::cli_abort(c("x" = escape(problem), "i" = escape(hint)),
    class = "stockflow_julia_conversion_error", call = NULL
  )
}


# R binary operators and their Julia versions. Arithmetic, comparisons and
# & and | work element by element; && and || stay scalar. %% and %/% become the
# Unicode operators of SystemDynamicsBuildR.jl (mod and fld), written as \u
# escapes that decode_unicode() turns into the characters, and %*% is *. (%in% is
# translated separately.)
.julia_binary_ops <- c(
  "+" = ".+", "-" = ".-", "*" = ".*", "/" = "./", "^" = ".^",
  "==" = ".==", "!=" = ".!=", "<" = ".<", ">" = ".>",
  "<=" = ".<=", ">=" = ".>=",
  "&" = ".&", "|" = ".|", "&&" = "&&", "||" = "||",
  "%%" = ".\\u2295", "%/%" = ".\\u2298", "%*%" = "*"
)

# Operators whose Julia version is ordered differently than in R: R's %op%
# bind tighter than * and /, and Julia's & and | bind as tightly as * and +,
# where R's come after comparisons. Their operands and result get parentheses.
.julia_regrouped_ops <- c("%%", "%/%", "%*%", "&", "|")


#' Put an emitted operand in parentheses if it is an operator expression
#'
#' The parse tree keeps R's grouping, and Julia orders arithmetic and
#' comparisons as R does. Where the two differ (see .julia_regrouped_ops, and
#' !), the operand is put in parentheses so it keeps R's grouping.
#'
#' @param node The operand's parse tree.
#' @param emitted The operand translated to Julia.
#' @noRd
.julia_operand <- function(node, emitted) {
  head <- if (is.call(node) && is.symbol(node[[1L]])) as.character(node[[1L]]) else ""
  if (nzchar(head) && !grepl("^[A-Za-z.]", head) && !head %in% c("(", "[", "[[", "{")) {
    return(paste0("(", emitted, ")"))
  }
  emitted
}


#' Format an R numeric/logical literal as a Julia literal
#'
#' @param as_int If TRUE, whole numbers are emitted as Julia integers (for array
#'   indices and ranges); otherwise as Floats (Julia infers Int otherwise, which
#'   can trigger InexactError in numeric code).
#' @noRd
num_to_julia <- function(x, as_int = FALSE) {
  if (is.logical(x)) {
    if (is.na(x)) {
      return("missing")
    }
    return(if (isTRUE(x)) "true" else "false")
  }
  if (is.nan(x)) {
    return("NaN")
  }
  if (is.infinite(x)) {
    return(if (x > 0) "Inf" else "-Inf")
  }
  if (is.na(x)) {
    return("missing")
  }
  if (as_int && x == round(x)) {
    return(format(as.integer(round(x)), scientific = FALSE, trim = TRUE))
  }
  number_to_code(x)
}


#' Julia code of a whole number, for where Julia needs an integer
#'
#' As R does, a number with decimals is cut off.
#'
#' @param code Julia code of a number.
#' @noRd
julia_integer <- function(code) {
  if (grepl("^[0-9]+(\\.0)?$", code)) {
    sub(".0", "", code, fixed = TRUE)
  } else if (grepl("^(length|size)\\([^()]*\\)$", code)) {
    code
  } else {
    sprintf("trunc(Int, %s)", code)
  }
}


#' Emit a node as a Julia array index/range bound (integers stay integers)
#'
#' Numbers in Julia equations are floats, which Julia does not take as an index.
#'
#' @param is_position Whether the index is one number, as in `x[[i]]`, and not possibly a
#'   logical vector, as in `x[i]`.
#' @noRd
emit_julia_index <- function(node, var_names, is_position = FALSE) {
  if (rlang::is_syntactic_literal(node) && is.logical(node)) {
    .ast_unsupported("Logical indices such as `x[TRUE]` are not supported in Julia equations.")
  }
  if (is.character(node)) {
    .ast_unsupported("Names as indices, such as `x[[\"a\"]]`, are not supported in Julia equations.", "Use the position instead.")
  }
  if (rlang::is_syntactic_literal(node) && is.numeric(node)) {
    if (node != round(node)) {
      .ast_unsupported("Indices that are not whole numbers are not supported in Julia equations.")
    }
    return(num_to_julia(node, as_int = TRUE))
  }
  head <- if (is.call(node)) rlang::call_name(node) %||% "" else ""
  if (head == "-" && length(node) == 2L && is.numeric(node[[2L]])) {
    return(paste0("-", emit_julia_index(node[[2L]], var_names)))
  }
  if (head %in% c("c", ":")) {
    items <- vapply(as.list(node)[-1L], emit_julia_index, character(1), var_names = var_names, is_position = TRUE)
    return(if (head == "c") paste0("[", paste(items, collapse = ", "), "]") else paste(items, collapse = ":"))
  }
  code <- emit_julia_node(node, var_names)
  if (is_position) {
    julia_integer(code)
  } else if (head %in% c("+", "-", "*", "/", "^", "%%", "%/%")) {
    sprintf("trunc.(Int, %s)", code)
  } else {
    code
  }
}


#' Emit the statements of a block body (no begin/end wrapper)
#'
#' Indented by four spaces, which also indents the bodies of blocks inside it.
#' A string literal never spans lines (see emit_julia_node()), so indenting
#' cannot change one.
#' @noRd
emit_julia_body <- function(node, var_names) {
  body <- if (is.call(node) && identical(as.character(node[[1L]]), "{")) {
    stmts <- as.list(node)[-1L]
    paste(
      vapply(stmts, emit_julia_node, character(1), var_names = var_names),
      collapse = "\n"
    )
  } else {
    emit_julia_node(node, var_names)
  }
  gsub("(^|\n)(?=.)", "\\1    ", body, perl = TRUE)
}


#' Emit an if/else-if/else chain
#' @noRd
emit_julia_if <- function(node, var_names, keyword = "if", close = TRUE) {
  args <- as.list(node)[-1L]
  out <- paste0(
    keyword, " ", emit_julia_node(args[[1L]], var_names), "\n",
    emit_julia_body(args[[2L]], var_names)
  )

  if (length(args) == 3L) {
    else_node <- args[[3L]]
    if (is.call(else_node) && identical(rlang::call_name(else_node), "if")) {
      out <- paste0(out, "\n", emit_julia_if(else_node, var_names,
        keyword = "elseif", close = FALSE
      ))
    } else {
      out <- paste0(out, "\nelse\n", emit_julia_body(else_node, var_names))
    }
  }

  if (close) {
    out <- paste0(out, "\nend")
  }
  out
}


#' Emit a function definition (named if `name` supplied, else anonymous)
#' @noRd
emit_julia_function <- function(fn_node, name, var_names) {
  fmls <- fn_node[[2L]]
  body <- fn_node[[3L]]
  nms <- names(fmls)

  if (any(nms == "...")) {
    .ast_unsupported("Functions with a `...` argument are not supported in Julia equations.")
  }

  # A formal with no default is R's empty/"missing argument" symbol. Assigning it
  # to a local makes missing() report TRUE, which we can test before using it
  # (using it directly would raise "argument is missing").
  parts <- character(length(fmls))
  has_default <- logical(length(fmls))
  for (i in seq_along(fmls)) {
    default <- fmls[[i]]
    if (missing(default)) {
      parts[i] <- nms[i]
    } else {
      has_default[i] <- TRUE
      parts[i] <- paste0(nms[i], " = ", emit_julia_node(default, var_names))
    }
  }
  if (any(has_default) && any(!has_default[seq.int(min(which(has_default)), length(has_default))])) {
    .ast_unsupported(
      "In Julia, function arguments with a default value must come after those without one.",
      "Change the order of the arguments, e.g. `function(x, a = 1)` instead of `function(a = 1, x)`."
    )
  }

  args <- paste(parts, collapse = ", ")
  # An anonymous function as `(x) -> begin ... end`: Julia 1.12 takes about a
  # second to parse its first `function (x) ... end`
  header <- if (!is.null(name) && nzchar(name)) {
    paste0("function ", name, "(", args, ")")
  } else {
    paste0("(", args, ") -> begin")
  }
  paste0(header, "\n", emit_julia_body(body, var_names), "\nend")
}


#' Recursively emit Julia for a parsed R node
#' @noRd
emit_julia_node <- function(node, var_names) {
  if (is.null(node)) {
    return("nothing")
  }

  # Literals: numbers, logicals, strings
  if (rlang::is_syntactic_literal(node)) {
    if (is.character(node)) {
      return(encodeString(node, quote = "\""))
    }
    return(num_to_julia(node))
  }

  # Bare names (variables, constants like pi); R loop keywords -> Julia
  if (is.symbol(node)) {
    nm <- as.character(node)
    if (nm == "T") {
      return("true")
    }
    if (nm == "F") {
      return("false")
    }
    if (nm == "next") {
      return("continue")
    }
    return(nm)
  }

  if (!is.call(node)) {
    .ast_unsupported(paste0(
      "`", paste(deparse(node), collapse = " "), "` (of type ", typeof(node),
      ") is not supported in Julia equations."
    ))
  }

  fname <- tryCatch(rlang::call_name(node), error = function(e) NULL)
  args <- as.list(node)[-1L]

  # --- Assignment -----------------------------------------------------------
  if (!is.null(fname) && fname %in% c("<-", "<<-", "=")) {
    lhs <- args[[1L]]
    rhs <- args[[2L]]
    # `name = function(...) {...}` becomes a named Julia function definition.
    if (is.call(rhs) && identical(as.character(rhs[[1L]]), "function")) {
      return(emit_julia_function(rhs, emit_julia_node(lhs, var_names), var_names))
    }
    return(paste0(
      emit_julia_node(lhs, var_names), " = ", emit_julia_node(rhs, var_names)
    ))
  }

  # --- Control flow ---------------------------------------------------------
  if (!is.null(fname)) {
    if (fname == "function") {
      return(emit_julia_function(node, NULL, var_names))
    }
    if (fname == "{") {
      return(paste0("begin\n", emit_julia_body(node, var_names), "\nend"))
    }
    if (fname == "if") {
      return(emit_julia_if(node, var_names))
    }
    if (fname == "for") {
      return(paste0(
        "for ", emit_julia_node(args[[1L]], var_names),
        " in ", emit_julia_node(args[[2L]], var_names), "\n",
        emit_julia_body(args[[3L]], var_names), "\nend"
      ))
    }
    if (fname == "while") {
      return(paste0(
        "while ", emit_julia_node(args[[1L]], var_names), "\n",
        emit_julia_body(args[[2L]], var_names), "\nend"
      ))
    }
    if (fname == "repeat") {
      return(paste0("while true\n", emit_julia_body(args[[1L]], var_names), "\nend"))
    }
    if (fname == "break") {
      return("break")
    }
    if (fname == "next") {
      return("continue")
    }
  }

  # --- Parentheses ----------------------------------------------------------
  if (identical(fname, "(")) {
    return(paste0("(", emit_julia_node(args[[1L]], var_names), ")"))
  }

  # --- Range a:b (operands keep integer form) -------------------------------
  # From a whole number, all values are whole numbers, as in 1:n
  if (identical(fname, ":")) {
    from <- emit_julia_index(args[[1L]], var_names)
    to <- emit_julia_index(args[[2L]], var_names, is_position = grepl("^-?[0-9]+$", from))
    return(paste0(from, ":", to))
  }

  # --- Indexing x[i], x[[i]] -> x[i] (integer indices) ----------------------
  if (!is.null(fname) && fname %in% c("[", "[[")) {
    base <- emit_julia_node(args[[1L]], var_names)
    idx <- vapply(args[-1L], emit_julia_index, character(1), var_names = var_names, is_position = fname == "[[")
    return(paste0(base, "[", paste(idx, collapse = ", "), "]"))
  }

  # --- Unary +/- and logical not -------------------------------------------
  if (length(args) == 1L && !is.null(fname) &&
    fname %in% c("-", "+", "!")) {
    operand <- emit_julia_node(args[[1L]], var_names)
    # R's ! applies to a whole comparison (!a == b is !(a == b)); Julia's ! only
    # to what directly follows it. Like R's, it works element by element.
    if (fname == "!") {
      return(paste0(".!", .julia_operand(args[[1L]], operand)))
    }
    return(paste0(fname, operand))
  }

  # --- Binary operators -----------------------------------------------------
  # A negative number to a fractional power is NaN in R but an error in Julia,
  # so powers go through r_pow() (see src/r_functions.jl in
  # SystemDynamicsBuildR.jl), unless the
  # exponent is a whole number written out, where both agree.
  if (identical(fname, "^") && length(args) == 2L) {
    exponent <- args[[2L]]
    if (!(is.numeric(exponent) && length(exponent) == 1L &&
      is.finite(exponent) && exponent == round(exponent))) {
      return(paste0(
        "r_pow.(", emit_julia_node(args[[1L]], var_names), ", ",
        emit_julia_node(exponent, var_names), ")"
      ))
    }
  }

  if (length(args) == 2L && !is.null(fname) &&
    fname %in% c(names(.julia_binary_ops), "%in%")) {
    lhs <- emit_julia_node(args[[1L]], var_names)
    rhs <- emit_julia_node(args[[2L]], var_names)
    # 1:3 * 2 is (1:3) * 2 in R, and 1:(3 * 2) in Julia
    is_range <- vapply(args, function(x) is.call(x) && identical(x[[1L]], quote(`:`)), NA)
    if (is_range[[1L]]) lhs <- paste0("(", lhs, ")")
    if (is_range[[2L]]) rhs <- paste0("(", rhs, ")")
    # x %in% table checks each element of x, which in(table).(x) does
    if (fname == "%in%") {
      return(paste0("in(", rhs, ").(", lhs, ")"))
    }
    if (fname %in% .julia_regrouped_ops) {
      return(paste0(
        "(", .julia_operand(args[[1L]], lhs), " ", .julia_binary_ops[[fname]],
        " ", .julia_operand(args[[2L]], rhs), ")"
      ))
    }
    return(paste0(lhs, " ", .julia_binary_ops[[fname]], " ", rhs))
  }

  # --- c(...) -> [...] ------------------------------------------------------
  if (identical(fname, "c")) {
    items <- vapply(args, emit_julia_node, character(1), var_names = var_names)
    if (all(vapply(args, rlang::is_syntactic_literal, logical(1)))) {
      return(paste0("[", paste(items, collapse = ", "), "]"))
    }
    # With `;`, the values of a vector become elements, as in R
    return(paste0("[", paste(items, collapse = "; "), if (length(items) == 1L) ";", "]"))
  }

  # --- list(...) -> [...], without joining vectors --------------------------
  if (identical(fname, "list") && is.null(names(args))) {
    items <- vapply(args, emit_julia_node, character(1), var_names = var_names)
    return(paste0("[", paste(items, collapse = ", "), "]"))
  }

  # --- Call of a function written in place: (function(x) x^2)(3) ------------
  if (is.call(node[[1L]]) && identical(node[[1L]][[1L]], quote(`(`)) &&
    is.call(node[[1L]][[2L]]) && identical(node[[1L]][[2L]][[1L]], quote(`function`))) {
    items <- vapply(args, emit_julia_node, character(1), var_names = var_names)
    return(paste0(emit_julia_node(node[[1L]], var_names), "(", paste(items, collapse = ", "), ")"))
  }

  # --- sapply(), vapply() and Filter() --------------------------------------
  if (!is.null(fname) && fname %in% c("sapply", "vapply", "Filter")) {
    node <- simplify_julia_map(node, fname)
    fname <- rlang::call_name(node)
    args <- as.list(node)[-1L]
  }

  # --- Function calls -------------------------------------------------------
  # Other operators (e.g. %o%), and calls of anything but a function name
  # (e.g. (f)(x)), have no translation.
  if (is.null(fname) || !grepl("^[A-Za-z.][A-Za-z0-9._]*$", fname)) {
    head <- paste(deparse(node[[1L]]), collapse = " ")
    .ast_unsupported(paste0("`", head, "` is not supported in Julia equations."))
  }
  emit_julia_call(node, fname, args, var_names)
}
