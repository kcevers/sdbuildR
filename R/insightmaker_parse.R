# ==============================================================================
# Insight Maker importer, step 2: parse the equations
# ==============================================================================
# Turns the text of an equation or of the macros into a tree of R calls, which
# insightmaker_translate.R turns into R code. Nothing here knows about sdbuildR or
# about the model the equation belongs to.
#
# What R has too becomes the same call in R: numbers, text, operators, `(`, `{`,
# `if`, `for`, `while`, `function`, `<-` and function calls. A word keeps the
# spelling it has in the equation. What R does not have becomes a call whose name
# is in braces, so it cannot be mistaken for a function of the model:
#
#   {variable}("Birth Rate")      [Birth Rate]
#   {vector}(1, a = 2)            {1, a: 2}
#   {units}(5, c(Years = 1))      {5 Years}
#   {range}(1, 9, 2)              1:2:9, and the values of a For loop
#   {index}(x, 2)                 x{2}
#   {member}(x, "Sort")           x.Sort
#   {xor}(a, b), {mod}(a, b)      a xor b, a mod b
#   {try}(a, "e", b)              Try a Catch e b End Try
#   {throw}(a), {return}(a)       Throw a, Return a


# ---- Tokens ------------------------------------------------------------------

.im_token_types <- c(
  comment = "//[^\n]*|#[^\n]*|/\\*(?s:.*?)(?:\\*/|$)",
  newline = "\n",
  space = "[\\h\f]+",
  variable = "\\[\\[[^\\[\\]]+\\]\\]|\\[[^\\[\\]]+\\]",
  text = "'[^']*'|\"(?:[^\"\\\\]|\\\\.)*\"",
  number = "(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?",
  word = "\\p{L}[\\p{L}\\p{N}_]*",
  symbol = "<-|\\|\\||&&|==|!=|<>|<=|>=|<<|>>|[-+*/%^=<>!(){},.:\\x{AB}\\x{BB}]",
  unknown = "(?s:.)"
)

# Words that cannot be the name of a variable or function
.im_reserved <- c(
  "while", "for", "from", "in", "to", "by", "loop", "if", "then", "else",
  "function", "end", "return", "new", "try", "catch", "throw", "or", "xor",
  "and", "mod", "not", "per", "squared", "cubed"
)


#' Split Insight Maker code into tokens
#'
#' @param code Text of an equation or of the macros.
#' @returns Environment the parser reads from: `type` and `text` of each token,
#'   `is` (what the parser compares: the lower-case text of words and symbols, the
#'   type in angle brackets for the rest), `gap` (whether there is space before
#'   it), the position `at`, and the `comments`.
#' @noRd
im_tokens <- function(code) {
  code <- gsub("\r\n?", "\n", enc2utf8(code))
  pattern <- paste0("(?<", names(.im_token_types), ">", .im_token_types, ")", collapse = "|")
  found <- gregexpr(pattern, code, perl = TRUE)[[1L]]
  if (found[1L] == -1L) {
    text <- type <- character(0)
  } else {
    text <- regmatches(code, list(found))[[1L]]
    type <- names(.im_token_types)[max.col(attr(found, "capture.length") > 0L, "first")]
  }

  is_comment <- type == "comment"
  comments <- trimws(gsub("^(//|#+|/\\*+)|\\*+/$", "", text[is_comment]))

  blank <- is_comment | type == "space"
  gap <- c(FALSE, blank)[seq_along(blank)]
  type <- c(type[!blank], "end")
  text <- c(text[!blank], "")
  is <- ifelse(type %in% c("word", "symbol", "newline"), tolower(text), paste0("<", type, ">"))
  list2env(
    list(type = type, text = text, is = is, gap = c(gap[!blank], TRUE), at = 1L, comments = comments[nzchar(comments)]),
    parent = emptyenv()
  )
}


# Whether the next token (or the one `ahead` of it) is one of `what`
im_is <- function(p, what, ahead = 0L) {
  p$is[min(p$at + ahead, length(p$is))] %in% what
}

# Move past the next token and return its text
im_next <- function(p) {
  p$at <- p$at + 1L
  p$text[p$at - 1L]
}

# Move past the next token if it is one of `what`
im_accept <- function(p, what) {
  found <- im_is(p, what)
  if (found) p$at <- p$at + 1L
  found
}

im_expect <- function(p, what) {
  if (!im_accept(p, what)) im_syntax_error(p, paste0("expected `", what[1L], "`"))
}

im_skip_newlines <- function(p) {
  while (im_is(p, "\n")) p$at <- p$at + 1L
}

im_syntax_error <- function(p, problem) {
  found <- switch(p$type[p$at],
    end = "the end",
    newline = "the end of the line",
    paste0("`", p$text[p$at], "`")
  )
  im_error(paste0(problem, ", found ", found))
}

# An equation that cannot be read or translated, which im_translate() reports
im_error <- function(message) {
  stop(message, call. = FALSE)
}


# ---- Statements --------------------------------------------------------------

#' Parse Insight Maker code
#'
#' @param code Text of an equation or of the macros.
#' @returns List with the `statements` (a list of calls) and the `comments`.
#' @noRd
im_parse <- function(code) {
  p <- im_tokens(code)
  block <- im_block(p)
  if (!im_is(p, "<end>")) im_error(paste0("unexpected `", p$text[p$at], "`"))
  list(statements = as.list(block)[-1L], comments = p$comments)
}

# The statements up to the End, Else or Catch that closes the block
im_block <- function(p) {
  closes <- c("end", "else", "catch", "<end>")
  statements <- list()
  im_skip_newlines(p)
  while (!im_is(p, closes)) {
    statements <- c(statements, list(im_statement(p)))
    if (!im_is(p, c("\n", closes))) im_syntax_error(p, "expected the end of the line")
    im_skip_newlines(p)
  }
  as.call(c(list(as.name("{")), statements))
}

im_end <- function(p, what) {
  im_expect(p, "end")
  im_expect(p, what)
}

im_statement <- function(p) {
  if (im_accept(p, "if")) {
    im_if(p)
  } else if (im_accept(p, "while")) {
    condition <- im_expression(p)
    body <- im_block(p)
    im_end(p, "loop")
    call("while", condition, body)
  } else if (im_accept(p, "for")) {
    im_for(p)
  } else if (im_accept(p, "try")) {
    body <- im_block(p)
    im_expect(p, "catch")
    message <- im_name(p)
    otherwise <- im_block(p)
    im_end(p, "try")
    call("{try}", body, message, otherwise)
  } else if (im_accept(p, "return")) {
    call("{return}", im_expression(p))
  } else if (im_accept(p, "throw")) {
    call("{throw}", im_expression(p))
  } else if (im_is(p, "function") && im_is_name(p, 1L)) {
    im_next(p)
    name <- im_name(p)
    call("<-", as.name(name), im_function(p, block = TRUE))
  } else {
    im_assignment(p)
  }
}

# After If: the condition up to End If. Else If continues the same statement.
im_if <- function(p) {
  condition <- im_expression(p)
  im_skip_newlines(p)
  im_accept(p, "then")
  yes <- im_block(p)
  if (im_accept(p, "else")) {
    if (im_accept(p, "if")) {
      return(call("if", condition, yes, im_if(p)))
    }
    no <- im_block(p)
    im_end(p, "if")
    call("if", condition, yes, no)
  } else {
    im_end(p, "if")
    call("if", condition, yes)
  }
}

# After For: `i From 1 To 9 By 2` or `x In {1, 2}`
im_for <- function(p) {
  name <- im_name(p)
  if (im_accept(p, "in")) {
    values <- im_expression(p)
  } else {
    im_expect(p, "from")
    from <- im_expression(p)
    im_expect(p, "to")
    to <- im_expression(p)
    values <- call("{range}", from, to, if (im_accept(p, "by")) im_expression(p) else 1)
  }
  body <- im_block(p)
  im_end(p, "loop")
  call("for", as.name(name), values, body)
}

# After Function and its name, if it has one: `(a, b = 2)` and what it does
im_function <- function(p, block = im_is(p, "\n")) {
  im_expect(p, "(")
  parameters <- im_arguments(p, ")")
  force(block)
  if (block) {
    body <- im_block(p)
    im_end(p, "function")
  } else {
    body <- im_expression(p)
  }
  im_function_call(parameters, body)
}

# A function from its arguments as they were written: `b = 2` was read as the
# comparison `b == 2`, and here it is a default
im_function_call <- function(parameters, body) {
  has_default <- vapply(parameters, function(x) is.call(x) && identical(x[[1L]], as.name("==")), NA)
  names <- lapply(seq_along(parameters), function(i) {
    if (has_default[i]) parameters[[i]][[2L]] else parameters[[i]]
  })
  if (!all(vapply(names, is.name, NA))) im_error("the arguments of a function must be names")
  defaults <- rep(alist(x = ), length(parameters))
  defaults[has_default] <- lapply(parameters[has_default], `[[`, 3L)
  names(defaults) <- vapply(names, as.character, "")
  call("function", as.pairlist(defaults), body)
}

# An expression, or `x <- 5`, `x, y <- {1, 2}`, `x{1} <- 5`, `f(x, n = 2) <- x^n`
im_assignment <- function(p) {
  targets <- list(im_expression(p))
  while (im_accept(p, ",")) targets <- c(targets, list(im_expression(p)))
  if (length(targets) == 1L && !im_is(p, "<-")) {
    return(targets[[1L]])
  }
  im_expect(p, "<-")
  value <- im_expression(p)
  target <- if (length(targets) == 1L) targets[[1L]] else as.call(c(list(as.name("{vector}")), targets))

  is_function <- is.call(target) && is.name(target[[1L]]) && !startsWith(as.character(target[[1L]]), "{")
  if (is_function) {
    value <- im_function_call(as.list(target)[-1L], value)
    target <- target[[1L]]
  }
  call("<-", target, value)
}


# ---- Expressions -------------------------------------------------------------

# The operators and the calls they become, from the loosest to the tightest
.im_operators <- list(
  c("or" = "|", "||" = "|"),
  c("xor" = "{xor}"),
  c("and" = "&", "&&" = "&"),
  c("=" = "==", "==" = "==", "<>" = "!=", "!=" = "!="),
  c("<" = "<", "<=" = "<=", ">" = ">", ">=" = ">="),
  c("+" = "+", "-" = "-"),
  c("*" = "*", "/" = "/", "%" = "{mod}", "mod" = "{mod}")
)

im_expression <- function(p, level = 1L) {
  if (level > length(.im_operators)) {
    return(im_range(p))
  }
  left <- im_expression(p, level + 1L)
  while (im_is(p, names(.im_operators[[level]]))) {
    operator <- .im_operators[[level]][[p$is[p$at]]]
    im_next(p)
    im_skip_newlines(p)
    left <- call(operator, left, im_expression(p, level + 1L))
  }
  left
}

# `from:to` or `from:step:to`
im_range <- function(p) {
  from <- im_negative(p)
  if (!im_accept(p, ":")) {
    return(from)
  }
  to <- im_negative(p)
  if (!im_accept(p, ":")) {
    return(call(":", from, to))
  }
  call("{range}", from, im_negative(p), to)
}

im_negative <- function(p) {
  if (im_accept(p, "-")) call("-", im_negative(p)) else im_power(p)
}

# `^` groups from the right, and its exponent can be negative: `2^-3^2` is
# `2^((-3)^2)`
im_power <- function(p, negative = FALSE) {
  # Before the base is read, as it can be the next token
  force(negative)
  base <- im_not(p)
  if (negative) base <- call("-", base)
  if (im_accept(p, "^")) call("^", base, im_power(p, im_accept(p, "-"))) else base
}

# Not only applies to the value after it: `not a = b` is `(not a) = b`
im_not <- function(p) {
  if (im_accept(p, c("not", "!"))) call("!", im_not(p)) else im_value(p)
}

# A value with what directly follows it: `f(x)`, `x{1}`, `x<<1>>`, `x.name`
im_value <- function(p) {
  value <- im_single_value(p)
  while (!p$gap[p$at] && im_is(p, c("(", "{", "<<", "\u00ab", "."))) {
    opened <- im_next(p)
    value <- switch(opened,
      "(" = as.call(c(list(value), im_arguments(p, ")"))),
      "." = call("{member}", value, im_label(p)),
      as.call(c(list(as.name("{index}"), value), im_arguments(p, c("}", ">>", "\u00bb"))))
    )
  }
  value
}

im_single_value <- function(p) {
  type <- p$type[p$at]
  is <- p$is[p$at]
  if (type == "end" || is %in% c("\n", setdiff(.im_reserved, "function"))) {
    im_syntax_error(p, "expected a value")
  }
  text <- im_next(p)
  switch(type,
    number = as.numeric(text),
    text = im_text(text),
    variable = call("{variable}", trimws(gsub("^\\[+|\\]+$", "", text))),
    word = switch(is, true = TRUE, false = FALSE, `function` = im_function(p), as.name(text)),
    switch(is,
      "(" = {
        im_skip_newlines(p)
        value <- im_expression(p)
        im_skip_newlines(p)
        im_expect(p, ")")
        call("(", value)
      },
      "{" = im_vector(p, "}"),
      "<<" = , "\u00ab" = im_vector(p, c(">>", "\u00bb")),
      {
        p$at <- p$at - 1L
        im_syntax_error(p, "expected a value")
      }
    )
  )
}

# What is between the quotes; only double quotes have escapes
im_text <- function(text) {
  inside <- substr(text, 2L, nchar(text) - 1L)
  if (startsWith(text, "'")) {
    return(inside)
  }
  escapes <- c("\\n" = "\n", "\\t" = "\t", "\\\\" = "\\", "\\\"" = "\"")
  found <- gregexpr("\\\\.", inside)
  regmatches(inside, found) <- lapply(regmatches(inside, found), function(x) {
    ifelse(x %in% names(escapes), escapes[x], x)
  })
  inside
}

im_comma <- function(p, close) {
  if (!im_accept(p, ",")) im_syntax_error(p, paste0("expected `,` or `", close[1L], "`"))
  im_skip_newlines(p)
}

# After the opening bracket: expressions separated by commas. `*` alone stands for
# all elements of a dimension.
im_arguments <- function(p, close) {
  arguments <- list()
  im_skip_newlines(p)
  while (!im_accept(p, close)) {
    if (length(arguments) > 0L) im_comma(p, close)
    arguments <- c(arguments, list(if (im_accept(p, "*")) as.name("*") else im_expression(p)))
    im_skip_newlines(p)
  }
  arguments
}

# After the opening bracket: `{1, 2}`, `{a: 1, "b": 2}` or a number with units,
# `{5 Years}`
im_vector <- function(p, close) {
  values <- list()
  labels <- character(0)
  im_skip_newlines(p)
  while (!im_accept(p, close)) {
    if (length(values) > 0L) im_comma(p, close)
    label <- ""
    if (p$type[p$at] %in% c("word", "text") && im_is(p, ":", 1L)) {
      label <- im_label(p)
      im_next(p)
      im_skip_newlines(p)
    }
    value <- im_expression(p)
    if (length(values) == 0L && !nzchar(label) && !im_is(p, c(",", "\n", close))) {
      units <- im_units(p)
      im_expect(p, close)
      return(call("{units}", value, units))
    }
    values <- c(values, list(value))
    labels <- c(labels, label)
    im_skip_newlines(p)
  }
  if (any(nzchar(labels))) names(values) <- labels
  as.call(c(list(as.name("{vector}")), values))
}


# ---- Units -------------------------------------------------------------------

# Units as the exponent of each name: `people/Years^2` is c(people = 1, Years = -2).
# `per` binds less tightly than `*` and `/`.
im_units <- function(p, operators = c("per", "/", "*")) {
  units <- if ("per" %in% operators) im_units(p, c("/", "*")) else im_unit(p)
  while (im_is(p, operators)) {
    sign <- if (im_next(p) == "*") 1 else -1
    units <- c(units, sign * if ("per" %in% operators) im_units(p, c("/", "*")) else im_unit(p))
  }
  units
}

im_unit <- function(p) {
  if (im_accept(p, "(")) {
    unit <- im_units(p)
    im_expect(p, ")")
  } else if (p$type[p$at] == "number") {
    im_next(p)
    unit <- numeric(0)
  } else {
    name <- im_name(p)
    while (im_is_name(p)) name <- paste(name, im_next(p))
    unit <- stats::setNames(1, name)
  }
  repeat {
    power <- if (im_accept(p, "squared")) {
      2
    } else if (im_accept(p, "cubed")) {
      3
    } else if (im_accept(p, "^")) {
      (if (im_accept(p, "-")) -1 else 1) * as.numeric(im_next(p))
    } else {
      return(unit)
    }
    unit <- unit * power
  }
}


# ---- Names -------------------------------------------------------------------

im_is_name <- function(p, ahead = 0L) {
  at <- min(p$at + ahead, length(p$is))
  p$type[at] == "word" && !p$is[at] %in% .im_reserved
}

im_name <- function(p) {
  if (!im_is_name(p)) im_syntax_error(p, "expected a name")
  im_next(p)
}

# The name of an element of a vector, which can be text
im_label <- function(p) {
  if (p$type[p$at] == "text") im_text(im_next(p)) else im_name(p)
}
