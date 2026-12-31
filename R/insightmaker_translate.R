# ==============================================================================
# Insight Maker importer, step 3: translate the equations to R
# ==============================================================================
# Takes the model as im_read() returns it, and gives the data frame of variables that
# update() takes. im_parse() reads an equation, im_code() turns the result into R code,
# and .im_rules says what becomes of each function.
#
# Two environments carry what this needs to know:
#
#   m   the model: its elements with their names in R, the macros, the rows of the
#       data frame so far, and the problems to tell the user about
#   e   the equation: the name of its variable, the elements it is linked to, and
#       the names of its local variables


#' Translate an Insight Maker model to the variables of a stock-and-flow model
#'
#' @param model List returned by `im_read()`.
#' @returns List with `variables` (data frame for `update()`), `names` (the name in R
#'   of each element), `seed` (set in the macros, or `NULL`) and `problems` (data frame
#'   for `im_report()`).
#' @noRd
im_translate <- function(model) {
  m <- im_model(model)
  im_add_macros(m, model$macros)
  for (i in seq_along(m$names)) im_add_element(m, i)

  code <- im_pass_time(lapply(m$rows, `[[`, "code"), im_field(m, "type") == "func")
  type <- im_field(m, "type")
  type[im_constants(code, type, m$problems$name[m$problems$kind == "function"])] <- "constant"
  variables <- data.frame(
    type = type, name = names(m$rows),
    eqn = vapply(code, function(x) if (is.null(x)) NA_character_ else im_deparse(x), "")
  )
  for (i in c("doc", "from", "to", "source", "interpolation")) variables[[i]] <- im_field(m, i)
  for (i in c("xpts", "ypts")) variables[[i]] <- lapply(unname(m$rows), function(row) row[[i]] %||% NA)
  # The names in Insight Maker. What the import added has no other name.
  original <- match(variables$name, m$names)
  variables$label <- ifelse(is.na(original), variables$name, model$elements$name[original])
  rownames(variables) <- NULL

  list(variables = variables, names = m$names, seed = m$seed, problems = m$problems)
}


# ---- The model ---------------------------------------------------------------

im_model <- function(model) {
  elements <- model$elements
  names <- clean_name(elements$name, protected = .im_r_functions)
  m <- list2env(list(
    elements = elements,
    links = model$links,
    keys = im_key(elements$name),
    names = names,
    taken = c(names, .im_r_functions),
    macros = list(),
    rows = list(),
    units = im_unit_factors(model$settings$time_units, model$settings$units),
    multiples = im_unit_name(model$settings$units$name[which(model$settings$units$scale != 1)]),
    problems = data.frame(kind = character(0), name = character(0), variable = character(0), detail = character(0))
  ), parent = emptyenv())
  m
}

# Insight Maker does not distinguish upper and lower case, or kinds of white space
im_key <- function(name) {
  tolower(trimws(gsub("[[:space:]]+", " ", name)))
}

im_field <- function(m, field, missing = NA_character_) {
  vapply(m$rows, function(row) row[[field]] %||% missing, missing, USE.NAMES = FALSE)
}

im_add_row <- function(m, name, type, ...) {
  m$rows[[name]] <- list(type = type, ...)
}

# A name that no variable has yet
im_new_name <- function(m, name) {
  name <- clean_name(name, protected = m$taken)
  m$taken <- c(m$taken, name)
  name
}

im_problem <- function(e, kind, name, detail = "") {
  problem <- data.frame(kind = kind, name = name, variable = e$name, detail = detail)
  e$m$problems <- unique(rbind(e$m$problems, problem))
}

im_add_element <- function(m, i) {
  element <- lapply(m$elements, `[[`, i)
  name <- m$names[i]
  im_check_units(element$units, list(m = m, name = name))
  if (element$type == "converter") {
    im_add_row(m, name, "lookup",
      doc = element$note, xpts = element$xpts, ypts = element$ypts,
      interpolation = element$interpolation,
      source = if (is.na(element$source)) "t" else m$names[element$source]
    )
    return()
  }
  e <- im_equation_context(m, name,
    linked = m$links$from[m$links$to == i], from = element$from, to = element$to,
    is_initial = element$type == "stock"
  )
  equation <- im_equation(element$eqn, e)
  if (element$type == "flow" && element$non_negative && !im_is_nonnegative(equation$code)) {
    equation$code <- call("nonnegative", equation$code)
  }
  im_add_row(m, name, if (element$type == "variable") "aux" else element$type,
    code = equation$code,
    doc = im_lines(element$note, equation$comments),
    from = m$names[element$from], to = m$names[element$to]
  )
}

# Whether an equation is a number that is not negative
im_is_nonnegative <- function(code) {
  is.numeric(code) && code >= 0
}

im_lines <- function(...) {
  lines <- c(...)
  paste(lines[nzchar(lines)], collapse = "\n")
}


# ---- One equation ------------------------------------------------------------

im_equation_context <- function(m, name, linked = integer(0), from = NA, to = NA, is_macro = FALSE, is_initial = FALSE) {
  list2env(list(
    m = m, name = name, linked = linked, from = from, to = to, is_macro = is_macro, is_initial = is_initial,
    local = character(0), outer = character(0), returns = FALSE
  ), parent = emptyenv())
}

#' Translate the text of an equation
#'
#' An equation that cannot be read or translated is reported, whatever the reason, and
#' becomes a call to `stop()`, so that the model is imported but not simulated with
#' another equation than the original.
#'
#' @param text Equation in Insight Maker.
#' @param e Context from `im_equation_context()`.
#' @returns List with the `code` (R call) and the `comments`.
#' @noRd
im_equation <- function(text, e) {
  tryCatch(
    {
      parsed <- im_parse(text)
      code <- im_body(as.call(c(as.name("{"), parsed$statements)), e)
      if (e$returns) code <- as.call(list(call("(", call("function", NULL, code))))
      list(code = im_unwrap(code, "{"), comments = parsed$comments)
    },
    error = function(error) {
      im_problem(e, "equation", e$name, conditionMessage(error))
      list(
        code = call("stop", paste0("The equation of ", e$name, " could not be imported from Insight Maker")),
        comments = text
      )
    }
  )
}

# The code of an equation or function, of which the last statement gives the value. A
# Return is not needed there.
im_body <- function(block, e) {
  im_code(im_drop_return(block), e)
}

im_drop_return <- function(x) {
  switch(im_head(x),
    "{return}" = return(x[[2L]]),
    "{" = if (length(x) > 1L) x[[length(x)]] <- im_drop_return(x[[length(x)]]),
    "if" = for (i in 3:length(x)) x[[i]] <- im_drop_return(x[[i]])
  )
  x
}

# The function that a call is to, or "" if there is none
im_head <- function(x) {
  if (is.call(x) && is.name(x[[1L]])) as.character(x[[1L]]) else ""
}

# What is in a pair of parentheses, or in braces with a single statement
im_unwrap <- function(x, wrapper = "(") {
  if (im_head(x) == wrapper && length(x) == 2L) im_unwrap(x[[2L]], wrapper) else x
}

im_deparse <- function(code) {
  old <- options(scipen = 10)
  on.exit(options(old))
  paste(deparse(code, width.cutoff = 500L), collapse = "\n")
}


#' Turn what im_parse() returns into R code
#'
#' @param x Call, name or value.
#' @param e Context from `im_equation_context()`.
#' @param used Whether the value of a statement is used. Insight Maker gives 0 for an
#'   If without an Else, and the last value for a loop, where R gives `NULL`.
#' @returns R call, name or value.
#' @noRd
im_code <- function(x, e, used = TRUE) {
  if (is.name(x)) {
    return(im_word(as.character(x), e))
  }
  if (!is.call(x)) {
    return(x)
  }
  head <- im_head(x)
  args <- as.list(x)[-1L]
  code <- function(i) im_code(args[[i]], e)
  switch(head,
    "{" = im_statements(args, e, used),
    "if" = as.call(c(
      as.name("if"), im_condition(code(1L)), im_code(args[[2L]], e, used),
      if (length(args) == 3L) im_code(args[[3L]], e, used) else if (used) call("{", 0)
    )),
    "for" = ,
    "while" = im_loop(head, args, e, used),
    "<-" = {
      # A function can call itself
      if (im_head(args[[2L]]) == "function" && is.name(args[[1L]])) im_local(args[[1L]], e)
      im_assign(args[[1L]], code(2L), e)
    },
    "function" = im_local_function(args[[1L]], args[[2L]], e),
    "{return}" = {
      e$returns <- TRUE
      call("return", code(1L))
    },
    "{throw}" = call("stop", code(1L)),
    "{try}" = {
      handler <- im_local_function(stats::setNames(alist(x = ), args[[2L]]), args[[3L]], e)
      message <- as.name(names(handler[[2L]]))
      handler[[3L]] <- as.call(append(as.list(handler[[3L]]), list(call("<-", message, call("conditionMessage", message))), 1L))
      call("tryCatch", im_code(args[[1L]], e), error = handler)
    },
    "(" = call("(", code(1L)),
    "{variable}" = im_variable(args[[1L]], e),
    "{vector}" = {
      values <- lapply(args, im_code, e)
      if (length(values) == 1L && is.null(names(values))) {
        return(values[[1L]])
      }
      nested <- any(vapply(values, function(value) im_head(value) %in% c("c", "list"), NA))
      as.call(c(as.name(if (nested) "list" else "c"), values))
    },
    "{units}" = im_scale(code(1L), im_unit_factor(args[[2L]], e)),
    "{range}" = call("seq", code(1L), code(2L), by = code(3L)),
    "{index}" = im_index(code(1L), lapply(args[-1L], im_code, e)),
    "{member}" = {
      is_method <- !is.null(im_rule(args[[2L]], method = TRUE))
      if (is_method) im_call(args[[2L]], args[1L], e, method = TRUE) else call("[[", code(1L), args[[2L]])
    },
    "{xor}" = call("xor", im_condition(code(1L)), im_condition(code(2L))),
    "{mod}" = call("rem", im_unwrap(code(1L)), im_unwrap(code(2L))),
    if (head %in% .im_r_operators) {
      im_operator(head, lapply(args, im_code, e))
    } else if (nzchar(head)) {
      im_call(head, args, e)
    } else if (im_head(x[[1L]]) == "{member}") {
      im_call(x[[1L]][[3L]], c(list(x[[1L]][[2L]]), args), e, method = TRUE)
    } else {
      as.call(c(im_code(x[[1L]], e), lapply(args, im_code, e)))
    }
  )
}


# ---- Statements --------------------------------------------------------------

im_statements <- function(statements, e, used) {
  code <- list()
  for (i in seq_along(statements)) {
    statement <- im_code(statements[[i]], e, used && i == length(statements))
    code <- c(code, if (im_head(statement) == "{") as.list(statement)[-1L] else list(statement))
  }
  if (used && length(code) == 0L) code <- list(0)
  as.call(c(as.name("{"), code))
}

im_loop <- function(head, args, e, used) {
  if (head == "for") {
    i <- im_local(args[[1L]], e)
    values <- args[[2L]]
    counts <- im_head(values) == "{range}"
    if (counts) values <- lapply(as.list(values)[-1L], im_code, e) else values <- im_code(values, e)
  }
  body <- im_code(args[[length(args)]], e, used)
  if (used) {
    result <- im_local(as.name("result"), e)
    body <- call("{", call("<-", result, im_unwrap(body, "{")))
  }

  if (head == "while") {
    loop <- call("while", im_condition(im_code(args[[1L]], e)), body)
  } else if (!counts) {
    loop <- call("for", i, values, body)
  } else {
    # A for loop in R needs to know the values in advance, and would count down from 1
    # to 0. Insight Maker checks each time whether it is past the end.
    known <- vapply(values, im_is_number, NA)
    step <- if (known[3L]) eval(values[[3L]]) else 1
    if (all(known) && (eval(values[[2L]]) - eval(values[[1L]])) * step >= 0) {
      sequence <- if (step == 1) call(":", values[[1L]], values[[2L]]) else call("seq", values[[1L]], values[[2L]], by = values[[3L]])
      loop <- call("for", i, sequence, body)
    } else {
      body <- as.call(c(as.list(body), call("<-", i, call("+", i, values[[3L]]))))
      loop <- call("{", call("<-", i, values[[1L]]), call("while", call(if (step > 0) "<=" else ">=", i, values[[2L]]), body))
    }
  }
  if (used) call("{", call("<-", result, 0), loop, result) else loop
}

im_is_number <- function(code) {
  is.numeric(code) || im_head(code) %in% c("-", "(") && length(code) == 2L && im_is_number(code[[2L]])
}

# `x <- value`, `x{1} <- value` or `x, y <- value`
im_assign <- function(target, value, e) {
  switch(im_head(target),
    "{variable}" = im_error(paste0("it changes [", target[[2L]], "]")),
    "{index}" = ,
    "{member}" = return(call("<-", im_code(target, e), value)),
    "{vector}" = {
      values <- im_local(as.name("values"), e)
      each <- lapply(seq_along(target)[-1L], function(i) im_assign(target[[i]], call("[[", values, i - 1), e))
      return(as.call(c(as.name("{"), call("<-", values, value), each)))
    }
  )
  if (!is.name(target)) im_error("it assigns to something that is not a variable")
  call("<-", im_local(target, e), value)
}

# The name in R of a local variable that gets a value here. It is not the name of a
# variable in the model, which would then get that value. Macros do not know those.
im_local <- function(name, e) {
  name <- as.character(name)
  key <- tolower(name)
  if (!key %in% names(e$local)) {
    if (!is.null(e$m$macros[[key]])) im_error(paste0("it changes the macro ", name))
    taken <- if (e$is_macro) c(.im_r_functions, im_macro_names(e$m)) else e$m$taken
    e$local[[key]] <- clean_name(name, protected = c(taken, e$local))
  } else if (key %in% e$outer) {
    im_error(paste0("a function changes ", name, ", which is not one of its own variables"))
  }
  as.name(e$local[[key]])
}

im_local_function <- function(parameters, body, e) {
  inner <- list2env(as.list(e), parent = emptyenv())
  inner$outer <- names(e$local)
  inner$returns <- FALSE
  for (name in names(parameters)) {
    inner$outer <- setdiff(inner$outer, tolower(name))
    inner$local <- inner$local[names(inner$local) != tolower(name)]
    im_local(name, inner)
  }
  if (length(parameters) > 0L) {
    has_default <- vapply(parameters, function(x) !identical(x, quote(expr = )), NA)
    parameters[has_default] <- lapply(parameters[has_default], im_code, e)
    names(parameters) <- inner$local[tolower(names(parameters))]
  }
  call("function", as.pairlist(parameters), im_body(body, inner))
}


# ---- Values ------------------------------------------------------------------

# A word that is not in brackets: a local variable, a macro, a constant or a function
# without its parentheses, such as Time
im_word <- function(word, e) {
  if (word == "*") im_error("it takes a column of a matrix")
  key <- tolower(word)
  if (key %in% names(e$local)) {
    return(as.name(e$local[[key]]))
  }
  macro <- e$m$macros[[key]]
  if (!is.null(macro)) {
    return(if (macro$is_function) as.call(list(as.name(macro$name))) else as.name(macro$name))
  }
  switch(key,
    e = quote(exp(1)),
    pi = quote(pi),
    phi = quote((1 + sqrt(5)) / 2),
    if (!is.null(im_rule(word))) {
      im_call(word, list(), e)
    } else {
      im_problem(e, "name", word)
      as.name(clean_name(word))
    }
  )
}

# [Name]: one of the elements that are linked to this one, or else any element with that
# name. In old models, the stocks of a flow can also be called Alpha and Omega.
im_variable <- function(name, e) {
  m <- e$m
  found <- which(m$keys == im_key(name))
  found <- c(found[found %in% e$linked], switch(im_key(name), alpha = e$from, omega = e$to), found)
  found <- found[!is.na(found)]
  if (length(found) > 0L && !e$is_macro) {
    return(im_element_code(found[1L], m))
  }
  if (e$is_macro) im_error(paste0("the macros cannot use [", name, "]"))
  im_problem(e, "name", paste0("[", name, "]"))
  as.name(clean_name(name))
}

# How an equation refers to an element. A converter is a function of its source.
im_element_code <- function(i, m, seen = integer(0)) {
  name <- as.name(m$names[i])
  if (m$elements$type[i] != "converter") {
    return(name)
  }
  source <- m$elements$source[i]
  if (source %in% seen) im_error(paste0(m$names[i], " depends on itself"))
  as.call(list(name, if (is.na(source)) quote(t) else im_element_code(source, m, c(seen, i))))
}

im_index <- function(x, indexes) {
  for (index in indexes) {
    several <- im_head(index) %in% c("c", ":", "seq", .im_r_operators[1:6])
    x <- call(if (several) "[" else "[[", x, index)
  }
  x
}


# ---- Operators ---------------------------------------------------------------

.im_r_operators <- c("==", "!=", "<", "<=", ">", ">=", "&", "|", "!", "+", "-", "*", "/", "^", ":")
.im_logical <- c(.im_r_operators[1:9], "xor", "%in%", "rbool", "grepl")

im_operator <- function(operator, args) {
  if (operator == "!") {
    condition <- im_condition(args[[1L]])
    return(call("!", if (im_head(condition) %in% .im_r_operators) call("(", condition) else condition))
  }
  if (operator %in% c("&", "|")) {
    args <- lapply(args, im_condition)
  } else {
    # `(a == b) == c`: R cannot read this without the parentheses
    args <- lapply(args, function(x) if (im_head(x) %in% .im_r_operators[1:9]) call("(", x) else x)
  }
  if (operator == "+" && any(vapply(args, im_is_text, NA))) {
    return(as.call(c(as.name("paste0"), args)))
  }
  if (operator == "^" && identical(args[[1L]], quote(exp(1)))) {
    return(call("exp", im_unwrap(args[[2L]])))
  }
  if (operator == "-" && length(args) == 2L && identical(args[[2L]], 0)) {
    return(args[[1L]])
  }
  as.call(c(as.name(operator), args))
}

# Something that is TRUE or FALSE. Insight Maker also takes numbers, as R does, but
# Julia does not.
im_condition <- function(code) {
  code <- im_unwrap(code)
  if (is.logical(code) || im_head(code) %in% .im_logical) code else call("!=", code, 0)
}

im_is_text <- function(code) {
  is.character(code) || im_head(code) %in% c("paste0", "toupper", "tolower", "trimws")
}


# ---- Functions ---------------------------------------------------------------

im_rule <- function(name, method = FALSE) {
  key <- tolower(name)
  (if (method) .im_rules[[paste0(".", key)]]) %||% .im_rules[[key]]
}

#' Translate a call to a function
#'
#' @param name Function name as written in the equation.
#' @param args Its arguments, as returned by `im_parse()`.
#' @param e Context from `im_equation_context()`.
#' @param method Whether it was called as `x.Name()`; `x` is then the first of `args`.
#' @returns R call.
#' @noRd
im_call <- function(name, args, e, method = FALSE) {
  key <- tolower(name)
  own <- if (method) NULL else if (key %in% names(e$local)) e$local[[key]] else e$m$macros[[key]]$name
  if (!is.null(own)) {
    return(as.call(c(as.name(own), lapply(args, im_code, e))))
  }

  rule <- im_rule(name, method)
  if (is.null(rule)) {
    im_problem(e, "function", name)
    return(as.call(c(as.name(name), lapply(args, im_code, e))))
  }

  signature <- as.list(rule[[2L]])[-1L]
  parameters <- names(signature) %||% rep("", length(signature))
  required <- !nzchar(parameters)
  parameters[required] <- vapply(signature[required], as.character, "")
  if (identical(parameters, "...")) {
    if (length(args) == 0L) im_error(paste0(name, "() needs an argument"))
    return(im_fill(rule[[3L]], list(... = lapply(args, im_code, e)), e))
  }
  if (length(args) > length(parameters)) im_error(paste0(name, "() has too many arguments"))
  missing <- parameters[required & seq_along(parameters) > length(args)]
  if (length(missing) > 0L) im_error(paste0(name, "() needs `", missing[1L], "`"))

  values <- signature
  names(values) <- parameters
  for (i in seq_along(args)) {
    values[[i]] <- if (parameters[i] == "each") im_each(args[[i]], e) else im_unwrap(im_code(args[[i]], e))
  }
  for_text <- .im_rules[[paste0(key, "_text")]]
  if (!is.null(for_text) && im_is_text(values[[1L]])) rule <- for_text
  im_fill(rule[[3L]], values, e)
}

# Fill in the values of the parameters in the R code of a rule. A parameter that was
# left out is an empty symbol, and its argument is left out too.
im_fill <- function(x, values, e) {
  if (is.name(x) && as.character(x) %in% names(values)) {
    return(values[[as.character(x)]])
  }
  if (!is.call(x)) {
    return(x)
  }
  args <- list()
  for (i in seq_along(x)[-1L]) {
    if (identical(x[[i]], quote(...))) {
      args <- c(args, values[["..."]])
    } else if (!(is.name(x[[i]]) && identical(values[[as.character(x[[i]])]], quote(expr = )))) {
      args <- c(args, stats::setNames(list(im_fill(x[[i]], values, e)), names(x)[i]))
    }
  }
  head <- im_head(x)
  if (head %in% names(.im_handlers)) {
    return(.im_handlers[[head]](args, e))
  }
  if (head %in% names(.im_own_functions)) {
    return(as.call(c(as.name(im_own_function(head, e)), args)))
  }
  if (head == "c" && length(args) == 1L) {
    return(args[[1L]])
  }
  if (head %in% .im_r_operators) im_operator(head, args) else as.call(c(x[[1L]], args))
}

# What Map, Filter and Repeat do with each value: a function, the name of one, or an
# expression with `x`
im_each <- function(x, e) {
  if (im_head(x) == "function") {
    return(im_code(x, e))
  }
  key <- if (is.name(x)) tolower(as.character(x)) else ""
  if (key %in% setdiff(c(names(e$local), names(e$m$macros), names(.im_rules)), "x")) x <- call(as.character(x), as.name("x"))
  im_local_function(alist(x = ), x, e)
}

# The name of a function in .im_own_functions, which is added to the model
im_own_function <- function(name, e) {
  m <- e$m
  if (is.null(m$own[[name]])) {
    f <- .im_own_functions[[name]]
    m$own[[name]] <- im_new_name(m, name)
    im_add_row(m, m$own[[name]], "func", code = call("function", formals(f), body(f)))
  }
  m$own[[name]]
}

# The parts of the rules that are in braces
.im_handlers <- list(
  "{ifelse}" = function(args, e) {
    call("ifelse", im_condition(args[[1L]]), args[[2L]], args[[3L]])
  },

  # A time in other units. The value of an element is in its own units.
  "{in}" = function(args, e) {
    if (!is.character(args[[2L]])) im_error("units must be text")
    to <- im_unit_factor(im_units(im_tokens(args[[2L]])), e)
    element <- if (is.name(args[[1L]])) match(as.character(args[[1L]]), e$m$names) else NA
    from <- if (is.na(element)) 1 else im_time_factor(e$m$elements$units[element], e$m) %||% to
    im_scale(args[[1L]], from / to)
  },

  # A function of time is a variable of its own, which the equation uses at time `t`
  "{over time}" = function(args, e) {
    code <- args[[1L]]
    kind <- im_head(code)
    if (e$is_macro || length(intersect(all.vars(code), e$local)) > 0L) {
      im_error(paste0(kind, "() can only use numbers and other variables"))
    }
    if (kind == "pulse") {
      # Insight Maker counts the end of a pulse as part of it. pulse() stops just before.
      code$width <- if (identical(code$width, 0)) quote(dt / 100) else call("+", code$width, quote(dt / 100))
      if (im_is_number(code$repeat_interval) && eval(code$repeat_interval) <= 0) code$repeat_interval <- NULL
    }
    call(im_add_helper(e, kind, "aux", code = code), quote(t))
  },
  "{smooth}" = function(args, e) im_add_delay("smooth", args, e),
  "{delay}" = function(args, e) im_add_delay("delay", args, e),
  "{lookup}" = function(args, e) {
    is_known <- function(x) im_is_number(x) || im_head(x) == "c" && all(vapply(as.list(x)[-1L], im_is_number, NA))
    if (e$is_macro || !is_known(args[[2L]]) || !is_known(args[[3L]])) {
      return(as.call(c(as.name(im_own_function("interpolate", e)), args)))
    }
    source <- if (is.name(args[[1L]]) && !as.character(args[[1L]]) %in% e$local) as.character(args[[1L]])
    name <- im_add_helper(e, "lookup", "lookup",
      xpts = eval(args[[2L]], baseenv()), ypts = eval(args[[3L]], baseenv()),
      interpolation = "linear", source = source
    )
    call(name, args[[1L]])
  }
)

#' Add the stocks and flows of a delay
#'
#' Insight Maker computes these functions in the same way. The input goes through one or
#' more stocks (the order), each of which takes a part of the period. The value of a
#' delay is the outflow of the last stock, and that of a smooth is the last stock itself.
#'
#' @param kind `"delay"` or `"smooth"`.
#' @param args The input, the period, the order and, if it is given, the initial value.
#' @param e Context from `im_equation_context()`.
#' @returns R call or name, for the value of the delay.
#' @noRd
im_add_delay <- function(kind, args, e) {
  input <- args[[1L]]
  start <- if (length(args) > 3L) args[[4L]] else input
  # There is no past yet when the initial value of a stock is computed
  if (e$is_initial) {
    return(start)
  }
  if (e$is_macro || length(intersect(unlist(lapply(args, all.vars)), e$local)) > 0L) {
    im_error(paste0(kind, "() can only use numbers and other variables"))
  }
  order <- if (length(all.vars(args[[3L]])) == 0L) eval(args[[3L]], baseenv())
  if (!is.numeric(order) || order < 1 || order != round(order)) {
    im_error(paste0("the order of ", kind, "() must be a whole number"))
  }
  period <- args[[2L]]
  known <- if (is.name(period)) e$m$elements$eqn[match(as.character(period), e$m$names)] else if (im_is_number(period)) eval(period)
  if (isTRUE(suppressWarnings(as.numeric(known)) <= 0)) {
    im_error(paste0("the period of ", kind, "() must be greater than 0"))
  }
  im_problem(e, "delay", e$name)

  add <- function(...) as.name(im_add_helper(e, ..., doc = paste("Added by the import for the delay in", e$name)))
  if (order > 1) period <- im_operator("/", list(period, order))
  if (kind == "delay") start <- im_operator("*", list(start, period))
  stocks <- lapply(seq_len(order), function(i) add(paste0(kind, "_stock"), "stock", code = start))

  value <- input
  for (i in seq_len(order)) {
    if (kind == "delay") {
      add(kind, "flow", code = value, to = as.character(stocks[[i]]), from = if (i > 1) as.character(stocks[[i - 1]]))
      value <- im_operator("/", list(stocks[[i]], period))
    } else {
      change <- call("(", call("-", value, stocks[[i]]))
      add(kind, "flow", code = im_operator("/", list(change, period)), to = as.character(stocks[[i]]))
      value <- stocks[[i]]
    }
  }
  if (kind == "delay") value <- add(kind, "flow", code = value, from = as.character(stocks[[order]]))
  value
}

# Add a variable for one part of an equation, and return its name
im_add_helper <- function(e, suffix, type, ...) {
  name <- paste0(e$name, "_", suffix)
  number <- sum(sub("[0-9]+$", "", names(e$m$rows)) == name)
  name <- im_new_name(e$m, if (number > 0L) paste0(name, number + 1L) else name)
  im_add_row(e$m, name, type, ...)
  name
}


# ---- Units -------------------------------------------------------------------
# sdbuildR has no units. A time in other units than those of the simulation is converted,
# so that {6 Months} is 0.5 in a model in years, and other units are left out.

# `Years` is `year`, but the unit `s` is not a plural
im_unit_name <- function(name) {
  name <- tolower(name)
  singular <- sub("s$", "", name)
  ifelse(singular %in% names(c(.im_time_units, .im_angles)), singular, name)
}

# What one of each unit is in the units of the simulation
im_unit_factors <- function(time_units, custom) {
  factors <- c(.im_time_units / .im_time_units[[im_unit_name(time_units)]], .im_angles)
  # The model's own units, such as `a` for 1 years; one can be defined by another
  for (pass in seq_along(custom$name)) {
    known <- im_unit_name(custom$target) %in% names(factors)
    factors[im_unit_name(custom$name[known])] <- custom$scale[known] * factors[im_unit_name(custom$target[known])]
  }
  factors
}

im_unit_factor <- function(units, e) {
  names <- im_unit_name(names(units))
  known <- names %in% names(e$m$units)
  for (unit in setdiff(names(units)[!known], c("Unitless", "unitless"))) im_problem(e, "units", unit)
  prod(e$m$units[names[known]]^units[known])
}

im_scale <- function(x, factor) {
  if (isTRUE(all.equal(factor, 1))) {
    return(x)
  }
  # 0.5 for 6 months in years, but 1/8760 for an hour
  value <- if (is.numeric(x)) signif(x * factor, 10L)
  if (is.numeric(x) && isTRUE(all.equal(value, x * factor, tolerance = 1e-15))) {
    value
  } else if (isTRUE(all.equal(1 / factor, round(1 / factor)))) {
    call("/", x, round(1 / factor))
  } else {
    call("*", x, signif(factor, 15L))
  }
}

im_element_units <- function(units) {
  tryCatch(im_units(im_tokens(units)), error = function(error) numeric(0))
}

# What one time unit of an element is in the units of the simulation, or NULL if its
# units have no time in them
im_time_factor <- function(units, m) {
  units <- im_element_units(units)
  names <- im_unit_name(names(units))
  is_time <- names %in% setdiff(names(m$units), names(.im_angles))
  if (any(is_time)) prod(m$units[names[is_time]]^units[is_time])
}

# The units of an element are not used. Insight Maker converts its values if these are in
# another time unit than the simulation, or in a multiple that the model defines, such as
# gigatons for 1e9 tons.
im_check_units <- function(units, e) {
  if (tolower(units) == "unitless") {
    return()
  }
  factor <- im_time_factor(units, e$m) %||% 1
  multiple <- im_unit_name(names(im_element_units(units))) %in% e$m$multiples
  if (any(multiple) || !isTRUE(all.equal(factor, 1))) im_problem(e, "converted units", units)
}


# ---- Macros ------------------------------------------------------------------

# Each macro becomes a custom function, or a value in a custom function without
# arguments. They are evaluated once, before the simulation.
im_add_macros <- function(m, text) {
  e <- im_equation_context(m, "the macros")
  parsed <- tryCatch(im_parse(text), error = function(error) {
    im_problem(e, "macros", "", conditionMessage(error))
    list(statements = list())
  })
  is_macro <- vapply(parsed$statements, function(x) im_head(x) == "<-" && is.name(x[[2L]]), NA)
  macros <- parsed$statements[is_macro]
  names(macros) <- vapply(macros, function(x) as.character(x[[2L]]), "")
  macros <- macros[!duplicated(tolower(names(macros)), fromLast = TRUE)]

  for (i in seq_along(macros)) {
    m$macros[[tolower(names(macros)[i])]] <- list(
      name = im_new_name(m, names(macros)[i]),
      is_function = im_head(macros[[i]][[3L]]) == "function"
    )
  }
  for (i in seq_along(macros)) {
    name <- m$macros[[i]]$name
    e <- im_equation_context(m, name, is_macro = TRUE)
    code <- tryCatch(im_code(macros[[i]][[3L]], e), error = function(error) {
      im_problem(e, "equation", name, conditionMessage(error))
      call("stop", paste0("The macro ", name, " could not be imported from Insight Maker"))
    })
    if (!m$macros[[i]]$is_function) code <- do.call(substitute, list(code, list(t = quote(times[1]))))
    im_add_row(m, name, "func", code = code, doc = if (i == 1L) im_lines(parsed$comments))
  }

  for (statement in parsed$statements[!is_macro]) {
    if (tolower(im_head(statement)) == "setrandseed" && is.numeric(statement[[2L]])) {
      m$seed <- statement[[2L]]
    } else {
      im_problem(e, "macros", "", paste0("`", im_deparse(statement), "` is not a definition"))
    }
  }
}

im_macro_names <- function(m) {
  vapply(m$macros, `[[`, "", "name")
}

# Custom functions do not know the time. One that uses it, or that uses another one that
# does, gets it as its first arguments.
im_pass_time <- function(code, is_function) {
  time <- c("t", "dt", "times")
  functions <- names(code)[is_function]
  uses <- lapply(code[functions], function(x) c(intersect(time, all.vars(x)), intersect(functions, all.names(x))))
  for (pass in functions) {
    uses <- lapply(uses, function(x) union(x, unlist(uses[intersect(functions, x)])))
  }
  needs <- Filter(length, lapply(uses, function(x) intersect(time, x)))

  pass_on <- function(x) {
    if (is.name(x) && as.character(x) %in% names(needs)) {
      return(as.call(lapply(c(as.character(x), needs[[as.character(x)]]), as.name)))
    }
    if (!is.call(x)) {
      return(x)
    }
    if (im_head(x) == "function") {
      x[[3L]] <- pass_on(x[[3L]])
      return(x)
    }
    head <- if (is.name(x[[1L]])) x[[1L]] else pass_on(x[[1L]])
    as.call(c(head, lapply(needs[[im_head(x)]], as.name), lapply(as.list(x)[-1L], pass_on)))
  }
  code <- lapply(code, pass_on)
  for (name in names(needs)) {
    f <- code[[name]]
    if (im_head(f) != "function") f <- call("function", NULL, f)
    extra <- stats::setNames(rep(alist(x = ), length(needs[[name]])), needs[[name]])
    code[[name]] <- call("function", as.pairlist(c(extra, as.list(f[[2L]]))), f[[3L]])
  }
  code
}


# ---- Constants ---------------------------------------------------------------

# Which variables stay the same during the simulation: those that do not use a stock, a
# flow, the time, a random number or an unknown function, also not through other variables
im_constants <- function(code, type, unknown) {
  varies <- c("t", .im_random, unknown, names(code)[type %in% c("stock", "flow")])
  uses <- lapply(code, all.names)
  repeat {
    more <- names(code)[vapply(uses, function(x) any(x %in% varies), NA)]
    if (all(more %in% varies)) break
    varies <- c(varies, more)
  }
  type == "aux" & !names(code) %in% varies
}
