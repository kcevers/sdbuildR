#' Import a deSolve model
#'
#' Convert a model written for [deSolve](https://cran.r-project.org/package=deSolve)
#' into a stock-and-flow model of class [`stockflow`][stockflow].
#'
#' The states of the model become stocks, the parameters become constants, and the
#' other variables that the model function calculates become flows or auxiliaries. The
#' model function has three arguments, for the time, the states and the parameters,
#' and returns a list with the rate of change of each state, in the order of `init`:
#'
#' ```r
#' model <- function(t, state, parameters) {
#'   with(as.list(c(state, parameters)), {
#'     births <- birth_rate * N
#'     dN <- births
#'     list(c(dN))
#'   })
#' }
#' ```
#'
#' States and parameters can also be used as `state[["N"]]`, `state["N"]` or `state$N`.
#'
#' A variable that is only added to one stock, or subtracted from one stock, or both,
#' becomes a flow: with `dS <- -infection` and `dI <- infection - recovery`, `infection`
#' is a flow from `S` to `I`. Any other rate of change becomes one flow, called
#' `net_` and the name of the stock.
#'
#' Functions you defined that the model uses are imported too. Those made with
#' [stats::approxfun()] become lookups.
#'
#' Each variable can only be given a value once, outside of `if` and `for`. Write
#' `a <- if (N > 5) 1 else 2` instead of `if (N > 5) a <- 1 else a <- 2`.
#'
#' @section Scripts from `export_model()`:
#' To import a script that was made with [`export_model(format = "deSolve")`][export_model()],
#' run it, and use the objects it creates:
#' `import_desolve(ode_func, constants, init, times, method = "euler")`. The `method` is
#' at the end of the script.
#'
#' @param model A deSolve-style ODE function. Its first three arguments are the time, the states, and the parameters, whatever their names.
#' @param params Named numeric vector or list of model parameters (constants).
#' @param init Named numeric vector of initial state values (stocks).
#' @param times Numeric vector of time points. Must be evenly spaced
#'   (e.g., from `seq(start, stop, by = dt)`).
#' @param method Integration method. Defaults to `"lsoda"`. See [sim_methods()].
#' @param name Optional model name. Character scalar.
#'
#' @returns A stock-and-flow model of class [`stockflow`][stockflow].
#' @export
#' @concept importExport
#' @seealso [import_insightmaker()], [export_model()], [update()]
#'
#' @examples
#' logistic_model <- function(t, state, parameters) {
#'   with(as.list(c(state, parameters)), {
#'     dN <- r * N * (1 - N / K)
#'     list(c(dN))
#'   })
#' }
#' sfm <- import_desolve(
#'   model  = logistic_model,
#'   params = c(r = 0.3, K = 100),
#'   init   = c(N = 10),
#'   times  = seq(0, 50, by = 0.1),
#'   method = "lsoda",
#'   name   = "Logistic growth"
#' )
#' \dontshow{
#' sfm <- sim_settings(sfm, save_by = 5)
#' }
#' sim <- simulate(sfm)
#' plot(sim)
import_desolve <- function(model, params, init, times,
                           method = "lsoda", name = NULL) {
  if (!is.function(model)) {
    cli::cli_abort(c(
      "{.arg model} must be a function.",
      "i" = "Provide a deSolve-style function with arguments {.code (t, state, parameters)}."
    ))
  }
  if (length(formals(model)) < 3L) {
    cli::cli_abort(c(
      "{.arg model} must have three arguments: the time, the states and the parameters.",
      "x" = "Found: {.code {names(formals(model))}}."
    ))
  }

  # The parameters of a script from export_model() are a list, which may have functions
  params <- as.list(params)
  is_value <- vapply(params, is.numeric, NA)
  if (!.has_names(params) || !all(is_value | vapply(params, is.function, NA))) {
    cli::cli_abort("{.arg params} must be a named numeric vector.")
  }
  if (!is.numeric(init) || length(init) == 0L || !.has_names(init)) {
    cli::cli_abort("{.arg init} must be a named numeric vector.")
  }

  if (!is.numeric(times) || length(times) < 2L) {
    cli::cli_abort("{.arg times} must be a numeric vector with at least two elements.")
  }
  # The average, as the difference of two times has a rounding error
  dt <- (times[[length(times)]] - times[[1L]]) / (length(times) - 1L)
  tol <- sqrt(.Machine$double.eps) * max(abs(times))
  if (any(abs(diff(times) - dt) > tol)) {
    cli::cli_abort(c(
      "{.arg times} must be evenly spaced.",
      "i" = "Use {.code seq(start, stop, by = dt)} to generate a uniform time sequence."
    ))
  }

  variables <- .desolve_variables(model, params, init, is_value)

  sfm <- stockflow()
  if (!is.null(name)) {
    sfm <- meta(sfm, name = name)
  }
  sfm <- do.call(sim_settings, list(
    object = sfm, start = times[[1L]], stop = times[[length(times)]], dt = dt, method = method
  ))
  update(sfm, df = variables)
}


.has_names <- function(x) {
  length(x) == 0L || (!is.null(names(x)) && all(nzchar(names(x))) && !anyDuplicated(names(x)))
}


#' The variables of a deSolve model
#'
#' @inheritParams import_desolve
#' @param is_value Which of `params` are numbers, instead of functions.
#' @returns Data frame for `update(df = )`.
#' @noRd
.desolve_variables <- function(model, params, init, is_value, call = rlang::caller_env()) {
  parsed <- .parse_desolve_body(model, names(init), names(params), call = call)
  flows <- .desolve_flows(parsed[["rates"]], names(parsed[["calculated"]]), taken = names(params))
  is_flow <- names(parsed[["calculated"]]) %in% flows[["name"]]

  functions <- c(
    params[!is_value],
    .desolve_functions(parsed, environment(model), known = names(params), call = call)
  )
  is_lookup <- vapply(functions, .is_approxfun, NA)
  lookups <- lapply(functions[is_lookup], environment)

  row <- function(type, name, eqn = NA, from = NA, to = NA, xpts = list(NA), ypts = list(NA),
                  interpolation = NA, extrapolation = NA) {
    columns <- list(
      type = type, name = name, eqn = eqn, from = from, to = to, xpts = xpts, ypts = ypts,
      interpolation = interpolation, extrapolation = extrapolation
    )
    list2DF(lapply(columns, rep_len, length(name)))
  }
  values <- function(x) vapply(x, .number_to_eqn, "", USE.NAMES = FALSE)
  code <- function(x) vapply(x, .code_to_eqn, "", USE.NAMES = FALSE)
  variables <- rbind(
    row("constant", names(params)[is_value], values(params[is_value])),
    row("stock", names(init), values(init)),
    row("aux", names(parsed[["calculated"]])[!is_flow], code(parsed[["calculated"]][!is_flow])),
    row("flow", flows[["name"]], code(c(parsed[["calculated"]], flows[["net"]])[flows[["name"]]]),
      from = flows[["from"]], to = flows[["to"]]
    ),
    row("func", names(functions)[!is_lookup], code(functions[!is_lookup])),
    row("lookup", names(lookups),
      xpts = unname(lapply(lookups, `[[`, "x")), ypts = unname(lapply(lookups, `[[`, "y")),
      interpolation = ifelse(vapply(lookups, `[[`, 1, "method") == 2, "constant", "linear"),
      extrapolation = ifelse(is.na(vapply(lookups, `[[`, 1, "yleft")), "NA", "nearest")
    )
  )

  # Names such as `r.max` are changed here, to change them in the equations too
  old <- variables[["name"]]
  new <- stats::setNames(clean_name(old), old)
  if (!identical(unname(new), old)) {
    report_name_change(old, new)
    for (i in c("name", "from", "to")) variables[[i]] <- unname(new[variables[[i]]])
    variables[["eqn"]] <- vapply(variables[["eqn"]], .rename_in_eqn, "", names = new[new != old], USE.NAMES = FALSE)
  }
  variables
}

.rename_in_eqn <- function(eqn, names) {
  if (is.na(eqn)) {
    return(eqn)
  }
  code <- parse(text = eqn, keep.source = FALSE)[[1L]]
  # The arguments of a function are other variables
  if (rlang::is_call(code, "function")) names <- names[setdiff(names(names), names(code[[2L]]))]
  .code_to_eqn(do.call(substitute, list(code, lapply(names, as.name))))
}


#' Which calculated variables are flows between the stocks
#'
#' @param rates Named list with the rate of change of each stock, as code.
#' @param calculated Names of the variables that the model function calculates.
#' @param taken Other names that a new flow cannot have.
#' @returns List with the `name` of each flow, the stocks it is `from` and `to`, and
#'   `net`, a named list with the code of the flows that are the whole rate of change
#'   of a stock.
#' @noRd
.desolve_flows <- function(rates, calculated, taken) {
  terms <- lapply(rates, .signed_names)
  # A flow comes from one stock at most, and goes to one stock at most
  is_sum <- vapply(terms, function(x) !is.null(x) && all(names(x) %in% calculated) && !anyDuplicated(names(x)), NA)
  term <- data.frame(
    stock = rep(names(rates)[is_sum], lengths(terms[is_sum])),
    name = as.character(unlist(lapply(terms[is_sum], names))),
    sign = as.numeric(unlist(terms[is_sum]))
  )
  again <- duplicated(term[c("name", "sign")]) | duplicated(term[c("name", "sign")], fromLast = TRUE)
  term <- term[!term[["stock"]] %in% term[["stock"]][again], ]

  name <- unique(term[["name"]])
  end <- function(sign) {
    ends <- term[term[["sign"]] == sign, ]
    ends[["stock"]][match(name, ends[["name"]])]
  }
  # A rate of 0 has no terms, and needs no flow
  is_net <- !names(rates) %in% term[["stock"]] & !(is_sum & lengths(terms) == 0L)
  net <- rates[is_net]
  taken <- c(taken, names(rates), calculated)
  names(net) <- make.unique(c(taken, paste0("net_", names(net), recycle0 = TRUE)), sep = "_")[length(taken) + seq_along(net)]
  list(
    name = c(name, names(net)), from = c(end(-1), rep(NA, length(net))),
    to = c(end(1), names(rates)[is_net]), net = net
  )
}

# The signs of the variables in `a - b + c`, named by the variables. NULL for other code.
.signed_names <- function(code, sign = 1) {
  if (is.name(code)) {
    return(stats::setNames(sign, as.character(code)))
  }
  if (identical(code, 0)) {
    return(stats::setNames(numeric(0), character(0)))
  }
  if (rlang::is_call(code, "(")) {
    return(.signed_names(code[[2L]], sign))
  }
  if (!rlang::is_call(code, c("+", "-"))) {
    return(NULL)
  }
  last <- .signed_names(code[[length(code)]], if (rlang::is_call(code, "-")) -sign else sign)
  first <- if (length(code) == 3L) .signed_names(code[[2L]], sign) else numeric(0)
  if (!is.null(first) && !is.null(last)) c(first, last)
}


#' Read the model function
#'
#' @param model Model function.
#' @param stocks,params Names of the states and parameters.
#' @returns List with `rates`, the code of the rate of change of each stock, and
#'   `calculated`, that of the other variables. Both are named.
#' @noRd
.parse_desolve_body <- function(model, stocks, params, call = rlang::caller_env()) {
  arg <- names(formals(model))[1:3]
  statements <- .desolve_statements(.desolve_by_name(body(model), arg, stocks, params))
  if (length(statements) == 0L) cli::cli_abort("{.arg model} is empty.", call = call)

  calculated <- list()
  # The variables that get a value in another way than once, as `name <- ...`
  changed <- list()
  for (statement in statements[-length(statements)]) {
    is_assignment <- rlang::is_call(statement, c("<-", "="))
    if (is_assignment && identical(statement[[2L]], statement[[3L]])) next # `N <- state[["N"]]`
    if ("return" %in% all.names(statement)) .abort_desolve_statement(statement, call)
    name <- .assigned_names(statement)
    is_simple <- is_assignment && (is.name(statement[[2L]]) || is.character(statement[[2L]]))
    if (is_simple && !name[1L] %in% c(stocks, params, names(calculated))) {
      calculated[[name[1L]]] <- statement[[3L]]
    } else {
      changed[name] <- list(statement)
    }
  }

  # A name can stand for the list, or for the vector in it, as in `list(dSdt)`
  result <- character(0)
  look_up <- function(code, type) {
    value <- if (is.name(code)) calculated[[as.character(code)]]
    if (!rlang::is_call(value, type)) {
      return(code)
    }
    result <<- c(result, as.character(code))
    value
  }
  last <- statements[[length(statements)]]
  if (rlang::is_call(last, c("<-", "="))) last <- last[[3L]]
  returned <- look_up(last, "list")
  if (!rlang::is_call(returned, "list") || length(returned) < 2L) {
    cli::cli_abort(c(
      "The model function must end with a list of the rates of change.",
      ">" = "For example, {.code list(c({paste0('d', stocks, collapse = ', ')}))}."
    ), call = call)
  }
  rates <- look_up(returned[[2L]], "c")
  rates <- if (rlang::is_call(rates, "c")) unname(as.list(rates)[-1L]) else list(rates)
  if (length(rates) != length(stocks)) {
    cli::cli_abort(c(
      "The model function must return the rate of change of each state.",
      "x" = "It returns {length(rates)} rate{?s} of change, for the {length(stocks)} state{?s} {.val {stocks}}."
    ), call = call)
  }
  names(rates) <- stocks

  # Only a problem if the rates of change depend on these variables
  needed <- character(0)
  new <- unique(unlist(lapply(rates, all.names)))
  while (length(new) > 0L) {
    needed <- c(needed, new)
    new <- setdiff(unlist(lapply(calculated[intersect(new, names(calculated))], all.names)), needed)
  }
  problem <- intersect(names(changed), needed)
  if (length(problem) > 0L) .abort_desolve_statement(changed[[problem[1L]]], call)
  calculated <- calculated[setdiff(names(calculated), names(changed))]

  # Variables that only stand for a rate of change, such as `dN`, are not needed
  is_rate <- vapply(rates, function(x) is.name(x) && as.character(x) %in% names(calculated), NA)
  used <- function(name, code) any(vapply(code, function(x) name %in% all.names(x), NA))
  calculated <- calculated[setdiff(names(calculated), result)]
  for (stock in stocks[is_rate]) {
    name <- as.character(rates[[stock]])
    other <- c(calculated[setdiff(names(calculated), name)], rates[setdiff(stocks, stock)])
    # `list(c(growth))`: a variable that is itself a flow
    if (!used(name, other) && startsWith(name, "d")) {
      rates[[stock]] <- calculated[[name]]
      calculated[[name]] <- NULL
    }
  }

  left <- intersect(unlist(lapply(c(calculated, rates), all.names)), setdiff(arg[2:3], c(stocks, params, names(calculated))))
  if (length(left) > 0L) {
    cli::cli_abort(c(
      "The model function uses {.code {left}} as a whole.",
      ">" = "Use the states and parameters by their names, such as {.code {left[1L]}[[\"{stocks[1L]}\"]]}."
    ), call = call)
  }
  list(rates = rates, calculated = calculated)
}


.abort_desolve_statement <- function(statement, call) {
  code <- rlang::expr_deparse(statement)
  if (length(code) > 1L) code <- paste(code[1L], "...")
  cli::cli_abort(c(
    "Cannot import this part of the model function: {.code {code}}",
    "i" = "Each variable can only be given a value once, outside of {.code if} and {.code for}.",
    ">" = "For example, use {.code a <- if (b > 0) 1 else 2}, and another name for a new value."
  ), call = call)
}

# The variables that get a value in code, such as `a` in `if (b > 0) a[1] <- 2`
.assigned_names <- function(code) {
  if (!is.call(code) || rlang::is_call(code, "function")) {
    return(character(0))
  }
  inner <- unlist(lapply(as.list(code)[-1L], function(x) if (is.call(x)) .assigned_names(x)))
  if (!rlang::is_call(code, c("<-", "=", "<<-"))) {
    return(as.character(inner))
  }
  target <- code[[2L]]
  while (is.call(target)) target <- target[[2L]]
  c(as.character(target), inner)
}


# The statements of a function, without `{`, `with()` and `return()` around them
.desolve_statements <- function(code) {
  if (rlang::is_call(code, "{")) {
    return(unlist(lapply(as.list(code)[-1L], .desolve_statements), recursive = FALSE))
  }
  if (rlang::is_call(code, "with") && length(code) == 3L) {
    return(.desolve_statements(code[[3L]]))
  }
  if (rlang::is_call(code, "return") && length(code) == 2L) {
    return(.desolve_statements(code[[2L]]))
  }
  list(code)
}


#' Use states and parameters by their name
#'
#' Replaces `state[["N"]]`, `state["N"]`, `state$N` and `state[1]` by `N`, and the
#' argument for the time by `t`.
#'
#' @param code Code of the model function.
#' @param arg Names of the arguments for the time, the states and the parameters.
#' @inheritParams .parse_desolve_body
#' @returns Code.
#' @noRd
.desolve_by_name <- function(code, arg, stocks, params) {
  recurse <- function(x) .desolve_by_name(x, arg, stocks, params)
  if (is.name(code)) {
    return(if (identical(code, as.name(arg[1L]))) quote(t) else code)
  }
  if (!is.call(code)) {
    return(code)
  }
  if (rlang::is_call(code, c("[", "[[", "$")) && length(code) == 3L) {
    known <- if (identical(code[[2L]], as.name(arg[2L]))) stocks else if (identical(code[[2L]], as.name(arg[3L]))) params
    i <- code[[3L]]
    if (is.name(i) && rlang::is_call(code, "$")) i <- as.character(i)
    if (is.numeric(i) && i %in% seq_along(known)) i <- known[i]
    if (is.character(i) && i %in% known) {
      return(as.name(i))
    }
  }
  # These only drop the name of the value
  if (rlang::is_call(code, c("unname", "as.numeric", "as.vector")) && length(code) == 2L) {
    value <- recurse(code[[2L]])
    if (is.name(value) && as.character(value) %in% c(stocks, params)) {
      return(value)
    }
  }
  # Not the name of the function that is called, nor empty arguments, as in x[1, ]
  for (i in seq_along(code)) {
    if ((i == 1L && is.name(code[[1L]])) || identical(code[[i]], quote(expr = ))) next
    if (is.call(code[[i]]) || is.name(code[[i]])) code[[i]] <- recurse(code[[i]])
  }
  code
}


#' The user's own functions that a model uses
#'
#' @param parsed List from `.parse_desolve_body()`.
#' @param env Environment of the model function.
#' @param known Names of functions that do not need to be found.
#' @returns Named list of functions, without those of packages.
#' @noRd
.desolve_functions <- function(parsed, env, known, call = rlang::caller_env()) {
  functions <- list()
  known <- c(known, names(parsed[["calculated"]]))
  todo <- unlist(lapply(c(parsed[["rates"]], parsed[["calculated"]]), all.names))
  while (length(todo) > 0L) {
    name <- todo[[1L]]
    todo <- todo[-1L]
    fun <- if (!name %in% known) .user_function(name, env)
    known <- c(known, name)
    if (is.null(fun)) next
    if (name %in% protected_names) {
      # Scripts from export_model() have the definitions of functions of sdbuildR
      own <- if (name %in% runtime_helpers) get(name, asNamespace("sdbuildR"))
      if (identical(.code_to_eqn(fun), .code_to_eqn(own))) next
      cli::cli_abort(c(
        "Your function {.fn {name}} has the name of a function in R or sdbuildR.",
        ">" = "Give your function another name."
      ), call = call)
    }
    functions[[name]] <- fun
    if (!.is_approxfun(fun)) todo <- c(todo, all.names(body(fun)))
  }
  functions
}

# A function defined by the user, not in a package
.user_function <- function(name, env) {
  while (!identical(env, emptyenv()) && !identical(env, baseenv()) && !isNamespace(env)) {
    if (exists(name, envir = env, inherits = FALSE)) {
      value <- get(name, envir = env, inherits = FALSE)
      if (is.function(value)) {
        return(value)
      }
    }
    if (identical(env, globalenv())) break
    env <- parent.env(env)
  }
  NULL
}

# Whether a function was made by stats::approxfun(), in a way that a lookup can have
.is_approxfun <- function(fun) {
  env <- environment(fun)
  needs <- c("x", "y", "method", "yleft", "yright", "f")
  if (!inherits(fun, "function") || is.null(env) || !all(needs %in% ls(env)) || !".approxfun" %in% all.names(body(fun))) {
    return(FALSE)
  }
  ends <- c(env$yleft, env$yright)
  nearest <- isTRUE(all.equal(ends, c(env$y[1L], env$y[length(env$y)])))
  if (!(nearest || all(is.na(ends))) || (env$method == 2 && env$f != 0)) {
    cli::cli_abort(c(
      "Cannot import a function made with {.fn approxfun} with these settings.",
      ">" = "Use {.code rule = 1} or {.code rule = 2}, and leave out {.arg yleft}, {.arg yright} and {.arg f}."
    ), call = NULL)
  }
  TRUE
}

.code_to_eqn <- function(code) {
  if (is.function(code)) attr(code, "srcref") <- NULL
  paste(deparse(code, width.cutoff = 500L), collapse = "\n")
}

# With all digits, but no more than needed
.number_to_eqn <- function(x) {
  eqn <- format(x, digits = 15L, trim = TRUE)
  if (!identical(as.numeric(eqn), as.numeric(x))) eqn <- vapply(x, format, "", digits = 17L)
  if (length(eqn) == 1L) eqn else paste0("c(", paste(eqn, collapse = ", "), ")")
}
