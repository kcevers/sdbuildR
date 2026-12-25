# ==============================================================================
# R: all simulations of an ensemble at once
# ==============================================================================
# With a method that takes fixed steps, all simulations of an ensemble take the
# same steps. run_vectorized() therefore runs the model once, with one value per
# simulation in each stock, auxiliary and flow. R calculates with a vector of a
# thousand values nearly as fast as with one value, so this is much faster than
# one simulation at a time.
#
# The equations are those of simulate():
# * Its code computes the constants and initial values, for each simulation in
#   turn (setup_runs()).
# * Most equations of auxiliaries and flows work on vectors as they are, such as
#   `beta * S * I`. vectorize() rewrites those that do not: `max(S, 0)` would be
#   one maximum over all simulations, and becomes `pmax(S, 0)`.
# * An equation that vectorize() cannot rewrite is computed for each simulation
#   in turn (one_by_one()). That is slower, but always possible.


# Methods that take fixed steps, of size dt
.fixed_step_methods <- c("euler", "rk2", "rk4")

# Functions that work element by element in all their arguments, so that one
# value per simulation gives one value per simulation. An equation with a
# function that is missing here is slower. One with a function that does not
# belong here is wrong.
.elementwise <- c(
  "(", "+", "-", "*", "/", "^", "%%", "%/%",
  "<", ">", "<=", ">=", "==", "!=", "!", "&", "|", "xor",
  "abs", "sign", "sqrt", "exp", "expm1", "log", "log10", "log1p", "log2",
  "sin", "cos", "tan", "asin", "acos", "atan", "atan2", "sinpi", "cospi",
  "tanpi", "sinh", "cosh", "tanh", "asinh", "acosh", "atanh",
  "ceiling", "floor", "round", "signif", "trunc",
  "beta", "choose", "factorial", "gamma", "lbeta", "lfactorial", "lgamma",
  "pmax", "pmin", "is.finite", "is.infinite", "is.na", "is.nan",
  "as.integer", "as.logical", "as.numeric",
  # Functions of sdbuildR
  "expit", "hill", "logistic", "logit", "mod", "nonnegative", "rem", "ricker", "sigmoid"
)

# Functions of stats that draw `n` random numbers, one for each value of their
# other arguments
.random_draws <- c(
  "rbeta", "rbinom", "rcauchy", "rchisq", "rexp", "rf", "rgamma", "rgeom",
  "rlnorm", "rlogis", "rnbinom", "rnorm", "rpois", "rt", "runif", "rweibull"
)


# --- Rewriting equations ------------------------------------------------------

#' Rewrite an expression to compute all simulations at once
#'
#' @param e Expression: an equation, or a part of one.
#' @param values Names of the variables that have one value per simulation, or
#'   one value for all simulations.
#' @param functions The functions that the model defines (custom functions,
#'   lookups, and inputs such as `pulse()`): a logical vector, named by function,
#'   with whether they work on vectors.
#'
#' @returns The expression, rewritten to give one value per simulation, or one
#'   value for all. Stops with an error of class `not_vectorized` at a part that
#'   is not known to do so.
#' @noRd
vectorize <- function(e, values, functions) {
  not_vectorized <- function() {
    stop(errorCondition("not vectorized", class = "not_vectorized"))
  }
  # Sees the names that a block adds to `values` below
  rewrite <- function(e) vectorize(e, values, functions)

  if (is.symbol(e)) {
    return(if (as.character(e) %in% values) e else not_vectorized())
  }
  if (!is.call(e)) {
    return(e)
  }

  f <- called_function(e)
  args <- as.list(e)[-1L]
  # The model's own functions first, as they may have the name of another
  is_own <- f %in% names(functions)
  if (is_own && !functions[[f]]) {
    not_vectorized()
  }
  if (is_own || f %in% .elementwise) {
    return(as.call(c(e[[1L]], lapply(args, rewrite))))
  }

  if (f %in% .random_draws) {
    # rnorm(1, ...) draws once per simulation
    args <- as.list(match.call(getExportedValue("stats", f), e))[-1L]
    if (!is.numeric(args[["n"]]) || args[["n"]] != 1) not_vectorized()
    is_n <- names(args) == "n"
    args[!is_n] <- lapply(args[!is_n], rewrite)
    args[["n"]] <- quote(.n)
    return(as.call(c(e[[1L]], args)))
  }

  switch(f,
    # The same for all simulations
    is.character = call(f, rewrite(args[[1L]])),
    rbool = call("<", quote(stats::runif(.n)), rewrite(args[[1L]])),
    "&&" = call("&", rewrite(args[[1L]]), rewrite(args[[2L]])),
    "||" = call("|", rewrite(args[[1L]]), rewrite(args[[2L]])),
    max = ,
    min = {
      # The values in max(a, c(b, d)) are a, b and d
      args <- unlist(lapply(args, function(x) {
        if (called_function(x) == "c") as.list(x)[-1L] else x
      }))
      if (!is.null(names(args))) not_vectorized()
      as.call(c(as.name(paste0("p", f)), lapply(args, rewrite)))
    },
    ifelse = {
      args <- as.list(match.call(base::ifelse, e))
      call(
        ".if_each", rewrite(args[["test"]]), rewrite(args[["yes"]]),
        rewrite(args[["no"]])
      )
    },
    "if" = {
      test <- call(".no_missing", rewrite(args[[1L]]))
      yes <- rewrite(args[[2L]])
      no <- if (length(args) == 3L) rewrite(args[[3L]])
      if (is_assignment(yes)) {
        # if (test) x <- a, or if (test) x <- a else x <- b
        x <- yes[[2L]]
        if (is.null(no)) {
          no <- call("<-", x, x)
        } else if (!is_assignment(no) || !identical(no[[2L]], x)) {
          not_vectorized()
        }
        call("<-", x, call(".if_each", test, yes[[3L]], no[[3L]]))
      } else if (is.null(no) || any(c("<-", "=") %in% c(all.names(yes), all.names(no)))) {
        not_vectorized()
      } else {
        call(".if_each", test, yes, no)
      }
    },
    "<-" = ,
    "=" = {
      if (!is_assignment(e)) not_vectorized()
      call("<-", args[[1L]], rewrite(args[[2L]]))
    },
    "{" = {
      for (i in seq_along(args)) {
        args[i] <- list(rewrite(args[[i]]))
        if (is_assignment(args[[i]])) values <- c(values, as.character(args[[i]][[2L]]))
      }
      if (length(args) == 1L) args[[1L]] else as.call(c(e[[1L]], args))
    },
    not_vectorized()
  )
}


#' Rewrite a custom function to work on vectors
#'
#' @param f Function.
#' @inheritParams vectorize
#' @returns Function definition (a call), or `NULL` if it cannot be rewritten.
#' @noRd
vectorize_function <- function(f, values, functions) {
  args <- as.list(formals(f))
  has_default <- !vapply(args, rlang::is_missing, logical(1))
  body <- body(f)
  # `return(x)` as last statement is `x`. Elsewhere, it cannot be rewritten.
  if (called_function(body) == "{" && called_function(body[[length(body)]]) == "return") {
    body[[length(body)]] <- body[[length(body)]][[2L]]
  }
  values <- c(values, names(args))
  tryCatch(
    {
      args[has_default] <- lapply(args[has_default], vectorize, values, functions)
      function_call(args, vectorize(body, values, functions))
    },
    not_vectorized = function(e) NULL
  )
}


#' A statement that computes an equation for each simulation in turn
#'
#' For equations that vectorize() cannot rewrite. The equation becomes a function
#' of the variables in it, which is called with the values of one simulation at
#' a time.
#'
#' @param statement `variable <- equation`.
#' @param current Names of the variables with a current value: the stocks, and
#'   the auxiliaries and flows computed before.
#' @param static Names of the constants and of the functions the model defines,
#'   which `.runs` has for each simulation (see combine_runs()).
#' @returns The statement.
#' @noRd
one_by_one <- function(statement, current, static) {
  equation <- statement[[3L]]
  # The time is always an argument, so there is at least one
  current <- c(P[["time_name"]], current)
  used <- intersect(all.names(equation), c(current, static))
  used <- union(P[["time_name"]], used)
  values <- lapply(used, function(name) {
    if (name %in% current) as.name(name) else call("$", quote(.runs), as.name(name))
  })
  f <- function_call(no_defaults(used), equation)
  call("<-", statement[[2L]], as.call(c(quote(.one_by_one), f, values)))
}


#' The expression `function(<args>) <body>`
#'
#' @param args Named list with the default of each argument.
#' @param body Expression.
#' @returns Call, as R's parser makes it: the fourth element is for the source
#'   code. Without it, rlang cannot show the call in a backtrace.
#' @noRd
function_call <- function(args, body) {
  call("function", as.pairlist(args), body, NULL)
}


#' Arguments without a default, for function_call()
#' @noRd
no_defaults <- function(names) {
  stats::setNames(rep(list(quote(expr = )), length(names)), names)
}


#' Name of the function that an expression calls
#'
#' @param e Expression.
#' @returns For example `"rnorm"` for `rnorm(1)` and `stats::rnorm(1)`. `""` if the
#'   expression is not a call, or calls a function of another package.
#' @noRd
called_function <- function(e) {
  if (!is.call(e)) {
    return("")
  }
  namespace <- rlang::call_ns(e)
  if (!is.null(namespace) && !namespace %in% c("base", "stats", "sdbuildR")) {
    return("")
  }
  rlang::call_name(e) %||% ""
}


#' Whether an expression assigns a value to a variable
#' @noRd
is_assignment <- function(e) {
  called_function(e) %in% c("<-", "=") && is.symbol(e[[2L]])
}


# --- The model ----------------------------------------------------------------

#' Compute the constants and initial values of each simulation
#'
#' Evaluates the code that simulate() uses, in the same order, so that a seed
#' gives the same values.
#'
#' @inheritParams update.stockflow
#' @param n Number of simulations.
#' @param conditions Data frame with the values of the variables that the
#'   ensemble varies, one row per simulation, or `NULL`.
#'
#' @returns List with, for each simulation, the environment with its variables,
#'   or the error that stopped it.
#' @noRd
setup_runs <- function(object, n, conditions = NULL) {
  assemble <- object[["assemble"]]
  base <- new.env(parent = asNamespace("sdbuildR"))
  eval(parse(text = assemble[["times"]]), base)

  setup <- parse(
    text = c(assemble[["funcs"]], assemble[["static"]][["script"]]),
    keep.source = FALSE
  )
  # The values of the conditions take the place of the equations
  for (i in seq_along(setup)) {
    name <- if (is_assignment(setup[[i]])) as.character(setup[[i]][[2L]])
    if (any(name %in% names(conditions))) {
      setup[[i]][[3L]] <- call("[[", quote(.condition), name)
    }
  }

  lapply(seq_len(n), function(i) {
    env <- new.env(parent = base)
    env[[".condition"]] <- lapply(conditions, `[[`, i)
    tryCatch(
      {
        eval(setup, env)
        env
      },
      error = function(e) e
    )
  })
}


#' Combine the constants and functions of all simulations
#'
#' @param runs List of environments, from setup_runs().
#' @param env Environment to put the result in: for each constant one value per
#'   simulation (or one value, if it is the same in all), for each function that
#'   works on vectors one function for all simulations, and in `.runs` the
#'   values and functions of each simulation.
#'
#' @returns List with `values` and `functions`, as vectorize() needs them. A
#'   constant that is not a single value, such as `c(1, 2)`, is in neither.
#' @noRd
combine_runs <- function(runs, env) {
  names <- setdiff(ls(runs[[1L]]), c(P[["parameter_name"]], P[["initial_value_name"]]))
  per_run <- lapply(stats::setNames(names, names), function(name) lapply(runs, `[[`, name))

  is_value <- vapply(per_run, function(x) {
    all(vapply(x, function(v) is.atomic(v) && length(v) == 1L, logical(1)))
  }, logical(1))
  per_run[is_value] <- lapply(per_run[is_value], function(x) {
    x <- unlist(x, use.names = FALSE)
    if (length(unique(x)) == 1L) x[[1L]] else x
  })
  list2env(per_run[is_value], env)
  env[[".runs"]] <- per_run
  values <- names[is_value]

  functions <- vapply(per_run, function(x) is.function(x[[1L]]), logical(1))
  functions <- functions[functions]
  custom <- character(0)
  for (name in names(functions)) {
    f <- per_run[[name]][[1L]]
    if (is_interpolation(f)) {
      env[[name]] <- combine_interpolations(per_run[[name]])
    } else if (identical(environment(f), runs[[1L]])) {
      custom <- c(custom, name)
    } else {
      # Made by another function: what it does is unknown
      functions[[name]] <- FALSE
    }
  }
  # A function that calls one that does not work on vectors does not either, so
  # repeat until none is left that does
  repeat {
    works <- custom[functions[custom]]
    for (name in works) {
      f <- vectorize_function(per_run[[name]][[1L]], c(values, .constant_names()), functions)
      functions[[name]] <- !is.null(f)
      if (functions[[name]]) env[[name]] <- eval(f, env)
    }
    if (all(functions[works])) break
  }

  list(values = values, functions = functions)
}


# Names with one value that every equation can use
.constant_names <- function() c(P[["time_name"]], P[["timestep_name"]], "pi")


#' Whether a function interpolates between points, as lookups, pulse(), step(),
#' ramp() and seasonal() do
#' @noRd
is_interpolation <- function(f) {
  any(c(".approxfun", ".splinefun") %in% all.names(body(f)))
}


#' Combine the interpolation functions of all simulations into one
#'
#' These functions work on vectors. They are usually the same in all simulations,
#' or in those of a condition, e.g. with a height of pulse() in `conditions`.
#'
#' @param fs List of functions, one per simulation.
#' @returns Function.
#' @noRd
combine_interpolations <- function(fs) {
  # Two functions are the same if their points and settings are
  data <- lapply(fs, function(f) as.list(environment(f), sorted = TRUE))
  is_new <- vapply(seq_along(fs), function(i) {
    i == 1L || !identical(data[[i]], data[[i - 1L]])
  }, logical(1))
  fs <- fs[is_new]
  if (length(fs) == 1L) {
    return(fs[[1L]])
  }

  group <- cumsum(is_new)
  function(v) {
    if (length(v) == 1L) {
      return(vapply(fs, function(f) f(v), numeric(1))[group])
    }
    unsplit(Map(function(f, v) f(v), fs, split(v, group)), group)
  }
}


#' The model function for all simulations at once
#'
#' @inheritParams compile
#' @param runs List of environments, from setup_runs().
#'
#' @returns List with the function `ode(t, current_state, .save)`, which returns
#'   the change in the stocks and, if `.save`, the auxiliaries and flows to
#'   save: matrices with a row per simulation; the names of the `columns` to
#'   save; the environment `env` of the function; and its `functions`.
#' @noRd
vectorized_model <- function(object, runs, only_stocks, vars) {
  env <- vectorized_env(length(runs), parent.env(runs[[1L]]))
  static <- combine_runs(runs, env)
  functions <- static[["functions"]]
  if (any(c("cbind", "list", "pmax", "pmin", "rep_len") %in% names(functions))) {
    stop("The model has its own version of a function that the code below uses.")
  }

  stocks <- get_variables_by_type(object, "stock")
  equations <- gather_dynamic_equations(object, object[["assemble"]][["ordering"]])[["eqns"]]
  # The statements of compile_ode()
  statements <- parse(text = c(
    nonneg_stock_reads(object, "R"), equations,
    gather_stock_changes(object, assign_op = "<-", language = "R"),
    nonneg_stock_guards(object, "R")
  ), keep.source = FALSE)

  body <- lapply(stocks[["name"]], function(name) {
    call("<-", as.name(name), call("[", as.name(P[["state_name"]]), quote(expr = ), name))
  })
  current <- stocks[["name"]]
  rewrite <- function(e) {
    vectorize(e, c(static[["values"]], current, .constant_names()), functions)
  }
  for (statement in as.list(statements)) {
    statement <- tryCatch(rewrite(statement), not_vectorized = function(e) {
      one_by_one(statement, current, names(env[[".runs"]]))
    })
    current <- union(current, as.character(statement[[2L]]))
    body <- c(body, statement)
  }

  saved <- if (!only_stocks && length(equations) > 0L) values_to_save(object, vars)
  # A column per variable. rep_len() as a variable can have one value for all
  # simulations, which cbind() repeats if another column has more.
  columns <- function(x) {
    x <- lapply(unname(x), function(x) rewrite(str2lang(x)))
    x[[1L]] <- call("rep_len", x[[1L]], quote(.n))
    as.call(c(quote(cbind), x))
  }
  body <- c(body, call(
    "list", columns(stocks[["sum_name"]]),
    if (length(saved) > 0L) call("if", quote(.save), columns(saved))
  ))

  args <- no_defaults(c(P[["time_name"]], P[["state_name"]], ".save"))
  list(
    ode = eval(function_call(args, as.call(c(quote(`{`), body))), env),
    columns = c(stocks[["name"]], names(saved)),
    env = env,
    functions = names(functions)[functions]
  )
}


#' Environment with what rewritten equations use
#'
#' @param n Number of simulations.
#' @param parent Parent environment.
#' @returns Environment with the number of simulations `.n`; whether each
#'   simulation has failed, `.failed`; and the functions below.
#' @noRd
vectorized_env <- function(n, parent) {
  env <- new.env(parent = parent)
  env[[".n"]] <- n
  env[[".failed"]] <- logical(n)

  # if () stops at a missing value. Here, that simulation fails and the others
  # go on.
  env[[".no_missing"]] <- function(test) {
    missing <- is.na(test)
    if (any(missing)) {
      env[[".failed"]][missing] <- TRUE
      test[missing] <- FALSE
    }
    test
  }

  # ifelse(), but the length of the result is that of the values it chooses from:
  # a test such as `t > 5` is the same in all simulations. As in ifelse(), what
  # no simulation needs is not computed.
  env[[".if_each"]] <- function(test, yes, no) {
    test <- as.logical(test)
    if (isTRUE(all(test))) {
      return(yes)
    }
    if (isFALSE(any(test))) {
      return(no)
    }
    # Of these values only those chosen are used, so do not warn about the
    # others, e.g. log(x) in ifelse(x > 0, log(x), 0)
    yes <- rep_len(suppressWarnings(yes), n)
    out <- rep_len(suppressWarnings(no), n)
    test <- rep_len(test, n)
    chosen <- which(test)
    out[chosen] <- yes[chosen]
    out[is.na(test)] <- NA
    out
  }

  # Call `f` for each simulation in turn (see one_by_one())
  env[[".one_by_one"]] <- function(f, ...) {
    args <- list(...)
    args[[1L]] <- rep_len(args[[1L]], n)
    out <- .mapply(f, args, NULL)
    if (!all(lengths(out) == 1L)) {
      stop("An equation gives more than one value per simulation.")
    }
    unlist(out)
  }

  env
}


#' Code of the model for all simulations at once
#'
#' @inheritParams update.stockflow
#' @param model From vectorized_model().
#' @returns String.
#' @noRd
vectorized_script <- function(object, model) {
  code <- function(name, f) paste0(name, " <- ", paste(deparse(f, width.cutoff = 80L), collapse = "\n"))
  custom <- intersect(get_funcs(object)[["name"]], model[["functions"]])
  paste(c(
    "# This code runs all simulations of the ensemble at once: each stock,",
    "# auxiliary and flow has one value per simulation.",
    object[["assemble"]][["times"]],
    vapply(custom, function(name) code(name, model[["env"]][[name]]), character(1)),
    "\n# Computed for each simulation in turn:",
    object[["assemble"]][["static"]][["script"]],
    "\n# Change in the stocks, and the auxiliaries and flows to save",
    code(P[["ode_func_name"]], model[["ode"]])
  ), collapse = "\n")
}


# --- Running it ---------------------------------------------------------------

#' Run all simulations of an ensemble at once
#'
#' Runs a large ensemble in batches, in parallel if the user set a
#' `future::plan()` with multiple workers. Beyond some hundreds of simulations,
#' larger batches are hardly faster per simulation, but take more memory.
#'
#' @inheritParams ensemble_r
#' @param tasks Data frame with the `condition` and number (`sim`) of each
#'   simulation.
#' @param grid Data frame of the conditions, or `NULL` (see ensemble_grid()).
#' @param batch_size Largest number of simulations at once.
#'
#' @returns List with the long data tables `df`, `init` and `constants`, the
#'   number of simulations that failed (`n_failed`), the first `error_message`
#'   and the `script`. Stops with an error if the model cannot run like this or
#'   all simulations fail.
#' @noRd
run_vectorized <- function(object, tasks, grid, only_stocks, vars, quiet,
                           batch_size = 500L) {
  batches <- split(tasks, (seq_len(nrow(tasks)) - 1L) %/% batch_size)

  # A seed per batch, so that the results do not depend on the number of workers.
  # The first is the seed of the model, as in simulate().
  draw_seeds <- function(n) sample.int(.Machine$integer.max, n)
  seed <- as.numeric(object[["sim_settings"]][["seed"]] %||% draw_seeds(1L))
  seeds <- c(seed, withr::with_seed(seed, draw_seeds(length(batches) - 1L)))
  batches <- Map(list, tasks = batches, seed = seeds)
  rng_kind <- RNGkind()

  n_updates <- 20L # of the progress bar, per batch
  out <- with_progress_bar(n_updates * length(batches), quiet = quiet, run = function(progress) {
    run <- function(batch) {
      # A worker has to use the function of its own copy of sdbuildR
      run_batch <- utils::getFromNamespace("run_batch", "sdbuildR")
      withr::with_seed(
        batch[["seed"]],
        run_batch(object, batch[["tasks"]], grid, only_stocks, vars, progress, n_updates),
        .rng_kind = rng_kind[[1L]], .rng_normal_kind = rng_kind[[2L]],
        .rng_sample_kind = rng_kind[[3L]]
      )
    }
    if (length(batches) > 1L && future::nbrOfWorkers() > 1L) {
      future.apply::future_lapply(batches, run,
        future.seed = NULL, future.packages = c("sdbuildR", "progressr")
      )
    } else {
      lapply(batches, run)
    }
  })

  collect <- function(name) lapply(unname(out), `[[`, name)
  out <- list(
    df = data.table::rbindlist(collect("df")),
    init = data.table::rbindlist(collect("init")),
    constants = data.table::rbindlist(collect("constants")),
    n_failed = sum(unlist(collect("n_failed"))),
    error_message = unlist(collect("error_message"))[1L],
    script = unlist(collect("script"))[1L]
  )
  if (out[["n_failed"]] == nrow(tasks)) {
    stop(out[["error_message"]])
  }
  out
}


#' Run some simulations of an ensemble at once
#'
#' @inheritParams run_vectorized
#' @param progress Function to call `n_updates` times during the run.
#' @returns As run_vectorized(). If all simulations fail, only `n_failed` and
#'   `error_message`.
#' @noRd
run_batch <- function(object, tasks, grid, only_stocks, vars, progress, n_updates) {
  runs <- setup_runs(object, nrow(tasks), grid[tasks[["condition"]], , drop = FALSE])
  failed <- vapply(runs, inherits, logical(1), "error")
  error_message <- if (any(failed)) conditionMessage(runs[failed][[1L]])
  if (all(failed)) {
    return(list(n_failed = nrow(tasks), error_message = error_message))
  }
  runs <- runs[!failed]

  model <- vectorized_model(object, runs, only_stocks, vars)
  times <- parent.env(runs[[1L]])[[P[["times_name"]]]]
  steps <- steps_to_save(object, times)
  init <- lapply(runs, function(run) unlist(run[[P[["initial_value_name"]]]]))
  saved <- solve_fixed_steps(model[["ode"]],
    init = do.call(rbind, init), times = times,
    method = object[["sim_settings"]][["method"]], keep = steps[["keep"]],
    progress = progress, n_updates = n_updates
  )
  values <- values_at_save_times(saved, steps)

  stopped <- model[["env"]][[".failed"]]
  if (any(stopped)) {
    # The message of R's own error
    error_message <- error_message %||%
      gettext("missing value where TRUE/FALSE needed", domain = "R")
    if (all(stopped)) {
      return(list(n_failed = nrow(tasks), error_message = error_message))
    }
    failed[!failed] <- stopped
    runs <- runs[!stopped]
    init <- init[!stopped]
    values <- values[, , !stopped, drop = FALSE]
  }

  tasks <- tasks[!failed, ]
  n_per_run <- prod(dim(values)[1:2])
  constants <- lapply(runs, function(run) constants_to_save(run[[P[["parameter_name"]]]]))
  list(
    # A list, as run_vectorized() makes the table
    df = list(
      time = rep(steps[["times"]], times = length(model[["columns"]]) * length(runs)),
      variable = rep(rep(model[["columns"]], each = dim(values)[[1L]]), times = length(runs)),
      value = as.vector(values),
      sim = rep(tasks[["sim"]], each = n_per_run),
      condition = rep(tasks[["condition"]], each = n_per_run)
    ),
    init = values_per_run(init, tasks),
    constants = values_per_run(constants, tasks),
    n_failed = sum(failed),
    error_message = error_message,
    script = vectorized_script(object, model)
  )
}


#' Solve the model with fixed steps
#'
#' Does what `deSolve::ode()` does with these methods, in the same order of
#' operations, but for a matrix of stocks. The auxiliaries and flows saved at a
#' time are those of the step from that time, as ode_fixed_step() saves them.
#'
#' @param ode Model function, from vectorized_model().
#' @param init Matrix with the initial stocks: a row per simulation, and a named
#'   column per stock.
#' @param times Times of the steps.
#' @param method `"euler"`, `"rk2"` or `"rk4"`.
#' @param keep Indices of the times to save.
#' @inheritParams run_batch
#'
#' @returns List with, for each time to save, a matrix with a row per simulation,
#'   and a column per stock, auxiliary and flow.
#' @noRd
solve_fixed_steps <- function(ode, init, times, method, keep, progress, n_updates) {
  # The change in a step is a weighted mean of that at a few stages: only the
  # start of the step for euler, and also its middle and end for rk4
  scheme <- deSolve::rkMethod(method)
  weights <- scheme[["b1"]]
  later_stages <- seq_along(weights)[-1L]

  n_times <- length(times)
  position <- match(seq_len(n_times), keep)
  update_at <- ceiling(seq_len(n_updates) * n_times / n_updates)
  saved <- vector("list", length(keep))
  stocks <- init

  for (i in seq_len(n_times)) {
    t <- times[[i]]
    save <- !is.na(position[[i]])
    start <- ode(t, stocks, save)
    if (save) {
      saved[[position[[i]]]] <- cbind(stocks, start[[2L]])
    }
    if (i < n_times) {
      dt <- times[[i + 1L]] - t
      change <- start[[1L]]
      mean_change <- weights[[1L]] * change
      for (stage in later_stages) {
        change <- ode(
          t + dt * scheme[["c"]][[stage]],
          stocks + scheme[["A"]][[stage]] * change * dt, FALSE
        )[[1L]]
        mean_change <- mean_change + weights[[stage]] * change
      }
      stocks <- stocks + dt * mean_change
    }
    for (update in which(update_at == i)) progress()
  }
  saved
}


#' The steps to keep for the times to save
#'
#' saveat_func() interpolates the results of one simulation at the times to save.
#' This does the same, but keeps only the steps that it needs.
#'
#' @inheritParams update.stockflow
#' @param times Times of the steps.
#'
#' @returns List with the `times` to save; the index of the step at or `before`
#'   each; the `weight` of the step after it (0 for a time at a step); and the
#'   indices of the steps to `keep`.
#' @noRd
steps_to_save <- function(object, times) {
  save_times <- times
  script <- r_saveat_script(object[["sim_settings"]])
  if (nzchar(script)) {
    env <- new.env()
    # The first statement defines new_times
    eval(parse(text = script)[[1L]], env)
    save_times <- env[["new_times"]]
  }
  before <- findInterval(save_times, times)
  weight <- (save_times - times[before]) / (times[before + 1L] - times[before])
  weight[save_times == times[before]] <- 0
  list(
    times = save_times, before = before, weight = weight,
    keep = sort(unique(c(before, before[weight > 0] + 1L)))
  )
}


#' Values at the times to save
#'
#' @param saved List of matrices, from solve_fixed_steps().
#' @param steps From steps_to_save().
#' @returns Array of save times x variables x simulations.
#' @noRd
values_at_save_times <- function(saved, steps) {
  n_runs <- nrow(saved[[1L]])
  n_columns <- ncol(saved[[1L]])
  saved <- array(unlist(saved, use.names = FALSE), c(n_runs, n_columns, length(saved)))
  if (!is.numeric(saved)) {
    stop("Not all variables are numbers.")
  }
  # Runs x variables at the step before each time to save, or the one after
  at_step <- function(step) saved[, , match(step, steps[["keep"]]), drop = FALSE]
  values <- at_step(steps[["before"]])
  between <- which(steps[["weight"]] > 0)
  if (length(between) > 0L) {
    first <- values[, , between, drop = FALSE]
    second <- at_step(steps[["before"]][between] + 1L)
    weight <- rep(steps[["weight"]][between], each = n_runs * n_columns)
    values[, , between] <- first + (second - first) * weight
  }
  aperm(values, 3:1)
}


#' Table with the constants or initial values of each simulation
#'
#' @param values List with a named vector for each simulation.
#' @param tasks Data frame with the `sim` and `condition` of each simulation.
#' @returns Long data table.
#' @noRd
values_per_run <- function(values, tasks) {
  n_values <- lengths(values)
  data.table::data.table(
    sim = rep(tasks[["sim"]], n_values),
    condition = rep(tasks[["condition"]], n_values),
    variable = as.character(unlist(lapply(values, names))),
    value = unlist(values, use.names = FALSE) %||% numeric(0)
  )
}
