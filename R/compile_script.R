#' Decode unicode characters in a string
#'
#' @param text String containing unicode escape sequences (e.g., "\\uXXXX")
#'
#' @returns String with unicode characters decoded
#' @noRd
#'
decode_unicode <- function(text) {
  stringr::str_replace_all(
    text,
    "(\\\\u|\\\\\\\\u)[0-9a-fA-F]{4}",
    function(matched) {
      # Extract the Unicode escape sequence
      jsonlite::fromJSON(sprintf('"%s"', matched))
    }
  )
}


#' Compile a complete R simulation script
#'
#' Calls pre_assemble_components() to ensure the model structure cache is
#' populated, then generates the sections that depend on the run: the model
#' function (which returns the variables to save), the call to the solver and the
#' processing of its output. Julia runs models without a script (see
#' compile_julia.R).
#'
#' @inheritParams simulate.stockflow
#' @param only_stocks Logical; if TRUE, only stock values are saved.
#' @param vars Character vector of variable names to save, or NULL.
#'
#' @returns List with `script` (character) and `object` (updated model with cache).
#' @noRd
compile <- function(object, only_stocks = FALSE, vars = NULL) {
  output_args <- resolve_sim_output_args(object, only_stocks, vars)
  only_stocks <- output_args[["only_stocks"]]
  vars <- output_args[["vars"]]

  # Populate the model structure cache (ordering, times, funcs, static, etc.)
  object <- pre_assemble_components(object)

  # Without auxiliaries and flows, only the stocks
  if (is.null(object[["assemble"]][["ordering"]][["dynamic"]][["order"]])) {
    only_stocks <- TRUE
  }

  object[["assemble"]][["ode"]] <- compile_ode(object, only_stocks = only_stocks, vars = vars)
  run_ode <- compile_run_ode(object, only_stocks = only_stocks)
  post <- compile_post(object)

  script <- compile_script_sections(object,
    ode = object[["assemble"]][["ode"]], run_ode = run_ode, post = post
  )

  list(script = script, object = object)
}


#' Compile script for creating time vector
#'
#' @returns String
#' @inheritParams compile
#' @noRd
#'
compile_times <- function(object) {
  fmt_script("times", "R", object[["sim_settings"]])
}


#' Compile script for global variables
#'
#' @inheritParams update.stockflow
#'
#' @returns Func script as character string
#' @noRd
compile_funcs <- function(object, language) {
  script <- ""
  func_df <- get_funcs(object)

  if (nrow(func_df) == 0 || !any(nzchar(func_df[["eqn"]]))) {
    return(script)
  }

  # A custom variable, such as `k = f(2)`, comes after what it uses
  if (nrow(func_df) > 1) {
    deps <- Map(function(eqn, name) {
      setdiff(all.names(parse(text = eqn, keep.source = FALSE)), name)
    }, func_df[["eqn"]], func_df[["name"]])
    order <- topological_sort(stats::setNames(deps, func_df[["name"]]))[["order"]]
    func_df <- func_df[match(order, func_df[["name"]]), ]
  }

  lang <- lang_adapter(language)

  # Julia needs var_names for equation conversion; R ignores them
  var_names <- if (language == "Julia") translation_var_names(object) else NULL

  eqns <- character(nrow(func_df))
  for (i in seq_len(nrow(func_df))) {
    if (nzchar(func_df[i, "eqn"])) {
      eqns[i] <- lang$convert_func_eqn(
        name = func_df[i, "name"],
        eqn = func_df[i, "eqn"],
        var_names = var_names
      )
    }
  }

  eqns[is.na(eqns)] <- ""
  has_eqn <- nzchar(eqns)

  if (any(has_eqn)) {
    func_body <- paste0("\n", paste0(eqns[has_eqn], collapse = "\n"))
    script <- fmt_script("funcs", language, func_body = func_body)
  }

  script
}


#' Compile script for static variables, i.e., initial conditions, functions, and parameters
#'
#' @inheritParams compile
#'
#' @noRd
#'
#' @returns List with necessary scripts
#'
compile_static <- function(object) {
  # Extract and order equations
  gathered <- gather_static_equations(object, object[["assemble"]][["ordering"]])
  constant_eqn <- gathered$constant_eqn
  stock_eqn <- gathered$stock_eqn
  gf_eqn <- gathered$gf_eqn
  static_str <- gathered$str

  # Put parameters together
  if (length(constant_eqn) > 0) {
    const_list_items <- paste0(names(constant_eqn), " = ", names(constant_eqn))
    constants_def <- paste0(
      "\n\n# Define parameters in named list\n", P[["parameter_name"]],
      " = list(", paste0(const_list_items, collapse = ", "), ")\n"
    )
  } else {
    constants_def <- paste0("\n\n# Define empty parameters\n", P[["parameter_name"]], " = list()\n")
  }

  # Define init
  init_list_items <- paste0(names(stock_eqn), " = ", names(stock_eqn))
  init_def <- paste0(
    "\n\n# Define initial condition\n", P[["initial_value_name"]], " = c(",
    paste0(init_list_items, collapse = ", "), ")"
  )

  script <- fmt_script("static", "R",
    static_str = static_str,
    constants_def = constants_def,
    init_def = init_def
  )

  list(
    script = script,
    par_names = c(names(constant_eqn), names(gf_eqn))
  )
}


#' Compile script for non-negative stocks
#'
#' @inheritParams update.stockflow
#' @inheritParams compile
#'
#' @noRd
#' @returns List with necessary scripts for ensuring non-negative stocks
#'
compile_nonneg_stocks <- function(object) {
  # Non-negative stocks are enforced inside the ODE function in both languages
  # (see nonneg_stock_guards()); deSolve root functions are not used because
  # deSolve ignores them for its fixed-step methods (euler, rk4).
  empty_nonneg_stocks()
}


#' Statements that keep non-negative stocks from going below zero
#'
#' For each stock with `non_negative = TRUE` (when
#' `sim_settings(keep_nonnegative_stock = TRUE)`), limit its net change so that
#' one step of size `dt` cannot take it below zero: if `S + dS * dt < 0`, set
#' `dS = -S / dt`. With Euler this is exactly "clamp the stock at zero", the
#' Insight Maker / Vensim convention; the same rule is used in R and Julia.
#'
#' @param object Stock-and-flow model.
#' @param language "R" or "Julia".
#' @returns Character vector of statements (empty if none apply).
#' @noRd
nonneg_stock_guards <- function(object, language) {
  if (!isTRUE(object[["sim_settings"]][["keep_nonnegative_stock"]])) {
    return(character(0))
  }
  stocks <- get_variables_by_type(object, "stock")
  keep <- vapply(stocks[["non_negative"]], isTRUE, logical(1))
  if (!any(keep)) {
    return(character(0))
  }
  name <- stocks[["name"]][keep]
  change <- stocks[["sum_name"]][keep]
  dt <- P[["timestep_name"]]
  # `S + dt * (-S / dt)` is 0 only up to rounding and can come out as -1e-17,
  # which would make e.g. a user's `all(S >= 0)` unit test fail. Removing
  # slightly less than all of S keeps the stock >= 0 exactly.
  if (language == "R") {
    sprintf("if (%s + %s * %s < 0) %s <- -%s / %s * (1 - 1e-12)", name, change, dt, change, name, dt)
  } else {
    sprintf("if (%s + %s * %s < 0) %s = -%s / %s * (1 - 1e-12) end", name, change, dt, change, name, dt)
  }
}


#' Statements that make the equations see non-negative stocks as >= 0
#'
#' The guard in `nonneg_stock_guards()` lands a stock on zero up to rounding,
#' so the state can be -1e-17. Equations such as `sqrt(S)` must not see that
#' (NaN in R, DomainError in Julia), so non-negative stocks are read as
#' `max(S, 0)` at the top of the ODE function.
#' @noRd
nonneg_stock_reads <- function(object, language) {
  if (!isTRUE(object[["sim_settings"]][["keep_nonnegative_stock"]])) {
    return(character(0))
  }
  stocks <- get_variables_by_type(object, "stock")
  keep <- vapply(stocks[["non_negative"]], isTRUE, logical(1))
  name <- stocks[["name"]][keep]
  if (length(name) == 0L) {
    return(character(0))
  }
  if (language == "R") {
    sprintf("%s <- max(%s, 0)", name, name)
  } else {
    sprintf("%s = max(%s, 0.0)", name, name)
  }
}


#' Append non-negativity guards to the stock-change block of the ODE
#' @noRd
append_nonneg_guards <- function(stock_change_str, object, language, sep) {
  guards <- nonneg_stock_guards(object, language)
  if (length(guards) == 0L) {
    return(stock_change_str)
  }
  # The blank line before the comment without the indentation of `sep`
  paste0(
    stock_change_str, "\n", sep,
    "# Keep non-negative stocks from going below zero", sep,
    paste0(guards, collapse = sep)
  )
}


#' Compile script for running ODE
#'
#' @inheritParams compile
#'
#' @returns String
#' @noRd
#'
compile_run_ode <- function(object, only_stocks = NULL) {
  nonneg_stocks <- object[["assemble"]][["nonneg_stocks"]]
  method <- object[["sim_settings"]][["method"]]
  # deSolve evaluates the model again after the run to get the auxiliaries and
  # flows, which gives new values for random numbers. With fixed steps,
  # ode_fixed_step() saves those of the steps taken instead.
  fixed_step <- !isTRUE(only_stocks) && method %in% c("euler", "rk2", "rk4")
  fmt_script("run_ode", "R",
    ode_solver = if (fixed_step) "ode_fixed_step" else "deSolve::ode",
    ode_comment = if (fixed_step) {
      paste0(
        ". ode_fixed_step() calls deSolve::ode() and saves the auxiliaries\n",
        "# and flows of the steps taken, instead of evaluating them again."
      )
    } else {
      ""
    },
    method = r_solver_arg(method),
    root_arg = nonneg_stocks[["root_arg"]],
    check_root = nonneg_stocks[["check_root"]]
  )
}


#' Compile script for processing the output of the solver
#'
#' @inheritParams compile
#'
#' @returns String
#' @noRd
compile_post <- function(object) {
  fmt_script("post_ode", "R",
    saveat_script = r_saveat_script(object[["sim_settings"]])
  )
}


#' R code for the values of the auxiliaries, flows and lookups to save
#'
#' @param object Stock-and-flow model, from pre_assemble_components().
#' @inheritParams compile
#' @returns Named character vector, as from dynamic_values().
#' @noRd
values_to_save <- function(object, vars) {
  saved <- dynamic_values(object)
  if (!is.null(vars)) {
    saved <- saved[intersect(vars, names(saved))]
  }
  # Next to text, R would turn the numbers into text too
  if (any(grepl("[\"']", object[["variables"]][["eqn"]]))) {
    saved[] <- sprintf("if (is.character(%s)) NA else %s", saved, saved)
  }
  saved
}


#' Compile script for ODE function passed to deSolve::ode
#'
#' The equations are statements of the function itself, which R compiles to
#' bytecode, rather than an expression evaluated with `with()`, which R
#' interprets anew at each step. The stocks are read from the state, and the
#' constants put in the function's environment with one call.
#'
#' @inheritParams update.stockflow
#' @inheritParams compile
#'
#' @returns String
#' @noRd
#'
compile_ode <- function(object, only_stocks, vars = NULL) {
  ordering <- object[["assemble"]][["ordering"]]
  sep <- "\n    "

  stock_df <- object[["variables"]][object[["variables"]][["type"]] == "stock", ]
  S_str <- paste0(
    c(
      sprintf("%s <- %s[[\"%s\"]]", stock_df[["name"]], P[["state_name"]], stock_df[["name"]]),
      sprintf("list2env(%s, environment())", P[["parameter_name"]])
    ),
    collapse = sep
  )

  # Get and order dynamic equations
  dynamic <- gather_dynamic_equations(object, ordering, separator = sep)
  dynamic_eqn <- dynamic$eqns
  dynamic_eqn_str <- dynamic$str
  nonneg_reads <- nonneg_stock_reads(object, "R")
  if (length(nonneg_reads) > 0L) {
    dynamic_eqn_str <- paste0(
      "# Non-negative stocks", sep, paste0(nonneg_reads, collapse = sep),
      sep, dynamic_eqn_str
    )
  }

  # Sum change in stock equations
  stock_change <- gather_stock_changes(object, assign_op = "<-", language = "R")
  stock_change_str <- paste0(stock_change, collapse = sep)
  stock_change_str <- append_nonneg_guards(stock_change_str, object, "R", sep)

  state_change_str <- paste0(
    P[["change_state_name"]], " <- c(",
    paste0(unname(stock_df[["sum_name"]]), collapse = ", "), ")"
  )

  saved <- if (!only_stocks) values_to_save(object, vars)
  if (length(saved) > 0) {
    # An auxiliary whose value is a function cannot be saved
    save_var_str <- paste0(
      sep, "# Auxiliaries and flows to save", sep,
      "saved <- c(", paste(names(saved), "=", saved, collapse = ", "), ")", sep,
      "if (is.list(saved)) saved <- Filter(Negate(is.function), saved)\n"
    )
    return_var_str <- ", saved"
  } else {
    save_var_str <- return_var_str <- ""
  }

  fmt_script("ode", "R",
    S_str = S_str,
    dynamic_eqn_str = dynamic_eqn_str,
    stock_change_str = stock_change_str,
    state_change_str = state_change_str,
    save_var_str = save_var_str,
    return_var_str = return_var_str
  )
}
