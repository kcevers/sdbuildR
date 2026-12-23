# ==============================================================================
# Julia: the code of a model
# ==============================================================================
# A model goes to Julia as two pieces of code, which SystemDynamicsBuildR.jl
# evaluates once per Julia session (see src/run.jl in that package):
#
# * The model (compile_julia_model()): the custom functions and the model function
#   sdbuildR_ode!(), which computes the change in the stocks and passes the
#   auxiliaries and flows to record!(). It depends neither on the simulation
#   settings nor on the values of the constants and stocks that are numbers, so
#   changing those compiles nothing new in Julia.
# * The setup (compile_julia_setup()): a function that computes the constants,
#   lookups and initial values. The constants and stocks that are numbers, and those
#   an ensemble varies, read their value from the vector `sdbuildR_values`.
#
# run_julia.R sends them to Julia and reads the results.


#' The code a model sends to Julia
#'
#' @inheritParams update.stockflow
#' @param grid Data frame of the ensemble conditions, one row per condition (see
#'   ensemble_grid()), or `NULL`.
#'
#' @returns List with the code of the `model` and of the `setup`, the `values`
#'   the setup reads (see julia_values()), and the assembled `object`.
#' @noRd
julia_script <- function(object, grid = NULL) {
  object <- pre_assemble_components(object)
  values <- julia_values(object, grid)
  list(
    model = object[["assemble"]][["ode"]],
    setup = compile_julia_setup(object, values[["names"]]),
    values = values,
    object = object
  )
}


#' Julia code of the model function
#'
#' `sdbuildR_ode!(dSdt, current_state, constants, t, dt, times, sdbuildR_recorder)`
#' computes the change in the stocks in `dSdt`, and passes the auxiliaries and
#' flows to `record!()`, which keeps them at the save times. They are passed
#' always: whether they are saved is up to the run.
#'
#' @inheritParams update.stockflow
#' @returns String with the custom functions and the model function.
#' @noRd
compile_julia_model <- function(object) {
  ordering <- object[["assemble"]][["ordering"]]
  stocks <- get_variables_by_type(object, "stock")[["name"]]
  recorded <- object[["assemble"]][["intermediaries"]]
  constants <- julia_constant_names(object)

  dynamic <- gather_dynamic_equations(object, ordering, separator = "\n")[["str"]]
  stock_changes <- unlist(gather_stock_changes(object, assign_op = "=", language = "Julia"),
    use.names = FALSE
  )

  body <- c(
    if (length(constants) > 0) {
      paste0("(; ", paste(constants, collapse = ", "), ") = ", P[["parameter_name"]])
    },
    sprintf("%s = %s[%d]", stocks, P[["state_name"]], seq_along(stocks)),
    nonneg_stock_reads(object, "Julia"),
    if (nzchar(dynamic)) c("", "# Auxiliaries and flows", dynamic),
    "", "# Change in the stocks",
    stock_changes,
    nonneg_stock_guards(object, "Julia"),
    if (length(recorded[["names"]]) > 0) {
      c(
        "", "# The auxiliaries and flows to save, in this order:",
        paste0("# ", paste(recorded[["names"]], collapse = ", ")),
        paste0(
          "SystemDynamicsBuildR.record!(sdbuildR_recorder, ", P[["time_name"]], ", ",
          P[["state_name"]], ", (", paste(recorded[["values"]], collapse = ", "), ",))"
        )
      )
    },
    "return nothing"
  )

  args <- c(
    P[["change_state_name"]], P[["state_name"]], P[["parameter_name"]],
    P[["time_name"]], P[["timestep_name"]], P[["times_name"]], "sdbuildR_recorder"
  )
  # The custom functions, without the blank lines they start with
  funcs <- sub("^\\s*\n", "", object[["assemble"]][["funcs"]])
  julia_code(paste0(
    funcs,
    "function sdbuildR_ode!(", paste(args, collapse = ", "), ")\n",
    julia_indent(body), "\nend\n"
  ))
}


#' Julia code of the setup function
#'
#' `(t, dt, times, sdbuildR_values) -> (constants, initial values)` evaluates the
#' static equations in order, and returns the constants and lookups, and the
#' initial values of the stocks, as named tuples.
#'
#' @inheritParams update.stockflow
#' @param value_names Names of the constants and stocks whose value is read from
#'   `sdbuildR_values`, in that order.
#' @returns String.
#' @noRd
compile_julia_setup <- function(object, value_names) {
  ordering <- object[["assemble"]][["ordering"]]
  # The constants and stocks that are values depend on nothing, so they go first
  eqns <- gather_static_equations(object, ordering)[["eqns"]]
  eqns <- eqns[!names(eqns) %in% value_names]
  stocks <- get_variables_by_type(object, "stock")[["name"]]

  body <- c(
    sprintf("%s = sdbuildR_values[%d]", value_names, seq_along(value_names)),
    unlist(eqns, use.names = FALSE),
    paste0(
      "return ", julia_named_tuple(julia_constant_names(object)), ", ",
      julia_named_tuple(stocks)
    )
  )
  julia_code(paste0(
    "(", P[["time_name"]], ", ", P[["timestep_name"]], ", ", P[["times_name"]],
    ", sdbuildR_values) -> begin\n", julia_indent(body), "\nend\n"
  ))
}


#' The constants and stocks the setup function reads from a vector of values
#'
#' Those whose equation is a number, and those an ensemble varies. Their values
#' are data, not code: a model with other values for them needs no new code, and
#' Julia compiles nothing new.
#'
#' @inheritParams update.stockflow
#' @inheritParams julia_script
#'
#' @returns List with `names`, and `values`: a matrix with a row per name and a
#'   column per condition.
#' @noRd
julia_values <- function(object, grid = NULL) {
  vars <- object[["variables"]]
  number <- suppressWarnings(as.numeric(vars[["eqn"]]))
  is_value <- vars[["type"]] %in% c("constant", "stock") &
    (is.finite(number) | vars[["name"]] %in% names(grid))
  value_names <- vars[["name"]][is_value]

  n_conditions <- if (is.null(grid)) 1L else nrow(grid)
  values <- matrix(number[is_value], nrow = length(value_names), ncol = n_conditions)
  for (name in names(grid)) {
    values[value_names == name, ] <- as.numeric(grid[[name]])
  }
  list(names = value_names, values = values)
}


#' Names of the constants and lookups, as the setup function returns them
#' @noRd
julia_constant_names <- function(object) {
  vars <- object[["variables"]]
  c(vars[["name"]][vars[["type"]] == "constant"], vars[["name"]][vars[["type"]] == "lookup"])
}


#' The auxiliaries and flows the model function passes to record!()
#'
#' The auxiliaries and flows, and the lookups that have a source (as
#' `lookup(source)`), sorted by name.
#'
#' @inheritParams update.stockflow
#' @returns List with the `names` of the variables and their `values` (Julia
#'   expressions).
#' @noRd
julia_recorded_variables <- function(object) {
  ordering <- object[["assemble"]][["ordering"]]
  # None in a model of only stocks and constants
  names <- values <- as.character(ordering[["dynamic"]][["order"]])

  gf_dict <- build_gf_source_dict(object)
  if (!is.null(gf_dict)) {
    names <- c(names, names(gf_dict))
    values <- c(values, unname(gf_dict))
  }

  idx <- order(names, method = "radix")
  list(names = names[idx], values = values[idx])
}


#' Named tuple of variables in Julia
#' @noRd
julia_named_tuple <- function(names) {
  if (length(names) == 0) "NamedTuple()" else paste0("(; ", paste(names, collapse = ", "), ")")
}


#' Indent lines of Julia code by four spaces
#' @noRd
julia_indent <- function(lines) {
  lines <- unlist(strsplit(paste(lines, collapse = "\n"), "\n", fixed = TRUE))
  paste0(ifelse(nzchar(trimws(lines)), "    ", ""), trimws(lines, "right"), collapse = "\n")
}


#' Finish Julia code: characters for their escapes, spaces for tabs
#'
#' The translated equations write the characters of some Julia operators as
#' escapes, to keep the package's R code ASCII. String literals in the equations
#' have their tabs escaped, so a tab here is indentation.
#' @noRd
julia_code <- function(code) {
  if (grepl("(\\\\u|\\\\\\\\u)[0-9a-fA-F]{4}", code)) {
    code <- decode_unicode(code)
  }
  gsub("\t", "    ", code, fixed = TRUE)
}


#' Check for keyword arguments in Julia translated equation
#'
#' Check whether any variable names are used as functions with keyword arguments in the Julia translated equation
#'
#' @inheritParams update.stockflow
#' @param var_names Character vector; variable names in the model.
#'
#' @returns Returns `NULL`, called for side effects.
#' @noRd
check_no_keyword_arg <- function(object, var_names) {
  # Check for all variable names if they are used as functions. If so, throw error if they are used with keyword arguments in the Julia translated equation.

  # Batch convert equations to Julia format for checking
  eqns <- character(nrow(object[["variables"]]))
  for (i in seq_len(nrow(object[["variables"]]))) {
    if (object[["variables"]][i, "type"] %in% c("stock", "flow", "constant", "aux")) {
      eqns[i] <- convert_equations_julia(
        type = object[["variables"]][i, "type"],
        name = object[["variables"]][i, "name"],
        eqn = object[["variables"]][i, "eqn"],
        var_names = var_names
      )
    }
  }

  # Find if any variables were used as functions
  idx <- stringr::str_detect(eqns, paste0(paste0(var_names, "\\("), collapse = "|"))

  if (any(idx)) {
    # Get the equations that use variables as functions
    eqns <- eqns[idx]

    named_idxs <- vapply(eqns, function(eqn) {
      # Find all round brackets
      paired_idxs <- get_range_all_pairs(eqn, var_names = var_names, type = "round")
      if (nrow(paired_idxs) == 0) {
        return(FALSE)
      }

      # Get start and end indices of variable names
      pair_names <- get_range_names(eqn, var_names = var_names, names_with_brackets = FALSE)
      if (nrow(pair_names) == 0) {
        return(FALSE)
      }

      # Match brackets to variable name
      pair_idxs <- match(pair_names[["end"]] + 1, paired_idxs[["start"]])
      if (all(is.na(pair_idxs))) {
        return(FALSE)
      }
      paired <- cbind(pair_names[pair_idxs, ], paired_idxs[pair_idxs, ])

      # Remove NA
      paired <- paired[!is.na(paired[["match"]]), ]

      named_idxs <- vapply(paired[["match"]], function(x) {
        y <- parse_args(gsub("\\)$", "", gsub("^\\(", "", x)))

        # Check for named arguments
        any(stringr::str_detect(y, "="))
      }, logical(1))
      any(unlist(unname(named_idxs)))
    }, logical(1))

    if (any(named_idxs)) {
      cli::cli_abort(
        c(
          "!" = paste0(
            "The following variables were used as functions with named arguments in the Julia translated equation: ",
            paste0(names(named_idxs)[unname(named_idxs)], collapse = ", "), ".\n",
            "This is not allowed in Julia when using positional arguments."
          ),
          ">" = "Modify the equation(s) to not use named arguments, ensuring arguments are ordered correctly."
        ),
        call. = FALSE
      )
    }
  }

  invisible(NULL)
}
