#' Translate an R equation to Julia
#'
#' @param type,name Type and name of the variable, for error messages.
#' @param eqn String with the R equation.
#' @param var_names Character vector of model variable names, from
#'   `translation_var_names()`.
#'
#' @returns The Julia equation.
#' @noRd
#'
convert_equations_julia <- function(type, name, eqn, var_names) {
  if (length(eqn) > 1) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg eqn} length.",
      ">" = "Must be length 1."
    ), call. = FALSE)
  }

  parsed <- tryCatch(parse(text = eqn %||% ""), error = function(e) {
    cli::cli_abort(c("x" = paste0(
      "Parsing equation of \"",
      name, "\" failed:\n", conditionMessage(e)
    )), call. = FALSE)
  })

  # Nothing, or only comments
  if (length(parsed) == 0L) {
    return("0.0")
  }

  rlang::try_fetch(
    {
      validate_julia_conversion_ast(parsed)
      convert_eqn_ast_julia(eqn, var_names)
    },
    error = function(cnd) {
      what <- if (identical(type, P[["func_name"]])) "a custom function" else paste0("the equation of `", name, "`")
      cli::cli_abort("Can't translate {what} to Julia.",
        parent = cnd, class = "stockflow_julia_conversion_error", call = NULL
      )
    }
  )
}
