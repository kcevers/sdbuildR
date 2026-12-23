#' Translate an R equation to Julia
#'
#' @inheritParams update.stockflow
#' @inheritParams convert_equations_IM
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

  if (is.null(eqn) || !nzchar(eqn) || eqn == "0" || eqn == "0.0") {
    return("0.0")
  }

  parsed <- tryCatch(parse(text = eqn), error = function(e) {
    cli::cli_abort(c("x" = paste0(
      "Parsing equation of \"",
      name, "\" failed:\n", conditionMessage(e)
    )), call. = FALSE)
  })

  # Comments are not kept
  eqn <- remove_comments(eqn)[["eqn"]]
  if (!nzchar(eqn) || eqn == "0" || eqn == "0.0") {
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


#' Remove scientific notation from string
#'
#' @inheritParams convert_equations_IM
#' @param task String with either "remove" or "add" to remove or add scientific notation
#' @param digits_max Number of digits after which to use scientific notation; ignored if task = "remove"; defaults to 15
#'
#' @returns Updated eqn
#' @noRd
#'
scientific_notation <- function(eqn, task = c("remove", "add")[1], digits_max = 15) {
  eqn <- as.character(eqn)

  if (task == "remove") {
    # scientific <- FALSE
    # Regex for scientific notation
    pattern <- "-?(?:\\d+\\.?\\d*|\\.\\d+)[eE][+-]?\\d+"
  } else if (task == "add") {
    # scientific <- TRUE
    # pattern = "\\d+"
    pattern <- "-?(?:\\d+\\.?\\d*|\\.\\d+)"
  }

  # Function to reformat scientific notation to fixed format
  reformat_scientific <- function(match) {
    # Convert digit match to numeric
    num <- as.numeric(match)

    # Keep any white space padding
    leading_whitespace <- stringr::str_extract(match, "^[ ]*")
    following_whitespace <- stringr::str_extract(match, "[ ]*$ ")

    # Format to scientific notation if maximum digits are exceeded
    if (task == "add") {
      # Vectorized check - use ifelse instead of if
      exceeds_max <- nchar(format(num, scientific = FALSE)) > digits_max

      replacement <- ifelse(
        exceeds_max,
        paste0(
          ifelse(is.na(leading_whitespace), "", leading_whitespace),
          format(num, scientific = TRUE, trim = TRUE),
          ifelse(is.na(following_whitespace), "", following_whitespace)
        ),
        match # Change nothing if not exceeding max
      )
    } else if (task == "remove") {
      replacement <- paste0(
        ifelse(is.na(leading_whitespace), "", leading_whitespace),
        format(num, scientific = FALSE),
        ifelse(is.na(following_whitespace), "", following_whitespace)
      )
    }

    return(replacement) # Convert back to fixed string
  }

  # Replace scientific notation in the string
  eqn <- stringr::str_replace_all(
    eqn,
    pattern = pattern,
    replacement = reformat_scientific
  )

  return(eqn)
}
