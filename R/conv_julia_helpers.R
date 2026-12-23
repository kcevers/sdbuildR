#' Write whole numbers as Julia floats
#'
#' Julia infers integers otherwise, which can raise an InexactError in
#' numeric code, e.g. when an initial condition is written as 1.
#'
#' @inheritParams convert_equations_julia
#'
#' @returns Updated string
#' @noRd
#'
replace_digits_with_floats <- function(eqn, var_names) {
  # Indices in variable names or quotations, which are left alone
  idxs_exclude <- get_seq_exclude(eqn, var_names, names_with_brackets = FALSE)

  # Whole numbers not part of a name or a decimal number
  idx_df <- as.data.frame(stringr::str_locate_all(eqn, "(?<![a-zA-Z0-9\\.])[0-9]+(?![a-zA-Z0-9\\.])")[[1]])
  idx_df <- idx_df[!(idx_df[["start"]] %in% idxs_exclude | idx_df[["end"]] %in% idxs_exclude), ]

  for (i in rev(idx_df[["end"]])) {
    eqn <- stringr::str_c(stringr::str_sub(eqn, 1, i), ".0", stringr::str_sub(eqn, i + 1, -1))
  }

  eqn
}
