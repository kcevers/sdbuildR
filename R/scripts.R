#' Script templates for code generation
#'
#' Templates use `%(key)s` placeholders that get substituted via fmt().
#'
#' @noRd
script_template <- function() {
  list(
    # -- compile_times ---------------------------------------------------------
    times_r = "
# Define time sequence
%(timestep_name)s = %(dt)s
%(times_name)s <- seq(from=%(start)s, to=%(stop)s, by=%(timestep_name)s)
%(time_name)s = %(times_name)s[1]

",

    # -- compile_funcs ----------------------------------------------------------

    funcs_r = "\n\n# User-specified funcs\n%(func_body)s\n",
    funcs_julia = "\n\n# User-specified funcs\n%(func_body)s\n\n",

    # -- compile_static ----------------------------------------------------

    static_r = "\n\n# Define parameters, initial conditions, and functions in correct order

%(static_str)s%(constants_def)s%(init_def)s",

    # -- compile_ode -----------------------------------------------------------

    ode_r = "\n\n# Define ODE\n%(ode_func_name)s = function(%(time_name)s, %(state_name)s, %(parameter_name)s) {
    # Stocks and constants
    %(S_str)s

    # Update auxiliaries and flows
    %(dynamic_eqn_str)s

    # Collect inflows and outflows for each stock
    %(stock_change_str)s

    # Combine change in stocks
    %(state_change_str)s
%(save_var_str)s
    return(list(%(change_state_name)s%(return_var_str)s))
}",

    # -- compile_run_ode -------------------------------------------------------

    run_ode_r = "\n\n# Run ODE%(ode_comment)s\n%(sim_df_name)s = as.data.frame(%(ode_solver)s(\n  func=%(ode_func_name)s,\n  y=%(initial_value_name)s,\n  times=%(times_name)s,\n  parms=%(parameter_name)s,\n  method = %(method)s%(root_arg)s\n)) %(check_root)s\n",
    post_ode_r = "%(saveat_script)s# Wide to long (fast manual melt; equivalent to stats::reshape but avoids its per-call overhead)\n    %(sim_df_name)s <- as.data.frame(%(sim_df_name)s)\n    .sdb_melt_vars <- colnames(%(sim_df_name)s)[colnames(%(sim_df_name)s) != \"time\"]\n    .sdb_melt_n <- nrow(%(sim_df_name)s)\n    %(sim_df_name)s <- data.frame(\n       time = rep(%(sim_df_name)s[[\"time\"]], times = length(.sdb_melt_vars)),\n       variable = rep(.sdb_melt_vars, each = .sdb_melt_n),\n       value = unlist(%(sim_df_name)s[.sdb_melt_vars], use.names = FALSE),\n       stringsAsFactors = FALSE\n     )\nrownames(%(sim_df_name)s) <- NULL",

    # -- compile_run_ode: R saveat interpolation --------------------------------

    saveat_interval_r = "\n# Save at interval\nnew_times = seq(%(start)s, %(stop)s, by = %(save_by_val)s)\n%(sim_df_name)s = %(saveat_func)s(%(sim_df_name)s, 'time', new_times)\n",
    saveat_length_r = "\n# Save a fixed number of evenly-spaced points\nnew_times = seq(%(start)s, %(stop)s, length.out = %(save_length_val)s)\n%(sim_df_name)s = %(saveat_func)s(%(sim_df_name)s, 'time', new_times)\n",
    saveat_length1_r = "\n# Save only stop\nnew_times = c(%(stop)s)\n%(sim_df_name)s = %(saveat_func)s(%(sim_df_name)s, 'time', new_times)\n",
    saveat_explicit_r = "\n# Explicit save times\nnew_times = c(%(save_times_str)s)\n%(sim_df_name)s = %(saveat_func)s(%(sim_df_name)s, 'time', new_times)\n"
  )
}

extract_placeholders <- function(x) {
  unique(sub(
    "%\\(([^)]+)\\)s", "\\1",
    regmatches(x, gregexpr("%\\(([^)]+)\\)s", x))[[1]]
  ))
}

prep_script_template <- function() {
  # Get all templates
  templates <- script_template()
  nms <- names(templates)

  # Extract placeholders for each template
  placeholders <- lapply(templates, extract_placeholders)

  # Already replace placeholders contained in P
  templates <- lapply(nms, function(name) {
    tpl <- templates[[name]]
    replacements <- P[names(P) %in% placeholders[[name]]]
    if (length(replacements) == 0) {
      return(tpl)
    }
    names(replacements) <- paste0("%(", names(replacements), ")s")
    fmt(tpl, replacements)
  })
  names(templates) <- nms

  # Extract placeholders again for each template
  placeholders <- lapply(templates, extract_placeholders)

  # Merge into one list with templates and placeholders
  scripts <- list()
  for (name in names(templates)) {
    scripts[[name]] <- list(
      template = templates[[name]],
      placeholders = placeholders[[name]]
    )
  }
  names(scripts) <- nms

  scripts
}


# ---------------------------------------------------------------------------
# Public interface
# ---------------------------------------------------------------------------

#' Get a filled-in script template
#'
#' @param type Template type, e.g., `"times"`, `"prep"`, `"nonneg_stocks"`.
#' @param language `"R"` or `"Julia"`.
#' @param ... Named values to substitute into the template
#'
#' @returns Character string with placeholders replaced
#' @noRd
fmt_script <- function(type, language, ...) {
  # Get template
  key <- paste0(type, "_", tolower(language))
  scripts <- prep_script_template()
  tpl <- scripts[[key]]
  if (is.null(tpl)) {
    stop(sprintf("No template found for type='%s', language='%s' (key='%s')", type, language, key))
  }

  replacements <- do.call(c, list(...))
  if (length(replacements) == 0) {
    return(tpl[["template"]])
  }

  # Warn if any necessary placeholders are missing
  missing_placeholders <- setdiff(tpl[["placeholders"]], names(replacements))
  if (length(missing_placeholders) > 0) {
    stop(sprintf(
      "Missing placeholders for template type='%s', language='%s': %s",
      type, language,
      paste(missing_placeholders, collapse = ", ")
    ))
  }
  replacements <- replacements[tpl[["placeholders"]]] # only keep needed placeholders

  # Set placeholders with NULL or of length 0 to empty string
  idx <- vapply(replacements, function(x) is.null(x) || length(x) == 0, logical(1))
  replacements[idx] <- ""

  names(replacements) <- paste0("%(", names(replacements), ")s")

  fmt(tpl[["template"]], replacements)
}
