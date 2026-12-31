#' Export a stock-and-flow model
#'
#' Export a model of class [`stockflow`][stockflow] to another format.
#'
#' ## sdbuildR format (`format = "sdbuildR"`)
#' Returns R code that reconstructs the model using sdbuildR functions.
#' When `file = NULL`, returns a character string.
#' When `file` is provided, writes an `.R` file and returns the path invisibly.
#' If `file` has no `.R` extension, one is appended.
#'
#' ## deSolve format (`format = "deSolve"`)
#' Returns a standalone R script using [deSolve::ode()] directly — no sdbuildR
#' dependency required to run the output.
#' When `file = NULL`, returns a character string.
#' When `file` is provided, writes an `.R` file and returns the path invisibly.
#' If `file` has no `.R` extension, one is appended.
#' Requires `sim_settings(language = "R")` (the default).
#'
#' ## LaTeX format (`format = "latex"`)
#' Writes the model as a system of equations, for a paper or its appendix.
#' The result has up to three `align*` environments (which need the LaTeX
#' package amsmath):
#' 1. the rate of change of each stock: its inflows minus its outflows;
#' 2. the equations of the flows and auxiliaries, and the definitions of
#'    custom functions, lookup tables, input signals such as `step()`, and the
#'    sdbuildR functions the equations use, such as `hill()`;
#' 3. the initial value of each stock and the value of each constant.
#'
#' Divisions are written as fractions, powers as superscripts, and random draws
#' as distributions (`runif(1)` as \eqn{\mathcal{U}(0, 1)}{U(0, 1)}).
#' When `file = NULL`, returns a character string; print it with [cat()]. In
#' an R Markdown or Quarto document, `cat()` it in a chunk with
#' `results = "asis"` to show the equations.
#' When `file` is provided, writes a `.tex` file to include in a LaTeX document
#' and returns the path invisibly.
#' If `file` has no `.tex` extension, one is appended.
#'
#' @inheritParams update.stockflow
#' @param format Export format. One of `"sdbuildR"`, `"deSolve"`, or `"latex"`.
#' @param file Output file path, or `NULL` to return the result directly.
#' @param symbols \[latex\] How to write variables. By default a symbol is made
#'   from each name: a single letter stays as it is, the name of a Greek letter
#'   becomes the letter (`beta` is \eqn{\beta}{beta}), a letter followed by a number
#'   or a short suffix gets a subscript (`a0` is \eqn{a_0}{a_0}, `k_in` is
#'   \eqn{k_\mathrm{in}}{k_in}), and other names are written in full (`energy`).
#'   Give a named character vector to choose symbols for some or all
#'   variables, e.g. `symbols = c(energy = "E", demands = "D")`, or `"label"`
#'   to write each variable as its label.
#'
#' @returns For `file = NULL`: a character string containing the exported content.
#' For `file` specified: invisibly returns the file path.
#' @export
#' @concept importExport
#' @seealso [import_insightmaker()], [import_desolve()]
#'
#' @examples
#' sfm <- stockflow("sir")
#'
#' # Get sdbuildR reconstruction code
#' cat(export_model(sfm, format = "sdbuildR"))
#'
#' # Get standalone deSolve script
#' cat(export_model(sfm, format = "deSolve"))
#'
#' # Get the model as LaTeX equations
#' cat(export_model(sfm, format = "latex"))
#'
#' # Choose the symbols
#' cat(export_model(sfm,
#'   format = "latex",
#'   symbols = c(susceptible = "S", infected = "I", recovered = "R")
#' ))
export_model <- function(object,
                         format = c("sdbuildR", "deSolve", "latex"),
                         file = NULL,
                         symbols = NULL) {
  if (missing(object)) {
    missing_arg("object")
  }
  check_stockflow(object)

  format <- match.arg(format, c("sdbuildR", "deSolve", "latex"))

  if (!is.null(symbols) && format != "latex") {
    cli::cli_abort(c(
      "x" = "{.arg symbols} is only used with {.code format = \"latex\"}."
    ))
  }

  switch(format,
    sdbuildR = {
      code <- build_stockflow_code_(object)
      if (is.null(file)) {
        return(code)
      }
      file <- .validate_r_path(file)
      writeLines(code, file)
      invisible(file)
    },
    deSolve = {
      code <- export_desolve_(object)
      if (is.null(file)) {
        return(code)
      }
      file <- .validate_r_path(file)
      writeLines(code, file)
      invisible(file)
    },
    latex = {
      tex <- export_latex_(object, symbols = symbols)
      if (is.null(file)) {
        return(tex)
      }
      if (!grepl("\\.tex$", file, ignore.case = TRUE)) file <- paste0(file, ".tex")
      writeLines(tex, file)
      invisible(file)
    }
  )
}


export_desolve_ <- function(object, call = rlang::caller_env()) {
  if (tolower(object[["sim_settings"]][["language"]]) != "r") {
    cli::cli_abort(c(
      "x" = '{.code format = "deSolve"} requires {.code language = "R"}.',
      "i" = 'Set {.code sim_settings(object, language = "R")} first.'
    ))
  }

  only_stocks <- isTRUE(object[["sim_settings"]][["only_stocks"]])

  # Pre-assemble all static components (times, funcs, static, ordering),
  # then refuse a model that could not run, as simulate() does
  object <- pre_assemble_components(object)
  check_summary_diagnostics(object, call = call)

  # Always compile ODE fresh to respect only_stocks
  object[["assemble"]][["ode"]] <- compile_ode(object, only_stocks = only_stocks)

  run_ode <- compile_run_ode(object, only_stocks = only_stocks)

  seed <- object[["sim_settings"]][["seed"]]
  seed_str <- if (is_defined(seed)) paste0("set.seed(", seed, ")") else ""

  body <- c(
    object[["assemble"]][["times"]],
    object[["assemble"]][["funcs"]],
    object[["assemble"]][["ode"]],
    object[["assemble"]][["static"]][["script"]],
    run_ode
  )

  paste0(c(
    "library(deSolve)",
    seed_str,
    inline_runtime_helpers(paste(body, collapse = "\n")),
    body
  ), collapse = "\n")
}


# The sdbuildR functions generated R code can call: the equation helpers, and
# those the script itself uses. Model variables can't take these names (see
# protected_names in data-raw/internal.R).
runtime_helpers <- c(
  "logit", "expit", "rbool", "rdist", "ramp", "pulse", "step", "seasonal",
  "nonnegative", "rem", "mod", "logistic", "sigmoid", "hill", "ricker",
  "saveat_func", "ode_fixed_step"
)

#' Definitions of the sdbuildR equation helpers a script uses
#'
#' Generated code calls helpers such as `step()`, `pulse()` or `hill()`, which
#' live in the sdbuildR namespace. A standalone script needs their definitions,
#' which are self-contained (see `R/sdbuildR_custom_func.R`).
#'
#' @param script Generated R code.
#' @returns Character string with the definitions, or `""` if none are used.
#' @noRd
inline_runtime_helpers <- function(script) {
  used <- intersect(runtime_helpers, all.names(parse(text = script, keep.source = FALSE)))
  if (length(used) == 0L) {
    return("")
  }
  ns <- asNamespace("sdbuildR")
  defs <- vapply(used, function(nm) {
    fun <- get(nm, envir = ns)
    attr(fun, "srcref") <- NULL
    paste0("`", nm, "` <- ", paste(deparse(fun), collapse = "\n"))
  }, character(1))
  paste0("\n# Helper functions from sdbuildR\n", paste(defs, collapse = "\n\n"), "\n")
}

.fmt_num <- function(x) {
  x <- as.numeric(x)
  if (x == round(x)) as.character(as.integer(x)) else as.character(x)
}


.validate_r_path <- function(path) {
  if (!grepl("\\.R$", path, ignore.case = TRUE)) path <- paste0(path, ".R")
  path
}


build_stockflow_code_ <- function(object, format_with_nse = FALSE) {
  check_stockflow(object)

  # How to emit an NSE argument (variable/function name, cross-reference, or
  # equation): as a bare symbol/expression when format_with_nse is TRUE,
  # otherwise as a quoted string. Both forms are accepted by the building-block
  # helpers (stock(), custom_func(), ...), but quoting is the safer default
  # since it also handles non-syntactic names and equations containing quotes.
  fmt_nse <- function(x) {
    if (format_with_nse) x else encodeString(x, quote = "\"")
  }

  # Simulation specifications — filter out defaults. Use the realised defaults
  # (new_sim_settings()) rather than formals(), since some defaults (central,
  # spread, quantiles) are vector-valued and unevaluated in formals().
  sim_settings_list <- object[["sim_settings"]]
  ss_defaults <- new_sim_settings()

  # Save fields (save_by/save_times/save_length) are stored under their public
  # names but as character strings; emit them as unquoted numbers instead.
  save_args <- list()
  if (!is.null(sim_settings_list[["save_by"]])) {
    save_args[["save_by"]] <- as.numeric(sim_settings_list[["save_by"]])
  } else if (!is.null(sim_settings_list[["save_times"]])) {
    save_args[["save_times"]] <- as.numeric(sim_settings_list[["save_times"]])
  } else if (!is.null(sim_settings_list[["save_length"]])) {
    save_args[["save_length"]] <- as.integer(sim_settings_list[["save_length"]])
  }

  # Drop the (string-valued) save fields before filtering the remaining settings.
  sim_settings_list <- sim_settings_list[
    !names(sim_settings_list) %in% c("save_by", "save_times", "save_length")
  ]

  sim_settings_list <- sim_settings_list[vapply(names(sim_settings_list), function(nm) {
    val <- sim_settings_list[[nm]]
    !nm %in% names(ss_defaults) || !identical(val, ss_defaults[[nm]])
  }, logical(1))]

  # Append the public save arguments (if any) after the default-filtered settings.
  sim_settings_list <- c(sim_settings_list, save_args)

  # Serialize each value to R source, handling character/numeric scalars and
  # vectors (e.g. central = c("mean", "median"), quantiles = c(0.025, 0.975)).
  fmt_setting <- function(z) {
    if (is.character(z)) z <- paste0("\"", z, "\"")
    if (length(z) != 1) paste0("c(", paste0(z, collapse = ", "), ")") else as.character(z)
  }
  sim_settings_list <- lapply(sim_settings_list, fmt_setting)

  # The variables to save have to exist, so these come last
  vars_str <- if (!is.null(sim_settings_list[["vars"]])) {
    paste0(" |>\n\tsim_settings(vars = ", sim_settings_list[["vars"]], ")")
  } else {
    ""
  }
  sim_settings_list[["vars"]] <- NULL

  sim_settings_str <- if (length(sim_settings_list) > 0) {
    paste0(" |>\n\tsim_settings(", paste0(names(sim_settings_list), " = ", unname(sim_settings_list), collapse = ", "), ")")
  } else {
    ""
  }

  # Funcs (custom functions); if format_with_nse is TRUE, name is NSE (bare symbol, no quotes)
  func_df <- get_funcs(object)
  if (nrow(func_df) > 0) {
    func_cols <- intersect(c("name", "eqn", "doc"), names(func_df))
    func_df <- func_df[, func_cols, drop = FALSE]

    cf_defaults <- formals(custom_func)
    cf_defaults <- cf_defaults[!names(cf_defaults) %in% c("object", "name", "label")]

    func_str <- vapply(seq_len(nrow(func_df)), function(i) {
      row <- as.list(func_df[i, , drop = FALSE])
      func_name <- row[["name"]]
      row[["name"]] <- NULL

      # Filter out defaults
      row <- row[vapply(names(row), function(nm) {
        !nm %in% names(cf_defaults) || !identical(row[[nm]], cf_defaults[[nm]])
      }, logical(1))]

      args_str <- vapply(names(row), function(nm) {
        val <- row[[nm]]
        # eqn is NSE in custom_func() — bare expression or quoted string
        if (nm == "eqn") {
          paste0(nm, " = ", fmt_nse(val))
        } else if (!is.character(val)) {
          paste0(nm, " = ", val)
        } else {
          paste0(nm, " = ", encodeString(val, quote = "\""))
        }
      }, character(1))

      paste0("custom_func(", paste(c(fmt_nse(func_name), args_str), collapse = ", "), ")")
    }, character(1)) |>
      paste0(collapse = " |>\n\t")

    func_str <- paste0(" |>\n\t", func_str)
  } else {
    func_str <- ""
  }

  # Meta-information string
  h <- object[["meta"]]
  defaults_meta <- formals(meta)
  defaults_meta <- defaults_meta[!names(defaults_meta) %in%
    c("object", "created", "...")]

  # Find which elements in h are identical to those in defaults_meta
  h <- h[vapply(names(h), function(name) {
    !name %in% names(defaults_meta) || !identical(
      h[[name]],
      defaults_meta[[name]]
    )
  }, logical(1))]

  h <- lapply(h, function(z) {
    if (is.character(z) |
      inherits(z, "POSIXt")) {
      encodeString(as.character(z), quote = "\"")
    } else {
      z
    }
  })

  meta_str <- paste0(
    " |>\n\tmeta(",
    paste0(names(h), " = ", unname(h), collapse = ", "), ")"
  )

  # Variables — use type-specific helpers; name/to/from/source are NSE (bare symbols)
  # if format_with_nse is TRUE;
  # func-type variables are handled above via custom_func(), so exclude them here
  vars_df <- object[["variables"]]
  vars_df <- vars_df[vars_df[["type"]] != "func", , drop = FALSE]

  if (nrow(vars_df) > 0) {
    type_to_func <- c(
      stock = "stock", flow = "flow", constant = "constant",
      aux = "aux", lookup = "lookup"
    )

    # Args emitted unquoted — NSE in the target functions
    # nse_skip: also skip when empty/NA (variable cross-references)
    nse_skip <- c("to", "from", "source")
    # nse_expr: unquoted but filtered by defaults normally (expressions)
    nse_expr <- c("eqn")
    # Args stored as list columns containing numeric vectors
    vec_args <- c("xpts", "ypts")

    # Pre-compute defaults for each helper (exclude object, name, label, vec args)
    helper_defaults_list <- lapply(type_to_func, function(fn) {
      d <- formals(get(fn))
      d[!names(d) %in% c("object", "name", "label", vec_args, "...")]
    })

    keep_prop <- get_building_block_prop()

    var_str <- split(vars_df, seq_len(nrow(vars_df))) |>
      lapply(function(y) {
        z <- as.list(y)
        var_name <- z[["name"]]
        var_type <- z[["type"]]
        func_name <- type_to_func[[var_type]]
        helper_defaults <- helper_defaults_list[[var_type]]

        # Keep only relevant properties for this type, excluding name/type/_julia cols
        type_props <- setdiff(keep_prop[[var_type]], c("name", "type"))
        type_props <- type_props[!grepl("_julia", type_props)]
        z <- z[intersect(type_props, names(z))]

        # Skip label if it equals the variable name (default is label = name)
        if (!is.null(z[["label"]]) && identical(z[["label"]], var_name)) {
          z[["label"]] <- NULL
        }

        # Filter out defaults; skip empty/NA cross-references (nse_skip)
        z <- z[vapply(names(z), function(nm) {
          val <- z[[nm]]
          if (nm %in% vec_args) {
            if (is.list(val)) val <- val[[1]]
            return(length(val) > 0 && !all(is.na(val)))
          }
          if (nm %in% nse_skip) {
            return(!is.null(val) && !identical(val, "") && !is.na(val))
          }
          !nm %in% names(helper_defaults) || !identical(val, helper_defaults[[nm]])
        }, logical(1))]

        # Format each argument value
        args_str <- vapply(names(z), function(nm) {
          val <- z[[nm]]
          if (nm %in% vec_args) {
            if (is.list(val)) val <- val[[1]]
            formatted <- if (length(val) == 1) {
              as.character(val)
            } else {
              paste0("c(", paste(val, collapse = ", "), ")")
            }
            paste0(nm, " = ", formatted)
          } else if (nm %in% nse_expr) {
            # equation: bare expression (NSE) or quoted string
            paste0(nm, " = ", fmt_nse(val))
          } else if (nm %in% nse_skip) {
            # variable cross-reference: bare symbol (NSE) or quoted string
            paste0(nm, " = ", fmt_nse(val))
          } else if (is.character(val)) {
            paste0(nm, " = ", encodeString(val, quote = "\""))
          } else {
            paste0(nm, " = ", val)
          }
        }, character(1))

        paste0(func_name, "(", paste(c(fmt_nse(var_name), args_str), collapse = ", "), ")")
      })
    var_str <- paste0(" |>\n\t", paste0(unlist(var_str), collapse = " |>\n\t"))
  } else {
    var_str <- ""
  }

  script <- sprintf(
    "sfm <-\tstockflow()%s%s%s%s%s", sim_settings_str,
    meta_str, var_str, func_str, vars_str
  )

  paste0(script, "\n")
}
