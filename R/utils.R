#' Normalize a file path with forward slashes
#'
#' Cross-platform tidy path: makes the path absolute and uses forward slashes on
#' all platforms (Windows accepts these everywhere), avoiding mixed separators in
#' constructed paths and user-facing messages. Does not require the path to exist.
#'
#' @param path Character vector of file paths.
#' @returns Normalized path(s) with forward slashes.
#' @noRd
norm_path <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}


#' Remove files if they exist
#'
#' Deletes each path that exists, ignoring those that do not. Used in `on.exit()`
#' handlers to clean up temporary scripts and output files. `paths` may be a nested
#' list (e.g. the Julia ensemble filepath structure); it is flattened first.
#'
#' @param paths Character vector or (nested) list of file paths.
#' @returns Invisibly `NULL`.
#' @noRd
#'
remove_files <- function(paths) {
  for (path in unlist(paths, use.names = FALSE)) {
    if (file.exists(path)) {
      file.remove(path)
    }
  }
  invisible()
}


#' Normalize user-supplied keywords against a synonym table
#'
#' Lowercases and trims each element, then maps recognised synonyms to their
#' canonical spelling so users can pass lenient variants like "medians" or
#' "Means" wherever a fixed set of keywords is expected. Unrecognised values are
#' returned lowercased/trimmed so the caller's own validation reports them.
#'
#' @param x Character vector of user input.
#' @param synonyms Named list mapping each canonical value to a character vector
#'   of accepted alternative spellings (the canonical value is always accepted).
#' @returns Character vector the same length as `x`, canonicalised where possible.
#' @noRd
normalize_synonyms <- function(x, synonyms) {
  x <- trimws(tolower(as.character(x)))
  # Flat lookup mapping every accepted spelling to its canonical value.
  lookup <- unlist(lapply(names(synonyms), function(canon) {
    spellings <- unique(c(canon, synonyms[[canon]]))
    stats::setNames(rep(canon, length(spellings)), spellings)
  }))
  hit <- x %in% names(lookup)
  x[hit] <- unname(lookup[x[hit]])
  x
}

#' Synonym tables for lenient keyword matching
#'
#' Each entry maps a canonical keyword to accepted alternative spellings
#' (typically plurals and common abbreviations). Used by normalize_synonyms().
#' @noRd
central_synonyms <- function() {
  list(
    mean = c("means", "average", "averages", "avg"),
    median = c("medians", "med", "meds"),
    none = c("no", "off", "false")
  )
}

#' @noRd
spread_synonyms <- function() {
  list(
    quantile = c("quantiles", "quant", "quants", "ci"),
    sd = c("sds", "std", "stds", "stdev", "stdevs"),
    range = c("ranges", "minmax", "min_max", "min-max"),
    none = c("no", "off", "false")
  )
}

#' @noRd
.clean_which <- function(which) {
  which <- trimws(tolower(which))
  switch(which,
    sims = ,
    sim = "sims",
    summary = ,
    summ = ,
    sum = "summary",
    cli::cli_abort(c(
      "Invalid {.arg which} value.",
      "x" = "Must be {.code 'summary'} or {.code 'sims'}, not {.val {which}}."
    ))
  )
}

#' @noRd
.clean_which_verify <- function(which) {
  which <- trimws(tolower(which))
  switch(which,
    tests = ,
    test = "tests",
    sims = ,
    sim = "sims",
    cli::cli_abort(c(
      "Invalid {.arg which} value.",
      "x" = "Must be {.code 'tests'} or {.code 'sims'}, not {.val {which}}."
    ))
  )
}

#' Set column names
#' @noRd
set_colnames <- `colnames<-`

#' Set row names
#' @noRd
set_rownames <- `rownames<-`


missing_arg <- function(arg_name) {
  cli::cli_abort(
    "Missing required argument {.arg {arg_name}}."
  )
}


#' Check if user has internet
#'
#' Internal function
#'
#' @returns Logical value
#'
#' @export
#' @concept internal
#' @examples
#' has_internet()
#'
has_internet <- function() {
  suppressWarnings(
    tryCatch(
      {
        con <- url("https://www.r-project.org", open = "rb")
        on.exit(close(con), add = TRUE)
        readBin(con, what = "raw", n = 1L)
        TRUE
      },
      error = function(e) FALSE
    )
  )
}


#' Bind rows
#'
#' @param ... (List of) data frames
#' @param .id ID column
#'
#' @returns Data frame
#' @noRd
bind_rows_ <- function(..., .id = NULL) {
  dfs <- list(...)
  if (length(dfs) == 1 && is.list(dfs[[1]]) && !is.data.frame(dfs[[1]])) {
    dfs <- dfs[[1]]
  }
  # Convert matrices and named vectors to data.frames
  dfs <- lapply(dfs, function(x) {
    if (is.matrix(x)) {
      as.data.frame(x)
    } else if (is.atomic(x) && !is.null(names(x))) {
      # Convert named vector to one-row data frame
      as.data.frame(as.list(x), stringsAsFactors = FALSE)
    } else {
      x
    }
  })
  # Silence warning about empty columns
  result <- withCallingHandlers(
    data.table::rbindlist(dfs,
      fill = TRUE, use.names = TRUE,
      ignore.attr = TRUE, idcol = .id
    ),
    warning = function(w) {
      if (grepl("filled with NA", w$message, fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  as.data.frame(result)
}


#' Return last value
#'
#' Replacement for dplyr::last; convenience function
#'
#' @param x Vector
#' @param n Return last n values
#' @param default Default value to return
#'
#' @returns Last n values
#' @noRd
last <- function(x, n = 1L, default = NULL) {
  len <- length(x)

  if (len == 0L) {
    return(default)
  }

  if (n == 1L) {
    return(x[len])
  }

  if (n > len) {
    return(x)
  }

  x[(len - n + 1L):len]
}


#' Evaluate if x and y are the same within tolerance
#'
#' Replacement of dplyr::near; convenience function
#'
#' @param x First value
#' @param y Second value
#' @param tol Tolerance
#'
#' @returns Logical value
#' @noRd
near <- function(x, y, tol = .Machine$double.eps^0.5) {
  abs(x - y) < tol
}


#' Print a cli h2 header without a blank line below it
#'
#' @param text Header text, may contain glue/cli interpolation
#' @param .envir Environment for interpolation
#' @noRd
cli_h2_tight <- function(text, .envir = parent.frame()) {
  cli::cli_div(theme = list(h2 = list("margin-bottom" = 0)))
  cli::cli_h2(text, .envir = .envir)
  cli::cli_end()
}


#' Near equivalent of purrr::flatten()
#'
#' @param x List
#'
#' @returns List with one level removed
#' @noRd
flatten <- function(x) {
  result <- list()
  for (i in seq_along(x)) {
    elem <- x[[i]]
    outer_name <- names(x)[i]

    # Convert to list
    if (is.list(elem)) {
      elem_list <- elem
    } else {
      elem_list <- list(elem)
      # If element wasn't already a list and has an outer name, use it
      if (!is.null(outer_name) && outer_name != "") {
        names(elem_list) <- outer_name
      }
    }

    result <- c(result, elem_list)
  }
  result
}


#' Near equivalent of purrr::compact()
#'
#' @param x List
#'
#' @returns List with NULL values removed
#' @noRd
compact_ <- function(x) {
  result <- Filter(Negate(function(x) length(x) == 0), Filter(Negate(is.null), x))
  if (length(result) == 0 & inherits(x, "list")) {
    list()
  } else {
    result
  }
}


#' Safely check whether value is defined
#'
#' @param x Value
#'
#' @returns Boolean; whether the value is defined
#' @noRd
is_defined <- function(x) {
  # Safely check whether x is defined
  if (length(x) == 0) {
    return(FALSE)
  } else {
    # if (any(is.na(x))) {
    if (all(is.na(x))) {
      return(FALSE)
    } else {
      return(any(nzchar(x)))
    }
  }
}


str_wrap_ <- function(str, width) {
  str_w <- stringi::stri_wrap(str,
    width = width, indent = 0,
    exdent = 0, whitespace_only = TRUE, simplify = FALSE
  )

  out <- vapply(str_w, stringi::stri_c, collapse = "\n", character(1))
  out
}

title_case_ascii <- function(value) {
  value <- as.character(value)
  out <- value
  idx <- !is.na(value) & nzchar(value)
  out[idx] <- paste0(toupper(substr(value[idx], 1, 1)), substr(value[idx], 2, nchar(value[idx], type = "chars")))
  out
}

#' Ensure length of arg is same as target
#'
#' @param arg Vector
#' @param target Target object to match length of
#' @param arg_name Name of arg (for error messages)
#' @param target_name Name of target (for error messages)
#'
#' @returns arg with same length as target
#' @noRd
#'
ensure_length <- function(arg, target, arg_name = NULL, target_name = NULL) {
  if (length(arg) != 1 && length(arg) != length(target)) {
    if (is.null(arg_name)) {
      arg_name <- rlang::caller_arg(arg)
    }
    if (is.null(target_name)) {
      target_name <- rlang::caller_arg(target)
    }
    arg_val <- paste0(arg, collapse = ", ")
    target_val <- paste0(target, collapse = ", ")

    cli::cli_abort(c(
      "x" = "Invalid length of {.arg {arg_name}}.",
      "i" = "Received length {.val {length(arg)}} for {.arg {arg_name}} and length {.val {length(target)}} for {.arg {target_name}}.",
      ">" = "Length must be either 1 or equal to the length of {.arg {target_name}}."
    ))
  } else if (length(arg) < length(target)) {
    arg <- rep(arg, length.out = length(target)) # Repeat to match the target length
  }
  arg
}


#' Get exported function names from a package
#'
#' @param package package name
#'
#' @returns Vector with names of exported functions
#' @noRd
get_exported_functions <- function(package) {
  # Load the package namespace (does not attach to search path)
  ns <- getNamespace(package)

  # Get all exported objects
  exports <- getNamespaceExports(package)

  # Filter for functions
  functions <- exports[vapply(exports, function(x) {
    is.function(get(x, envir = ns))
  }, logical(1))]

  # Return sorted for consistency
  sort(functions)
}


#' Helper function to clean coding language
#'
#' @param language Language
#'
#' @returns Cleaned language
#' @noRd
#'
clean_language <- function(language) {
  language <- trimws(tolower(language))
  if (!language %in% c("r", "julia", "jl")) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg language} value.",
      "i" = "Received {.val {language}}.",
      ">" = "Use {.code 'Julia'} or {.code 'R'}."
    ))
  } else {
    language <- title_case_ascii(language)
    language <- ifelse(language == "Jl", "Julia", language)
  }

  language
}


#' Clean variable type
#'
#' @inheritParams update.stockflow
#'
#' @returns Cleaned string or vector
#' @noRd
clean_type <- function(type) {
  if (!(all(is.character(type)))) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg type} argument.",
      "i" = "Must be {.cls character}."
    ))
  }

  type <- Filter(nzchar, trimws(tolower(type)))

  # Allow for use of auxiliary instead of aux
  type[type == "auxiliary" | type == "auxiliaries"] <- "aux"

  # Remove trailing s if present
  type <- gsub("s$", "", type)

  # Allow "function" as alias for "func"
  type[type == "function"] <- "func"
  type[type == "custom_func"] <- "func"
  type[type == "custom func"] <- "func"
  type[type == "custom function"] <- "func"

  # Allow "gf" and "graphical function" as aliases for "lookup"
  type[type == "gf" | type == "graphical function"] <- "lookup"

  type
}


#' Clean and normalise a test status vector
#'
#' @param status Character vector supplied by the user.
#' @returns Character vector with canonical values: `"pass"`, `"fail"`, `"error"`, `"skip"`.
#' @noRd
clean_status <- function(status) {
  if (!is.character(status) || length(status) == 0L) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg status} argument.",
      "i" = "Must be a non-empty {.cls character} vector."
    ))
  }

  s <- trimws(tolower(status))

  s[s == "passed"] <- "pass"
  s[s == "failed"] <- "fail"
  s[s == "errors" | s == "errored"] <- "error"
  s[s == "skipped"] <- "skip"

  canonical <- c("pass", "fail", "error", "skip")
  bad <- s[!s %in% canonical]
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg status} value{?s}: {.val {bad}}.",
      ">" = "Must be one or more of {.val {canonical}}."
    ))
  }
  s
}

#' Clean a vars argument
#'
#' Trims whitespace, removes blank strings, and deduplicates a character vector
#' of variable names. Does not validate names against any model.
#'
#' @param vars Character vector of variable names supplied by the user.
#' @returns Cleaned character vector.
#' @noRd
clean_vars <- function(vars) {
  if (!is.character(vars) || length(vars) == 0L) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg vars} argument.",
      "i" = "Must be a non-empty {.cls character} vector."
    ))
  }

  vars <- trimws(vars)
  vars <- vars[nzchar(vars)]
  vars <- unique(vars)

  if (length(vars) == 0L) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg vars} argument.",
      "i" = "Cannot be empty.",
      ">" = "Provide one or more variable names."
    ))
  }

  vars
}


#' Clean variable name(s)
#'
#' Clean variable name(s) to create syntactically valid, unique names for use in R and Julia.
#'
#' @param new Vector of names to transform to valid names
#' @param protected Optional vector of protected names, e.g., existing names in model
#'
#' @returns Vector of cleaned names
#' @export
#' @concept internal
#' @examples
#' sfm <- stockflow("predator_prey")
#' # As the variable name "predator" is already taken, clean_name() will create
#' # a unique name
#' clean_name("predator", as.data.frame(sfm)[["name"]])
#'
clean_name <- function(new, protected = NULL) {
  protected <- c(protected_names, as.character(stats::na.omit(protected)))
  # Syntactically valid R names, with periods replaced because Julia does not
  # allow them in identifiers.
  new <- gsub(".", "_", make.names(trimws(new)), fixed = TRUE)
  # ".a" -> "_a" is not a valid name
  new <- sub("^_", "X_", new)
  # De-duplicate against the protected names and each other; suffixes use "_"
  # (make.unique() also avoids suffixes that are already taken).
  make.unique(c(protected, new), sep = "_")[-seq_along(protected)]
}


#' Abort when `...` contains arguments the function does not use
#'
#' Called at the top of functions that take `...` (S3 methods, wrappers that
#' forward to [sim_settings()]) so that misspelled arguments are not silently
#' swallowed. Unknown names get a "did you mean" hint against `valid`.
#'
#' @param dot_names Names of the arguments in `...` (`...names()` or
#'   `names(list(...))`); `""` or `NA` for unnamed arguments.
#' @param fn Name of the user-facing function, for the message.
#' @param valid Argument names that exist (used for suggestions).
#' @param allowed Names that may legitimately appear in `...`.
#' @param call Execution environment of the user-facing function.
#' @returns `NULL` invisibly; aborts otherwise.
#' @noRd
check_unknown_args <- function(dot_names, fn, valid = character(),
                               allowed = character(),
                               call = rlang::caller_env()) {
  if (length(dot_names) == 0L) {
    return(invisible(NULL))
  }
  dot_names[is.na(dot_names)] <- ""
  bad <- dot_names[!dot_names %in% allowed]
  if (length(bad) == 0L) {
    return(invisible(NULL))
  }

  n_unnamed <- sum(!nzchar(bad))
  named <- bad[nzchar(bad)]
  candidates <- setdiff(unique(c(valid, allowed)), c("...", ""))

  bullets <- character()
  if (length(named) > 0L) {
    noun <- if (length(named) == 1L) "argument" else "arguments"
    bullets <- c(bullets, "x" = cli::format_inline(
      "Unknown {noun} {.arg {named}} passed to {.fn {fn}}."
    ))
    for (nm in named) {
      suggestion <- closest_name(nm, candidates)
      if (!is.null(suggestion)) {
        bullets <- c(bullets, "i" = cli::format_inline(
          "Did you mean {.arg {suggestion}} instead of {.arg {nm}}?"
        ))
      }
    }
  }
  if (n_unnamed > 0L) {
    noun <- if (n_unnamed == 1L) "unnamed argument" else "unnamed arguments"
    bullets <- c(bullets, "x" = cli::format_inline(
      "{n_unnamed} {noun} passed to {.fn {fn}} could not be matched."
    ), "i" = "Did you forget to name an argument?")
  }
  cli::cli_abort(c("Can't use all arguments.", bullets), call = call)
}


#' Closest candidate to a (misspelled) name
#'
#' @param x Single string.
#' @param candidates Character vector to search.
#' @param max_dist Maximum edit distance for a match.
#' @returns The closest candidate, or `NULL` when none is close enough.
#' @noRd
closest_name <- function(x, candidates, max_dist = 2L) {
  if (length(candidates) == 0L) {
    return(NULL)
  }
  # Unique prefix match first (e.g. "col" -> "colors")
  pre <- candidates[startsWith(candidates, x)]
  if (length(pre) == 1L) {
    return(pre)
  }
  d <- utils::adist(tolower(x), tolower(candidates))[1, ]
  best <- which(d == min(d))
  if (min(d) <= max_dist && length(best) == 1L) candidates[best] else NULL
}


#' Get allowed variable types for stockflow model
#'
#' @returns Character vector of allowed type names.
#' @noRd
.stockflow_types <- function() {
  c("stock", "flow", "constant", "aux", "lookup", "func")
}


#' Variable types as words, for messages
#'
#' @param type Character vector of variable types (see `.stockflow_types()`).
#' @returns Character vector, e.g. "auxiliary" for "aux".
#' @noRd
.type_label <- function(type) {
  labels <- c(aux = "auxiliary", func = "custom function")
  out <- unname(labels[type])
  ifelse(is.na(out), type, out)
}


#' Quickly get names of model variables
#'
#' @inheritParams update.stockflow
#'
#' @noRd
#' @returns Vector with names of model variables
get_model_var <- function(object) {
  object[["variables"]][["name"]]
}


#' Names of model variables, for translating equations
#'
#' @inheritParams update.stockflow
#'
#' @noRd
#' @returns get_model_var(), with the names of the custom functions and lookups,
#'   which a call refers to before R's functions, in attribute `functions`.
translation_var_names <- function(object) {
  vars <- object[["variables"]]
  structure(vars[["name"]], functions = vars[["name"]][vars[["type"]] %in% c("func", "lookup")])
}


#' Get func-type variables from model
#'
#' @inheritParams update.stockflow
#' @returns data.frame of func-type variables
#' @noRd
get_funcs <- function(object) {
  object[["variables"]][object[["variables"]][["type"]] == "func", ]
}


#' Create data frame with stock-and-flow model variables, types, and labels
#'
#' @inheritParams update.stockflow
#'
#' @returns data.frame
#' @noRd
#'
get_names <- function(object) {
  # Return variables data frame (already has type, name, label)
  if (nrow(object[["variables"]]) == 0) {
    names_df <- data.frame(
      type = character(0),
      name = character(0),
      label = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    names_df <- object[["variables"]][, c("type", "name", "label")]
  }

  rownames(names_df) <- NULL
  names_df
}


#' Filter a long-format simulation data frame by variable and/or type
#'
#' Shared filtering logic for the `as.data.frame()` methods of simulation,
#' ensemble, and verification results. Operates on a long-format data frame with
#' a variable column (default `"variable"`), mirroring the `vars`/`type`
#' behaviour of [as.data.frame.stockflow()]: `vars` and `type` are mutually
#' exclusive (specifying both warns and ignores `type`), `type` is resolved to
#' variable names via the model, and unknown variables raise an error.
#'
#' @param df Long-format data frame to filter.
#' @param object Stock-and-flow model (the `object` element of the result) used
#'   to map variable types to names.
#' @param vars Character vector of variable names to retain, or `NULL`.
#' @param type Character vector of variable types to retain, or `NULL`.
#' @param var_col Name of the column holding variable names. Defaults to
#'   `"variable"`.
#'
#' @returns The filtered data frame.
#' @noRd
.filter_long_by_vars_type <- function(df, object, vars = NULL, type = NULL,
                                      var_col = "variable") {
  if (is.null(vars) && is.null(type)) {
    return(df)
  }

  # Check for mutually exclusive parameters
  if (!is.null(vars) && !is.null(type)) {
    cli::cli_warn(c("!" = "Both {.arg vars} and {.arg type} specified; ignoring {.arg type} and using {.arg vars} only."))
    type <- NULL
  }

  names_df <- get_names(object)

  # Filter by type: resolve requested types to variable names via the model
  if (!is.null(type)) {
    type <- .validate_type_arg(type, arg_name = "type")
    if (length(type) == 0) {
      cli::cli_abort(c("x" = "At least one {.arg type} must be specified"))
    }
    keep <- names_df[names_df[["type"]] %in% type, "name"]
    df <- df[df[[var_col]] %in% keep, , drop = FALSE]
  }

  # Filter by vars: validate, then distinguish typos (not in the model) from
  # variables that exist in the model but were not saved in the output.
  if (!is.null(vars)) {
    vars <- .validate_name_arg(vars, arg_name = "vars")
    vars <- Filter(nzchar, unique(vars))
    if (length(vars) == 0) {
      cli::cli_abort(c("x" = "At least one {.arg vars} must be specified"))
    }

    # Variables absent from the model are typos
    validate_vars_in_model(vars, names_df, NULL, context = "model")

    # Variables that exist in the model but are missing from the saved output
    not_saved <- setdiff(vars, df[[var_col]])
    if (length(not_saved) > 0) {
      vars_not_saved(not_saved, names_df, arg = "vars", action = "abort")
    }

    df <- df[df[[var_col]] %in% vars, , drop = FALSE]
  }

  rownames(df) <- NULL
  df
}


#' Inform the user that requested variables were not saved in the output
#'
#' Produces a single, consistent, actionable message used across the package
#' (e.g. by the [as.data.frame()] methods and the plotting functions) when a
#' user requests a variable that exists in the model but is absent from the
#' saved simulation output. Constants are called out separately, as they are
#' never part of the time-series output regardless of `only_stocks`.
#'
#' @param vars Character vector of model variables missing from the output.
#' @param names_df Optional data frame with `type`/`name` columns, used to tailor
#'   the guidance when all the missing variables are constants.
#' @param arg Offending argument name for the message (e.g. `"name"`, `"vars"`).
#' @param action Either `"abort"` (default) to raise an error or `"warn"` to
#'   emit a warning and let the caller continue with the available variables.
#' @param call Calling environment for error attribution.
#'
#' @returns Invoked for its side effect (error or warning); returns nothing.
#' @noRd
vars_not_saved <- function(vars, names_df = NULL, arg = "vars",
                           action = c("abort", "warn"),
                           call = rlang::caller_env()) {
  action <- match.arg(action)

  # Constants (and lookups) are never written to the time-series output, so
  # only_stocks = FALSE would not help; give them tailored guidance.
  all_constants <- FALSE
  if (!is.null(names_df) && "type" %in% names(names_df) && length(vars) > 0) {
    types <- names_df[match(vars, names_df[["name"]]), "type"]
    all_constants <- all(!is.na(types) & types %in% c("constant", "lookup"))
  }

  lead <- if (action == "warn") {
    "Ignoring {.arg {arg}} {cli::qty(length(vars))}{?value/values} {.val {vars}}: {cli::qty(length(vars))}{?it exists/they exist} in the model but {cli::qty(length(vars))}{?was/were} not saved in the output."
  } else {
    "{cli::qty(length(vars))}{?Variable/Variables} {.val {vars}} {cli::qty(length(vars))}{?exists/exist} in the model but {cli::qty(length(vars))}{?was/were} not saved in the output."
  }

  remedy <- if (all_constants) {
    "Constants are not part of the time-series output; inspect them on the model with {.code as.data.frame(model)}."
  } else {
    "Re-run with {.code only_stocks = FALSE} to save all variables, or set {.arg vars} in {.fn sim_settings} to save specific ones."
  }

  if (action == "warn") {
    cli::cli_warn(c("!" = lead, ">" = remedy))
  } else {
    cli::cli_abort(c(lead, ">" = remedy), call = call)
  }
}


#' Validate vars argument for simulation output selection
#'
#' @inheritParams update.stockflow
#' @param vars Character vector of variable names to save.
#'
#' @returns Cleaned character vector of unique variable names.
#' @noRd
validate_sim_vars <- function(object, vars) {
  if (is.null(vars)) {
    return(NULL)
  }

  if (is.character(vars)) {
    trimmed_vars <- trimws(vars)
    if (length(trimmed_vars) == 0L || all(!is.na(trimmed_vars) & !nzchar(trimmed_vars))) {
      return(NULL)
    }
  }

  vars <- clean_vars(vars)

  # Check that all vars are in model variables
  model_vars <- get_model_var(object)
  invalid_vars <- setdiff(vars, model_vars)
  if (length(invalid_vars) > 0) {
    cli::cli_abort(c(
      "x" = "Invalid variable name{?s} in {.arg vars}: {.val {invalid_vars}}.",
      "i" = "The following variable names are not in the model: {.val {invalid_vars}}.",
      ">" = "Available variable names are: {.val {model_vars}}."
    ))
  }

  vars
}


#' Resolve simulation output variable settings
#'
#' If `vars` is supplied, it overrides `only_stocks`: stock-only output remains
#' TRUE only when all requested variables are stocks.
#'
#' @inheritParams update.stockflow
#' @param only_stocks Logical stock-only output setting.
#' @param vars Character vector of variable names, or NULL.
#'
#' @returns List with validated `vars` and resolved `only_stocks`.
#' @noRd
resolve_sim_output_args <- function(object, only_stocks, vars) {
  if (is.null(vars)) {
    return(list(only_stocks = only_stocks, vars = NULL))
  }

  vars <- validate_sim_vars(object, vars)
  stock_names <- get_variables_by_type(object, "stock")[["name"]]

  list(
    only_stocks = all(vars %in% stock_names),
    vars = vars
  )
}


#' Filter long simulation data frame by selected variables
#'
#' @param df Data frame with a "variable" column.
#' @param vars Character vector of variable names, or NULL.
#'
#' @returns Filtered data frame.
#' @noRd
filter_sim_df_vars <- function(df, vars) {
  if (is.null(vars) || nrow(df) == 0 || !"variable" %in% names(df)) {
    return(df)
  }

  df[df[["variable"]] %in% vars, , drop = FALSE]
}


#' Extract variables of a specific type from the flat variables data frame
#'
#' @param object A stock-and-flow model
#' @param type Type of variable to extract (e.g., "stock", "flow", "aux", "constant", "lookup")
#'
#' @returns data.frame of variables of the specified type
#' @noRd
get_variables_by_type <- function(object, type) {
  object[["variables"]][object[["variables"]][["type"]] == type, ]
}


#' Write a number as code that R and Julia both read, with all its digits
#'
#' Always with a decimal point or an exponent, as Julia takes a number without them for
#' an integer, which can raise an InexactError in numeric code.
#'
#' @param x Number.
#'
#' @returns String, e.g. "5.0", "0.1" or "1e-20".
#' @noRd
number_to_code <- function(x) {
  # Scientific notation only for numbers with many zeros
  code <- format(x, digits = 15L, scientific = 15L)
  if (as.numeric(code) != x) code <- format(x, digits = 17L, scientific = 15L)
  if (grepl("[.e]", code)) code else paste0(code, ".0")
}


#' String formatting with named placeholders
#'
#' @param template Character string
#' @param replacements Named list or character vector of replacements
#' @param fixed Logical, whether to use fixed string matching. Passed to gsub().
#'
#' @returns Character string with placeholders replaced
#' @noRd
fmt <- function(template, replacements, fixed = TRUE) {
  Reduce(
    function(x, i) gsub(names(replacements)[i], replacements[i], x, fixed = fixed),
    seq_along(replacements),
    init = template
  )
}


# ==============================================================================
# INDEX VALIDATION HELPERS (shared by verify and ensemble methods)
# ==============================================================================

#' Validate condition indices
#' @noRd
.check_condition_index <- function(condition, n_conditions) {
  if (length(condition) == 0) {
    cli::cli_abort(c(
      "x" = "Empty {.arg condition} vector.",
      ">" = "Provide at least one condition index."
    ))
  }
  if (!is.numeric(condition)) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg condition} type.",
      "i" = "Got: {.cls {typeof(condition)}}.",
      ">" = "The {.arg condition} argument must be {.cls numeric}."
    ))
  }
  if (any(condition < 1 | condition > n_conditions)) {
    if (n_conditions == 1L) {
      cli::cli_abort(c(
        "x" = "Invalid {.arg condition} index.",
        "i" = "There is only one condition.",
        ">" = "Set {.code condition = 1}."
      ))
    } else {
      cli::cli_abort(c(
        "x" = "Invalid {.arg condition} indices.",
        ">" = "Must be integers between {.val {1}} and {.val {as.numeric(n_conditions)}}."
      ))
    }
  }
  invisible(TRUE)
}


#' Validate simulation indices
#' @noRd
.check_sim_index <- function(sim, n) {
  if (length(sim) == 0) {
    cli::cli_abort(c(
      "x" = "Empty {.arg sim} vector.",
      ">" = "Provide at least one simulation index."
    ))
  }
  if (!is.numeric(sim)) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg sim} type.",
      "i" = "Got: {.cls {typeof(sim)}}.",
      ">" = "The {.arg sim} argument must be {.cls numeric}."
    ))
  }
  if (any(sim < 1 | sim > n)) {
    if (n == 1L) {
      cli::cli_abort(c(
        "x" = "Invalid {.arg sim} index.",
        "i" = "There is only one simulation.",
        ">" = "Set {.code sim = 1}."
      ))
    } else {
      cli::cli_abort(c(
        "x" = "Invalid {.arg sim} indices.",
        ">" = "Must be integers between {.val {1}} and {.val {as.numeric(n)}}."
      ))
    }
  }
  invisible(TRUE)
}


#' @noRd
.check_test_index <- function(test, n_tests) {
  if (length(test) == 0) {
    cli::cli_abort(c(
      "x" = "Empty {.arg test} vector.",
      ">" = "Provide at least one test number."
    ))
  }
  if (!is.numeric(test)) {
    cli::cli_abort(c(
      "x" = "Invalid {.arg test} type.",
      "i" = "Got: {.cls {typeof(test)}}.",
      ">" = "The {.arg test} argument must be {.cls numeric}."
    ))
  }
  if (any(test < 1 | test > n_tests)) {
    if (n_tests == 1L) {
      cli::cli_abort(c(
        "x" = "Invalid {.arg test} index.",
        "i" = "There is only one test.",
        ">" = "Set {.code test = 1}."
      ))
    } else {
      cli::cli_abort(c(
        "x" = "Invalid {.arg test} indices.",
        ">" = "Must be integers between {.val {1}} and {.val {as.numeric(n_tests)}}."
      ))
    }
  }
  invisible(TRUE)
}
