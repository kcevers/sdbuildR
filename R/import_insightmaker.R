#' Run an import step, re-raising failures with contextual guidance
#'
#' Wraps an import stage in a `tryCatch` that, on error, aborts with a friendly
#' message explaining which stage failed plus the original error. Collapses the
#' repeated `tryCatch(..., error = cli_abort(...))` blocks in
#' [import_insightmaker()].
#'
#' @param expr Expression to evaluate (lazily; errors are caught).
#' @param x Headline (`"x"`) bullet describing the failure.
#' @param i Optional hint (`"i"`) bullet.
#' @param error_as Name of the bullet (`">"` or `"i"`) under which the original
#'   error message is shown.
#' @returns The value of `expr` on success; otherwise aborts.
#' @noRd
#'
.import_step <- function(expr, x, i = NULL, error_as = c(">", "i")) {
  error_as <- match.arg(error_as)
  tryCatch(
    expr,
    error = function(e) {
      bullets <- c("x" = x)
      if (!is.null(i)) bullets <- c(bullets, "i" = i)
      bullets <- c(bullets, stats::setNames("Original error: {conditionMessage(e)}", error_as))
      cli::cli_abort(bullets, call = NULL)
    }
  )
}


#' Attach raw source information to an import context
#'
#' @param ctx Import context.
#' @param read_file Raw parsed source model.
#' @param url URL argument value.
#' @param file File argument value.
#' @param url_spec Logical; whether `url` was supplied.
#' @param file_spec Logical; whether file was supplied.
#'
#' @returns Updated import context.
#' @noRd
attach_import_source <- function(ctx, read_file, url, file, url_spec, file_spec) {
  ctx$raw_model <- read_file
  ctx$file_path <- if (file_spec && !is.null(file)) file else NULL
  ctx$url <- if (url_spec && !is.null(url)) url else NULL

  if (url_spec) {
    ctx$object[["meta"]][["URL"]] <- url
  }

  ctx
}


#' Convert imported Insight Maker temporary fields to model-ready equations
#'
#' @param object Stock-and-flow object from the import context.
#' @inheritParams import_insightmaker
#'
#' @returns Converted stock-and-flow object.
#' @noRd
convert_imported_IM_object <- function(object, keep_nonnegative_flow, keep_nonnegative_stock) {
  object <- .import_step(
    check_nonnegativity(object, keep_nonnegative_flow, keep_nonnegative_stock),
    x = "Failed to check non-negativity constraints.",
    i = "Review your keep_nonnegative_flow and keep_nonnegative_stock settings."
  )

  if (P[["debug"]]) {
    cli::cli_inform(c("i" = "Converting macros"))
  }

  object <- .import_step(
    convert_macros_IM_wrapper(object),
    x = "Failed to convert macros from Insight Maker format.",
    i = "Check for unsupported macro syntax or functions."
  )

  if (P[["debug"]]) {
    cli::cli_inform(c("i" = "Converting equations"))
  }

  object <- .import_step(
    convert_equations_IM_wrapper(object),
    x = "Failed to convert equations from Insight Maker format.",
    i = "Check for unsupported functions or syntax in your model equations."
  )

  object <- .import_step(
    remove_brackets_from_names(object),
    x = "Failed to clean variable names.",
    error_as = "i"
  )

  object <- .import_step(
    split_aux_wrapper(object),
    x = "Failed to split auxiliary variables into constants and auxiliaries.",
    error_as = "i"
  )

  object
}


#' Finalize an imported Insight Maker object
#'
#' @param ctx Import context.
#' @param object Converted stock-and-flow object.
#' @inheritParams import_insightmaker
#'
#' @returns Final validated stock-and-flow object.
#' @noRd
finalize_imported_IM_object <- function(ctx, object, keep_nonnegative_flow, keep_nonnegative_stock) {
  object <- prep_equations_variables(object)
  object <- prep_stock_change(object)
  object <- sim_settings(object,
    keep_nonnegative_flow = keep_nonnegative_flow,
    keep_nonnegative_stock = keep_nonnegative_stock
  )

  allowed_cols <- colnames(empty_variables())
  object[["variables"]] <- object[["variables"]][, colnames(object[["variables"]]) %in% allowed_cols]

  ctx$object <- object
  object[["import_metadata"]] <- ctx_build_import_metadata(ctx)

  object <- sanitize_stockflow(object)
  validate_stockflow(object)

  object
}


#' Import Insight Maker model
#'
#' Import a stock-and-flow model from [Insight Maker](https://insightmaker.com/). Models may be your own or another user's. Importing causal loop diagrams or agent-based models is not supported.
#'
#' Insight Maker models can be imported using a URL, Insight Maker file, or ModelJSON file. Ensure the URL refers to a public (not private) model. To download a model file from Insight Maker, first clone the model if it is not your own. Then, go to "Share" (top right), "Export", and "Download Insight Maker file" or "ModelJSON File".
#'
#' @param url URL to Insight Maker model. Character.
#' @param file File path to Insight Maker model. Only used if url is not specified. Needs to be a character with suffix .InsightMaker or .json.
#' @param keep_nonnegative_flow If TRUE, keeps original non-negativity setting of flows. Defaults to TRUE.
#' @param keep_nonnegative_stock If TRUE, keeps original non-negativity setting of stocks. Defaults to FALSE.
#'
#' @returns A stock-and-flow model object of class [`stockflow`][stockflow].
#' @export
#' @concept importExport
#' @seealso [update()], [stockflow()]
#'
#' @examplesIf has_internet() && Sys.getenv("NOT_CRAN") == "true"
#' # Load a model from Insight Maker
#' sfm <- import_insightmaker(
#'   url =
#'     "https://insightmaker.com/insight/43tz1nvUgbIiIOGSGtzIzj/Romeo-Juliet"
#' )
#' plot(sfm)
#'
#' \dontshow{
#' sfm <- sim_settings(sfm, save_by = .5)
#' }
#'
#' # Simulate the model
#' sim <- simulate(sfm)
#' plot(sim)
#'
import_insightmaker <- function(url,
                                file,
                                keep_nonnegative_flow = TRUE,
                                keep_nonnegative_stock = FALSE) {
  url_spec <- !missing(url)
  file_spec <- !missing(file)

  if (P[["debug"]]) {
    cli::cli_inform(c("i" = "url: {url}"))
    cli::cli_inform(c("i" = "file: {file}"))
  }

  # Get Insight Maker model
  out <- get_insightmaker_model(url, file)
  read_file <- out[["read_file"]]
  ext <- out[["ext"]]

  # Parse model into import context
  # file_to_stockflow() returns a context with:
  # - ctx$object: object with sim_settings, meta, and variables added (no Julia conversion yet)
  # - ctx$variables: original variable list (for reference)
  # - ctx$original_variables: data frame for import_metadata
  # - ctx$original_macros: data frame for import_metadata
  # - ctx$vendor_meta: meta info for import_metadata
  ctx <- .import_step(
    file_to_stockflow(read_file, ext),
    x = "Failed to convert Insight Maker model structure.",
    i = "Check for unsupported Insight Maker syntax or model structure."
  )

  ctx <- attach_import_source(ctx, read_file, url, file, url_spec, file_spec)

  # Extract object for convenience (conversion functions work on object)
  object <- ctx$object

  object <- convert_imported_IM_object(object, keep_nonnegative_flow, keep_nonnegative_stock)
  object <- finalize_imported_IM_object(ctx, object, keep_nonnegative_flow, keep_nonnegative_stock)
  object
}


# ===== Import context =====
# The import pipeline keeps intermediate state (variables being converted) in a
# context, apart from the model being built, so conversions happen in the right
# order. Variables carry temporary Insight Maker columns (eqn_insightmaker,
# name_insightmaker, id_insightmaker) until conversion is done.


#' Create a new import conversion context
#'
#' Creates a context object for managing the import conversion pipeline.
#' The context holds intermediate data while components are progressively
#' moved to the object as they become ready.
#'
#' @param vendor Character. The source vendor (e.g., "insightmaker", "stella", "vensim").
#'
#' @returns A list with class "stockflow_import_context"
#' @noRd
#'
create_import_context <- function(vendor) {
  ctx <- list(
    # The object being built - components added progressively as they become ready
    object = new_stockflow(),

    # Vendor identification
    vendor = vendor,

    # Source information (populated by caller)
    file_path = NULL,
    url = NULL,

    # Raw model before any transformations (for import_metadata)
    raw_model = NULL,

    # Vendor-specific meta info (for import_metadata)
    vendor_meta = list(),

    # Variables in intermediate state (not yet ready for object)
    # This is a list of variable specs, NOT yet a data frame
    # Each element has: name, type, eqn, etc.
    variables = list(),

    # Original variable info (for import_metadata, captured before transformations)
    original_variables = NULL,

    # Macros in intermediate state (raw text, not yet parsed)
    macros_raw = "",

    # Original macro info (for import_metadata)
    original_macros = NULL,

    # Settings from the source model
    settings = list(),

    # Header info from the source model
    meta = list()
  )

  class(ctx) <- c("stockflow_import_context", "list")
  ctx
}


#' Add meta to context's object
#'
#' Once meta info is parsed, add it to the sfm.
#'
#' @param ctx Import context
#' @param meta List with name, author, caption, etc.
#'
#' @returns Updated context
#' @noRd
#'
ctx_add_meta <- function(ctx, meta) {
  if (!is.null(meta) && length(meta) > 0) {
    ctx$object[["meta"]] <- utils::modifyList(ctx$object[["meta"]], meta)
  }
  ctx
}


#' Store original variable info for import_metadata
#'
#' Captures the original variable information before any transformations.
#' This should be called right after parsing, before any equation conversion.
#'
#' @param ctx Import context
#'
#' @returns Updated context with original_variables populated
#' @noRd
#'
ctx_capture_original_variables <- function(ctx) {
  if (length(ctx$variables) > 0) {
    ctx$original_variables <- data.frame(
      name = vapply(ctx$variables, function(x) x[["name"]] %||% NA_character_, character(1)),
      original_id = vapply(ctx$variables, function(x) x[["id_insightmaker"]] %||% NA_character_, character(1)),
      original_name = vapply(ctx$variables, function(x) x[["name_insightmaker"]] %||% x[["name"]] %||% NA_character_, character(1)),
      original_eqn = vapply(ctx$variables, function(x) x[["eqn_insightmaker"]] %||% x[["eqn"]] %||% NA_character_, character(1)),
      stringsAsFactors = FALSE
    )
  } else {
    ctx$original_variables <- data.frame(
      name = character(0),
      original_id = character(0),
      original_name = character(0),
      original_eqn = character(0),
      stringsAsFactors = FALSE
    )
  }
  ctx
}


#' Store original macro info for import_metadata
#'
#' Captures the original macro information before any transformations.
#'
#' @param ctx Import context
#'
#' @returns Updated context with original_macros populated
#' @noRd
#'
ctx_capture_original_macros <- function(ctx) {
  if (nzchar(ctx$macros_raw)) {
    ctx$original_macros <- data.frame(
      name = "macros", # placeholder, actual parsing happens during conversion
      original_name = "macros",
      original_eqn = ctx$macros_raw,
      stringsAsFactors = FALSE
    )
  } else {
    ctx$original_macros <- data.frame(
      name = character(0),
      original_name = character(0),
      original_eqn = character(0),
      stringsAsFactors = FALSE
    )
  }
  ctx
}


#' Move variables from context to object (raw, no Julia conversion)
#'
#' Adds variables to the object WITHOUT Julia conversion. This is used by import
#' pipelines where equations need further conversion before Julia translation.
#'
#' The temporary Insight Maker columns (eqn_insightmaker, name_insightmaker,
#' id_insightmaker) are added to object$variables here, and dropped again by
#' finalize_imported_IM_object() once conversion is done.
#'
#' Uses get_variable_row() internally.
#'
#' @param ctx Import context
#'
#' @returns Updated context with variables added to object
#' @noRd
#'
ctx_add_variables <- function(ctx) {
  if (length(ctx$variables) == 0) {
    return(ctx)
  }

  # Columns of the model's variable table, which get_variable_row() fills
  valid_params <- colnames(empty_variables())

  # Temporary columns, added to each row by hand
  temp_cols <- c("eqn_insightmaker", "name_insightmaker", "id_insightmaker")

  # Add temporary columns to object$variables if they don't exist yet
  for (col in temp_cols) {
    if (!col %in% colnames(ctx$object[["variables"]])) {
      ctx$object[["variables"]][[col]] <- rep(NA_character_, nrow(ctx$object[["variables"]]))
    }
  }

  for (elem in ctx$variables) {
    # Copy eqn_insightmaker to eqn if it exists
    if (!is.null(elem[["eqn_insightmaker"]])) {
      elem[["eqn"]] <- elem[["eqn_insightmaker"]]
    }

    # Filter elem to only include columns of the variable table
    elem_for_add <- elem[names(elem) %in% valid_params]

    row <- do.call(get_variable_row, elem_for_add)

    # Add temporary columns to the row
    for (col in temp_cols) {
      if (col %in% names(elem)) {
        row[[col]] <- elem[[col]]
      } else {
        row[[col]] <- NA
      }
    }

    ctx$object[["variables"]] <- bind_rows_(ctx$object[["variables"]], row)
  }

  ctx
}


#' Build import_metadata from context
#'
#' Creates the import_metadata structure from information gathered in the context.
#'
#' @param ctx Import context
#'
#' @returns import_metadata list structure
#' @noRd
#'
ctx_build_import_metadata <- function(ctx) {
  create_import_metadata(
    vendor = ctx$vendor,
    file_path = ctx$file_path,
    url = ctx$url,
    raw_model = ctx$raw_model,
    vendor_meta = ctx$vendor_meta,
    original_variables = ctx$original_variables,
    original_macros = ctx$original_macros
  )
}
