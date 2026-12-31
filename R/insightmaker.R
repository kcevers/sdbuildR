# ==============================================================================
# Insight Maker importer
# ==============================================================================
# Everything that sdbuildR knows about Insight Maker is in the files that start with
# insightmaker:
#
#   insightmaker.R             the exported functions, and building the model
#   insightmaker_read.R        step 1: a file or URL to one plain list
#   insightmaker_parse.R       step 2: the text of an equation to a tree
#   insightmaker_translate.R   step 3: that tree to R code
#   insightmaker_functions.R   the functions of Insight Maker and their R versions
#
# The importer only uses the exported functions of sdbuildR, as another package would,
# and nothing else in sdbuildR uses the importer. test-insightmaker-boundary.R checks
# both. Its internal functions start with im_, so that they cannot be confused with
# others. xml2 is only needed here, and is therefore a suggested package.


#' Import Insight Maker model
#'
#' Import a stock-and-flow model from [Insight Maker](https://insightmaker.com/). Models may be your own or another user's. Importing causal loop diagrams or agent-based models is not supported.
#'
#' Insight Maker models can be imported using a URL, Insight Maker file, or ModelJSON file. Ensure the URL refers to a public (not private) model. To download a model file from Insight Maker, first clone the model if it is not your own. Then, go to "Share" (top right), "Export", and "Download Insight Maker file" or "ModelJSON File".
#'
#' The name of each variable in Insight Maker becomes its label. If a variable has a slider in Insight Maker, the range of the slider is added to its `doc`.
#'
#' The equations are translated to R. What cannot be translated is reported in a warning, and the rest of the model is still imported:
#' * Functions that sdbuildR does not have, such as `Delay()` and `PastMean()`, stay in the equation. Replace them with [update()] before simulating the model.
#' * `Smooth()`, `SmoothN()`, `Delay1()`, `Delay3()` and `DelayN()` become stocks and flows, as in Insight Maker itself. The simulation output leaves these out. Use `sim_settings(sfm, vars = NULL)` to see all stocks.
#' * sdbuildR does not have units. Times in another unit than that of the simulation are converted, such that `{6 Months}` is 0.5 in a model in years. Other units are left out. If the model needs Insight Maker to convert its units, such as from watts to joules per year, add this to the equations.
#' * Flows that cannot be negative in Insight Maker get [nonnegative()] around their equation. sdbuildR does not keep stocks from going below zero. A message names the stocks this concerns, and [nonnegative()] explains how to limit their outflows.
#'
#' Importing from a URL or .InsightMaker file requires the package xml2.
#'
#' @param url URL to Insight Maker model. Character.
#' @param file File path to Insight Maker model. Only used if url is not specified. Needs to be a character with suffix .InsightMaker or .json.
#'
#' @returns A stock-and-flow model object of class [`stockflow`][stockflow].
#' @export
#' @concept importExport
#' @seealso [update()], [stockflow()]
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE) && has_internet() && Sys.getenv("NOT_CRAN") == "true"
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
import_insightmaker <- function(url, file) {
  model <- im_read(url, file)
  translated <- im_translate(model)
  elements <- model$elements

  about <- Filter(length, c(model$meta, URL = if (!missing(url)) url))
  object <- do.call(meta, c(list(stockflow()), about))
  object <- do.call(sim_settings, c(list(object), im_settings(model$settings), seed = translated$seed))
  object <- update(object, df = translated$variables)

  # Leave the stocks that were added for delays out of the output
  is_delay <- translated$problems$kind == "delay"
  stocks <- translated$names[elements$type == "stock"]
  if (any(is_delay) && length(stocks) > 0L) {
    object <- sim_settings(object, vars = stocks)
    cli::cli_inform(c(
      "i" = "Added stocks and flows for the delays in {.code {translated$problems$name[is_delay]}}. The simulation output leaves them out.",
      ">" = "To see all stocks, use {.code sim_settings(sfm, vars = NULL)}."
    ))
  }

  # The original model, as text so that it is kept when the model is saved to a file
  object[["import_metadata"]] <- list(
    vendor = "insightmaker",
    file_path = if (!missing(file)) file,
    url = if (!missing(url)) url,
    import_time = Sys.time(),
    raw_model = model$raw,
    vendor_meta = about[startsWith(names(about), "insightmaker_")],
    original_variables = data.frame(
      name = translated$names, original_id = elements$id,
      original_name = elements$name, original_eqn = elements$eqn
    ),
    original_macros = model$macros %||% ""
  )

  if (any(elements$conveyor)) {
    cli::cli_warn("sdbuildR does not have conveyors. These are regular stocks now: {.val {translated$names[elements$conveyor]}}.")
  }
  limited <- translated$names[elements$type == "stock" & elements$non_negative]
  if (length(limited) > 0L) {
    cli::cli_inform(c(
      "i" = "Insight Maker keeps these stocks from going below zero, which sdbuildR does not: {.val {limited}}.",
      ">" = "If they do, limit their outflows, such as {.code min(outflow, stock / dt)}. See {.fn nonnegative}."
    ))
  }
  if (any(elements$has_limits)) {
    cli::cli_inform(c(
      "i" = "sdbuildR does not have a minimum or maximum for variables. These had one: {.val {translated$names[elements$has_limits]}}.",
      ">" = "To check the values of a simulation, use {.fn unit_test}."
    ))
  }
  if (length(model$actions) > 0L) {
    cli::cli_warn("sdbuildR does not have actions. These were not imported: {.val {model$actions}}.")
  }
  im_report(translated$problems)
  object
}


# The simulation settings as the arguments of sim_settings()
im_settings <- function(settings) {
  start <- im_number(settings$start)
  dt <- im_number(settings$dt)
  method <- if (tolower(settings$algorithm) == "rk4") "rk4" else "euler"
  if (method == "rk4" && dt >= 1) {
    cli::cli_inform(c(
      "i" = "The timestep {.code dt = {dt}} is too large for the solver {.val rk4}. Setting {.code dt = 0.1}."
    ))
    dt <- 0.1
  }
  list(
    method = method, start = start, stop = start + im_number(settings$length), dt = dt,
    time_units = paste0(sub("s$", "", tolower(settings$time_units)), "s")
  )
}


#' Tell the user what was not imported as it was
#'
#' @param problems Data frame from `im_translate()`, with a row for each problem.
#' @returns `NULL`; called for its warnings and messages.
#' @noRd
im_report <- function(problems) {
  # "`Delay1()` in `Sales` and `Orders`"
  in_variables <- function(kind) {
    problem <- problems[problems$kind == kind, ]
    vapply(split(problem$variable, factor(problem$name, unique(problem$name))), function(variables) {
      cli::format_inline("in {.code {unique(variables)}}")
    }, "")
  }
  bullets <- function(names, details) stats::setNames(paste(names, details), rep("*", length(names)))
  warn <- function(kind, title, lines, advice = NULL) {
    if (any(problems$kind == kind)) {
      cli::cli_warn(c(title, gsub("}", "}}", gsub("{", "{{", lines, fixed = TRUE), fixed = TRUE), ">" = advice))
    }
  }

  unsupported <- in_variables("function")
  warn("function", "sdbuildR does not have these functions of Insight Maker:",
    bullets(paste0(names(unsupported), "()"), unsupported),
    advice = "Change these equations with {.fn update} before simulating the model."
  )
  unreadable <- problems[problems$kind == "equation", ]
  warn("equation", "These equations could not be translated:",
    bullets(paste0(unreadable$variable, ":"), unreadable$detail),
    advice = "Give these variables an equation with {.fn update} before simulating the model. The original is in their {.code doc}."
  )
  unknown <- in_variables("name")
  warn("name", "These names are used in equations, but do not exist in the model:", bullets(names(unknown), unknown))
  macros <- problems$detail[problems$kind == "macros"]
  warn("macros", "Part of the macros was not imported:", bullets(macros, ""))
  converted <- in_variables("converted units")
  warn("converted units", "Insight Maker converts the units of these variables, which sdbuildR does not:",
    bullets(names(converted), converted),
    advice = "Add the conversion to the equations to get the same values as in Insight Maker."
  )
  units <- unique(problems$name[problems$kind == "units"])
  if (length(units) > 0L) {
    cli::cli_inform(c(
      "i" = "Units are left out of the equations, because sdbuildR does not have units: {.val {units}}.",
      ">" = "If the model needs Insight Maker to convert units, such as from watts to joules per year, add this to the equations."
    ))
  }
}


#' Extract Insight Maker model from URL
#'
#' Create XML string from Insight Maker URL. This function is for internal use; use `import_insightmaker()` to import an Insight Maker model.
#'
#' @param url String with URL to an Insight Maker model
#' @param file If specified, file path to save Insight Maker model to. If NULL, do not save model.
#'
#' @returns XML string with Insight Maker model
#' @seealso [import_insightmaker()]
#' @export
#' @concept importExport
#' @examplesIf requireNamespace("xml2", quietly = TRUE) && has_internet()
#' url <- "https://insightmaker.com/insight/43tz1nvUgbIiIOGSGtzIzj/Romeo-Juliet"
#' xml <- url_to_insightmaker(url)
#'
#' # Save model to file
#' file <- tempfile(fileext = ".InsightMaker")
#' xml <- url_to_insightmaker(url, file = file)
#' file.remove(file)
url_to_insightmaker <- function(url, file = NULL) {
  if (!grepl("^https?://(www\\.)?insightmaker", url)) {
    cli::cli_abort(c(
      "Invalid {.pkg InsightMaker} URL.",
      "x" = "{.arg url} is not the URL of an {.pkg InsightMaker} model.",
      ">" = "URLs must start with {.code https://insightmaker}."
    ))
  }
  if (!is.null(file)) im_check_file(file, must_exist = FALSE)
  im_check_xml2()

  model <- tryCatch(im_download(url), error = function(e) {
    cli::cli_abort(c(
      "x" = "Could not get an {.pkg InsightMaker} model from the URL.",
      ">" = "Check your internet connection, and whether the URL is that of a public model."
    ), parent = e, call = NULL)
  })
  if (!is.null(file)) xml2::write_xml(model, file)
  model
}

im_download <- function(url) {
  # The model is in a script on the page in the iframe, as JSON with the XML in it
  frame <- xml2::xml_attr(xml2::xml_find_first(xml2::read_html(url), ".//iframe"), "src")
  scripts <- xml2::xml_text(xml2::xml_find_all(xml2::read_html(xml2::url_absolute(frame, url)), ".//script"))
  lines <- grep("initialModel", unlist(strsplit(scripts, "\n")), fixed = TRUE, value = TRUE)
  if (length(lines) == 0L) stop("the page does not contain a model")
  json <- sub("^[^{]*", "", sub(";[[:space:]]*$", "", lines[1L]))
  model <- jsonlite::fromJSON(json)
  document <- xml2::read_xml(gsub("mxGraphModel", "insightmakermodel", model$model_xml, fixed = TRUE))

  # The title and author are not in the model itself
  about <- Filter(length, model[c("model_id", "model_title", "model_author_id", "model_author_name")])
  do.call(xml2::xml_add_child, c(
    list(xml2::xml_find_first(document, "root"), "header", .where = 0), lapply(about, as.character)
  ))
  document
}


#' Convert .InsightMaker file to .json file
#'
#' Import and convert a stock-and-flow model from [Insight Maker](https://insightmaker.com/) to a .json file. Models may be your own or another user's. Importing causal loop diagrams or agent-based models is not supported.
#'
#' Insight Maker models can be imported using a URL or Insight Maker file. Ensure the URL refers to a public (not private) model. To download a model file from Insight Maker, first clone the model if it is not your own. Then, go to "Share" (top right), "Export", and "Download Insight Maker file".
#'
#' The file is in the format ModelJSON, which Insight Maker can open.
#'
#' @param url URL to Insight Maker model. Character.
#' @param file File path to Insight Maker model. Only used if url is not specified. Needs to be a character with suffix .InsightMaker.
#' @param destfile Output file path. Must have extension .json or no extension. Overwrites file if it already exists. If not provided, return model in json format.
#'
#' @returns If destfile is not provided; object of class "json". If destfile provided, invisibly returns destfile (character string).
#' @export
#' @concept importExport
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE) && has_internet() && Sys.getenv("NOT_CRAN") == "true"
#' # Convert a model from Insight Maker to json
#' destfile <- tempfile(fileext = ".json")
#' json <- insightmaker_to_json(
#'   url =
#'     "https://insightmaker.com/insight/43tz1nvUgbIiIOGSGtzIzj/Romeo-Juliet",
#'   destfile = destfile
#' )
#' file.remove(destfile)
#'
insightmaker_to_json <- function(url, file, destfile = NULL) {
  if (!is.null(destfile)) {
    if (!nzchar(tools::file_ext(destfile))) destfile <- paste0(destfile, ".json")
    im_check_file(destfile, "json", must_exist = FALSE)
  }
  model <- im_to_json(im_read(url, file, types = "InsightMaker"))
  json <- jsonlite::toJSON(model, pretty = TRUE, auto_unbox = TRUE, null = "null", digits = NA)
  if (is.null(destfile)) {
    return(json)
  }
  writeLines(json, destfile, useBytes = TRUE)
  invisible(destfile)
}

# Use the new names of elements in an equation. `names` has the original names as its names.
im_rename <- function(eqn, names) {
  used <- gregexpr("\\[[^][]+\\]", eqn)
  regmatches(eqn, used) <- lapply(regmatches(eqn, used), function(reference) {
    new <- names[match(im_key(gsub("^.|.$", "", reference)), im_key(names(names)))]
    ifelse(is.na(new), reference, paste0("[", new, "]"))
  })
  eqn
}

# The list that im_read() returns in the structure of ModelJSON
im_to_json <- function(model) {
  given <- function(...) Filter(function(x) length(x) > 0L && !identical(x, "") && !identical(x, FALSE), list(...))
  elements <- model$elements
  # ModelJSON refers to elements by their name, so they need to have different names
  names <- elements$name
  again <- duplicated(im_key(names))
  names[again] <- utils::tail(make.unique(c(names[!again], names[again]), sep = " "), sum(again))

  nodes <- lapply(seq_along(names), function(i) {
    element <- lapply(elements, `[[`, i)
    linked <- c(model$links$from[model$links$to %in% i], element$from, element$to)
    linked <- linked[linked %in% which(again)]
    eqn <- im_rename(element$eqn, stats::setNames(names[linked], elements$name[linked]))
    units <- if (tolower(element$units) != "unitless") element$units
    points <- if (element$type == "converter") Map(function(x, y) c(x, y), element$xpts, element$ypts)
    connects <- if (element$type == "flow") list(from = names[element$from], to = names[element$to])
    c(
      given(type = toupper(element$type), name = names[i], description = element$note),
      lapply(connects, function(x) if (!is.na(x)) x),
      list(behavior = switch(element$type,
        stock = given(initial_value = eqn, non_negative = element$non_negative, units = units),
        flow = given(value = eqn, non_negative = element$non_negative, units = units),
        variable = given(value = eqn, units = units),
        converter = given(
          input = if (is.na(element$source)) "TIME" else "ELEMENT",
          input_element = if (!is.na(element$source)) names[element$source],
          interpolation = if (element$interpolation == "linear") "LINEAR" else "NONE",
          data = unname(points), units = units
        )
      ))
    )
  })
  links <- Map(function(from, to) list(type = "LINK", from = names[from], to = names[to]), model$links$from, model$links$to)

  settings <- model$settings
  units <- Map(function(name, base, factor) list(name = name, base = base, factor = factor),
    settings$units$name, settings$units$target, settings$units$scale
  )
  given(
    engine = "SIMULATION_PACKAGE", name = model$meta$name, description = model$meta$caption,
    simulation = given(
      algorithm = if (tolower(settings$algorithm) == "rk4") "RK4" else "RK1",
      time_start = im_number(settings$start), time_length = im_number(settings$length),
      time_step = im_number(settings$dt), time_units = toupper(settings$time_units)
    ),
    elements = unname(c(nodes, links)),
    engine_settings = given(units = unname(units), globals = model$macros)
  )
}
