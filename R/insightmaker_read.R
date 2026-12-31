# ==============================================================================
# Insight Maker importer, step 1: read the model
# ==============================================================================
# Reads a model from a URL, an .InsightMaker file (XML) or a ModelJSON file into one
# plain list, so that the other steps do not depend on how it was stored:
#
#   settings   algorithm, start, length, dt, time_units and version, and `units`, a
#              data frame of the model's own units (name, scale, target)
#   meta       name, caption and author of the model
#   macros     text
#   elements   data frame with a row for each stock, flow, variable and converter. The
#              stocks `from` and `to` of a flow and the `source` of a converter are row
#              numbers, or NA; the source of a converter is NA if it is the time
#   links      data frame with row numbers: the equation of `to` can use `from`
#   actions    names of the actions, which sdbuildR does not have
#   raw        the file as text


#' Read an Insight Maker model
#'
#' @inheritParams import_insightmaker
#' @param types File extensions that are allowed.
#' @returns List as described at the top of this file.
#' @noRd
im_read <- function(url, file, types = c("InsightMaker", "json")) {
  has_url <- !missing(url) && !is.null(url) && !is.na(url)
  has_file <- !missing(file) && !is.null(file) && !is.na(file)
  if (!has_url && !has_file) {
    cli::cli_abort(c(
      "Missing required arguments.",
      "x" = "Either {.arg url} or {.arg file} must be specified.",
      ">" = "Provide one of these arguments to import a model."
    ), call = NULL)
  }
  if (has_url && has_file) {
    cli::cli_abort(c(
      "Too many arguments specified.",
      "x" = "Both {.arg url} and {.arg file} were specified.",
      ">" = "Specify either {.arg url} or {.arg file}, not both."
    ), call = NULL)
  }

  if (has_url) {
    model <- im_read_xml(url_to_insightmaker(url))
  } else {
    is_json <- im_check_file(file, types) == "json"
    model <- tryCatch(
      if (is_json) {
        text <- paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
        c(list(raw = text), im_read_json(jsonlite::fromJSON(text, simplifyVector = FALSE)))
      } else {
        im_check_xml2()
        im_read_xml(xml2::read_xml(file))
      },
      error = function(e) {
        # Problems with the model itself have a message of their own
        if (inherits(e, "rlang_error")) stop(e)
        cli::cli_abort(c(
          "x" = "Could not read {.file {file}}.",
          ">" = "Make sure that it is a valid Insight Maker model."
        ), parent = e, call = NULL)
      }
    )
  }
  im_check_version(model$settings$version)
  given <- Filter(function(x) length(x) > 0L && !identical(x, ""), model$settings)
  model$settings <- utils::modifyList(.im_default_settings, given)
  # Links with something that is not imported, such as a picture
  model$links <- model$links[stats::complete.cases(model$links), ]
  model
}

# What Insight Maker uses for settings that are not in the file
.im_default_settings <- list(algorithm = "RK4", start = 0, length = 10, dt = 1, time_units = "years")

im_check_xml2 <- function() {
  rlang::check_installed("xml2", reason = "to read Insight Maker models.")
}

# The extension of a file, if it is one of `types`
im_check_file <- function(file, types = "InsightMaker", must_exist = TRUE) {
  if (must_exist && !file.exists(file)) {
    cli::cli_abort(c(
      "x" = "File not found.",
      "i" = "{.file {file}} does not exist.",
      ">" = "Check the file path."
    ), call = NULL)
  }
  type <- types[match(tolower(tools::file_ext(file)), tolower(types))]
  if (is.na(type)) {
    cli::cli_abort(c(
      "Invalid file extension.",
      "x" = "{.arg file} must have the extension {.or {.val {paste0('.', types)}}}.",
      "i" = "To download a model from Insight Maker, go to Share (top right) and Export."
    ), call = NULL)
  }
  type
}

im_check_version <- function(version) {
  version <- im_number(version)
  if (is.na(version)) {
    return()
  }
  if (version < 37) {
    cli::cli_warn(c(
      "Old {.pkg InsightMaker} version detected.",
      "i" = "This model uses version {.val {version}}, in which links went both ways by default.",
      ">" = "If the import has problems, clone the model in {.pkg InsightMaker} and import the clone."
    ))
  } else if (version > .im_version) {
    cli::cli_warn(c(
      "Newer {.pkg InsightMaker} version detected.",
      "i" = "This model uses version {.val {version}}, and the import was made for version {.val {(.im_version)}}.",
      "!" = "Some features may not be available or may behave differently."
    ))
  }
}

# The version of the file format that this was made for
.im_version <- 40


# ---- XML ---------------------------------------------------------------------

im_read_xml <- function(document) {
  root <- xml2::xml_find_first(document, "root")
  nodes <- xml2::xml_children(if (inherits(root, "xml_missing")) document else root)
  type <- tolower(xml2::xml_name(nodes))
  attributes <- lapply(xml2::xml_attrs(nodes), function(x) stats::setNames(x, tolower(names(x))))
  get <- function(name) unname(vapply(attributes, function(x) x[name], ""))
  # The ends of a flow or link are in its first child, mxCell
  end <- function(name) xml2::xml_attr(xml2::xml_find_first(nodes, paste0("./*[@", name, "]")), name)
  is_true <- function(x) !is.na(x) & tolower(x) %in% c("true", "1")

  setting <- match("setting", type)
  im_check_type(type, get("name"))
  if (is.na(setting)) {
    cli::cli_abort(c(
      "Missing simulation settings.",
      "x" = "The model contains no {.code <Setting>} element.",
      ">" = "Export the model from {.pkg InsightMaker} again."
    ), call = NULL)
  }
  setting <- as.list(attributes[[setting]])
  units <- strsplit(strsplit(setting$units %||% "", "\\\\n|\n")[[1L]], "<>", fixed = TRUE)
  units <- units[lengths(units) == 3L]

  # A ghost stands for another element
  id <- get("id")
  is_ghost <- type == "ghost"
  same_as <- ifelse(is_ghost, get("source"), id)
  is_element <- type %in% .im_element_types
  row <- function(id_used) match(same_as[match(id_used, id)], id[is_element])

  allows_negative <- get("allownegatives")
  note <- ifelse(is.na(get("note")), "", get("note"))
  slider <- paste0("\nSlider in Insight Maker: from ", get("slidermin"), " to ", get("slidermax"))
  note <- paste0(note, ifelse(is_true(get("showslider")), slider, ""))
  data <- lapply(strsplit(get("data"), ";", fixed = TRUE), strsplit, ",", fixed = TRUE)
  elements <- data.frame(
    id = id, type = type, name = get("name"), note = note,
    eqn = ifelse(type == "stock", get("initialvalue"), ifelse(type == "flow", get("flowrate"), get("equation"))),
    units = get("units"),
    non_negative = ifelse(nzchar(allows_negative) & !is.na(allows_negative),
      !is_true(allows_negative), is_true(get("onlypositive")) | is_true(get("nonnegative"))
    ),
    from = row(end("source")), to = row(end("target")), source = row(get("source")),
    interpolation = get("interpolation"), conveyor = tolower(get("stockmode")) %in% "conveyor",
    has_limits = is_true(get("minconstraintused")) | is_true(get("maxconstraintused"))
  )

  is_link <- type == "link"
  both_ways <- is_link & is_true(get("bidirectional"))
  links <- data.frame(
    from = c(elements$from[is_link], elements$to[both_ways]),
    to = c(elements$to[is_link], elements$from[both_ways])
  )

  header <- im_read_header(nodes[type == "header"])
  list(
    raw = as.character(document),
    settings = list(
      algorithm = setting$solutionalgorithm, start = setting$timestart, length = setting$timelength,
      dt = setting$timestep, time_units = setting$timeunits, version = setting$version,
      units = data.frame(
        name = vapply(units, `[[`, "", 1L), scale = im_number(vapply(units, `[[`, "", 2L)),
        target = vapply(units, `[[`, "", 3L)
      )
    ),
    meta = list(
      name = header$model_title, author = header$model_author_name,
      insightmaker_version = setting$version, insightmaker_method = setting$solutionalgorithm,
      insightmaker_author_id = header$model_author_id, insightmaker_model_id = header$model_id
    ),
    macros = im_macros(setting$macros),
    elements = im_elements(elements[is_element, ], data[is_element]),
    links = links,
    actions = elements$name[type == "action"]
  )
}

# The meta-data that url_to_insightmaker() adds as attributes. Files that were saved with
# older versions of sdbuildR have it as text: key="value", key="value"
im_read_header <- function(header) {
  if (length(header) == 0L) {
    return(list())
  }
  attributes <- xml2::xml_attrs(header[[1L]])
  if (length(attributes) == 0L) {
    text <- xml2::xml_text(header[[1L]])
    pairs <- regmatches(text, gregexpr('[^=,[:space:]]+="[^"]*"', text))[[1L]]
    attributes <- stats::setNames(sub('"$', "", sub('^[^=]*="', "", pairs)), sub('=".*$', "", pairs))
  }
  as.list(attributes)
}


# ---- ModelJSON ---------------------------------------------------------------

im_read_json <- function(json) {
  nodes <- json$elements
  type <- tolower(vapply(nodes, function(x) x$type %||% "", ""))
  # Most properties are in `behavior`
  get <- function(name) {
    vapply(nodes, function(x) as.character(x$behavior[[name]] %||% x[[name]] %||% NA_character_)[1L], "")
  }
  name <- get("name")
  im_check_type(type, name)
  is_element <- type %in% .im_element_types
  row <- function(name_used) match(im_key(name_used), im_key(name[is_element]), incomparables = NA)

  source <- ifelse(tolower(get("input")) %in% "time", NA, get("input_element"))
  elements <- data.frame(
    id = NA_character_, type = type, name = name, note = get("description"),
    eqn = ifelse(type == "stock", get("initial_value"), get("value")), units = get("units"),
    non_negative = get("non_negative") %in% "TRUE",
    from = row(get("from")), to = row(get("to")), source = row(source),
    interpolation = get("interpolation"), conveyor = FALSE, has_limits = FALSE
  )
  data <- lapply(nodes, function(x) x$behavior$data %||% x$data)

  units <- json$engine_settings$units
  simulation <- json$simulation
  list(
    settings = list(
      algorithm = simulation$algorithm, start = simulation$time_start, length = simulation$time_length,
      dt = simulation$time_step, time_units = simulation$time_units, version = simulation$version,
      units = data.frame(
        name = vapply(units, function(x) x$name %||% "", ""),
        scale = vapply(units, function(x) x$factor %||% NA_real_, 1),
        target = vapply(units, function(x) x$base %||% "", "")
      )
    ),
    meta = list(name = json$name, caption = json$description),
    macros = im_macros(json$engine_settings$globals),
    elements = im_elements(elements[is_element, ], data[is_element]),
    links = elements[type == "link", c("from", "to")]
  )
}


# ---- Both formats ------------------------------------------------------------

.im_element_types <- c("stock", "flow", "variable", "converter")

im_check_type <- function(type, name) {
  if (!any(type %in% c("stock", "flow", "variable"))) {
    cli::cli_abort(c(
      "Model contains no stock-and-flow elements.",
      "x" = "The model contains no variables, stocks, or flows.",
      "i" = "{.pkg sdbuildR} only supports stock-and-flow models."
    ), call = NULL)
  }
  agents <- name[type %in% c("state", "transition", "agents")]
  if (length(agents) > 0L) {
    cli::cli_abort(c(
      "Unsupported model type detected.",
      "x" = "The model uses Agent-Based Modelling: {.val {agents}}.",
      "i" = "{.pkg sdbuildR} only supports stock-and-flow models."
    ), call = NULL)
  }
}

# Clean up the elements, and split the data of the converters into points
im_elements <- function(elements, data) {
  elements$name <- trimws(gsub("[[:space:]]+", " ", im_decode(elements$name)))
  elements$note <- im_plain_text(elements$note)
  elements$eqn <- trimws(im_decode(elements$eqn))
  # An element without an equation is 0
  elements$eqn[!nzchar(elements$eqn)] <- "0"
  elements$units[is.na(elements$units)] <- "Unitless"
  # Insight Maker takes the value of the previous point if it does not interpolate
  elements$interpolation <- ifelse(tolower(elements$interpolation) %in% "linear", "linear", "constant")
  points <- lapply(data, function(pairs) {
    pairs <- lapply(pairs, function(pair) im_number(unlist(pair)))
    do.call(rbind, pairs[lengths(pairs) == 2L])
  })
  elements$xpts <- lapply(points, function(x) x[, 1L])
  elements$ypts <- lapply(points, function(x) x[, 2L])
  rownames(elements) <- NULL
  elements
}

# Some versions store the macros between quotes
im_macros <- function(text) {
  sub("^\"(.*)\"$", "\\1", trimws(im_decode(text %||% "")))
}

im_number <- function(x) {
  if (is.null(x)) NA_real_ else suppressWarnings(as.numeric(x))
}

# Insight Maker stores line breaks as the characters \n, and some models have HTML codes
im_decode <- function(x) {
  x[is.na(x)] <- ""
  x <- gsub("\\n", "\n", x, fixed = TRUE)
  for (code in names(.im_html_codes)) {
    x <- gsub(paste0("&", code, ";"), .im_html_codes[[code]], x, fixed = TRUE)
  }
  x
}

# `amp` is last, because &amp;lt; stands for the text &lt;
.im_html_codes <- c(
  nbsp = "\u00a0", lt = "<", gt = ">", quot = "\"", apos = "'", "#39" = "'", "#x27" = "'",
  ndash = "\u2013", mdash = "\u2014", hellip = "\u2026", lsquo = "\u2018", rsquo = "\u2019",
  ldquo = "\u201c", rdquo = "\u201d", bull = "\u2022", deg = "\u00b0", times = "\u00d7",
  plusmn = "\u00b1", euro = "\u20ac", pound = "\u00a3", amp = "&"
)

# Notes are written as HTML in some versions
im_plain_text <- function(x) {
  x <- im_decode(x)
  x <- gsub("<br[^>]*>|</(p|div|li|h[1-6])>", "\n", x, ignore.case = TRUE)
  x <- im_decode(gsub("</?[a-z][^>]*>", "", x, ignore.case = TRUE))
  x <- gsub("\n[[:space:]]*\n", "\n\n", gsub("[ \t\u00a0]+", " ", x))
  trimws(x)
}
