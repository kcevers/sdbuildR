# Tests for importing whole Insight Maker models: insightmaker.R and insightmaker_read.R
# The equations are tested in test-insightmaker_equations.R

insightmaker_files <- function(folder, extension) {
  list.files(test_path("testdata", "insightmaker", folder), paste0("\\.", extension, "$"), full.names = TRUE)
}

# Structural edge cases are built inline rather than shipped as files, so the
# repository does not need to carry deliberately degenerate models.
xml_element <- function(type, id, name, ..., child = "") {
  attributes <- c(name = name, id = id, ...)
  sprintf(
    '<%s %s><mxCell parent="1" %s/></%s>',
    type, paste(sprintf('%s="%s"', names(attributes), attributes), collapse = " "), child, type
  )
}
xml_setting <- paste0(
  '<Setting Version="38" TimeLength="10" TimeStart="0" TimeStep="0.1"',
  ' TimeUnits="Months" SolutionAlgorithm="RK4" id="2"><mxCell parent="1"/></Setting>'
)
xml_stock <- xml_element("Stock", 10, "A", InitialValue = "1")
xml_variable <- xml_element("Variable", 11, "k", Equation = "0.5")

xml_header <- function(title = "Minimal") {
  sprintf('<header model_id="1" model_title="%s" model_author_id="2" model_author_name="K"/>', title)
}

xml_write <- function(body) {
  file <- withr::local_tempfile(fileext = ".InsightMaker", .local_envir = parent.frame(2))
  writeLines(body, file)
  file
}

xml_file <- function(...) {
  xml_write(paste0("<insightmakermodel><root>", paste0(...), "</root></insightmakermodel>"))
}

variable <- function(model, name) {
  as.list(model[["variables"]][model[["variables"]][["name"]] == name, ])
}


# ---- Arguments ----

test_that("import_insightmaker() validates input arguments", {
  expect_error(import_insightmaker(), "Missing required arguments")
  expect_error(import_insightmaker(url = "https://example.com"), "Invalid .*URL")
  expect_error(import_insightmaker(file = "nonexistent.InsightMaker"), "File not found")
  file <- withr::local_tempfile(fileext = ".txt", lines = "")
  expect_error(import_insightmaker(file = file), "Invalid file extension")
  expect_error(
    import_insightmaker(url = "https://insightmaker.com/test", file = "test.InsightMaker"),
    "Too many arguments"
  )
})

test_that("a file that is not a model gives a clear error", {
  json <- withr::local_tempfile(fileext = ".json", lines = "{not json")
  expect_error(import_insightmaker(file = json), "Could not read")

  skip_if_not_installed("xml2")
  expect_error(import_insightmaker(file = xml_write("<a><b></a>")), "Could not read")
  expect_error(import_insightmaker(file = xml_file(xml_stock, xml_variable)), "Setting")
  expect_error(import_insightmaker(file = xml_file(xml_setting)), "no stock-and-flow elements")
})


# ---- Whole models ----

test_that("models can be imported, plotted and simulated, the same from both formats", {
  skip_if_not_installed("xml2")
  files_xml <- insightmaker_files("cran", "InsightMaker")
  files_json <- insightmaker_files("cran", "json")
  expect_equal(tools::file_path_sans_ext(files_json), tools::file_path_sans_ext(files_xml))
  models <- seq_along(files_xml)
  if (Sys.getenv("NOT_CRAN") != "true") models <- models[1]

  for (i in models) {
    from_xml <- silence(import_insightmaker(file = files_xml[i]))
    from_json <- silence(import_insightmaker(file = files_json[i]))

    # The equations of ModelJSON are the same, but not how they are laid out
    compare <- function(model) {
      df <- model[["variables"]][c("type", "name", "eqn", "to", "from", "source", "interpolation")]
      df[["eqn"]] <- gsub("[[:space:]]+", " ", df[["eqn"]])
      df[order(df[["name"]]), ]
    }
    expect_equal(compare(from_json), compare(from_xml), ignore_attr = "row.names", info = files_xml[i])

    expect_silent(plot(from_xml))
    expect_silent(summary(from_xml))
    if (any(from_xml[["variables"]][["type"]] == "stock")) {
      expect_successful_simulation(sim_settings(from_xml, seed = 123, dt = 0.1, save_by = 1))
    }
  }
})

test_that("an agent-based model gives an error", {
  folder <- c(insightmaker_files("abm", "InsightMaker"), insightmaker_files("abm", "json"))
  skip_if(length(folder) == 0L)
  skip_if_not_installed("xml2")
  for (file in folder) {
    expect_error(import_insightmaker(file = file), "Agent-Based Modelling")
  }
})

test_that("the original model is kept", {
  skip_if_not_installed("xml2")
  file <- insightmaker_files("cran", "InsightMaker")[1]
  model <- silence(import_insightmaker(file = file))
  original <- model[["import_metadata"]]

  expect_equal(original[["vendor"]], "insightmaker")
  expect_equal(original[["file_path"]], file)
  expect_null(original[["url"]])
  expect_s3_class(original[["import_time"]], "POSIXct")
  expect_named(original[["original_variables"]], c("name", "original_id", "original_name", "original_eqn"))
  expect_true(all(original[["original_variables"]][["name"]] %in% model[["variables"]][["name"]]))
  expect_false(anyNA(original[["original_variables"]][["original_id"]]))
  # But not shown with the variables
  expect_false(any(grepl("original|insightmaker", names(as.data.frame(model)))))

  # Also when the model is saved to a file, as it is text
  saved <- withr::local_tempfile(fileext = ".rds")
  saveRDS(model, saved)
  expect_match(readRDS(saved)[["import_metadata"]][["raw_model"]], "SolutionAlgorithm")

  json <- silence(import_insightmaker(file = insightmaker_files("cran", "json")[1]))
  expect_match(json[["import_metadata"]][["raw_model"]], "\"elements\"")
})

test_that("a model imports from a live Insight Maker URL", {
  skip_if_no_internet()
  skip_if_not_installed("xml2")

  url <- "https://insightmaker.com/insight/43tz1nvUgbIiIOGSGtzIzj/Romeo-Juliet"
  model <- import_insightmaker(url = url)

  expect_s3_class(model, "stockflow")
  expect_equal(model[["meta"]][["name"]], "Romeo & Juliet")
  expect_equal(model[["import_metadata"]][["url"]], url)
  expect_successful_simulation(model)
})


# ---- Settings and meta-data ----

test_that("the simulation settings are imported", {
  skip_if_not_installed("xml2")
  model <- import_insightmaker(file = xml_file(xml_setting, xml_stock))
  settings <- model[["sim_settings"]]
  expect_equal(settings[["method"]], "rk4")
  expect_equal(as.numeric(settings[c("start", "stop", "dt")]), c(0, 10, 0.1))
  expect_equal(settings[["time_units"]], "months")

  # The end is the start plus the length
  from_five <- sub('TimeStart="0"', 'TimeStart="5"', xml_setting, fixed = TRUE)
  model <- import_insightmaker(file = xml_file(from_five, xml_stock))
  expect_equal(as.numeric(model[["sim_settings"]][c("start", "stop")]), c(5, 15))

  # RK4 needs a smaller time step than 1
  large <- sub('TimeStep="0.1"', 'TimeStep="1"', xml_setting, fixed = TRUE)
  expect_message(model <- import_insightmaker(file = xml_file(large, xml_stock)), "too large")
  expect_equal(as.numeric(model[["sim_settings"]][["dt"]]), 0.1)
})

test_that("a missing or non-numeric version does not abort the import", {
  skip_if_not_installed("xml2")
  without <- sub('Version="38" ', "", xml_setting, fixed = TRUE)
  text <- sub('Version="38"', 'Version="v38"', xml_setting, fixed = TRUE)
  old <- sub('Version="38"', 'Version="36"', xml_setting, fixed = TRUE)
  expect_s3_class(import_insightmaker(file = xml_file(without, xml_stock)), "stockflow")
  expect_s3_class(import_insightmaker(file = xml_file(text, xml_stock)), "stockflow")
  expect_warning(import_insightmaker(file = xml_file(old, xml_stock)), "Old .* version")
})

test_that("the title survives separators, also in files of earlier versions", {
  skip_if_not_installed("xml2")
  for (title in c("Romeo &amp; Juliet", "Romeo, Juliet", "a=b", "Plain")) {
    model <- import_insightmaker(file = xml_file(xml_header(title), xml_setting, xml_stock))
    expect_equal(model[["meta"]][["name"]], gsub("&amp;", "&", title, fixed = TRUE))
  }

  # Older files store the meta-data as text rather than as attributes
  legacy <- paste0(
    '<header> model_id="1", model_title="Romeo, Juliet",',
    ' model_author_id="2", model_author_name="Kyra Evers" </header>'
  )
  meta <- import_insightmaker(file = xml_file(legacy, xml_setting, xml_stock))[["meta"]]
  expect_equal(meta[["name"]], "Romeo, Juliet")
  expect_equal(meta[["author"]], "Kyra Evers")
})


# ---- Elements ----

test_that("stocks, flows, variables and converters are connected", {
  skip_if_not_installed("xml2")
  model <- import_insightmaker(file = xml_file(
    xml_setting, xml_stock, xml_variable,
    xml_element("Stock", 12, "B b", InitialValue = "[k]"),
    xml_element("Flow", 13, "Move", FlowRate = "[k]*[A]", OnlyPositive = "false", child = 'source="10" target="12"'),
    xml_element("Flow", 14, "Out", FlowRate = "1", OnlyPositive = "false", child = 'source="12"'),
    xml_element("Converter", 15, "Table", Data = "0,1; 2,3;4,5", Source = "11", Interpolation = "Linear"),
    xml_element("Converter", 16, "Of time", Data = "0,1;2,3", Source = "Time", Interpolation = "None")
  ))
  expect_equal(variable(model, "Move")[c("from", "to", "eqn")], list(from = "A", to = "B_b", eqn = "k * A"))
  expect_equal(variable(model, "Out")[["from"]], "B_b")

  expect_equal(variable(model, "Table")[c("source", "interpolation")], list(source = "k", interpolation = "linear"))
  expect_equal(as.numeric(unlist(variable(model, "Table")[["xpts"]])), c(0, 2, 4))
  expect_equal(as.numeric(unlist(variable(model, "Table")[["ypts"]])), c(1, 3, 5))
  # Insight Maker takes the previous point if it does not interpolate
  expect_equal(variable(model, "Of_time")[c("source", "interpolation")], list(source = "t", interpolation = "constant"))
  expect_successful_simulation(model)
})

test_that("an element is found by its link if the name is used twice", {
  skip_if_not_installed("xml2")
  link <- function(id, from, to, ...) {
    xml_element("Link", id, "Link", ..., child = sprintf('source="%s" target="%s"', from, to))
  }
  model <- import_insightmaker(file = xml_file(
    xml_setting, xml_stock,
    xml_element("Variable", 21, "Rate", Equation = "1"),
    xml_element("Variable", 22, "Rate", Equation = "2"),
    # A ghost stands for another element
    xml_element("Ghost", 23, "Rate", Source = "22"),
    xml_element("Variable", 31, "first", Equation = "[Rate]"),
    xml_element("Variable", 32, "second", Equation = "[Rate]"),
    xml_element("Variable", 33, "of ghost", Equation = "[Rate]"),
    xml_element("Variable", 34, "back", Equation = "[Rate]"),
    link(41, 21, 31), link(42, 22, 32), link(43, 23, 33), link(44, 34, 22, BiDirectional = "true")
  ))
  names <- vapply(c("1", "2"), function(eqn) {
    model[["variables"]][["name"]][model[["variables"]][["eqn"]] == eqn & startsWith(model[["variables"]][["name"]], "Rate")]
  }, "")
  expect_equal(variable(model, "first")[["eqn"]], names[["1"]])
  expect_equal(variable(model, "second")[["eqn"]], names[["2"]])
  expect_equal(variable(model, "of_ghost")[["eqn"]], names[["2"]])
  expect_equal(variable(model, "back")[["eqn"]], names[["2"]])
})

test_that("a flow can call its stocks Alpha and Omega", {
  skip_if_not_installed("xml2")
  model <- import_insightmaker(file = xml_file(
    xml_setting, xml_stock, xml_element("Stock", 12, "B", InitialValue = "1"),
    xml_element("Flow", 13, "Move", FlowRate = "[Alpha] - [Omega]", child = 'source="10" target="12"')
  ))
  expect_equal(variable(model, "Move")[["eqn"]], "A - B")
})

test_that("notes become the documentation, without HTML", {
  skip_if_not_installed("xml2")
  model <- import_insightmaker(file = xml_file(
    xml_setting, xml_element("Stock", 10, "A", InitialValue = "1", Note = "&lt;p&gt;One &amp;amp; two&lt;/p&gt;&lt;b&gt;three&lt;/b&gt;")
  ))
  expect_equal(variable(model, "A")[["doc"]], "One & two\nthree")
})

test_that("what sdbuildR does not have is reported", {
  skip_if_not_installed("xml2")
  conveyor <- xml_element("Stock", 12, "Belt", InitialValue = "1", StockMode = "Conveyor")
  action <- xml_element("Action", 13, "Do it", Action = "[A] &lt;- 1")
  expect_warning(
    expect_warning(import_insightmaker(file = xml_file(xml_setting, xml_stock, conveyor, action)), "conveyors.*Belt"),
    "actions.*Do it"
  )
  limits <- xml_element("Variable", 14, "Share", Equation = "0.5", MaxConstraintUsed = "true", MaxConstraint = "1")
  expect_message(import_insightmaker(file = xml_file(xml_setting, xml_stock, limits)), "minimum or maximum.*Share")
  # Nothing to report
  expect_silent(import_insightmaker(file = xml_file(xml_setting, xml_stock, xml_variable)))
})

test_that("variables with units that Insight Maker converts are reported", {
  skip_if_not_installed("xml2")
  # The model is in months, and has two units of its own
  units <- "Gigatons&lt;&gt;1000000000&lt;&gt;Tons\\nHeads&lt;&gt;1&lt;&gt;People"
  setting <- sub("<Setting ", sprintf('<Setting Units="%s" ', units), xml_setting, fixed = TRUE)
  import <- function(units) {
    elements <- vapply(seq_along(units), function(i) {
      xml_element("Variable", 20 + i, letters[i], Equation = "1", Units = units[i])
    }, "")
    table <- xml_element("Converter", 40, "Table", Source = "Time", Data = "0,1;1,2", Units = units[1])
    import_insightmaker(file = xml_file(setting, xml_stock, paste(elements, collapse = ""), table))
  }
  warning <- expect_warning(
    import(c("Gigatons", "Tons / Day", "Gigatons / Month", "Tons / Month", "Heads")),
    "Insight Maker converts the units of these variables"
  )
  expect_match(conditionMessage(warning), "Gigatons in `a` and `Table`", fixed = TRUE)
  expect_match(conditionMessage(warning), "Tons / Day in `b`", fixed = TRUE)
  expect_match(conditionMessage(warning), "Gigatons / Month in `c`", fixed = TRUE)
  expect_no_match(conditionMessage(warning), "`d`|`e`")
  expect_silent(import(c("Tons / Month", "Heads")))
})

test_that("flows that cannot be negative get nonnegative() around their equation", {
  skip_if_not_installed("xml2")
  flow <- function(id, name, rate, positive = "true") {
    xml_element("Flow", id, name, FlowRate = rate, OnlyPositive = positive, child = 'target="10"')
  }
  model <- import_insightmaker(file = xml_file(
    xml_setting, xml_stock, xml_variable,
    flow(13, "Down", "1 - [k]"), flow(14, "Both", "1 - [k]", "false"), flow(15, "Fixed", "2"),
    flow(16, "Below", "-2"), flow(17, "Steps", "x &lt;- [k]&#10;1 - x"), flow(18, "nonnegative", "[k]")
  ))
  eqn <- function(name) variable(model, name)[["eqn"]]
  expect_equal(eqn("Down"), "nonnegative(1 - k)")
  expect_equal(eqn("Both"), "1 - k")
  # A number shows by itself whether it is negative
  expect_equal(eqn("Fixed"), "2")
  expect_equal(eqn("Below"), "nonnegative(-2)")
  expect_match(eqn("Steps"), "^nonnegative\\(\\{.*1 - x\n\\}\\)$")

  # The name of the function is not used for a variable
  expect_equal(eqn("nonnegative_1"), "nonnegative(k)")

  model <- sim_settings(model, only_stocks = FALSE)
  wide <- as.data.frame(simulate(model), direction = "wide")
  k <- as.numeric(variable(model, "k")[["eqn"]])
  expect_equal(unique(wide[["Both"]]), 1 - k)
  expect_equal(unique(wide[["Down"]]), max(0, 1 - k))
  expect_equal(unique(wide[["Below"]]), 0)
})

test_that("the names in Insight Maker become labels", {
  skip_if_not_installed("xml2")
  model <- import_insightmaker(file = xml_file(
    xml_setting, xml_element("Stock", 10, "The &quot;big&quot;&#10;stock", InitialValue = "Smooth([k], 5)"), xml_variable
  ))
  expect_equal(variable(model, "k")[["label"]], "k")
  expect_true("The \"big\" stock" %in% model[["variables"]][["label"]])

  # Also after exporting the model
  again <- eval(parse(text = export_model(model)))
  expect_equal(again[["variables"]][["label"]], model[["variables"]][["label"]])
})

test_that("the range of a slider is in the doc of a variable", {
  skip_if_not_installed("xml2")
  slider <- function(id, name, show, note = "") {
    xml_element("Variable", id, name, Equation = "1", Note = note, ShowSlider = show, SliderMin = "0", SliderMax = "0.5")
  }
  model <- import_insightmaker(file = xml_file(
    xml_setting, xml_stock, slider(11, "a", "true"), slider(12, "b", "true", "A note"), slider(13, "c", "false")
  ))
  expect_equal(variable(model, "a")[["doc"]], "Slider in Insight Maker: from 0 to 0.5")
  expect_equal(variable(model, "b")[["doc"]], "A note\nSlider in Insight Maker: from 0 to 0.5")
  expect_equal(variable(model, "c")[["doc"]], "")
})

test_that("a message names the stocks that Insight Maker keeps from going below zero", {
  skip_if_not_installed("xml2")
  file <- xml_file(xml_setting, xml_element("Stock", 10, "The stock", InitialValue = "1", NonNegative = "true"))
  expect_message(import_insightmaker(file = file), "going below zero.*The_stock")
})

test_that("the model is found when the document has other children", {
  skip_if_not_installed("xml2")
  file <- xml_write(paste0(
    "<insightmakermodel><root>", xml_header(), xml_setting, xml_stock, xml_variable, "</root><extra/></insightmakermodel>"
  ))
  expect_s3_class(import_insightmaker(file = file), "stockflow")
})

test_that("numbers in a ModelJSON file keep their value", {
  model <- list(
    name = "Tiny", description = "Small",
    simulation = list(algorithm = "RK4", time_start = 0, time_length = 10, time_step = 0.1, time_units = "SECONDS"),
    elements = list(
      list(type = "STOCK", name = "A", behavior = list(initial_value = 1)),
      list(type = "VARIABLE", name = "k", behavior = list(value = "0.5"))
    )
  )
  file <- withr::local_tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(model, auto_unbox = TRUE, null = "null"), file)

  object <- import_insightmaker(file = file)
  expect_equal(variable(object, "A")[["eqn"]], "1")
  expect_equal(object[["meta"]][c("name", "caption")], list(name = "Tiny", caption = "Small"))
})


# ---- To ModelJSON ----

test_that("insightmaker_to_json() gives a file with the same model", {
  skip_if_not_installed("xml2")
  files <- insightmaker_files("cran", "InsightMaker")
  if (Sys.getenv("NOT_CRAN") != "true") files <- files[1]
  for (file in files) {
    destfile <- withr::local_tempfile(fileext = ".json")
    expect_equal(silence(insightmaker_to_json(file = file, destfile = destfile)), destfile)
    original <- silence(import_insightmaker(file = file))
    converted <- silence(import_insightmaker(file = destfile))
    expect_equal(converted[["variables"]], original[["variables"]], info = file)
    expect_equal(converted[["sim_settings"]], original[["sim_settings"]], info = file)
  }

  expect_s3_class(silence(insightmaker_to_json(file = files[1])), "json")
  expect_error(insightmaker_to_json(file = files[1], destfile = "model.txt"), "Invalid file extension")
  expect_error(insightmaker_to_json(file = insightmaker_files("cran", "json")[1]), "Invalid file extension")
})

test_that("elements with the same name get different names in ModelJSON", {
  skip_if_not_installed("xml2")
  json <- insightmaker_to_json(file = xml_file(
    xml_setting, xml_stock,
    xml_element("Variable", 21, "Rate", Equation = "1"),
    xml_element("Variable", 22, "Rate", Equation = "2"),
    xml_element("Variable", 31, "user", Equation = "2 * [rate]"),
    xml_element("Link", 41, "Link", child = 'source="22" target="31"')
  ))
  elements <- jsonlite::fromJSON(json, simplifyVector = FALSE)[["elements"]]
  names <- vapply(elements, function(x) x[["name"]] %||% "", "")
  expect_equal(names, c("A", "Rate", "Rate 1", "user", ""))
  expect_equal(elements[[4]][["behavior"]][["value"]], "2 * [Rate 1]")
  expect_equal(elements[[5]][c("from", "to")], list(from = "Rate 1", to = "user"))
})
