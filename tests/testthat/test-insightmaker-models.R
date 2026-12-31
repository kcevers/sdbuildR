# Compares imported models with Insight Maker itself: the values of all stocks, flows and
# variables, in R and in Julia.
#
# The models are of other people, so they are not in the repository. These tests are skipped
# until data-raw/insightmaker_models.R has downloaded the models and simulated them in
# Insight Maker's engine, and always on CRAN. They take about four minutes.

models_folder <- test_path("testdata", "insightmaker", "validation")

# Models that cannot be simulated
not_supported <- list(
  "Delay()" = c(
    "Automobile_Leasing_Strategy", "Hyperinflation_Simulation", "Littles_Law",
    "Pesticide_Use_in_Central_America_Model", "Technology_Learning_Curve",
    "The_effect_of_Supply_and_Demand_on_the_Housing_Market_Assignment_3_43323871",
    "The_probability_density_function_PDF_of_the_normal_distribution_or_Bell_Curve_Gaussian_Distribution_by_Guy_Lakeman"
  ),
  "PastValues()" = "Inventory_Simulation"
)

# Models that do not have the same values as in Insight Maker, and why. Stocks that cannot go
# below zero are not in this list: the engine simulates all models without this setting.
known_differences <- list(
  # With fixed values instead of random numbers, four are the same. The others also have
  # nonnegative() with rk4 (Antisocial), a conveyor (basic_warehouse), and floor() of a flow
  # that is exactly 19, where a rounding error makes it 18 (SIR).
  "random numbers" = c(
    "Antisocial_behavior_and_aversive_responses", "Balancing_an_Inverted_Pendulum",
    "basic_warehouse_stock_control", "Crielaard_2022", "Fern_Population_Model",
    "SIR_model_with_stochastic_events", "Source_Sink_2"
  ),
  # Rounding errors grow until the values are different
  "chaotic" = "THE_BUTTERFLY_EFFECT",
  # Insight Maker sets a negative flow to zero after a step of rk4, and sdbuildR within the
  # step. The values are the same with Euler, or without nonnegative().
  "nonnegative() with rk4" = c("A_Business_Model", "Subtropical_forest_succession"),
  # The importer reports this. The values are the same with the conversions in the equations.
  "conversion of units" = c(
    "Global_Climate_Change",
    "Influence_of_Surface_Temperature_on_Albedo_and_Greenhouse_Effect",
    "Very_Simple_Ecosystem_Model_with_Evapotranspiration_VSEM_ET"
  )
)

# The results of Insight Maker for each model, with the imported model. They are imported
# once for all tests, as that takes about a minute.
imported <- NULL
read_models <- function() {
  skip_on_cran()
  results <- file.path(models_folder, "engine.rds")
  skip_if_not(file.exists(results), "Run data-raw/insightmaker_models.R to download the models")
  skip_if_not_installed("xml2")
  if (is.null(imported)) {
    imported <<- lapply(readRDS(results), function(engine) {
      engine[["warnings"]] <- capture_warnings(suppressMessages(engine[["imported"]] <- import_model(engine)))
      engine
    })
  }
  imported
}

# A model with the settings of Insight Maker, as the importer makes a large dt smaller
import_model <- function(engine) {
  file <- paste0(engine[["model"]], ".InsightMaker")
  model <- import_insightmaker(file = file.path(models_folder, file))
  variables <- model[["variables"]]
  # The value of a table is only in the output as a variable
  value_of <- function(name) {
    row <- match(name, variables[["name"]])
    if (is.na(row) || variables[["type"]][row] != "lookup") {
      return(name)
    }
    sprintf("%s(%s)", name, value_of(variables[["source"]][row]))
  }
  tables <- intersect(variables[["name"]][variables[["type"]] == "lookup"], original_names(model))
  if (length(tables) > 0L) {
    model <- update(model, !!paste0("value_of_", tables), "aux", eqn = !!vapply(tables, value_of, ""))
  }
  if (is.null(engine[["error"]])) {
    model <- sim_settings(model, method = if (engine[["method"]] == "RK4") "rk4" else "euler", dt = engine[["dt"]])
  }
  sim_settings(model, only_stocks = FALSE, vars = NULL)
}

original_names <- function(model, id = NULL) {
  original <- model[["import_metadata"]][["original_variables"]]
  if (is.null(id)) original[["name"]] else original[["name"]][match(id, original[["original_id"]])]
}

# The largest difference with Insight Maker, relative to the largest value of each element
largest_difference <- function(engine, language) {
  model <- engine[["imported"]]
  sim <- simulate(sim_settings(model, language = language))
  output <- as.data.frame(sim, direction = "wide")
  rows <- match(round(engine[["times"]], 6), round(output[["time"]], 6))
  names <- original_names(model, colnames(engine[["values"]]))
  max(vapply(seq_along(names), function(i) {
    expected <- engine[["values"]][, i]
    column <- intersect(paste0(c("value_of_", ""), names[i]), names(output))
    actual <- if (length(column) > 0L) {
      output[[column[1L]]][rows]
    } else {
      rep(sim[["constants"]][[names[i]]], length(expected))
    }
    if (!identical(is.na(actual), is.na(expected))) {
      return(Inf)
    }
    differs <- which(actual != expected)
    if (length(differs) == 0L) 0 else max(abs(actual - expected)[differs]) / max(abs(expected[is.finite(expected)]))
  }, numeric(1)))
}

expect_same_as_insightmaker <- function(language) {
  models <- read_models()
  if (language == "Julia") skip_if_julia_not_ready()
  models <- models[setdiff(names(models), unlist(not_supported))]
  difference <- vapply(models, function(engine) {
    tryCatch(silence(largest_difference(engine, language)), error = function(e) NA_real_)
  }, numeric(1))

  # All can be simulated
  expect_equal(names(difference)[is.na(difference)], character(0))
  different <- names(which(difference > 1e-6))
  # Models can disappear from Insight Maker
  known <- intersect(unlist(known_differences), names(models))
  # All others have the same values
  expect_equal(setdiff(different, known), character(0))
  # If a difference is solved, the model can leave the list
  expect_equal(setdiff(known, different), character(0))
}

test_that("imported models have the same values as in Insight Maker, in R", {
  expect_same_as_insightmaker("R")
})

test_that("imported models have the same values as in Insight Maker, in Julia", {
  expect_same_as_insightmaker("Julia")
})

test_that("models with functions that sdbuildR does not have are imported", {
  models <- read_models()
  for (name in intersect(unlist(not_supported), names(models))) {
    expect_match(models[[name]][["warnings"]], "does not have these functions", all = FALSE, info = name)
  }
})
