# Downloads public Insight Maker models, and simulates them in Insight Maker's own engine.
# tests/testthat/test-insightmaker-models.R compares sdbuildR with these results.
#
# The models are of other people, so they are not in the repository. Run this once on each
# computer, from the main folder of sdbuildR, which takes a few minutes:
#   devtools::load_all()
#   source("data-raw/insightmaker_models.R")
# To add a model, add it to the list and run this again. Models that are already there are
# not downloaded again.

# ---- Models ------------------------------------------------------------------

# The part of the URL after https://insightmaker.com/insight/
models <- c(
  "4ZFHRxfRKTCVBRbGvglBqG/Romeo-Juliet",
  "1Oa8oRxADhfd5McGN3wbf8/Chaotic-Bistable-Oscillator",
  "6v9JyFsseEvLKRzXS4VEWC/Basic-Model-Tyson-Lynx-and-Hare",
  "2nPWRjZGqerpxMtCvVAtmW/SEIRD-01-COVID-19-spread",
  "7kYUgStCpb4tDvfxo0f31q/REM-221-Z412-Tourism-Dynamics",
  "2g49A0QKGKjFxTXPsyy9Tb/REM-221-Z404-Prey-and-two-Predator-Populations",
  "2hsC7OKMcuOt7tj2RfW0SL/The-Rossler-Chaotic-Attractor",
  "3nI10pemqbZyVulGuR0c1O/System-Zoo-Z415-Resource-Extraction-and-Recycling",
  "6zZF5JHLkENegrNgvhXaB2/Very-Simple-Ecosystem-Model-with-Evapotranspiration-VSEM-ET",
  "7uFEovUGymu77GO8FEp8Cn/Rotating-Pendulum",
  "2k4n9nSLWwZ2faP9DgUbnS/Clone-of-Z602-Population-with-four-age-groups",
  "5LxQr0waZGgBcPJcNTC029/Crielaard-2022",
  "1vQMMepYQSN2khMUS6ORxl/System-Zoo-Z109-ex-6-Whale-population",
  "2pCL5ePy8wWgr4SN8BQ4DD/The-World3-Model-Classic-World-Simulation",
  "2jN539hiEIfuxW9EEur6o9/Using-Systems-thinking-for-technology-in-education",
  "6xyML8FVlYtLGrHN8CeFQa/Diffusion-of-Innovation-Bass-Model",
  "5qKUhEgm59dFR9SqLlM0j8/Technology-Learning-Curve",
  "34ijXHsL8uVmuT2vnYv7En/Global-Climate-Change",
  "6u2G5l9tGzD73cWnZAoabS/Influence-of-Surface-Temperature-on-Albedo-and-Greenhouse-Effect",
  "2IBvMYSwzz6LYcFHUfvCOh/Story-of-ED-Flows-without-Separate-Areas",
  "1DZDy4dgXVDgZi1gpmR5YQ/ED-Flows-with-Acute-and-FastTrack-Areas",
  "MvIPW00zkLCrkg04MfFoN/Outpatient-Clinics-Patient-Flow",
  "14Mq6mI9axnY3MwbStlNFF/Burnout-Dynamics",
  "1t0bFODnfq6NDzXNT9Sx3Y/Clinical-Process-Overview",
  "7yIER82cuED9PlWsBl0vtt/ED-Weekend-Flows-Senior-Roster",
  "4GG7aripEpg68NsQiOzvJT/Asteroid-impact-simulator",
  "2GiYWAAc0hWlNwzWuKJN9B/Lorenz-Attractor",
  "71VQ6W1TVZI6nxSMAY3YNS/E-coli-life-cycle-model",
  "2UahlHF2A33SKGeYq9ALmZ/The-Science-of-Inequality",
  "kWbS9pJh3TKdv3RYvNUkA/OVERSHOOT-GROWTH-INTO-TURBULENCE",
  "OVFVEU0Y3RL8Z79iBFYcR/Viral-Growth",
  "5sX7qbqx88s5sGW2awww59/Policy-Horizon-Model",
  "2kejhnX6cF5RJN7J1oC5N3/The-SIC-Susceptible-Infected-Concern-Model",
  "5qpcJK9cVjuJEOqzXcL8xr/Z605-Miniworld",
  "43bMIGsAYM6mD0LkmRxYIi/System-Zoo-Z105-Time-dependent-growth",
  "2K6wvKT4lhMATWCOgMpXEb/Z504-Market-and-Price-System-Zoo-3",
  "1bDhMmaxKiaON3HRqCVyo3/System-Zoo-Z104-Exponential-delay",
  "ugPKRnX5pUkLxOC4q4gx4/REM-221-Z409-Fishery-dynamics",
  "2ZFHLyo5kJMZjJTTtr5jKy/Z308-Forest-dynamics",
  "3CKpiqGWpOPt4Xmlb0DFUr/Sustainable-Ecotourism",
  "77YcOL6heuYhkZCwDgUtfl/Dependence",
  "3NVygSlxikH0WufhHnXOQj/Bossel-Z110-Logistic-growth-with-stock-dependent-harvest",
  "4GtjK0urhLez825nwpFrVy/REM-221-Z301-Regional-Water-Balance",
  "6xCAytF8lvgBl5lhJBxSQJ/Escalation",
  "4fLYHSvEIukhLo0Rm4quz6/Bipolar-II-dynamics",
  "6fwLP8mWXoeoLN1PQgHY4s/Bossel-Z203-Brusselator",
  "7bsPnvVVkX0rCAa1IMlcnt/Bossel-Z202-Van-der-Pol-Oscillator",
  "4CJOEAqsQKpSSZbCSgbErA/System-Zoo-409",
  "76dBtZZIeBiu5vgk4PvQiY/Clone-of-House-Heating-Dynamics",
  "2QGhZudDQQF5e3wUBEAD75/A-Business-Model",
  "3TpHeSjqHM6BuHKgFLi32Z/Bossel-Z301-Regional-Water-Balance",
  "5AqF74CCXXSi3XwxXotOlC/Buffet-Tragedy-of-the-Commons-application",
  "2BagISaqPxlxhyEEAVRMvh/Sucking-thumb-Limits-to-Growth-application",
  "5xjUMQrN4ewZucU2NeVT7L/MGMT-S-5012-Shifting-the-Burden-Archetype",
  "5zj3IOF1S3AGkLltAGSW7N/Limits-to-Action-Archetype",
  "4ET66ir2gDDjYO7tF30pcj/Fixes-That-Fail",
  "4iO69FoQ8bIfScKO1j280L/Drifting-Goals",
  "3vJyt3ojd0zZB7Yt7JsQAW/Escalation",
  "1eQSvqwEBhTnqbFUipW5cx/Growth-and-Underinvestment",
  "2DnkFfW7kFUat8zWsAENq4/Accidental-Adversaries",
  "379kDfaPae99V1dOKPqWQw/Success-to-the-Successful",
  "5kenuBllImJcSrTsPvogzs/Glucose-Regulation-Diabetes-Simulation",
  "77C9XTvvb66nQnGepYAn5m/Wind-Resistance-Model",
  "SdeQdNdWce06bqUV6x1Qj/Spring-Mass-Model",
  "3mYXqJJOeOY9hv593ppszY/Fall-of-a-balloon-in-air",
  "pdMvlu0kLyFzWzEhhKhj0/Simple-harmonic-oscillator-with-damping",
  "9EVFPL7SwCquieRp2dBzF/Urine-flow-rate",
  "53TUJu95bc2aQxKc8x0FZ8/The-probability-density-function-PDF-of-the-normal-distribution-or-Bell-Curve-Gaussian-Distribution-by-Guy-Lakeman",
  "5weFDR1M20YaE6NyofpIRh/THE-BUTTERFLY-EFFECT",
  "1Am80tHGcU8urb7j9r0pvi/The-Logistic-Map",
  "6MAJFvPfUzUA4lbB48UivP/HYSTERESIS",
  "3iQWfmAjLIJJtQR9dqN6u6/Tragedy-of-the-Commons",
  "4zWMYCCn8rb9x4uLKjH3Pq/Attractiveness-Principle",
  "mRgLQuj7aHhOmxNf9zhLU/Diffusion-of-Medical-Technology",
  "3DJvzG3dhjRiZxmIXVOnER/Technology-and-Healthcare-Costs-and-Outcomes-3",
  "6kIixhlOzvKCQPvT0fab4V/Double-Loop-Control-Theory-by-William-T-Powers",
  "3hTR9PYhQhrhguYa8DBHtR/Wolves-Rabbits-Carrots-Ecosystem",
  "59ab9y2IOrThbU4MnkaGXY/C-N-bacteria-DOM",
  "1QL265Ex7fjMTqR4hewLkd/The-effect-of-Supply-and-Demand-on-the-Housing-Market-Assignment-3-43323871",
  "5RGz4vA7Num4747hzrpFTd/The-Ecology-of-Medical-Care",
  "6G3s10hbWkyECivkThcYX2/D-model-curve-di-Richards-con-ln-alpha-lag-mu",
  "4z3zxrSSWTBR2YLWxIO64b/honeybee-hive-population-model",
  "4y8MpF98Zk61aBOy5RRqAg/Bio103-Growth-Models",
  "5lBHvgHPR3lsBl26sajcXF/Adding-Agriculture",
  "1oGV6SOdbYyvoAJySyJnl9/Population-w-Agriculture",
  "6Cpye5jXaR6aho8YY5pW18/Goodwin-Business-Cycle",
  "7cBpdXaMEFKgw7lpcYLfv0/Minsky-Financial-Instability-Model",
  "2IoN2mc7hjH27tOx4i48nQ/Goodwin-Model",
  "6H2uFGAJIeT1yLHhDOfh3P/A-Simple-National-Income-Macroeconomic-Model-Continuous-Time",
  "39ev8P0kkWOu7ZQ4tsB6P6/Subtropical-forest-succession",
  "2Y2VsPhcFGBNUNdu8ODHjg/Spring-and-fall-bloom",
  "47y8NSJ0QarNk5Obeeor5G/YellowstoneEcoClassModel-ISD-OWL",
  "SaKHM3dOn6o24SNdtD37h/Fall-with-drag-force",
  "EMAuZnBO0aiMCEkgrOMni/PHY201-Lab-2-Projectile-with-Air-Drag-V2",
  "3EpRD7NyanXvmhv5uaVZZx/Kepler-Ellipsen",
  "59xbZlmkwIBWq5WuX4dpZg/Addiction-Cycle-System",
  "4rnr9uqaqMneumUI2AaK78/Engineeing-Effectiveness-vs-Technical-Debt",
  "h0r8J3OgA1LhKwBKaehQm/Automobile-Leasing-Strategy",
  "2vUgrcSEBhqnde6yZQ7vdo/Littles-Law",
  "2yZYSUSM5QuvBpOo8mF5mr/5f-Vendor-Managed-Inventory",
  "54qQFW5Qt5Li4HEg05Vz5l/Hyperinflation-Simulation",
  "6GwmiOI9FR6gWDojJDbvJN/My-Insight",
  "VLiACh3MFBOznNxDcgtMJ/Milgram-Experiment",
  "66r9Y4bjlHWenViFRKdjwK/Stanford-Prison-Experiment",
  "4X5xlntpBQFMTPaR7oIxIQ/Competition-for-Resources",
  "1Uc8QE8I5fOxdFApbcwHei/Antisocial-behavior-and-aversive-responses",
  "1SUYwwfU5Ma8zveI2JMbix/Aggression",
  "6VIEzycbefrcaJ6EA9aaFi/I-O-psychology-internship",
  "5JC9o87MwwnZLM4epQnXzw/SIR-model-with-stochastic-events",
  "4hsoljgmcipfND3hXD3fr4/Balancing-an-Inverted-Pendulum",
  "5cv9Iq3EEr9m2vBjVlVbQN/Source-Sink-2",
  "1ZbnycySjZ50P0znZhM2WC/Fern-Population-Model",
  "5DfLnWXeS8GZztY9nx8mbw/basic-warehouse-stock-control",
  "6Xn1iRvbiLHfi4qilmhJ1d/Pesticide-Use-in-Central-America-Model",
  "4uHyb1k0wbrjViAPqNJtsS/Inventory-Simulation"
)

folder <- "tests/testthat/testdata/insightmaker/validation"
dir.create(folder, showWarnings = FALSE, recursive = TRUE)
folder <- normalizePath(folder, "/")

# Some models have the same title
names <- make.unique(gsub(".", "_", make.names(basename(models)), fixed = TRUE), sep = "_")
files <- file.path(folder, paste0(names, ".InsightMaker"))
for (i in which(!file.exists(files))) {
  message("Downloading ", models[i])
  tryCatch(
    url_to_insightmaker(paste0("https://insightmaker.com/insight/", models[i]), file = files[i]),
    error = function(e) message("  Not downloaded: ", conditionMessage(e))
  )
  Sys.sleep(0.5)
}
files <- files[file.exists(files)]


# ---- Insight Maker's engine --------------------------------------------------

# The engine is the npm package `simulation`, by the maker of Insight Maker. It is downloaded
# to a temporary folder and run with Deno, which comes with Quarto, so nothing is installed.
# Deno only lets it read that folder, the models and the script.
version <- "9.0.0"
sha256 <- "82b4d2528851baa9b7281aa0364b56a2114c02e2e5be6331adf0ae43a03dac12"
time_points <- 101 # to keep for each model

deno <- Sys.which("deno")
if (!nzchar(deno)) {
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) quarto <- file.path(Sys.getenv("LOCALAPPDATA"), "Programs/Quarto/bin/quarto.exe")
  tools <- file.path(dirname(normalizePath(quarto, "/", mustWork = FALSE)), "tools")
  deno <- list.files(tools, "^deno(\\.exe)?$", recursive = TRUE, full.names = TRUE)[1]
}
if (is.na(deno)) stop("Install Quarto or Deno to run Insight Maker's engine.")

engine <- tempfile("insightmaker")
dir.create(engine)
engine <- normalizePath(engine, "/")
archive <- file.path(engine, "simulation.tgz")
utils::download.file(
  sprintf("https://registry.npmjs.org/simulation/-/simulation-%s.tgz", version), archive,
  mode = "wb", quiet = TRUE
)
if (!identical(unname(tools::sha256sum(archive)), sha256)) stop("The downloaded engine is not the expected file.")
utils::untar(archive, exdir = engine)

# In four processes at the same time
script <- normalizePath("data-raw/insightmaker_engine.mjs", "/")
parts <- split(files, seq_along(files) %% 4)
outputs <- file.path(engine, paste0("results", seq_along(parts), ".json"))
errors <- sub("json$", "txt", outputs)
Sys.setenv(DENO_DIR = file.path(engine, "deno"), DENO_NO_UPDATE_CHECK = "1")
processes <- Map(function(part, output, error) {
  callr::process$new(deno, c(
    "run", "--quiet", "--no-remote", "--no-npm", "--no-prompt",
    paste0("--allow-read=", paste(engine, folder, script, sep = ",")),
    script, file.path(engine, "package"), time_points, part
  ), stdout = output, stderr = error)
}, parts, outputs, errors)
for (i in seq_along(processes)) {
  processes[[i]]$wait()
  if (processes[[i]]$get_exit_status() != 0) stop(paste(readLines(errors[i]), collapse = "\n"))
}

as_number <- function(values) {
  vapply(values, as.numeric, numeric(1)) # "NaN" and "Infinity" too
}
results <- lapply(unlist(lapply(outputs, readLines, encoding = "UTF-8")), function(line) {
  result <- jsonlite::fromJSON(line, simplifyVector = FALSE)
  if (is.null(result$error)) {
    result$times <- as_number(result$times)
    values <- vapply(result$elements, function(element) as_number(element$values), result$times)
    colnames(values) <- vapply(result$elements, `[[`, "", "id")
    result$values <- values
    result$elements <- NULL
  }
  result
})
names(results) <- vapply(results, `[[`, "", "model")
results <- results[sort(names(results))]
saveRDS(results, file.path(folder, "engine.rds"))
unlink(engine, recursive = TRUE)

failed <- Filter(function(result) !is.null(result$error), results)
message(length(results) - length(failed), " models simulated in Insight Maker's engine.")
for (result in failed) message("Failed: ", result$model, ": ", result$error)
