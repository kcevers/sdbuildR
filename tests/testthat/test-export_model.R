# Tests for export_model()

# ---- input validation ----

test_that("export_model() errors on non-sdbuildR input", {
  expect_error(export_model(list(), format = "sdbuildR"), class = "rlang_error")
  expect_error(export_model(list(), format = "latex"), class = "rlang_error")
})


test_that("export_model() errors on unknown format", {
  sfm <- stockflow("sir")
  expect_error(export_model(sfm, format = "xmile"))
  expect_error(export_model(sfm, format = "psychomodels"))
})


# ---- latex format ----

# The LaTeX of one variable's row, e.g. "x &= ..."
latex_row <- function(tex, lhs) {
  rows <- trimws(sub(" \\\\\\\\$", "", strsplit(tex, "\n", fixed = TRUE)[[1]]))
  rows[startsWith(rows, paste0(lhs, " &"))]
}

test_that("export_model(format='latex') writes stocks, definitions and values", {
  sfm <- stockflow("sir")
  out <- export_model(sfm, format = "latex")
  expect_type(out, "character")
  expect_length(out, 1)

  # Three align* environments: rates of change, definitions, values
  expect_equal(lengths(regmatches(out, gregexpr("\\begin{align*}", out, fixed = TRUE))), 3)
  expect_match(
    out, "\\frac{d\\,\\mathit{infected}}{dt} &= \\mathit{new\\_infections} - \\mathit{new\\_recoveries}",
    fixed = TRUE
  )
  # A stock without inflows
  expect_match(out, "\\frac{d\\,\\mathit{susceptible}}{dt} &= -\\mathit{new\\_infections}", fixed = TRUE)
  expect_match(out, "\\mathit{infected}(0) &= 1", fixed = TRUE)
  expect_match(out, "\\mathit{recovery\\_rate} &= 0.1", fixed = TRUE)
  expect_match(
    out, "\\mathit{infection\\_rate} &= \\frac{\\mathit{contact\\_rate}}{\\mathit{total\\_population}}",
    fixed = TRUE
  )
})

test_that("export_model(format='latex') makes symbols from names", {
  sfm <- stockflow() |>
    stock(x, eqn = 1) |>
    constant(beta, eqn = 0.5) |>
    constant(a0, eqn = 2) |>
    constant(k_in, eqn = 3) |>
    constant(sigma_1, eqn = 4) |>
    flow(out_flow, eqn = beta * x + a0 + k_in + sigma_1, from = x)
  out <- export_model(sfm, format = "latex")
  expect_equal(
    latex_row(out, "\\mathit{out\\_flow}"),
    "\\mathit{out\\_flow} &= \\beta \\cdot x + a_{0} + k_{\\mathrm{in}} + \\sigma_{1}"
  )
  expect_match(out, "\\frac{dx}{dt} &= -\\mathit{out\\_flow}", fixed = TRUE)
})

test_that("export_model(format='latex') translates operators and functions", {
  tex <- function(eqn) {
    sfm <- stockflow() |>
      stock(x, eqn = 1) |>
      constant(k, eqn = 2) |>
      flow(the_flow, eqn = !!eqn, from = x)
    out <- export_model(sfm, format = "latex", symbols = c(the_flow = "f"))
    sub("^f &[=\\\\sim]+ ", "", latex_row(out, "f"))
  }
  expect_equal(tex("(x + 1) / k"), "\\frac{x + 1}{k}")
  expect_equal(tex("x^(k + 1)"), "x^{k + 1}")
  expect_equal(tex("(x + 1)^2"), "(x + 1)^{2}")
  expect_equal(tex("(x / k)^2"), "\\left(\\frac{x}{k}\\right)^{2}")
  expect_equal(tex("exp(-k * x)"), "e^{-k \\cdot x}")
  expect_equal(tex("exp(x / k)"), "\\exp\\left(\\frac{x}{k}\\right)")
  expect_equal(tex("exp(1)^x"), "e^{x}")
  expect_equal(tex("sqrt(x) + abs(x) + log(x) + log(x, 2)"), "\\sqrt{x} + |x| + \\ln(x) + \\log_{2}(x)")
  expect_equal(tex("min(x, k) * cos(x)"), "\\min(x, k) \\cdot \\cos(x)")
  expect_equal(tex("x * (k - 1)"), "x \\cdot (k - 1)")
  expect_equal(tex("x <= k"), "x \\leq k")
  expect_equal(tex("1e-6 * x"), "10^{-6} \\cdot x")
  expect_equal(
    tex("ifelse(x > k, 1, 0)"),
    "\\begin{cases} 1 & \\text{if } x > k \\\\ 0 & \\text{otherwise} \\end{cases}"
  )
  expect_equal(tex("rnorm(1, k, 0.5)"), "\\mathcal{N}(k, 0.25)")
  expect_equal(tex("runif(1)"), "\\mathcal{U}(0, 1)")
})

test_that("export_model(format='latex') writes random draws with ~", {
  sfm <- stockflow() |> stock(x, eqn = runif(1, 0, 2))
  expect_match(export_model(sfm, format = "latex"), "x(0) &\\sim \\mathcal{U}(0, 2)", fixed = TRUE)
})

test_that("export_model(format='latex') defines the sdbuildR helpers used", {
  out <- export_model(stockflow("jdr"), format = "latex")
  # Arguments in the order of the definition, with defaults filled in
  expect_match(out, "\\operatorname{hill}(\\mathit{resources}, m_{\\mathrm{slope}}, 0.5, 1)", fixed = TRUE)
  expect_match(
    out,
    "\\operatorname{hill}(x, \\mathit{slope}, \\mathit{midpoint}, \\mathit{upper}) &= \\frac{\\mathit{upper} \\cdot x^{\\mathit{slope}}}{\\mathit{midpoint}^{\\mathit{slope}} + x^{\\mathit{slope}}}",
    fixed = TRUE
  )
  expect_match(out, "\\operatorname{ricker}(x, \\mathit{location}, \\mathit{upper}, \\mathit{shape}) &=", fixed = TRUE)
  # Helpers that aren't used aren't defined
  expect_no_match(out, "logistic", fixed = TRUE)
})

test_that("export_model(format='latex') defines custom functions, lookups and inputs", {
  sfm <- stockflow() |>
    stock(x, eqn = 1) |>
    custom_func(sq, eqn = function(z) z^2) |>
    lookup(lk, xpts = c(0, 1), ypts = c(0, 2)) |>
    constant(input, eqn = step(times, 5, 2)) |>
    flow(inflow, eqn = nonnegative(sq(x) + lk(x) + input(t)), to = x)
  out <- export_model(sfm, format = "latex")
  expect_match(out, "\\frac{dx}{dt} &= \\mathit{inflow}", fixed = TRUE)
  expect_match(
    out, "\\mathit{inflow} &= \\max(0, \\operatorname{sq}(x) + \\operatorname{lk}(x) + \\operatorname{input}(t))",
    fixed = TRUE
  )
  expect_match(out, "\\operatorname{sq}(z) &= z^{2}", fixed = TRUE)
  expect_match(out, "\\operatorname{lk}(x) &= \\text{linear interpolation of } x \\text{ through } (0, 0), (1, 2)", fixed = TRUE)
  expect_match(
    out, "\\operatorname{input}(t) &= \\begin{cases} 0 & t < 5 \\\\ 2 & t \\geq 5 \\end{cases}",
    fixed = TRUE
  )
  # An input signal is not listed with the constants
  expect_equal(lengths(regmatches(out, gregexpr("operatorname{input}", out, fixed = TRUE))), 2)
})

test_that("export_model(format='latex') uses the symbols given", {
  sfm <- stockflow("sir")
  out <- export_model(sfm,
    format = "latex",
    symbols = c(susceptible = "S", infected = "I", infection_rate = "\\beta")
  )
  expect_match(out, "\\frac{dI}{dt} &= ", fixed = TRUE)
  expect_match(out, "\\mathit{new\\_infections} &= \\beta \\cdot S \\cdot I", fixed = TRUE)
  # Others keep the symbol made from their name
  expect_match(out, "\\frac{d\\,\\mathit{recovered}}{dt}", fixed = TRUE)

  out <- export_model(stockflow("queue"), format = "latex", symbols = "label")
  expect_match(out, "\\text{Service} &= \\text{Service Rate} \\cdot \\text{People Waiting in Queue}", fixed = TRUE)
})

test_that("export_model(format='latex') checks symbols", {
  sfm <- stockflow("sir")
  expect_error(
    export_model(sfm, format = "latex", symbols = c(susceptibl = "S")),
    "Did you mean"
  )
  expect_error(export_model(sfm, format = "latex", symbols = "S"), "named character vector")
  expect_error(export_model(sfm, format = "latex", symbols = c(S = 1)), "named character vector")
  expect_error(export_model(sfm, format = "deSolve", symbols = c(susceptible = "S")), "only used")
})

test_that("export_model(format='latex') writes .tex file, appending extension", {
  sfm <- stockflow("sir")
  path <- tempfile(pattern = "stockflow_model")
  out_path <- export_model(sfm, format = "latex", file = path)
  expect_equal(out_path, paste0(path, ".tex"))
  expect_true(file.exists(out_path))
  expect_equal(
    paste(readLines(out_path), collapse = "\n"),
    export_model(sfm, format = "latex")
  )
})

test_that("export_model(format='latex') translates every library model", {
  for (nm in suppressMessages(templates())) {
    sfm <- suppressMessages(suppressWarnings(stockflow(nm)))
    expect_no_error(out <- export_model(sfm, format = "latex"))
    expect_match(out, "\\begin{align*}", fixed = TRUE)
  }
})


# ---- sdbuildR format ----

test_that("export_model(format='sdbuildR') returns character string with sdbuildR code", {
  sfm <- stockflow("sir")
  out <- export_model(sfm, format = "sdbuildR")
  expect_type(out, "character")
  expect_match(out, "stockflow()", fixed = TRUE)
  expect_match(out, "stock(", fixed = TRUE)
})

test_that("export_model(format='sdbuildR') matches build_stockflow_code_() output", {
  sfm <- stockflow("sir")
  out_new <- export_model(sfm, format = "sdbuildR")
  out_old <- suppressWarnings(build_stockflow_code_(sfm))
  expect_identical(out_new, out_old)
})

test_that("export_model(format='sdbuildR') gives code that works if `vars` is set", {
  sfm <- stockflow("sir") |> sim_settings(vars = "infected", stop = 1)
  script <- export_model(sfm, format = "sdbuildR")
  again <- eval(parse(text = script))
  expect_equal(again[["sim_settings"]][["vars"]], "infected")
  expect_equal(as.data.frame(simulate(again)), as.data.frame(simulate(sfm)))
})

test_that("export_model(format='sdbuildR') keeps quotes and backslashes in text", {
  text <- "A \"quote\", a \\ and\na new line"
  sfm <- stockflow() |>
    stock(S, eqn = 1, label = text, doc = text) |>
    custom_func(f, eqn = function(x) x, doc = text) |>
    meta(name = text)
  again <- eval(parse(text = export_model(sfm, format = "sdbuildR")))
  for (column in c("label", "doc")) {
    expect_equal(again[["variables"]][[column]], sfm[["variables"]][[column]])
  }
  expect_equal(again[["meta"]][["name"]], text)
})

test_that("export_model(format='sdbuildR') writes .R file, appending extension", {
  sfm <- stockflow("sir")
  path <- tempfile(pattern = "stockflow_model")
  out_path <- export_model(sfm, format = "sdbuildR", file = path)
  expect_equal(out_path, paste0(path, ".R"))
  expect_true(file.exists(out_path))
  content <- readLines(out_path)
  expect_true(any(grepl("stockflow()", content, fixed = TRUE)))
})


# ---- deSolve format ----

test_that("export_model(format='deSolve') returns character string with deSolve code", {
  sfm <- stockflow("sir")
  out <- export_model(sfm, format = "deSolve")
  expect_type(out, "character")
  expect_match(out, "library(deSolve)", fixed = TRUE)
  expect_match(out, "deSolve::ode(", fixed = TRUE)
  expect_match(out, "ode_func", fixed = TRUE)
})

test_that("export_model(format='deSolve') output contains model variable names", {
  sfm <- stockflow("sir")
  out <- export_model(sfm, format = "deSolve")
  expect_match(out, "susceptible", fixed = TRUE)
  expect_match(out, "infected", fixed = TRUE)
  expect_match(out, "recovered", fixed = TRUE)
  expect_match(out, "init = c(", fixed = TRUE)
})

test_that("export_model(format='deSolve') errors on Julia language", {
  sfm <- sim_settings(stockflow("sir"), language = "Julia")
  expect_error(export_model(sfm, format = "deSolve"), class = "rlang_error")
})

test_that("export_model(format='deSolve') writes .R file, appending extension", {
  sfm <- stockflow("sir")
  path <- tempfile(pattern = "desolve_model")
  out_path <- export_model(sfm, format = "deSolve", file = path)
  expect_equal(out_path, paste0(path, ".R"))
  expect_true(file.exists(out_path))
})

test_that("export_model(format='deSolve') output is valid R code", {
  sfm <- stockflow("sir")
  out <- export_model(sfm, format = "deSolve")

  withr::local_preserve_seed()

  # Run the code and capture output to ensure it executes without error
  env <- new.env()
  expect_no_error(suppressWarnings(out <- eval(parse(text = out), envir = env)))

  names_env <- ls(env)
  expect_true(all(unname(P[c(
    "initial_value_name",
    "times_name", "time_name", "sim_df_name", "parameter_name", "timestep_name"
  )]) %in% names_env))

  df <- env[[P[["sim_df_name"]]]]
  expect_true(is.data.frame(df))
  var_names <- colnames(df)
  expect_true(all(c("susceptible", "infected", "recovered") %in% var_names))
})
