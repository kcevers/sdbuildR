# Tests for the equations of the Insight Maker importer: insightmaker_parse.R,
# insightmaker_translate.R and insightmaker_functions.R

# A model with these equations as eqn1, eqn2, ..., next to a stock S (`stock` at the start), the
# variables X (2) and Big Y (3), and the converter Table
import_equations <- function(eqns, macros = "", time_units = "YEARS", units = list(), algorithm = "RK1", stock = "1") {
  element <- function(type, name, ...) list(type = type, name = name, behavior = list(...))
  model <- list(
    name = "Equations",
    simulation = list(
      algorithm = algorithm, time_start = 0, time_length = 10, time_step = 0.1, time_units = time_units
    ),
    elements = c(
      list(
        element("STOCK", "S", initial_value = stock),
        element("VARIABLE", "X", value = "2"),
        element("VARIABLE", "Big Y", value = "3"),
        element("CONVERTER", "Table",
          input = "ELEMENT", input_element = "X", interpolation = "LINEAR", data = list(c(0, 1), c(4, 5))
        )
      ),
      lapply(seq_along(eqns), function(i) element("VARIABLE", paste0("eqn", i), value = eqns[[i]]))
    ),
    engine_settings = list(globals = macros, units = units)
  )
  file <- withr::local_tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(model, auto_unbox = TRUE), file, useBytes = TRUE)
  import_insightmaker(file = file)
}

equation_of <- function(model, name) {
  eqn <- model[["variables"]][["eqn"]][match(name, model[["variables"]][["name"]])]
  gsub("[[:space:]]+", " ", eqn)
}

# expect_translated("the equation in Insight Maker" = "the equation in R", ...)
expect_translated <- function(..., macros = "", time_units = "YEARS", units = list()) {
  expected <- c(...)
  model <- import_equations(names(expected), macros, time_units, units)
  translated <- equation_of(model, paste0("eqn", seq_along(expected)))
  names(translated) <- names(expected)
  expect_equal(translated, expected)
  invisible(model)
}

# expect_values("the equation in Insight Maker" = its value at the start, ...)
expect_values <- function(..., macros = "", language = "R") {
  expected <- c(...)
  # With the stock, so that all are auxiliaries
  model <- import_equations(paste0("(", names(expected), ") + 0 * [S]"), macros)
  sim <- silence(simulate(sim_settings(model, language = language, stop = 1), only_stocks = FALSE))
  df <- as.data.frame(sim)
  df <- df[df[["time"]] == 0, ]
  values <- df[["value"]][match(paste0("eqn", seq_along(expected)), df[["variable"]])]
  expect_equal(stats::setNames(values, names(expected)), expected)
}


# ---- Translation to R ----

test_that("numbers and names are translated", {
  expect_translated(
    "0" = "0", "5" = "5", ".5" = "0.5", "-3" = "-3", "1e-3" = "0.001", "1.5E3" = "1500",
    "[X] * [Big Y]" = "X * Big_Y",
    # Upper and lower case are the same
    "[big y] + [x]" = "Big_Y + X",
    # A converter is a function of its source
    "[Table] + 1" = "Table(X) + 1",
    "2 * pi" = "2 * pi", "e" = "exp(1)", "True" = "TRUE", "false" = "FALSE",
    "\"text\"" = "\"text\"", "'a // b'" = "\"a // b\""
  )
})

test_that("operators keep the order of Insight Maker", {
  expect_translated(
    "1 + 2 * 3" = "1 + 2 * 3",
    "-2^2" = "-2^2",
    "2^-3" = "2^-3",
    "e^2" = "exp(2)",
    # mod is as tight as * and /
    "7 mod 4" = "rem(7, 4)",
    "3 * 7 mod 4" = "rem(3 * 7, 4)",
    "[X] = 2" = "X == 2",
    "[X] <> 2" = "X != 2",
    "[X] >= 2 AND [Big Y] <= 3" = "X >= 2 & Big_Y <= 3",
    "[X] < 2 or [Big Y] > 3" = "X < 2 | Big_Y > 3",
    "([X] > 1) + 1" = "(X > 1) + 1",
    # not only applies to the next value
    "not [X] = 2" = "(!(X != 0)) == 2",
    "not ([X] = 2)" = "!(X == 2)",
    "[X] > 1 xor false" = "xor(X > 1, FALSE)",
    "'a' + 'b'" = "paste0(\"a\", \"b\")"
  )
})

test_that("functions with other names or arguments are translated", {
  expect_translated(
    "Ln([X]) + Log([X])" = "log(X) + log10(X)",
    # R rounds 2.5 to 2
    "Round(2.5)" = "floor(2.5 + 0.5)",
    "Max(1, 2, [X])" = "max(1, 2, X)",
    "Max({1, 2, 3})" = "max(c(1, 2, 3))",
    "Mean(1, 2, 3)" = "mean(c(1, 2, 3))",
    "StdDev({1, 2, 3})" = "sd(c(1, 2, 3))",
    "ArcSin(0.5)" = "asin(0.5)",
    "IfThenElse([X] > 1, 5, 3)" = "ifelse(X > 1, 5, 3)",
    "IfThenElse([X], 5, 3)" = "ifelse(X != 0, 5, 3)",
    "CDFNormal(0)" = "pnorm(0)",
    "PDFNormal([X], 1, 2)" = "dnorm(X, 1, 2)",
    "InvT(0.3, 5)" = "qt(0.3, 5)"
  )
})

test_that("random numbers are translated", {
  model <- expect_translated(
    "Rand" = "runif(1)",
    "Rand()" = "runif(1)",
    "Rand(1, 2)" = "runif(1, 1, 2)",
    "RandNormal([X], 1)" = "rnorm(1, X, 1)",
    "RandBoolean(0.3)" = "rbool(0.3)",
    # The scale and not the rate
    "RandGamma(2, 3)" = "rgamma(1, 2, scale = 3)",
    # All trials and not only the failures
    "RandNegativeBinomial(2, 0.5)" = "2 + rnbinom(1, 2, 0.5)",
    "RandDist({0, 1}, {0.5, 0.5})" = "rand_dist(c(0, 1), c(0.5, 0.5))",
    "RandTriangular(0, 1, 0.5)" = "rand_triangular(0, 1, 0.5)"
  )
  # Drawn at each time
  type <- model[["variables"]][["type"]][startsWith(model[["variables"]][["name"]], "eqn")]
  expect_setequal(type, "aux")
  # What R does not have is a custom function
  expect_setequal(as.data.frame(model, type = "func")[["name"]], c("rand_dist", "rand_triangular"))
})

test_that("vectors are translated", {
  expect_translated(
    "{1, 2, 3}" = "c(1, 2, 3)",
    "{a: 1, b: 2}" = "c(a = 1, b = 2)",
    "{{1, 2}, {3, 4}}" = "list(c(1, 2), c(3, 4))",
    "1:5" = "1:5",
    "1:2:9" = "seq(1, 9, by = 2)",
    "{1, 2, 3}{2}" = "c(1, 2, 3)[[2]]",
    "{1, 2, 3}{1:2}" = "c(1, 2, 3)[1:2]",
    "{a: 1, b: 2}.b" = "c(a = 1, b = 2)[[\"b\"]]",
    # A function and a method are the same
    "Length({1, 2, 3})" = "length(c(1, 2, 3))",
    "{1, 2, 3}.Length()" = "length(c(1, 2, 3))",
    "{3, 1, 2}.Sort().Reverse()" = "rev(sort(c(3, 1, 2)))",
    "{1, 2}.Contains(2)" = "2 %in% c(1, 2)",
    "Join({1, 2}, {3})" = "c(c(1, 2), 3)",
    "Map({1, 2}, x^2)" = "sapply(c(1, 2), function(x) x^2)",
    "Map({1, 2}, Sqrt)" = "sapply(c(1, 2), function(x) sqrt(x))",
    "Filter({1, 2}, Function(y) y > 1)" = "Filter(function(y) y > 1, c(1, 2))",
    "Repeat(x, 3)" = "sapply(seq_len(3), function(x) x)"
  )
})

test_that("functions of text differ from those of vectors", {
  expect_translated(
    "'abc'.Length()" = "nchar(\"abc\")",
    "'abc'.Contains('b')" = "grepl(\"b\", \"abc\", fixed = TRUE)",
    "UpperCase('abc')" = "toupper(\"abc\")",
    "{'a', 'b'}.Join('-')" = "paste0(c(\"a\", \"b\"), collapse = \"-\")"
  )
})

test_that("statements are translated", {
  expect_translated(
    "If [X] > 1 Then\n 5\nElse If [X] > 0 Then\n 4\nElse\n 3\nEnd If" = "if (X > 1) { 5 } else if (X > 0) { 4 } else { 3 }",
    # Without an Else, the value is 0
    "If [X] > 1 Then\n 5\nEnd If" = "if (X > 1) { 5 } else { 0 }",
    "x <- 5\ny <- x * 2\nx + y" = "{ x <- 5 y <- x * 2 x + y }",
    "a, b <- {5, 6}\na * b" = "{ values <- c(5, 6) a <- values[[1]] b <- values[[2]] a * b }",
    "x <- 0\nFor i From 1 To 3\n x <- x + i\nEnd Loop\nx" = "{ x <- 0 for (i in 1:3) { x <- x + i } x }",
    "x <- 0\nFor i From 1 To 9 By 2\n x <- x + i\nEnd Loop\nx" = "{ x <- 0 for (i in seq(1, 9, by = 2)) { x <- x + i } x }",
    "x <- 0\nFor i In {1, 2}\n x <- x + i\nEnd Loop\nx" = "{ x <- 0 for (i in c(1, 2)) { x <- x + i } x }",
    "x <- 0\nWhile x < 5\n x <- x + 1\nEnd Loop\nx" = "{ x <- 0 while (x < 5) { x <- x + 1 } x }",
    "f(x) <- x^2\nf(3)" = "{ f <- function(x) x^2 f(3) }",
    "Function f(x)\n Return x^2\nEnd Function\nf(3)" = "{ f <- function(x) { x^2 } f(3) }",
    # Return stops the equation
    "If [S] > 2 Then\n Return 5\nEnd If\n3" = "(function() { if (S > 2) { return(5) } 3 })()",
    "Try\n 5\nCatch err\n 3\nEnd Try" = "tryCatch({ 5 }, error = function(err) { err <- conditionMessage(err) 3 })",
    "Throw 'no'" = "stop(\"no\")"
  )
})

test_that("a local variable does not get the name of a variable in the model", {
  # That one would then change
  expect_translated("x <- [X] + 1\nx * 2" = "{ x <- X + 1 x * 2 }")
  model <- import_equations("Big_Y <- 5\nBig_Y + [Big Y]")
  expect_match(equation_of(model, "eqn1"), "^\\{ (Big_Y_\\d) <- 5 \\1 \\+ Big_Y \\}$")
})

test_that("functions of time become variables of their own", {
  model <- expect_translated(
    "Step(5, 2)" = "eqn1_step(t)",
    "Step(5) + Step(8, 2)" = "eqn2_step(t) + eqn2_step2(t)",
    "Pulse(5, 2)" = "eqn3_pulse(t)",
    "Pulse(5, 2, 1, 10)" = "eqn4_pulse(t)",
    "Ramp([X], 8, [Big Y])" = "eqn5_ramp(t)",
    "Time + TimeStep()" = "t + dt",
    "TimeEnd - TimeStart" = "times[length(times)] - times[1]"
  )
  expect_equal(equation_of(model, "eqn1_step"), "step(times, start = 5, height = 2)")
  # The end of a pulse is part of it in Insight Maker
  expect_equal(equation_of(model, "eqn3_pulse"), "pulse(times, start = 5, height = 2, width = dt/100)")
  expect_equal(equation_of(model, "eqn4_pulse"), "pulse(times, start = 5, height = 2, width = 1 + dt/100, repeat_interval = 10)")
  expect_equal(equation_of(model, "eqn5_ramp"), "ramp(times, start = X, finish = 8, height = Big_Y)")
})

test_that("Smooth() and Delay1() become stocks and flows, which the output leaves out", {
  expect_message(
    model <- expect_translated(
      "2 * Smooth([X] + [S], [Big Y])" = "2 * eqn1_smooth_stock",
      "Delay3([S], 6, 4)" = "eqn2_delay4"
    ),
    "delays in `eqn1` and `eqn2`"
  )
  expect_equal(equation_of(model, "eqn1_smooth_stock"), "X + S")
  expect_equal(equation_of(model, "eqn1_smooth"), "(X + S - eqn1_smooth_stock)/Big_Y")
  expect_equal(equation_of(model, paste0("eqn2_delay_stock", c("", 2, 3))), rep("4 * (6/3)", 3))
  expect_equal(
    equation_of(model, paste0("eqn2_delay", c("", 2:4))),
    c("S", paste0("eqn2_delay_stock", c("", 2, 3), "/(6/3)"))
  )
  variables <- model[["variables"]]
  expect_equal(variables[["from"]][variables[["name"]] == "eqn2_delay2"], "eqn2_delay_stock")
  expect_equal(variables[["to"]][variables[["name"]] == "eqn2_delay2"], "eqn2_delay_stock2")
  expect_match(variables[["doc"]][variables[["name"]] == "eqn2_delay2"], "delay in eqn2")

  saved <- function(model) unique(as.data.frame(silence(simulate(sim_settings(model, stop = 1))))[["variable"]])
  expect_equal(saved(model), "S")
  expect_length(saved(sim_settings(model, vars = NULL)), 5)
})

test_that("Lookup() becomes a lookup, or a function if its points are not known", {
  model <- expect_translated(
    "Lookup([S], {1, 2, 3}, {4, 5, 6})" = "eqn1_lookup(S)",
    "Lookup(Time, {1, 2}, {4, 5})" = "eqn2_lookup(t)",
    "Lookup([S], {1, [X]}, {4, 5})" = "interpolate(S, c(1, X), c(4, 5))"
  )
  lookup <- model[["variables"]][model[["variables"]][["name"]] == "eqn1_lookup", ]
  expect_equal(lookup[["type"]], "lookup")
  expect_equal(as.numeric(unlist(lookup[["xpts"]])), c(1, 2, 3))
  expect_equal(as.numeric(unlist(lookup[["ypts"]])), c(4, 5, 6))
})

test_that("times in other units are converted to those of the simulation", {
  expect_translated("{6 Months}" = "0.5", "{5 Years}" = "5", "Years" = "t", "Months" = "t * 12", "{1 Hour}" = "1/8760")
  expect_translated("{1 Year}" = "12", "{6 Months}" = "6", time_units = "MONTHS")
  # A unit that the model defines
  expect_translated("{3 term}" = "1.5", units = list(list(name = "Term", base = "Years", factor = 0.5)))
})

test_that("other units are left out, with a message", {
  expect_message(model <- import_equations("{5 people}"), "people")
  expect_equal(equation_of(model, "eqn1"), "5")
})

test_that("comments become the documentation", {
  model <- expect_translated("5 // five" = "5", "# first\n[X] /* and\nsecond */ + 1" = "X + 1")
  doc <- model[["variables"]][["doc"]]
  expect_equal(doc[match("eqn1", model[["variables"]][["name"]])], "five")
  expect_equal(doc[match("eqn2", model[["variables"]][["name"]])], "first\nand\nsecond")
})

test_that("HTML codes in the text are read", {
  expect_translated("[X] &lt; 3" = "X < 3", "&nbsp;5" = "5")
})


# ---- Macros ----

test_that("macros become custom functions", {
  model <- expect_translated(
    "Square([X]) + k" = "Square(X) + k",
    # Upper and lower case are the same
    "square(2)" = "Square(2)",
    "Pow(2)" = "Pow(2)",
    macros = "Square(x) <- x^2\nk <- 3\nFunction Pow(x, n = 2)\n Return x^n\nEnd Function"
  )
  expect_equal(equation_of(model, "Square"), "function(x) x^2")
  expect_equal(equation_of(model, "k"), "3")
  expect_equal(equation_of(model, "Pow"), "function(x, n = 2) { x^n }")
})

test_that("a macro that uses the time gets it as an argument", {
  model <- expect_translated(
    "late(3)" = "late(t, 3)", "both(3)" = "both(t, dt, 3)",
    macros = "late(x) <- x * Time\nboth(x) <- late(x) + TimeStep"
  )
  expect_equal(equation_of(model, "late"), "function(t, x) x * t")
  expect_equal(equation_of(model, "both"), "function(t, dt, x) late(t, x) + dt")
})

test_that("the seed in the macros is the seed of the simulation", {
  model <- import_equations("Rand", macros = "setRandSeed(5)")
  expect_equal(as.numeric(model[["sim_settings"]][["seed"]]), 5)
})


# ---- Constants ----

test_that("only variables that stay the same become constants", {
  eqns <- c("5", "[X] * 2", "[eqn2] + 1", "[S] + 1", "[eqn4] * 2", "Time", "Rand()", "Step(3)", "Delay([X], 2)")
  model <- suppressWarnings(import_equations(eqns))
  type <- model[["variables"]][["type"]][match(paste0("eqn", 1:9), model[["variables"]][["name"]])]
  expect_equal(type, rep(c("constant", "aux"), c(3, 6)))
})


# ---- What cannot be translated ----

test_that("functions that sdbuildR does not have are reported, and stay in the equation", {
  expect_warning(
    model <- import_equations(c("Delay([X], 5)", "2 * PastMean([X])", "5")),
    "does not have these functions.*Delay\\(\\) in `eqn1`.*PastMean\\(\\) in `eqn2`"
  )
  expect_equal(equation_of(model, c("eqn1", "eqn2", "eqn3")), c("Delay(X, 5)", "2 * PastMean(X)", "5"))
})

test_that("an equation that cannot be read is reported, and the others are imported", {
  expect_warning(model <- import_equations(c("Max(1, 2", "[X] + 1")), "could not be translated.*eqn1.*expected")
  expect_equal(equation_of(model, "eqn2"), "X + 1")
  # The model does not run with another equation than the original
  expect_match(equation_of(model, "eqn1"), "^stop\\(")
  expect_equal(model[["variables"]][["doc"]][model[["variables"]][["name"]] == "eqn1"], "Max(1, 2")
  expect_error(simulate(model), "eqn1 could not be imported")
})

test_that("other problems are reported with the variable", {
  expect_problem <- function(eqn, message, macros = "") {
    expect_warning(import_equations(eqn, macros = macros), message)
  }
  expect_problem("[X] +", "expected a value, found the end")
  expect_problem("Sqrt(1, 2)", "Sqrt\\(\\) has too many arguments")
  expect_problem("Sqrt()", "Sqrt\\(\\) needs `x`")
  expect_problem("[X] <- 5", "changes \\[X\\]")
  expect_problem("RemoveUnits([X], [Big Y])", "units must be text")
  expect_problem("SmoothN([S], 3, 1.5)", "order of smooth\\(\\) must be a whole number")
  expect_problem("DelayN([S], 3, [X])", "order of delay\\(\\) must be a whole number")
  expect_problem("Smooth([S], 0)", "period of smooth\\(\\) must be greater than 0")
  expect_problem(c("Delay1([S], [eqn2])", "0"), "period of delay\\(\\) must be greater than 0")
  expect_problem("x <- [S]\nSmooth(x, 3)", "can only use numbers and other variables")
  expect_problem("[Nothing] + 1", "do not exist in the model.*\\[Nothing\\] in `eqn1`")
  expect_problem("5", "macros was not imported.*is not a definition", macros = "Alert('hi')")
  expect_problem("5", "macros was not imported.*expected", macros = "f(x <- 5")
})


# ---- Values ----

# The same in R and Julia
values <- c(
  "2^-1" = 0.5, "3 * 7 mod 4" = 1, "-7 mod 4" = -3, "Round(2.5)" = 3, "Round(-0.5)" = 0,
  "[X] + [Big Y] * [Table]" = 11,
  "IfThenElse([X] > 1, 5, 3)" = 5,
  "Sum({3, 1, 2}.Sort(){1:2})" = 3, "{1, 2, 3}.IndexOf(3)" = 3, "{1, 2, 3}.IndexOf(5)" = 0,
  "{{1, 2}, {3, 4}}{2}{1}" = 3, "Sum(1:2:9)" = 25, "Magnitude({3, 4})" = 5,
  "Sum(Map({1, 2, 3}, x^2))" = 14, "Sum(Filter({1, 2, 3}, x > 1))" = 5, "Sum(Repeat(x, 3))" = 6,
  "Difference({1, 2}, {2, 3}).Sum()" = 4, "{1, 2, 3}.Sample(3).Sum()" = 6,
  "Lookup([S], {0, 2}, {10, 20})" = 15, "Lookup([S], {0, [X]}, {10, 20})" = 15,
  "Step(0, 4) + Step(1)" = 4,
  "RandTriangular(1, 1.001, 1.0005).Round()" = 1, "RandDist({4, 4.001}, {1, 1}).Round()" = 4
)

test_that("equations give the values of Insight Maker in R", {
  do.call(expect_values, as.list(values))
  expect_values(
    "'abc'.Length()" = 3, "'abc'.IndexOf('c')" = 3, "Split('5,6', ','){2}.Parse()" = 6, "{a: 1, b: 2}{'b'}" = 2,
    "square([X]) + k" = 7,
    "fib(6)" = 8,
    macros = "Square(x) <- x^2\nk <- 3\nFunction fib(n)\n If n < 3 Then\n  1\n Else\n  fib(n - 1) + fib(n - 2)\n End If\nEnd Function"
  )
})

test_that("equations give the values of Insight Maker in Julia", {
  skip_if_julia_not_ready()
  do.call(expect_values, c(as.list(values), language = "Julia"))
})

test_that("statements give the values of Insight Maker in R and Julia", {
  statements <- c(
    "x <- 0\nFor i From 1 To 9 By 2\n x <- x + i\nEnd Loop\nx + 0 * [S]",
    # The end is only known during the simulation
    "x <- 0\nFor i From 1 To [Big Y]\n x <- x + i\nEnd Loop\nx + 0 * [S]",
    "v <- {1, 2, 3}\nv{2} <- 10\nSum(v) + 0 * [S]",
    "a, b <- {5, 6}\na * b + 0 * [S]",
    "If [S] > 0 Then\n Return 5\nEnd If\n3"
  )
  model <- import_equations(statements)
  for (language in c("R", "Julia")) {
    if (language == "Julia") skip_if_julia_not_ready()
    df <- as.data.frame(silence(simulate(sim_settings(model, language = language, stop = 1), only_stocks = FALSE)))
    df <- df[df[["time"]] == 0, ]
    expect_equal(df[["value"]][match(paste0("eqn", 1:5), df[["variable"]])], c(25, 6, 14, 30, 5), info = language)
  }
})

# ---- Delays ----

# The values are from Insight Maker's own engine (version 9.0.0 of the npm package simulation)
test_that("delays give the values of Insight Maker in R and Julia", {
  eqns <- c(
    "Smooth(Years, 3)",
    "SmoothN(Years + 1, 3, 2, 5)",
    "Delay1(Years^2 + 1, 4)",
    # A period that changes
    "Delay3(Years, 2 + Years / 5, [X] + 2)",
    # A delay of another delay
    "[eqn1].DelayN([X] * 2, 1 + 1)",
    "2 * Smooth([eqn1] - 1, [X] + 1) - Delay1([eqn3], [X], 1) / 3",
    "Smooth(Pulse(2, 3, 1), 5, 0)",
    "Smooth(Pulse(2, 3), 5, 0)",
    # Two variables that depend on each other
    "[eqn10] + 1",
    "Smooth([eqn9], 9, 4)"
  )
  start <- c(0, 5, 1, 4, 0, -2.33333333, 0, 0, 5, 4)
  expected <- list(
    RK1 = c(
      start,
      1.08498454, 3.37099704, 2.81485617, 1.49615173, 0.116472339, -1.91656447, 0.548781579, 0.0500248657, 5.33333333, 4.33333333,
      7.10111034, 8.04667933, 50.0872536, 5.48858265, 3.66693976, -3.37180842, 0.148306250, 0.0121621745, 6.11111111, 5.11111111
    ),
    RK4 = c(
      start,
      1.10363834, 3.43603464, 2.88427034, 1.59696047, 0.131360747, -1.89603067, 0.551995048, 0.0163746094, 5.33333333, 4.33333333,
      7.10702198, 8.05557170, 50.3732801, 5.50394316, 3.69367994, -3.45858666, 0.138586271, 0.00403792898, 6.11111111, 5.11111111
    )
  )
  for (language in c("R", "Julia")) {
    if (language == "Julia") skip_if_julia_not_ready()
    for (algorithm in names(expected)) {
      model <- silence(import_equations(eqns, algorithm = algorithm))
      sim <- silence(simulate(sim_settings(model, language = language, vars = paste0("eqn", seq_along(eqns)))))
      df <- as.data.frame(sim, direction = "wide")
      values <- df[match(c(0, 3, 10), round(df[["time"]], 6)), paste0("eqn", seq_along(eqns))]
      expect_equal(c(t(values)), expected[[algorithm]], tolerance = 1e-8, info = paste(language, algorithm))
    }
  }
})

test_that("a loop of delays without an initial value is an error, as in Insight Maker", {
  model <- silence(import_equations(c("[eqn2] + 1", "Smooth([eqn1], 9)")))
  expect_error(simulate(model), "Circular dependency")
})

test_that("the initial value of a stock takes that of the delay", {
  model <- import_equations("5", stock = "Smooth([X], 2, 3) + Delay3([X], 2)")
  expect_equal(equation_of(model, "S"), "3 + X")
  expect_equal(sum(model[["variables"]][["type"]] %in% c("stock", "flow")), 1)
})
