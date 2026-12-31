# Test custom_func() function for creating and modifying func-type variables

test_that("custom_func() creates custom functions", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "parameter1", eqn = "5")
  df <- as.data.frame(sfm1, type = "func", properties = c("name", "eqn"))
  expect_equal(nrow(df), 1)
  expect_equal(df[["name"]], "parameter1")
  expect_equal(df[["eqn"]], "5")
})

test_that("custom_func() adds multiple funcs", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "param1", eqn = "5")
  sfm2 <- custom_func(sfm1, "param2", eqn = "10")
  sfm3 <- custom_func(sfm2, "param3", eqn = "param1 + param2")

  df <- as.data.frame(sfm3, type = "func")
  expect_equal(nrow(df), 3)
  expect_true("param1" %in% df[["name"]])
  expect_true("param2" %in% df[["name"]])
  expect_true("param3" %in% df[["name"]])
})

test_that("custom_func() modifies existing func equations", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "param1", eqn = "5")
  sfm2 <- custom_func(sfm1, "param1", eqn = "10")

  df <- as.data.frame(sfm2, type = "func", properties = c("name", "eqn"))
  expect_equal(df[["eqn"]], "10")
})

test_that("custom_func() validates function definitions (defaults at end)", {
  sfm <- stockflow()

  # Invalid: default arg not at end
  expect_error(
    custom_func(sfm, "bad_func", eqn = "function(x = 1, y) x + y"),
    "defaults have to be placed at the end"
  )

  # Valid: default arg at end
  sfm1 <- custom_func(sfm, "good_func", eqn = "function(x, y = 1) x + y")
  df <- as.data.frame(sfm1, type = "func")
  expect_equal(nrow(df), 1)
})


test_that("custom_func() sets documentation", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "birth_rate",
    eqn = "0.02",
    doc = "Annual birth rate per individual"
  )
  df <- as.data.frame(sfm1, type = "func", properties = c("name", "doc"))
  expect_equal(df[["doc"]], "Annual birth rate per individual")
})

test_that("discard() removes funcs", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "param1", eqn = "5")
  sfm2 <- custom_func(sfm1, "param2", eqn = "10")

  # Remove one func
  sfm3 <- discard(sfm2, "param1")
  df <- as.data.frame(sfm3, type = "func")
  expect_equal(nrow(df), 1)
  expect_equal(df[["name"]], "param2")
})

test_that("discard() removes multiple funcs", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "p1", eqn = "1")
  sfm2 <- custom_func(sfm1, "p2", eqn = "2")
  sfm3 <- custom_func(sfm2, "p3", eqn = "3")

  # Remove multiple
  sfm4 <- discard(sfm3, c("p1", "p3"))
  df <- as.data.frame(sfm4, type = "func")
  expect_equal(nrow(df), 1)
  expect_equal(df[["name"]], "p2")
})

test_that("discard() validates func existence", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "param1", eqn = "5")

  expect_error(
    discard(sfm1, "nonexistent"),
    "not exist"
  )
})

test_that("change_name() renames funcs", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "old_name", eqn = "5")
  sfm2 <- change_name(sfm1, "old_name", new_name = "new_name")

  df <- as.data.frame(sfm2, type = "func", properties = "name")
  expect_equal(df[["name"]], "new_name")
  expect_false("old_name" %in% df[["name"]])
})

test_that("custom_func() preserves variables", {
  sfm <- stockflow()

  sfm1 <- update(sfm, "Stock1", type = "stock")
  sfm2 <- custom_func(sfm1, "param1", eqn = "5")

  # Check both exist
  var_df <- as.data.frame(sfm2, type = "stock")
  func_df <- as.data.frame(sfm2, type = "func")

  expect_equal(nrow(var_df), 1)
  expect_equal(var_df[["name"]], "Stock1")
  expect_equal(nrow(func_df), 1)
  expect_equal(func_df[["name"]], "param1")
})

test_that("custom_func() can be used in variable equations", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, "rate", eqn = "0.05")
  sfm2 <- update(sfm1, "Stock1", type = "stock")
  sfm3 <- update(sfm2, "Flow1",
    type = "flow",
    eqn = "Stock1 * rate", from = "Stock1"
  )

  df <- as.data.frame(sfm3, type = "flow", properties = c("name", "eqn"))
  expect_match(df[["eqn"]], "rate")
})

test_that("custom_func() with empty model works", {
  sfm <- stockflow()

  # Should be able to add func to empty model
  sfm1 <- custom_func(sfm, "f1", eqn = "10")
  df <- as.data.frame(sfm1, type = "func")
  expect_equal(nrow(df), 1)
})

test_that("custom_func() returns the modified model", {
  sfm <- stockflow()

  result <- custom_func(sfm, "param1", eqn = "5")
  expect_s3_class(result, "stockflow")
  expect_true(is.list(result))
})

test_that("update() with type = 'func' works directly", {
  sfm <- stockflow()

  sfm1 <- update(sfm, "f", "func", eqn = "function(x) x * 2")
  df <- as.data.frame(sfm1, type = "func", properties = c("name", "eqn"))
  expect_equal(nrow(df), 1)
  expect_equal(df[["name"]], "f")
  expect_match(df[["eqn"]], "function")
})


## Non-standard evaluation (NSE)

test_that("custom_func() accepts unquoted function expressions", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, hills, eqn = function(x, slope, midpoint = 0.5) {
    x^slope / (midpoint^slope + x^slope)
  })

  df <- as.data.frame(sfm1, type = "func", properties = c("name", "eqn"))
  expect_equal(nrow(df), 1)
  expect_equal(df[["name"]], "hills")
  # eqn should be stored as a single string containing the function text
  expect_length(df[["eqn"]], 1)
  expect_true(grepl("function\\s*\\(", df[["eqn"]]))
})

test_that("update()/custom_func() handles bang-bang injection of simple values", {
  sfm <- stockflow()

  a <- 1
  sfm1 <- custom_func(sfm, fval, eqn = !!a)
  df <- as.data.frame(sfm1, type = "func", properties = c("name", "eqn"))
  expect_equal(df[["eqn"]], "1")
})

test_that("update()/custom_func() handles bang-bang injection of function objects", {
  sfm <- stockflow()

  a <- function(x) x^2
  sfm1 <- custom_func(sfm, fobj, eqn = !!a)
  df <- as.data.frame(sfm1, type = "func", properties = c("name", "eqn"))
  expect_length(df[["eqn"]], 1)
  expect_true(grepl("function", df[["eqn"]]))
})

test_that("c() calls still return character vectors", {
  sfm <- stockflow()

  sfm1 <- custom_func(sfm, c(a, b), eqn = c("1", "2"))
  df <- as.data.frame(sfm1, type = "func", properties = c("name", "eqn"))
  expect_equal(nrow(df), 2)
  expect_equal(df[["eqn"]], c("1", "2"))
})

test_that("custom functions can define variables inside their body", {
  run <- function(eqn) {
    sfm <- stockflow() |>
      stock(S, eqn = 1) |>
      custom_func(f, eqn = !!eqn) |>
      flow(inflow, eqn = "f(S, 2)", to = S) |>
      sim_settings(stop = 1, dt = 0.1)
    simulate(sfm)[["df"]]
  }

  expected <- run("function(x, y) x * y + 1")
  expect_equal(run("function(x, y) { z <- x * y; z + 1 }"), expected)
  expect_equal(run("function(x, y) { z = x * y; z + 1 }"), expected)
  expect_equal(run("function(x, y) { z <- 1; for (i in 1:2) z <- z + x * y / 2; z }"), expected)
  expect_equal(run("function(x, y) { g <- function(u) u * y; g(x) + 1 }"), expected)

  # A name that is defined nowhere is still reported
  expect_error(run("function(x, y) { z <- x * not_defined; z }"), "Undefined variable")
})

test_that("default arguments of custom functions can be calls", {
  sfm <- stockflow() |>
    stock(S, eqn = 1) |>
    constant(a, eqn = 3) |>
    custom_func(f, eqn = function(x, top = max(a, 1), bottom = min(0, 1)) x + top + bottom) |>
    flow(inflow, eqn = "f(S)", to = S) |>
    sim_settings(stop = 1, dt = 0.1, only_stocks = FALSE)
  df <- simulate(sfm)[["df"]]
  expect_equal(df[["value"]][df[["variable"]] == "inflow"][1], 1 + 3)

  expect_error(
    custom_func(stockflow(), f, eqn = function(x = max(1, 2), y) x + y),
    "defaults have to be placed at the end"
  )
})

test_that("custom functions and variables can use each other in any order", {
  sfm <- stockflow() |>
    stock(S, eqn = 0) |>
    custom_func(twice_k, eqn = "2 * k") |>
    custom_func(k, eqn = "double(2)") |>
    custom_func(double, eqn = function(x) 2 * x) |>
    flow(inflow, eqn = twice_k, to = S) |>
    sim_settings(stop = 0.2, dt = 0.1, only_stocks = FALSE)
  inflow <- function(object) subset(simulate(object)[["df"]], variable == "inflow")[["value"]]
  expect_equal(inflow(sfm), rep(8, 3))

  skip_if_julia_not_ready()
  expect_equal(inflow(sim_settings(sfm, language = "Julia")), rep(8, 3))
})

test_that("a function given as a constant is an error that names custom_func()", {
  expect_error(constant(stockflow(), f, eqn = "function(x) x"), "use `custom_func\\(\\)` instead")
})
