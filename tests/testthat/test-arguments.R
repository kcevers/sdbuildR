# Argument checking and name capture (manuscript revision, Reviewer 2)

test_that("misspelled arguments are errors, with a suggestion", {
  sfm <- stockflow("sir")

  expect_error(update(sfm, susceptible, eqm = 5), "Did you mean `eqn`")
  expect_error(stock(sfm, x, eqm = 5), "unused argument")
  expect_error(sim_settings(sfm, stopp = 10), "Did you mean `stop`")
  expect_error(simulate(sfm, stopp = 10), "Did you mean `stop`")
  expect_error(ensemble(sfm, n = 2, stopp = 10), "Did you mean `stop`")
  expect_error(plot(sfm, colour = "red"), "Did you mean `colors`")
  # (`typ =` itself is partial-matched to `type` by R)
  expect_error(as.data.frame(sfm, tpye = "stock"), "Did you mean `type`")
  expect_error(meta(sfm, autor = "me"), "Did you mean `author`")
})

test_that("summary() has no other arguments", {
  sfm <- stockflow("sir")
  expect_error(summary(sfm, vars = "infected"), "Unknown argument `vars`")
  expect_error(summary(sfm, "infected"), "unnamed argument")
  expect_error(summary(simulate(sfm), vars = "infected"), "Unknown argument `vars`")
  expect_error(
    summary(ensemble(sfm, n = 2, quiet = TRUE), vars = "infected"),
    "Unknown argument `vars`"
  )
})

test_that("unknown argument messages name the argument", {
  # Used to print an empty name ("Unknown arguments passed to sim_settings(): .")
  expect_error(sim_settings(stockflow(), not_an_arg = 1), "not_an_arg")
})

test_that("plot methods accept their documented extra arguments", {
  sim <- simulate(stockflow("sir"), quiet = TRUE)
  expect_no_error(plot(sim, main = "Title", xlab = "x", ylab = "y", xlim = c(0, 10)))
  expect_error(plot(sim, colour = "red", lwd = 3), "Unknown argument")
})

test_that("meta() still accepts custom entries", {
  sfm <- meta(stockflow(), license = "MIT")
  expect_equal(sfm[["meta"]][["license"]], "MIT")
  expect_error(meta(stockflow(), "a", "b", "c", "d", "e", "f", "g", "h"), "unnamed")
})

test_that("type can still be given by position in update()", {
  sfm <- update(stockflow(), x, "stock", eqn = 100)
  expect_equal(sfm$variables$name, "x")
  expect_error(update(stockflow(), x, "stock", 100), "unnamed argument")
})

test_that("calls in name arguments are evaluated", {
  i <- 2
  sfm <- constant(stockflow(), paste0("k", i), eqn = 1)
  expect_equal(sfm$variables$name, "k2")

  # Building a model in a loop used to end in an internal error
  sfm <- stockflow()
  for (k in 1:4) sfm <- constant(sfm, paste0("k", k), eqn = !!k)
  expect_equal(sfm$variables$name, paste0("k", 1:4))
  expect_equal(sfm$variables$eqn, as.character(1:4))

  sfm <- stockflow() |> stock(c(paste0("s", 1:2), "s3"), eqn = 1)
  expect_equal(sfm$variables$name, c("s1", "s2", "s3"))
})

test_that("bare symbols that shadow an R object give a warning", {
  nm <- "energy"
  expect_warning(sfm <- stock(stockflow(), nm), "!!nm")
  expect_equal(sfm$variables$name, "nm")

  # The warning reports the variable that was created, so it is only given
  # once the variable exists
  expect_warning(flow(stockflow(), nm), "A new flow called `nm` was created")
  expect_warning(stock(stockflow(), nm), "name the stock `energy`")
  expect_no_warning(expect_error(update(stockflow(), nm), "does not exist"))

  i <- 2
  expect_warning(sfm <- constant(stockflow(), k, eqn = i), "!!i")
  expect_warning(constant(stockflow(), k, eqn = i), "does not exist in the model")
  expect_equal(sfm$variables$eqn, "i")

  # No warning when the symbol is a model variable, or is injected
  sfm <- stock(stockflow(), i, eqn = 1)
  expect_no_warning(constant(sfm, k, eqn = i))
  expect_no_warning(sfm2 <- stock(stockflow(), !!nm))
  expect_equal(sfm2$variables$name, "energy")

  # Objects from attached packages (e.g. base::letters) do not count
  expect_no_warning(stock(stockflow(), letters))
})
