# Tests for the assembly cache: code is generated when a model is run, not when
# it is edited, and is reused while the model stays the same.


test_that("invalidate_assemble clears the canonical cache for every category", {
  skip_on_cran()
  categories <- c(
    "all", "variables", "static", "dynamic", "times", "funcs",
    "nonneg", "unit_tests"
  )

  for (category in categories) {
    sfm <- pre_assemble_components(stockflow("sir"))
    sfm <- invalidate_assemble(sfm, category)

    expect_empty_assemble_cache(sfm[["assemble"]])
  }
})


test_that("editing a model leaves code generation to simulate()", {
  sfm <- stockflow("sir")
  expect_empty_assemble_cache(sfm[["assemble"]])

  sfm <- update(sfm, "contact_rate", eqn = 20) |> sim_settings(stop = 20)
  expect_empty_assemble_cache(sfm[["assemble"]])

  sim <- simulate(sfm)
  expect_false(is.null(sim[["object"]][["assemble"]][["input_hash"]]))
  expect_true(nzchar(sim[["object"]][["assemble"]][["times"]]))

  # Edits to an assembled model clear the cache again
  sfm2 <- update(sim[["object"]], "contact_rate", eqn = 30)
  expect_empty_assemble_cache(sfm2[["assemble"]])
})


test_that("codegen sim_settings changes rebuild the base cache", {
  sfm1 <- stockflow("sir") |>
    sim_settings(language = "R", stop = 10) |>
    pre_assemble_components()
  hash1 <- sfm1[["assemble"]][["input_hash"]]
  times1 <- sfm1[["assemble"]][["times"]]

  sfm2 <- sim_settings(sfm1, stop = 200)
  expect_null(sfm2[["assemble"]][["input_hash"]])

  sfm2 <- pre_assemble_components(sfm2)
  expect_false(is.null(sfm2[["assemble"]][["input_hash"]]))
  expect_false(identical(hash1, sfm2[["assemble"]][["input_hash"]]))
  expect_false(identical(times1, sfm2[["assemble"]][["times"]]))
})


test_that("runtime-only sim_settings do not change the base cache hash", {
  sfm <- stockflow("sir") |>
    sim_settings(language = "R", start = 0, stop = 10, dt = 0.1) |>
    pre_assemble_components()
  hash <- sfm[["assemble"]][["input_hash"]]
  expect_false(is.null(hash))

  expect_identical(sim_settings(sfm, only_stocks = FALSE)[["assemble"]][["input_hash"]], hash)
  expect_identical(sim_settings(sfm, vars = c("susceptible"))[["assemble"]][["input_hash"]], hash)
  expect_identical(sim_settings(sfm, seed = 1)[["assemble"]][["input_hash"]], hash)
  expect_identical(sim_settings(sfm, save_sims = TRUE)[["assemble"]][["input_hash"]], hash)
})


test_that("model edits rebuild the base cache conservatively", {
  sfm1 <- pre_assemble_components(stockflow("sir"))
  hash1 <- sfm1[["assemble"]][["input_hash"]]

  sfm2 <- update(sfm1, recovered, eqn = 200)
  expect_empty_assemble_cache(sfm2[["assemble"]])

  sfm2 <- pre_assemble_components(sfm2)
  expect_false(is.null(sfm2[["assemble"]][["input_hash"]]))
  expect_false(identical(hash1, sfm2[["assemble"]][["input_hash"]]))
  expect_false(is.null(sfm2[["assemble"]][["ordering"]]))
  expect_true(nzchar(sfm2[["assemble"]][["times"]]))
})


test_that("conservative invalidation produces same simulation as full invalidation", {
  sfm <- stockflow("sir") |>
    sim_settings(stop = 50)

  sim1 <- simulate(sfm)
  sfm_cached <- sim1$object

  sfm2 <- update(sfm_cached, "contact_rate", eqn = "20")
  sim2 <- simulate(sfm2)

  sfm3 <- update(sfm_cached, "contact_rate", eqn = "20")
  sfm3 <- invalidate_assemble(sfm3, "all")
  sim3 <- simulate(sfm3)

  expect_equal(sim2$df$value, sim3$df$value)
  expect_equal(sim2$df$variable, sim3$df$variable)
  expect_equal(sim2$df$time, sim3$df$time)
})


test_that("pre_assemble_components populates summary cache", {
  sfm <- pre_assemble_components(stockflow("sir"))
  expect_false(is.null(sfm[["assemble"]][["summary"]]))
  expect_true(is.list(sfm[["assemble"]][["summary"]]))
  expect_equal(sfm[["assemble"]][["summary"]][["zero_equations"]][["problem"]], "warning")
})


test_that("invalidate_assemble clears summary", {
  sfm <- pre_assemble_components(stockflow("sir"))
  sfm <- invalidate_assemble(sfm, "variables")
  expect_null(sfm[["assemble"]][["summary"]])
})


test_that("running an unchanged model again reuses the generated code", {
  sfm <- stockflow("sir") |> sim_settings(stop = 5)
  with_test <- unit_test(sfm, expr = all(susceptible >= 0))
  sim1 <- simulate(sfm)

  # From here on, generating code fails
  local_mocked_bindings(order_equations = function(...) stop("generated again"))

  sim2 <- simulate(sfm)
  expect_equal(sim2[["df"]], sim1[["df"]])
  expect_no_error(export_model(sfm, format = "deSolve"))

  # Settings applied after code generation, and the model's description, are
  # not part of the code
  expect_no_error(simulate(sfm, only_stocks = FALSE, seed = 3))
  expect_no_error(simulate(meta(sfm, name = "Another name")))

  # Anything the code or the diagnostics depend on is
  expect_error(simulate(sim_settings(sfm, stop = 6)), "generated again")
  expect_error(simulate(update(sfm, "contact_rate", eqn = 20)), "generated again")
  expect_error(simulate(with_test), "generated again")
})


test_that("reused code is identical to code generated from scratch", {
  sfm <- stockflow("predator_prey") |>
    update("extra", type = "stock", eqn = "1")

  the_assembled[["models"]] <- NULL
  fresh <- pre_assemble_components(sfm)
  expect_length(the_assembled[["models"]], 1)

  kept <- pre_assemble_components(sfm)
  expect_identical(kept, fresh)
})


test_that("at most 10 assembled models are kept", {
  the_assembled[["models"]] <- NULL
  sfm <- stockflow() |> stock("X", eqn = 1) |> flow("out", eqn = "k * X", from = "X")
  for (k in 1:12) pre_assemble_components(constant(sfm, "k", eqn = !!k))
  expect_length(the_assembled[["models"]], 10)
})
