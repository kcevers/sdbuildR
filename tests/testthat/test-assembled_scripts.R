test_that("assemble cache keeps canonical structure after invalidation", {
  sfm <- stockflow()
  sfm$assemble <- sfm$assemble[setdiff(
    names(sfm$assemble),
    c("eqn_cache", "summary", "run")
  )]

  sfm <- invalidate_assemble(sfm, "variables")

  expect_equal(length(sfm$assemble), length(empty_assemble()))
  expect_setequal(names(sfm$assemble), names(empty_assemble()))
})


test_that("pre_assemble_components() caches all R script components", {
  sfm <- stockflow("sir") |>
    sim_settings(language = "R", start = 0, stop = 10, dt = 0.1)

  # Editing does not generate code
  expect_null(sfm$assemble$language)
  sfm <- pre_assemble_components(sfm)

  # Check that all standard fields exist
  expect_equal(length(sfm$assemble), length(empty_assemble()))
  expect_setequal(names(sfm$assemble), names(empty_assemble()))

  expect_true(!is.null(sfm$assemble$language))
  expect_equal(sfm$assemble$language, "R")

  req_names <- names(empty_assemble())
  for (name in req_names) {
    expect_true(name %in% names(sfm$assemble))
    expect_false(is.null(sfm$assemble[[name]]))
  }

  expect_true(nzchar(sfm$assemble$times))
  expect_true(nzchar(sfm$assemble$static$script))
})

test_that("R script components persist through simulation", {
  sfm <- stockflow("sir") |>
    sim_settings(language = "R", start = 0, stop = 10, dt = 0.1)

  # Capture field names before simulate
  fields_before <- names(sfm$assemble)

  # Run simulation
  sim <- simulate(sfm, only_stocks = TRUE)

  # Check that NO NEW fields were added during simulate
  fields_after <- names(sim$object$assemble)
  expect_setequal(fields_before, fields_after)
  expect_equal(length(fields_after), length(empty_assemble()))

  # Check that components still exist in sim$object
  req_names <- names(empty_assemble())
  for (name in req_names) {
    expect_true(name %in% names(sim$object$assemble))
    expect_false(is.null(sim$object$assemble[[name]]))
  }

  expect_setequal(fields_before, names(sim$object$assemble))
  expect_true(sim$success)
})


test_that("R funcs are cached in assemble", {
  sfm <- stockflow() |>
    update("S", "stock", eqn = 100) |>
    update("I", "stock", eqn = 1) |>
    update("contact_rate", "constant", eqn = 0.5) |>
    custom_func(name = "infection_rate", eqn = "contact_rate * S * I") |>
    sim_settings(language = "R", start = 0, stop = 10, dt = 0.1) |>
    pre_assemble_components()

  expect_true(nzchar(sfm$assemble$funcs))
  expect_true(grepl("infection_rate", sfm$assemble$funcs, fixed = TRUE))

  # Check structure is preserved (test succeeds without simulating)
  expect_equal(length(sfm$assemble), length(empty_assemble()))
})


# Julia Script Assembly Tests ---------------------------------------------------

test_that("pre_assemble_components() caches the Julia model code", {
  sfm <- stockflow("sir") |>
    sim_settings(language = "Julia", start = 0, stop = 10, dt = 0.1) |>
    pre_assemble_components()

  expect_true(!is.null(sfm$assemble$language))
  expect_equal(sfm$assemble$language, "Julia")

  # Check that all standard fields exist (same as R)
  expect_equal(length(sfm$assemble), length(empty_assemble()))
  expect_setequal(names(sfm$assemble), names(empty_assemble()))

  # The model function, which records the auxiliaries and flows; the parts of
  # the R script are not made
  expect_match(sfm$assemble$ode, "function sdbuildR_ode!(", fixed = TRUE)
  expect_match(sfm$assemble$ode, "SystemDynamicsBuildR.record!(", fixed = TRUE)
  expect_equal(sfm$assemble$intermediaries$names, c("new_infections", "new_recoveries"))
  expect_equal(sfm$assemble$times, "")
  expect_equal(sfm$assemble$static$script, "")

  # Switching language leaves nothing of the other language
  sfm_r <- pre_assemble_components(sim_settings(sfm, language = "R"))
  expect_true(nzchar(sfm_r$assemble$times))
  expect_equal(sfm_r$assemble$intermediaries, list())
  sfm_jl <- pre_assemble_components(sim_settings(sfm_r, language = "Julia"))
  expect_equal(sfm_jl$assemble$times, "")
})

test_that("Julia script components persist through simulation", {
  skip_if_julia_not_ready()

  sfm <- stockflow("sir") |>
    sim_settings(language = "Julia", start = 0, stop = 10, dt = 0.1)

  # Capture field names before simulate
  fields_before <- names(sfm$assemble)

  # Trigger compilation
  sim <- simulate(sfm, only_stocks = TRUE)

  # Check that NO NEW fields were added during simulate
  fields_after <- names(sim$object$assemble)
  expect_equal(sort(fields_before), sort(fields_after))
  expect_equal(length(fields_after), length(empty_assemble()))

  # Check that components are still cached after simulate
  req_names <- names(empty_assemble())
  for (name in req_names) {
    expect_true(name %in% names(sim$object$assemble))
    expect_false(is.null(sim$object$assemble[[name]]))
  }

  expect_equal(sim$success, TRUE)
  expect_setequal(fields_before, names(sim$object$assemble))
})

test_that("Julia and R have identical assemble structure fields", {
  sfm_r <- stockflow("sir") |>
    sim_settings(language = "R", start = 0, stop = 10, dt = 0.1) |>
    pre_assemble_components()

  sfm_julia <- stockflow("sir") |>
    sim_settings(language = "Julia", start = 0, stop = 10, dt = 0.1) |>
    pre_assemble_components()

  # Both should have identical field names
  expect_equal(sort(names(sfm_r$assemble)), sort(names(sfm_julia$assemble)))
  expect_equal(length(sfm_r$assemble), length(empty_assemble()))
  expect_equal(length(sfm_julia$assemble), length(empty_assemble()))
})


test_that("Julia equations differ from R equations in cached components", {
  skip_if_julia_not_ready()

  sfm_r <- stockflow("sir") |>
    sim_settings(language = "R", start = 0, stop = 10, dt = 0.1)

  sfm_julia <- stockflow("sir") |>
    sim_settings(language = "Julia", start = 0, stop = 10, dt = 0.1)

  # Check that variables have different eqn_str for R vs Julia
  susceptible_r <- sfm_r$variables[sfm_r$variables$name == "susceptible", "eqn_str"]
  susceptible_julia <- sfm_julia$variables[sfm_julia$variables$name == "susceptible", "eqn_str"]

  # R and Julia should produce different equation strings
  expect_false(identical(susceptible_r, susceptible_julia))
})


test_that("cache invalidates when sim_settings parameters change", {
  sfm <- stockflow() |>
    update(name = "S", type = "stock", eqn = "100") |>
    update(name = "births", type = "flow", eqn = "0.1 * S", to = "S")

  # Initial sim_settings
  sfm1 <- sim_settings(sfm, language = "R", start = 0, stop = 10, dt = 0.1) |>
    pre_assemble_components()
  cache1 <- sfm1$assemble

  # Change dt
  sfm2 <- sim_settings(sfm1, dt = 0.01)
  expect_null(sfm2$assemble$input_hash)
  sfm2 <- pre_assemble_components(sfm2)
  cache2 <- sfm2$assemble

  # Cache should be regenerated (dt affects time sequence)
  expect_true(!is.null(cache2$times))
  # Times script should be different due to different dt
  expect_false(identical(cache1$times, cache2$times))
})
