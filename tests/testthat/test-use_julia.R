test_that("use_julia() works", {
  skip_if_julia_not_ready()

  # Stop Julia
  expect_no_error(expect_no_warning(JuliaConnectoR::stopJulia()))

  # This starts Julia
  expect_true(is_julia_working())
  expect_true(is_julia_version_ok())

  # Check if environment was initialized; now this should be false
  expect_false(is_julia_init())

  # Set up environment
  expect_no_error(expect_no_warning(expect_message(use_julia())))

  # But the environment should be installed after calling use_julia()
  expect_true(is_julia_env_setup())
  expect_true(is_julia_init())

  # Close Julia again
  expect_no_error(expect_no_warning(use_julia(stop = TRUE)))

  # Start Julia again
  expect_no_error(expect_no_warning(expect_message(use_julia())))
  expect_true(is_julia_working())
  expect_true(is_julia_env_setup())
  expect_true(is_julia_init())

  # Restart Julia
  expect_no_error(expect_no_warning(expect_message(use_julia(restart = TRUE))))
  expect_true(is_julia_working())
  expect_true(is_julia_env_setup())
  expect_true(is_julia_init())
})

test_that("julia_eval() works", {
  skip_if_julia_not_ready()

  # Stop Julia
  expect_no_error(expect_no_warning(expect_message(use_julia(stop = TRUE))))

  # Calling julia_eval should start new Julia session quietly
  expect_no_message(expect_no_warning(expect_no_error(julia_eval("1 + 1"))))

  # Clean up
  JuliaConnectoR::stopJulia()
})


test_that("use_julia() with threads works", {
  skip_if_julia_not_ready()
  old_threads <- Sys.getenv("JULIA_NUM_THREADS")
  get_threads <- function() as.integer(julia_eval("string(Threads.nthreads())"))

  # Set to 2 threads
  nthreads <- 2
  expect_no_error(use_julia(nthreads = nthreads))

  # Should not change global environment variable
  expect_equal(Sys.getenv("JULIA_NUM_THREADS"), old_threads)
  actual_threads <- get_threads()
  expect_equal(actual_threads, nthreads)
  expect_true(.sdbuildR_env[["jl"]][["use_threads"]])

  # If Julia was already running, it should restart and change the number of threads
  nthreads <- 4
  expect_no_error(use_julia(nthreads = nthreads))
  expect_equal(Sys.getenv("JULIA_NUM_THREADS"), old_threads)
  actual_threads <- get_threads()
  expect_equal(actual_threads, nthreads)
  expect_true(.sdbuildR_env[["jl"]][["use_threads"]])

  # Stopping Julia should reset the number of threads
  expect_no_error(use_julia(stop = TRUE))
  expect_equal(Sys.getenv("JULIA_NUM_THREADS"), old_threads)
  expect_false(.sdbuildR_env[["jl"]][["use_threads"]])

  # This will start Julia again, but should not use threads
  actual_threads <- get_threads()
  if (is.na(old_threads) || old_threads == "") {
    expect_equal(actual_threads, 1)
  } else {
    expect_equal(actual_threads, as.numeric(old_threads))
  }
})


test_that("find_manifest_julia_version() parses the julia_version field", {
  # v2.0 Manifest.toml records the Julia version that resolved the environment
  manifest <- tempfile()
  on.exit(unlink(manifest))
  writeLines(c('julia_version = "1.10.4"', 'manifest_format = "2.0"'), manifest)
  expect_equal(find_manifest_julia_version(manifest), "1.10.4")

  # Older manifests without the field should return NULL (check is skipped)
  no_field <- tempfile()
  on.exit(unlink(no_field), add = TRUE)
  writeLines('manifest_format = "1.0"', no_field)
  expect_null(find_manifest_julia_version(no_field))

  # Missing file should return NULL
  expect_null(find_manifest_julia_version(tempfile()))
})


test_that("julia_version_compatible() compares major and minor versions", {
  # Same major and minor is compatible, regardless of patch
  expect_true(julia_version_compatible("1.10.4", "1.10.9"))
  expect_true(julia_version_compatible("1.10.0", "1.10.0"))

  # Differing minor or major is incompatible
  expect_false(julia_version_compatible("1.10.4", "1.11.0"))
  expect_false(julia_version_compatible("1.10.4", "2.10.4"))

  # Unparseable versions should not block the user
  expect_true(julia_version_compatible("not-a-version", "1.10.4"))
})


test_that("Project.toml hash drift is detected", {
  # The shipped Project.toml should produce a stable, non-NA hash
  h <- project_toml_hash()
  expect_false(is.na(h))
  expect_identical(h, project_toml_hash())

  # Missing marker should not block (other version checks still apply)
  tmp <- tempfile()
  expect_true(is_julia_env_marker_current(tmp, h))

  # Matching hash is current; differing hash is stale
  writeLines(c("sdbuildR_version: 9.9.9", paste0("project_toml_md5: ", h)), tmp)
  on.exit(unlink(tmp))
  expect_true(is_julia_env_marker_current(tmp, h))
  expect_false(is_julia_env_marker_current(tmp, "deadbeef"))
})


test_that("install_julia_env() works", {
  skip_if_julia_not_ready()
  # skip_if(interactive())
  skip_if_no_internet()

  # Install into a temporary directory, never the user's real environment: this
  # test removes the environment, and an interrupted or offline run would
  # otherwise leave the user without one. Packages come from the shared Julia
  # depot, so this mostly re-resolves rather than re-downloads.
  tmp_env <- withr::local_tempdir("sdbuildR-julia-env-")
  local_mocked_bindings(julia_env_dir = function() tmp_env)
  withr::defer({
    # The Julia session was pointed at the temporary environment; make the next
    # use_julia() start fresh against the real one.
    try(JuliaConnectoR::stopJulia(), silent = TRUE)
    .sdbuildR_env[["jl"]][["env_checked"]] <- FALSE
    .sdbuildR_env[["jl"]][["initialized"]] <- FALSE
  })

  manifest_exists <- function() {
    file.exists(file.path(julia_env_dir(), "Manifest.toml"))
  }
  marker_exists <- function() {
    file.exists(julia_env_marker_file())
  }
  # Any sdbuildR-created file left behind in the environment directory
  env_files_exist <- function() {
    d <- julia_env_dir()
    file.exists(file.path(d, "Manifest.toml")) ||
      file.exists(file.path(d, "Project.toml")) ||
      file.exists(julia_env_marker_file())
  }

  # Test installation: environment, manifest, and provenance marker all created
  expect_no_error(install_julia_env())
  expect_true(manifest_exists())
  expect_true(marker_exists())

  # Removal cleans up *all* created files (no leftovers in R_user_dir)
  expect_no_error(install_julia_env(remove = TRUE))
  expect_false(manifest_exists())
  expect_false(marker_exists())
  expect_false(env_files_exist())
  expect_false(dir.exists(julia_env_dir()))
  expect_false(is_julia_env_setup(error = FALSE))
  expect_false(is_julia_env_setup(error = FALSE, force = TRUE))

  # Removing again should not cause an error, and should say so rather than claiming it
  # removed an environment that was not there.
  expect_message(expect_no_error(install_julia_env(remove = TRUE)), "no need to remove")
  expect_false(env_files_exist())

  # Install again and check that environment is ready
  expect_no_error(install_julia_env())
  expect_true(manifest_exists())
  expect_true(marker_exists())
  expect_true(is_julia_env_setup())
  expect_true(is_julia_env_setup(force = TRUE))
})

test_that("jl_startup_opts() does not point Julia at a missing environment", {
  # If the environment is not installed there is nothing to activate, and pointing Julia
  # at the missing directory is actively harmful: JuliaConnectoR's `import Tables` would
  # make Julia install Tables into it, recreating an environment that was just removed.
  withr::with_envvar(c(JULIACONNECTOR_JULIAOPTS = ""), {
    local_mocked_bindings(julia_env_dir = function() file.path(tempdir(), "no-such-env"))
    opts <- jl_startup_opts()
    expect_false(grepl("--project=", opts, fixed = TRUE))
    expect_match(opts, "--startup-file=no", fixed = TRUE)
  })
})

test_that("jl_startup_opts() activates the sdbuildR environment without permanently changing user options", {
  # Julia is not needed: this is pure string construction. It does depend on whether the
  # environment is installed, though, so this test states which case it is exercising.
  env_installed <- file.exists(file.path(julia_env_dir(), "Manifest.toml"))
  skip_if_not(env_installed, "Julia environment not installed")

  withr::with_envvar(c(JULIACONNECTOR_JULIAOPTS = ""), {
    opts <- jl_startup_opts()
    expect_match(opts, "--project=", fixed = TRUE)
    expect_match(opts, jl_path(julia_env_dir()), fixed = TRUE)
    expect_match(opts, "--startup-file=no", fixed = TRUE)
  })

  # Options the user set are kept. Note this deliberately uses an option that does not
  # affect Julia's precompilation cache key: flags like -O or --check-bounds do, and
  # would make Julia recompile the whole environment under a second cache key.
  withr::with_envvar(c(JULIACONNECTOR_JULIAOPTS = "--history-file=no"), {
    opts <- jl_startup_opts()
    expect_match(opts, "--history-file=no", fixed = TRUE)
    expect_match(opts, "--project=", fixed = TRUE)
    expect_match(opts, "--startup-file=no", fixed = TRUE)
  })

  # ... and flags they set themselves are not overridden.
  withr::with_envvar(
    c(JULIACONNECTOR_JULIAOPTS = "--project=@myenv --startup-file=yes"),
    {
      opts <- jl_startup_opts()
      expect_equal(lengths(regmatches(opts, gregexpr("--project=", opts))), 1L)
      expect_match(opts, "--project=@myenv", fixed = TRUE)
      expect_match(opts, "--startup-file=yes", fixed = TRUE)
      expect_false(grepl("--startup-file=no", opts, fixed = TRUE))
    }
  )
})


test_that("use_julia() does not leak JULIACONNECTOR_JULIAOPTS", {
  skip_if_julia_not_ready()

  # Unset: must stay unset.
  withr::with_envvar(c(JULIACONNECTOR_JULIAOPTS = NA), {
    expect_no_error(use_julia(quiet = TRUE))
    expect_equal(Sys.getenv("JULIACONNECTOR_JULIAOPTS"), "")
  })

  # Set by the user: must come back unchanged.
  withr::with_envvar(c(JULIACONNECTOR_JULIAOPTS = "--history-file=no"), {
    expect_no_error(use_julia(quiet = TRUE))
    expect_equal(Sys.getenv("JULIACONNECTOR_JULIAOPTS"), "--history-file=no")
  })

  JuliaConnectoR::stopJulia()
})


test_that("use_julia() starts Julia with the sdbuildR environment already active", {
  skip_if_julia_not_ready()

  use_julia(restart = TRUE, quiet = TRUE)

  # --project is applied at start-up, so the environment is active without
  # run_init_julia_env() having to call Pkg.activate().
  active <- julia_eval("string(something(Base.active_project(), \"\"))")
  expect_equal(
    normalizePath(active, winslash = "/", mustWork = FALSE),
    norm_path(file.path(julia_env_dir(), "Project.toml"))
  )

  # Tables must resolve to the real package. JuliaConnectoR falls back to a stub
  # (dummy_tables.jl) when `import Tables` fails, which would silently break data
  # transfer, so it has to be a direct dependency of the environment.
  expect_false(grepl("dummy_tables", julia_eval("string(pathof(Tables))"), fixed = TRUE))

  JuliaConnectoR::stopJulia()
})

test_that("install_julia_env() fails gracefully when the download fails", {
  # setup.jl is the one step that needs the internet: it installs
  # SystemDynamicsBuildR.jl from GitHub and resolves the rest from the Julia registry.
  # Simulate that failing and check the user gets an explanation rather than a raw Julia
  # stacktrace.
  #
  # julia_env_dir() is redirected at a temporary directory so this cannot touch the real
  # environment - install_julia_env() deletes the directory before it gets as far as the
  # download. Julia itself is never started, since julia_eval() is mocked.
  tmp_env <- file.path(tempdir(), "sdbuildR-graceful-test")
  on.exit(unlink(tmp_env, recursive = TRUE, force = TRUE), add = TRUE)

  local_mocked_bindings(
    julia_env_dir = function() tmp_env,
    has_internet = function() FALSE,
    julia_eval = function(string, ...) {
      if (grepl("setup.jl", string, fixed = TRUE)) {
        stop("Evaluation in Julia failed. failed to clone from https://github.com/...")
      }
      # Everything else this reaches is a probe: the liveness check and the version query.
      if (grepl("VERSION", string, fixed = TRUE)) "99.0.0" else "0"
    }
  )

  expect_error(install_julia_env(), "Could not install the Julia environment")

  # The underlying Julia error is kept, so the cause is still diagnosable ...
  expect_error(install_julia_env(), "failed to clone")

  # ... and being offline is named as the likely cause rather than blaming GitHub.
  expect_error(install_julia_env(), "You appear to be offline")
})

test_that("julia_env_missing_deps() spots an incomplete environment", {
  # Pure file comparison against the shipped Project.toml, so no Julia is involved.
  # This is the check that stops a partial environment passing is_julia_env_setup():
  # before it existed, an environment missing packages that init.jl loads was reported
  # as up to date, install_julia_env() skipped the rebuild, and Julia failed later with
  # a raw "package not found" error.
  env <- withr::local_tempdir()
  local_mocked_bindings(julia_env_dir = function() env)

  shipped <- system.file("Project.toml", package = "sdbuildR")
  skip_if_not(nzchar(shipped) && file.exists(shipped))

  project <- readLines(shipped, warn = FALSE)
  deps_start <- which(trimws(project) == "[deps]")
  headers <- which(startsWith(trimws(project), "["))
  deps_end <- headers[headers > deps_start][1]
  deps <- trimws(sub("=.*$", "", project[(deps_start + 1):(deps_end - 1)]))
  deps <- deps[nzchar(deps)]
  expect_gt(length(deps), 1)

  manifest <- file.path(env, "Manifest.toml")

  # A Manifest listing every declared dependency is complete.
  writeLines(paste0("[[deps.", deps, "]]"), manifest)
  expect_equal(julia_env_missing_deps(), character())

  # Drop one and it is named, so the error message can be specific.
  dropped <- deps[[length(deps)]]
  writeLines(paste0("[[deps.", setdiff(deps, dropped), "]]"), manifest)
  expect_equal(julia_env_missing_deps(), dropped)

  # Extra packages in the Manifest are fine - it also records indirect dependencies.
  writeLines(c(paste0("[[deps.", deps, "]]"), "[[deps.SomeIndirectDep]]"), manifest)
  expect_equal(julia_env_missing_deps(), character())

  # No Manifest at all is handled by the separate "not set up" check, not this one.
  unlink(manifest)
  expect_equal(julia_env_missing_deps(), character())
})
