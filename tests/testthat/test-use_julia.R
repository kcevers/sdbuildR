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

  # Install into a temporary folder, never the user's real environments: this
  # test removes them, and an interrupted or offline run would otherwise leave
  # the user without one. Packages come from the shared Julia depot, so this
  # mostly re-resolves rather than re-downloads.
  tmp_root <- withr::local_tempdir("sdbuildR-julia-root-")
  local_mocked_bindings(julia_env_root = function() tmp_root)
  withr::defer({
    # The Julia session was pointed at the temporary environment; make the next
    # use_julia() start fresh against the real one.
    try(stop_julia_session(), silent = TRUE)
  })

  # An environment for another Julia version is removed once this one is ready.
  old_env <- file.path(tmp_root, "v1.0")
  dir.create(old_env)
  writeLines('julia_version = "1.0.5"', file.path(old_env, "Manifest.toml"))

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

  # Test installation: environment, manifest, and provenance marker all created, in
  # the folder for the running Julia version
  expect_message(install_julia_env(), "Removed the .*environment for Julia 1.0")
  expect_true(manifest_exists())
  expect_true(marker_exists())
  expect_equal(
    basename(julia_env_dir()),
    paste0("v", julia_minor_version(julia_eval("string(VERSION)")))
  )
  expect_false(dir.exists(old_env))

  # Removal cleans up *all* created files (no leftovers in R_user_dir)
  expect_no_error(install_julia_env(remove = TRUE))
  expect_false(manifest_exists())
  expect_false(marker_exists())
  expect_false(env_files_exist())
  expect_false(dir.exists(julia_env_dir()))
  expect_false(dir.exists(tmp_root))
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
    local_mocked_bindings(
      julia_env_root = function() file.path(tempdir(), "no-such-root"),
      julia_env_dir = function() file.path(tempdir(), "no-such-env")
    )
    opts <- jl_startup_opts()
    expect_no_match(opts, "no-such-env", fixed = TRUE)
    # Nor at the user's own environment, in which JuliaConnectoR would install Tables
    expect_match(opts, "--project=[^ ]*sdbuildR-julia-start")
    expect_match(opts, "--startup-file=no", fixed = TRUE)
  })
})

test_that("jl_startup_opts() does not point Julia at a damaged environment", {
  # Julia cannot start with it, and JuliaConnectoR would wait for a minute
  env <- withr::local_tempdir("damaged-env-")
  local_mocked_bindings(julia_env_dir = function() env)
  manifest <- file.path(env, "Manifest.toml")
  file.copy(system.file("Project.toml", package = "sdbuildR"), env)
  complete <- c('julia_version = "1.12.7"', "[[deps.SystemDynamicsBuildR]]", "[[deps.Tables]]")
  withr::with_envvar(c(JULIACONNECTOR_JULIAOPTS = ""), {
    writeLines(complete, manifest)
    expect_match(jl_startup_opts(), "damaged-env-")
    for (damaged in list("not toml [[", character(), complete[-1], complete[-3])) {
      writeLines(damaged, manifest)
      expect_no_match(jl_startup_opts(), "damaged-env-")
    }
    writeLines(complete, manifest)
    unlink(file.path(env, "Project.toml"))
    expect_no_match(jl_startup_opts(), "damaged-env-")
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
    julia_env_root = function() file.path(tempdir(), "sdbuildR-graceful-root"),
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


test_that("environments are kept per Julia minor version", {
  expect_equal(julia_minor_version("1.13.5"), "1.13")
  expect_equal(julia_minor_version("1.10.12"), "1.10")
  expect_true(is.na(julia_minor_version(NA_character_)))
  expect_true(is.na(julia_minor_version("not a version")))

  expect_equal(julia_env_folder_name("1.13.5"), "v1.13")
  expect_equal(julia_env_folder_name(NA_character_), "unknown")

  root <- withr::local_tempdir()
  local_mocked_bindings(
    julia_env_root = function() root,
    julia_version = function() "1.13.5"
  )
  expect_equal(julia_env_dir(), file.path(root, "v1.13"))
  expect_true(julia_env_in_root(julia_env_dir()))
  expect_false(julia_env_in_root(file.path(tempdir(), "elsewhere")))
})

test_that("julia_version() asks Julia once and is reset when Julia stops", {
  # This test changes sdbuildR's record of the Julia session; stopping Julia afterwards
  # leaves a clean state, with the real version found again at the next start.
  withr::defer(stop_julia_session())
  probes <- 0
  local_mocked_bindings(probe_julia_version = function() {
    probes <<- probes + 1
    "1.13.5"
  })

  stop_julia_session()
  expect_equal(julia_version(), "1.13.5")
  expect_equal(julia_version(), "1.13.5")
  expect_equal(probes, 1)

  # Stopping Julia forgets the version: the next session may run another one.
  stop_julia_session()
  expect_null(.sdbuildR_env[["jl"]][["version"]])
  expect_false(.sdbuildR_env[["jl"]][["env_checked"]])
  expect_equal(julia_version(), "1.13.5")
  expect_equal(probes, 2)
})

test_that("probe_julia_version() returns NA when Julia cannot be run", {
  local_mocked_bindings(julia_executable = function() "no-such-julia-executable")
  expect_true(is.na(probe_julia_version()))
})

test_that("remove_unused_julia_envs() removes environments for other Julia versions", {
  make_root <- function() {
    root <- withr::local_tempdir(.local_envir = parent.frame())
    for (v in c("v1.11", "v1.12", "v1.13")) {
      dir.create(file.path(root, v))
      writeLines("", file.path(root, v, "Manifest.toml"))
    }
    # Left over from the layout before environments were kept per Julia version
    writeLines("", file.path(root, "Manifest.toml"))
    root
  }
  ls_root <- function() list.files(root, all.files = TRUE, no.. = TRUE)

  root <- make_root()
  local_mocked_bindings(julia_env_root = function() root)
  withr::local_envvar(SDBUILDR_KEEP_JULIA_ENVS = NA)
  expect_message(
    removed <- remove_unused_julia_envs(keep = file.path(root, "v1.13")),
    "for Julia 1.11 and 1.12"
  )
  expect_equal(removed, c("1.11", "1.12"))
  expect_equal(ls_root(), "v1.13")
  expect_equal(julia_env_versions(), "1.13")

  # Kept on request, with the old layout's files, for an older sdbuildR.
  root <- make_root()
  withr::local_envvar(SDBUILDR_KEEP_JULIA_ENVS = "true")
  expect_no_message(
    expect_equal(remove_unused_julia_envs(keep = file.path(root, "v1.13")), character())
  )
  expect_setequal(ls_root(), c("Manifest.toml", "v1.11", "v1.12", "v1.13"))
  unlink(file.path(root, "Manifest.toml"))

  # Nothing is removed when the environment in use lives elsewhere, as in the tests.
  withr::local_envvar(SDBUILDR_KEEP_JULIA_ENVS = NA)
  outside <- withr::local_tempdir()
  expect_equal(remove_unused_julia_envs(keep = outside, quiet = TRUE), character())
  expect_setequal(ls_root(), c("v1.11", "v1.12", "v1.13"))
})

test_that("an environment in the old layout is moved into its version folder", {
  root <- withr::local_tempdir()
  local_mocked_bindings(julia_env_root = function() root)
  withr::local_envvar(SDBUILDR_KEEP_JULIA_ENVS = NA)
  files <- c("Project.toml", "Manifest.toml", "env_meta.dcf")
  write_legacy <- function() {
    writeLines("[deps]", file.path(root, "Project.toml"))
    writeLines('julia_version = "1.12.7"', file.path(root, "Manifest.toml"))
    writeLines("sdbuildR_version: 2.2.3", file.path(root, "env_meta.dcf"))
  }

  write_legacy()
  expect_true(migrate_legacy_julia_env())
  expect_equal(list.files(root), "v1.12")
  expect_setequal(list.files(file.path(root, "v1.12")), files)

  # Nothing left to move
  expect_false(migrate_legacy_julia_env())

  # An environment that already exists for that version is never overwritten.
  writeLines('julia_version = "1.12.1"', file.path(root, "Manifest.toml"))
  expect_false(migrate_legacy_julia_env())
  expect_equal(
    readLines(file.path(root, "v1.12", "Manifest.toml")),
    'julia_version = "1.12.7"'
  )

  # With SDBUILDR_KEEP_JULIA_ENVS=true it is copied, so an older sdbuildR that
  # uses the old layout keeps its environment.
  unlink(file.path(root, c(files, "v1.12")), recursive = TRUE)
  write_legacy()
  withr::local_envvar(SDBUILDR_KEEP_JULIA_ENVS = "true")
  expect_true(migrate_legacy_julia_env())
  expect_setequal(list.files(root), c(files, "v1.12"))
  expect_setequal(list.files(file.path(root, "v1.12")), files)
  expect_false(migrate_legacy_julia_env())
})

test_that("install_julia_env(remove = TRUE) removes all versions, and only sdbuildR's", {
  root <- file.path(withr::local_tempdir(), "julia")
  for (v in c("v1.12", "v1.13")) {
    dir.create(file.path(root, v), recursive = TRUE)
    writeLines("", file.path(root, v, "Manifest.toml"))
  }
  local_mocked_bindings(
    julia_env_root = function() root,
    julia_version = function() "1.13.5"
  )

  expect_message(install_julia_env(remove = TRUE), "removed")
  expect_false(dir.exists(root))

  # When the environment is redirected outside the folder (as the tests do), only it
  # is removed.
  dir.create(file.path(root, "v1.12"), recursive = TRUE)
  writeLines("", file.path(root, "v1.12", "Manifest.toml"))
  elsewhere <- withr::local_tempdir()
  writeLines("", file.path(elsewhere, "Manifest.toml"))
  local_mocked_bindings(julia_env_dir = function() elsewhere)

  expect_message(install_julia_env(remove = TRUE), "removed")
  expect_false(dir.exists(elsewhere))
  expect_true(file.exists(file.path(root, "v1.12", "Manifest.toml")))
})

test_that("offer_julia_env_install() only installs when an interactive user agrees", {
  root <- withr::local_tempdir()
  installs <- 0
  asked <- 0
  answer <- NA
  local_mocked_bindings(
    julia_env_root = function() root,
    julia_version = function() "1.13.5",
    install_julia_env = function(...) installs <<- installs + 1,
    ask_yes_no = function(msg) {
      asked <<- asked + 1
      answer
    }
  )

  # Not interactive (scripts, knitting, tests): don't even ask.
  withr::local_options(rlang_interactive = FALSE)
  expect_false(offer_julia_env_install())
  expect_equal(asked, 0)

  withr::local_options(rlang_interactive = TRUE)
  for (a in list(NA, FALSE)) {
    answer <- a
    expect_message(expect_false(offer_julia_env_install()), "Julia 1.13 has not been set up yet")
  }
  expect_equal(asked, 2)
  expect_equal(installs, 0)

  answer <- TRUE
  expect_message(expect_true(offer_julia_env_install()), "Julia 1.13")
  expect_equal(installs, 1)

  # An existing environment that fails the checks is called out of date.
  dir.create(file.path(root, "v1.13"))
  writeLines("", file.path(root, "v1.13", "Manifest.toml"))
  answer <- FALSE
  expect_message(offer_julia_env_install(), "out of date")
})

test_that("use_julia() offers to set up a missing environment, or stops with instructions", {
  # use_julia() records the session as started; reset that afterwards.
  withr::defer(stop_julia_session())
  root <- withr::local_tempdir()
  env_ready <- FALSE
  initialised <- FALSE
  installs <- 0
  local_mocked_bindings(
    julia_env_root = function() root,
    julia_version = function() "1.13.5",
    is_julia_init = function() initialised,
    is_julia_env_setup = function(force = FALSE, error = TRUE) {
      if (!env_ready && error) {
        cli::cli_abort("The Julia environment for sdbuildR has not been set up for Julia 1.13.")
      }
      env_ready
    },
    install_julia_env = function(...) {
      installs <<- installs + 1
      env_ready <<- TRUE
    },
    run_init_julia_env = function(...) initialised <<- TRUE,
    ask_yes_no = function(msg) TRUE
  )

  # Not interactive: an error that says what to do, and nothing is installed.
  withr::local_options(rlang_interactive = FALSE)
  expect_error(use_julia(quiet = TRUE), "has not been set up for Julia 1.13")
  expect_equal(installs, 0)

  # Interactive, and the user agrees: set up, then started.
  withr::local_options(rlang_interactive = TRUE)
  expect_message(use_julia(quiet = TRUE), "has not been set up yet")
  expect_equal(installs, 1)
  expect_true(initialised)
})
