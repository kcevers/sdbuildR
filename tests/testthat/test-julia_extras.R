# The optional parts of the Julia environment (`extras`). Most tests use a pretend Julia
# that only writes the files Julia would write, so that every way in which an
# installation can go wrong is tested quickly, and without touching a real environment.

# Pretend Julia. `problem` is called with every piece of code, and may stop or interrupt.
local_fake_julia <- function(version = "1.12.7", env = parent.frame()) {
  fake <- new.env()
  fake$version <- version
  fake$problem <- function(code) NULL
  fake$log <- character()
  fake$dir <- NULL # the environment that is being made
  fake$loaded <- character() # packages loaded in the session
  fake$pkg_version <- P[["jl_pkg_version_github_release"]]
  fake$root <- file.path(withr::local_tempdir(.local_envir = env), "julia")

  install <- function(dir, pkgs, new) {
    manifest <- file.path(dir, "Manifest.toml")
    if (new) writeLines(sprintf('julia_version = "%s"', fake$version), manifest)
    for (pkg in pkgs) {
      v <- if (pkg == P[["jl_pkg_name"]]) fake$pkg_version else "1.0.0"
      cat(sprintf('\n[[deps.%s]]\nversion = "%s"\n', pkg, v), file = manifest, append = TRUE)
    }
  }
  installed <- function(pkg) {
    dir <- if (dir.exists(fake$dir)) fake$dir else julia_env_dir()
    check_manifest_for_pkg(file.path(dir, "Manifest.toml"), pkg)$installed
  }

  local_mocked_bindings(
    julia_env_root = function() fake$root,
    probe_julia_version = function() fake$version,
    has_internet = function() TRUE,
    stop_julia_session = function() {
      fake$loaded <- character()
      .sdbuildR_env[["jl"]][["env_checked"]] <- FALSE
      .sdbuildR_env[["jl"]][["version"]] <- NULL
      invisible()
    },
    julia_eval = function(string, ...) {
      fake$log <- c(fake$log, string)
      fake$problem(string)
      if (grepl("string(VERSION)", string, fixed = TRUE)) {
        return(fake$version)
      }
      if (grepl("^sdbuildR_env_path", string)) {
        fake$dir <- sub('.*"(.*)"', "\\1", string)
      } else if (grepl("^sdbuildR_extras", string)) {
        fake$extras <- regmatches(string, gregexpr('[A-Za-z]+(?=")', string, perl = TRUE))[[1]]
      } else if (grepl("setup.jl", string, fixed = TRUE)) {
        install(fake$dir, c(P[["jl_pkg_name"]], "Tables", fake$extras), new = TRUE)
      } else if (grepl("Pkg.add", string, fixed = TRUE)) {
        fake$dir <- sub('.*Pkg.activate\\("([^"]*)".*', "\\1", string)
        install(fake$dir, strsplit(gsub('.*Pkg.add\\(\\[(.*?)\\].*', "\\1", string, perl = TRUE), '[", ]+')[[1]][-1], new = FALSE)
      } else if (grepl("active_project", string, fixed = TRUE)) {
        return("false")
      } else if (grepl("^import ", string)) {
        for (pkg in strsplit(sub("^import ", "", string), ", ")[[1]]) {
          if (!installed(pkg)) stop("Package ", pkg, " not found")
          fake$loaded <- c(fake$loaded, pkg)
        }
      } else if (grepl("methods(", string, fixed = TRUE)) {
        return(if (length(fake$loaded) > 0 && !isTRUE(fake$no_method)) "true" else "false")
      }
      "0"
    },
    .env = env
  )
  withr::local_envvar(SDBUILDR_KEEP_JULIA_ENVS = NA, .local_envir = env)
  before <- .sdbuildR_env[["jl"]]
  withr::defer(.sdbuildR_env[["jl"]] <- before, envir = env)
  .sdbuildR_env[["jl"]][["version"]] <- NULL
  fake
}

ready <- function() isTRUE(is_julia_env_setup(force = TRUE, error = FALSE))
env_files <- function() {
  files <- list.files(julia_env_root(), recursive = TRUE, full.names = TRUE)
  stats::setNames(lapply(files, readLines), files)
}
has_bifurcations <- function() julia_extra_installed("bifurcations")
interrupt <- function() stop(structure(class = c("interrupt", "condition"), list(message = "", call = NULL)))
# As when the user presses Esc: not an error, so tryCatch(error = ) does not see it
stopped_by_user <- function(code) {
  tryCatch({ code; FALSE }, interrupt = function(e) TRUE)
}

test_that("names of extras are checked before anything is done", {
  fake <- local_fake_julia()
  expect_error(install_julia_env(extras = "bifurcation"), "Unknown extra.*bifurcation.*Available.*bifurcations")
  for (wrong in list(TRUE, FALSE, 1, NA_character_)) {
    expect_error(install_julia_env(extras = wrong), "must contain names of extras")
  }
  expect_error(install_julia_env(remove = TRUE, extras = "bifurcations"), "removes the whole Julia environment")
  expect_length(fake$log, 0)
  expect_identical(check_julia_extras(NULL), character())
  expect_identical(check_julia_extras(c("bifurcations", "bifurcations")), "bifurcations")
})

test_that("extras are not installed by default", {
  local_fake_julia()
  expect_message(install_julia_env(), "Julia environment installed")
  expect_true(ready())
  expect_false(has_bifurcations())
  expect_identical(saved_julia_extras(), character())
})

test_that("an extra is added without rebuilding the rest", {
  fake <- local_fake_julia()
  install_julia_env(quiet = TRUE)
  fake$log <- character()
  expect_message(install_julia_env(extras = "bifurcations"), "Installed the extra .*bifurcations")
  expect_false(any(grepl("setup.jl", fake$log, fixed = TRUE)))
  expect_true(ready() && has_bifurcations())
  expect_identical(saved_julia_extras(), "bifurcations")

  # Asking again does nothing
  fake$log <- character()
  expect_message(install_julia_env(extras = "bifurcations"), "already up to date")
  expect_message(install_julia_env(), "already up to date")
  expect_false(any(grepl("setup.jl|Pkg.add", fake$log)))
  expect_true(has_bifurcations())
})

test_that("extras can be installed together with the environment", {
  local_fake_julia()
  install_julia_env(extras = "bifurcations", quiet = TRUE)
  expect_true(ready() && has_bifurcations())
})

test_that("extras are kept when the environment is rebuilt", {
  fake <- local_fake_julia()
  install_julia_env(extras = "bifurcations", quiet = TRUE)

  # By the user. All at once, so that nothing is compiled twice
  fake$log <- character()
  install_julia_env(force = TRUE, quiet = TRUE)
  expect_equal(sum(grepl("setup.jl", fake$log)), 1)
  expect_false(any(grepl("Pkg.add", fake$log)))
  expect_true(ready() && has_bifurcations())

  # Another Project.toml in a new version of sdbuildR
  hash <- project_toml_hash()
  local_mocked_bindings(project_toml_hash = function() "other")
  expect_false(ready())
  install_julia_env(quiet = TRUE)
  expect_true(ready() && has_bifurcations())
  expect_identical(saved_julia_extras(), "bifurcations")

  # A new version of SystemDynamicsBuildR.jl is needed
  manifest <- file.path(julia_env_dir(), "Manifest.toml")
  writeLines(sub(fake$pkg_version, "0.0.1", readLines(manifest), fixed = TRUE), manifest)
  expect_false(ready())
  install_julia_env(quiet = TRUE)
  expect_true(ready() && has_bifurcations())
})

test_that("extras are kept with a new Julia version", {
  fake <- local_fake_julia("1.12.7")
  install_julia_env(extras = "bifurcations", quiet = TRUE)

  fake$version <- "1.13.5"
  .sdbuildR_env[["jl"]][["version"]] <- NULL
  expect_equal(basename(julia_env_dir()), "v1.13")
  expect_message(install_julia_env(), "Removed the .* for Julia 1.12")
  expect_true(ready() && has_bifurcations())
  expect_identical(list.files(julia_env_root()), "v1.13")
  expect_identical(saved_julia_extras(), "bifurcations")
})

test_that("remove = TRUE forgets the extras", {
  local_fake_julia()
  install_julia_env(extras = "bifurcations", quiet = TRUE)
  install_julia_env(remove = TRUE, quiet = TRUE)
  expect_false(dir.exists(julia_env_root()))
  install_julia_env(quiet = TRUE)
  expect_true(ready())
  expect_false(has_bifurcations())
})

test_that("if an extra cannot be installed, the rest still works", {
  fake <- local_fake_julia()
  no_extra <- function(code) {
    if (grepl("Pkg.add", code) || (grepl("setup.jl", code) && length(fake$extras) > 0)) stop("no such version")
  }
  fake$problem <- no_extra

  # Asked for now: an error, and it is not saved
  expect_error(install_julia_env(extras = "bifurcations", quiet = TRUE), "Could not install the extra.*no such version")
  expect_true(ready())
  expect_false(has_bifurcations())
  expect_identical(saved_julia_extras(), character())

  # Installed before: a warning, and the next installation tries it again
  fake$problem <- function(code) NULL
  install_julia_env(extras = "bifurcations", quiet = TRUE)
  fake$problem <- no_extra
  expect_warning(install_julia_env(force = TRUE, quiet = TRUE), "Could not install the extra")
  expect_true(ready())
  expect_false(has_bifurcations())
  expect_identical(saved_julia_extras(), "bifurcations")
  fake$problem <- function(code) NULL
  install_julia_env(quiet = TRUE)
  expect_true(ready() && has_bifurcations())
})

test_that("an extra that Julia cannot load is not put in place", {
  fake <- local_fake_julia()
  install_julia_env(quiet = TRUE)
  before <- env_files()
  # It is installed, but the extension does not load: Julia only prints a message then,
  # and the function has no methods
  fake$no_method <- TRUE
  expect_error(install_julia_env(extras = "bifurcations", quiet = TRUE), "Could not install the extra.*could not load the part")
  expect_identical(env_files(), before)
})

test_that("a failed or interrupted installation changes nothing", {
  steps <- c(
    "VERSION", "sdbuildR_env_path", "setup.jl", "active_project", "init.jl", "^import"
  )
  for (how in c("error", "interrupt")) {
    for (step in steps) {
      fake <- local_fake_julia()
      install_julia_env(extras = "bifurcations", quiet = TRUE)
      before <- env_files()
      fake$problem <- function(code) {
        if (grepl(step, code)) if (how == "error") stop("problem") else interrupt()
      }
      info <- paste(how, "at", step)

      # Only when the extra cannot be loaded is the rest replaced, without the extra
      result <- suppressMessages(suppressWarnings(tryCatch(
        stopped_by_user(install_julia_env(force = TRUE)),
        error = function(e) "error"
      )))
      if (how == "interrupt") expect_true(result, info = info)
      fake$problem <- function(code) NULL
      expect_true(ready(), info = info)
      expect_identical(saved_julia_extras(), "bifurcations", info = info)
      if (how == "interrupt" || step != "^import") expect_identical(env_files(), before, info = info)
      expect_identical(list.files(julia_env_root()), "v1.12", info = info)

      # And the next installation repairs whatever is missing
      install_julia_env(quiet = TRUE)
      expect_true(ready() && has_bifurcations(), info = info)
    }
  }
})

test_that("stopping while an extra is added changes nothing", {
  fake <- local_fake_julia()
  install_julia_env(quiet = TRUE)
  before <- env_files()
  for (step in c("Pkg.add", "init.jl", "^import")) {
    fake$problem <- function(code) if (grepl(step, code)) interrupt()
    expect_message(expect_true(stopped_by_user(install_julia_env(extras = "bifurcations"))), "interrupted")
    expect_identical(env_files(), before, info = step)
  }
})

test_that("a damaged environment can be repaired", {
  fake <- local_fake_julia()
  install_julia_env(extras = "bifurcations", quiet = TRUE)
  damaged <- file.path(julia_env_dir(), "Manifest.toml")
  writeLines("not toml [[", damaged)
  expect_false(ready())

  # Julia cannot start with it
  expect_no_match(jl_startup_opts(), julia_env_dir(), fixed = TRUE)
  install_julia_env(quiet = TRUE)
  expect_true(ready() && has_bifurcations())
})

test_that("without internet, it is tried once and nothing changes", {
  fake <- local_fake_julia()
  install_julia_env(extras = "bifurcations", quiet = TRUE)
  before <- env_files()
  fake$log <- character()
  fake$problem <- function(code) if (grepl("setup.jl", code)) stop("could not download")
  local_mocked_bindings(has_internet = function() FALSE)
  expect_error(install_julia_env(force = TRUE, quiet = TRUE), "You appear to be offline")
  expect_equal(sum(grepl("setup.jl", fake$log)), 1)
  expect_identical(env_files(), before)
})

test_that("files left behind by an R session that was closed are no problem", {
  local_fake_julia()
  install_julia_env(quiet = TRUE)
  before <- env_files()
  left <- paste0(julia_env_dir(), "-new")
  dir.create(left)
  writeLines("half a file", file.path(left, "Manifest.toml"))
  writeLines("half a file", file.path(julia_env_dir(), "Manifest.toml.new"))
  expect_true(ready())
  expect_identical(julia_env_versions(), "1.12")
  install_julia_env(force = TRUE, quiet = TRUE)
  expect_true(ready())
  expect_identical(env_files(), before)
})

test_that("a problem with writing the files changes nothing", {
  local_fake_julia()
  install_julia_env(quiet = TRUE)
  before <- env_files()
  new_dir <- withr::local_tempdir()
  writeLines("new", file.path(new_dir, "Project.toml")) # no Manifest.toml to copy
  expect_error(suppressWarnings(replace_julia_env(new_dir, julia_env_dir())), "Could not write the Julia environment")
  expect_identical(env_files(), before)
})

test_that("marker files of other versions of sdbuildR can be read", {
  local_fake_julia()
  install_julia_env(extras = "bifurcations", quiet = TRUE)
  marker <- julia_env_marker_file()

  # An earlier version, without extras
  meta <- read.dcf(marker)
  write.dcf(meta[, c("sdbuildR_version", "project_toml_md5"), drop = FALSE], marker)
  expect_identical(saved_julia_extras(), character())
  expect_true(ready())
  # The extra is still in the environment, so asking for it only saves it
  install_julia_env(extras = "bifurcations", quiet = TRUE)
  expect_identical(saved_julia_extras(), "bifurcations")

  # A later version, with an extra that this one does not know
  meta <- cbind(meta[, c("sdbuildR_version", "project_toml_md5"), drop = FALSE], extras = "bifurcations, xxx")
  write.dcf(meta, marker)
  expect_identical(saved_julia_extras(), "bifurcations")

  # Damaged or missing
  writeLines("\u0001 not a marker", marker)
  expect_identical(saved_julia_extras(), character())
  unlink(marker)
  expect_identical(saved_julia_extras(), character())
  install_julia_env(quiet = TRUE)
  expect_true(file.exists(marker))
})

test_that("use_julia_extra() asks before it installs, and loads the extra once", {
  fake <- local_fake_julia()
  install_julia_env(quiet = TRUE)
  started <- 0
  asked <- 0
  answer <- FALSE
  local_mocked_bindings(
    start_julia = function(...) started <<- started + 1,
    ask_yes_no = function(msg) {
      asked <<- asked + 1
      answer
    }
  )

  withr::local_options(rlang_interactive = FALSE)
  expect_error(use_julia_extra("bifurcations"), 'install_julia_env\\(extras = "bifurcations"\\)')
  expect_equal(asked, 0)

  withr::local_options(rlang_interactive = TRUE)
  expect_message(expect_error(use_julia_extra("bifurcations"), "not installed"), "takes a few minutes")
  expect_equal(asked, 1)
  expect_false(has_bifurcations())

  answer <- TRUE
  suppressMessages(use_julia_extra("bifurcations"))
  expect_true(has_bifurcations())
  expect_identical(fake$loaded, julia_extras()$bifurcations)
  fake$log <- character()
  use_julia_extra("bifurcations")
  expect_equal(asked, 2)
  expect_false(any(grepl("^import", fake$log)))
})
