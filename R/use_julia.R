#' Install, update, or remove Julia environment
#'
#' Instantiate the Julia environment for sdbuildR to run stock-and-flow models using Julia. For more guidance, see [this vignette](https://kcevers.github.io/sdbuildR/articles/julia-setup.html).
#'
#' `install_julia_env()` will:
#' * Start a Julia session
#' * Activate a Julia environment using sdbuildR's Project.toml
#' * Install SystemDynamicsBuildR.jl from GitHub (https://github.com/kcevers/SystemDynamicsBuildR.jl)
#' * Install all other required Julia packages
#' * Create Manifest.toml
#' * Precompile packages for faster subsequent loading
#' * Stop the Julia session
#'
#' Note that this may take 10-25 minutes the first time as Julia downloads and compiles packages.
#'
#' The new environment is built and tried out before it replaces the one you have. So if the installation fails or you stop it, you keep what you had.
#'
#' @section One environment per Julia version:
#' Julia compiles packages for one specific Julia version, so sdbuildR keeps a
#' separate environment for each Julia minor version (e.g. one for 1.12 and one for
#' 1.13), in a folder under [tools::R_user_dir()]. Once the environment for the
#' Julia you are running is ready, sdbuildR deletes its environments for other
#' Julia versions, so they don't pile up. When you switch to a new Julia version,
#' [use_julia()] offers to set up the environment for it.
#'
#' To keep them all, e.g. when switching between Julia or sdbuildR versions during
#' development, set the environment variable `SDBUILDR_KEEP_JULIA_ENVS=true`. To
#' develop SystemDynamicsBuildR.jl, set `SDBUILDR_JULIA_PKG_PATH` to a local copy of
#' it before running `install_julia_env()`.
#'
#' @param remove If `TRUE`, remove all Julia environments of sdbuildR by deleting their folder (containing Project.toml and Manifest.toml). All other Julia packages and environments remain untouched. The packages themselves stay in your Julia depot, so reinstalling is quick; run `Pkg.gc()` in Julia if you want to reclaim that disk space.
#' @param force If `TRUE`, rebuild the environment from scratch even when it is already up to date. By default an environment that is already installed, built from the same dependencies, and resolved by a compatible version of Julia is left alone, since rebuilding re-resolves every package and forces Julia to precompile them all again. Defaults to `FALSE`.
#' @param quiet If `TRUE`, suppress informational messages such as progress and status updates. Warnings and errors are always shown. Defaults to `FALSE`.
#' @param extras Names of optional parts to install, which some functions need. Available: `"bifurcations"`. Extras you installed before are kept, also when the environment is updated. To remove an extra, run `install_julia_env(remove = TRUE)` and install again with the extras you want to keep. Defaults to `NULL`, no new extras.
#'
#' @returns Invisibly returns `NULL` after instantiating the Julia environment.
#' @export
#' @seealso [use_julia()]
#' @concept julia
#'
#' @examples
#' \dontrun{
#' install_julia_env()
#'
#' # Also install what is needed to find bifurcations
#' install_julia_env(extras = "bifurcations")
#'
#' # Remove Julia environment
#' install_julia_env(remove = TRUE)
#' }
install_julia_env <- function(remove = FALSE, force = FALSE, quiet = FALSE, extras = NULL) {
  extras <- check_julia_extras(extras)
  if (remove && length(extras) > 0) {
    cli::cli_abort(c(
      "x" = "{.code remove = TRUE} removes the whole Julia environment, not only {.val {extras}}.",
      ">" = "To remove an extra, run {.code install_julia_env(remove = TRUE)}, and install again with the extras you want to keep."
    ))
  }

  # Track whether setup ran to completion, so that an error or a user interrupt
  # (likely during the 10-25 min install) can be reported.
  setup_complete <- FALSE

  on.exit(
    {
      .sdbuildR_env[["jl"]][["use_threads"]] <- FALSE

      # Stop Julia
      stop_julia_session()

      # Warn if the install was interrupted before completing (on.exit also
      # runs on user interrupts, which tryCatch(error=) would miss)
      if (!remove && !setup_complete) {
        cli::cli_inform(c(
          "!" = "Julia environment setup was interrupted.",
          ">" = "Run {.fn install_julia_env} to try again."
        ))
      }
    },
    add = TRUE
  )

  # Invalidate cached env check
  .sdbuildR_env[["jl"]][["env_checked"]] <- FALSE

  if (remove) {
    # Removal deliberately does not touch Julia. The directory *is* the environment, so
    # deleting it is sufficient - and starting Julia here would point it at this very
    # directory (see jl_startup_opts()), where any Pkg operation writes Project.toml and
    # Manifest.toml straight back. That is what made removing twice in a row report
    # "environment removed" the second time instead of "no need to remove".
    #
    # Remove the environments for all Julia versions, i.e. sdbuildR's whole Julia folder.
    # Only when the environment does not live there (the tests point it at a temporary
    # folder) is just that environment removed.
    env_dir <- julia_env_dir()
    target <- if (julia_env_in_root(env_dir)) julia_env_root() else env_dir
    env_present <- length(list.files(target, recursive = TRUE, all.files = TRUE)) > 0

    # A running session has this project active; stop it before deleting underneath it.
    stop_julia_session()

    unlink(target, recursive = TRUE, force = TRUE)

    if (!env_present) {
      if (!quiet) {
        cli::cli_inform(c("i" = paste0(P[["jl_pkg_name"]], ".jl not found in Julia environment; no need to remove.")))
      }
      return(invisible())
    }

    if (dir.exists(target)) {
      cli::cli_inform(c("x" = "Failed to remove Julia environment."))
    } else {
      if (!quiet) {
        cli::cli_inform(c("v" = "Julia environment removed."))
      }
    }
  } else {
    # Julia should be able to be started; JuliaConnectoR will handle errors if not
    is_julia_working()

    # Julia version needs to be correct. This also records the running version, which
    # decides the environment folder (one per Julia minor version).
    is_julia_version_ok()
    env_dir <- julia_env_dir()

    # Extras that were installed before are kept. Read them before anything changes.
    kept <- saved_julia_extras()
    wanted <- union(kept, extras)

    # Nothing to do if the environment is already installed, was built from the
    # dependency list this version of sdbuildR ships, was resolved by a compatible
    # Julia, and holds a current {jl_pkg_name}. Rebuilding anyway re-clones from GitHub
    # and re-resolves against the live registry, which can pull newer package versions
    # and make Julia precompile the whole tree again.
    up_to_date <- !force && isTRUE(is_julia_env_setup(force = TRUE, error = FALSE))
    if (!up_to_date) {
      # With the extras at once if possible, as an extra may need other versions of the
      # standard packages, and Julia would then compile those twice
      together <- length(wanted) > 0 && tryCatch(
        {
          build_julia_env(env_dir, extras = wanted, wanted = wanted)
          TRUE
        },
        # Without internet, trying again makes no sense
        error = function(e) if (has_internet()) FALSE else stop(e)
      )
      if (!together) {
        build_julia_env(env_dir, wanted = kept)
      }
      if (!quiet) {
        cli::cli_inform(c("v" = "Julia environment installed."))
      }
    }

    # Otherwise one by one, after the rest: if an extra cannot be installed, everything
    # else still works
    failed <- character()
    missing <- wanted[!julia_extra_installed(wanted)]
    for (extra in missing) {
      if (!quiet) {
        cli::cli_inform(c("i" = "Installing the extra {.val {extra}}. This can take a few minutes."))
      }
      problem <- tryCatch(
        {
          build_julia_env(env_dir, extras = extra, wanted = union(saved_julia_extras(), extra), new = FALSE)
          NULL
        },
        error = function(e) conditionMessage(e)
      )
      if (!is.null(problem)) {
        failed[[extra]] <- problem
      } else if (!quiet) {
        cli::cli_inform(c("v" = "Installed the extra {.val {extra}}."))
      }
    }

    # is_julia_env_setup() deliberately passes when the provenance marker is missing,
    # so an environment can be current without one (e.g. built by an older version).
    # Write it here, so that install_julia_env() always leaves a marker behind
    # whether it rebuilt or not. It also saves the extras to keep.
    saved <- union(kept, setdiff(extras, names(failed)))
    if (!file.exists(julia_env_marker_file()) || !setequal(saved, saved_julia_extras(env_dir))) {
      write_julia_env_marker(extras = saved)
    }

    setup_complete <- TRUE
    remove_unused_julia_envs(keep = env_dir, quiet = quiet)

    if (length(failed) > 0) {
      # An error if the user asked for this extra now, a warning if it was only kept
      report <- if (any(names(failed) %in% extras)) cli::cli_abort else cli::cli_warn
      report(c(
        "x" = "Could not install the extra{?s} {.val {names(failed)}}.",
        "i" = "The rest of the Julia environment works, so you can simulate.",
        ">" = "Run {.code {julia_extras_code(names(failed))}} to try again.",
        "i" = "Original error: {failed[[1]]}"
      ), call = NULL)
    }

    if (!quiet && up_to_date && length(missing) == 0) {
      cli::cli_inform(c(
        "v" = "Julia environment is already up to date.",
        ">" = "Run {.code install_julia_env(force = TRUE)} to rebuild it from scratch."
      ))
    } else if (!quiet) {
      cli::cli_inform(c(">" = "Run {.fn use_julia} to start a Julia session and activate the environment."))
    }
  }

  invisible()
}


#' Build a Julia environment, and only then put it in place
#'
#' The environment is made in a folder next to it and tried out in a new Julia session.
#' Only if that works do its files replace the ones in `env_dir`. An environment is no
#' more than these small files: the packages themselves are in Julia's own folder. So
#' whatever goes wrong, or when the user stops the installation, the environment that
#' was there still works.
#'
#' @param env_dir Folder of the environment.
#' @param extras Names of the extras to install.
#' @param wanted Extras to save in the marker file.
#' @param new If `TRUE`, make a new environment. If `FALSE`, add the extras to the one in
#'   `env_dir`.
#'
#' @returns `NULL`, invisibly. An error if it did not work.
#' @noRd
build_julia_env <- function(env_dir, extras = character(), wanted = character(), new = TRUE) {
  # Always the same folder, as Julia keeps separate compiled files for each project
  # folder. It may be left over from an R session that was closed halfway.
  new_dir <- paste0(env_dir, "-new")
  unlink(new_dir, recursive = TRUE, force = TRUE)
  on.exit(unlink(new_dir, recursive = TRUE, force = TRUE), add = TRUE)

  # Not with the environment there is now, which may be the reason to install. As
  # `new_dir` is still empty, this is a temporary one
  opts <- jl_startup_opts(new_dir)
  stop_julia_session()
  jl_pkg <- P[["jl_pkg_name"]]
  # Which versions are allowed is in the Project.toml of {jl_pkg_name}
  extra_pkgs <- paste0('"', unlist(julia_extras()[extras]), '"', recycle0 = TRUE, collapse = ", ")

  if (new) {
    prepare_julia_env_dir(new_dir)

    # Tell setup.jl which environment directory to activate, and the extras to install
    julia_eval(sprintf('sdbuildR_env_path = "%s"', jl_path(new_dir)), opts = opts)
    julia_eval(sprintf("sdbuildR_extras = String[%s]", extra_pkgs), opts = opts)
    code <- paste0('include("', jl_path(system.file("setup.jl", package = "sdbuildR")), '")')
  } else {
    dir.create(new_dir, recursive = TRUE)
    file.copy(file.path(env_dir, c("Project.toml", "Manifest.toml")), new_dir)
    code <- sprintf(
      'using Pkg; Pkg.activate("%s"); Pkg.add([%s]); Pkg.precompile()',
      jl_path(new_dir), extra_pkgs
    )
  }

  # This is the only step that needs the internet: {jl_pkg_name}.jl comes from GitHub and
  # the rest from the Julia registry. Without this, a dropped connection surfaces as a
  # raw Julia stacktrace.
  tryCatch(
    julia_eval(code, opts = opts),
    error = function(e) {
      cause <- if (has_internet()) {
        "GitHub or the Julia package registry may be unreachable, or the download may have been interrupted."
      } else {
        "You appear to be offline."
      }

      cli::cli_abort(
        c(
          "x" = "Could not install the Julia environment for {.pkg sdbuildR}.",
          "i" = "Installing downloads {jl_pkg}.jl from GitHub and its dependencies from the Julia registry. {cause}",
          ">" = "Run {.fn install_julia_env} again once the connection is restored.",
          "i" = "Original error: {conditionMessage(e)}"
        ),
        call = NULL
      )
    }
  )

  # Try it in a new session, as use_julia() will start it
  stop_julia_session()
  try_julia_env(new_dir, extras)
  stop_julia_session()

  replace_julia_env(new_dir, env_dir, wanted)
}


#' Check that Julia can load an environment, with extras
#'
#' @inheritParams build_julia_env
#' @returns `NULL`, invisibly. An error if it cannot be loaded.
#' @noRd
try_julia_env <- function(env_dir, extras = character()) {
  opts <- jl_startup_opts(env_dir)
  tryCatch(
    {
      load_julia_env(env_dir, opts = opts)
      for (extra in extras) load_julia_extra(extra, opts = opts)
    },
    error = function(e) {
      cli::cli_abort(c(
        "x" = "The new Julia environment was installed, but Julia cannot load it.",
        "i" = "Original error: {conditionMessage(e)}"
      ), call = NULL)
    }
  )
  invisible()
}


#' Put the files of a new environment in place
#'
#' All files are first copied next to the old ones, e.g. to notice a full disk, and then
#' renamed, which takes no time.
#'
#' @param new_dir Folder of the new environment.
#' @inheritParams build_julia_env
#' @returns `NULL`, invisibly.
#' @noRd
replace_julia_env <- function(new_dir, env_dir, wanted = character()) {
  write_julia_env_marker(extras = wanted, marker = file.path(new_dir, "env_meta.dcf"))

  files <- c("Project.toml", "Manifest.toml", "env_meta.dcf")
  dir.create(env_dir, recursive = TRUE, showWarnings = FALSE)
  copies <- file.path(env_dir, paste0(files, ".new"))
  on.exit(unlink(copies), add = TRUE)

  ok <- all(file.copy(file.path(new_dir, files), copies, overwrite = TRUE))
  if (ok) {
    ok <- suspendInterrupts(all(file.rename(copies, file.path(env_dir, files))))
  }
  if (!ok) {
    cli::cli_abort(c(
      "x" = "Could not write the Julia environment to {.file {env_dir}}.",
      "i" = "Check that the disk is not full, and that no other program uses this folder."
    ), call = NULL)
  }
  invisible()
}


#' Optional parts of the Julia environment
#'
#' Heavy Julia packages that only some functions need. The code that uses them is in a
#' package extension of {jl_pkg_name}, in ext/. Julia loads an extension once the
#' packages listed here are loaded. The versions that are allowed are in the
#' Project.toml of {jl_pkg_name}, so another version comes with a new release of it,
#' and that makes sdbuildR rebuild the environment.
#'
#' To add an extra: add it here, and to the documentation of install_julia_env().
#'
#' @returns List with the Julia packages of each extra. The name of an extra is also the
#'   name of the function in {jl_pkg_name} that the extension adds a method to.
#' @noRd
julia_extras <- function() {
  list(
    # REPL comes with Julia. BifurcationsExt.jl explains why it is needed
    bifurcations = c("BifurcationKit", "REPL")
  )
}


#' Check names of extras
#'
#' @param extras `NULL` or a character vector.
#' @returns Character vector without duplicates.
#' @noRd
check_julia_extras <- function(extras) {
  available <- names(julia_extras())
  if (is.null(extras)) {
    return(character())
  }
  if (!is.character(extras) || anyNA(extras)) {
    cli::cli_abort(c(
      "x" = "{.arg extras} must contain names of extras, not {.obj_type_friendly {extras}}.",
      "i" = "Available: {.val {available}}."
    ))
  }
  unknown <- setdiff(extras, available)
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "x" = "Unknown extra{?s}: {.val {unknown}}.",
      "i" = "Available: {.val {available}}."
    ))
  }
  unique(extras)
}


#' Extras that the user installed before
#'
#' From the marker files of the environments for all Julia versions, so that they are
#' kept when switching to another version. Names that this version of sdbuildR does not
#' know are ignored.
#'
#' @param env_dirs Folders of environments.
#' @returns Character vector.
#' @noRd
saved_julia_extras <- function(env_dirs = union(julia_env_dir(), list.dirs(julia_env_root(), recursive = FALSE))) {
  saved <- lapply(file.path(env_dirs, "env_meta.dcf"), function(marker) {
    if (!file.exists(marker)) {
      return(character())
    }
    tryCatch(
      strsplit(read.dcf(marker, fields = "extras")[1, 1], ",\\s*")[[1]],
      error = function(e) character()
    )
  })
  intersect(names(julia_extras()), unlist(saved))
}


#' Are the Julia packages of these extras in the environment?
#'
#' @param extras Character vector.
#' @returns Logical vector.
#' @noRd
julia_extra_installed <- function(extras) {
  manifest_file <- file.path(julia_env_dir(), "Manifest.toml")
  vapply(extras, function(extra) {
    all(vapply(
      julia_extras()[[extra]],
      function(pkg) check_manifest_for_pkg(manifest_file, pkg)$installed,
      logical(1)
    ))
  }, logical(1), USE.NAMES = FALSE)
}


#' Code to install extras, for messages
#'
#' @param extras Character vector.
#' @returns String.
#' @noRd
julia_extras_code <- function(extras) {
  sprintf("install_julia_env(extras = %s)", paste(deparse(extras), collapse = ""))
}


#' Load an extra in the Julia session
#'
#' @param extra Name of an extra.
#' @inheritParams julia_eval
#' @returns `NULL`, invisibly. An error if it cannot be loaded.
#' @noRd
load_julia_extra <- function(extra, opts = jl_startup_opts()) {
  # If an extension cannot be loaded, Julia only prints a message, so check for its method
  loaded <- sprintf(
    "string(isdefined(%1$s, :%2$s) && !isempty(methods(%1$s.%2$s)))",
    P[["jl_pkg_name"]], extra
  )
  if (identical(as.character(julia_eval(loaded, opts = opts)), "true")) {
    return(invisible())
  }
  # import and not using, so that their names do not end up in the session
  julia_eval(paste("import", paste(julia_extras()[[extra]], collapse = ", ")), opts = opts)
  if (!identical(as.character(julia_eval(loaded, opts = opts)), "true")) {
    stop("Julia could not load the part of ", P[["jl_pkg_name"]], ".jl for ", extra, ".", call. = FALSE)
  }
  invisible()
}


#' Start Julia with an extra
#'
#' To be called by every function that needs an extra. Offers to install the extra in an
#' interactive session, and stops with instructions otherwise.
#'
#' @param extra Name of an extra.
#' @param quiet Passed on to start_julia().
#' @returns `NULL`, invisibly.
#' @noRd
use_julia_extra <- function(extra, quiet = FALSE) {
  # Also offers to install the environment, if there is none
  start_julia(quiet = quiet)

  if (!julia_extra_installed(extra)) {
    if (!offer_julia_extra(extra, quiet = quiet)) {
      cli::cli_abort(c(
        "x" = "This needs the extra {.val {extra}}, which is not installed.",
        ">" = "Run {.code {julia_extras_code(extra)}}."
      ), call = NULL)
    }
    start_julia(quiet = quiet)
  }

  tryCatch(
    load_julia_extra(extra),
    error = function(e) {
      cli::cli_abort(c(
        "x" = "Could not load the extra {.val {extra}}.",
        ">" = "Run {.code install_julia_env(force = TRUE)} to rebuild the Julia environment.",
        "i" = "Original error: {conditionMessage(e)}"
      ), call = NULL)
    }
  )
  invisible()
}


#' Start Julia and activate environment
#'
#' Start Julia session and activate Julia environment to simulate stock-and-flow models. To do so, Julia needs to be installed (see [https://julialang.org/install/](https://julialang.org/install/)) and findable from within R. See [this vignette](https://kcevers.github.io/sdbuildR/articles/julia-setup.html) for guidance. In addition, the Julia environment specifically for sdbuildR needs to have been instantiated. This can be set up with [install_julia_env()].
#'
#' In every R session, [use_julia()] needs to be run once (which is done automatically in [`simulate()`][simulate.stockflow]), which takes under 10 seconds while Julia starts and loads the packages.
#'
#' @param stop If `TRUE`, stop active Julia session. Defaults to `FALSE`.
#' @param restart If `TRUE`, force Julia session to restart.
#' @param nthreads If not `NULL`, set the number of threads for Julia to use. This will temporarily set the environment variable `JULIA_NUM_THREADS` and restart Julia if it is already running to apply the new thread setting. See [this page](https://docs.julialang.org/en/v1/manual/parallel-computing/#man-parallel-computing) for more details on threading in Julia.
#' @param quiet If `TRUE`, suppress informational messages such as progress and status updates. Warnings and errors are always shown. Defaults to `FALSE`.
#'
#' @returns Returns `TRUE` invisibly after setting up the Julia environment, and `NULL` invisibly if Julia was already set up or when stopping Julia with `stop = TRUE`. Used for side effects.
#' @export
#' @seealso [install_julia_env()]
#' @concept julia
#'
#' @examplesIf Sys.getenv("NOT_CRAN") == "true"
#' # Start a Julia session and activate the Julia environment for sdbuildR
#' use_julia()
#'
#' # Start Julia with 2 threads (only works if threading is supported)
#' use_julia(nthreads = 2)
#'
#' # Restart Julia session (in case of issues)
#' use_julia(restart = TRUE)
#'
#' # Stop Julia session
#' use_julia(stop = TRUE)
#'
use_julia <- function(
  stop = FALSE,
  restart = FALSE,
  nthreads = NULL,
  quiet = FALSE
) {
  if (stop || restart) {
    .sdbuildR_env[["jl"]][["use_threads"]] <- FALSE
    stop_julia_session()

    if (!quiet) {
      cli::cli_inform(c("v" = "Closed Julia session."))
    }

    if (stop) {
      return(invisible())
    }
  }

  # If use_julia() was already run, no need to do anything, unless nthreads is specified
  if (!is.null(nthreads)) {
    if (!is.numeric(nthreads) || length(nthreads) != 1) {
      cli::cli_abort(c("x" = "nthreads must be a single positive integer."))
    }
    if (nthreads <= 0) {
      cli::cli_abort(c("x" = "nthreads must be a positive integer."))
    }
    nthreads <- as.integer(nthreads)

    if (nthreads == 1) {
      nthreads <- NULL
      .sdbuildR_env[["jl"]][["use_threads"]] <- FALSE
      # Sys.unsetenv("JULIA_NUM_THREADS")
    } else {
      # Set to FALSE in case of an error in stopping Julia
      .sdbuildR_env[["jl"]][["use_threads"]] <- FALSE

      # If nthreads was set, need to restart Julia to apply new thread setting (regardless of whether environment was already initialized, since thread setting applies to Julia session, not environment)
      stop_julia_session()

      # Find current thread setting to restore it after Julia session is started (this won't affect the new Julia session)
      .sdbuildR_env[["jl"]][["use_threads"]] <- TRUE
      withr::local_envvar(JULIA_NUM_THREADS = nthreads)
    }
  }

  # Starting Julia is the longest silent stretch in this function - the process spawn and
  # handshake alone take several seconds, all of it before init.jl is even reached. Say
  # what is happening before that wait rather than after it. Skipped when a session is
  # already up, since use_julia() is called on every simulate() and returns immediately
  # in that case.
  if (!quiet && !isTRUE(.sdbuildR_env[["jl"]][["initialized"]])) {
    jl_version <- julia_version()
    cli::cli_inform(c(
      "i" = if (is.na(jl_version)) {
        "Starting Julia..."
      } else {
        "Starting Julia {jl_version} with the {.pkg sdbuildR} environment at {.file {julia_env_dir()}}..."
      }
    ))
  }

  # First check if Julia environment was already initialized. If so, we know:
  # - Julia is working
  # - Julia version is ok
  # - Julia environment is set up and up to date
  status <- is_julia_init()
  if (is.null(nthreads) && status) {
    # This path returns early, so record the session here too - otherwise the flag stays
    # FALSE and the "Starting Julia" notice above reprints on every later call.
    .sdbuildR_env[["jl"]][["initialized"]] <- TRUE

    if (!quiet) {
      cli::cli_inform(c(
        "i" = "Julia session is already initialized",
        "i" = "In case of issues, run {.code use_julia(restart = TRUE)} to restart Julia."
      ))
    }
    return(invisible())
  }

  # If not, check whether install_julia_env() has been run for this Julia version. In an
  # interactive session, offer to do it now; otherwise (scripts, knitting, tests) stop
  # with instructions, so nothing is downloaded without the user asking for it.
  if (!is_julia_env_setup(error = FALSE) && offer_julia_env_install(quiet = quiet)) {
    # install_julia_env() stops Julia when it is done; the next Julia call starts it
    # again, with the new environment, and still with the requested number of threads.
    .sdbuildR_env[["jl"]][["use_threads"]] <- !is.null(nthreads)
  }
  env_checked <- is_julia_env_setup(error = TRUE)

  # If Julia environment is set up, it just has not been initialized in this R session
  if (!status && env_checked) {
    run_init_julia_env(quiet = quiet)
    status <- is_julia_init()
  }

  # Check threads were set correctly if nthreads was specified
  if (!is.null(nthreads) && status) {
    actual_threads <- as.integer(julia_eval("string(Threads.nthreads())"))
    if (actual_threads != nthreads) {
      cli::cli_warn(c(
        "!" = "Failed to set JULIA_NUM_THREADS to {nthreads}.",
        "i" = "Julia is running with {actual_threads} threads.",
        ">" = "Check that your Julia installation supports threading and that JULIA_NUM_THREADS is set correctly in your environment variables."
      ))
    } else {
      if (!quiet) {
        cli::cli_inform(c("v" = "Julia environment ready with {nthreads} threads."))
      }
    }
  } else if (status) {
    if (!quiet) {
      cli::cli_inform(c("v" = "Julia environment ready."))
    }
  } else {
    cli::cli_abort(c("x" = "Julia environment setup failed."))
  }

  .sdbuildR_env[["jl"]][["initialized"]] <- isTRUE(status)

  invisible(TRUE)
}


#' Evaluate a Julia expression
#'
#' Evaluate a Julia expression using julia_eval(), with an option to suppress messages (such as the startup message when starting a Julia session).
#'
#' @param string Julia code to evaluate as a string
#' @param suppressMessages If `TRUE`, suppress messages from julia_eval(). Defaults to `TRUE`.
#' @param opts The options to start Julia with, if it is not running.
#'
#' @noRd
julia_eval <- function(string, suppressMessages = TRUE, opts = jl_startup_opts()) {
  # juliaEval() starts Julia if it is not already running, and this is the only place
  # in the package that calls it. Setting the start-up options here rather than in
  # use_julia() means Julia is started with the sdbuildR environment active no matter
  # which entry point gets there first - is_julia_env_setup() and is_julia_working()
  # both reach Julia before use_julia() does. When a session is already running the
  # variable is simply ignored, and it is scoped so the user's environment is
  # unchanged once this returns.
  withr::local_envvar(JULIACONNECTOR_JULIAOPTS = opts)

  if (suppressMessages) {
    suppressMessages(JuliaConnectoR::juliaEval(string))
  } else {
    JuliaConnectoR::juliaEval(string)
  }
}


#' Check Julia environment was initialized
#'
#' This should only be run if a Julia session was already initialized with JuliaConnectoR.
#'
#' @inheritParams julia_eval
#' @returns Logical value
#' @noRd
is_julia_init <- function(opts = jl_startup_opts()) {
  tryCatch(
    {
      vals <- julia_eval(sprintf("
      [
        string(isdefined(Main, :%s)),
        string(isdefined(Main, :%s))
      ]
    ", P[["jl_pkg_name"]], P[["init_sdbuildR"]]), opts = opts)
      isTRUE(vals[1] == "true") && isTRUE(vals[2] == "true")
    },
    error = function(e) {
      FALSE
    }
  )
}

#' Check if Julia can be started and is the correct version
#'
#' @noRd
#'
is_julia_working <- function() {
  x <- julia_eval("0")

  invisible(TRUE)
}


#' Check Julia version is sufficient for sdbuildR
#'
#' Checks if the version of Julia that can be started from R meets the minimum required version for sdbuildR. This should only be run if a Julia session was already initialized with JuliaConnectoR.
#'
#' @noRd
is_julia_version_ok <- function() {
  v <- julia_eval("string(VERSION)")

  # The running session is the authority on which Julia sdbuildR works with, and thus
  # which environment folder applies (see julia_version()).
  .sdbuildR_env[["jl"]][["version"]] <- v

  # Required Julia version for sdbuildR
  required_jl_version <- P[["jl_required_version"]]

  # Check if version is sufficient
  if (package_version(v) < package_version(required_jl_version)) {
    cli::cli_abort(c(
      "x" = "Julia version {.val {v}} is too old.",
      "i" = "Requires version {.val {required_jl_version}} or higher.",
      ">" = "Update at {.url https://julialang.org/install/}."
    ))
  }

  invisible(TRUE)
}


#' Folder holding the sdbuildR Julia environments
#'
#' A persistent, user-writable directory via [tools::R_user_dir()] which, unlike the
#' installed package directory, survives package reinstalls and works on
#' read-only/system libraries. It holds one environment per Julia minor version
#' (`v1.12`, `v1.13`, ...); see julia_env_dir().
#'
#' @returns Path to the folder.
#' @noRd
julia_env_root <- function() {
  norm_path(file.path(tools::R_user_dir("sdbuildR", which = "data"), "julia"))
}


#' Location of the sdbuildR Julia environment
#'
#' Single source of truth for where the Julia environment (Project.toml,
#' Manifest.toml, and provenance marker) for the Julia that sdbuildR works with lives:
#' a subfolder of julia_env_root() named after the Julia minor version, e.g. `v1.13`.
#' Julia compiles packages per minor version and pins standard library versions in
#' Manifest.toml, so an environment resolved by one Julia minor version does not
#' carry over to another.
#'
#' @returns Path to the environment directory. If the Julia version cannot be
#'   determined, a path that never holds an environment (`unknown`).
#' @noRd
julia_env_dir <- function() {
  file.path(julia_env_root(), julia_env_folder_name(julia_version()))
}


#' Name of the environment folder for a Julia version
#'
#' @param version Julia version string, e.g. `"1.13.5"`.
#'
#' @returns `"v1.13"` for Julia 1.13.x, or `"unknown"` if `version` is missing or
#'   cannot be parsed.
#' @noRd
julia_env_folder_name <- function(version) {
  minor <- julia_minor_version(version)
  if (is.na(minor)) "unknown" else paste0("v", minor)
}


#' Major and minor part of a Julia version
#'
#' @param version Julia version string, e.g. `"1.13.5"`.
#'
#' @returns `"1.13"`, or `NA` if `version` is missing or cannot be parsed.
#' @noRd
julia_minor_version <- function(version) {
  if (length(version) != 1 || is.na(version)) {
    return(NA_character_)
  }
  m <- regmatches(version, regexpr("^[0-9]+\\.[0-9]+", version))
  if (length(m) == 0) NA_character_ else m
}


#' Is an environment directory inside sdbuildR's Julia folder?
#'
#' Guards every deletion of more than one environment: those only ever happen inside
#' julia_env_root(), and only when the environment in use lives there too. The tests
#' point julia_env_dir() at a temporary folder, which must never make sdbuildR delete
#' anything next to it.
#'
#' @param env_dir Path to an environment directory.
#'
#' @returns Logical.
#' @noRd
julia_env_in_root <- function(env_dir) {
  identical(norm_path(dirname(env_dir)), norm_path(julia_env_root()))
}


#' The Julia version sdbuildR works with in this R session
#'
#' Needed before Julia starts, to activate the environment for that version at
#' start-up (see jl_startup_opts()). It is found by running `julia --version` on the
#' executable JuliaConnectoR will start (see julia_executable()), which honours
#' juliaup's `JULIAUP_CHANNEL`. Once Julia is running, is_julia_version_ok() replaces it
#' with the running session's version.
#'
#' The result is cached until sdbuildR stops Julia (stop_julia_session()), so a change
#' of Julia version, e.g. by setting `JULIAUP_CHANNEL`, takes effect at the next start
#' and never in the middle of a session.
#'
#' @returns Version string such as `"1.13.5"`, or `NA` if Julia could not be run.
#' @noRd
julia_version <- function() {
  v <- .sdbuildR_env[["jl"]][["version"]]
  if (is.null(v)) {
    v <- probe_julia_version()
    .sdbuildR_env[["jl"]][["version"]] <- v
  }
  v
}


#' Run `julia --version` without starting a Julia session
#'
#' @returns Version string such as `"1.13.5"`, or `NA` if Julia could not be run.
#' @noRd
probe_julia_version <- function() {
  # JuliaConnectoR clears LD_LIBRARY_PATH when it starts Julia on Linux, so that R's
  # libraries cannot clash with Julia's; do the same.
  env <- if (identical(Sys.info()[["sysname"]], "Linux")) "LD_LIBRARY_PATH=''" else character()

  out <- tryCatch(
    suppressWarnings(
      system2(julia_executable(), "--version", stdout = TRUE, stderr = FALSE, env = env)
    ),
    error = function(e) character()
  )

  m <- regmatches(out, regexpr("[0-9]+\\.[0-9]+\\.[0-9]+", out))
  if (length(m) == 0) NA_character_ else m[[1]]
}


#' The Julia executable JuliaConnectoR starts
#'
#' Mirrors how JuliaConnectoR (>= 1.1) finds Julia: the `JULIA_BINDIR` environment
#' variable, then `julia` on the `PATH`, then juliaup's default location.
#'
#' @returns Path or command name of the Julia executable.
#' @noRd
julia_executable <- function() {
  bindir <- Sys.getenv("JULIA_BINDIR")
  if (nzchar(bindir)) {
    return(file.path(bindir, "julia"))
  }
  if (nzchar(Sys.which("julia"))) {
    return("julia")
  }
  file.path(Sys.getenv("HOME"), ".juliaup", "bin", "julia")
}


#' Stop the Julia session and forget what sdbuildR knew about it
#'
#' Besides stopping Julia, this resets the cached checks: the next session may run a
#' different Julia version (e.g. after `JULIAUP_CHANNEL` changed), with its own
#' environment, which has to be checked afresh.
#'
#' @returns `NULL`, invisibly.
#' @noRd
stop_julia_session <- function() {
  JuliaConnectoR::stopJulia()
  .sdbuildR_env[["jl"]][["initialized"]] <- FALSE
  .sdbuildR_env[["jl"]][["opts"]] <- NULL
  .sdbuildR_env[["jl"]][["env_checked"]] <- FALSE
  .sdbuildR_env[["jl"]][["version"]] <- NULL
  invisible()
}


#' Should environments for other Julia versions be kept?
#'
#' @returns `TRUE` if the environment variable `SDBUILDR_KEEP_JULIA_ENVS` is `"true"`.
#' @noRd
keep_julia_envs <- function() {
  isTRUE(as.logical(Sys.getenv("SDBUILDR_KEEP_JULIA_ENVS", "false")))
}


#' Remove sdbuildR Julia environments that are no longer used
#'
#' Called once the environment for the running Julia is ready. Environments for other
#' Julia versions are removed, so they don't pile up, and so Julia's automatic
#' `Pkg.gc()` can reclaim package versions that only they used (it keeps every version
#' some known Manifest.toml refers to). Set `SDBUILDR_KEEP_JULIA_ENVS=true` to keep them.
#'
#' Files directly inside julia_env_root() are left over from the layout before
#' environments were kept per Julia version, which only older versions of sdbuildR
#' read; they are removed too, unless `SDBUILDR_KEEP_JULIA_ENVS=true`.
#'
#' @param keep Path of the environment to keep, i.e. the one for the running Julia.
#' @param quiet If `TRUE`, don't say what was removed.
#'
#' @returns Character vector of the Julia versions (e.g. `"1.12"`) whose environments
#'   were removed, invisibly.
#' @noRd
remove_unused_julia_envs <- function(keep, quiet = FALSE) {
  root <- julia_env_root()
  if (!dir.exists(root) || !julia_env_in_root(keep)) {
    return(invisible(character()))
  }

  entries <- list.files(root, all.files = TRUE, no.. = TRUE)
  paths <- file.path(root, entries)
  is_dir <- dir.exists(paths)

  version_dirs <- entries[is_dir & grepl("^v[0-9]+\\.[0-9]+$", entries)]
  keep_all <- keep_julia_envs()
  old_versions <- if (keep_all) character() else setdiff(version_dirs, basename(keep))
  legacy_files <- if (keep_all) character() else entries[!is_dir]

  unlink(file.path(root, c(old_versions, legacy_files)), recursive = TRUE, force = TRUE)

  removed <- sub("^v", "", old_versions)
  if (!quiet && length(removed) > 0) {
    cli::cli_inform(c(
      "i" = "Removed the {.pkg sdbuildR} Julia environment{?s} for Julia {removed}, which {?is/are} no longer used."
    ))
  }
  if (!quiet && length(legacy_files) > 0) {
    cli::cli_inform(c(
      "i" = "Removed the Julia environment of an earlier version of {.pkg sdbuildR}."
    ))
  }

  invisible(removed)
}


#' Offer to install the Julia environment
#'
#' Only in an interactive session: rlang::is_interactive() is also `FALSE` while
#' knitting and in tests, where an unexpected download of several minutes would be
#' unwelcome. use_julia() then stops with instructions instead.
#'
#' @param quiet Passed on to install_julia_env().
#'
#' @returns `TRUE` if the environment was installed, `FALSE` otherwise.
#' @noRd
offer_julia_env_install <- function(quiet = FALSE) {
  if (!rlang::is_interactive()) {
    return(FALSE)
  }

  minor <- julia_minor_version(julia_version())
  exists <- file.exists(file.path(julia_env_dir(), "Manifest.toml"))

  cli::cli_inform(c(
    "!" = if (exists) {
      "The {.pkg sdbuildR} Julia environment for Julia {minor} is out of date."
    } else {
      "The {.pkg sdbuildR} Julia environment for Julia {minor} has not been set up yet."
    },
    "i" = "Setting it up takes a few minutes and needs an internet connection."
  ))

  if (!isTRUE(ask_yes_no("Set it up now?"))) {
    return(FALSE)
  }

  install_julia_env(quiet = quiet)
  TRUE
}


#' Offer to install an extra
#'
#' @param extra Name of an extra.
#' @inheritParams offer_julia_env_install
#' @returns `TRUE` if the extra was installed, `FALSE` otherwise.
#' @noRd
offer_julia_extra <- function(extra, quiet = FALSE) {
  if (!rlang::is_interactive()) {
    return(FALSE)
  }
  cli::cli_inform(c(
    "!" = "This needs the extra {.val {extra}}, which is not installed yet.",
    "i" = "Installing it takes a few minutes and needs an internet connection."
  ))
  if (!isTRUE(ask_yes_no("Install it now?"))) {
    return(FALSE)
  }
  install_julia_env(extras = extra, quiet = quiet)
  TRUE
}


#' Ask a yes/no question
#'
#' A wrapper, so tests can answer it.
#'
#' @param msg Question.
#'
#' @returns `TRUE`, `FALSE`, or `NA` (cancel).
#' @noRd
ask_yes_no <- function(msg) {
  utils::askYesNo(msg)
}


#' Move an environment from the old layout into its version folder
#'
#' Before environments were kept per Julia version, the environment lived directly in
#' julia_env_root(). Moving it into the folder for the Julia version that built it
#' (read from its Manifest.toml) spares users a rebuild after updating sdbuildR. The
#' usual checks still apply afterwards, so an environment that is out of date for this
#' version of sdbuildR is still caught. With `SDBUILDR_KEEP_JULIA_ENVS=true` it is
#' copied instead, so that an older version of sdbuildR installed alongside, which
#' still uses the old layout, keeps its environment.
#'
#' Cheap when there is nothing to move (one file check, or reading the old
#' Manifest.toml when it was copied), so it is called wherever the environment is
#' first looked for: jl_startup_opts() and is_julia_env_setup().
#'
#' @returns `TRUE` if an environment was moved or copied, invisibly.
#' @noRd
migrate_legacy_julia_env <- function() {
  root <- julia_env_root()
  legacy_manifest <- file.path(root, "Manifest.toml")
  if (!file.exists(legacy_manifest)) {
    return(invisible(FALSE))
  }

  target <- file.path(root, julia_env_folder_name(find_manifest_julia_version(legacy_manifest) %||% NA))
  if (basename(target) == "unknown" || dir.exists(target)) {
    # Can't tell which version built it, or that version already has an environment:
    # leave it for remove_unused_julia_envs() to clean up.
    return(invisible(FALSE))
  }

  files <- intersect(list.files(root), c("Project.toml", "Manifest.toml", "env_meta.dcf"))
  dir.create(target, showWarnings = FALSE)
  from <- file.path(root, files)
  to <- file.path(target, files)
  moved <- if (keep_julia_envs()) all(file.copy(from, to)) else all(file.rename(from, to))
  invisible(moved)
}


#' Julia versions sdbuildR has an environment for
#'
#' @returns Character vector of Julia minor versions, e.g. `c("1.12", "1.13")`.
#' @noRd
julia_env_versions <- function() {
  root <- julia_env_root()
  dirs <- list.files(root, pattern = "^v[0-9]+\\.[0-9]+$")
  dirs <- dirs[file.exists(file.path(root, dirs, "Manifest.toml"))]
  sub("^v", "", dirs)
}


#' Path to the environment provenance marker file
#'
#' @returns Path to the marker file inside julia_env_dir().
#' @noRd
julia_env_marker_file <- function() {
  file.path(julia_env_dir(), "env_meta.dcf")
}


#' Ensure the environment directory exists with a fresh Project.toml
#'
#' Creates the environment directory and copies the shipped Project.toml into it, so
#' the environment is built from the dependency list that ships with this version of
#' sdbuildR.
#'
#' @param env_dir Path to the environment directory.
#'
#' @returns Path to the environment directory.
#' @noRd
prepare_julia_env_dir <- function(env_dir = julia_env_dir()) {
  if (!dir.exists(env_dir)) {
    dir.create(env_dir, recursive = TRUE, showWarnings = FALSE)
  }

  # The shipped Project.toml is the source of truth for dependencies; copy it
  # into the environment directory where Julia resolves and writes Manifest.toml.
  src_project <- system.file("Project.toml", package = "sdbuildR")
  file.copy(src_project, file.path(env_dir, "Project.toml"), overwrite = TRUE)

  env_dir
}


#' Hash of the shipped Project.toml
#'
#' Used to detect when a new version of sdbuildR ships a changed dependency
#' list, so the environment can be rebuilt.
#'
#' @returns md5 hash string, or `NA` if the file cannot be found.
#' @noRd
project_toml_hash <- function() {
  src <- system.file("Project.toml", package = "sdbuildR")
  if (!nzchar(src) || !file.exists(src)) {
    return(NA_character_)
  }
  unname(tools::md5sum(src))
}


#' Record provenance of the installed Julia environment
#'
#' Writes a marker file recording the sdbuildR version and the hash of the
#' Project.toml the environment was built from, and the extras to keep.
#'
#' @param extras Character vector.
#' @param marker Path of the marker file.
#'
#' @returns NULL, invisibly.
#' @noRd
write_julia_env_marker <- function(extras = character(), marker = julia_env_marker_file()) {
  meta <- matrix(
    c(as.character(utils::packageVersion("sdbuildR")), project_toml_hash(), paste(extras, collapse = ", ")),
    nrow = 1,
    dimnames = list(NULL, c("sdbuildR_version", "project_toml_md5", "extras"))
  )
  tryCatch(write.dcf(meta, marker), error = function(e) invisible())
  invisible()
}


#' Compare a marker file against the current Project.toml hash
#'
#' Pure comparison helper. Returns `TRUE` (current) when the marker is missing
#' or either hash is indeterminate, so the caller never hard-blocks on missing
#' provenance; the package- and Julia-version checks still apply.
#'
#' @param marker Path to the provenance marker file.
#' @param current_hash Hash of the currently shipped Project.toml.
#'
#' @returns Logical; `TRUE` if current (or indeterminate).
#' @noRd
is_julia_env_marker_current <- function(marker, current_hash) {
  if (!file.exists(marker)) {
    return(TRUE)
  }

  stored <- tryCatch(
    unname(read.dcf(marker)[1, "project_toml_md5"]),
    error = function(e) NA_character_
  )

  if (is.na(stored) || is.na(current_hash)) {
    return(TRUE)
  }

  identical(stored, current_hash)
}


#' Check the environment matches the shipped Project.toml
#'
#' Compares the hash of the currently shipped Project.toml against the hash
#' recorded when the environment was built. A mismatch means a newer sdbuildR
#' changed the dependency list and the environment is stale.
#'
#' @returns Logical; `TRUE` if current (or indeterminate).
#' @noRd
is_julia_project_current <- function() {
  is_julia_env_marker_current(julia_env_marker_file(), project_toml_hash())
}


#' Are the files of an environment complete?
#'
#' Only looks at the files, so that Julia is not started with files it cannot read.
#'
#' @param env_dir Folder of the environment.
#' @returns Logical.
#' @noRd
is_julia_env_complete <- function(env_dir = julia_env_dir()) {
  files <- file.path(env_dir, c("Project.toml", "Manifest.toml"))
  all(file.exists(files)) && !is.null(find_manifest_julia_version(files[[2]])) &&
    length(julia_env_missing_deps(env_dir)) == 0
}


#' Dependencies the shipped Project.toml declares that the environment is missing
#'
#' The other checks in is_julia_env_setup() look only at whether files exist and at
#' the version of {jl_pkg_name}. An environment can pass all of them and still be
#' unusable: one built before a dependency was added, or left behind by an interrupted
#' install, has a Manifest.toml that simply does not mention some of the packages
#' `init.jl` loads. That surfaces as a raw Julia "package not found" error at load time.
#'
#' Comparing the shipped Project.toml's `[deps]` against the environment's
#' Manifest.toml catches it up front, and is a pure file comparison - no Julia needed.
#'
#' @param env_dir Folder of the environment.
#'
#' @returns Character vector of missing dependency names; empty if the environment is
#'   complete or either file cannot be read.
#' @noRd
julia_env_missing_deps <- function(env_dir = julia_env_dir()) {
  project_file <- system.file("Project.toml", package = "sdbuildR")
  manifest_file <- file.path(env_dir, "Manifest.toml")

  if (!nzchar(project_file) || !file.exists(project_file) || !file.exists(manifest_file)) {
    return(character())
  }

  tryCatch(
    {
      project <- readLines(project_file, warn = FALSE)

      # Names in the [deps] section, i.e. everything up to the next [section] header.
      deps_start <- which(trimws(project) == "[deps]")
      if (length(deps_start) != 1) {
        return(character())
      }
      headers <- which(startsWith(trimws(project), "["))
      deps_end <- headers[headers > deps_start][1]
      if (is.na(deps_end)) deps_end <- length(project) + 1

      deps_lines <- project[(deps_start + 1):(deps_end - 1)]
      deps <- trimws(sub("=.*$", "", deps_lines[grepl("=", deps_lines)]))
      deps <- deps[nzchar(deps)]

      # Manifest records each package as a [[deps.Name]] block.
      manifest <- readLines(manifest_file, warn = FALSE)
      installed <- trimws(manifest[startsWith(trimws(manifest), "[[deps.")])
      # Strip the "[[deps." prefix and "]]" suffix without regex, so there are no
      # escapes to get wrong.
      installed <- substr(installed, nchar("[[deps.") + 1L, nchar(installed) - 2L)

      setdiff(deps, installed)
    },
    error = function(e) character()
  )
}


#' Check if Julia environment for sdbuildR is set up and up to date
#'
#' Checks if the Julia environment for sdbuildR has been instantiated by verifying that the required package is installed and up to date. This should only be run if a Julia session was already initialized with JuliaConnectoR.
#' @param force If `TRUE`, force the check to run again even if it was already run in this session, which can be useful after installing or removing the Julia environment without restarting R. Defaults to `FALSE`.
#' @param error If `TRUE`, throw an error if the environment is not set up or not up to date. If `FALSE`, return `FALSE` invisibly instead of throwing an error. Defaults to `TRUE`.
#'
#' @returns Logical value. `TRUE` if the Julia environment for sdbuildR is set up and up to date, `FALSE` otherwise (if `error = FALSE`).
#' @noRd
is_julia_env_setup <- function(force = FALSE, error = TRUE) {
  # Return cached result if available (within same session)
  if (!force && isTRUE(.sdbuildR_env[["jl"]][["env_checked"]])) {
    return(invisible(TRUE))
  }

  .sdbuildR_env[["jl"]][["env_checked"]] <- FALSE

  # Julia version needs to be correct. This also records the running version, which
  # decides the environment folder.
  is_julia_version_ok()
  current_jl_version <- julia_version()
  migrate_legacy_julia_env()

  # Project.toml ships with the package (the dependency source of truth); the
  # Manifest.toml is generated into the environment directory on installation.
  project_file <- system.file("Project.toml", package = "sdbuildR")
  manifest_file <- file.path(julia_env_dir(), "Manifest.toml")

  env_exists <- nzchar(project_file)
  env_instantiated <- file.exists(manifest_file)

  # The Manifest.toml is specific to the Julia version that built it: stdlib
  # versions are pinned to that release, so reusing it under a different Julia
  # (e.g. after a reinstall or update) can break instantiation and loading. Each
  # Julia minor version has its own environment folder, so this only catches an
  # environment that was copied or built by hand.
  if (env_instantiated) {
    manifest_jl_version <- find_manifest_julia_version(manifest_file)

    if (!is.null(manifest_jl_version) &&
      !julia_version_compatible(manifest_jl_version, current_jl_version)) {
      if (error) {
        cli::cli_abort(c(
          "x" = "The sdbuildR Julia environment was built with Julia {manifest_jl_version}, but you're running {current_jl_version}.",
          ">" = "Run {.fn install_julia_env} to rebuild the environment."
        ))
      } else {
        return(invisible(FALSE))
      }
    }
  }

  if (!env_exists) {
    if (error) {
      cli::cli_abort(c(
        "x" = "sdbuildR {.file Project.toml} not found.",
        ">" = "Try reinstalling {.pkg sdbuildR}."
      ))
    } else {
      return(invisible(FALSE))
    }
  }

  if (!env_instantiated) {
    if (error) {
      minor <- julia_minor_version(current_jl_version)
      other <- julia_env_versions()
      other <- other[other != minor]
      cli::cli_abort(c(
        "x" = "The Julia environment for {.pkg sdbuildR} has not been set up for Julia {minor}.",
        "i" = if (length(other) > 0) {
          "Julia compiles packages for one Julia version at a time; {.pkg sdbuildR} has an environment for Julia {other} only."
        },
        ">" = "Run {.fn install_julia_env}."
      ))
    } else {
      return(invisible(FALSE))
    }
  }

  # The environment can exist, hold a current {jl_pkg_name}, and still be missing
  # packages init.jl loads - from an interrupted install, or from a version of sdbuildR
  # with a shorter dependency list. Catch that here rather than letting Julia fail.
  missing_deps <- julia_env_missing_deps()

  if (length(missing_deps) > 0) {
    if (error) {
      cli::cli_abort(c(
        "x" = "The {.pkg sdbuildR} Julia environment is missing {length(missing_deps)} package{?s}: {.pkg {missing_deps}}.",
        "i" = "It was probably built by an earlier version of {.pkg sdbuildR}, or an installation was interrupted.",
        ">" = "Run {.code install_julia_env(force = TRUE)} to rebuild it."
      ))
    } else {
      return(invisible(FALSE))
    }
  }

  # If a newer sdbuildR ships a changed Project.toml (new or updated
  # dependencies), the existing environment is stale and must be rebuilt.
  if (!is_julia_project_current()) {
    if (error) {
      cli::cli_abort(c(
        "x" = "The sdbuildR Julia environment is out of date.",
        ">" = "Run {.fn install_julia_env} to rebuild the environment."
      ))
    } else {
      return(invisible(FALSE))
    }
  }

  # The {jl_pkg_name} needs to be installed and up to date
  required_pkg_version <- P[["jl_pkg_version_github_release"]]
  installed_pkg_version <- find_jl_pkg_version(P[["jl_pkg_name"]])

  if (package_version(installed_pkg_version) < package_version(required_pkg_version)) {
    if (error) {
      .sdbuildR_env[["jl"]][["use_threads"]] <- FALSE
      stop_julia_session()
      cli::cli_abort(c(
        "x" = "Julia packages need updating.",
        ">" = "Run {.fn install_julia_env}."
      ))
    } else {
      return(invisible(FALSE))
    }
  }

  # Cache successful check
  .sdbuildR_env[["jl"]][["env_checked"]] <- TRUE

  invisible(TRUE)
}


#' Find the Julia version that built a Manifest.toml
#'
#' Parses the `julia_version` field from a v2.0 Manifest.toml. This is the
#' version of Julia that resolved the environment; stdlib versions are pinned
#' to it, so a mismatch with the running Julia can cause instantiation and
#' loading errors.
#'
#' @param manifest_file Path to Manifest.toml file
#'
#' @returns Character version string (e.g. "1.10.4"), or `NULL` if not found.
#' @noRd
#' @keywords internal
find_manifest_julia_version <- function(manifest_file) {
  if (!file.exists(manifest_file)) {
    return(NULL)
  }

  tryCatch(
    {
      manifest_content <- readLines(manifest_file, warn = FALSE)

      # Manifest.toml (v2.0) records this near the top:
      # julia_version = "1.10.4"
      version_line <- grep("^julia_version\\s*=", manifest_content, value = TRUE)

      if (length(version_line) == 0) {
        return(NULL)
      }

      version_match <- regmatches(
        version_line[1],
        regexec("julia_version\\s*=\\s*\"([^\"]+)\"", version_line[1])
      )

      if (length(version_match[[1]]) > 1) {
        version_match[[1]][2]
      } else {
        NULL
      }
    },
    error = function(e) {
      NULL
    }
  )
}


#' Check whether a Manifest.toml Julia version is compatible with the running Julia
#'
#' Compatibility is determined by major and minor version: stdlib versions are
#' pinned per minor release, so a manifest built with a different major/minor
#' Julia may break. Patch-level differences are considered compatible.
#'
#' @param manifest_version Julia version string from the manifest
#' @param current_version Julia version string of the running session
#'
#' @returns Logical. `TRUE` if major and minor versions match.
#' @noRd
#' @keywords internal
julia_version_compatible <- function(manifest_version, current_version) {
  tryCatch(
    {
      m <- package_version(manifest_version)
      c <- package_version(current_version)
      unclass(m)[[1]][1] == unclass(c)[[1]][1] &&
        unclass(m)[[1]][2] == unclass(c)[[1]][2]
    },
    error = function(e) {
      # If versions can't be parsed, don't block the user
      TRUE
    }
  )
}


#' Check Manifest.toml for a package
#'
#' Parses Manifest.toml to check if a package is installed and get its version.
#'
#' @param manifest_file Path to Manifest.toml file
#' @inheritParams find_jl_pkg_version
#'
#' @return List with components:
#'   \item{installed}{Logical. TRUE if package found in Manifest.}
#'   \item{version}{Character. Package version, or NULL if not found.}
#'
#' @noRd
#' @keywords internal
check_manifest_for_pkg <- function(manifest_file, pkg_name) {
  result <- list(
    installed = FALSE,
    version = "0.0.0"
  )

  if (!file.exists(manifest_file)) {
    return(result)
  }

  tryCatch(
    {
      # Read Manifest.toml
      manifest_content <- readLines(manifest_file, warn = FALSE)

      # Find the package section
      # Manifest.toml format (v2.0):
      # [[deps.PackageName]]
      # uuid = "..."
      # version = "1.2.3"

      # Look for the package
      pkg_pattern <- sprintf("\\[\\[deps\\.%s\\]\\]", pkg_name)
      pkg_idx <- grep(pkg_pattern, manifest_content)

      if (length(pkg_idx) == 0) {
        # Try alternative format (older manifests)
        pkg_pattern <- sprintf("\\[\"%s\"\\]", pkg_name)
        pkg_idx <- grep(pkg_pattern, manifest_content)
      }

      if (length(pkg_idx) > 0) {
        result$installed <- TRUE

        # Look for version in the next few lines
        # Read up to 20 lines after the package declaration
        search_lines <- manifest_content[pkg_idx[1]:(min(pkg_idx[1] + 20, length(manifest_content)))]

        version_line <- grep("^version\\s*=", search_lines, value = TRUE)

        if (length(version_line) > 0) {
          # Extract version string
          version_match <- regmatches(
            version_line[1],
            regexec("version\\s*=\\s*\"([^\"]+)\"", version_line[1])
          )

          if (length(version_match[[1]]) > 1) {
            result$version <- version_match[[1]][2]
          }
        }
      }
    },
    error = function(e) {
      cli::cli_inform(c("!" = paste0("Error reading Manifest.toml: ", conditionMessage(e))))
    }
  )

  result
}


#' Check Julia environment for a package
#'
#' Starts a Julia session, activates the Julia environment for sdbuildR, and checks if a package is installed and get its version.
#'
#' @inheritParams find_jl_pkg_version
#'
#' @returns List with components:
#'   \item{installed}{Logical. TRUE if package found in Manifest.}
#'   \item{version}{Character. Package version, or NULL if not found.}
#'
#' @noRd
check_julia_env_for_pkg <- function(pkg_name) {
  result <- list(
    installed = FALSE,
    version = "0.0.0"
  )

  result <- tryCatch(
    {
      # Check if package is installed
      is_installed <- tryCatch(
        {
          julia_eval(paste0(
            'using Pkg; !isnothing(findfirst(p -> p.name == "', pkg_name,
            '", Pkg.dependencies()))'
          ))
        },
        error = function(e) {
          FALSE
        }
      )

      # Check whether version is up to date
      if (is_installed) {
        installed_version <- tryCatch(
          {
            julia_eval(paste0(
              'string(Pkg.dependencies()[findfirst(p -> p.name == "',
              pkg_name,
              '", Pkg.dependencies())].version)'
            ))
          },
          error = function(e) {
            "0.0.0" # If can't determine version, assume it needs update
          }
        )
      } else {
        installed_version <- FALSE
      }

      list(
        installed = is_installed,
        version = installed_version
      )
    },
    error = function(e) {
      result
    }
  )

  result
}


#' Find installed version of Julia package
#'
#' Find the current version of a package by inspecting the Manifest.toml. If this does not work, verify its version in the Julia session. This function should only be run if Julia session was started and Julia environment was activated.
#'
#' @param pkg_name Name of the package to look for
#'
#' @returns Logical value indicating whether the package needs to be updated
#' @noRd
#'
find_jl_pkg_version <- function(pkg_name) {
  # Check if {jl_pkg_name}.jl is installed by examining Manifest.toml
  manifest_file <- file.path(julia_env_dir(), "Manifest.toml")
  pkg_check <- check_manifest_for_pkg(
    manifest_file,
    pkg_name
  )

  if (pkg_check$installed && pkg_check$version == "0.0.0") {
    # Try alternative way of finding package version if this did not work
    pkg_check <- check_julia_env_for_pkg(pkg_name)
  }

  pkg_check$version
}


#' Normalize a file path for use in Julia strings
#'
#' Builds on norm_path(), with an extra guard converting any remaining
#' backslashes to forward slashes so Julia doesn't interpret them as escapes.
#'
#' @param path File path
#' @returns Normalized path with forward slashes
#' @noRd
jl_path <- function(path) {
  gsub("\\\\", "/", norm_path(path))
}


#' Julia command-line options for an sdbuildR session
#'
#' Builds the value for `JULIACONNECTOR_JULIAOPTS`, which JuliaConnectoR passes
#' verbatim onto the Julia command line when it starts the Julia process.
#'
#' Two flags matter for start-up cost:
#' * `--project` activates the sdbuildR environment *before* any package is loaded.
#'   JuliaConnectoR's own `main.jl` runs `import Tables` at start-up; without this,
#'   that resolves against the default environment's manifest and Julia precompiles a
#'   second copy of the dependency tree under a different cache key, which sdbuildR
#'   then never reuses (JuliaLang/julia#56766).
#' * `--startup-file=no` stops the user's `~/.julia/config/startup.jl` from pulling the
#'   default environment's packages into the session, which causes the same problem.
#'
#' Options the user set themselves in `JULIACONNECTOR_JULIAOPTS` are preserved, and a
#' flag they specified is never overridden.
#'
#' @param env_dir Folder of the environment to activate, by default julia_env_dir().
#'
#' @returns Character string of Julia command-line options.
#' @noRd
jl_startup_opts <- function(env_dir = NULL) {
  user_flags <- strsplit(trimws(Sys.getenv("JULIACONNECTOR_JULIAOPTS")), "\\s+")[[1]]
  user_flags <- user_flags[nzchar(user_flags)]

  has_opt <- function(prefix) any(startsWith(user_flags, prefix))

  # JuliaConnectoR splices these into the command line unquoted, so a path
  # containing spaces has to be quoted here.
  quote_if_needed <- function(x) if (grepl("\\s", x)) shQuote(x) else x

  opts <- character()

  # Only activate the environment when its files are complete. Otherwise, use an empty
  # temporary one:
  # * Julia cannot start with a damaged Manifest.toml: JuliaConnectoR waits for a minute
  #   and gives up, so that the environment could not be repaired either.
  # * If Julia cannot find Tables, JuliaConnectoR installs it in the active project. In a
  #   folder that install_julia_env(remove = TRUE) just deleted, that would make a new
  #   environment, and without a project, it would change the user's own environment.
  if (is.null(env_dir)) {
    migrate_legacy_julia_env()
    env_dir <- julia_env_dir()
  }
  if (!is_julia_env_complete(env_dir)) {
    env_dir <- file.path(tempdir(), "sdbuildR-julia-start")
    dir.create(env_dir, showWarnings = FALSE)
  }

  if (!has_opt("--project")) {
    opts <- c(opts, paste0("--project=", quote_if_needed(jl_path(env_dir))))
  }

  if (!has_opt("--startup-file")) {
    opts <- c(opts, "--startup-file=no")
  }

  paste(c(user_flags, opts), collapse = " ")
}


#' Set up Julia environment for sdbuildR with init.jl
#'
#' @returns NULL
#' @noRd
run_init_julia_env <- function(quiet = FALSE) {
  # Find set-up location for sdbuildR in Julia
  env_path <- julia_env_dir()

  if (!quiet) {
    cli::cli_inform(c("i" = "Loading Julia packages..."))
  }

  tryCatch(
    load_julia_env(env_path),
    # A failure here almost always means the environment is stale rather than broken
    # code: a Manifest.toml built by an older sdbuildR does not contain the packages the
    # current init.jl loads. The provenance marker normally catches that, but
    # is_julia_env_marker_current() deliberately passes when the marker is missing, so a
    # stale environment can reach this point.
    error = function(e) {
      cli::cli_abort(
        c(
          "x" = "Could not load the Julia environment for {.pkg sdbuildR}.",
          "i" = "The environment at {.file {env_path}} looks incomplete or out of date - it may have been built by an earlier version of {.pkg sdbuildR} with different dependencies.",
          ">" = "Run {.code install_julia_env(force = TRUE)} to rebuild it.",
          "i" = "Original error: {conditionMessage(e)}"
        ),
        call = NULL
      )
    }
  )

  invisible(NULL)
}


#' Activate an environment and run init.jl
#'
#' @param env_path Folder of the environment.
#' @inheritParams julia_eval
#' @returns NULL, invisibly.
#' @noRd
load_julia_env <- function(env_path, opts = jl_startup_opts()) {
  # Julia is normally started with --project already pointing here (see
  # jl_startup_opts()), so activating again would be wasted work. It is only needed when
  # something else started Julia first - e.g. the user called JuliaConnectoR::juliaEval()
  # before use_julia(). Ask Julia to compare the paths, so path separators and
  # normalisation are handled on that side.
  needs_activate <- julia_eval(sprintf(
    'string(normpath(something(Base.active_project(), "")) != normpath(joinpath("%s", "Project.toml")))',
    jl_path(env_path)
  ), opts = opts)

  if (!identical(as.character(needs_activate), "false")) {
    julia_eval(sprintf(
      'using Pkg; Pkg.activate("%s"; io=devnull)',
      jl_path(env_path)
    ), opts = opts)
  }

  # No precompilation check here because the environment was already built and precompiled by install_julia_env(), and precompilation is only needed when a package is added or updated. Precompilation will automatically be triggered if needed, and it is also slow, so we avoid it here.

  julia_eval(paste0('include("', jl_path(system.file("init.jl", package = "sdbuildR")), '")'), opts = opts)
  invisible(NULL)
}
