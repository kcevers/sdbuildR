# Use specific GitHub release version of SystemDynamicsBuildR (rather than main/ or dev/)
use_github_release <- TRUE
# Or a local copy of SystemDynamicsBuildR.jl, e.g. before its release is on GitHub
jl_pkg_path <- Sys.getenv("SDBUILDR_JULIA_PKG_PATH")

# Names of variables and functions
P <- list(
  debug = FALSE,
  jl_pkg_name = "SystemDynamicsBuildR",
  jl_pkg_version_github_release = "0.5.1", # required version SystemDynamicsBuildR
  model_setup_name = "model_setup",
  func_name = "func",
  initial_value_name = "init",
  initial_value_names = "init_names",
  parameter_name = "constants",
  parameter_names = "constant_names",
  state_name = "current_state",
  change_prefix = "d",
  time_name = "t",
  change_state_name = "dSdt",
  times_name = "times",
  timestep_name = "dt",
  saveat_name = "saveat",
  savefrom_name = "savefrom",
  tstops_name = "tstops",
  # units_name = "units",
  # time_units_name = "time_units",
  # conveyor_suffix = "_conv",
  # delayN_suffix = "_delayN",
  # smoothN_suffix = "_smoothN",
  # delay_suffix = "_delay",
  # outflow_suffix = ".outflow",
  # acc_suffix = "_acc",
  # delay_idx_name = "idx",
  # past_suffix = "_past",
  # past_length_suffix = "_length",
  # fix_suffix = "_fix",
  # fix_length_suffix = "_fixlength",
  ensemble_prob_name = "ensemble_prob",
  ensemble_output_func = "output_func",
  ensemble_conditions = "ensemble_conditions",
  ensemble_pars = "ensemble_pars",
  ensemble_ctx = "ctx",
  ensemble_iter = "sim_id", # "i",
  ensemble_rng = "rng",
  ensemble_n = "ensemble_n",
  ensemble_total_n = "ensemble_total_n",
  ensemble_func_name = "prob_func",
  summary_df_name = "summary_df",
  summary_df_constants_name = "summary_df_constants",
  summary_df_init_name = "summary_df_init",
  sim_df_name = "df",
  prob_name = "prob",
  solution_name = "solve_out",
  ode_func_name = "ode_func",
  callback_func_name = "save_intermediaries",
  callback_name = "callback",
  intermediaries = "intermediaries",
  intermediary_df = "intermediary_df",
  intermediary_names = "intermediary_names",
  rootfun_name = "rootfun",
  eventfun_name = "eventfun",
  saveat_func = "saveat_func",
  init_sdbuildR = "init_sdbuildR"
)


#' Julia functions for the R functions in equations
#'
#' @noRd
#' @returns data.frame with a row for each R function: the names of the `R` and `julia`
#'   function (or distribution); how to translate its arguments (`syntax`, see
#'   emit_mapped_julia_call()); a last argument to add (`add_second_arg`); whether the Julia
#'   function needs a dot to work element by element, as R's does (`add_broadcast`); and
#'   whether to write out R's default values (`fill_defaults`).
get_syntax_julia <- function() {
  syntax_julia <- matrix(
    c(
      # Statistics
      "min", "r_min", "syntax1", "", FALSE,
      "max", "r_max", "syntax1", "", FALSE,
      "pmin", "min", "syntax1", "", TRUE,
      "pmax", "max", "syntax1", "", TRUE,
      "mean", "Statistics.mean", "syntax1", "", FALSE,
      "median", "Statistics.median", "syntax1", "", FALSE,
      "prod", "prod", "syntax1", "", FALSE,
      "sum", "sum", "syntax1", "", FALSE,
      "sd", "Statistics.std", "syntax1", "", FALSE,
      "cor", "Statistics.cor", "syntax1", "", FALSE,
      "cov", "Statistics.cov", "syntax1", "", FALSE,
      "var", "Statistics.var", "syntax1", "", FALSE,
      "range", "r_range", "syntax1", "", FALSE,
      "as.logical", "r_as_logical", "syntax1", "", TRUE,
      "seq", "range", "syntax_seq", "", FALSE,
      "seq.int", "range", "syntax_seq", "", FALSE,
      "seq_along", "range", "syntax_seq", "", FALSE,
      "seq_len", "range", "syntax_seq", "", FALSE,
      "sample", "StatsBase.sample", "syntax_sample", "", FALSE,
      "sample.int", "StatsBase.sample", "syntax_sample", "", FALSE,
      "cumsum", "cumsum", "syntax1", "", FALSE,
      "cumprod", "cumprod", "syntax1", "", FALSE,
      "cummax", "r_cummax", "syntax1", "", FALSE,
      "cummin", "r_cummin", "syntax1", "", FALSE,
      "diff", "r_diff", "syntax1", "", FALSE,
      "rep", "r_rep", "syntax1", "", FALSE,
      # R accepts any number in these, Julia only integers, and R's are NaN or Inf
      # at the poles (see src/r_functions.jl in SystemDynamicsBuildR.jl)
      "factorial", "r_factorial", "syntax1", "", TRUE,
      "lfactorial", "r_lfactorial", "syntax1", "", TRUE,
      "choose", "r_choose", "syntax1", "", TRUE,
      "gamma", "r_gamma", "syntax1", "", TRUE,
      "lgamma", "r_lgamma", "syntax1", "", TRUE,
      "beta", "r_beta", "syntax1", "", TRUE,
      "lbeta", "r_lbeta", "syntax1", "", TRUE,
      "trimws", "strip", "syntax1", "", TRUE,
      "abs", "abs", "syntax1", "", TRUE,
      "sign", "sign", "syntax1", "", TRUE,
      "cos", "cos", "syntax1", "", TRUE,
      "sin", "sin", "syntax1", "", TRUE,
      "tan", "tan", "syntax1", "", TRUE,
      # r_* versions give NaN outside the domain, as R does (see src/r_functions.jl
      # in SystemDynamicsBuildR.jl)
      "acos", "r_acos", "syntax1", "", TRUE,
      "asin", "r_asin", "syntax1", "", TRUE,
      "atan", "atan", "syntax1", "", TRUE,
      "atan2", "atan", "syntax1", "", TRUE,
      "sinh", "sinh", "syntax1", "", TRUE,
      "cosh", "cosh", "syntax1", "", TRUE,
      "tanh", "tanh", "syntax1", "", TRUE,
      "asinh", "asinh", "syntax1", "", TRUE,
      "acosh", "r_acosh", "syntax1", "", TRUE,
      "atanh", "r_atanh", "syntax1", "", TRUE,
      "cospi", "cospi", "syntax1", "", TRUE,
      "sinpi", "sinpi", "syntax1", "", TRUE,
      "tanpi", "tanpi", "syntax1", "", TRUE,
      "nchar", "length", "syntax1", "", TRUE,
      "floor", "floor", "syntax1", "", TRUE,
      "ceiling", "ceil", "syntax1", "", TRUE,
      "round", "round_", "syntax1", "", TRUE,
      "trunc", "trunc", "syntax1", "", TRUE,

      # Find
      # "which", "findall", "syntax1", "",
      # findmax(arr): Returns (max_value, index).
      # findmin(arr): Returns (min_value, index).

      "which.min", "argmin", "syntax1", "", FALSE,
      "which.max", "argmax", "syntax1", "", FALSE,
      "exp", "exp", "syntax1", "", TRUE,
      "expm1", "expm1", "syntax1", "", TRUE,
      # r_log() takes the base second, as R does
      "log", "r_log", "syntax1", "", TRUE,
      "log1p", "r_log1p", "syntax1", "", TRUE,
      # "logb", "logb", "syntax1", "", TRUE,
      "log2", "r_log2", "syntax1", "", TRUE,
      "log10", "r_log10", "syntax1", "", TRUE,
      "sqrt", "r_sqrt", "syntax1", "", TRUE,
      "dim", "size", "syntax1", "", FALSE,
      "nrow", "size", "syntax1", "1", FALSE,
      "ncol", "size", "syntax1", "2", FALSE,
      "cbind", "hcat", "syntax1", "", FALSE,
      "rbind", "r_rbind", "syntax1", "", FALSE,
      "rowSums", "r_rowsums", "syntax1", "", FALSE,
      "colSums", "r_colsums", "syntax1", "", FALSE,
      "rowMeans", "r_rowmeans", "syntax1", "", FALSE,
      "colMeans", "r_colmeans", "syntax1", "", FALSE,

      # Matrix functions
      "diag", "LinearAlgebra.diag", "syntax1", "", FALSE,
      "upper.tri", "r_upper_tri", "syntax1", "", FALSE,
      "lower.tri", "r_lower_tri", "syntax1", "", FALSE,
      "norm", "LinearAlgebra.norm", "syntax1", "", FALSE,
      "det", "LinearAlgebra.det", "syntax1", "", FALSE,
      "t", "transpose", "syntax1", "", FALSE,
      "rev", "reverse", "syntax1", "", FALSE,
      "print", "println", "syntax1", "", FALSE,
      "na.omit", "r_na_omit", "syntax1", "", FALSE,
      "eigen", "LinearAlgebra.eigen", "syntax1", "", FALSE,
      "getwd", "pwd", "syntax1", "", FALSE,
      "setwd", "cd", "syntax1", "", FALSE,
      "Filter", "filter", "syntax1", "", FALSE,
      "sapply", "map", "syntax_map", "", FALSE,
      "which", "findall", "syntax1", "", FALSE,
      "match", "r_match", "syntax1", "", FALSE,
      "unique", "unique", "syntax1", "", FALSE,
      "ifelse", "ifelse", "syntax1", "", TRUE,
      "class", "typeof", "syntax1", "", FALSE,
      # String manipulation
      "grep", "r_grep", "syntax1", "", FALSE,
      "strsplit", "split", "syntax1", "", FALSE,
      "paste0", "string", "syntax_paste", "", TRUE,
      "toupper", "uppercase", "syntax1", "", TRUE,
      "tolower", "lowercase", "syntax1", "", TRUE,
      "startsWith", "startswith", "syntax1", "", TRUE,
      "endsWith", "endswith", "syntax1", "", TRUE,
      "stringr::str_to_title", "titlecase", "syntax1", "", TRUE,
      # Sets
      "union", "union", "syntax1", "", FALSE,
      "intersect", "intersect", "syntax1", "", FALSE,
      "setdiff", "setdiff", "syntax1", "", FALSE,
      "setequal", "issetequal", "syntax1", "", FALSE,
      # is....()
      "rlang::is_empty", "isempty", "syntax1", "", FALSE,
      "all", "all", "syntax1", "", FALSE,
      "any", "any", "syntax1", "", FALSE,
      "is.infinite", "isinf", "syntax1", "", TRUE,
      "is.finite", "isfinite", "syntax1", "", TRUE,
      "is.nan", "isnan", "syntax1", "", TRUE,
      # https://docs.julialang.org/en/v1/base/collections
      # Julia: indexin, sortperm, findfirst
      "sort", "r_sort", "syntax1", "", FALSE,
      # Complex numbers
      "Re", "real", "syntax1", "", TRUE,
      "Im", "imag", "syntax1", "", TRUE,
      "Mod", "abs", "syntax1", "", TRUE,
      "Arg", "angle", "syntax1", "", TRUE,
      "Conj", "conj", "syntax1", "", TRUE,
      # Custom functions
      "logistic", "logistic", "syntax1", "", TRUE,
      "sigmoid", "logistic", "syntax1", "", TRUE,
      "hill", "hill", "syntax1", "", TRUE,
      "ricker", "ricker", "syntax1", "", TRUE,
      "logit", "logit", "syntax1", "", TRUE,
      "expit", "expit", "syntax1", "", TRUE,
      # step() is already an existing function in Julia, so we use make_step()
      # instead, as well as for the others for consistency
      "step", "make_step", "syntax1", "", FALSE,
      "pulse", "make_pulse", "syntax1", "", FALSE,
      "ramp", "make_ramp", "syntax1", "", FALSE,
      "seasonal", "make_seasonal", "syntax1", "", FALSE,

      "rbool", "rbool", "syntax1", "", FALSE,
      "rdist", "rdist", "syntax1", "", FALSE,
      "set.seed", "Random.seed!", "syntax1", "", FALSE,
      # Operators as functions
      "rem", "rem", "syntax1", "", TRUE,
      "mod", "mod", "syntax1", "", TRUE,
      "stop", "error", "syntax1", "", FALSE
    ),
    ncol = 5, byrow = TRUE,
    dimnames = list(NULL, c("R", "julia", "syntax", "add_second_arg", "add_broadcast"))
  )

  # Random numbers (r), density (d), cumulative probability (p) and quantiles (q)
  distributions <- c(
    unif = "Uniform", norm = "Normal", lnorm = "LogNormal", binom = "Binomial",
    nbinom = "NegativeBinomial", pois = "Poisson", exp = "Exponential", gamma = "Gamma",
    beta = "Beta", cauchy = "Cauchy", chisq = "Chisq", f = "FDist", geom = "Geometric",
    t = "TDist", weibull = "Weibull"
  )
  distributions <- data.frame(
    R = c(outer(c("r", "d", "p", "q"), names(distributions), paste0), "rmultinom"),
    julia = paste0("Distributions.", c(rep(distributions, each = 4), "Multinomial")),
    syntax = "syntaxD", add_second_arg = "", add_broadcast = FALSE
  )

  syntax_julia <- rbind(as.data.frame(syntax_julia), distributions)
  syntax_julia[["add_broadcast"]] <- as.logical(syntax_julia[["add_broadcast"]])

  # TRUE only when the Julia target takes the same arguments in the same order as the R
  # function, so filled defaults land in the right positions: distributions, seq, sample,
  # and faithful wrappers/custom functions that take options users may name out of order.
  # The other functions get the arguments as they are (Julia supplies its own defaults).
  syntax_julia[["fill_defaults"]] <-
    syntax_julia[["syntax"]] %in% c("syntaxD", "syntax_seq", "syntax_sample") |
      syntax_julia[["R"]] %in% c(
        "grep", "rep", "diff",
        "logistic", "sigmoid", "hill", "ricker",
        "step", "pulse", "ramp", "seasonal"
      )

  syntax_julia
}


#' Internal function to read a file of SystemDynamicsBuildR.jl
#'
#' From the local copy `jl_pkg_path` if set, else from GitHub.
#'
#' @param file Path of the file in the package, e.g. "Project.toml".
#' @param use_github_release Whether to fetch from GitHub release (TRUE) or main branch (FALSE)
#' @returns character vector of lines
#' @noRd
read_jl_pkg_file <- function(file, use_github_release = TRUE) {
  if (nzchar(jl_pkg_path)) {
    return(readLines(file.path(jl_pkg_path, file)))
  }
  ref <- ifelse(use_github_release, paste0("v", P[["jl_pkg_version_github_release"]]), "main")
  readLines(sprintf(
    "https://raw.githubusercontent.com/kcevers/%s.jl/%s/%s",
    P[["jl_pkg_name"]], ref, file
  ))
}


#' Internal function to fetch Project.toml of SystemDynamicsBuildR.jl
#'
#' @inheritParams read_jl_pkg_file
#' @returns character vector of lines from Project.toml
#' @noRd
fetch_jl_Project_toml <- function(use_github_release = TRUE) {
  lines <- read_jl_pkg_file("Project.toml", use_github_release)
  version <- sub('^version\\s*=\\s*"([^"]+)".*', "\\1", grep("^version\\s*=", lines, value = TRUE))
  if (!identical(version, P[["jl_pkg_version_github_release"]])) {
    stop("SystemDynamicsBuildR.jl is version ", version, ", but P requires ",
      P[["jl_pkg_version_github_release"]],
      call. = FALSE
    )
  }
  lines
}

#' Internal function to extract Julia version from Project.toml lines
#'
#' @param lines character vector of lines from Project.toml
#' @returns Julia version as a string, or NA if not found
#' @noRd
get_julia_version_from_Project_toml <- function(lines) {
  julia_version_line <- lines[grepl("^julia\\s*=\\s*\"([^\"]+)\"", lines)]
  if (length(julia_version_line) == 1) {
    julia_version <- sub("^julia\\s*=\\s*\"([^\"]+)\".*", "\\1", julia_version_line)
    return(julia_version)
  } else {
    warning("Could not find Julia version in Project.toml")
    return(NA)
  }
}


#' Internal function to create inst/setup.jl file for Julia
#'
#' @returns NULL
#' @noRd
#'
create_julia_setup <- function(use_github_release = TRUE) {
  jl_pkg_name <- P[["jl_pkg_name"]]
  rev <- ifelse(use_github_release, paste0(", rev = \"v", P[["jl_pkg_version_github_release"]], "\""), "")

  script_setup <- paste0(
    "# setup.jl - Sets up the Julia environment of sdbuildR (see install_julia_env())

println(\"Setting up Julia environment for sdbuildR...\\n\\n\")

using Pkg

# Use the environment path provided by R (install_julia_env), falling back to
# the directory of this script if setup.jl is run directly.
env_path = isdefined(Main, :sdbuildR_env_path) ? sdbuildR_env_path : @__DIR__
Pkg.activate(env_path)

# Compile once at the end, when the versions of all packages are known
ENV[\"JULIA_PKG_PRECOMPILE_AUTO\"] = \"0\"

# ", jl_pkg_name, ".jl from GitHub or, to develop it, from the local copy that
# the environment variable SDBUILDR_JULIA_PKG_PATH points to
pkg_path = get(ENV, \"SDBUILDR_JULIA_PKG_PATH\", \"\")
if isempty(pkg_path)
    println(\"\\nInstalling ", jl_pkg_name, ".jl from GitHub...\")
    Pkg.add(url = \"https://github.com/kcevers/", jl_pkg_name, ".jl\"", rev, ")
else
    println(\"\\nUsing ", jl_pkg_name, ".jl from \", pkg_path, \"...\")
    Pkg.develop(path = pkg_path)
end

# Install the other dependencies
println(\"\\nInstalling dependencies...\")
Pkg.instantiate()

# Optional packages (see julia_extras() in R/use_julia.R)
extras = isdefined(Main, :sdbuildR_extras) ? sdbuildR_extras : String[]
if !isempty(extras)
    println(\"\\nInstalling extras: \", join(extras, \", \"), \"...\")
    Pkg.add(extras)
end

# Precompile packages for faster loading
println(\"\\nPrecompiling packages...\")
Pkg.precompile()

println(\"\\nSetup complete!\")
"
  )

  # Write scripts
  filepath <- system.file("setup.jl", package = "sdbuildR")
  writeLines(script_setup, filepath)

  invisible()
}


#' Internal function to create inst/Project.toml and inst/init.jl files for Julia
#'
#' The environment holds SystemDynamicsBuildR.jl, which brings all packages the
#' models use, and Tables: JuliaConnectoR loads Tables when it starts if the
#' environment has it as a direct dependency (otherwise it falls back to a stub).
#'
#' @returns NULL
#' @noRd
#'
create_julia_project_toml_init <- function(use_github_release = TRUE) {
  lines <- fetch_jl_Project_toml(use_github_release = use_github_release)
  field <- function(name) {
    sub(sprintf('^%s\\s*=\\s*"([^"]+)".*', name), "\\1", grep(sprintf("^%s\\s*=", name), lines, value = TRUE))
  }
  uuid <- field("uuid")
  julia_compat <- field("julia")
  stopifnot(length(uuid) == 1, length(julia_compat) == 1)

  script_project_toml <- paste0(
    "name = \"sdbuildR\"\n\n",
    "[deps]\n",
    P[["jl_pkg_name"]], " = \"", uuid, "\"\n",
    "Tables = \"bd369af6-aec1-5ad0-b16a-f7cc5008161c\"\n\n",
    "[compat]\n",
    "Tables = \"1\"\n",
    "julia = \"", julia_compat, "\""
  )
  writeLines(script_project_toml, system.file("Project.toml", package = "sdbuildR"))

  # The models run in their own module (see src/run.jl in SystemDynamicsBuildR.jl);
  # Main gets the same names, so that translated equations can be evaluated in Main
  script_init <- paste0(
    "# init.jl - Loaded by sdbuildR when it starts Julia (see use_julia())\n\n",
    "using ", P[["jl_pkg_name"]], "\n",
    "using ", P[["jl_pkg_name"]], ": Distributions, LinearAlgebra, Random, Statistics, StatsBase\n\n",
    "# Marks that this file was loaded (see is_julia_init())\n",
    P[["init_sdbuildR"]], " = true\n"
  )
  writeLines(script_init, system.file("init.jl", package = "sdbuildR"))

  invisible()
}


#' Internal function to fetch exported Julia functions
#'
#' @inheritParams read_jl_pkg_file
#' @returns character vector of exported function names from the Julia package
#' @noRd
fetch_jl_functions <- function(use_github_release = TRUE) {
  lines <- read_jl_pkg_file(file.path("src", paste0(P[["jl_pkg_name"]], ".jl")), use_github_release)

  # Extract exported function names
  export_lines <- lines[grepl("^export\\s+", lines)]
  exported_function_lines <- gsub("^export\\s+(.+)", "\\1", export_lines)
  exported_functions <- unlist(strsplit(exported_function_lines, ",\\s*"))
  exported_functions <- trimws(exported_functions)

  exported_functions
}

##### Create Julia inst/init.jl, inst/setup_jl, inst/Project.toml #####
create_julia_setup()
create_julia_project_toml_init()

##### Overwrite Julia version in P with the one from Project.toml #####
jl_version <- get_julia_version_from_Project_toml(fetch_jl_Project_toml(use_github_release = use_github_release))
if (!is.na(jl_version)) {
  P[["jl_required_version"]] <- jl_version
} else {
  warning("Using default Julia version from P because it could not be fetched from Project.toml")
}

##### Create internal variables for syntax conversion #####
syntax_julia <- get_syntax_julia()


##### Protected names not to be used as variable names #####
protected_names <- c(
  # Reserved words in R
  "if",
  "else", "repeat", "function", "return", "while", "for", "in", "next", "break", "TRUE", "FALSE", # already protected
  "T", "F",
  # "NULL", "Inf", "NaN", "NA", "NA_integer_", "NA_real_", "NA_complex_", "NA_character_", # already protected
  "time", # used as first variable in simulation dataframe #"Time", "TIME",
  # "constraints",
  # Add Julia keywords
  "baremodule", "begin", "break", "catch", "const", "continue", "do",
  "else", "elseif", "end", "export", "false", "finally",
  "global", "error", "throw",
  "import", "let", "local", P[["func_name"]], "module", "quote", "return", "struct", "true", "try", "catch", "using",
  "Missing", "missing", "Nothing", "nothing",

  # Add R custom functions, and those generated R code calls (not all exported)
  get_exported_functions("sdbuildR"),
  runtime_helpers,

  # Add Julia custom function names
  fetch_jl_functions(use_github_release = use_github_release),

  # The modules models can use, and the arguments of their functions (see
  # compile_julia.R)
  "Distributions", "LinearAlgebra", "Random", "Statistics", "StatsBase",
  "sdbuildR_values", "sdbuildR_recorder",

  # These are variables in the ode and cannot be model element names
  unname(unlist(P[names(P) %in% c(
    "jl_pkg_name", "model_setup_name", "func_name", "initial_value_name",
    "initial_value_names", "parameter_name", "parameter_names",
    "state_name", "time_name", "change_state_name", "times_name",
    "timestep_name", "saveat_name", "ensemble_iter",
    "ode_func_name", "callback_func_name", "callback_name", "intermediaries",
    "rootfun_name", "eventfun_name",
    "init_sdbuildR"
  )]))
) |> unique()

##### Save internal variables for global access throughout the package #####
usethis::use_data(syntax_julia, P,
  protected_names,
  internal = TRUE, overwrite = TRUE
)
