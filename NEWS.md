# sdbuildR (development version)

## Breaking changes

* Misspelled or unknown arguments are now an error instead of being silently
  ignored, with a suggestion for the closest valid argument (e.g.
  `update(sfm, x, eqm = 5)`: "Did you mean `eqn`?"). This applies to
  `update()`, `sim_settings()`, `simulate()`, `ensemble()`, `verify()`, the
  `plot()` and `as.data.frame()` methods, and near-misses of the standard fields
  in `meta()`. In `update()`, all arguments after `type` must now be named.

* `simulate()` and `ensemble()` now raise an error (class
  `sdbuildR_simulation_error`) when the simulation fails, showing the original
  error message and, where it can be traced, the equation it came from (e.g.
  "In the equation of flow `out`, `sqrt("a")` failed"). Previously they gave a
  generic warning and returned an object with `success = FALSE`. The message
  also shows how to print the generated code. `verify()` still reports a failed
  simulation as a failed test.

* `step()` is no longer exported, so loading sdbuildR no longer masks
  `stats::step()`. It can still be used in model equations. `saveat_func()` is no
  longer exported either.

* `round_IM()`, `indexof()`, `length_IM()`, `contains_IM()` and `%REM%` are
  removed. Imported Insight Maker models used them; these models now have
  regular R code instead, such as `floor(x + 0.5)` for `round_IM(x)`. If a model
  that you imported with an earlier version uses one of them, import it again.

* xml2 is now a suggested package, as it is only needed to import Insight Maker
  models from a URL or an `.InsightMaker` file. `import_insightmaker()` asks to
  install it if it is missing. textutils is no longer needed.

* Name arguments (`name`, `to`, `from`, `source`, `vars`, ...) that are calls are
  now evaluated, so `constant(sfm, paste0("k", i), eqn = 1)` creates `k1`, `k2`,
  ... in a loop. Bare names are still taken literally, but a warning is given
  when an R object of the same name exists and no model variable does, pointing
  to `!!`: for names (e.g. `nm <- "energy"; stock(sfm, nm)` creates a stock
  called `nm`) and for equations (e.g. `constant(sfm, "k", eqn = i)` refers to a
  variable `i`).

* `stockflow()` evaluates `version` like any other argument, so
  `v <- 2; stockflow("jdr", version = v)` loads version 2. Previously `v` was
  taken as the text of the version, which failed. A version written without
  quotes, such as `version = v1.0.0`, now needs them (`version = "v1.0.0"`).

* Julia no longer offers solvers for stiff models. `Rosenbrock23()`, and the
  deSolve methods that were translated to it (`lsode`, `lsodes`, `bdf`,
  `bdf_d`, `vode`, `daspk`, `radau`, `impAdams`, `impAdams_d` and the `irk`
  methods), now switch to `Tsit5()` with a warning when simulating in Julia.
  Simulate stiff models in R.

* `export_model()` no longer exports to Psychomodels: `format = "psychomodels"`
  and its arguments are removed. `format = "latex"` (below) writes the model's
  equations.

## LaTeX export

* `export_model(format = "latex")` writes a model as a system of equations, for
  a paper or its appendix: the rate of change of each stock, the equations of
  the flows and auxiliaries, the definitions of custom functions, lookup
  tables, input signals and the sdbuildR functions used (such as `hill()`),
  and the initial values and constants. Divisions are written as fractions,
  powers as superscripts and random draws as distributions. `symbols` sets the
  symbol of each variable (e.g. `symbols = c(energy = "E")`), or writes each
  variable as its label (`symbols = "label"`).

## Importing from Insight Maker

* `import_insightmaker()` is rewritten. It now reads equations by the rules of
  Insight Maker instead of replacing pieces of text, and is about ten times as
  fast: the World3 model, with 247 variables, takes 0.9 s instead of 10 s. The
  following failed before, or gave other values than in Insight Maker:
    * macros;
    * functions written after a value, such as `{3, 1, 2}.Sort()`;
    * `For` loops with `By`, `Try`, `Throw`, and `Return` outside of a function;
    * the order of operations of `mod` and `not`;
    * times in another unit than that of the simulation, such as `{6 Months}` in
      a model in years, which is now `0.5`;
    * `Lookup()` of an expression or of the time, `TimeEnd` and `TimeLength`;
    * variables with random numbers, which kept their first value during the
      whole simulation;
    * `RandDist()`, and the parameters of `RandLognormal()`, `RandGamma()` and
      `RandNegativeBinomial()`. `RandTriangular()` no longer needs EnvStats.

* When part of a model cannot be imported, the rest still is, and a message names
  the variables. Before, one equation could stop the import. Functions that
  sdbuildR does not have, such as `Delay1()` and `Smooth()`, stay in the
  equations, to be replaced with `update()`. Stocks that are conveyors, actions,
  and the minimum and maximum of variables are now reported too.

* A variable with the name of an R function that imported equations can use, such
  as `mean`, now gets a number (`mean_1`), so that the function still works in
  Julia.

* `insightmaker_to_json()` keeps the names of the variables, and includes macros
  and units. Before, it changed the names (e.g. `Birth rate` to `Birth_rate`), but
  not in the equations.

* Imported models keep the original Insight Maker model in `import_metadata` when
  they are saved with `saveRDS()`.

## Julia setup

* sdbuildR now keeps a Julia environment per Julia minor version, so updating
  Julia (e.g. from 1.12 to 1.13) no longer leaves `use_julia()` with an
  environment built for another version. When the running Julia has no
  environment yet, `use_julia()` offers to set it up in an interactive session,
  and otherwise stops with a message to run `install_julia_env()`. Environments
  for other Julia versions are removed once the new one is ready. An existing
  environment is moved to the new layout, without rebuilding it.

* `use_julia(restart = TRUE)` checks the environment again, so that switching
  Julia versions before restarting (e.g. with `JULIAUP_CHANNEL`) is picked up.

* The Julia environment is smaller: sdbuildR now installs SystemDynamicsBuildR.jl,
  which brings the solvers and other packages it needs, and Tables, which
  JuliaConnectoR needs. CSV, DataFrames, DiffEqCallbacks and
  OrdinaryDiffEqRosenbrock are no longer installed: 115 packages instead of 165.
  After updating sdbuildR, `use_julia()` offers to update the environment, or
  asks to run `install_julia_env()` when not run interactively.

## Faster model building

* Editing a model (`update()`, `stock()`, `flow()`, `sim_settings()`, ...) no
  longer generates its simulation code, which took 0.1 to 0.35 s per edit and
  more as the model grew. The code is now generated when the model is run or
  exported (`simulate()`, `ensemble()`, `verify()`, `export_model()`), and
  reused while the model stays the same. Building a model of 120 variables one
  edit at a time takes 3 s instead of 42 s. As a result, circular equations no
  longer cause warnings while a model is being built: `summary()` lists them,
  and `simulate()` reports them as an error.

* In R, `simulate()` with `only_stocks = FALSE` evaluates the model once per
  step instead of once more at every saved time (see the bug fix on saved
  random values below). With the Euler method this makes simulations about 1.4
  to 1.8 times faster; with RK4, which evaluates the model four times per step,
  up to 1.1 times.

* `update(df = )` adds all variables of the same type together. A data frame with
  200 variables takes 0.2 s instead of 0.8 s.

## Faster simulations

* In R, `ensemble()` now runs all simulations at once with the methods `"euler"`
  (the default), `"rk2"` and `"rk4"`, instead of one after the other. It also
  computes the summary statistics of all time points together. For example, 100
  simulations of the `sir` template take 0.4 s instead of 7 s, and of the
  `crielaard2022` template 2 s instead of 58 s.

  The results are the same as before, with two exceptions. Models with random
  numbers in flows or auxiliaries draw these in another order, so that a seed
  gives other values. The same holds for random constants and initial values
  after the first 500 simulations.

  Equations for which this is not possible, such as those with `sum()` or a
  custom function with a loop, are computed for each simulation in turn. Other
  methods run each simulation separately, as before. `future::plan()` is now
  only used for these methods, and for ensembles of more than 500 simulations.

* Julia simulations no longer generate and run a script each time. sdbuildR
  now sends the code of the model to SystemDynamicsBuildR.jl, which compiles
  the model once and reuses it as long as its equations stay the same, also
  when only the values of constants or initial values change. The results come
  back in a binary file instead of a CSV file. For the JD-R template, running
  `simulate()` again takes 0.03 s instead of 0.7 s, the first `simulate()` in a
  session 0.8 s instead of 3.6 s, and `ensemble(n = 50)` 0.4 s instead of 4.4 s.
  Julia ensembles now also gain from more threads: with 4, `ensemble(n = 1000)`
  takes 1.5 s instead of 6.9 s.

* In R, the generated model function no longer evaluates its equations with
  `with()`, so that R can compile them, and no longer filters the values to
  save at each step. Simulating the JD-R template takes 0.8 to 1.0 s instead of
  1.2 to 1.5 s.

## Bug fixes

* In Julia models, numbers in equations were rounded to 7 digits, e.g.
  `3.14159265358979` to `3.141593` and `123456789.123` to `123456789`. They now
  keep all digits.

* In Julia models, the density, distribution and quantile functions used only the
  whole part of a number: `pnorm(0.5)` gave `pnorm(0)`. They failed for variables
  (`pnorm(x)`), and the functions of the t, F and negative binomial distributions
  always failed. They now give R's results.

* In Julia models, `1:3 * 2` was computed as `1:(3 * 2)`, `seq(5)` was empty, and
  `stop()` did not stop the simulation. `sample()`, `sapply()`, `list()`, loops
  over `seq_along()`, `rmultinom()`, and the random numbers of the t, F and
  negative binomial distributions failed.

* Constants and the initial values of stocks can now use auxiliaries and flows, of
  which they take the value at the start of the simulation.

* Custom functions and variables made with `custom_func()` can use each other in
  any order. A variable failed if what it uses was defined after it.

* In R, a `step()` that starts at the start of the simulation had only half of its
  height at that time.

* The message about circular dependencies now names the variables in the right
  order: "a depends on b" was given if b depends on a.

* `clean_name()` no longer produces names containing periods (e.g. `x_1_1.1`)
  and uses the smallest free suffix (`x_2`).

* Custom functions can define variables in their body, e.g.
  `custom_func(sfm, f, eqn = "function(x, y) { z <- x * y; z + 1 }")`.
  `simulate()` stopped with "Undefined variable reference(s)" for such
  variables, and for loop variables and the arguments of inner functions.

* Non-negative stocks (`sim_settings(keep_nonnegative_stock = TRUE)`) failed in R
  ("object 'init' not found") and oscillated instead of staying at zero in Julia.
  Both backends now use the same rule: a step that would take the stock below
  zero lands it on zero, and equations always see the stock as `>= 0`.

* Adaptive solvers in Julia (e.g. `Tsit5()`, `BS3()`) now adapt their
  step size. They were forced to fixed steps of `dt`, which could make a
  simulation blow up where the same model ran fine in R. They now use the same
  settings as deSolve: steps of at most `dt` and tolerances of `1e-6`.

* The noise term in the `cusp` template was scaled such that its size depended
  on `dt`; it is now `sigma * rnorm(1) / sqrt(dt)`. See the new "Random noise in
  flows" section of `?sim_settings`.

* `export_model(format = "deSolve")` now includes the definitions of the
  sdbuildR helper functions a model uses (e.g. `step()`, `pulse()`), so the
  exported script runs without sdbuildR.

* `plot()` of a `verify()` result failed ("subscript out of bounds") when `test`,
  `label` or `status` filtered out some, but not all, of the selected
  conditions. The slider and dropdown now also show the conditions in the order
  of `condition`, like the subplots.

* Errors about problems in a model found while simulating now name the function
  that was called (`simulate()`, `ensemble()` or `verify()`), not an internal
  one.

* With `only_stocks = FALSE`, auxiliaries and flows that draw random numbers
  (e.g. `rnorm()`) were saved with new draws instead of the values the
  simulation used, because both backends evaluated the model again at each
  saved time. The saved values are now the ones computed during the run, so with
  Euler the saved flows add up to the stocks. In R this applies to the methods
  `"euler"`, `"rk2"` and `"rk4"`; deSolve's other methods are unchanged. In
  Julia, seeded simulations of such models give different results than before,
  and the stocks no longer depend on whether the flows are saved.

* Julia ignored `only_stocks = TRUE`, the default: `simulate()` also returned
  the flows and auxiliaries, and `simulate()` and `ensemble()` computed them for
  saving. They now return only the stocks, as in R, without that extra work.

* Seeded ensembles in Julia now give the same results whatever the number of
  Julia threads, as each simulation gets its own seed. Before, the results
  depended on how the simulations were divided over the threads.

* In Julia, `ensemble()` no longer fails as a whole when one simulation fails.
  As in R, simulations that fail are left out of the results and the summary
  statistics, with a warning that gives their number and the first error;
  `ensemble()` stops with an error only if all of them fail.

* When the Julia solver stops early (e.g. because a stock becomes infinite),
  `simulate()` and `ensemble()` now say so in a warning, and give `NaN` for the
  times it did not reach.

* In Julia models, a function of the model with the name of an R function (e.g.
  `beta()`) was translated as that R function. The model's own function is now
  called.

* `simulate()` and `ensemble()` in Julia no longer say "Julia session is
  already initialized" at every run.

* Julia models now give `NaN` where R does, instead of stopping with an error:
  for `sqrt()`, `log()`, `log2()`, `log10()`, `log1p()`, `asin()`, `acos()`,
  `acosh()` and `atanh()` outside their domain (e.g. `sqrt(-1)`), and for a
  negative number to a power that is not a whole number (e.g. `(-8)^(1/3)`).

* In Julia models, `log(x, base)` gave the logarithm of `base` to base `x`, as
  Julia's `log()` takes the base first, and `log(x, base = b)` failed.
  `nrow()`, `ncol()`, `choose()`, `factorial()` and `atan2()` failed, and so
  did `log()`, `log1p()`, the hyperbolic functions, `%%` and `%/%` on vectors.
  `gamma()`, `lgamma()`, `beta()`, `lbeta()` and `lfactorial()` failed; they
  now give R's results, also for negative numbers (e.g. `NaN` for
  `gamma(-1)`). `max()` and `min()` of a vector and a number (e.g.
  `max(x, 0)`) failed.

* In Julia models, arguments with `==`, `!=`, `>=` or `<=` were taken for named
  arguments, so that e.g. `ifelse(x >= 1, 2, 3)` stopped with "Invalid
  argument".

* In Julia models, named arguments in another order than in the function's
  definition were mixed up, e.g. in `round(digits = 1, x = y)`. `c()` with a
  vector, e.g. `c(w, 1)`, gave a vector in a vector instead of a longer one.
  `seq()` with `length.out` failed, and `paste0()` with `collapse` separated the
  characters of a single string.

* In Julia models, `%%`, `%/%`, `%in%` and `!` now follow R's order of
  operations: `a + b %% c` was computed as `(a + b) %% c`, and `!a == b` as
  `(!a) == b`. `x %in% y` now checks each element of `x`, and `&`, `|` and `!`
  now work element by element on vectors, as in R; they failed on vectors.

* R equations are now translated to Julia in one way only, from their parse
  tree; the older text-based translation, used when that failed, is removed.
  Equations that cannot be translated stop with an error that names what is
  not supported, e.g. a function with a `...` argument.

* Lookups with `extrapolation = "NA"` failed to simulate ("object 'na' not
  found" in R).

* In R, a lookup with a `source` is now saved under its own name, e.g. `effect`,
  as in Julia. It was saved as `effect(x)`, so that `plot()` left it out and
  `vars = "effect"` gave an empty result.

* In R, text in a model, e.g. `constant(mode, eqn = "'fast'")`, no longer turns
  the numbers in the results into text too, for which `plot()` and `ensemble()`
  failed. Text itself is not saved: such constants are left out, and such
  auxiliaries are `NA`.

* `ensemble()` in R now returns the generated code in `script`, as `simulate()`
  does. It was `NULL`.

* The `min` and `max` of an ensemble in R are `NA` at a time without any values.
  They were `Inf` and `-Inf`, with a warning.

* Custom functions can have default arguments with a call, e.g.
  `function(x, top = max(a, 1))`. `custom_func()` stopped with an error about
  brackets.

* Defining a variable as a function, e.g.
  `constant(sfm, f, eqn = "function(x) x")`, gives the error that points to
  `custom_func()`. The error itself failed.

* `nonnegative()` works on each value of a vector. It returned only the largest
  value.

* After `change_type()` turned a flow into another type, `print()` still listed
  it as an inflow or outflow of its stock.

* `export_model(format = "deSolve")` now stops on the same problems as
  `simulate()` (e.g. an undefined variable), instead of writing a script that
  fails.

* The tests no longer remove and reinstall the user's Julia environment. After
  `devtools::load_all()`, the tests of parallel ensembles are skipped: their
  workers would load the installed sdbuildR rather than the code under test,
  and run its Julia setup.

# sdbuildR 2.2.3

* `import_insightmaker()`, `url_to_insightmaker()`, and `insightmaker_to_json()` now fail gracefully, e.g., when internet is not available.

* `install_julia_env()` no longer rebuilds an environment that is already up to date.
  Use the new `install_julia_env(force = TRUE)` for a deliberate clean rebuild.

* The Julia environment now installs only the four `OrdinaryDiffEq` solver
  sub-packages sdbuildR actually uses, rather than `OrdinaryDiffEq`. This removes
  12 packages from the environment and makes loading faster. In addition, 
  `PrecompileTools` is added as a Julia dependency for faster Julia simulations.Updating to this sdbuildR version thus requires re-running `install_julia_env()` again.

# sdbuildR 2.2.2

* `url_to_insightmaker()` again extracts models from Insight Maker URLs. Insight
  Maker now serves the model as escaped JSON, which the previous pattern could
  not match; the model is read from the embedded JSON instead.

* Fixed several errors when importing Insight Maker models. Models with no flows
  and no links, models whose `Setting` element has no `Version` or a
  non-numeric one, and files whose root element has more than one child all
  failed to import. A model without a `Setting` element now gives an
  informative error instead of an internal one.

* Fixed the model title, author, and id being truncated when the title contains
  a comma or an equals sign. This meta-data is now stored as attributes of the
  `<header>` element of an `.InsightMaker` file; files written by earlier
  versions of `sdbuildR` are still read.

* Fixed numeric values in `.json` models being reformatted on import, which
  turned an initial value of `1` into `" 1.0"`.

# sdbuildR 2.2.1

* Updated the vignette "Formalizing Job-Demands Resources Theory" and added teaching materials for summer school Theory Building in Psychology in the Github Pages website.

* `plot.simulate_stockflow()` gained several new arguments for laying out and
  styling trajectories:
    * `vars_display` chooses how variables are arranged across panels.
      `"vstack"` (the default) stacks stocks in a panel above the other
      variables; `"hstack"` places the stock panel beside the others; and
      `"joint"` draws every variable together in a single panel. For example,
      `plot(sfm, vars_display = "joint")`.
    * `line_type` sets the line dash style. Pass one style for everything
      (`line_type = "dash"`), one style per variable
      (`line_type = c(S = "solid", I = "dot")`), or one style per variable type
      (`line_type = list(stock = "solid", flow = "dash")`). By default, stocks,
      flows, and auxiliaries are solid while constants and lookups are dashed.
    * `order` sets the order in which variables appear in the legend and are
      drawn. For example, `order = c("I", "S")` puts `I` first; any variables you
      leave out follow in their usual order. `order` defaults to `vars`, so the
      order you list variables in `vars` is followed unless you set `order`
      explicitly.
    * `fill_flows` shades the area under flow lines. Use `fill_flows = FALSE` to
      draw flows as plain lines.
    * `show_legend` shows or hides the legend, e.g. `show_legend = FALSE`.
      `line_type`, `order`, and `show_legend` also work in
      `plot.ensemble_stockflow()` and `plot.verify_stockflow()`.

* `export_model(sfm, format = "sdbuildR")` now quotes non-standard-evaluation arguments. For example, instead of `stock(a, eqn = runif(1))`, it returns `stock("a", eqn = "runif(1)")`.


# sdbuildR 2.2.0

* Renamed several `plot.stockflow()` arguments for clarity: `minlen` is now
  `flow_length`, `nodesep` is now `spacing`, `pad` is now `margin`,
  `dependency_col` is now `color_dependency`, and `label_col` is now
  `font_color`. The old names are no longer recognized.

* Fixed time animations for variables that start with non-finite values, such
  as `NaN` from a `0/0` ratio at initialization. These plots now build without
  plotly trace-length warnings.

* Time animations can now be tuned with `control_options` in
  `plot.simulate_stockflow()`, `plot.ensemble_stockflow()`, and
  `plot.verify_stockflow()`. Use `duration`, `frame_ms`, `transition_ms`, or
  `max_frames` to control speed and smoothness.

* `plot.stockflow(show_eqn = TRUE)` now labels equations by variable type:
  `Initial value =` for stocks, `Rate =` for flows, `Value =` for constants,
  and `Equation =` for auxiliaries. Hover tooltips use the same wording.

* `install_julia_env()` now reinstalls the Julia environment from a clean
  sdbuildR user data directory.

* Informational messages are now controlled consistently with `quiet` in
  `ensemble()`, `simulate()`, `use_julia()`, and `install_julia_env()`.
  `ensemble(verbose = )` is deprecated.

* *Breaking:* `plot.stockflow()` now uses `colors` instead of `stock_col` and
  `flow_col`. `colors` accepts a single colour, a list keyed by variable type,
  or a named vector keyed by variable name. Constants and auxiliaries can now
  be coloured as well.

* Dependency arrows in `plot.stockflow()` now default to open arrow heads. Use
  the new `arrowhead_dependency` argument to choose a different shape.

* Plots and diagrams can now use Fontsource webfonts by passing a Fontsource id
  such as `"eb-garamond"` or `"source-serif-4"` to `font_family`. System fonts,
  such as `"Times New Roman"`, still work as before. *Breaking:* the default
  plot font changed from `"Times New Roman"` to `"stix-two-text"`; set
  `options(sdbuildR.font_family = "Times New Roman")` to restore the old
  default.

* *Breaking:* `sim_settings()` now uses `save_by`, `save_times`, and
  `save_length` for output times. These replace the removed `save_at` and
  `save_n` arguments.

# sdbuildR 2.1.0

* The plotting `line_width` and `alpha` arguments now accept a richer grammar.
  In `plot.ensemble_stockflow()` they style three layers independently: the
  central-tendency line (`central`), the uncertainty band (`spread`), and the
  individual trajectories (`sims`). Pass a single value (applied everywhere), a
  named per-variable vector (names are variable labels, like `colors`), or a list
  keyed by layer (e.g. `line_width = list(central = 3, spread = 0, sims = 1)`),
  optionally with per-variable vectors inside each layer. `colors` likewise
  accepts a *partial* named vector now: name only the variables you want to
  recolour and the palette fills the rest. *Breaking:* the `central_line_width`
  argument is removed; use `line_width = list(central = ...)` instead. The
  ensemble defaults changed to `line_width = list(central = 3, spread = 0,
  sims = 1)` and `alpha = list(central = 1, spread = 0.3, sims = 0.3)` (the
  trajectory width is thinner and the band is drawn without a border by default).

* Improved the placement of condition sliders/dropdowns
  (`condition_display = "slider"`/`"dropdown"`) in `plot.ensemble_stockflow()`
  and `plot.verify_stockflow()`.
  Plots with condition controls now have a fixed height, sized to the number of
  stacked controls. The gap
  between stacked controls can be tuned via
  `control_options = list(spacing = ...)` (now in pixels; `NULL` keeps the
  automatic default).

* Fixed `condition_display = "dropdown"`: selecting a condition from the
  dropdown(s) did not update the plot when several condition parameters were
  varied, because the handler waited for a relayout event that plotly.js never
  emits for dropdown buttons. The handler now reacts to the button-click event.


* `ensemble()` chooses which summary statistics to compute via `central` and
  `spread`, mirroring the vocabulary of `plot.ensemble_stockflow()`. `central` is
  one or more of `"mean"`, `"median"`, or `"none"`; `spread` is one or more of
  `"quantile"` (quantile columns at the probabilities given by `quantiles`),
  `"sd"`, `"range"` (returned as `min`/`max` columns), or `"none"`. Unlike in
  `plot()`, here they are the *set* of statistics to compute (each becomes a
  column), not a preference order. A `missing_count` column is now always
  returned. `central`, `spread`, and `quantiles` can also be set on the model via
  `sim_settings()`; passing them to `ensemble()` overrides the model's settings
  for that call. *Breaking:* this replaces the short-lived `summary_stats`
  argument; quantile columns are named `quant1`, `quant2`, ... (in the order of
  `quantiles`; the probabilities are stored in the object's `quantiles` field).
  Both accept lenient spellings (e.g. `"Medians"`, `"SDs"`, `"min-max"`).

* `plot.ensemble_stockflow()` gains `central` and `spread` arguments, each a
  preference vector. `central` (`"mean"`, `"median"`, `"none"`) picks the central
  line and `spread` (`"quantile"`, `"sd"`, `"range"`, `"none"`) picks the
  uncertainty band; the first option whose statistics are present in the summary
  is used. `central` replaces the previous
  `central_tendency` argument. Both accept lenient spellings (e.g. `"Medians"`,
  `"SDs"`).

* Fixed a bug where `simulate()` with `language = "julia"` ignored the `seed` set
  via `sim_settings()`, so models with random elements were not reproducible.
  Seeded Julia simulations are now reproducible, matching the R backend and the
  existing behaviour of `ensemble()`.

* The `plot()` methods for `simulate_stockflow`, `ensemble_stockflow`, and
  `verify_stockflow` results gain a `line_width` argument controlling the width
  of the plotted trajectories. It accepts either a single value applied to all
  variables, or a vector with one value per variable (mirroring `colors`).
  Defaults to `2`.

* In `plot.ensemble_stockflow()`, the `central_tendency_width` argument has been
  renamed to `central_line_width` and now also accepts a vector with one
  value per variable (like `line_width`), in addition to a single value.

* The `as.data.frame()` methods for `simulate_stockflow`, `ensemble_stockflow`,
  and `verify_stockflow` results can now subset their output by variable with
  `vars` and by variable type with `type`, matching `as.data.frame.stockflow()`
  and `plot()`. For consistency, the selection argument is now called `vars`
  everywhere (in both `as.data.frame()` and `plot()`); `name` remains reserved
  for the model-editing functions (`update()`, `stock()`, `flow()`, ...). The
  `name` argument of `as.data.frame.stockflow()` has been renamed to `vars`.

* `plot.stockflow()` gains three layout-control arguments. `direction` sets the
  overall flow direction (`"LR"`, `"TB"`, `"RL"`, or `"BT"`; default `"LR"`).
  `align` lines variables up across the flow direction (one or more groups,
  placed on the same Graphviz rank). `order` sequences variables along the flow
  direction as a soft hint via invisible edges, so it nudges the layout without
  overriding the real flows. All three accept any variable (not only stocks).

* The sdbuildR Julia environment is now stored in a persistent user directory
  (via `tools::R_user_dir()`) instead of inside the installed package. It now
  survives reinstalling or updating sdbuildR, so you no longer have to rebuild
  it after every package update, and installation works on read-only or
  system-wide library locations. You are prompted to rebuild it with
  `install_julia_env()` only when its dependencies actually change.

* `use_julia()` and `simulate()` now detect when the sdbuildR Julia environment
  was built with a different version of Julia than the one currently running
  (for example after reinstalling or updating Julia) and prompt you to rebuild
  it with `install_julia_env()`, instead of failing.

* `install_julia_env()` now reports clearly when setup is interrupted (for
  example by cancelling the 10-25 minute install), prompting you to run it
  again.

* `plot.stockflow()` now uses default `minlen = 1` instead of `minlen = 2` to create shorter flow edges.

* `plot.stockflow()` gains a `show_eqn` argument (default `TRUE`). Each
  variable's equation is shown on a new line beneath its label, in a smaller
  font and the same colour as the label, wrapped to `wrap_width`. Set
  `show_eqn = FALSE` to hide the equations.

* `plot.stockflow()` gains a `show_tooltip` argument (default `TRUE`) to control
  whether equations are shown as tooltips on hover.

* `plot.stockflow()` gains a `label_col` argument to set the colour of variable
  labels (and of the equation text when `show_eqn = TRUE`).

* `plot()` for simulation, ensemble, and verify results gains an `animation`
  argument. Use `animation = "time"` to cumulatively reveal trajectories over
  time with a play button and time slider. For ensemble and verify plots, time
  animation is supported for a single condition (one panel).

* `plot.ensemble_stockflow()` and `plot.verify_stockflow()` gain a
  `condition_display` argument. In addition to the default `"subplots"`, use
  `"slider"` or `"dropdown"` to show one condition/test at a time and select it
  interactively. These controls now (a) draw only one condition's traces and
  swap the data client-side, so they stay fast even for ensembles
  with many conditions; (b) label each condition with its parameter values; and
  (c) for a crossed ensemble (`cross = TRUE`) with two or more parameters, show
  one control per parameter instead of a single condition selector. The
  interactive controls are self-contained and require no running R session, so
  they work in static HTML (e.g. pkgdown articles and Quarto slides).

## Bug fixes

* Fixed `citation("sdbuildR")` to report the package's release year and version number without the developmental suffix.

# sdbuildR 2.0.0

## Breaking changes

* `stockflow()` is now the constructor for stock-and-flow models. Code that
  used `xmile()` or the development-only `sdbuildR()` constructor should call
  `stockflow()` instead.

* `update()` now replaces the old `build()` workflow for general model edits.
  For clearer model-building code, use `stock()`, `flow()`, `constant()`,
  `aux()`/`auxiliary()`, `lookup()`, and `custom_func()`.

* `stockflow` is now the primary model class. Code that checked for
  `sdbuildR_xmile` or `sdbuildR` should check for `stockflow` instead.

* `simulate()` now returns `simulate_stockflow` objects, `ensemble()` returns
  `ensemble_stockflow` objects, `verify()` returns `verify_stockflow` objects,
  `summary()` returns `summary_stockflow` objects, and `compare_models()`
  returns `compare_stockflow` objects.

* `sim_settings()` now replaces `sim_specs()`, and `meta()` now replaces
  `header()`.

* `summary()` now runs model diagnostics. Code that used `debugger()` should
  call `summary()` instead.

* `dependencies()` now replaces `find_dependencies()`.

* `export_model(format = "sdbuildR")` now replaces `get_build_code()`.

* `sim_methods()` now replaces `solvers()`.

* `custom_func()` now replaces `macro()` for user-defined model functions.

* `import_insightmaker()` now replaces `insightmaker_to_sfm()`, and
  `url_to_insightmaker()` now replaces `url_to_IM()`.

* `ensemble()` now uses `conditions` instead of `range`. To retain individual
  simulations, use `save_sims = TRUE` instead of `return_sims = TRUE`.

* `plot()` methods now use `show_constants` instead of `add_constants`. For
  ensemble plots, use `which`, `sim`, `condition`, and `label_subplots` instead
  of `type`, `i`, `j`, and `j_labels`.

* `use_julia(nthreads = )` now controls Julia threading. Code that used
  `use_threads()` should set the thread count with `use_julia()` instead.

* Units are no longer supported. This means that unit-specific helpers from 1.x, 
  including `u()`, `convert_u()`, `drop_u()`,
  `model_units()`, `unit_prefixes()`, `get_units()`, `get_regex_units()`, and
  `get_regex_time_units()`, are no longer available.

## New features

* `stockflow()` creates an empty model or loads a built-in template using a
  case-insensitive `template` name.

* `stock()`, `flow()`, `constant()`, `aux()`/`auxiliary()`, `lookup()`, and
  `custom_func()` provide typed model-building helpers around `update()`.

* `update()` now supports bare variable names and R expressions in `name`,
  `type`, `eqn`, `to`, `from`, and `source`. Strings and programmatic injection
  with `!!` remain supported.

* `change_name()`, `change_type()`, and `discard()` provide focused helpers for
  renaming, changing, and removing model variables.

* `sim_settings()` gains flexible output controls with `save_at`, `save_n`,
  `vars`, and `save_sims`.

* `simulate()` accepts temporary simulation-setting overrides through `...`,
  using the same arguments as `sim_settings()`.

* `ensemble()` can run ensembles in R and Julia, vary stocks and constants with
  `conditions`, and retain individual simulations with `save_sims = TRUE`.

* `unit_test()`, `unit_tests()`, and `verify()` add model-level unit tests for
  expected simulation behavior, including tests under alternative `conditions`.

* `compare_models()` compares model structure, equations, and simulation
  settings across two `stockflow` models.

* `import_desolve()` converts deSolve-style ODE models into `stockflow` models.

* `import_insightmaker()` imports Insight Maker models from public URLs,
  `.InsightMaker` files, and ModelJSON `.json` files.

* `export_model()` exports models as sdbuildR reconstruction code, standalone
  deSolve scripts, or Psychomodels JSON records.

## Improvements and fixes

* `as.data.frame()` methods now support the `stockflow`, `simulate_stockflow`,
  `ensemble_stockflow`, and `verify_stockflow` classes.

* `dependencies()` can now filter dependencies by variable name and type.

* `export_plot()` now supports the current plot classes and additional graph
  export options.

* `simulate()` and Julia code generation now use a faster AST-based R-to-Julia
  equation translator. Namespaced calls such as `base::sum()` translate
  correctly, and unsupported constructs fall back to the previous translator.

* `simulate()`, compilation, and `summary()` now use a content-hashed assembly
  cache. Repeated calls on unchanged models can skip reassembly, and editing one
  equation only retranslates that equation.

* `simulate()` now keeps Julia stock derivative positions aligned with the state
  vector when stocks are added, removed, renamed, or created by changing a
  variable's type.

* `summary()` and code generation now use an internal structural validator to
  catch inconsistent model layouts before simulation.

* `simulate()` now removes temporary CSV files created by single Julia
  simulations.

* `textutils` is now a required dependency.

# sdbuildR 1.0.8

## Minor improvements and bug fixes

* Fixed bug in replacing scientifically formatted numbers
* Fixed bug in comparing Julia versions
* Added alias "sigmoid" for logistic function
* Created constructor and validator for class sdbuildR_sim to improve consistency in output

# sdbuildR 1.0.7

# sdbuildR 1.0.6

* Fixed error in finding Julia installation 

* Simulations in Julia are now ensured to stop at exact simulation times, which removes unexpected results created by numerical errors in the solver (using tstops argument in solve()) 

# sdbuildR 1.0.5

# sdbuildR 1.0.4

# sdbuildR 1.0.3

* Removed automatic installation of Julia packages and instead wrote a separate function for this: install_julia_env(). install_julia_env() is called in .onLoad() ONLY if the custom environmental variable AUTO_INSTALL_JULIA_ENV is "true" and NOT_CRAN is "true". This is to ensure GitHub workflows have the Julia environment instantiated, but this will not affect users, as they do not have AUTO_INSTALL_JULIA_ENV.

* Added vignette for formalizing Job Demands-Resources (JDR) Theory 

* Improved documentation

# sdbuildR 1.0.2

# sdbuildR 1.0.1

# sdbuildR 1.0.0

* Added extensive solver options
* Created Julia package (SystemDynamicsBuildR.jl) to contain sdbuildR Julia code
* Added vignette for support in installing and setting up Julia
* Added obligatory argument `times` to step, pulse, ramp, and seasonal
