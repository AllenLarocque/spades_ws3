## ws3's spatial allocation of planned harvest (ws3.spatial.ForestRaster, run by sda()) picks pixels
## and blocks with numpy's global RandomState, which the R seed does not reach, so two runs with the
## same R seed differed. The 'pythonSeed' parameter seeds it; its default (NA) seeds nothing.
##
## The R tests run the module with the Python side replaced by a recording mock. The Python tests
## run simulate_harvest() (spadesws3_params.py) with ws3 stubbed out, and seed_rngs() and
## _solve_stage() (spadesws3.py) in a Python that has the module's dependencies (skipped otherwise).

moduleDir <- normalizePath(test_path("..", ".."))
moduleFile <- file.path(moduleDir, "spades_ws3.R")
paramsFile <- file.path(moduleDir, "python", "spadesws3_params.py")
bn <- "tsa99"
baseYear <- 2015L

## ---- R side -------------------------------------------------------------------------------

skip_if_no_sim <- function() {
  skip_if_not(requireNamespace("SpaDES.core", quietly = TRUE), "SpaDES.core not available")
  skip_if_not(requireNamespace("reticulate", quietly = TRUE), "reticulate not available")
  skip_if_not(requireNamespace("dplyr", quietly = TRUE), "dplyr not available")
  suppressPackageStartupMessages({ library(reticulate); library(terra); library(dplyr) })
}

inventoryRaster <- function() {
  r <- terra::rast(nrows = 2, ncols = 2, nlyrs = 3, xmin = 0, xmax = 500, ymin = 0, ymax = 500,
                   crs = "EPSG:3005")
  terra::values(r) <- cbind(c(11, 11, 12, 12), c(80, 90, 100, 110), c(1, 1, 2, 2))
  r
}

## An R stand-in for reticulate's `py` and `py_run_file` that records every simulate_harvest() call
recordingPython <- function(env = parent.frame()) {
  py <- new.env()
  py$calls <- list()
  py_run_file <- function(file, ...) {
    py$period_length <- 10
    py$bootstrap_forestmodel_kwargs <- function() {
      tifDir <- file.path(py$dat_path, "tif")
      for (b in py$basenames)
        file.copy(file.path(tifDir, b, "inventory_init.tif"),
                  file.path(tifDir, b, paste0("inventory_", py$base_year, ".tif")), overwrite = TRUE)
      fm <- new.env(); fm$isForestModel <- TRUE
      fm
    }
    py$simulate_harvest <- function(...) {
      args <- list(...)
      py$calls[[length(py$calls) + 1]] <- list(year = args$year, hasSeed = "seed" %in% names(args),
                                               seed = args$seed)
      invisible(NULL)
    }
    invisible(NULL)
  }
  mock <- list2env(list(py = py, py_run_file = py_run_file))
  attach(mock, name = "spades_ws3_recordingPython", warn.conflicts = FALSE)
  withr::defer(detach("spades_ws3_recordingPython", character.only = TRUE), envir = env)
  py
}

runSim <- function(env = parent.frame(), ...) {
  d <- normalizePath(withr::local_tempdir(.local_envir = env))
  paths <- list(modulePath = file.path(d, "modules"), inputPath = file.path(d, "inputs"),
                outputPath = file.path(d, "outputs"), cachePath = file.path(d, "cache"))
  lapply(paths, dir.create, recursive = TRUE, showWarnings = FALSE)
  file.symlink(moduleDir, file.path(paths$modulePath, "spades_ws3"))
  dir.create(file.path(paths$inputPath, "tif", bn), recursive = TRUE)
  terra::writeRaster(inventoryRaster(), file.path(paths$inputPath, "tif", bn, "inventory_init.tif"),
                     datatype = "INT4S")
  landscape <- inventoryRaster()[[2]]
  names(landscape) <- "age"
  sim <- SpaDES.core::simInit(
    times = list(start = baseYear, end = baseYear + 2),
    params = list(spades_ws3 = utils::modifyList(
      list(basenames = bn, base.year = baseYear, horizon = 1L, planning_period_freq = 1L), list(...))),
    modules = "spades_ws3", paths = paths, objects = list(landscape = landscape))
  SpaDES.core::spades(sim, debug = FALSE)
}

test_that("the module declares pythonSeed with default NA", {
  src <- readLines(moduleFile)
  expect_length(grep('defineParameter\\("pythonSeed", "integer", NA_integer_', src), 1)
})

test_that("by default simulate_harvest() gets seed = None every year (nothing is seeded)", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- recordingPython()
  runSim()
  expect_identical(vapply(py$calls, `[[`, 0L, "year"), baseYear + 0:2)
  # reticulate passes an R NULL argument to Python as None
  expect_true(all(vapply(py$calls, `[[`, NA, "hasSeed")))
  expect_true(all(vapply(py$calls, function(x) is.null(x$seed), NA)))
})

test_that("with pythonSeed, simulate_harvest() gets it as an integer every year", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- recordingPython()
  runSim(pythonSeed = 42)
  expect_identical(lapply(py$calls, `[[`, "seed"), rep(list(42L), 3))
})

test_that("pythonSeedArg() maps NA to NULL and refuses bad values", {
  e <- new.env()
  src <- parse(moduleFile)
  for (x in src) if (is.call(x) && identical(x[[1]], as.name("<-")) &&
                     identical(x[[2]], as.name("pythonSeedArg"))) eval(x, e)
  expect_null(e$pythonSeedArg(NA_integer_))
  expect_null(e$pythonSeedArg(NA))
  expect_identical(e$pythonSeedArg(7), 7L)
  expect_identical(e$pythonSeedArg(0L), 0L)
  expect_error(e$pythonSeedArg(-1), "non-negative")
  expect_error(e$pythonSeedArg(1.5), "non-negative integer")
  expect_error(e$pythonSeedArg(c(1, 2)), "one non-negative")
})

## ---- Python side --------------------------------------------------------------------------

## simulate_harvest() from spadesws3_params.py, run with ws3 replaced by stubs that record calls.
## Needs only a plain python3.
test_that("simulate_harvest() seeds nothing with seed=None and seeds per year with a seed", {
  py <- Sys.which("python3")
  skip_if(!nzchar(py), "python3 not available")
  script <- withr::local_tempfile(fileext = ".py")
  writeLines(c(
    "import ast, json, sys",
    sprintf("src = open(%s).read()", deparse(paramsFile)),
    "fn = [n for n in ast.parse(src).body if isinstance(n, ast.FunctionDef) and n.name == 'simulate_harvest'][0]",
    "calls = []",
    "g = dict(base_year=2015, sda_mode='randblk', hdt={}, tif_path=lambda bn: bn,",
    "         bootstrap_areas=lambda *a, **k: None,",
    "         seed_rngs=lambda seed, year: calls.append(['seed_rngs', seed, year]),",
    "         schedule_harvest_optimize=lambda *a, **k: calls.append(['optimize', k.get('ordered_results', 'absent')]),",
    "         sda=lambda *a, **k: None)",
    "exec(compile(ast.Module(body=[fn], type_ignores=[]), 'simulate_harvest', 'exec'), g)",
    "class FM:",
    "    def reset(self): pass",
    "out = {}",
    "for label, kw in [('default', {}), ('none', {'seed': None}), ('seeded', {'seed': 7})]:",
    "    calls.clear()",
    "    for year in (2015, 2016):",
    "        g['simulate_harvest'](FM(), ['tsa99'], year, planning_period_freq=1, **kw)",
    "    out[label] = list(calls)",
    "print(json.dumps(out))"
  ), script)
  res <- system2(py, c("-I", script), stdout = TRUE, stderr = FALSE)
  out <- jsonlite::fromJSON(res[length(res)], simplifyVector = FALSE)
  noSeed <- list(list("optimize", FALSE), list("optimize", FALSE))
  expect_identical(out$default, noSeed)   # no seed_rngs() call; completion-order merging as before
  expect_identical(out$none, noSeed)
  expect_identical(out$seeded, list(list("seed_rngs", 7L, 2015L), list("optimize", TRUE),
                                    list("seed_rngs", 7L, 2016L), list("optimize", TRUE)))
})

## A Python that can import spadesws3.py (numpy, rasterio, pandas, ws3): SPADES_WS3_TEST_PYTHON,
## else python3 if it can.
modulePython <- function() {
  cands <- c(Sys.getenv("SPADES_WS3_TEST_PYTHON"), Sys.which("python3"))
  for (p in cands[nzchar(cands)]) {
    ok <- suppressWarnings(system2(p, c("-c", shQuote("import numpy, rasterio, pandas, ws3")),
                                   stdout = FALSE, stderr = FALSE))
    if (identical(ok, 0L)) return(p)
  }
  ""
}

runModulePython <- function(py, lines) {
  script <- withr::local_tempfile(fileext = ".py")
  writeLines(c("import sys", sprintf("sys.path.insert(0, %s)", deparse(file.path(moduleDir, "python"))),
               "import spadesws3", lines), script)
  res <- system2(py, script, stdout = TRUE, stderr = FALSE)
  jsonlite::fromJSON(res[length(res)], simplifyVector = FALSE)
}

test_that("seed_rngs() makes numpy's and Python's draws repeat per (seed, year) and differ by year", {
  py <- modulePython()
  skip_if(!nzchar(py), "no Python with spadesws3.py's dependencies (set SPADES_WS3_TEST_PYTHON)")
  out <- runModulePython(py, c(
    "import json, random, numpy as np",
    "def draws(seed, year):",
    "    spadesws3.seed_rngs(seed, year)",
    "    a = np.arange(50); np.random.shuffle(a)",   # the two numpy calls ws3.spatial makes
    "    return [np.random.choice(1000, 5, replace=False).tolist(), a.tolist(), random.random()]",
    "try:",
    "    spadesws3.seed_rngs(-1, 2020); neg = 'no error'",
    "except ValueError:",
    "    neg = 'ValueError'",
    "print(json.dumps({'a': draws(1, 2020), 'b': draws(1, 2020), 'c': draws(1, 2021),",
    "                  'd': draws(2, 2020), 'neg': neg}))"
  ))
  expect_identical(out$a, out$b)
  expect_false(identical(out$a, out$c))
  expect_false(identical(out$a, out$d))
  expect_identical(out$neg, "ValueError")
})

test_that("_solve_stage(ordered_results = TRUE) merges parallel unit schedules in unit order", {
  py <- modulePython()
  skip_if(!nzchar(py), "no Python with spadesws3.py's dependencies (set SPADES_WS3_TEST_PYTHON)")
  out <- runModulePython(py, c(
    "import json, time",
    "class Problem:",   # the first unit takes longest, so completion order is reversed
    "    def __init__(self, unit, delay): self.unit, self.delay = unit, delay",
    "    def solve(self, threads=0, warm_start=None): time.sleep(self.delay)",
    "class FM:",
    "    def compile_schedule(self, problem): return [(problem.unit, 0, 0, 0, 1)]",
    "units = ['u1', 'u2', 'u3']",
    "probs = {u: Problem(u, d) for u, d in zip(units, (1.5, 0.75, 0.0))}",
    "def run(**kw): return [s[0] for s in spadesws3._solve_stage(FM(), probs, 'test', 3, **kw)]",
    "print(json.dumps({'ordered': run(ordered_results=True), 'default': run()}))"
  ))
  expect_identical(unlist(out$ordered), c("u1", "u2", "u3"))
  expect_setequal(unlist(out$default), c("u1", "u2", "u3"))  # completion order, as before
})
