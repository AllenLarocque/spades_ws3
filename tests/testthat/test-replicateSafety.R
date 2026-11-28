## Replicates sharing an input folder used to overwrite each other's working rasters
## (inventory_<year>.tif, projected_harvest_<year>.tif, applied_harvest_<year>.tif under
## inputPath(sim)/<tif.path>/<basename>/), and simInit() stored a live Python ForestModel in
## sim$fm. The 'workingPath' and 'buildModelAt' parameters address both; their defaults keep
## today's paths and event order.
##
## These tests run the module through simInit()/spades() with the Python side replaced by an R
## mock (no ws3 environment or data needed). The mock mimics what spadesws3_params.py and ws3
## do with files: it reads inventory_init.tif and writes inventory_<year>.tif and
## projected_harvest_<year>.tif in the directory spadesws3_params.py would compute from the
## variables R passes. A separate test runs that block of spadesws3_params.py in python3.

moduleDir <- normalizePath(test_path("..", ".."))
paramsFile <- file.path(moduleDir, "python", "spadesws3_params.py")
bn <- "tsa99"
baseYear <- 2015L

inventoryRaster <- function() {
  r <- terra::rast(nrows = 2, ncols = 2, nlyrs = 3, xmin = 0, xmax = 500, ymin = 0, ymax = 500,
                   crs = "EPSG:3005")
  terra::values(r) <- cbind(c(11, 11, 12, 12), c(80, 90, 100, 110), c(1, 1, 2, 2))
  r
}

## An R stand-in for reticulate's `py` and `py_run_file`, attached ahead of reticulate.
mockPython <- function(env = parent.frame()) {
  py <- new.env()
  py$nBuilt <- 0L
  py_run_file <- function(file, ...) {
    py$paramsRun <- TRUE
    py$period_length <- 10
    # as spadesws3_params.py: a session-wide tif_dir, read when a function runs
    py$tif_dir <- if (is.null(py$ws3_working_dir)) file.path(py$dat_path, "tif") else py$ws3_working_dir
    py$bootstrap_forestmodel_kwargs <- function() {
      tifDir <- py$tif_dir
      for (b in py$basenames)   # ws3 bootstrap_areas(): inventory_init.tif -> inventory_<base_year>.tif
        file.copy(file.path(tifDir, b, "inventory_init.tif"),
                  file.path(tifDir, b, paste0("inventory_", py$base_year, ".tif")), overwrite = TRUE)
      py$nBuilt <- py$nBuilt + 1L
      fm <- new.env(); fm$isForestModel <- TRUE
      fm
    }
    py$simulate_harvest <- function(fm, basenames, year, planning_period_freq, ..., tif_dir = NULL) {
      stopifnot(isTRUE(fm$isForestModel))
      tifDir <- if (is.null(tif_dir)) py$tif_dir else tif_dir
      if ((year - py$base_year) %% planning_period_freq != 0) return(invisible(NULL))
      for (b in basenames) {   # SDA: rewrites this year's inventory, one harvest raster per year
        inv <- file.path(tifDir, b, paste0("inventory_", year, ".tif"))
        r <- terra::toMemory(terra::rast(inv))
        terra::writeRaster(r, inv, overwrite = TRUE, datatype = "INT4S")
        for (y in year + seq_len(planning_period_freq) - 1) {
          h <- terra::rast(r, nlyrs = 1); terra::values(h) <- NA
          terra::writeRaster(h, file.path(tifDir, b, paste0("projected_harvest_", y, ".tif")),
                             overwrite = TRUE, datatype = "INT1U")
        }
      }
      invisible(NULL)
    }
    invisible(NULL)
  }
  mock <- list2env(list(py = py, py_run_file = py_run_file))
  attach(mock, name = "spades_ws3_mockPython", warn.conflicts = FALSE)
  withr::defer(detach("spades_ws3_mockPython", character.only = TRUE), envir = env)
  py
}

## A project folder with one management unit: inputs/tif/<bn>/inventory_init.tif
setupProjectDirs <- function(env = parent.frame()) {
  d <- normalizePath(withr::local_tempdir(.local_envir = env))
  paths <- list(modulePath = file.path(d, "modules"), inputPath = file.path(d, "inputs"),
                outputPath = file.path(d, "outputs"), cachePath = file.path(d, "cache"))
  lapply(paths, dir.create, recursive = TRUE, showWarnings = FALSE)
  file.symlink(moduleDir, file.path(paths$modulePath, "spades_ws3"))
  dir.create(file.path(paths$inputPath, "tif", bn), recursive = TRUE)
  terra::writeRaster(inventoryRaster(), file.path(paths$inputPath, "tif", bn, "inventory_init.tif"),
                     datatype = "INT4S")
  paths
}

ws3Sim <- function(paths, ..., end = baseYear + 1) {
  landscape <- inventoryRaster()[[2]]
  names(landscape) <- "age"
  SpaDES.core::simInit(
    times = list(start = baseYear, end = end),
    params = list(spades_ws3 = utils::modifyList(
      list(basenames = bn, base.year = baseYear, horizon = 1L, planning_period_freq = 1L), list(...))),
    modules = "spades_ws3", paths = paths, objects = list(landscape = landscape))
}

## Run only the init events (SpaDES.core runs them at the start of spades(), not in simInit())
initEvents <- function(sim) SpaDES.core::spades(sim, events = "init", debug = FALSE)

skip_if_no_sim <- function() {
  skip_if_not(requireNamespace("SpaDES.core", quietly = TRUE), "SpaDES.core not available")
  skip_if_not(requireNamespace("reticulate", quietly = TRUE), "reticulate not available")
  # the module's metadata uses dplyr::bind_rows() and Init() uses %>%; projects attach these
  skip_if_not(requireNamespace("dplyr", quietly = TRUE), "dplyr not available")
  suppressPackageStartupMessages({ library(reticulate); library(terra); library(dplyr) })
}

## The validated working directory the module keeps in `mod` (readable outside events this way)
resolvedWorkingDir <- function(sim) sim@.xData$.modObjs$spades_ws3$workingDirResolved

filesUnder <- function(path) {
  f <- list.files(path, recursive = TRUE, full.names = TRUE)
  stats::setNames(tools::md5sum(f), f)
}

test_that("by default the working rasters stay in inputPath(sim)/tif and the init event builds the model", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  sim <- initEvents(ws3Sim(paths))
  wd <- file.path(SpaDES.core::inputPath(sim), "tif")
  expect_identical(sim$.mods$spades_ws3$ws3WorkingDir(sim), wd)
  expect_null(py$ws3_working_dir)                   # spadesws3_params.py keeps '<dat_path>/tif'
  expect_identical(py$dat_path, SpaDES.core::inputPath(sim))
  expect_identical(py$nBuilt, 1L)                   # built in the init event, as before
  expect_true(isTRUE(sim$fm$isForestModel))
  ev <- SpaDES.core::events(sim)
  expect_identical(ev$eventType[ev$moduleName == "spades_ws3"], c("harvest", "grow"))
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  done <- SpaDES.core::completed(sim)
  expect_identical(done$eventType[done$moduleName == "spades_ws3" & done$eventType != ".inputObjects"],
                   c("init", "harvest", "grow", "harvest", "grow"))
  expect_true(all(file.exists(file.path(wd, bn, c("inventory_2015.tif", "inventory_2016.tif",
                                                  "inventory_2017.tif", "projected_harvest_2016.tif")))))
})

test_that("with workingPath, every working raster is written there and inputPath(sim) is untouched", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  before <- filesUnder(paths$inputPath)
  work <- file.path(paths$outputPath, "ws3work")
  sim <- initEvents(ws3Sim(paths, workingPath = work))
  expect_identical(resolvedWorkingDir(sim), work)
  expect_identical(py$ws3_working_dir, work)
  expect_identical(py$dat_path, SpaDES.core::inputPath(sim))   # original inputs still read from inputPath
  expect_true(file.exists(file.path(work, bn, "inventory_init.tif")))
  # py$period_length is 10 in the mock; 'annual' needs planning_period_freq to match
  sim <- ws3Sim(paths, workingPath = work, harvestTiming = "annual", planning_period_freq = 10L)
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  expect_identical(filesUnder(paths$inputPath), before)
  expect_true(all(file.exists(file.path(work, bn, c(
    "inventory_2015.tif", "inventory_2016.tif", "inventory_2017.tif",
    "projected_harvest_2015.tif", "projected_harvest_2016.tif",
    "applied_harvest_2015.tif", "applied_harvest_2016.tif")))))
  expect_equal(nrow(sim$harvestTimingStats), 2)
})

test_that("a read-only inventory_init.tif (hard-linked input) can be staged repeatedly", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  mockPython()
  paths <- setupProjectDirs()
  init <- file.path(paths$inputPath, "tif", bn, "inventory_init.tif")
  Sys.chmod(init, "0444")
  work <- file.path(paths$outputPath, "ws3work")
  initEvents(ws3Sim(paths, workingPath = work))
  expect_no_error(initEvents(ws3Sim(paths, workingPath = work)))
  expect_identical(unname(file.access(init, 2)), -1L)   # the input itself stays read-only
})

test_that("with buildModelAt = 'firstEvent', simInit() and the init event leave no ForestModel; the first event builds it", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  work <- file.path(paths$outputPath, "ws3work")
  sim <- initEvents(ws3Sim(paths, workingPath = work, buildModelAt = "firstEvent"))
  expect_null(sim$fm)
  expect_identical(py$nBuilt, 0L)
  expect_null(py$paramsRun)                          # no Python touched before the first event
  expect_false(dir.exists(work))                     # nor any working raster
  ev <- SpaDES.core::events(sim)
  ev <- ev[ev$moduleName == "spades_ws3", ]
  expect_identical(ev$eventType[1], "buildModel")
  expect_identical(ev$eventTime[1], ev$eventTime[ev$eventType == "harvest"])
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  expect_identical(py$nBuilt, 1L)
  expect_true(isTRUE(sim$fm$isForestModel))
  done <- SpaDES.core::completed(sim)
  done <- done$eventType[done$moduleName == "spades_ws3" & done$eventType != ".inputObjects"]
  expect_identical(done[1:3], c("init", "buildModel", "harvest"))
  expect_true(file.exists(file.path(work, bn, "inventory_2017.tif")))
})

test_that("an unknown buildModelAt is refused", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  mockPython()
  paths <- setupProjectDirs()
  expect_error(initEvents(ws3Sim(paths, buildModelAt = "later")), "buildModelAt")
})

test_that("spadesws3_params.py puts tif_path under ws3_working_dir when R sets it, else <dat_path>/tif", {
  py <- Sys.which("python3")
  skip_if(!nzchar(py), "python3 not available")
  src <- readLines(paramsFile)
  i <- grep("^if 'ws3_working_dir' not in globals", src)
  j <- grep("^tif_path = lambda", src)
  expect_length(i, 1); expect_length(j, 1)
  run <- function(pre) {
    f <- withr::local_tempfile(fileext = ".py")
    writeLines(c("dat_path = '/in'", pre, src[i:j], "print(tif_path('tsa1'))"), f)
    system2(py, c("-I", f), stdout = TRUE)
  }
  expect_identical(run(character(0)), "/in/tif/tsa1")
  expect_identical(run("ws3_working_dir = None"), "/in/tif/tsa1")
  expect_identical(run("ws3_working_dir = '/out/ws3work'"), "/out/ws3work/tsa1")
})

## Fix round 1 regressions

test_that("two simulations in one session keep their own raster directories (interleaved inits)", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  work <- file.path(paths$outputPath, "ws3work")
  simA <- initEvents(ws3Sim(paths, workingPath = work))
  simB <- initEvents(ws3Sim(paths))                    # resets the session-wide Python state
  expect_null(py$ws3_working_dir)
  before <- filesUnder(paths$inputPath)
  simA <- SpaDES.core::spades(simA, debug = FALSE)
  expect_identical(filesUnder(paths$inputPath), before)   # A never touched B's (input) folder
  expect_true(all(file.exists(file.path(work, bn, c("projected_harvest_2015.tif",
                                                    "projected_harvest_2016.tif")))))
  expect_false(file.exists(file.path(paths$inputPath, "tif", bn, "projected_harvest_2015.tif")))
  simB <- SpaDES.core::spades(simB, debug = FALSE)        # and B still uses the input folder
  expect_true(file.exists(file.path(paths$inputPath, "tif", bn, "projected_harvest_2016.tif")))
})

test_that("simulate_harvest() in spadesws3_params.py uses the tif_dir it is given", {
  py <- Sys.which("python3")
  skip_if(!nzchar(py), "python3 not available")
  f <- withr::local_tempfile(fileext = ".py")
  writeLines(c(
    "import sys, types",
    "class _Any:",
    "    def __getattr__(self, k): return _Any()",
    "    def __call__(self, *a, **k): return _Any()",
    "def _stub(name):",
    "    m = types.ModuleType(name); m.__getattr__ = lambda k: _Any(); sys.modules[name] = m",
    "for n in ['ws3', 'ws3.forest', 'ws3.spatial', 'ws3.common', 'numpy', 'pandas', 'geopandas',",
    "          'matplotlib', 'matplotlib.pyplot', 'rasterio', 'rasterio.plot', 'seaborn', 'fiona',",
    "          'folium', 'spadesws3']: _stub(n)",
    "g = {'enable_debugpy': False, 'dat_path': '/in', 'basenames': [], 'ws3_working_dir': '/B'}",
    sprintf("exec(open(%s).read(), g)", deparse(paramsFile)),
    "seen = []",
    "g['bootstrap_areas'] = lambda fm, bns, tp, *a, **k: seen.append(tp('tsa1'))",
    "g['sda'] = lambda fm, bns, ts, tp, *a, **k: seen.append(tp('tsa1'))",
    "g['schedule_harvest_optimize'] = lambda *a, **k: None",
    "g['simulate_harvest'](_Any(), ['tsa1'], 2015, 1, tif_dir='/A')",
    "g['simulate_harvest'](_Any(), ['tsa1'], 2015, 1)",
    "print(' '.join(seen))"), f)
  out <- system2(py, c("-I", f), stdout = TRUE)
  expect_identical(out[length(out)], "/A/tsa1 /A/tsa1 /B/tsa1 /B/tsa1")
})

test_that("applied_harvest is named inside the basename directory, whatever the working path is called", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  mockPython()
  paths <- setupProjectDirs()
  work <- file.path(paths$outputPath, "projected_harvest_runs")
  sim <- ws3Sim(paths, workingPath = work, harvestTiming = "annual", planning_period_freq = 10L)
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  expect_true(all(file.exists(file.path(work, bn, c("applied_harvest_2015.tif", "applied_harvest_2016.tif")))))
  expect_false(dir.exists(file.path(paths$outputPath, "applied_harvest_runs")))
})

test_that("a workingPath inside inputPath(sim) is refused before anything is deleted", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  gen <- file.path(paths$inputPath, "tif", bn, c("inventory_2015.tif", "projected_harvest_2015.tif"))
  file.copy(file.path(paths$inputPath, "tif", bn, "inventory_init.tif"), gen)
  before <- filesUnder(paths$inputPath)
  expect_error(initEvents(ws3Sim(paths, workingPath = file.path(paths$inputPath, "tif"))),
               "inside inputPath")
  expect_error(initEvents(ws3Sim(paths, workingPath = paths$inputPath)), "inside inputPath")
  link <- file.path(paths$outputPath, "linkToInputs")       # a symlink into the inputs
  file.symlink(file.path(paths$inputPath, "tif"), link)
  expect_error(initEvents(ws3Sim(paths, workingPath = link)), "inside inputPath")
  work <- file.path(paths$outputPath, "w2")                  # a basename directory linking into inputs
  dir.create(work)
  file.symlink(file.path(paths$inputPath, "tif", bn), file.path(work, bn))
  expect_error(initEvents(ws3Sim(paths, workingPath = work)), "inside inputPath")
  expect_identical(filesUnder(paths$inputPath), before)
  expect_identical(py$nBuilt, 0L)
})

test_that("a workingPath with '~' is expanded once and R and Python get the same absolute path", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  home <- normalizePath(withr::local_tempdir())
  withr::local_envvar(HOME = home)
  sim <- initEvents(ws3Sim(paths, workingPath = "~/ws3work"))
  expected <- file.path(home, "ws3work")
  expect_identical(resolvedWorkingDir(sim), expected)
  expect_identical(py$ws3_working_dir, expected)
  expect_true(file.exists(file.path(expected, bn, "inventory_2015.tif")))
})

test_that("clean-up does not treat characters in the working path as wildcards", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  mockPython()
  paths <- setupProjectDirs()
  other <- file.path(paths$outputPath, "run1", bn)          # matched by the glob 'run[1]'
  dir.create(other, recursive = TRUE)
  otherFiles <- file.path(other, c("inventory_2015.tif", "projected_harvest_2015.tif"))
  file.copy(file.path(paths$inputPath, "tif", bn, "inventory_init.tif"), otherFiles)
  work <- file.path(paths$outputPath, "run[1]")
  dir.create(file.path(work, bn), recursive = TRUE)
  stale <- file.path(work, bn, "projected_harvest_2030.tif")
  file.copy(otherFiles[1], stale)
  initEvents(ws3Sim(paths, workingPath = work))
  expect_true(all(file.exists(otherFiles)))
  expect_false(file.exists(stale))                           # its own stale files are still cleaned
})

## Fix round 2 regressions

test_that("a workingPath with '..' after a missing directory cannot reach the inputs (reviewer's probe)", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  before <- filesUnder(paths$inputPath)
  probe <- file.path(dirname(paths$inputPath), "missing", "..", basename(paths$inputPath))
  expect_error(initEvents(ws3Sim(paths, workingPath = probe)), "'\\.\\.'")
  expect_false(dir.exists(file.path(dirname(paths$inputPath), "missing")))  # nothing created
  expect_identical(filesUnder(paths$inputPath), before)
  expect_false(file.exists(file.path(paths$inputPath, bn, "inventory_2015.tif")))
  expect_identical(py$nBuilt, 0L)
  # once 'missing' exists, the OS resolves the '..' and the containment check refuses it
  dir.create(file.path(dirname(paths$inputPath), "missing"))
  expect_error(initEvents(ws3Sim(paths, workingPath = probe)), "inside inputPath")
  expect_identical(filesUnder(paths$inputPath), before)
  expect_identical(py$nBuilt, 0L)
})

test_that("'..' through existing directories is resolved, and R and Python share one validated path", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  sim <- initEvents(ws3Sim(paths, workingPath = file.path(paths$outputPath, "..", "outputs", "ws3work")))
  expected <- file.path(paths$outputPath, "ws3work")
  expect_identical(resolvedWorkingDir(sim), expected)
  expect_identical(py$ws3_working_dir, expected)
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  expect_true(file.exists(file.path(expected, bn, "projected_harvest_2016.tif")))
})

## Fix round 3 regressions

test_that("repeated names in a new working path are kept (outputs/run/run is not outputs/run)", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  work <- file.path(paths$outputPath, "run", "run")
  sim <- initEvents(ws3Sim(paths, workingPath = work))
  expect_identical(resolvedWorkingDir(sim), work)
  expect_identical(py$ws3_working_dir, work)
  expect_true(file.exists(file.path(work, bn, "inventory_2015.tif")))
  expect_false(file.exists(file.path(paths$outputPath, "run", bn)))
  # and '.' components are dropped without losing the repetition
  expect_identical(sim$.mods$spades_ws3$resolvePath(file.path(paths$outputPath, "a", ".", "a", "a")),
                   file.path(paths$outputPath, "a", "a", "a"))
})

test_that("a missing nested basename below a symlink into the inputs is refused before staging", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  nested <- file.path(paths$inputPath, "tif", "link", "unit")  # where staging copies from
  dir.create(nested, recursive = TRUE)
  file.copy(file.path(paths$inputPath, "tif", bn, "inventory_init.tif"), nested)
  work <- file.path(paths$outputPath, "work")
  dir.create(work)
  file.symlink(paths$inputPath, file.path(work, "link"))
  before <- filesUnder(paths$inputPath)
  expect_error(initEvents(ws3Sim(paths, workingPath = work, basenames = "link/unit")), "inside inputPath")
  expect_false(dir.exists(file.path(paths$inputPath, "unit")))
  expect_identical(filesUnder(paths$inputPath), before)
  expect_identical(py$nBuilt, 0L)
})

test_that("basenames containing '..' are refused when workingPath is set", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPython()
  paths <- setupProjectDirs()
  before <- filesUnder(paths$inputPath)
  expect_error(initEvents(ws3Sim(paths, workingPath = file.path(paths$outputPath, "w"),
                                 basenames = "../../inputs/tif/tsa99")), "basenames may not contain")
  expect_identical(filesUnder(paths$inputPath), before)
  expect_identical(py$nBuilt, 0L)
})
