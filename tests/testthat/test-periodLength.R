## spadesws3_params.py used to set `period_length = 10` unconditionally, after R had passed
## the spades_ws3 'period_length' parameter as py$period_length, so ws3 always used 10-year
## periods. (yields_period_length is the step of the input yield tables' X0, X10, ... columns,
## a property of the data, and stays 10.)

moduleFile <- test_path("..", "..", "spades_ws3.R")
paramsFile <- test_path("..", "..", "python", "spadesws3_params.py")

periodBlock <- function() {
  src <- readLines(paramsFile)
  i <- grep("^if 'period_length' not in globals", src)
  j <- grep("^period_length = int\\(period_length\\)", src)
  expect_length(i, 1); expect_length(j, 1)
  src[i:j]
}

test_that("spadesws3_params.py has no unconditional period_length assignment", {
  src <- readLines(paramsFile)
  expect_length(grep("^period_length\\s*=\\s*[0-9]", src), 0)
  expect_length(grep("^yields_period_length\\s*=\\s*10", src), 1)
})

test_that("the module declares period_length (default 10) and sends it to Python", {
  src <- readLines(moduleFile)
  expect_length(grep('defineParameter\\("period_length", "numeric", 10L', src), 1)
  expect_length(grep("py\\$period_length <- P\\(sim\\)\\$period_length", src), 1)
})

test_that("the default reaches Python as 10 and period_length = 5 as 5", {
  py <- Sys.which("python3")
  skip_if(!nzchar(py), "python3 not available")
  block <- periodBlock()
  run <- function(pre) {
    f <- withr::local_tempfile(fileext = ".py")
    writeLines(c(pre, block, "print(period_length, type(period_length).__name__)"), f)
    system2(py, c("-I", f), stdout = TRUE)
  }
  expect_identical(run("period_length = 5.0"), "5 int")    # R numerics arrive as floats
  expect_identical(run("period_length = 10.0"), "10 int")
  expect_identical(run("period_length = None"), "10 int")
  expect_identical(run(character(0)), "10 int")
})

## ---- the Init path: what R assigns to py$period_length before py_run_file() -------------
## An R stand-in for reticulate's `py` / `py_run_file` (as in test-replicateSafety.R), except
## that it records what R had assigned to py$period_length when spadesws3_params.py would
## run, and does not set it itself.
mockPythonRecording <- function(env = parent.frame()) {
  py <- new.env()
  py$seenAtRun <- "not run"
  py_run_file <- function(file, ...) {
    py$seenAtRun <- if (exists("period_length", envir = py, inherits = FALSE)) py$period_length else NULL
    py$tif_dir <- file.path(py$dat_path, "tif")
    py$bootstrap_forestmodel_kwargs <- function() {
      fm <- new.env(); fm$isForestModel <- TRUE
      fm
    }
    invisible(NULL)
  }
  mock <- list2env(list(py = py, py_run_file = py_run_file))
  attach(mock, name = "spades_ws3_mockPython", warn.conflicts = FALSE)
  withr::defer(detach("spades_ws3_mockPython", character.only = TRUE), envir = env)
  py
}

initPeriodSim <- function(...) {
  d <- normalizePath(withr::local_tempdir(.local_envir = parent.frame()))
  paths <- list(modulePath = file.path(d, "modules"), inputPath = file.path(d, "inputs"),
                outputPath = file.path(d, "outputs"), cachePath = file.path(d, "cache"))
  lapply(paths, dir.create, recursive = TRUE, showWarnings = FALSE)
  file.symlink(normalizePath(test_path("..", "..")), file.path(paths$modulePath, "spades_ws3"))
  dir.create(file.path(paths$inputPath, "tif", "tsa99"), recursive = TRUE)
  r <- terra::rast(nrows = 2, ncols = 2, nlyrs = 3, xmin = 0, xmax = 500, ymin = 0, ymax = 500,
                   crs = "EPSG:3005")
  terra::values(r) <- cbind(c(11, 11, 12, 12), c(80, 90, 100, 110), c(1, 1, 2, 2))
  terra::writeRaster(r, file.path(paths$inputPath, "tif", "tsa99", "inventory_init.tif"),
                     datatype = "INT4S")
  landscape <- r[[2]]; names(landscape) <- "age"
  sim <- SpaDES.core::simInit(
    times = list(start = 2015L, end = 2016L),
    params = list(spades_ws3 = utils::modifyList(
      list(basenames = "tsa99", base.year = 2015L, horizon = 1L, planning_period_freq = 1L),
      list(...))),
    modules = "spades_ws3", paths = paths, objects = list(landscape = landscape))
  SpaDES.core::spades(sim, events = "init", debug = FALSE)
}

skip_if_no_sim <- function() {
  skip_if_not(requireNamespace("SpaDES.core", quietly = TRUE), "SpaDES.core not available")
  skip_if_not(requireNamespace("reticulate", quietly = TRUE), "reticulate not available")
  skip_if_not(requireNamespace("dplyr", quietly = TRUE), "dplyr not available")
  suppressPackageStartupMessages({ library(reticulate); library(terra); library(dplyr) })
}

test_that("Init assigns py$period_length = 10 by default, before spadesws3_params.py runs", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPythonRecording()
  sim <- initPeriodSim()
  expect_identical(SpaDES.core::params(sim)$spades_ws3$period_length, 10L)
  expect_identical(py$seenAtRun, 10L)
  expect_identical(py$period_length, 10L)
})

test_that("Init assigns py$period_length = 5 when the parameter is 5", {
  skip_if_no_sim()
  withr::local_options(spades.useRequire = FALSE)
  py <- mockPythonRecording()
  initPeriodSim(period_length = 5)
  expect_equal(py$seenAtRun, 5)
  expect_equal(py$period_length, 5)
})
