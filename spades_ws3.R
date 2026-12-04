defineModule(sim, list(
  name = "spades_ws3",
  description = paste("This is the core module for spades_WS3 module family. It is a wrapper for WS3"),
  keywords = c("harvesting","dataInit","WS3"),
  authors = c(person("Gregory","Paradis", email = "0@01101.io", role = c("aut", "cre"))),
  childModules = character(0),
  version = list(SpaDES.core = "0.2.5.9000", spades_ws3 = "0.0.1"),
  spatialExtent = raster::extent(rep(NA_real_, 4)),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list("citation.bib"),
  documentation = list("README.txt", "spades_ws3.Rmd"),
  reqdPkgs = list('R.utils', 'reticulate', 'terra', 'data.table'),
  parameters = rbind(
    defineParameter("mgmt.unit.theme", "numeric", NULL, NA, NA, "management unit theme index"),
    defineParameter("workers", "numeric", 1L, NA, NA, "number of worker threads to use for paralellized functions"),
    defineParameter("verbose", "numeric", 0, NA, NA, "console output verbosity level"),
    defineParameter("basenames", "character", NA, NA, NA, "MU baseneames to load"),
    defineParameter("enable.debugpy", "logical", FALSE, NA, NA, "enable debugpy"),
    defineParameter("horizon", "numeric", 10L, NA, NA, "ws3 simulation horizon (periods)"),
    defineParameter("period_length", "numeric", 10L, 1, NA,
                    paste("ws3 planning period length (years). Distinct from the step of the input yield",
                          "tables' columns (X0, X10, ...), which stays 10")),
    defineParameter("planning_period_freq", "numeric", 1L, NA, NA, "Gap between WS3 planning events"),
    defineParameter("base.year", "numeric", 2015L, NA, NA, "ws3 simulation base year"),
    defineParameter("scheduler.mode", "character", "optimize", NA, NA, "Switch between 'optimize' and 'areacontrol' harvest scheduler modes"),
    defineParameter("target.scalefactors", "numeric", NULL, NA, NA, "Target areas scale factors.  Only applicable if using 'areacontrol' scheduler mode."),
    defineParameter("mask.area.thresh", "numeric", 0., NA, NA, "Mask area threshold (for aggregation of bootstrapped masks).  Only applicable if using 'areacontrol' scheduler mode."),
    defineParameter("tif.path", 'character', 'tif', NA, NA, desc = 'name of directory with tifs in inputs'),
    defineParameter("workingPath", "character", NA_character_, NA, NA,
                    paste("Directory for the rasters the module and ws3 generate (inventory_<year>.tif,",
                          "projected_harvest_<year>.tif, applied_harvest_<year>.tif), one subdirectory per",
                          "basename. NA (default): file.path(inputPath(sim), tif.path), next to the inputs.",
                          "Set it (e.g. under outputPath(sim)) so replicates sharing an input folder do not",
                          "overwrite each other: inventory_init.tif is then copied there from the input folder,",
                          "and the input folder is not written to.")),
    defineParameter("buildModelAt", "character", "init", NA, NA,
                    paste("When the ws3 ForestModel (Python) is built and the working rasters are reset.",
                          "'init' (default): in the init event. 'firstEvent': in a 'buildModel' event at",
                          "start(sim), so a simList that has run only its init events (e.g. one copied for",
                          "replicates) holds no Python object and has touched no files.")),
    defineParameter("yearOfFirstHarvest", 'numeric', start(sim), NA, NA, "year to schedule first harvest"),
    defineParameter(".plotInitialTime", "numeric", NA, NA, NA, "This describes the simulation time at which the first plot event should occur"),
    defineParameter(".plotInterval", "numeric", NA, NA, NA, "This describes the simulation time interval between plot events"),
    defineParameter(".saveInitialTime", "numeric", NA, NA, NA, "This describes the simulation time at which the first save event should occur"),
    defineParameter(".saveInterval", "numeric", NA, NA, NA, "This describes the simulation time interval between save events"),
    defineParameter("saveFM", "logical", FALSE, NA, NA, "Save forest model (fm) object when optimizer runs"),
    defineParameter("harvestTiming", "character", "period", NA, NA,
                    paste("When a planned period's harvest reaches the inventory. 'period' (default): all of it in",
                          "the planning year, as ws3's spatial allocation writes it. 'annual': each year's slice",
                          "(projected_harvest_<year>.tif) in that year, skipping planned pixels whose age was",
                          "reset since the plan (e.g. burned); counts go to harvestTimingStats and the",
                          "harvested pixels to applied_harvest_<year>.tif. Needs planning_period_freq equal",
                          "to the ws3 period length.")),
    defineParameter("pythonSeed", "integer", NA_integer_, 0L, NA,
                    paste("Seed for the random number generators ws3 uses in Python, which the R seed does",
                          "not reach: ws3's spatial allocation of planned harvest picks pixels and blocks",
                          "with numpy's global RandomState. NA (default): nothing is seeded, as before.",
                          "Set (a non-negative integer): before each harvest event, numpy's global",
                          "RandomState and Python's 'random' are seeded from (pythonSeed, year), so each",
                          "year draws differently and a run with the same R seed and pythonSeed repeats",
                          "exactly; with mgmt.unit.theme and workers > 1, unit results are also merged in",
                          "unit order rather than the order worker processes finish.")),
    defineParameter(".useCache", "logical", FALSE, NA, NA, "Should this entire module be run with caching activated? This is generally intended for data-type modules, where stochasticity and time are not relevant")
  ),
  inputObjects = bind_rows(
    expectsInput(objectName = "landscape", objectClass = "SpatRaster", desc = "stand age", sourceURL = NA)
  ),
  outputObjects = bind_rows(
    createsOutput(objectName = 'landscape', objectClass = 'SpatRaster', desc = 'SpatRaster landscape attributes'),
    createsOutput(objectName = 'harvestTimingStats', objectClass = 'data.table',
                  desc = paste("harvestTiming = 'annual' only. One row per year and management unit: year, basename,",
                               "plannedPixels, appliedPixels, skippedResetPixels (planned but reset since the plan).",
                               "The applied pixels are also written as applied_harvest_<year>.tif next to",
                               "projected_harvest_<year>.tif (1 = harvested)."))
  )
))

## event types

doEvent.spades_ws3 = function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      sim <- Init(sim)
      if (identical(P(sim)$buildModelAt, "firstEvent"))
        sim <- scheduleEvent(sim, start(sim), "spades_ws3", "buildModel", eventPriority = .first())
      sim <- scheduleEvent(sim, start(sim), "spades_ws3", "harvest")
      sim <- scheduleEvent(sim, start(sim), "spades_ws3", "grow")
      sim <- scheduleEvent(sim, P(sim)$.plotInitialTime, "spades_ws3", "plot")
      sim <- scheduleEvent(sim, P(sim)$.saveInitialTime, "spades_ws3", "save")
    },
    buildModel = {
      sim <- buildForestModel(sim)
    },
    plot = {},
    save = {
      sim <- Save(sim)
      sim <- scheduleEvent(sim, time(sim) + P(sim)$.saveInterval, "spades_ws3", "save")
    },
    harvest = {
      sim <- applyHarvest(sim)
      sim <- scheduleEvent(sim, time(sim) + 1, "spades_ws3", "harvest")
    },
    grow = {
      sim <- applyGrow(sim)
      sim <- scheduleEvent(sim, time(sim) + 1, "spades_ws3", "grow")
    },
    warning(paste("Undefined event type: '", current(sim)[1, "eventType", with = FALSE],
                  "' in module '", current(sim)[1, "moduleName", with = FALSE], "'", sep = ""))
  )
  return(invisible(sim))
}

## event functions

Init <- function(sim) {
  if (!P(sim)$buildModelAt %in% c("init", "firstEvent"))
    stop("spades_ws3: buildModelAt must be 'init' or 'firstEvent'")
  if (identical(P(sim)$buildModelAt, "init")) sim <- buildForestModel(sim)
  return(invisible(sim))
}

## Directory holding the working rasters (inventory_<year>.tif, projected_harvest_<year>.tif,
## applied_harvest_<year>.tif), one subdirectory per basename. A workingPath is resolved and
## validated once, by prepareWorkingDir(); every later R and Python use takes that same string.
ws3WorkingDir <- function(sim) {
  if (is.na(P(sim)$workingPath)) return(file.path(inputPath(sim), P(sim)$tif.path))
  if (is.null(mod$workingDirResolved))
    stop("spades_ws3: the working directory has not been prepared (prepareWorkingDir())")
  mod$workingDirResolved
}

## The raster directory Python uses: by default '<dat_path>/tif', as spadesws3_params.py has it.
## Passed to every simulate_harvest() call, so simulations sharing one Python session keep their own.
ws3PythonTifDir <- function(sim) {
  if (is.na(P(sim)$workingPath)) paste0(inputPath(sim), "/tif") else ws3WorkingDir(sim)
}

## Absolute path with '~' expanded and symlinks resolved, also for a path not created yet: its
## deepest existing ancestor is resolved by the OS and the missing components are appended.
## A '..' among the missing components is refused (where it leads is only known once the
## directories exist); '.' components there are dropped.
resolvePath <- function(path) {
  orig <- path
  path <- path.expand(path)
  if (!grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", path)) path <- file.path(getwd(), path)
  rest <- character(0)
  while (!file.exists(path) && dirname(path) != path) {
    rest <- c(basename(path), rest)
    path <- dirname(path)
  }
  if (".." %in% rest)
    stop("spades_ws3: workingPath (", orig, ") has '..' after a directory that does not exist; ",
         "give a path without '..' or create its directories first")
  rest <- rest[!rest %in% c(".", "")]  # keeps order and repeated names
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (length(rest)) path <- do.call(file.path, as.list(c(path, rest)))
  path
}

## Stops if any of `dirs` is, or lies inside, `inp` (all resolved absolute paths).
stopIfInsideInputs <- function(sim, dirs, inp) {
  inside <- dirs == inp | startsWith(dirs, paste0(sub("/+$", "", inp), "/"))
  if (any(inside))
    stop("spades_ws3: workingPath (", P(sim)$workingPath, ") resolves to ", dirs[inside][1],
         ", which is inside inputPath(sim) (", inp, "). Use a directory outside the inputs, ",
         "e.g. file.path(outputPath(sim), 'ws3work'), or NA for the input folder itself.")
  invisible(NULL)
}

## With a workingPath: resolve it; refuse it if it is, or lies inside, inputPath(sim) (directly
## or via symlinks: clean-up deletes generated rasters there, and inputs may be shared with other
## projects or replicates); create it; keep the one validated absolute path in
## mod$workingDirResolved for every later R and Python use. Runs before any clean-up or copy.
## The working directory and every basename destination (which may be nested, e.g. "a/b", or
## pass through a symlink) are checked before anything is created, through their deepest existing
## ancestors, so nothing is created inside the inputs; then created, resolved by the OS and
## checked again. No file is written until all of them pass.
prepareWorkingDir <- function(sim) {
  mod$workingDirResolved <- NULL
  if (is.na(P(sim)$workingPath)) return(invisible(NULL))
  bad <- vapply(strsplit(P(sim)$basenames, "[/\\\\]"), function(x) ".." %in% x, logical(1))
  if (any(bad))
    stop("spades_ws3: basenames may not contain '..' when workingPath is set: ",
         paste(P(sim)$basenames[bad], collapse = ", "))
  inp <- normalizePath(inputPath(sim), winslash = "/", mustWork = TRUE)
  dir <- resolvePath(P(sim)$workingPath)
  bnDirs <- vapply(file.path(dir, P(sim)$basenames), resolvePath, "", USE.NAMES = FALSE)
  stopIfInsideInputs(sim, c(dir, bnDirs), inp)
  for (d in c(dir, bnDirs)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  dir <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  bnDirs <- normalizePath(file.path(dir, P(sim)$basenames), winslash = "/", mustWork = TRUE)
  stopIfInsideInputs(sim, c(dir, bnDirs), inp)
  mod$workingDirResolved <- dir
  invisible(NULL)
}

## With a workingPath, copy each basename's inventory_init.tif from the input folder, where ws3
## bootstraps the base-year inventory from it. Not a link: inputs may be read-only hard links.
stageInitialInventory <- function(sim) {
  if (is.na(P(sim)$workingPath)) return(invisible(NULL))
  for (bn in P(sim)$basenames) {
    dst <- file.path(ws3WorkingDir(sim), bn)
    dir.create(dst, recursive = TRUE, showWarnings = FALSE)
    src <- file.path(inputPath(sim), P(sim)$tif.path, bn, "inventory_init.tif")
    if (!file.copy(src, file.path(dst, "inventory_init.tif"), overwrite = TRUE, copy.mode = FALSE))
      stop("spades_ws3: could not copy ", src, " to ", dst)
  }
  invisible(NULL)
}

buildForestModel <- function(sim) {
  prepareWorkingDir(sim)  # before anything is deleted or copied
    # Clean up any generated tif files from previous runs. This ensures that you have a clean slate each run:
  cleanupGeneratedTifs(sim)
  stageInitialInventory(sim)

  # Prepare the python environment:
  if (is.null(P(sim)$basenames)) stop(paste("'basenames' parameter value not specified in", currentModule(sim)))
  cmp <- grep(pattern = paste0(currentModule(sim), "$"), x = list.files(modulePath(sim))) %>%
    list.files(path = modulePath(sim), full.names = TRUE)[.] # This outputs the current module path (spades_ws3)


  # Write variables defined in global.R:
  py$basenames <- P(sim)$basenames
  py$base_year <- P(sim)$base.year                       # This will override spadesws3_params.py defaults
  py$horizon <- P(sim)$horizon                           # This will override spadesws3_params.py defaults
  py$period_length <- P(sim)$period_length               # This will override spadesws3_params.py defaults
  py$planning_period_freq<-P(sim)$planning_period_freq   # This will override spadesws3_params.py defaults
  py$save_fm <- P(sim)$saveFM                            # This will override spadesws3_params.py defaults

  # Write other variables:
  py$dat_path<-inputPath(sim)   # data path for python code is the SpaDES /input directory
  # working rasters: NULL keeps spadesws3_params.py's '<dat_path>/tif'. Harvest calls pass
  # ws3PythonTifDir(sim) explicitly; this global only serves the bootstrap below.
  py$ws3_working_dir <- if (is.na(P(sim)$workingPath)) NULL else ws3WorkingDir(sim)
  py$output_path <- outputPath(sim)  # output path for saving fm checkpoints
  py$enable_debugpy <- P(sim)$enable.debugpy

  # Run the spadesws3_params.py script:
  py_run_file(file.path(cmp, "python", "spadesws3_params.py"))  # This loads the spadesws3_params.py script
  if (identical(P(sim)$harvestTiming, "annual") &&
      !isTRUE(all.equal(P(sim)$planning_period_freq, py$period_length)))
    stop("spades_ws3: harvestTiming = 'annual' needs planning_period_freq (", P(sim)$planning_period_freq,
         ") equal to the ws3 period length (", py$period_length, "): each plan's spatial allocation ",
         "covers one period, so other gaps would leave years without slices or drop slices")

  # Create the forestmodel and output to the simList
  sim$fm <- py$bootstrap_forestmodel_kwargs()   # THIS MAY BE PROBLEMATIC - ASSSIGNING RETICULATE PYTHON OBJECT TO SIMLIST MAY NEED TO BE DONE VIA SERIALIZING, SAVING, THEN REFERNCING

  py$fm <- sim$fm
  return(invisible(sim))
}


Save <- function(sim) {
  sim <- saveFiles(sim)
  return(invisible(sim))
}


plotFun <- function(sim) {
  return(invisible(sim))
}


updateAges <- function(sim, offset = 1) {
  year <- as.integer(time(sim) - start(sim) + P(sim)$base.year)
  files1 <- sapply(P(sim)$basenames,
                   function(bn) file.path(ws3WorkingDir(sim),
                                          bn,
                                          paste("inventory_", toString(year), ".tif", sep="")))
  files2 <- sapply(P(sim)$basenames,
                   function(bn) file.path(ws3WorkingDir(sim),
                                          bn,
                                          paste("inventory_", toString(year+offset), ".tif", sep="")))


  writeInventoryAges(sim$landscape$age, files1, files2)
  return(invisible(sim))
}


inventoryFiles <- function(sim, year) {
  stats::setNames(file.path(ws3WorkingDir(sim), P(sim)$basenames,
                            paste0("inventory_", year, ".tif")),
                  P(sim)$basenames)
}

## harvestTiming = "annual": replace the inventory ws3 just wrote (planning year: whole period
## harvested) or kept (other years) with the pre-harvest inventory plus this year's slice.
applyAnnualHarvestSlice <- function(sim, year, invFiles, planningYear) {
  if (is.null(mod$planYear))
    stop("spades_ws3: harvestTiming = 'annual' needs a planning year at or before ", year)
  if (planningYear) mod$postPlan <- lapply(invFiles, function(f) terra::toMemory(terra::rast(f)))
  for (bn in names(invFiles)) {
    current <- if (planningYear) mod$prePlan[[bn]] else terra::toMemory(terra::rast(invFiles[[bn]]))
    harvestFile <- file.path(ws3WorkingDir(sim), bn, paste0("projected_harvest_", year, ".tif"))
    # ws3 writes a raster for every year of the planned period, even with no harvest
    if (!file.exists(harvestFile))
      stop("spades_ws3: harvestTiming = 'annual': missing ", harvestFile)
    harvest <- terra::rast(harvestFile)
    res <- applyAnnualHarvest(current, mod$prePlan[[bn]], mod$postPlan[[bn]], harvest,
                              elapsed = year - mod$planYear)
    terra::writeRaster(res$inventory, invFiles[[bn]], filetype = "GTiff", overwrite = TRUE, datatype = "INT4S")
    # What was actually harvested (planned minus skipped), for modules that report realised harvest
    terra::writeRaster(res$applied_mask, file.path(ws3WorkingDir(sim), bn, paste0("applied_harvest_", year, ".tif")),
                       filetype = "GTiff", overwrite = TRUE, datatype = "INT1U")
    sim$harvestTimingStats <- rbind(sim$harvestTimingStats,
                                    data.table::data.table(year = year, basename = bn,
                                                           plannedPixels = res$planned,
                                                           appliedPixels = res$applied,
                                                           skippedResetPixels = res$skippedReset))
  }
  return(invisible(sim))
}

inventoryFilesForYear <- function(sim, year) {
  file.path(ws3WorkingDir(sim), P(sim)$basenames, paste0("inventory_", year, ".tif"))
}

loadAges <- function(sim) {

  year <- as.integer(time(sim) - start(sim) + P(sim)$base.year)
  files <- sapply(P(sim)$basenames,
                  function(bn) file.path(ws3WorkingDir(sim),
                                         bn,
                                         paste("inventory_", toString(year), ".tif", sep="")))

  mergeAgeRasters <- function(files) {
    # Read band 2 from each raster
    rasters <- lapply(files, function(f) terra::rast(f, lyrs = 2))  # Age is in the second band

    if (length(rasters) > 1) {
      #r <- do.call(terra::mosaic, c(rasters, fun = "mean"))  # Merge by using `mosaic`, which is slower but handles overlapping cells
      r <- do.call(terra::merge, rasters) # merge by using `merge`, which is faster but may break with overlapping cells
    } else {
      r <- rasters[[1]]
    }

    return(r)
  }

  r<-mergeAgeRasters(files)
  return(r)

}



## The 'pythonSeed' parameter as simulate_harvest()'s `seed`: NULL (None in Python, no seeding) when
## NA, otherwise a single non-negative integer.
pythonSeedArg <- function(pythonSeed) {
  if (length(pythonSeed) == 0 || is.na(pythonSeed[1])) return(NULL)
  if (length(pythonSeed) != 1 || pythonSeed < 0 || pythonSeed != round(pythonSeed))
    stop("spades_ws3: pythonSeed must be NA or one non-negative integer")
  as.integer(pythonSeed)
}

applyHarvest <- function(sim) {
  year <- as.integer(time(sim) - start(sim) + P(sim)$base.year)
  sim$fm$base_year <- year  # update the fm's base year to be the first year of its optimization
  # Copy age resets other modules made in sim$landscape$age since the last grow event (e.g.
  # burned pixels set to 0) into this year's inventory, which simulate_harvest() bootstraps
  # from; otherwise loadAges() below would copy the old ages back. No resets: no change.
  syncAgeResets(sim$landscape$age, inventoryFilesForYear(sim, year))
  annual <- identical(P(sim)$harvestTiming, "annual")
  if (!P(sim)$harvestTiming %in% c("period", "annual"))
    stop("spades_ws3: harvestTiming must be 'period' or 'annual'")
  # Same test as simulate_harvest() in spadesws3_params.py, which plans and runs the SDA then
  planningYear <- (year - P(sim)$base.year) %% P(sim)$planning_period_freq == 0
  invFiles <- inventoryFiles(sim, year)
  if (annual && planningYear) {
    mod$prePlan  <- lapply(invFiles, function(f) terra::toMemory(terra::rast(f)))  # the SDA rewrites these files
    mod$planYear <- year
  }
  py$simulate_harvest(fm = sim$fm,
                      basenames = P(sim)$basenames,
                      year = year,
                      planning_period_freq = P(sim)$planning_period_freq,
                      mode = P(sim)$scheduler.mode,
                      target_scalefactors = P(sim)$target.scalefactors,
                      mask_area_thresh = P(sim)$mask.area.thresh,
                      verbose = P(sim)$verbose,
                      mgmt_unit_theme = P(sim)$mgmt.unit.theme,
                      workers = P(sim)$workers,
                      save_fm = P(sim)$saveFM,
                      tif_dir = ws3PythonTifDir(sim),  # this simulation's rasters, not the session's last
                      seed = pythonSeedArg(P(sim)$pythonSeed))  # NULL (Python None) when NA: nothing seeded

  if (annual) sim <- applyAnnualHarvestSlice(sim, year, invFiles, planningYear)

  sim$landscape[["age"]] <- loadAges(sim)

  return(invisible(sim))

}


applyGrow <- function(sim) {
  sim$landscape$age <- sim$landscape$age + 1
  updateAges(sim, offset=1)
  return(invisible(sim))
}

## Cleanup function to remove generated tif files from previous runs
cleanupGeneratedTifs <- function(sim) {
  # Patterns for files that should be deleted (generated during runs, not in datalad)
  patterns <- c("projected_harvest_*.tif", "inventory_*.tif")

  # Loop through each basename
  for (bn in P(sim)$basenames) {
    tif_dir <- file.path(ws3WorkingDir(sim), bn)

    if (dir.exists(tif_dir)) {
      # Find all files matching the patterns: match file names only, so characters in the
      # directory path are never treated as wildcards
      entries <- list.files(tif_dir, all.files = FALSE)
      for (pattern in patterns) {
        matching_files <- file.path(tif_dir, entries[grepl(utils::glob2rx(pattern), entries)])

        # Filter out inventory_init.tif (should be in datalad repo)
        if (pattern == "inventory_*.tif") {
          init_file <- file.path(tif_dir, "inventory_init.tif")
          matching_files <- setdiff(matching_files, init_file)
        }

        # Delete matching files
        if (length(matching_files) > 0) {
          message("Cleaning up ", length(matching_files), " file(s) matching '", pattern,
                  "' in ", tif_dir)
          unlink(matching_files, expand = FALSE)
        }
      }
    } else {
      message("Tif directory does not exist: ", tif_dir)
    }
  }

  return(invisible(NULL))
}


.inputObjects <- function(sim) {

  return(invisible(sim))
}
