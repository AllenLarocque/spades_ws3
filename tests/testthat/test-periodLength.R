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
