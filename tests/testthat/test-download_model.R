# No connection: the "published" model is a local file, read through a file:// address.
local_published_model <- function(content = "model", env = parent.frame()) {
  source <- withr::local_tempfile(fileext = ".mod", .local_envir = env)
  writeBin(charToRaw(content), source)
  path <- normalizePath(source, winslash = "/")
  model <- list(
    url = paste0("file://", if (!startsWith(path, "/")) "/", path), doi = "10.0000/none", size = "5 B",
    sha256 = "9372c470eeadd5ecd9c3c74c2b3cb633f8e2f2fad799250a0f70d652b6b825e4",
    md5 = "20f35e630daf44dbfa4c3f68f5399d8c"
  )
  local_mocked_bindings(published_models = function() list(test_v1 = model), .env = env)
  source
}

test_that("download_model() saves the model once, then checks the file", {
  source <- local_published_model()
  dir <- file.path(withr::local_tempdir(), "new", "folder")
  path <- suppressMessages(download_model("test_v1", dir = dir))
  expect_equal(path, file.path(dir, "test_v1.mod"))
  expect_equal(readLines(path, warn = FALSE), "model")
  # Nothing is downloaded the second time
  unlink(source)
  expect_silent(again <- download_model("test_v1", dir = dir))
  expect_equal(again, path)
})

test_that("download_model() refuses a file with another checksum", {
  local_published_model("not the model")
  dir <- withr::local_tempdir()
  expect_error(suppressMessages(download_model("test_v1", dir = dir)), class = "anystyleR_checksum_error")
  expect_length(list.files(dir), 0)
})

test_that("download_model() replaces a damaged file only when asked", {
  local_published_model()
  dir <- withr::local_tempdir()
  path <- file.path(dir, "test_v1.mod")
  writeLines("damaged", path)
  expect_error(download_model("test_v1", dir = dir), class = "anystyleR_checksum_error")
  expect_equal(readLines(path), "damaged")
  suppressMessages(download_model("test_v1", dir = dir, overwrite = TRUE))
  expect_equal(readLines(path, warn = FALSE), "model")
})

test_that("a failed download leaves the file already there", {
  source <- local_published_model()
  dir <- withr::local_tempdir()
  path <- suppressMessages(download_model("test_v1", dir = dir))
  unlink(source)
  expect_error(
    suppressMessages(download_model("test_v1", dir = dir, overwrite = TRUE)),
    class = "anystyleR_download_error"
  )
  expect_equal(list.files(dir), "test_v1.mod")
  expect_equal(readLines(path, warn = FALSE), "model")
})

test_that("the MD5 checksum is used when R has no sha256sum()", {
  source <- local_published_model()
  published <- published_models()$test_v1
  local_mocked_bindings(sha256_function = function() NULL)
  expect_true(is_published_model(source, published))
  published$md5 <- "0"
  expect_false(is_published_model(source, published))
})

test_that("download_model() checks its arguments", {
  expect_error(download_model("no_such_model"), "anystyle_grey_v1")
  expect_error(download_model(dir = NA), "single string")
  expect_error(download_model(overwrite = "yes"), "TRUE")
})
