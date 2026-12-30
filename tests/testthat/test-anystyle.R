test_that("anystyle_path() honours the option", {
  withr::local_options(anystyleR.anystyle = "/no/such/anystyle", rlib_warning_verbosity = "verbose")
  withr::local_envvar(ANYSTYLE_PATH = "", PATH = "")
  expect_warning(path <- anystyle_path(), "is ignored")
  expect_true(is.na(path) || file.exists(path))
})

test_that("parse_ref_to_df() keeps references and documents aligned", {
  skip_if_no_anystyle()
  refs <- c(
    "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17.",
    "",
    "Barro, R. J., & Gordon, D. B. (1983). Rules, discretion and reputation\nin a model of monetary policy. Journal of Monetary Economics, 12(1), 101-121.",
    "Kydland, F. and E. Prescott (1977). Rules rather than discretion. Journal of Political Economy 85, 473-491."
  )
  out <- suppressMessages(parse_ref_to_df(refs, doc = c("a", "a", "b", "b")))
  expect_equal(nrow(out), 3)
  expect_equal(out$doc, c("a", "b", "b"))
  expect_equal(out$ref_order, c(1L, 1L, 2L))
  expect_equal(out$first_author, c("Friedman", "Barro", "Kydland"))
  expect_equal(out$year, c(1968L, 1983L, 1977L))
  expect_error(parse_ref_to_df(refs, doc = "a"), "same length")
})

test_that("parse_ref_to_df() reads text files", {
  skip_if_no_anystyle()
  txt <- system.file("extdata", "example_references.txt", package = "anystyleR")
  out <- suppressMessages(parse_ref_to_df(txt))
  lines <- readLines(txt, encoding = "UTF-8", warn = FALSE)
  expect_equal(nrow(out), sum(nzchar(trimws(lines))))
  expect_equal(unique(out$doc), "example_references.txt")
})

test_that("find_ref() writes files only where asked", {
  skip_if_no_anystyle()
  skip_if(!nzchar(Sys.which("pdftotext")), "pdftotext is not installed")
  pdf <- system.file("extdata", "example_doc_1.pdf", package = "anystyleR")
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  refs <- suppressMessages(find_ref(pdf, format = "ref"))
  expect_named(refs, "example_doc_1.pdf")
  expect_length(strsplit(refs, "\n")[[1]], 18)
  expect_length(list.files(dir), 0)

  out <- suppressMessages(find_ref(pdf, output_dir = "out", format = "bib"))
  expect_true(file.exists(out))
  expect_error(suppressMessages(find_ref(pdf, output_dir = "out", format = "bib")), "already exist")
})

test_that("find_ref_to_df() returns a tidy data frame", {
  skip_if_no_anystyle()
  skip_if(!nzchar(Sys.which("pdftotext")), "pdftotext is not installed")
  pdf <- system.file("extdata", "example_doc_1.pdf", package = "anystyleR")
  out <- suppressMessages(find_ref_to_df(pdf))
  expect_equal(nrow(out), 18)
  expect_equal(out$id_ref[1:2], c("1_1", "1_2"))
  expect_false(anyNA(out$full_ref))
})

test_that("the references of a document are parsed together, whatever their order", {
  skip_if_no_anystyle()
  out <- parse_ref_to_df(
    c(
      "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17.",
      "Barro, R. J. (1983). Rules, discretion and reputation. Journal of Monetary Economics, 12, 101-121.",
      "--- (1970). A theoretical framework for monetary analysis. Journal of Political Economy, 78, 193-238."
    ),
    doc = c("a", "b", "a")
  )
  expect_equal(out$first_author, c("Friedman", "Barro", "Friedman"))
  expect_equal(out$id_ref, c("1_1", "2_1", "1_2"))
  expect_equal(out$year, c(1968L, 1983L, 1970L))
})

test_that("accents survive a session that is not in UTF-8", {
  ref <- "M\u00FCller, J. (2001). \u00C9conomie."
  path <- withr::local_tempfile()
  withr::with_locale(c(LC_CTYPE = "C"), write_utf8(ref, path))
  expect_equal(readLines(path, encoding = "UTF-8"), ref)
})

test_that("a wrong model is an error, not references that cannot be parsed", {
  expect_error(parse_ref_to_df("Smith (2000).", parser_model = "no.mod"), "does not exist")
  expect_error(find_ref_to_df(system.file("DESCRIPTION", package = "anystyleR"), finder_model = "no.mod"))
  skip_if_no_anystyle()
  bad <- withr::local_tempfile(lines = "not a model", fileext = ".mod")
  expect_error(parse_ref_to_df(c("Smith (2000).", "Jones (2001)."), parser_model = bad), "any reference")
})

test_that("documents with the same file name are kept apart", {
  expect_equal(doc_names(c("a/x.pdf", "b/x.pdf", "c/y.pdf")), c("a/x.pdf", "b/x.pdf", "y.pdf"))
  expect_equal(doc_names(c("x.pdf", "x.pdf")), c("x.pdf", "x.pdf #1"))
  dir <- withr::local_tempdir()
  expect_error(prepare_output_dir(c("a/x.pdf", "b/x.pdf"), dir, "bib", FALSE), "same file")
})

test_that("a damaged document does not stop the others", {
  skip_if_no_anystyle()
  skip_if(!nzchar(Sys.which("pdftotext")), "pdftotext is not installed")
  dir <- withr::local_tempdir()
  broken <- file.path(dir, "broken.pdf")
  writeLines("not a PDF", broken)
  text <- file.path(dir, "text.txt")
  writeLines("Some words without any reference.", text)
  expect_warning(out <- suppressMessages(find_ref(c(broken, text), format = "ref")), "could not read 1 document")
  expect_true(is.na(out[["broken.pdf"]]))
  expect_error(find_ref(broken), "could not read")
  # Nothing found: no file, and none reported
  expect_length(suppressMessages(find_ref(text, output_dir = file.path(dir, "out"))), 0)
})

test_that("text that is not in UTF-8 is converted with a warning", {
  bytes <- iconv("M\u00FCller", "UTF-8", "latin1", toRaw = TRUE)[[1]]
  path <- withr::local_tempfile(fileext = ".txt")
  writeBin(c(bytes, as.raw(10)), path)
  expect_warning(lines <- read_utf8(path), "not in UTF-8")
  expect_equal(lines, "M\u00FCller")
})

test_that("ditto marks that open a document take no author of the previous one", {
  skip_if_no_anystyle()
  out <- parse_ref_to_df(
    c(
      "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17.",
      "\u2014\u2014\u2014 (2005). Contemporary Bayesian Econometrics and Statistics, Wiley.",
      "\u2014\u2014\u2014 (2004). Bayesian analysis of stochastic volatility. Journal of Econometrics, 12, 1-20.",
      "Barro, R. J. (1983). Rules, discretion and reputation. Journal of Monetary Economics, 12, 101-121.",
      "\u2014\u2014\u2014 (1990). Macroeconomic policy. Journal of Monetary Economics, 14, 1-20."
    ),
    doc = c("a", "b", "b", "b", "b")
  )
  expect_equal(out$first_author, c("Friedman", NA, NA, "Barro", "Barro"))
  expect_match(out$flag[3], "ditto_without_author")
})

test_that("names printed in a line that opens with a dash are kept", {
  data <- tibble::tibble(
    id_doc = c(1L, 2L, 2L), ref_order = c(1L, 1L, 2L),
    full_ref = c("Smith, J. (2000). A title.", "- IMF. 2023. A report.", "--- and K. Shimomura (1970). A title."),
    author = list(
      tibble::tibble(family = "Smith", given = "J."), tibble::tibble(literal = "IMF"),
      tibble::tibble(family = c("Smith", "Shimomura"), given = c("J.", "K."))
    )
  )
  out <- remove_leaked_ditto(data)$author
  expect_equal(out[[1]]$family, "Smith")
  expect_equal(out[[2]]$literal, "IMF")
  expect_equal(out[[3]]$family, "Shimomura")
})
