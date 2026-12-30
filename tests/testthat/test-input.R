test_that("paths and references are told apart", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "refs 1.txt")
  writeLines("Smith, J. (2000). A title.", file)
  expect_true(is_file_input(file))
  expect_false(is_file_input("Smith, J. (2000). A title."))
  expect_error(is_file_input("no_file.txt"), "not exist")
  expect_error(is_file_input(c(file, file.path(dir, "no file.txt"))), "not exist")
  expect_error(is_file_input(dir), "directory")
  expect_warning(is_file_input(c(file, "Smith, J. (2000). A title.")), "look")
  pdf <- file.path(dir, "a.pdf")
  file.create(pdf)
  expect_error(is_file_input(pdf), "find_ref")
  # References that end with the address of a file
  expect_false(is_file_input("Smith, J. (2010). A title. ecb.europa.eu/pub/x.pdf"))
  expect_false(is_file_input("https://www.ecb.europa.eu/pub/x.pdf"))
})

test_that("wrong arguments are named", {
  expect_error(parse_ref_to_df("Smith (2000).", clean = "a"), "clean")
  expect_error(parse_ref_to_df("Smith (2000).", score = NA), "score")
  expect_error(find_ref("nofile.pdf"), "not exist")
  expect_error(split_ref("a", min_chars = "a"), "min_chars")
  expect_error(split_ref("a", heading = NULL), "heading")
  expect_error(evaluate_ref(data.frame(year = 1), data.frame(year = 1), min_score = NA), "min_score")
  expect_error(clean_ref(1), "data frame")
})

test_that("a result has the documented columns, with or without references", {
  empty <- parse_ref_to_df(character(0))
  expect_equal(nrow(empty), 0)
  expect_true(all(c("volume", "issue", "publisher", "location", "edition", "editors", "doi", "url") %in% names(empty)))
  expect_equal(nrow(check_ref(empty)), 0)
  expect_equal(nrow(suppressMessages(check_ref(parse_ref_to_df("", score = TRUE)))), 0)
  full <- clean_ref(fixture_raw())
  expect_true(all(names(empty) %in% names(full)))
})

test_that("ditto marks take the authors of the same document", {
  smith <- tibble::tibble(family = "Smith", given = "J.")
  jones <- tibble::tibble(family = "Jones", given = "K.")
  names <- list(smith, jones, smith[0, ])
  filled <- fill_ditto(names, c("Smith", "Jones", "_. (1970)"), c("a", "b", "a"))
  expect_equal(filled$names[[3]]$family, "Smith")
  expect_true(fill_ditto(names, c("Smith", "Jones", "_. (1970)"), c("a", "b", "c"))$unresolved[[3]])
})

test_that("split_ref() leaves the number of a list with its reference", {
  parts <- split_ref(paste(
    "[1] Friedman, M. (1968). The role of money. American Economic Review, 58(1), 1-17.",
    "[2] Barro, R. J. (1983). Rules and discretion. J. Monet. Econ., 12, 101-121."
  ))[[1]]
  expect_equal(substr(parts, 1, 3), c("[1]", "[2]"))
})

test_that("the Word bibliography is written where asked", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  expect_equal(basename(dirname(check_word_output("a.docx", FALSE))), basename(dir))
  expect_error(check_word_output("no_dir/a.docx", FALSE), "does not exist")
  expect_error(parse_ref_to_word_bibliography("Smith, A. (2001). A title."), "output_file")
  expect_equal(
    escape_bibtex("@book{a,\n  title = {100% of A & B},\n  url = {http://a.org/x_y%20}\n}"),
    "@book{a,\n  title = {100\\% of A \\& B},\n  url = {http://a.org/x_y%20}\n}"
  )
  skip_if_no_anystyle()
  skip_if(is.null(pandoc_command()))
  suppressMessages(parse_ref_to_word_bibliography("Smith, A. (2001). 100% of it. Journal of X, 1, 2-3.", "a.docx"))
  expect_true(file.exists("a.docx"))
  # pandoc's own message reaches the user, and a wrong style leaves no document
  writeLines("not a style {x}", "wrong.csl")
  expect_error(suppressMessages(parse_ref_to_word_bibliography("Smith, A. (2001). A title. Journal of X, 1, 2-3.", "b.docx", csl = "wrong.csl")), "pandoc could not write")
  expect_false(file.exists("b.docx"))
})

test_that("pandoc is found on the PATH, then in Quarto", {
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  withr::local_envvar(PATH = dir, RSTUDIO_PANDOC = NA, QUARTO_PATH = NA)
  expect_null(pandoc_command())
  program <- function(name) {
    file.create(file.path(dir, name))
    Sys.chmod(file.path(dir, name), "755")
  }
  program("quarto")
  expect_equal(basename(pandoc_command()), c("quarto", "pandoc"))
  program("pandoc")
  expect_equal(basename(pandoc_command()), "pandoc")
})

test_that("a ditto mark stands for one author when names follow it, for all of them otherwise", {
  two <- tibble::tibble(family = c("Smith", "Jones"), given = c("J.", "K."))
  brown <- tibble::tibble(family = "Brown", given = "L.")
  fill <- function(text, current) fill_ditto(list(two, current), c("Smith and Jones", text), c("a", "a"))$names[[2]]$family
  expect_equal(fill("---. (1970)", two[0, ]), c("Smith", "Jones"))
  expect_equal(fill("---, and L. Brown (1970)", brown), c("Smith", "Brown"))
  expect_equal(fill("--- and L. Brown (1970)", brown), c("Smith", "Brown"))
  expect_equal(fill("---, ---, and L. Brown (1970)", brown), c("Smith", "Jones", "Brown"))
  expect_equal(fill("___ and ___ (1970)", two[0, ]), c("Smith", "Jones"))
  # A mark scanned with spaces is one mark
  expect_equal(fill("_ _ _, and L. Brown (1970)", brown), c("Smith", "Brown"))
})

test_that("anystyle sees one short mark, whatever the marks printed", {
  expect_equal(normalise_for_parsing("---, ---, and L. Brown, 1970"), "_, and L. Brown, 1970")
  expect_equal(normalise_for_parsing("---. (1970). A title"), "_. (1970). A title")
})

test_that("a name alone is a family name", {
  names <- list(tibble::tibble(given = "Andersen"), tibble::tibble(given = "J."))
  cleaned <- clean_names(names, c("Andersen (1970). A title", "J. (1970). A title"))$names
  expect_equal(cleaned[[1]]$family, "Andersen")
  expect_equal(cleaned[[1]]$given, NA_character_)
  expect_equal(cleaned[[2]]$given, "J.")
})
