# Cases found by the review of December 2026, before the first version on CRAN. Those that need the
# whole chain run anystyle; the others use helpers or raw references written by hand.

raw_ref <- function(full_ref, ...) {
  data <- tibble::tibble(id_doc = 1L, doc = "a", ref_order = seq_along(full_ref), id_ref = paste0("1_", ref_order),
                         full_ref = full_ref, type = "article-journal")
  fields <- list(...)
  for (name in names(fields)) data[[name]] <- fields[[name]]
  data
}

test_that("short surnames in capitals are not initials", {
  authors <- function(family, given, ref) clean_ref(raw_ref(ref, author = list(tibble::tibble(family = family, given = given))))$authors
  expect_equal(authors("LI", "Wei", "LI, Wei (1990). A title."), "LI, Wei")
  expect_equal(authors(c("Smith", "HALL"), c("J.", "Peter"), "Smith, J. and HALL, Peter (1990). A title."), "Smith, J.; HALL, Peter")
  expect_equal(authors("WC", "Brainard", "Brainard WC (1968). A title."), "Brainard, WC")
})

test_that("words around the names are removed", {
  names <- tibble::tibble(family = c("Kotler", "Glass", "1953"), given = c("See", "ed. David V.", NA))
  res <- clean_names(list(names), "See Kotler, in A book, ed. David V. Glass, 1953")$names[[1]]
  expect_equal(res$name, c("Kotler", "David V. Glass"))
  # "See" can be a given name
  expect_equal(clean_names(list(tibble::tibble(family = "Tan", given = "See")), "Tan, See (1990)")$names[[1]]$given, "See")
})

test_that("the number before the pages is not the first page", {
  res <- split_page_prefix(c("279 356-360", "15 1993 709-721", "1993 709-721", "0 195-214", "35 1-81", "151 165-166"),
                           c("52", NA, "15", "39", "84", NA), rep(NA_character_, 6))
  expect_equal(res$pages, c("356-360", "15 1993 709-721", "709-721", "195-214", "35 1-81", "165-166"))
  expect_equal(res$issue, c("279", rep(NA, 5)))
  expect_equal(res$volume, c("52", NA, "15", "39", "84", NA))
})

test_that("the number of a report is neither its year nor cut at a dash", {
  number <- function(ref, year) {
    clean_ref(raw_ref(ref, date = list(year), title = list("A title"), `container-title` = list("Bank of Canada Working Papers")))$number
  }
  expect_equal(number("A title. Working paper, 2019.", "2019"), NA_character_)
  expect_equal(number("A title. Working paper no. 2019, 2019.", "2019"), "2019")
  expect_equal(number("(2005) A title. Bank of Canada Working Papers, no 2005\u201317.", "2005"), "2005-17")
})

test_that("DOIs, report numbers and archive marks hold no year", {
  expect_equal(
    year_in_full_ref(c("Health Economics, forthcoming, doi: 10.1002/hec.1720.", "Working Paper Series, No. 1601.", "AN, O1622, n 28.",
                       "A title, June1976.", "A title, 1983, https://doi.org/10.1016/j.ijf.2013.10.002")),
    c(NA, NA, NA, 1976L, 1983L)
  )
})

test_that("a title may be a year", {
  cleaned <- clean_ref(raw_ref(c("Orwell, G. (1949). 1984. London.", "Orwell (1984b)."), title = list("1984", "1984b"), date = list("1949", "1984b")))
  expect_equal(cleaned$title, c("1984", NA))
})

test_that("columns of the user are kept, and not read as fields", {
  raw <- raw_ref(c("A title, undated.", "Another, 1983."), title = list("A title", "Another"))
  raw$year <- 2015L
  raw$key <- c("a, ", "b.")
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$year, c(NA, 1983L))
  expect_equal(cleaned$raw_year, c(2015L, 2015L))
  expect_equal(cleaned$key, raw$key)
  expect_equal(names(clean_ref(raw[0, ])), names(cleaned)[names(cleaned) %in% names(clean_ref(raw[0, ]))])
  expect_no_error(clean_ref(raw_ref(NA_character_)))
})

test_that("titles are cut after their quotation only", {
  ref <- "Hsieh: \"Weekend effect\" on stroke mortality."
  expect_equal(split_title_tail("Weekend effect\" on stroke mortality", ref)$tail, NA_character_)
  ref <- "O. (2018), \u201CBanking supervision\u201D, opening address at the meeting."
  expect_equal(split_title_tail("Banking supervision\u201D, opening address at the meeting", ref)$title, "Banking supervision")
  expect_equal(close_bracket(c("Disease 2019 (COVID-19", "A (b"), c("Disease 2019 (COVID-19). J.", "A (b c). J.")), c("Disease 2019 (COVID-19)", "A (b"))
})

test_that("months and roman volumes are separated", {
  ref <- "A title. Financial Analysts Journal, vol. 50, no. 4 (July/August):23-31."
  expect_equal(split_month("4", "July/August", ref)[1:2], list(volume = "50", issue = "4"))
  expect_equal(split_month("January-February", NA_character_, "Journal, January-February: 32")[1:2], list(volume = NA_character_, issue = "January-February"))
  expect_equal(split_volume_issue("XVI, n\u00fam. 63", NA_character_)[1:2], list(volume = "XVI", issue = "63"))
})

test_that("editors do not make a second reference", {
  whole <- c(
    "Nordhaus, W. D. 1997. \"Do Measures Capture Reality?\" In The Economics of New Goods, ed. Timothy F. Bresnahan and Robert J. Gordon, 29-66. Chicago: University of Chicago Press.",
    "Smith, J. (1990). A title. Economic Review, 12, 1-20,"
  )
  expect_false(text_defects(whole[1])$several_references)
  # A comma after the pages of a whole reference cuts nothing
  data <- tibble::tibble(full_ref = whole[2], first_author = "Smith", year = 1990L, title = "A title", container_title = "Economic Review",
                         first_page = "1", flag = NA_character_)
  expect_equal(as.character(check_ref(data)$quality), "reliable")
  data$title <- NA
  expect_match(check_ref(data)$issues, "truncated_end")
  expect_error(check_ref(data, other = data["full_ref"]), "Missing column")
})

test_that("p-values make a note only without a year", {
  expect_equal(text_defects(c("p-Value 0.00 0.01", "Trenkler C. 2004. Determination of p-values for tests."))$note_or_notice, c(TRUE, FALSE))
})

test_that("entities and tags are decoded, and no line is empty", {
  expect_equal(
    normalise_for_parsing(c("1&#8211;17", "M&uuml;ller &#x26; Lee", "<i>Economica</i> &unknown;", "&nbsp;", "<italic></italic>", "&#150;")),
    c("1\u201317", "M\u00fcller & Lee", "Economica &unknown;", ".", ".", "\u2013")
  )
})

test_that("numbered lists are cut before their numbers", {
  refs <- c("Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17.",
            "Barro, R. J. (1983). Rules, discretion and reputation. Journal of Monetary Economics, 12, 101-121.",
            "Bank of Ruritania (2013). Annual report. Strelsau.")
  for (style in c("%d.", "(%d)", "%d)")) {
    numbered <- paste(sprintf(style, 1:3), refs)
    expect_equal(split_ref(paste("References", paste(numbered, collapse = " ")))[[1]], numbered)
    expect_equal(split_merged_ref(paste(numbered, collapse = " "))[[1]], numbered)
  }
  # A number is missing: the usual rules cut the piece
  expect_length(split_ref(paste("1.", refs[1], "2.", refs[2], refs[1], "4.", refs[2], "5.", refs[1]))[[1]], 5)
  # Volumes and pages make no list
  expect_equal(nrow(list_numbers("Smith, J. (1990). A title, vol. 3. London, 12. Paris.")), 0)
  expect_named(split_merged_ref(c(a = refs[1])), "a")
})

test_that("headings are removed, not the first word of a title", {
  first <- function(x) split_ref(x)[[1]][[1]]
  expect_equal(first("Sources of economic growth. (1990). OECD."), "Sources of economic growth. (1990). OECD.")
  expect_equal(first("References and Notes Smith, J. (1990). A title."), "Smith, J. (1990). A title.")
  expect_equal(first("REFERENCES CITED de Grauwe, P. (1990). A title."), "de Grauwe, P. (1990). A title.")
})

test_that("text in UTF-16 is converted", {
  for (encoding in c("UTF-16", "UTF-16LE", "UTF-16BE")) {
    path <- withr::local_tempfile(fileext = ".txt")
    writeBin(iconv("M\u00fcller, J.\r\nSmith, A.\r\n", "UTF-8", encoding, toRaw = TRUE)[[1]], path)
    expect_equal(read_utf8(path), c("M\u00fcller, J.", "Smith, A."))
  }
})

test_that("documents get a neutral name", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a $(touch b) \"c\".pdf")
  skip_if(!suppressWarnings(file.create(path)), "this name is not allowed by the system")
  expect_equal(basename(anystyle_file(path, withr::local_tempdir(), 3)), "3.pdf")
  expect_error(check_files(dir), "not directories")
  skip_if_no_anystyle()
  skip_if(!nzchar(Sys.which("pdftotext")), "pdftotext is not installed")
  file.copy(system.file("extdata", "example_doc_1.pdf", package = "anystyleR"), path, overwrite = TRUE)
  withr::local_dir(dir)
  expect_gt(nchar(find_ref(path, format = "ref")), 100)
  expect_false(file.exists("b"))
})

test_that("BibTeX has the authors of clean_ref() and no special character", {
  expect_equal(escape_latex("50% of ~x {y \\"), "50\\% of \\textasciitilde{}x \\textbraceleft{}y \\textbackslash{}")
  names <- tibble::tibble(family = c("Ploeg", NA), given = c("F.", NA), particle = c("van der", NA), suffix = NA_character_, literal = c(NA, "Bank of England"))
  expect_equal(bibtex_names(names, TRUE), "van der Ploeg, F. and {Bank of England} and others")
  entry <- "@book{a,\n  author = {England, Bank},\n  title = {A title}\n}"
  expect_equal(set_bibtex_field(entry, "author", "{Bank \\& Co}"), "@book{a,\n  author = {{Bank \\& Co}},\n  title = {A title}\n}")
  expect_equal(set_bibtex_field(entry, "author", NA), "@book{a,\n  title = {A title}\n}")
  skip_if_no_anystyle()
  bib <- suppressMessages(clean_bibtex(c("Bank of England (2015). Inflation report.", "Jones, B. (2003). An unbalanced } brace. Journal of Y, 2, 5-9.")))
  expect_match(bib, "author = {{Bank of England}}", fixed = TRUE)
  expect_match(bib, "textbraceright", fixed = TRUE)
})

test_that("a line without text does not stop the others", {
  skip_if_no_anystyle()
  out <- parse_ref_to_df(c("Friedman, M. (1968). The role of monetary policy.", "&nbsp;", "Barro, R. J. (1983). Rules."))
  expect_equal(out$first_author, c("Friedman", NA, "Barro"))
  expect_error(parse_ref_to_df(c("A", "B"), doc = data.frame(a = 1:2, b = 1:2)), "must be a vector")
})

test_that("the recorded references of the examples can be cleaned", {
  raw <- readRDS(system.file("extdata", "example_parsed.rds", package = "anystyleR"))
  expect_equal(nrow(check_ref(clean_ref(raw))), nrow(raw))
})
