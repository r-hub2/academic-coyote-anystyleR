test_that("check_ref() separates references from what is not one", {
  cleaned <- clean_ref(fixture_raw())
  checked <- check_ref(cleaned)
  expect_equal(nrow(checked), nrow(cleaned))
  expect_equal(as.character(checked$quality[[12]]), "unusable")
  expect_match(checked$issues[[12]], "not_a_reference")

  one <- function(ref, ...) {
    row <- tibble::tibble(full_ref = ref, first_author = "Phillips", year = 1978L, title = "A title",
                          container_title = "Econometrica", flag = NA_character_)
    row[names(list(...))] <- list(...)
    check_ref(row)
  }
  expect_equal(as.character(one("Phillips (1978), A title, Econometrica, 1.")$quality), "reliable")
  expect_equal(one("Phillips (1978).", container_title = NA)$issues, "short_citation; no_source")
  expect_equal(one("Higgins, \"Requirements for Rapid Development,\" pp. 157-58.", year = NA, container_title = NA)$issues,
               "short_citation; no_year; no_source")
  expect_match(one("Phillips, op. cit., p. 24 (1978).")$issues, "repeated_citation")
  expect_match(one("King, M. (2002), Ten years on. Lewis, J. (2018), Tailwinds, CJE.")$issues, "several_references")
  expect_equal(as.character(one("King, M. (2002), Ten years on. Lewis, J. (2018), Tailwinds, CJE.")$quality), "unusable")
  expect_equal(one("Phillips (1978), A title, Econometrica, 1.", score = 0.3)$issues, "low_score")
  expect_equal(one("Phillips (1978), A title, Econometrica, 1.", score = 0.6)$issues, NA_character_)
  expect_equal(one("Phillips (1978), A title, Econometrica, 1.", first_author = "K.")$issues, "malformed_author")
  expect_equal(one("Phillips (1978), A title, Econometrica, 1.", first_author = "Zivot, E. and D. W. K. Andrews")$issues, "malformed_author")
  expect_equal(one("Phillips (1978), A title, Econometrica, 1.", first_author = "Bank and Trust Company")$issues, NA_character_)
  expect_equal(one("Phillips (1978), A title, Econometrica, 50, 1345-1370", first_page = "1370")$issues, "incomplete_pages")
  expect_equal(one("Phillips (1978), A title, Econometrica, 50, 1345-1370", first_page = "1345")$issues, NA_character_)
  expect_error(check_ref(cleaned, min_score = 2), "between 0 and 1")
  expect_error(check_ref(cleaned["full_ref"]), "cleaned references")
})

test_that("evaluate_ref() counts agreement by field and threshold", {
  data <- tibble::tibble(title = c("The Role", "Other", NA, "Kept"), year = c(1968L, 1970L, 1980L, 1990L),
                         score = c(0.9, 0.2, 0.8, 0.7), score_title = c(0.9, 0.95, NA, 0.1))
  truth <- tibble::tibble(title = c("the role.", "Another", "Lost", NA), year = c(1968, 1970, 1981, NA))
  res <- evaluate_ref(data, truth, min_score = c(0, 0.5))
  title <- res[res$field == "title", ]
  expect_equal(title$n, c(3, 3))
  expect_equal(title$agree, c(1, 1))
  expect_equal(title$differ, c(1, 0))
  expect_equal(title$missing, c(1, 1))
  expect_equal(title$precision, c(0.5, 1))
  expect_equal(evaluate_ref(data, truth, "title", 0.5, by_field = TRUE)$differ, 1)
  expect_error(evaluate_ref(data, truth[1:2, ]), "same references")
  expect_error(evaluate_ref(data["title"], truth, min_score = 0.5), "no score")
})

test_that("clean_ref() turns the scores of labels into scores of fields", {
  raw <- fixture_raw()[1:2, ]
  raw$score <- c(0.4, 0.9)
  raw$score_mean <- c(0.8, 0.95)
  raw$score_labels <- list(c(author = 0.9, journal = 0.4, date = 0.7), c(title = 0.9))
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$score, c(0.4, 0.9))
  expect_equal(cleaned$score_container_title, c(0.4, NA))
  expect_equal(cleaned$score_year, c(0.7, NA))
  expect_false("score_labels" %in% names(cleaned))
})

test_that("parse_ref_to_df(score = TRUE) gives scores and the same fields", {
  skip_if_no_anystyle()
  refs <- c("Friedman, M. (1968). The Role of Monetary Policy. American Economic Review, 58(1), 1-17.",
            "0.39 0.0035 *** (0.02)")
  scored <- parse_ref_to_df(refs, score = TRUE)
  expect_true(all(scored$score >= 0 & scored$score <= 1))
  expect_gt(scored$score[[1]], scored$score[[2]])
  plain <- parse_ref_to_df(refs)
  expect_equal(scored[names(plain)], plain)
})

test_that("check_ref() combines the score, the issues and a second parse", {
  data <- tibble::tibble(full_ref = c("Phillips (1978), A title, Econometrica, 1.", "Phelps (1967), Other, Economica, 34.", "Phillips (1978)."),
                         first_author = c("Phillips", "K.", "Phillips"), year = c(1978L, 1967L, 1978L), title = c("A title", "Other", NA),
                         container_title = c("Econometrica", "Economica", NA), flag = NA_character_, score = c(0.8, 0.8, 0.8))
  expect_equal(check_ref(data)$reliability, c(0.8, 0.4, 0.08))
  other <- data
  other$title[1:2] <- c("a title.", "Another")
  checked <- check_ref(data, other = other)
  expect_equal(checked$reliability, c(0.8, 0.2, 0.08))
  expect_equal(checked$issues[1:2], c(NA, "malformed_author; models_disagree"))
  expect_error(check_ref(data, other = other[1:2, ]), "same references")
  expect_false("reliability" %in% names(check_ref(data[names(data) != "score"])))
})

# A line with every field, so that only the rules on the text can call it unusable
check_text <- function(ref, ...) {
  row <- tibble::tibble(full_ref = ref, first_author = "Phelps", year = 1967L, title = "A title",
                        container_title = "Economica", flag = NA_character_)
  row[names(list(...))] <- list(...)
  check_ref(row)
}

test_that("check_ref() finds two references in one line", {
  two <- c(
    "Phelps, E. S. (1967), Phillips curves, Economica, 34, 254-281. Friedman, M. and Schwartz, A. J. (1963), A monetary history.",
    "expectations of inflation', Economica, 34, 254-281. Friedman, Milton. 1968. \"The Role of",
    "Phelps, E. S.: 1967, Phillips curves, Economica 34, 254-281. [12] Lucas, R.: 1972, Expectations and the neutrality of money.",
    "Phelps, E. S. (1967), \u2018Phillips curves\u2019, Economica, 34. Bank of Ruritania (2003b), \u2018Inflation report\u2019, May.",
    "Phelps E.S. Phillips curves. Economica 34 (1967) 254-281 Lucas R.E., and Rapping L.A. Real wages and employment. JPE 77 (1969)",
    "Phelps, E. S. (1967), Phillips curves, Economica, 34. ---. (1968), \"Money-wage dynamics\", JPE, 76."
  )
  checked <- check_text(two)
  expect_equal(as.character(checked$quality), rep("unusable", length(two)))
  expect_match(checked$issues, "several_references")
})

test_that("check_ref() finds cut lines, running text and notes", {
  expect_match(check_text("inflation over time, Economica, 34, 254-281.")$issues, "truncated_start")
  expect_match(check_text("(1967). Phillips curves. Economica, 34, 254-281.")$issues, "truncated_start")
  expect_match(check_text("Phelps, E. S. (1967), Phillips curves, Economica,")$issues, "truncated_end")
  expect_match(check_text("Phelps, E. S. (1967), Phillips curves and the")$issues, "truncated_end")
  expect_match(check_text("Phelps, E. S. (1967), \u201CPhillips curves, expectations")$issues, "truncated_end")
  prose <- "The estimates are based on a sample that was collected by the authors."
  expect_match(check_text(prose, container_title = NA, title = NA)$issues, "running_text")
  around <- check_text("The method is taken from Phelps, E. S. (1967), Phillips curves, Economica, 34.")
  expect_equal(around$issues, "reference_in_text")
  expect_equal(as.character(around$quality), "doubtful")
  expect_match(check_text("Notes: *** significant, standard errors in brackets.")$issues, "note_or_notice")
  expect_match(check_text("Economics Department, jane.doe@example.org")$issues, "note_or_notice")
})

test_that("check_ref() leaves whole references of all kinds alone", {
  valid <- c(
    "Lucas, R. E. (1976), 'Econometric policy evaluation', in Brunner, K. and Meltzer, A. H. (eds), The Phillips Curve, Amsterdam.",
    "Lucas, R. 1976. \"Econometric Policy Evaluation.\" In K. Brunner and A. Meltzer, eds., The Phillips Curve. New York: Elsevier.",
    "Keynes, J. M. (1936 [1973]). The General Theory. Reprinted in Collected Writings, vol. 7. London: Macmillan.",
    "Walras, L. (1954), Elements of Pure Economics. Translated by W. Jaff\u00E9. Homewood, IL, 1954.",
    "Wooldridge, J. M. (2010). Econometric Analysis of Cross Section and Panel Data. Cambridge, MA, 2010.",
    "O\u2019 Hara, M. and D\u2019 Souza, J. (1995), Market microstructure theory, Blackwell.",
    "de la Grandville, O. (1989), In quest of the Slutsky diamond, American Economic Review, 79, 468-481.",
    "van Ark, B. (2002), Measuring the new economy, Review of Income and Wealth, 48, 1-14.",
    "\u2014\u2014\u2014 (1968): \u201CMoney-wage dynamics\u201D, Journal of Political Economy, 76.",
    "Hayek, F. A. von: Preise und Produktion. Wien: Springer 1931, S. 12.",
    "Milgrom, P. (1981), What is good news and why does it matter? How should we use it? Bell Journal of Economics, 12.",
    "[12] Lucas, R., 1972, Expectations and the neutrality of money, Journal of Economic Theory 4, 103-124.",
    "See also Phelps, E. S. (1967), Phillips curves, Economica, 34, 254-281.",
    "Tobin, J., Essays in Economics. Amsterdam 1971.",
    "www.example.org/reports/2016/annual-report.pdf"
  )
  checked <- check_text(valid)
  expect_equal(checked$full_ref[checked$quality == "unusable"], character(0))
})

test_that("a title without quotation marks is not a short citation", {
  expect_false(grepl("short_citation", check_text("S. Kuznets, Economic Change. New York 1953.", container_title = NA)$issues))
  expect_match(check_text("Gera, Gu and Lee 1998a", container_title = NA)$issues, "short_citation")
  expect_match(check_text("Bank of Ruritania (2010).", container_title = NA)$issues, "short_citation")
})

test_that("check_ref() accepts missing texts and tables without rows", {
  expect_equal(nrow(check_text("x")[0, ]), 0)
  expect_equal(nrow(check_ref(check_text("x")[0, 1:5] |> cbind(flag = character(0)))), 0)
  expect_equal(nrow(check_text(NA_character_)), 1)
})

test_that("an author or a title after the pages is a second reference", {
  parsed <- function(text, author, title, page, container = "Journal of Invented Studies") {
    data.frame(full_ref = text, first_author = author, authors = author, year = 1980L, title = title,
               container_title = container, first_page = page, flag = NA_character_)
  }
  second <- parsed("Journal of Invented Studies 12, 201-230. Arlen Morrow on prices and wages", "Arlen Morrow", "on prices and wages", "201")
  whole <- parsed("Morrow, Arlen, On prices and wages, Journal of Invented Studies 12, 1980, 201-230.", "Morrow", "On prices and wages", "201")
  reprint <- parsed("Journal of Invented Studies 12, 201-230, reprinted in Arlen Morrow, Prices and wages", "Arlen Morrow", "Prices and wages", "201")
  out <- check_ref(rbind(second, whole, reprint))
  expect_match(out$issues[1], "several_references")
  expect_equal(as.character(out$quality[1]), "unusable")
  expect_no_match(paste(out$issues[2:3], collapse = " "), "several_references")
})

test_that("sentences without an author are running text", {
  parsed <- function(text, author) {
    data.frame(full_ref = text, first_author = author, year = 1980L, title = "t", container_title = "Some Bulletin", flag = NA_character_)
  }
  out <- check_ref(rbind(
    parsed("The agreement was signed in 1980 and announced in Some Bulletin", NA),
    parsed("Morrow, A., Prices that were never low, Some Bulletin, 1980", "Morrow")
  ))
  expect_match(out$issues[1], "running_text")
  expect_no_match(dplyr::coalesce(out$issues[2], ""), "running_text")
})
