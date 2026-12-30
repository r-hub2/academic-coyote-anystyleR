test_that("clean_ref() returns one flat row per reference", {
  cleaned <- clean_ref(fixture_raw())
  expect_equal(nrow(cleaned), 13)
  expect_type(cleaned$year, "integer")
  expect_type(cleaned$author, "list")
  expect_true(all(c("first_author", "authors", "number", "first_page", "flag") %in% names(cleaned)))
  expect_error(clean_ref(cleaned), "cleaned already")
  expect_error(clean_ref(tibble::tibble(x = 1)), "Missing column")
})

test_that("author rules repair names", {
  cleaned <- clean_ref(fixture_raw())
  # Given name in capitals, split into initials by anystyle.
  expect_equal(cleaned$author[[2]]$given, "DONALD")
  # "Family I." without comma.
  expect_equal(cleaned$first_author[[4]], "Brainard")
  expect_match(cleaned$flag[[4]], "family_given_swapped")
  # Single-character ditto mark: authors of the previous reference.
  expect_equal(cleaned$first_author[[3]], "MARTIN")
  expect_match(cleaned$flag[[3]], "ditto_filled")
  # et al.
  expect_true(cleaned$et_al[[5]])
  expect_equal(cleaned$n_authors[[5]], 2)
  # Institutions.
  expect_equal(cleaned$first_author[[6]], "Bank of England")
  expect_equal(cleaned$first_author[[7]], "Committee on the Global Financial System")
  expect_equal(cleaned$title[[7]], "Improving the BIS international banking statistics")
  # Edited book without author.
  expect_equal(cleaned$first_author[[11]], "Spring")
})

test_that("a ditto mark opening a document gets no author from another document", {
  doc <- c("a", "a", "b", rep("c", 10))
  cleaned <- clean_ref(fixture_raw(doc))
  expect_true(is.na(cleaned$first_author[[3]]))
  expect_match(cleaned$flag[[3]], "ditto_without_author")
})

test_that("a field `year` of anystyle does not erase the years of the other references", {
  raw <- tibble::tibble(
    id_doc = 1L, id_ref = c("1_1", "1_2", "1_3"), ref_order = 1:3, doc = "a",
    full_ref = c("Smith, J. (1990). Money. Economic Journal.", "Lax, D. \"Optimal Search.\" Journal of Conflict Resolution 29, 3(1985):456-472, 1987.",
                 "Hall, R. (1978). Stochastic Implications."),
    title = list("Money", "Optimal Search", "Stochastic Implications"), date = list("1990", character(0), "1978"),
    year = list(character(0), "1985", character(0))
  )
  cleaned <- clean_ref(raw)
  expect_identical(cleaned$year, c(1990L, 1985L, 1978L))
  expect_identical(cleaned$date, c("1990", "1985", "1978"))
  # Any other label with the name of a computed column is kept apart
  raw$year_suffix <- list("x", character(0), character(0))
  cleaned <- clean_ref(raw)
  expect_true(all(is.na(cleaned$year_suffix)))
  expect_identical(cleaned$raw_year_suffix[[1]], "x")
})

test_that("dates, pages, volumes and DOIs are cleaned", {
  cleaned <- clean_ref(fixture_raw())
  expect_equal(cleaned$year[[5]], 1985L)
  expect_equal(cleaned$year_suffix[[5]], "a")
  expect_equal(cleaned$last_page[[5]], "1164")
  expect_equal(cleaned$volume[[5]], "54")
  expect_equal(cleaned$doi[[1]], "10.1016/0304-3932(83)90051-X")
  expect_equal(cleaned$issue[[10]], "2")
  expect_equal(cleaned$volume[[13]], "47")
  expect_equal(cleaned$issue[[13]], "2")
})

test_that("grey literature is typed", {
  cleaned <- clean_ref(fixture_raw())
  expect_equal(cleaned$type[[8]], "report")
  expect_equal(cleaned$number[[8]], "WP/11/269")
  expect_true(is.na(cleaned$volume[[8]]))
  expect_equal(cleaned$type[[9]], "speech")
  expect_match(cleaned$flag[[12]], "not_a_reference")
})

test_that("tidy_text() trims punctuation and quotes", {
  expect_equal(tidy_text("“Rules, discretion”,"), "Rules, discretion")
  expect_equal(tidy_text("says christine lagarde’"), "says christine lagarde")
  expect_equal(tidy_text("Investors’"), "Investors’")
  expect_equal(tidy_text("Why are farms so small?"), "Why are farms so small?")
  expect_equal(tidy_text("A state within the state (1948-1973))"), "A state within the state (1948-1973)")
  expect_true(is.na(tidy_text(" , ")))
})

test_that("clean_pages() splits and expands ranges", {
  p <- clean_pages(c("pp. 1145–64", "e12345", "S12-S20", "99-12", NA))
  expect_equal(p$first_page, c("1145", "e12345", "S12", "99", NA))
  expect_equal(p$last_page, c("1164", NA, "S20", "12", NA))
})

test_that("extract_doi() strips resolvers and trailing punctuation", {
  expect_equal(
    extract_doi(c("https://doi.org/10.1111/jiec.12603.", "doi: 10.1016/0304-3932(83)90051-X).", "none")),
    c("10.1111/jiec.12603", "10.1016/0304-3932(83)90051-X", NA)
  )
})

test_that("year_in_full_ref() only uses unambiguous years", {
  expect_equal(
    year_in_full_ref(c("Smith (1990b) Title", "Title, Journal 10 1991 392-405", "Report 1951-76, 1985", "No year")),
    c(1990L, 1991L, 1985L, NA)
  )
})

test_that("institution_before_year() ignores persons", {
  expect_equal(
    institution_before_year(c(
      "European Central Bank (2001), Review", "Smith, J. (2001), Bank lending",
      "European Commission. 2019. Report.", "ECB (2019) Annual report", "John Board (2001) Title"
    )),
    c("European Central Bank", NA, "European Commission", "ECB", "John Board")
  )
})

test_that("split_ref() cuts a flattened bibliography", {
  block <- paste(
    "References Barro, R. J. (1983). Rules, discretion and reputation. Journal of Monetary Economics, 12, 101-121.",
    "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17.",
    "---. (1970). A theoretical framework for monetary analysis. Journal of Political Economy, 78, 193-238.",
    "GRETHER, DAVID. \"Bayes Rule as a Descriptive Model.\" Quart. J. Econ., Nov. 1980, 95(3) pp. 537-57.",
    "Hirschman A.O. The strategy of economic development (1958), Yale University Press."
  )
  refs <- split_ref(block)[[1]]
  expect_length(refs, 5)
  expect_match(refs[[1]], "^Barro")
  expect_match(refs[[3]], "^---")
  expect_match(refs[[5]], "^Hirschman")
  # An initial in the middle of a name is not a boundary.
  expect_length(split_ref("Smith, J. L. Van Schaik, Pretoria, 1971, and a note.")[[1]], 1)
  expect_equal(split_ref(c(NA, "  "))[[1]], character(0))
  expect_error(split_ref(1), "character")
})

test_that("split_merged_ref() cuts the lines that hold several references", {
  whole <- c(
    "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17.",
    "Bank of Ruritania (2013), 'Annual report', Strelsau, March.",
    "Billi, R. M. and Walsh, C. E. (2022), \u201cSeemingly irresponsible but welfare improving\u201d, mimeo.",
    "Hirschman A.O. The strategy of economic development, New Haven: Yale University Press, 1958.",
    "Leontief, W., \"Quantitative input and output relations\", Review of Economics and Statistics, 18, 1936, pp. 105-125.",
    "---. (1970). A theoretical framework for monetary analysis. Journal of Political Economy, 78, 193-238."
  )
  # Every order of two or three references gives them back
  expect_equal(split_merged_ref(whole), as.list(whole))
  pairs <- expand.grid(first = seq_along(whole), second = seq_along(whole))
  merged <- paste(whole[pairs$first], whole[pairs$second])
  expect_equal(split_merged_ref(merged), Map(function(i, j) whole[c(i, j)], pairs$first, pairs$second))
  expect_equal(split_merged_ref(paste(whole, collapse = " "))[[1]], whole)

  # The number of a list stays with its reference; the end of a reference, then another
  expect_equal(
    split_merged_ref("[1] Barro, R. J., 1983. Rules, discretion and reputation, mimeo. [2] Friedman, M., 1968. The role of money.")[[1]][2],
    "[2] Friedman, M., 1968. The role of money."
  )
  expect_length(split_merged_ref("and reputation. Journal of Monetary Economics, 12, 101-121. Friedman, M. (1968). The role of")[[1]], 2)
})

test_that("split_merged_ref() leaves whole references whole", {
  whole <- c(
    # Place and publisher written like names, after the title
    "Humphrey, D. B. (1980). Costs and technology. Reading, MA: Addison-Wesley, 1980.",
    "Kuznets, S., Economic change. New York, Norton, 1953.",
    # Editors after "In", with their own initials and their pages
    "Barro, R. J. (1983). Rules. In: Smith, J. K. and L. Jones (eds), Essays in honour of A. Brown, London, 1984, pp. 1-20.",
    "Merton, R. K. (1957). Bureaucratic structure. In Social theory (pp. 195-206). London: Free Press. (Original work published 1949)",
    # Reprint, translation, address after the year
    "Keynes, J. M. (1936). The general theory. London: Macmillan. Reprinted in Collected writings, vol. 7, 1973.",
    "Bank of Ruritania (2013). Annual report 2012. Available at www.bank.example/report-2013.pdf (accessed 3 May 2014).",
    # A year at the end of the title, initials, a head before its title
    "Doe, J. (2015), Prospects for 2016. Ruritanian Economic Journal, 12, 1-9.",
    "Dornbusch R. 2001. Fewer monies, better monies. American Economic Review 91(2): 238-242.",
    "Smith, J. L. Van Schaik, Pretoria, 1971, and a note.",
    # A head is not a reference, whatever its number or its ditto mark
    "[12] DeYoung, R. (1997). Bank mergers, efficiency and the market. Journal of Finance, 21, 32-47.",
    "(6) Faust, J. (1998). The robustness of identified models. Carnegie Conference Series, 49, 207-244."
  )
  expect_equal(split_merged_ref(whole), as.list(whole))
})

test_that("split_merged_ref() keeps a series, a second address and names with their reference", {
  whole <- c(
    # The series after pages or a date
    "Klein, M. (2002). Dollarization and trade. Strelsau University, 45 pp. NBER Working Paper 7426. December 1999.",
    "Yang, L. (2020). Shocks in the regional economy, 12, 101-121. Federal Bank of Ruritania Research Department Working Paper Series No. 2023.",
    "Doe, J. (2005). Monetary policy and asset prices, speech, 16 March 2006. Also available as Doe Jane (2005), Ruritania Review 22."
  )
  expect_equal(split_merged_ref(whole), as.list(whole))
  # A head after the end of another reference, with a conjunction in another language or full names
  first <- "Romer, D. (1996). Advanced macroeconomics. Strelsau: Invented Press, 1996."
  second <- "Alonso y Carb\u00f3 (2020). Using machine learning in credit risk. Bank of Ruritania, 2032."
  expect_equal(split_merged_ref(paste(first, second))[[1]], c(first, second))
  # The mark for the same authors, after "and"
  ditto <- "and ____, 2000a. Comparing financial systems. Strelsau: Invented Press."
  expect_equal(split_merged_ref(paste(first, ditto))[[1]], c(first, ditto))
})

test_that("split_merged_ref() gives one element per line and changes no word", {
  expect_equal(split_merged_ref(c(NA, "", "  ")), rep(list(character(0)), 3))
  expect_equal(split_merged_ref(character(0)), list())
  line <- "Barro, R. J. (1983).  Rules, 12, 101-121.   Friedman, M. (1968). The role of monetary policy."
  expect_equal(paste(split_merged_ref(line)[[1]], collapse = " "), stringr::str_squish(line))
  expect_error(split_merged_ref(1), "character")
})

test_that("parse_ref_to_df() can split blocks", {
  skip_if_no_anystyle()
  block <- "Barro, R. J. (1983). Rules, discretion and reputation. Journal of Monetary Economics, 12, 101-121. Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17."
  out <- suppressMessages(parse_ref_to_df(block, split = TRUE))
  expect_equal(out$first_author, c("Barro", "Friedman"))
})

test_that("split_month() separates months from volumes and issues", {
  res <- split_month(
    volume = c("4", "2", "71, December", "December", "96", "35", "45", "34, no. 1, February"),
    issue = c("August", "December", NA, NA, "3, June", "4", "Fall", NA),
    full_ref = c("J. Money 35, no. 4 (August): 591", "Annual Review 2 (December): 75", "", "", "", "", "", "")
  )
  expect_equal(res$volume, c("35", "2", "71", NA, "96", "35", "45", "34, no. 1"))
  expect_equal(res$issue, c("4", "December", "December", "December", "3", "4", "Fall", NA))
  expect_equal(res$changed, c(TRUE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE))
})

test_that("a series tagged as genre, collection or publisher goes to container_title", {
  raw <- tibble::tibble(
    id_doc = 1L, doc = "a", ref_order = 1:5, id_ref = paste0("1_", 1:5), full_ref = c(
      "Borio (2011), Global imbalances, BIS Working Paper No. 346.",
      "Auclert (2018), Inequality, Working Paper 24280, NBER.",
      "Benati (2007), Moderation, ECB working paper series.",
      "Bank of England (2010), Financial Stability Report, June.",
      "Faria (2015), Leverage, FEDS Working Paper, Board."
    ),
    title = list("Global imbalances", "Inequality", "Moderation", character(0), "Leverage"),
    genre = list("BIS Working Paper", "Working Paper", character(0), "Financial Stability Report", character(0)),
    `collection-title` = list(character(0), character(0), "ECB working paper series", character(0), character(0)),
    publisher = list(character(0), "NBER", character(0), character(0), "FEDS Working Paper")
  )
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$container_title[1:4], c("BIS Working Paper", NA, "ECB working paper series", NA))
  expect_equal(cleaned$container_title[[5]], "FEDS Working Paper")
  expect_equal(cleaned$type[[1]], "report")
  expect_equal(cleaned$publisher[[2]], "NBER")
  expect_true(is.na(cleaned$publisher[[5]]))
})

test_that("HTML entities are decoded before parsing", {
  expect_equal(normalise_for_parsing("Buchanan, J. M., &amp; Yoon, Y. J."), "Buchanan, J. M., & Yoon, Y. J.")
  expect_equal(normalise_for_parsing("A &lt;b&gt; AT&T &#39;c&quot;"), "A <b> AT&T 'c\"")
})

test_that("pages glued to the issue are separated", {
  raw <- fixture_raw()[rep(1, 3), ]
  raw$volume <- list("57", "69(1):115-25", "10")
  raw$issue <- list("6:2741\u201372", character(0), "2")
  raw$pages <- list(character(0), character(0), "195-209")
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$volume, c("57", "69", "10"))
  expect_equal(cleaned$issue, c("6", "1", "2"))
  expect_equal(cleaned$first_page, c("2741", "115", "195"))
  expect_equal(cleaned$last_page, c("2772", "125", "209"))
})

test_that("a volume glued to the journal is separated before parsing", {
  expect_equal(normalise_for_parsing("Regression quantiles. Econometrica46, 33-50."),
               "Regression quantiles. Econometrica 46, 33-50.")
  kept <- "Budget2019 (2019). https://doi.org/10.1016/j.Econ46, x"
  expect_equal(normalise_for_parsing(kept), kept)
})

test_that("names in capitals followed by initials are read back", {
  names <- tibble::tibble(family = c("G.", "J.", "Smith"), given = c("C.O.W.E.L.L.R.", "S.U.M.", "J.R.R."))
  res <- clean_names(list(names), "COWELL R. G., SUM J. and Smith, J.R.R. [1999], A title")$names[[1]]
  expect_equal(res$family, c("COWELL", "SUM", "Smith"))
  expect_equal(res$given[[1]], "R. G.")
})

test_that("initials of an author are removed from the title", {
  raw <- fixture_raw()[1, ]
  raw$title <- list("W.: Clubs and the market")
  expect_equal(clean_ref(raw)$title, "Clubs and the market")
})

test_that("the apostrophe of a name is not read as a closing quotation mark", {
  expect_equal(normalise_for_parsing("D\u2019Amico, S. and M. O\u2019 Hara"), "D'Amico, S. and M. O'Hara")
  expect_equal(normalise_for_parsing("Blanchard, O, G Dell\u2019Ariccia, and J. N\u00B4Diaye"), "Blanchard, O, G Dell'Ariccia, and J. N'Diaye")
  # Closing quotation marks still get their space, straight apostrophes and plurals are left alone
  expect_equal(normalise_for_parsing("\u2018Plan D,\u2019Quarterly Journal"), "\u2018Plan D,\u2019 Quarterly Journal")
  expect_equal(normalise_for_parsing("The banks\u2019 Role and Moody\u2019s"), "The banks\u2019 Role and Moody\u2019s")
})

test_that("separators of authors are made readable before parsing", {
  expect_equal(normalise_for_parsing("De Haan, J. \u2013 Klomp, J. (2013): Cycles \u2013 A Review, Journal"),
               "De Haan, J. and Klomp, J. (2013): Cycles \u2013 A Review, Journal")
  expect_equal(normalise_for_parsing("Inderst R. et Mueller H. M. [2006]"), "Inderst R. and Mueller H. M. [2006]")
  expect_equal(normalise_for_parsing("Leybourne, S., T. -H. Kim"), "Leybourne, S., T.-H. Kim")
  expect_equal(normalise_for_parsing("Econometrica 50:1345- 1370."), "Econometrica 50:1345-1370.")
  expect_equal(normalise_for_parsing("Smith et al. (2010)"), "Smith et al. (2010)")
})

test_that("initials left after a family name go to the given name", {
  names <- tibble::tibble(family = c("Brink R", "Smith"), given = c(NA, "J."), particle = c("van den", NA))
  res <- clean_names(list(names), "van den Brink R, Smith J (2009)")$names[[1]]
  expect_equal(res$family, c("Brink", "Smith"))
  expect_equal(res$given[[1]], "R")
})

test_that("words left after the title are separated", {
  cut <- function(title, full_ref) split_title_tail(title, full_ref)
  res <- cut("Rebalancing and the rate\u2019, Speech at Reuters", "Broadbent (2011) \u2018Rebalancing and the rate\u2019, Speech at Reuters, London.")
  expect_equal(res, list(title = "Rebalancing and the rate", tail = "Speech at Reuters"))
  res <- cut("Lifeblood or toxin?\u201D Chapter 8 in The social value", "Pagano (2013). \u201CLifeblood or toxin?\u201D Chapter 8 in The social value, edited by")
  expect_equal(res, list(title = "Lifeblood or toxin?", tail = "Chapter 8 in The social value"))
  res <- cut("Policy Rules for all. Speech on 16 April", "Rosengren (2015), Policy Rules for all. Speech on 16 April. Fed.")
  expect_equal(res, list(title = "Policy Rules for all", tail = "Speech on 16 April"))
  # Quotations and possessives inside a title
  kept <- c("Banks\u2019 dollar funding needs", "The \u2018Euro Effect\u2019 on trade", "An Alternative \"Description of Personality\": The Structure",
            "Households\u2019, firms\u2019 and banks\u2019 expectations")
  refs <- paste0("Smith (2000), ", c("\u2018", "\u2018", "\"", "\u2018"), kept, c("\u2019", "\u2019", "\"", "\u2019"), ", Journal, 3.")
  expect_equal(cut(kept, refs), list(title = kept, tail = rep(NA_character_, 4)))
})

test_that("the book after the title goes to the container, the rest to the note", {
  raw <- fixture_raw()[c(1, 1), ]
  raw$full_ref <- c("Gorton (2008), \u2018The panic of 2007\u2019 in Maintaining Stability. Fed, pp. 1-2.", "Smith (2008), \u201CRisk in banks,\u201D mimeo, London.")
  raw$title <- list("\u2018The panic of 2007\u2019 in Maintaining Stability", "\u201CRisk in banks,\u201D mimeo")
  raw$`container-title` <- list(character(0), character(0))
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$title, c("The panic of 2007", "Risk in banks"))
  expect_equal(cleaned$container_title, c("Maintaining Stability", NA))
  expect_match(cleaned$note[[2]], "mimeo")
  expect_match(cleaned$flag, "title_tail_removed")
})

test_that("a publisher after the journal goes to publisher", {
  raw <- fixture_raw()[rep(1, 7), ]
  raw$`container-title` <- list("European Economic Review, Elsevier", "American Economic Review, American Economic Association", "Journal of Money, Credit and Banking",
                               "Journal of the American Statistical Association", "Economic Review, Federal Reserve Bank of Kansas City", "Journal of Law, Economics, and Organization",
                               "Proceedings of the Social Statistics Section, American Statistical Association")
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$container_title, c("European Economic Review", "American Economic Review", unlist(raw$`container-title`[3:7])))
  expect_equal(cleaned$publisher[1:2], c("Elsevier", "American Economic Association"))
})

test_that("XML tags are removed before parsing", {
  expect_equal(normalise_for_parsing("Unver. 2008. <italic xmlns:xlink=\"http://www.w3.org/1999/xlink\">Management Sci.</italic> 27: 262."), "Unver. 2008. Management Sci. 27: 262.")
  expect_equal(normalise_for_parsing("Inflation < 2 and > 1"), "Inflation < 2 and > 1")
})

test_that("a journal after the title goes to the container, an institution or a type of document to the note", {
  raw <- fixture_raw()[rep(1, 3), ]
  title <- c("Risk in small banks\u201D Contributions in Macroeconomics", "Risk in small banks,\u201D Bank of Somewhere", "Risk in small banks,\u201D PhD thesis")
  raw$full_ref <- paste0("Smith (2008), \u201C", title, ", 3.")
  raw$title <- as.list(title)
  raw$`container-title` <- rep(list(character(0)), 3)
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$title, rep("Risk in small banks", 3))
  expect_equal(cleaned$container_title, c("Contributions in Macroeconomics", NA, NA))
  expect_equal(is.na(cleaned$note), c(TRUE, FALSE, FALSE))
})

test_that("split_merged_ref() cuts lists of items and leaves quotations whole", {
  items <- "- Bank of Ruritania (BOR). 2022. Annual report. Strelsau, July. - BOR. 2024. Credit in small states. Bulletin No. 9."
  expect_equal(lengths(split_merged_ref(items)), 2L)
  expect_match(split_merged_ref(items)[[1]][2], "^- BOR. 2024")
  expect_length(split_merged_ref("- Morrow, A. (1980). Prices - A survey. Strelsau: Invented Press.")[[1]], 1)
  quoted <- "Morrow, Arlen. 1956. \" Large Firms vs. Small Firms in 1950. Kansas Farm Studies.\" Journal of Invented Studies, vol. 34, no. 5:87-98."
  expect_length(split_merged_ref(quoted)[[1]], 1)
})

test_that("long lists of authors take a reasonable time", {
  # Sixty names in several forms: a pattern that reads each name in every possible way never ends
  people <- paste0(rep(c("Arlen Q. Morrow", "Morrow, Arlen", "Jo-Ann B. Morrow-van de Berg", "W. Duncan Morrow", "Morrow A"), 12), collapse = ", ")
  line <- paste0(people, ", and Eric Luis Morrow. 2021. \"Same data, other conclusions.\" Journal of Invented Studies 165:228-249.")
  elapsed <- system.time({
    parts <- split_merged_ref(c(line, people))
    text_defects(c(line, people))
  })[["elapsed"]]
  expect_lt(elapsed, 10)
  expect_equal(lengths(parts), c(1L, 1L))
})

test_that("a reference is cleaned in the same way alone and among others", {
  raw <- fixture_raw()
  # Ditto marks are the exception: they take the authors of the previous reference
  raw <- raw[!grepl(ditto_mark_regex, raw$full_ref, perl = TRUE), ]
  together <- clean_ref(raw)
  alone <- dplyr::bind_rows(lapply(seq_len(nrow(raw)), function(i) clean_ref(raw[i, ])))
  expect_equal(alone[names(together)], together)

  report <- function(number, issue, full_ref) {
    tibble::tibble(
      id_doc = 1L, doc = "a", ref_order = 1L, id_ref = full_ref, full_ref = full_ref, type = "article-journal",
      `container-title` = list("BIS Papers"), number = list(number), issue = list(issue)
    )
  }
  both <- clean_ref(dplyr::bind_rows(
    report("2017/2018", "94", "A title. BIS Papers 2017/2018. No 94."), report("94", character(0), "Other title. BIS Papers No 94.")
  ))
  expect_equal(both$issue, c("94", NA))
})

test_that("a long ditto mark does not take for ever", {
  # Time limit of the regex engine: a failure is an error, not a hanging test
  regex <- stringr::regex(paste0(ditto_marks_regex, "\\s*and\\s"), time_limit = 2000L)
  expect_false(stringr::str_detect(paste0(strrep("-", 126), " (2006). Pass through"), regex))
  expect_true(stringr::str_detect(paste0(strrep("-", 126), " and Foo, B. (2006)"), regex))
})

test_that("an institution whose title is punctuation only does not stop the cleaning", {
  data <- tibble::tibble(id_doc = 1L, id_ref = 1L, ref_order = 1L, doc = "a", full_ref = "BP (2007), \"BP Statistical Review of World Energy June 2007\".",
                         title = list("\""), date = list("2007"), author = list(empty_names()))
  expect_equal(clean_ref(data)$first_author, "BP")
})

test_that("institutions inverted by the parser are put back in order", {
  one <- function(full_ref, family, given) {
    tibble::tibble(id_doc = 1L, id_ref = 1L, ref_order = 1L, doc = "a", full_ref = full_ref, title = list("A report"), date = list("2012"),
                   author = list(tibble::tibble(family = family, given = given, particle = NA_character_, suffix = NA_character_, literal = NA_character_)))
  }
  literal <- function(...) clean_ref(one(...))$author[[1]]$literal
  expect_equal(literal("National Park Service (2012), \"A report\".", "Service", "National Park"), "National Park Service")
  expect_equal(literal("U.S. Department of the Treasury (2012), \"A report\".", "Treasury", "U.S. Department of the"), "U.S. Department of the Treasury")
  # A person whose name holds none of these words stays a person
  expect_true(is.na(literal("John Smith (2012), \"A report\".", "Smith", "John")))
})

test_that("a report signed by an institution gets its title back from the container", {
  data <- tibble::tibble(id_doc = 1L, id_ref = 1:2, ref_order = 1:2, doc = "a",
                         full_ref = c("ECB, 2020. Financial Stability Review, November.", "Smith, J., 2020. Economic Journal."),
                         date = list("2020"), `container-title` = list("Financial Stability Review", "Economic Journal"),
                         author = list(tibble::tibble(family = NA_character_, given = NA_character_, particle = NA_character_, suffix = NA_character_, literal = "ECB"),
                                       tibble::tibble(family = "Smith", given = "J.", particle = NA_character_, suffix = NA_character_, literal = NA_character_)))
  out <- clean_ref(data)
  expect_equal(out$title, c("Financial Stability Review", NA))
  expect_equal(out$container_title, c(NA, "Economic Journal"))
})

test_that("a ditto mark followed by a title is not an institution", {
  data <- tibble::tibble(id_doc = 1L, id_ref = 1:2, ref_order = 1:2, doc = "a",
                         full_ref = c("Hetzel, R. 2008. A title.", "_____. A Program: Cambridge University Press, 2012."), title = list("A title", character(0)), date = list("2008", "2012"),
                         author = list(tibble::tibble(family = "Hetzel", given = "R.", particle = NA_character_, suffix = NA_character_, literal = NA_character_),
                                       tibble::tibble(family = "Press", given = "_____. A Program: Cambridge University", particle = NA_character_, suffix = NA_character_, literal = NA_character_)))
  expect_true(is.na(clean_ref(data)$author[[2]]$literal[[1]]))
})

test_that("compound names in capitals are read as printed", {
  name <- function(given, family, ref) {
    raw <- tibble::tibble(id_doc = 1L, id_ref = "1_1", ref_order = 1L, doc = "a", full_ref = ref,
                          author = list(tibble::tibble(family = family, given = given)))
    clean_ref(raw)$authors
  }
  expect_equal(name("S.A.L.A.-I.-M.A.R.T.I.N.", "X.", "SALA-I-MARTIN X. [1992], Fiscal Federalism"), "SALA-I-MARTIN, X.")
  expect_equal(name("D.E.V.R.O.E.Y.", "M", "DE VROEY M. [2002], La mathematisation"), "DE VROEY, M")
  expect_equal(name("P.O.S.T.E.L.-V.I.N.A.Y.F.", "J.", "POSTEL-VINAY F. J. (2002)"), "POSTEL-VINAY, F. J.")
  expect_equal(name("O.'K.E.E.F.F.E.", "M.", "O'KEEFFE M., (1984)"), "O'KEEFFE, M.")
  expect_equal(name("J.E.A.N.-J.A.C.Q.U.E.S.", "LAFFONT", "LAFFONT, JEAN-JACQUES. 1987"), "LAFFONT, JEAN-JACQUES")
  expect_equal(name("R.L.O.V.I.O.", NA_character_, "T. LEMOLA y R.LOVIO: Possibilities"), "LOVIO, R.")
  expect_equal(name("M.E.S.A.-L.A.G.O.", NA_character_, "MESA-LAGO, cuadro 12"), "MESA-LAGO")
  # Short surnames are not initials
  expect_equal(name("C.H.I.N.G.-T.O.A.L.B.E.R.T.", "MA", "MA, CHING-TO ALBERT. 1994"), "MA, CHING-TO ALBERT")
  # Printed initials stay initials
  expect_equal(name("A.B.M.Z.", "Hoque", "Hoque, A. B. M. Z. (1992)"), "Hoque, A.B.M.Z.")
  expect_equal(name("H.M.S.O.", NA_character_, "H.M.S.O., Evidence No. 55"), "H.M.S.O.")
})

test_that("authors joined by a dash or a word are separated before the parsing", {
  expect_equal(normalise_for_parsing("Faini R. - Galli G. - Rossi F. (1993), Title - A subtitle"), "Faini R. and Galli G. and Rossi F. (1993), Title - A subtitle")
  expect_equal(normalise_for_parsing("J.-J. Carre, P. Dubois et E. Malinvaud, La croissance et la crise"), "J.-J. Carre, P. Dubois and E. Malinvaud, La croissance et la crise")
  expect_equal(normalise_for_parsing("T. Lemola y R. Lovio: Possibilities"), "T. Lemola and R. Lovio: Possibilities")
  # No initials, no series: untouched
  for (x in c("Smith - Jones (1990), Money", "Le travail et la monnaie, Paris", "Smith, J. (1990), Money - A theory, A. Knopf")) expect_equal(normalise_for_parsing(x), x)
  expect_equal(normalise_for_parsing("Alt, J. E., &Lassen, D. D. (2006)"), "Alt, J. E., & Lassen, D. D. (2006)")
  expect_equal(normalise_for_parsing("Kahn, R., 0. J. Blanchard"), "Kahn, R., 0. J. Blanchard")
  expect_equal(normalise_for_parsing("Blanchard, 0. J. (1980)"), "Blanchard, O. J. (1980)")
  # A long list must not take for ever
  long <- paste0(paste(rep("Smith, J. A., Van der Berg-Jones, K. L.", 200), collapse = ", "), " (1990) Title")
  expect_lt(system.time(normalise_for_parsing(long))[["elapsed"]], 2)
})

test_that("a ditto mark glued to what follows is a ditto mark", {
  marks <- c("_____,\"Notes on a Theory,\" 1962", "-\"Law and Finance,\" 1998", "\u2014(1991), Blue Chip Tests", "-(2004), Policy")
  expect_true(all(stringr::str_detect(marks, stringr::regex(ditto_mark_regex, ignore_case = TRUE))))
  expect_match(normalise_for_parsing(marks), "^_\\. ")
  expect_false(stringr::str_detect("-Law and Finance", ditto_mark_regex))
})

test_that("split_page_prefix() separates the volume, issue or year glued before the pages", {
  res <- split_page_prefix(
    pages  = c("35,113-137", "1,27-38", "1971,71-124", "1997 , 189-199", "101,1179-85", "48,119-136", "9, 11-12", "1,113-137", "1,554-1,564", "111, 426", "113-137", "137,113-12", NA),
    volume = c(NA, "44", NA, "10", NA, "48", NA, NA, NA, NA, "35", NA, NA),
    issue  = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
  )
  expect_equal(res$pages, c("113-137", "27-38", "71-124", "189-199", "1179-85", "119-136", "9, 11-12", "1,113-137", "1,554-1,564", "111, 426", "113-137", "113-12", NA))
  expect_equal(res$volume, c("35", "44", NA, "10", "101", "48", NA, NA, NA, NA, "35", "137", NA))
  expect_equal(res$issue, c(NA, "1", rep(NA, 11)))
})

test_that("volumes and issues are separated whatever the label", {
  res <- split_volume_issue(
    c("21, n\u00fam. 2", "29, num. 3", "13, N\u2218 4", "90, n. 357", "47 2", "31(3)", "80, n\u00fam. 2", "n\u00fam. 118", "12-13"),
    c(NA, NA, NA, NA, NA, NA, "5", NA, NA)
  )
  expect_equal(res$volume, c("21", "29", "13", "90", "47", "31", "80, n\u00fam. 2", "n\u00fam. 118", "12-13"))
  expect_equal(res$issue, c("2", "3", "4", "357", "2", "3", "5", NA, NA))
  expect_equal(
    strip_volume_label(c("vol. 4", "voi. 4", "VOI. II", "v. 90, n. 357", "v. s", "n\u00fam. 118", "No. 5", "voice", NA)),
    c("4", "4", "II", "90, n. 357", "v. s", "n\u00fam. 118", "5", "voice", NA)
  )
})

test_that("clean_ref() takes the volume out of the pages", {
  raw <- tibble::tibble(
    id_doc = 1L, doc = "a", ref_order = 1:2, id_ref = c("1", "2"), type = "article-journal",
    full_ref = c("Tintner, G. (1946) Title. Econometrica 14,5-36.", "Allais, M. (1953). Titre. Econometrica, vol. 21, n\u00fam. 2, pp. 269-290.")
  )
  raw$volume <- list(character(0), "21, n\u00fam. 2")
  raw$pages <- list("14,5-36", "269-290")
  cleaned <- clean_ref(raw)
  expect_equal(cleaned$volume, c("14", "21"))
  expect_equal(cleaned$issue, c(NA, "2"))
  expect_equal(cleaned$first_page, c("5", "269"))
})
