#' Clean the references parsed by anystyle
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Turns the raw output of anystyle (from [find_ref_to_df()] or
#' [parse_ref_to_df()] with `clean = FALSE`) into one row per reference with
#' flat columns, and corrects frequent parsing errors with rules checked
#' against references whose fields are known (see Details).
#'
#' @param data A tibble returned by [find_ref_to_df()] or [parse_ref_to_df()]
#'   with `clean = FALSE`.
#'
#' @return A tibble with one row per reference: the identifiers and `full_ref`,
#'   then
#' * `type`: the CSL type guessed by anystyle (`article-journal`, `book`,
#'   `chapter`...), corrected to `report` for report series and `speech` for
#'   speeches;
#' * `author`: a list-column of tibbles, one row per author (`author_order`,
#'   `family`, `given`, `particle`, `suffix`, `literal` for institutions,
#'   `name`); `first_author` (family name of the first author, or the
#'   institution, or the first editor of an edited book without author),
#'   `n_authors`, `authors` (`"Family, Given; Family, Given"`) and `et_al`
#'   (`TRUE` when the list ends with "et al.");
#' * `year` (integer), `year_suffix` (the letter of "1985a"), `date` (the date
#'   as printed);
#' * `title`, `container_title` (journal, book, or report series), `volume`,
#'   `issue`, `number` (of a report: working paper number...), `pages`,
#'   `first_page`, `last_page`, `publisher`, `location`, `edition`, `editors`,
#'   `doi`, `url`: always present, `NA` when anystyle found nothing. Then every
#'   other field found in at least one reference (`isbn`, `note`, `genre`...),
#'   with `-` replaced by `_` in its name. Fields that hold one
#'   value (journal, volume, issue, pages...) keep the first value anystyle
#'   found; the others keep all values, separated by `" | "`;
#' * `other_title`, `other_date`: further titles and dates anystyle found in
#'   the reference (often a sign that it cut a title or merged two fields);
#' * `flag`: the rules that changed something, and the problems met,
#'   separated by `"; "` (`NA` if none), to filter the references to check.
#'
#' The scores of `score = TRUE` are kept (`score`, `score_mean`, `score_title`...). Columns that you added
#' to `data` are kept as they are, before `other_title`, and renamed `raw_<name>` when a column of the result
#' has the same name; list-columns are read as fields of anystyle.
#'
#' @details
#' The rules, and their flag:
#' * **Text fields** are trimmed of the punctuation anystyle leaves around
#'   them (commas, colons, final full stops, unbalanced brackets) and of the
#'   quotation marks around titles; question and exclamation marks are kept.
#' * **Authors.**
#'   - "et al." (`others` in anystyle) becomes `et_al = TRUE`.
#'   - Names written "Family I." without comma ("Brainard W.C., Tobin J.")
#'     are read by anystyle with the initials as family name: they are
#'     swapped (`family_given_swapped`).
#'   - Initials left after a family name with a particle ("van den Brink R") go to the
#'     given name.
#'   - Given names in capitals ("MARTIN, DONALD") are split into initials
#'     ("D.O.N.A.L.D.") by anystyle: they are read back from `full_ref`
#'     (`given_restored`), as are compound surnames in capitals ("SALA-I-MARTIN X.", "DE VROEY M.").
#'   - Institutions taken for persons ("Bank of England" read as given name
#'     "Bank", family name "England") or for titles ("Committee on the Global
#'     Financial System (2012), ...") become a single literal name
#'     (`institutional_author`).
#'   - Ditto marks ("———", `"_."`, `"--"`) stand for the authors of the previous
#'     reference. anystyle resolves long dashes but not single characters:
#'     these are filled from the previous reference of the same document
#'     (`ditto_filled`; `ditto_without_author` when no previous reference
#'     has authors). `"_ and K. Shimomura"` gets the first previous author.
#'   - An edited book without author: the first editor stands for the author
#'     in `first_author` (`editor_as_first_author`).
#' * **Dates.** `year` is the first plausible year (1500 to next year) of the
#'   dates found by anystyle. If there is none, the year in brackets in
#'   `full_ref`, or else the only year `full_ref` holds, is used
#'   (`year_from_full_ref`). anystyle drops the letter of "1985a": it is read
#'   back from `full_ref`. A title made only of that year is dropped.
#' * **Pages.** Dashes are normalised, "pp." removed and the range is split
#'   into `first_page` and `last_page`; abbreviated last pages are expanded
#'   ("1145-64" gives 1145 and 1164, `last_page_expanded`); a volume, an issue
#'   or a year printed before them ("35,113-137", "279 356-360") is separated (`volume_from_pages`); pages glued to the
#'   issue or the volume ("no. 2:1-45") are separated (`pages_from_volume`).
#' * **Volume and issue.** "Vol." and "No." are removed; anystyle's "ue 2"
#'   (from "Issue 2") is repaired; a volume glued to its issue ("47 2",
#'   "11, 2") is split (`volume_issue_split`); a month printed after them is
#'   removed and the numbers are read again in `full_ref` ("35, no. 4
#'   (August)", which anystyle reads as volume 4, issue "August"), or kept as
#'   the issue when there is no issue number (`month_in_volume`); roman
#'   volumes ("LIV") are converted (`volume_from_roman`).
#' * **Grey literature.** References in a report series (working, discussion,
#'   staff, occasional, policy... papers, in several languages) are typed
#'   `report`, with the series in `container_title` and its number in
#'   `number` (`report_series`), also when anystyle took the series for a
#'   genre, a collection or a publisher (`series_to_container`); a bare
#'   "Working Paper" stays a genre. A report signed by an institution, whose title anystyle took for a
#'   journal, gets it back in `title` (`title_from_container`). Speeches, remarks and testimonies are typed
#'   `speech` (`speech`).
#' * **Words after the title.** When the quotation mark that opens the title in `full_ref` is
#'   closed before the end of the title ("Rebalancing', Speech at Thompson Reuters"), or before
#'   "Speech on", "Remarks at"..., the title is cut there. If there is no container and the
#'   rest looks like a book or a journal, it goes to `container_title`, else to `note` (`title_tail_removed`).
#' * **Publisher after a journal.** "European Economic Review, Elsevier" is split between
#'   `container_title` and `publisher`, for publishing houses, university presses and learned
#'   societies (`publisher_from_container`).
#' * **DOI.** Taken from the `doi` field, else from the URL, else from
#'   `full_ref` (`doi_from_full_ref`), without the resolver and the
#'   punctuation glued to it.
#' * **Not references.** Lines without year, author, container, publisher,
#'   DOI or URL, or with the words of a disclaimer ("views expressed",
#'   "corresponding author"), are flagged `not_a_reference` (not removed).
#'   `anystyle_failed`: anystyle could not parse the line, and its fields are empty.
#'   Several values for a one-value field are flagged `several_<field>`.
#'
#' Each rule was written after reading the disagreements between anystyle and
#' the fields of thousands of references indexed by Scopus, and of central
#' bank documents, and kept only if it improved agreement and corrected
#' many more references than it damaged. See the article [How good is the
#' parsing?](https://agoutsmedt.codeberg.page/anystyler/articles/parsing-quality.html)
#' for the measures.
#'
#' @examples
#' # References already parsed by anystyle, recorded with the package
#' raw <- readRDS(system.file("extdata", "example_parsed.rds", package = "anystyleR"))
#' refs <- clean_ref(raw)
#' refs[c("first_author", "year", "title", "flag")]
#' @examplesIf !is.na(anystyleR::anystyle_path())
#' raw <- parse_ref_to_df(
#'   paste(
#'     "MARTIN, DONALD. \"The Economics of Jury Conscription,\"",
#'     "J. Polit. Econ., July/Aug. 1972, 80(4), pp. 680-702."
#'   ),
#'   clean = FALSE
#' )
#' clean_ref(raw)
#' @export
clean_ref <- function(data) {
  check_data_frame(data)
  required <- c("id_doc", "doc", "ref_order", "id_ref", "full_ref")
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "{.arg data} must come from {.fn find_ref_to_df} or {.fn parse_ref_to_df} with {.code clean = FALSE}.",
      "x" = "Missing column{?s}: {.field {missing_cols}}."
    ))
  }
  if ("first_author" %in% names(data)) {
    cli::cli_abort("{.arg data} seems to be cleaned already.")
  }
  # Without rows, the columns are those of a cleaned reference: the code that
  # follows (check_ref(), bind_rows()...) needs no special case.
  if (nrow(data) == 0) {
    # Columns added by the user come back empty, with their type
    own <- data[own_columns(data)]
    one <- tibble::tibble(id_doc = 1L, doc = "", ref_order = 1L, id_ref = "", full_ref = "", type = NA_character_)
    if ("score" %in% names(data)) {
      one$score <- NA_real_
      one$score_mean <- NA_real_
      one$score_labels <- list(NULL)
    }
    return(add_own_columns(clean_ref(one)[0, ], own))
  }
  n <- nrow(data)
  data <- tibble::as_tibble(data)
  flags <- vector("list", n)
  add_flag <- function(flags, which, label) {
    flags[which] <- lapply(flags[which], c, label)
    flags
  }
  get_field <- function(field, empty = character(0)) {
    if (field %in% names(data)) data[[field]] else rep(list(empty), n)
  }

  # Scores of parse_ref_to_df(score = TRUE): put aside, they are not fields
  scores <- data[0]
  if (all(score_columns %in% names(data))) scores <- data[score_columns]
  # So are the columns added by the user, such as the year of the citing document:
  # read as fields, they would be taken for those of the reference
  own <- data[setdiff(own_columns(data), names(scores))]
  data <- data[setdiff(names(data), c(names(scores), names(own)))]

  out <- data[required]
  # A missing reference has empty fields
  data$full_ref <- dplyr::coalesce(as.character(data$full_ref), "")
  out$type <- if ("type" %in% names(data)) data$type else NA_character_
  if ("anystyle_failed" %in% names(data)) {
    flags <- add_flag(flags, data$anystyle_failed, "anystyle_failed")
    data$anystyle_failed <- NULL
  }

  # Authors ------------------------------------------------------------------
  authors <- clean_names(get_field("author", empty_names()), data$full_ref)
  flags <- add_flag(flags, authors$restored, "given_restored")
  flags <- add_flag(flags, authors$swapped, "family_given_swapped")
  flags <- add_flag(flags, authors$institution, "institutional_author")
  ditto <- fill_ditto(authors$names, data$full_ref, data$doc)
  flags <- add_flag(flags, ditto$filled, "ditto_filled")
  flags <- add_flag(flags, ditto$unresolved, "ditto_without_author")
  author_tables <- ditto$names
  out$author <- lapply(author_tables, function(a) a[setdiff(names(a), "display_family")])
  out$first_author <- vapply(author_tables, function(a) if (nrow(a) == 0) NA_character_ else a$display_family[[1]], character(1))
  out$n_authors <- vapply(author_tables, nrow, integer(1))
  out$authors <- vapply(author_tables, format_names, character(1))
  out$et_al <- authors$et_al

  # Dates --------------------------------------------------------------------
  # anystyle writes a separate field `year` when it finds the year among the pages ("29, 3(1985):456-472"). It is
  # read with the dates; as a column of its own it replaced the years of all the references of the call.
  dates <- Map(c, get_field("date"), get_field("year"), USE.NAMES = FALSE)
  out$date <- first_value(dates)
  out$year <- vapply(dates, first_year, integer(1))
  no_year <- is.na(out$year)
  year_ref <- year_in_full_ref(data$full_ref[no_year])
  out$year[no_year] <- year_ref
  flags <- add_flag(flags, which(no_year)[!is.na(year_ref)], "year_from_full_ref")
  out$year_suffix <- year_suffix(data$full_ref, out$year)
  out$other_date <- other_values(dates)

  # Titles -------------------------------------------------------------------
  titles <- tidy_list(get_field("title"))

  # Institutional authors printed before the year ("Committee on the Global
  # Financial System (2012)", "European Commission. 2019."), which anystyle
  # often takes for a title or splits into person names.
  inst <- institution_before_year(data$full_ref)
  # The authors are replaced unless anystyle already found the institution
  # (a literal name).
  use_inst <- !is.na(inst) & vapply(author_tables, function(a) nrow(a) == 0 || all(is.na(a$literal)), logical(1))
  for (i in which(use_inst)) {
    author_tables[[i]] <- tibble::tibble(
      author_order = 1L, family = NA_character_, given = NA_character_, particle = NA_character_,
      suffix = NA_character_, literal = inst[[i]], name = inst[[i]], display_family = inst[[i]]
    )
    # The institution (and its year) taken as the title: dropped, the next
    # title, if any, is the title.
    if (length(titles[[i]]) > 0) {
      rest <- stringr::str_remove(titles[[i]][[1]], stringr::fixed(inst[[i]]))
      rest <- stringr::str_remove(rest, "^[\\s(\\[,.:]*((1[5-9]|20)\\d{2}[a-z]?)?[)\\]\\s,.:]*")
      # NA: a title made of punctuation only, emptied by tidy_text()
      if (is.na(rest) || nchar(rest) == 0) titles[[i]] <- titles[[i]][-1]
    }
  }
  flags <- add_flag(flags, use_inst & !authors$institution, "institutional_author")
  out$author[use_inst] <- lapply(author_tables[use_inst], function(a) a[setdiff(names(a), "display_family")])
  out$first_author[use_inst] <- inst[use_inst]
  out$n_authors[use_inst] <- 1L
  out$authors[use_inst] <- inst[use_inst]

  # A closing quotation mark after a final "s" was kept as a possible
  # possessive ("Investors’"): it is a quotation mark when the title opens
  # with a quotation mark in the reference.
  for (i in which(vapply(titles, function(t) length(t) > 0 && !is.na(t[[1]]) && stringr::str_detect(t[[1]], "s['\u2019]$"), logical(1)))) {
    start <- stringr::str_sub(titles[[i]][[1]], 1, 12)
    if (stringr::str_detect(data$full_ref[[i]], paste0(open_quotes, "\\s*", stringr::str_escape(start)))) {
      titles[[i]][[1]] <- stringr::str_remove(titles[[i]][[1]], "['\u2019]$")
    }
  }
  # A "title" that is only the year of the reference ("2010b") is the date read twice;
  # another year may be a title ("1984", published in 1949).
  titles <- Map(function(t, year) {
    printed <- stringr::str_match(t, "^[(\\[]?((?:1[5-9]|20)\\d{2})[a-z]?[)\\]]?$")[, 2]
    t[!(!is.na(printed) & (is.na(year) | printed == year))]
  }, titles, out$year, USE.NAMES = FALSE)
  # "Zame, W.: Clubs and the market": initials of the last author left in the title
  titles <- lapply(titles, function(t) stringr::str_remove(t, "^(\\p{Lu}\\p{Ll}?\\.[-\\s]?)+:\\s*(?=\\S)"))
  out$title <- close_bracket(first_value(titles), data$full_ref)
  out$other_title <- other_values(titles)

  # Other fields -------------------------------------------------------------
  # Fields that hold one value in a reference keep the first value anystyle
  # found (several values are a sign of a parsing error: flagged); others
  # keep all values, separated by " | ".
  skip <- c(required, "type", "author", "date", "year", "title", "anystyle_failed")
  computed <- setdiff(c(names(out), "editors", "first_page", "last_page", "flag"), "type")
  for (field in setdiff(names(data), skip)) {
    col <- gsub("-", "_", field, fixed = TRUE)
    # A label of a model must never replace a column computed here for all the references
    if (col %in% computed) col <- paste0("raw_", col)
    values <- data[[field]]
    if (field %in% name_fields) {
      names_field <- clean_names(values, data$full_ref)
      out[[paste0(col, "s")]] <- vapply(names_field$names, format_names, character(1))
      if (field == "editor") {
        first_editor <- vapply(names_field$names, function(a) if (nrow(a) == 0) NA_character_ else a$display_family[[1]], character(1))
      }
      next
    }
    values <- if (field %in% c("url", "doi")) lapply(values, stringr::str_squish) else tidy_list(values)
    if (field %in% single_value_fields) {
      out[[col]] <- first_value(values)
      several <- lengths(lapply(values, function(v) unique(v[!is.na(v)]))) > 1
      flags <- add_flag(flags, several, paste0("several_", col))
    } else {
      out[[col]] <- collapse_values(values)
    }
  }

  # Words left after the title: "Rebalancing’, Speech at Thompson Reuters" ------------
  if (!"container_title" %in% names(out)) out$container_title <- NA_character_
  tails <- split_title_tail(out$title, data$full_ref)
  cut <- !is.na(tails$tail)
  out$title[cut] <- tails$title[cut]
  # What follows the title is the book ("in The changing shape...") or the journal when there is no container;
  # types of document, events and institutions are kept in the note, so that nothing is lost.
  to_container <- cut & is.na(out$container_title) & (stringr::str_detect(tails$tail, "^(in|dans|en):?\\s+\\p{Lu}") |
    (stringr::str_detect(tails$tail, "^\\p{Lu}") & !stringr::str_detect(tails$tail, stringr::regex(not_container_regex, ignore_case = TRUE)))) %in% TRUE
  out$container_title[to_container] <- stringr::str_remove(tails$tail[to_container], "^(in|dans|en):?\\s+")
  to_note <- cut & !to_container
  if (any(to_note)) {
    if (!"note" %in% names(out)) out$note <- NA_character_
    out$note[to_note] <- ifelse(is.na(out$note[to_note]), tails$tail[to_note], paste(tails$tail[to_note], out$note[to_note], sep = " | "))
  }
  flags <- add_flag(flags, cut, "title_tail_removed")

  # A report without quotation marks ("ECB, 2020. Financial Stability Review, November."), read as a journal: an institution
  # that signs a "journal" without any title is the author of that report.
  report <- is.na(out$title) & !is.na(out$container_title) & !is.na(out$year) &
    vapply(out$author, function(a) nrow(a) > 0 && !is.na(a$literal[[1]]) && !grepl("[_:\"\u201C\u201D]", a$literal[[1]]), logical(1))
  out$title[report] <- out$container_title[report]
  out$container_title[report] <- NA_character_
  flags <- add_flag(flags, report, "title_from_container")

  # The label of the volume left after the journal: "Zeitschrift f\u00fcr Physik, Bd"
  out$container_title <- stringr::str_remove(out$container_title, stringr::regex(",\\s*(bd|band|nr|nos?|vols?|volume|tome|heft|issue)\\.?$", ignore_case = TRUE))

  # Publisher printed after the journal: "European Economic Review, Elsevier" -------------
  journal <- stringr::str_match(out$container_title, journal_publisher_regex)
  # "Proceedings of the Social Statistics Section, American Statistical Association": the society is part of the name
  with_publisher <- !is.na(journal[, 1]) & !stringr::str_detect(journal[, 2], stringr::regex("^(the )?(papers and )?proceedings\\b", ignore_case = TRUE)) %in% TRUE
  if (any(with_publisher)) {
    out$container_title[with_publisher] <- journal[with_publisher, 2]
    if (!"publisher" %in% names(out)) out$publisher <- NA_character_
    empty <- with_publisher & is.na(out$publisher)
    out$publisher[empty] <- journal[empty, 3]
  }
  flags <- add_flag(flags, with_publisher, "publisher_from_container")

  # Edited books without author: the first editor stands for the author in
  # `first_author` (as in citation indexes), the `author` table stays empty.
  if (exists("first_editor", inherits = FALSE)) {
    use_editor <- is.na(out$first_author) & !is.na(first_editor)
    out$first_author[use_editor] <- first_editor[use_editor]
    flags <- add_flag(flags, use_editor, "editor_as_first_author")
  }

  # Pages ---------------------------------------------------------------------
  if (!"pages" %in% names(out)) out$pages <- NA_character_
  # Pages glued to the issue or the volume: "54, no. 2:1-45" gives issue "2:1-45"
  for (col in intersect(c("issue", "volume"), names(out))) {
    glued <- stringr::str_match(out[[col]], "^(.*\\d\\)?)\\s*:\\s*(\\p{L}?\\d+\\s*[-\u2010-\u2015\u2212]+\\s*\\p{L}?\\d+)\\W*$")
    with_pages <- !is.na(glued[, 1]) & is.na(out$pages)
    out[[col]][with_pages] <- glued[with_pages, 2]
    out$pages[with_pages] <- glued[with_pages, 3]
    flags <- add_flag(flags, with_pages, "pages_from_volume")
  }
  pages <- clean_pages(out$pages)
  # The volume glued before the pages: "Econometrica 35,113-137"
  for (col in c("volume", "issue")) if (!col %in% names(out)) out[[col]] <- NA_character_
  prefix <- split_page_prefix(pages$pages, out$volume, out$issue)
  if (any(prefix$changed)) {
    out$volume <- prefix$volume
    out$issue <- prefix$issue
    pages <- clean_pages(prefix$pages)
    flags <- add_flag(flags, prefix$changed, "volume_from_pages")
  }
  out$pages <- pages$pages
  out$first_page <- pages$first_page
  out$last_page <- pages$last_page
  flags <- add_flag(flags, pages$expanded, "last_page_expanded")

  # Volume and issue ------------------------------------------------------------
  for (col in intersect(c("volume", "issue"), names(out))) {
    out[[col]] <- strip_volume_label(out[[col]])
  }
  if ("issue" %in% names(out)) {
    # anystyle strips "Iss" from "Issue 2", leaving "ue 2".
    out$issue <- stringr::str_remove(out$issue, "^ue\\s+")
  }
  if ("volume" %in% names(out)) {
    if (!"issue" %in% names(out)) out$issue <- NA_character_
    # A month or a season printed with them ("35, no. 4 (August)").
    months <- split_month(out$volume, out$issue, data$full_ref)
    out$volume <- months$volume
    out$issue <- months$issue
    flags <- add_flag(flags, months$changed, "month_in_volume")
    # Volume and issue glued together ("47 2", "11, 2", "31(3)", "69, number 5",
    # "21, num. 2").
    glued <- split_volume_issue(out$volume, out$issue)
    split_it <- glued$changed
    out$volume <- glued$volume
    out$issue <- glued$issue
    flags <- add_flag(flags, split_it, "volume_issue_split")
    # Volumes in roman numerals ("LIV") are converted: matching needs numbers.
    roman <- !is.na(out$volume) & stringr::str_detect(out$volume, "^[IVXLC]+$")
    arabic <- suppressWarnings(as.integer(utils::as.roman(out$volume[roman])))
    ok <- !is.na(arabic)
    out$volume[roman][ok] <- as.character(arabic[ok])
    flags <- add_flag(flags, which(roman)[ok], "volume_from_roman")
  }

  # Grey literature -------------------------------------------------------------
  # Working papers and other report series: anystyle often types them as
  # journal articles (series in `container_title`, number in `issue`).
  # The series is looked for in the container, or, without container, in the first
  # other field that names one ("BIS Working Papers" tagged as genre).
  is_series <- function(x) stringr::str_detect(x, stringr::regex(report_series_regex, ignore_case = TRUE)) %in% TRUE
  if (!"container_title" %in% names(out)) out$container_title <- NA_character_
  series_text <- out$container_title
  series_from <- rep(NA_character_, n)
  for (col in intersect(c("collection_title", "genre", "publisher"), names(out))) {
    use <- is.na(series_text) & is_series(out[[col]])
    series_text[use] <- out[[col]][use]
    series_from[use] <- col
  }
  is_report <- !is.na(series_text) &
    stringr::str_detect(series_text, stringr::regex(report_series_regex, ignore_case = TRUE)) &
    !out$type %in% c("thesis", "chapter")
  # A volume and pages make a journal article ("Oxford Economic Papers", 44,
  # 433-565), whatever its name.
  if ("volume" %in% names(out)) is_report <- is_report & !(!is.na(out$volume) & !is.na(out$first_page))
  is_report[is.na(is_report)] <- FALSE
  if (!"number" %in% names(out)) out$number <- NA_character_
  if (!"issue" %in% names(out)) out$issue <- NA_character_
  number_ref <- stringr::str_match(
    # "no 2005\u201317": the number would be cut at a typographic dash
    stringr::str_replace_all(data$full_ref, "[\u2010-\u2015\u2212]", "-"),
    stringr::regex("(?:paper|report|note|series|papers|studies|brief)s?\\s*[,.]?\\s*(no\\.?|n[o\u00B0\u00BA]\\.?|number|nr\\.?|#)?\\s*((?:[A-Z]{1,4}[/-]?)?\\d[\\w/.\\-]*\\w|\\d)", ignore_case = TRUE)
  )
  # "Working Paper, 2019": the year, unless a label says that it is a number
  number_ref <- ifelse(is.na(number_ref[, 2]) & (number_ref[, 3] == as.character(out$year)) %in% TRUE, NA_character_, number_ref[, 3])
  new_number <- is_report & is.na(out$number)
  out$number[new_number] <- dplyr::coalesce(number_ref[new_number], out$issue[new_number])
  out$issue[is_report & (out$issue == out$number) %in% TRUE] <- NA_character_
  moved_issue <- is_report & !is.na(out$issue) & !is.na(out$number) & stringr::str_detect(out$number, stringr::fixed(out$issue))
  out$issue[moved_issue] <- NA_character_
  if ("volume" %in% names(out)) {
    in_number <- is_report & !is.na(out$volume) & !is.na(out$number) &
      stringr::str_detect(out$number, paste0("(^|\\D)", stringr::str_replace_all(out$volume, "\\W", "\\\\$0"), "(\\D|$)"))
    out$volume[in_number] <- NA_character_
  }
  # "Working Paper 95-27", also read as pages 95 to 27
  not_pages <- is_report & (out$pages == out$number) %in% TRUE
  out[not_pages, c("pages", "first_page", "last_page")] <- NA_character_
  flags[not_pages] <- lapply(flags[not_pages], setdiff, "last_page_expanded")
  # A named series found elsewhere goes to `container_title`; a bare "Working Paper" is
  # only a genre, and "NBER" alone only a publisher.
  bare_genre <- stringr::str_detect(series_text, stringr::regex("^\\W*(nber|cepr)\\W*$|^\\W*(working|discussion|research|occasional|technical|consultation|staff|policy|background|country) (paper|report|note)\\W*([\\d/.\\-]+\\W*)?$", ignore_case = TRUE))
  # Without title, the "series" may be the title itself ("Financial Stability Report").
  move_series <- is_report & !is.na(series_from) & !(bare_genre %in% TRUE) & !is.na(out$title)
  out$container_title[move_series] <- stringr::str_remove(
    series_text[move_series],
    stringr::regex("[,.\\s]*(forthcoming|mimeo)\\W*$", ignore_case = TRUE)
  )
  if ("publisher" %in% names(out)) {
    out$publisher[move_series & series_from %in% "publisher"] <- NA_character_
  }
  flags <- add_flag(flags, move_series, "series_to_container")
  out$container_title[is_report] <- stringr::str_remove(
    out$container_title[is_report],
    stringr::regex("[,\\s]*(no\\.?|n[o\u00B0\u00BA]\\.?|number|nr\\.?)?\\s*[\\d/\\-]*$", ignore_case = TRUE)
  )
  out$type[is_report] <- "report"
  flags <- add_flag(flags, is_report, "report_series")

  # Speeches, remarks and testimonies (central bankers' speeches...).
  ref_no_url <- stringr::str_remove_all(data$full_ref, "(https?://|www\\.)\\S+")
  is_speech <- stringr::str_detect(ref_no_url, stringr::regex(speech_regex, ignore_case = TRUE)) &
    !stringr::str_detect(dplyr::coalesce(out$title, ""), stringr::regex(speech_regex, ignore_case = TRUE)) &
    !is_report &
    # An article of "IEEE Transactions on Acoustics, Speech, and Signal Processing"
    !(stringr::str_detect(dplyr::coalesce(out$container_title, ""), stringr::regex(speech_regex, ignore_case = TRUE)) &
      !is.na(out$volume) & !is.na(out$first_page))
  out$type[is_speech] <- "speech"
  flags <- add_flag(flags, is_speech, "speech")

  # Scores by field, from the labels each field comes from.
  if (ncol(scores) > 0) {
    out$score <- scores$score
    out$score_mean <- scores$score_mean
    from <- lapply(score_fields, function(labels) lowest_score(scores$score_labels, labels))
    # A series found in another field has the score of that field
    for (col in unique(stats::na.omit(series_from[move_series]))) {
      moved <- move_series & series_from %in% col
      from$container_title[moved] <- lowest_score(scores$score_labels[moved], gsub("_", "-", col, fixed = TRUE))
    }
    for (field in names(from)) out[[paste0("score_", field)]] <- from[[field]]
  }

  # DOI -------------------------------------------------------------------------
  doi <- extract_doi(if ("doi" %in% names(out)) out$doi else rep(NA_character_, n))
  doi_url <- extract_doi(if ("url" %in% names(out)) out$url else rep(NA_character_, n))
  doi_ref <- extract_doi(data$full_ref)
  from_url <- is.na(doi) & !is.na(doi_url)
  doi[from_url] <- doi_url[from_url]
  from_ref <- is.na(doi) & !is.na(doi_ref)
  doi[from_ref] <- doi_ref[from_ref]
  flags <- add_flag(flags, from_ref, "doi_from_full_ref")
  out$doi <- doi
  if ("url" %in% names(out)) out$url <- stringr::str_remove(out$url, "[.,;]+$")

  # Lines that are probably not references (disclaimers, contact details,
  # sentences of notes): no year and nothing else that a reference has, or the
  # words of a disclaimer.
  publisher_col <- if ("publisher" %in% names(out)) out$publisher else NA_character_
  url_col <- if ("url" %in% names(out)) out$url else NA_character_
  bare <- is.na(out$year) & is.na(out$first_author) & is.na(out$container_title) &
    is.na(publisher_col) & is.na(out$doi) & is.na(url_col)
  disclaimer <- stringr::str_detect(data$full_ref, stringr::regex(not_reference_regex, ignore_case = TRUE))
  flags <- add_flag(flags, bare | disclaimer, "not_a_reference")

  # The documented columns are always there, empty when no reference has the field:
  # results can be bound together, and code does not depend on the references.
  for (col in setdiff(c("volume", "publisher", "location", "edition", "editors", "url"), names(out))) {
    out[[col]] <- NA_character_
  }

  # Order of columns ---------------------------------------------------------
  out$flag <- vapply(flags, function(f) if (length(f) == 0) NA_character_ else paste(unique(f), collapse = "; "), character(1))
  front <- c(required, "type", "author", "first_author", "n_authors", "authors", "et_al",
             "year", "year_suffix", "date", "title", "container_title", "volume", "issue",
             "number", "pages", "first_page", "last_page", "publisher", "location", "edition", "editors",
             "doi", "url")
  back <- c("other_title", "other_date", "flag")
  front <- intersect(front, names(out))
  add_own_columns(out[c(front, setdiff(names(out), c(front, back)), back)], own)
}

score_columns <- c("score", "score_mean", "score_labels")

# The columns of raw references that anystyle did not give: its fields are list-columns.
own_columns <- function(data) {
  is_field <- vapply(data, is.list, logical(1))
  setdiff(names(data)[!is_field], c("id_doc", "doc", "ref_order", "id_ref", "full_ref", "type", "anystyle_failed", score_columns[score_columns %in% names(data) & all(score_columns %in% names(data))]))
}

# They are put back unchanged before `other_title`, as `raw_<name>` when a column of the results has their name.
add_own_columns <- function(out, own) {
  if (ncol(own) == 0) return(out)
  taken <- names(own) %in% names(out)
  names(own)[taken] <- paste0("raw_", names(own)[taken])
  back <- c("other_title", "other_date", "flag")
  dplyr::bind_cols(out[setdiff(names(out), back)], tibble::as_tibble(own), out[back])
}

single_value_fields <- c("container-title", "collection-title", "volume", "issue", "pages",
                         "edition", "doi", "url", "isbn", "citation-number", "genre", "medium")

#: Text --------------------------------------------------------------------------

open_quotes <- "[\"\u201C\u201E\u00AB\u2018'\u2039\u201A]"
close_quotes <- "[\"\u201D\u00BB\u2019'\u203A\u201C]"

#' Tidy a text field (internal)
#'
#' Squishes spaces, removes the punctuation anystyle leaves at the edges of a
#' field, the quotation marks around it and unbalanced brackets. Keeps `?`,
#' `!`, and the full stop of a final initial or abbreviation is dropped like
#' any final full stop (fields are compared after normalisation anyway).
#' @noRd
tidy_text <- function(x) {
  if (length(x) == 0) return(x)
  x <- stringr::str_squish(x)
  x <- stringr::str_remove(x, "^[\\s,.;:/\\-\u2013\u2014]+")
  x <- stringr::str_remove(x, "[\\s,.;:/\\-\u2013\u2014]+$")
  # Quotation marks: an opening mark at the start; a closing mark at the end,
  # unless it is an apostrophe of a plural possessive ("Investors'").
  opened <- stringr::str_detect(x, paste0("^", open_quotes))
  x <- stringr::str_remove(x, paste0("^", open_quotes, "+\\s*"))
  closing <- stringr::str_detect(x, paste0(close_quotes, "$")) &
    (opened | !stringr::str_detect(x, "s['\u2019]$"))
  x[closing] <- stringr::str_remove(x[closing], paste0("\\s*", close_quotes, "+$"))
  x <- stringr::str_remove(x, "[\\s,.;:]+$")
  # Unbalanced brackets at the edges.
  x <- strip_unbalanced(x, "(", ")")
  x <- strip_unbalanced(x, "[", "]")
  x <- stringr::str_squish(x)
  x[x == ""] <- NA_character_
  x
}

# tidy_text() on every element of a list, in one call: much faster than one call per reference
tidy_list <- function(values) {
  sizes <- lengths(values)
  tidied <- tidy_text(as.character(unlist(values, use.names = FALSE)))
  unname(split(tidied, factor(rep(seq_along(values), sizes), levels = seq_along(values))))
}

# "Coronavirus disease 2019 (COVID-19": the closing bracket is put back when it follows in the reference
close_bracket <- function(x, full_ref) {
  open <- !is.na(x) & stringr::str_count(x, stringr::fixed("(")) == stringr::str_count(x, stringr::fixed(")")) + 1L
  open[open] <- stringr::str_detect(full_ref[open], stringr::fixed(paste0(x[open], ")")))
  x[open] <- paste0(x[open], ")")
  x
}

strip_unbalanced <- function(x, open, close) {
  n_open <- stringr::str_count(x, stringr::fixed(open))
  n_close <- stringr::str_count(x, stringr::fixed(close))
  lead <- !is.na(x) & n_open > n_close & startsWith(x, open)
  x[lead] <- substring(x[lead], 2)
  trail <- !is.na(x) & n_close > n_open & endsWith(x, close)
  x[trail] <- substring(x[trail], 1, nchar(x[trail]) - 1)
  x
}

#' Separate a title from the words that follow it (internal)
#'
#' The parser sometimes leaves the event, the book or the type of document in the title
#' ("Rebalancing\u2019, Speech at Thompson Reuters"). The title is cut where the quotation mark that
#' opens it in the reference is closed, or, without quotation marks, before "Speech on", "Remarks at"...
#'
#' @details Quotation marks inside a title are frequent ("the \u2018Euro Effect\u2019 on trade", "banks\u2019 dollar
#'   funding"), so the title is cut only if (1) the same kind of mark opens it in the reference, (2) it holds
#'   no other mark of that kind, except possessives, and (3) no closing mark follows it in the reference,
#'   which would mean that the inner mark is a quotation. A single mark, which can be an apostrophe, must also
#'   be followed by a comma, a full stop or "in".
#' @return A list: `title` and `tail` (`NA` when nothing is cut).
#' @noRd
split_title_tail <- function(title, full_ref) {
  tail <- rep(NA_character_, length(title))
  spoken <- stringr::str_match(title, "^(.{10,}?)[.,;]\\s+((?:Speech|Remarks|Keynote (?:speech|address)|Lecture|Address)\\s+(?:on|at|by|to|delivered|given|presented|before)\\b.*)$")
  ok <- !is.na(spoken[, 1])
  title[ok] <- spoken[ok, 2]
  tail[ok] <- spoken[ok, 3]
  for (i in which(stringr::str_detect(title, "[\"\u201C\u201D\u00BB\u2019'][,.;]?\\s+\\S") %in% TRUE)) {
    text <- stringr::str_squish(normalise_for_parsing(full_ref[[i]]))
    at <- regexpr(title[[i]], text, fixed = TRUE)
    if (at < 2) next
    opening <- stringr::str_sub(stringr::str_trim(substr(text, 1, at - 1)), -1)
    after <- substring(text, at + nchar(title[[i]]))
    double <- opening %in% c("\"", "\u201C", "\u201E", "\u00AB")
    single <- opening %in% c("'", "\u2018")
    if (!double && !single) next
    marks <- if (double) "[\"\u201C\u201D\u201E\u00AB\u00BB]" else "['\u2018\u2019]"
    if (stringr::str_detect(after, paste0("^[,.;?!]?\\s*", marks))) next
    pattern <- if (double) {
      paste0("^([^\"\u201C\u201D\u201E\u00AB\u00BB]{10,})", marks, "[,.;:]?\\s+([^\"\u201C\u201D\u201E\u00AB\u00BB]*)$")
    } else {
      "^([^\u2018]{10,}?)['\u2019](?:[,.;]\\s+|\\s+(?=(?:in|dans|en) \\p{Lu}))([^\u2018]*)$"
    }
    cut <- stringr::str_match(title[[i]], pattern)
    # "households', firms' and banks' expectations": a list of possessives. "\"Weekend effect\" on stroke
    # mortality": without any punctuation, the title goes on after the quotation
    goes_on <- single || !stringr::str_detect(title[[i]], paste0("[,.;:?!]\\s*", marks, "\\s+\\p{Ll}|", marks, "[,.;:]\\s+\\p{Ll}"))
    if (is.na(cut[1]) || (goes_on && stringr::str_detect(cut[3], "^\\p{Ll}") && !stringr::str_detect(cut[3], "^(in|dans|en|speech|remarks|mimeo|paper|report|address|lecture|presentation|available)\\b"))) next
    if (nchar(cut[3]) < 3) next
    title[[i]] <- cut[2]
    tail[[i]] <- if (is.na(tail[[i]])) cut[3] else paste(cut[3], tail[[i]])
  }
  list(title = vapply(title, function(t) if (is.na(t)) t else tidy_text(t), character(1), USE.NAMES = FALSE), tail = tail)
}

# Words that show that what follows a title is neither a book nor a journal
not_container_regex <- paste0(
  "^(speech|remarks|keynote|lecture|address|testimony|presentation|presented|paper|report|interim|final|special|",
  "mimeo|unpublished|manuscript|ph\\.?d|thesis|dissertation|chapter|available|forthcoming|working paper)\\b|",
  "^[^,]*\\b(bank|banque|university|institute|ministry|centre|center|fund|commission|authority)\\b[^,]*$"
)

# Publisher after a comma at the end of a container: publishing houses, university presses and learned
# societies. Not banks: "Economic Review, Federal Reserve Bank of Kansas City" needs its bank.
journal_publisher_regex <- paste0(
  "^(.{3,}?),\\s+((?:The )?(?:Elsevier|Emerald(?: Group)?(?: Publishing)?|Springer(?:[- ]Verlag)?|(?:John )?Wiley(?:[- ]Blackwell| (?:&|and) Sons)?|",
  "(?:Basil )?Blackwell(?: Publishing)?|Taylor (?:&|and) Francis(?: Journals)?|Routledge|Palgrave(?: Macmillan)?|Sage(?: Publications)?|SAGE(?: Publications)?|",
  "RAND Corporation|Bank for International Settlements|",
  "\\p{Lu}[\\p{L} ]* (?:University Press|Press)|University of [\\p{L} ]+ Press|",
  "(?:\\p{Lu}[\\p{L}]* ){1,4}(?:Association|Society)(?: International)?))$"
)

first_value <- function(values) {
  vapply(values, function(v) {
    v <- v[!is.na(v)]
    if (length(v) == 0) NA_character_ else v[[1]]
  }, character(1))
}

other_values <- function(values) {
  vapply(values, function(v) {
    v <- v[!is.na(v)]
    if (length(v) < 2) NA_character_ else paste(v[-1], collapse = " | ")
  }, character(1))
}

collapse_values <- function(values) {
  vapply(values, function(v) {
    v <- v[!is.na(v) & v != ""]
    if (length(v) == 0) NA_character_ else paste(unique(v), collapse = " | ")
  }, character(1))
}

#: Authors -------------------------------------------------------------------------

initials_regex <- "^(\\p{Lu}\\.?\\s?-?\\s?){1,4}$"

# Words that open a citation in a note
before_names_regex <- "(?:[Ss]ee(?: also)?|[Cc]f\\.?|[Qq]uoted in|[Cc]ited in)(?:\\s+|$)"

#' Clean the name tables of all references at once (internal)
#'
#' One long table of names, so that every rule is vectorised:
#' 1. `others` (et al.) rows are dropped and turned into `et_al`;
#' 2. given names in capitals that anystyle split into initials
#'    ("D.O.N.A.L.D.") are restored when the word is in `full_ref`;
#' 3. names whose family part is only initials while the given part holds a
#'    word ("Brainard W.C." parsed as family "W.C.", given "Brainard") are
#'    swapped: the first word of the given part becomes the family name.
#' @return A list: `names` (list of tibbles), `et_al`, `restored`, `swapped`
#'   (logical vectors, one element per reference).
#' @noRd
clean_names <- function(tables, full_ref) {
  n <- length(tables)
  sizes <- vapply(tables, function(t) if (is.null(t)) 0L else nrow(t), integer(1))
  long <- dplyr::bind_rows(tables)
  for (part in c("family", "given", "particle", "suffix", "literal", "others")) {
    if (!part %in% names(long)) long[[part]] <- rep(NA_character_, nrow(long))
  }
  long$row <- rep(seq_len(n), sizes)

  # Ditto marks read as names ("_." as a literal) are not names.
  is_ditto <- stringr::str_detect(dplyr::coalesce(long$literal, long$family, ""), "^[\\p{Pd}_\u2015\u2500.,:\"\u201C\u2018'\u00AB(\\[\\s]+$") &
    is.na(long$given)
  long <- long[!is_ditto, ]
  is_other <- !is.na(long$others) & long$others == "TRUE"
  et_al <- seq_len(n) %in% long$row[is_other]
  long <- long[!is_other, ]

  # Words before the names: "See Kotler", "ed. David V. Glass"; a year is not a name
  first_name <- !duplicated(long$row)
  opened <- first_name & stringr::str_detect(full_ref[long$row], paste0("^\\W*", before_names_regex))
  for (part in c("given", "family", "literal")) {
    long[[part]][opened] <- stringr::str_remove(long[[part]][opened], paste0("^", before_names_regex))
    long[[part]] <- stringr::str_remove(long[[part]], "^(?:eds?\\.(?:\\s+by\\b)?|edited by)(?:\\s+|$)")
    long[[part]][long[[part]] %in% ""] <- NA_character_
  }
  words <- stringr::str_squish(paste(dplyr::coalesce(long$given, ""), dplyr::coalesce(long$particle, ""), dplyr::coalesce(long$family, ""), dplyr::coalesce(long$literal, "")))
  long <- long[!stringr::str_detect(words, "^\\W*(?:1[5-9]|20)\\d{2}[a-z]?\\W*$"), ]

  # Given names in capitals split into initials.
  restored <- rep(FALSE, n)
  mangled <- which(!is.na(long$given) & stringr::str_detect(long$given, "^(\\p{Lu}\\.){3,}$"))
  if (length(mangled) > 0) {
    word <- gsub(".", "", long$given[mangled], fixed = TRUE)
    found <- stringr::str_detect(full_ref[long$row[mangled]], paste0("\\b", word, "\\b"))
    # As printed: "DONALD" stays in capitals like "MARTIN".
    long$given[mangled[found]] <- word[found]
    restored[unique(long$row[mangled[found]])] <- TRUE
    # "COWELL R. G.", read as given "C.O.W.E.L.L.R." and family "G.": the last letters are
    # initials when the reference has the word, a space and them.
    capitals <- rep(FALSE, nrow(long))
    capitals[mangled[found]] <- TRUE
    for (i in which(!found)) {
      for (k in seq_len(min(2, nchar(word[i]) - 2))) {
        surname <- substr(word[i], 1, nchar(word[i]) - k)
        letters_left <- strsplit(substring(word[i], nchar(word[i]) - k + 1), "")[[1]]
        if (stringr::str_detect(full_ref[long$row[mangled[i]]], paste0("\\b", surname, " ", paste0(letters_left, "\\.?", collapse = "[-\\s]?"), "(?!\\p{L})"))) {
          long$given[mangled[i]] <- paste(surname, paste0(letters_left, ".", collapse = " "))
          capitals[mangled[i]] <- TRUE
          restored[long$row[mangled[i]]] <- TRUE
          break
        }
      }
    }
  } else {
    capitals <- rep(FALSE, nrow(long))
  }
  # Compound names in capitals, which the rule above does not find: "SALA-I-MARTIN X." gives the given name
  # "S.A.L.A.-I.-M.A.R.T.I.N." and the family name "X.", "DE VROEY M." the given name "D.E.V.R.O.E.Y.".
  spelled <- which(!is.na(long$given) & stringr::str_detect(long$given, "^(\\p{Lu}\\.['\u2019-]*){4,}$"))
  for (i in spelled) {
    printed <- printed_capitals(long$given[i], full_ref[long$row[i]])
    if (is.na(printed)) next
    # Initials are single letters: two capitals together ("MA, CHING-TO ALBERT", "BACH") are a surname
    initials <- "\\p{Lu}\\.?(?:[\\s-]\\p{Lu}\\.?|(?<=\\.)\\p{Lu}\\.?)*"
    if (is.na(long$family[i]) || stringr::str_detect(stringr::str_squish(long$family[i]), paste0("^", initials, "$"))) {
      # The surname, with initials after it or before it ("R.LOVIO")
      parts <- stringr::str_match(printed, paste0("^(.*?\\p{Lu}{2})\\s(", initials, ")$"))
      if (is.na(parts[1])) parts <- stringr::str_match(printed, "^((?:\\p{Lu}\\.[\\s-]?)+)(\\p{Lu}{2}.*)$")[, c(1, 3, 2), drop = FALSE]
      surname <- if (is.na(parts[1])) printed else parts[2]
      given <- stringr::str_squish(paste(dplyr::coalesce(parts[3], ""), dplyr::coalesce(long$family[i], "")))
      long$family[i] <- surname
      long$given[i] <- if (given == "") NA_character_ else given
    } else {
      long$given[i] <- printed
    }
    restored[long$row[i]] <- TRUE
  }

  # An acronym alone ("ECB", "IOSCO", split by anystyle into a given name
  # without family name) is an institution.
  acronym <- is.na(long$family) & is.na(long$literal) & !is.na(long$given) &
    stringr::str_detect(dplyr::coalesce(long$given, ""), "^\\p{Lu}{2,8}$")
  long$literal[acronym] <- long$given[acronym]
  long$given[acronym] <- NA_character_
  acronym_rows <- unique(long$row[acronym])
  # Another word alone ("Andersen (1970)", "Blackrock (2020)") is the family name, or `first_author` stays empty.
  alone <- is.na(long$family) & is.na(long$literal) & stringr::str_detect(dplyr::coalesce(long$given, ""), "^\\p{Lu}[\\p{L}'\u2019-]*\\p{Ll}[\\p{L}'\u2019-]*$|^\\p{Lu}{9,}$")
  long$family[alone] <- long$given[alone]
  long$given[alone] <- NA_character_

  # Initials in the family part, surname in the given part.
  swapped <- rep(FALSE, n)
  fam <- stringr::str_squish(long$family)
  giv <- stringr::str_squish(long$given)
  swap <- which(
    !is.na(fam) & !is.na(giv) &
      stringr::str_detect(fam, initials_regex) &
      (stringr::str_detect(giv, "^\\p{Lu}[\\p{Ll}'\u2019\\-]+") | capitals)
  )
  # "FAMA, EUGENE F.", "LI, Wei": two to four capitals before a comma and a name are a short surname, not initials
  short_surname <- stringr::str_detect(fam[swap], "^\\p{Lu}{2,4}$")
  short_surname[short_surname] <- stringr::str_detect(
    full_ref[long$row[swap[short_surname]]],
    paste0("(?:^\\W*|[;,&\\]]\\s?|\\b(?:and|y|et|und)\\s)", fam[swap[short_surname]], ",\\s\\p{Lu}\\p{L}")
  )
  swap <- swap[!short_surname]
  if (length(swap) > 0) {
    first_word <- stringr::str_extract(giv[swap], "^\\S+")
    rest <- stringr::str_squish(stringr::str_remove(giv[swap], "^\\S+"))
    long$family[swap] <- first_word
    long$given[swap] <- stringr::str_squish(paste(rest, fam[swap]))
    swapped[unique(long$row[swap])] <- TRUE
  }

  # "van den Brink R": initials without full stop left at the end of the family name
  trailing <- which(is.na(long$given) & is.na(long$literal) &
    stringr::str_detect(dplyr::coalesce(long$family, ""), "\\p{Ll} \\p{Lu}{1,3}$"))
  if (length(trailing) > 0) {
    long$given[trailing] <- stringr::str_extract(long$family[trailing], "\\p{Lu}{1,3}$")
    long$family[trailing] <- stringr::str_remove(long$family[trailing], " \\p{Lu}{1,3}$")
  }

  # Institutions split as person names ("Bank of England" -> given "Bank",
  # particle "of", family "England"): when the parts, in the order of a
  # person's name, are printed as such in the reference and hold a word of an
  # institution, the name becomes a literal.
  institution <- rep(FALSE, n)
  as_printed <- stringr::str_squish(paste(
    dplyr::coalesce(long$given, ""), dplyr::coalesce(long$particle, ""), dplyr::coalesce(long$family, "")
  ))
  # "U.S. Department of the Treasury": these letters are not initials
  as_printed <- stringr::str_replace(as_printed, "\\bU\\.\\s?([KS])\\.\\s*(?=\\p{Lu}\\p{Ll})", "U.\\1. ")
  candidate <- which(
    is.na(long$literal) & stringr::str_count(as_printed, "\\S+") >= 2 &
      # "_____. The Great Recession: Market Failure ... Cambridge University Press" is a ditto mark and its title
      !stringr::str_detect(as_printed, "[_:?]|^\\p{Pd}") &
      !stringr::str_detect(stringr::str_remove(as_printed, "\\bU\\.[KS]\\. "), "\\b\\p{Lu}\\.") &
      stringr::str_detect(as_printed, stringr::regex(paste0(institution_regex, "|", institution_weak_regex), ignore_case = TRUE))
  )
  if (length(candidate) > 0) {
    no_space <- function(x) stringr::str_remove_all(x, "\\s")
    printed <- stringr::str_detect(no_space(full_ref[long$row[candidate]]), stringr::fixed(no_space(as_printed[candidate])))
    candidate <- candidate[!is.na(printed) & printed]
    long$literal[candidate] <- as_printed[candidate]
    long$family[candidate] <- NA_character_
    long$given[candidate] <- NA_character_
    long$particle[candidate] <- NA_character_
    institution[unique(long$row[candidate])] <- TRUE
  }
  institution[acronym_rows] <- TRUE

  long <- tibble::tibble(
    row = long$row,
    family = tidy_name(long$family),
    given = tidy_name(long$given),
    particle = tidy_name(long$particle),
    suffix = tidy_name(long$suffix),
    literal = tidy_name(long$literal)
  )
  long$name <- ifelse(
    !is.na(long$literal), long$literal,
    stringr::str_squish(paste(
      dplyr::coalesce(long$given, ""), dplyr::coalesce(long$particle, ""),
      dplyr::coalesce(long$family, ""), dplyr::coalesce(long$suffix, "")
    ))
  )
  # as.character(): ifelse() gives a logical when there is no name at all
  long$display_family <- dplyr::coalesce(
    as.character(ifelse(is.na(long$particle), long$family, paste(long$particle, long$family))),
    long$literal
  )
  # Without any name, ifelse() gives a logical vector
  long$name <- as.character(long$name)
  long <- long[long$name != "", ]
  long$author_order <- stats::ave(long$row, long$row, FUN = seq_along)
  long <- long[c("row", "author_order", "family", "given", "particle", "suffix", "literal", "name", "display_family")]

  split_rows <- split(long[-1], factor(long$row, levels = seq_len(n)))
  split_rows <- lapply(split_rows, tibble::as_tibble)
  list(names = unname(split_rows), et_al = et_al, restored = restored, swapped = swapped,
       institution = institution)
}

# A name that anystyle spelled out ("S.A.L.A.-I.-M.A.R.T.I.N."), as it is printed in the reference ("SALA-I-MARTIN").
# NA when it is not found, or when the reference does print initials ("Hoque, A. B. M. Z.", "H.M.S.O.").
printed_capitals <- function(spelled, full_ref) {
  letters <- stringr::str_extract_all(spelled, "\\p{Lu}")[[1]]
  pattern <- paste0("(?<!\\p{L})", paste(letters, collapse = "\\.?[\\s'\u2019-]{0,2}"), "(?!\\p{L})\\.?")
  found <- stringr::str_squish(stringr::str_extract(full_ref, pattern))
  if (is.na(found) || !stringr::str_detect(found, "\\p{Lu}{2}")) return(NA_character_)
  # The full stop belongs to an initial, not to a word
  stringr::str_remove(found, "(?<=\\p{Lu}{2})\\.$")
}

#' Fill ditto marks with the authors of the previous reference (internal)
#'
#' A reference opening with a ditto mark ("———", "_", "--") repeats the
#' authors of the previous reference of the same document. anystyle resolves
#' long dashes itself but not single characters ("_."): references whose
#' author table is empty get the previous authors; "_ and K. Shimomura" gets
#' the first author of the previous reference followed by the names anystyle
#' found. Applied in order, so chains of ditto marks are resolved.
#' @noRd
fill_ditto <- function(names, full_ref, doc) {
  n <- length(names)
  is_ditto <- stringr::str_detect(full_ref, stringr::regex(ditto_mark_regex, ignore_case = TRUE))
  filled <- rep(FALSE, n)
  unresolved <- rep(FALSE, n)
  # Previous reference of the same document, which may not be the previous row
  previous <- rep(NA_integer_, n)
  rows <- order(match(doc, unique(doc)))
  same_doc <- match(doc, unique(doc))[rows]
  follows <- which(same_doc[-1] == same_doc[-n])
  previous[rows[follows + 1]] <- rows[follows]
  for (i in which(is_ditto)) {
    has_prev <- !is.na(previous[[i]])
    current <- names[[i]]
    if (!has_prev) {
      if (nrow(current) == 0) unresolved[[i]] <- TRUE
      next
    }
    prev <- names[[previous[[i]]]]
    if (nrow(prev) == 0) {
      unresolved[[i]] <- nrow(current) == 0
      next
    }
    # "---, Eric French, and J. B. Jones" or "--- and P. Krugman": each mark stands for one author, names follow.
    # "--- (2017)": the mark stands for all the authors; "--- and --- (2022)" for as many as there are marks.
    # A mark printed or scanned with spaces ("_ _ _") is one mark: only a comma or "and" separates two.
    marks <- stringr::str_extract(full_ref[[i]], ditto_marks_regex)
    marks <- stringr::str_remove_all(marks, "(?<=[\\p{Pd}_\u2015\u2500~])\\s+(?=[\\p{Pd}_\u2015\u2500~])")
    n_marks <- min(nrow(prev), max(1L, stringr::str_count(marks, "[\\p{Pd}_\u2015\u2500~]+")), na.rm = TRUE)
    co_authors <- stringr::str_detect(full_ref[[i]], stringr::regex(paste0(ditto_marks_regex, "\\s*(,\\s*(and\\s|&\\s)?(?=\\p{Lu})|(and|&|und|et|y)\\s)"), ignore_case = TRUE))
    if (nrow(current) == 0) {
      new <- if (n_marks > 1) prev[seq_len(n_marks), ] else prev
    } else if (co_authors && !identical(current$family[[1]], prev$family[[1]])) {
      new <- dplyr::bind_rows(prev[seq_len(n_marks), ], current)
    } else {
      next
    }
    new$author_order <- seq_len(nrow(new))
    names[[i]] <- new
    filled[[i]] <- TRUE
  }
  list(names = names, filled = filled, unresolved = unresolved)
}

# A ditto mark: a run of dashes or underscores (or one of them followed by a
# space, a full stop or a comma), or "Idem"/"Id.".
# Several marks, one per author: "---, ---, and ---".
# The runs are possessive ("++"): with "+", a mark of 30 dashes takes for ever (each dash doubles the ways to cut it).
ditto_marks_regex <- "^\\s*[\\p{Pd}_\u2015\u2500]++(?:(?:\\s*,)?\\s*(?:and\\s+|&\\s*)?[\\p{Pd}_\u2015\u2500~]++)*"
ditto_mark_regex <- "^\\s*([\\p{Pd}_\u2015\u2500]{2,}|[\\p{Pd}_](?=[\\s.,\"\u201C\u2018\u00AB(\\[])|(idem|id\\.)(?=[\\s,]))"

tidy_name <- function(x) {
  x <- stringr::str_squish(x)
  x <- stringr::str_remove(x, "^[\\s,;:]+")
  x <- stringr::str_remove(x, "[\\s,;:]+$")
  x[!is.na(x) & x == ""] <- NA_character_
  x
}

format_names <- function(a) {
  if (is.null(a) || nrow(a) == 0) return(NA_character_)
  fam <- if ("display_family" %in% names(a)) a$display_family else dplyr::coalesce(a$family, a$literal)
  out <- ifelse(is.na(fam), a$given, ifelse(is.na(a$given) | !is.na(a$literal), fam, paste0(fam, ", ", a$given)))
  out <- out[!is.na(out)]
  if (length(out) == 0) NA_character_ else paste(out, collapse = "; ")
}

#: Dates ----------------------------------------------------------------------------

max_year <- function() as.integer(format(Sys.Date(), "%Y")) + 1L

first_year <- function(dates) {
  years <- as.integer(unlist(stringr::str_extract_all(dates, "(?<!\\d)1[5-9]\\d{2}(?!\\d)|(?<!\\d)20\\d{2}(?!\\d)")))
  years <- years[years <= max_year()]
  if (length(years) == 0) NA_integer_ else years[[1]]
}

# Year read from the reference itself when anystyle found no date: the year
# in brackets ("(1983)", "[1983b]"), else the only year the reference holds
# (several distinct years, or a year in a range such as "1951-76", are too
# ambiguous). On the Scopus sample, the second rule recovered 90 of 107
# missing years without error.
# DOIs, numbers of reports ("No. 1601") and archive marks ("O1622") hold numbers that look like years. The other URLs
# are read: the year in their path is often the right one.
year_in_full_ref <- function(full_ref) {
  full_ref <- stringr::str_remove_all(full_ref, "(?:https?://)?(?:dx\\.)?doi\\.org/\\S+|\\b10\\.\\d{4,9}/\\S+")
  full_ref <- stringr::str_remove_all(full_ref, "(?:\\b[Nn][or]\\.?|#)\\s*\\d{4}\\b|\\b\\p{Lu}\\d{4}\\b")
  y <- as.integer(stringr::str_match(full_ref, "[(\\[]((1[5-9]|20)\\d{2})[a-z]?[)\\]]")[, 2])
  all_years <- stringr::str_extract_all(full_ref, "(?<![\\d\\p{Pd}])(1[5-9]|20)\\d{2}(?=[a-z]?(?![\\d\\p{Pd}]))")
  unique_year <- vapply(all_years, function(v) if (length(unique(v)) == 1) as.integer(v[[1]]) else NA_integer_, integer(1))
  y[is.na(y)] <- unique_year[is.na(y)]
  y[!is.na(y) & y > max_year()] <- NA_integer_
  y
}

year_suffix <- function(full_ref, year) {
  out <- rep(NA_character_, length(full_ref))
  ok <- !is.na(year)
  out[ok] <- stringr::str_match(full_ref[ok], paste0("(?<!\\d)", year[ok], "([a-z])(?![\\p{L}])"))[, 2]
  out
}

#: Pages ----------------------------------------------------------------------------

clean_pages <- function(pages) {
  p <- stringr::str_replace_all(pages, "[\u2010-\u2015\u2212]|--+", "-")
  p <- stringr::str_remove(p, stringr::regex("^(pp?\\.?\\s*|pages?\\s+|s\\.\\s*)", ignore_case = TRUE))
  p <- stringr::str_replace_all(p, "\\s*-\\s*", "-")
  p <- stringr::str_squish(p)
  p[!is.na(p) & p == ""] <- NA_character_
  range <- stringr::str_match(p, "^([A-Za-z]{0,2}\\d+[A-Za-z]?|[ivxlcdm]+)(?:-([A-Za-z]{0,2}\\d+[A-Za-z]?|[ivxlcdm]+))?(?![\\d-])")
  first <- range[, 2]
  last <- range[, 3]
  # Expand abbreviated last pages: 1145-64 -> 1164.
  num <- !is.na(first) & !is.na(last) & grepl("^\\d+$", first) & grepl("^\\d+$", last)
  expand <- num & nchar(last) < nchar(first)
  last[expand] <- paste0(substr(first[expand], 1, nchar(first[expand]) - nchar(last[expand])), last[expand])
  expand_ok <- expand & suppressWarnings(as.numeric(last) >= as.numeric(first))
  last[expand & !expand_ok] <- range[expand & !expand_ok, 3]
  list(pages = p, first_page = first, last_page = last, expanded = which(expand_ok))
}

#: Volume and issue -----------------------------------------------------------------

#' Labels printed before a volume or an issue ("vol.", "no.")
#'
#' "voi." is "vol." misread by the OCR (95% of them give the volume of the
#' article cited, on 1,237 references of JSTOR). "núm. 118" alone is left as it
#' is: it was the volume of the article cited 6 times in 10 only, its issue or
#' its whole number otherwise.
#' @noRd
strip_volume_label <- function(x) {
  x <- stringr::str_remove(
    x,
    stringr::regex("^(vol(ume)?|nos?|n(?=\\.)|n[o\u00B0\u00BA]|num(ber)?|issue|heft|bd)(\\.\\s*|\\s+)", ignore_case = TRUE)
  )
  stringr::str_remove(x, stringr::regex("^(voi\\.?|v\\.)\\s*(?=(\\d|[ivxlc]+$))", ignore_case = TRUE))
}

#' Separate a volume from its issue ("47 2", "31(3)", "21, núm. 2", "90, n. 357")
#' @param volume,issue Character vectors; an issue that is known is never replaced.
#' @return A list: `volume`, `issue`, `changed` (logical).
#' @noRd
split_volume_issue <- function(volume, issue) {
  glued <- stringr::str_match(
    volume,
    stringr::regex(
      "^(\\d+)\\s*(?:,\\s*|\\s+|\\()(?:(?:n[u\u00FA]ms?|nrs?|nos?|number|issue|n)\\.?\\s*[o\u00B0\u00BA\u2218]?\\s*)?(\\d+(?:-\\d+)?)\\)?$",
      ignore_case = TRUE
    )
  )
  # "XVI, n\u00fam. 63": a roman volume needs a label before the issue
  roman <- stringr::str_match(volume, "^([IVXLC]+)\\s*,?\\s*(?:[Nn][u\u00FA]ms?|[Nn]rs?|[Nn]os?|[Nn]umber|[Ii]ssue)\\.?\\s*[\u00B0\u00BA]?\\s*(\\d+(?:-\\d+)?)$")
  use_roman <- is.na(glued[, 1]) & !is.na(roman[, 1])
  glued[use_roman, ] <- roman[use_roman, ]
  changed <- !is.na(glued[, 1]) & is.na(issue)
  volume[changed] <- glued[changed, 2]
  issue[changed] <- glued[changed, 3]
  list(volume = volume, issue = issue, changed = changed)
}

#' Separate the volume, the issue or the year glued before the pages
#'
#' "35,113-137" is volume 35, pages 113 to 137; after a known volume, the first
#' number is the issue ("44: 1,27-38"); "1971,71-124" begins with the year. On
#' 1,800 references of JSTOR linked with the article cited, the second number
#' is its first page in about 95% of the cases, the first one almost never. With
#' spaces ("279 356-360"), the range is right in the 31 cases of the Scopus sample.
#' @param pages Character vector, from `clean_pages()`.
#' @param volume,issue Character vectors; a value that is known is never replaced.
#' @return A list: `pages`, `volume`, `issue`, `changed` (logical).
#' @details Left as they are: "9, 11-12" with a space, often two places quoted,
#'   and one digit before three ("1,113-137"), which may be a thousands separator.
#' @noRd
split_page_prefix <- function(pages, volume, issue) {
  m <- stringr::str_match(pages, "^(\\d{1,4})(\\s*),(\\s*)((\\d{1,5})-(\\d{1,5}))$")
  year <- stringr::str_detect(m[, 2], "^(1[5-9]|20)\\d{2}$") %in% TRUE
  from <- as.integer(m[, 6])
  to <- as.integer(m[, 7])
  range <- to >= from | nchar(m[, 7]) < nchar(m[, 6]) # "524-30" is 524 to 530
  glued <- m[, 3] == "" & m[, 4] == "" & nchar(m[, 2]) <= 3 & !(nchar(m[, 2]) == 1 & nchar(m[, 6]) == 3)
  changed <- (!is.na(m[, 1]) & range & (year | glued)) %in% TRUE
  # "52 279 356-360": the issue (or the year, or 0) before the pages, separated by spaces
  spaced <- stringr::str_match(pages, "^(\\d{1,4})()()\\s(?:0\\s)?((\\d{1,5})-(\\d{1,5}))$")
  # "35 1-81" is rather page 351 cut by the OCR
  use_spaced <- !is.na(spaced[, 1]) & !(nchar(spaced[, 6]) == 1 & nchar(spaced[, 2]) > 1) %in% TRUE
  m[use_spaced, ] <- spaced[use_spaced, ]
  changed <- changed | use_spaced
  year[use_spaced] <- stringr::str_detect(spaced[use_spaced, 2], "^(1[5-9]\\d{2}|20\\d{2}|0)$")
  pages[changed] <- m[changed, 5]
  number <- changed & !year
  # Before a space, the number is that of the issue, or of another page quoted
  to_volume <- number & is.na(volume) & !use_spaced
  to_issue <- number & !to_volume & is.na(issue) & (volume != m[, 2]) %in% TRUE
  volume[to_volume] <- m[to_volume, 2]
  issue[to_issue] <- m[to_issue, 2]
  list(pages = pages, volume = volume, issue = issue, changed = changed)
}

#: DOI ------------------------------------------------------------------------------

extract_doi <- function(x) {
  doi <- stringr::str_extract(x, stringr::regex("10\\.1002/\\(SICI\\)[^\\s\"]+|10\\.\\d{4,9}/[^\\s\"<>]+", ignore_case = TRUE))
  # Trailing punctuation glued to the DOI; a closing bracket only if unbalanced.
  doi <- stringr::str_remove(doi, "[.,;:]+$")
  doi <- strip_unbalanced(doi, "(", ")")
  doi <- strip_unbalanced(doi, "[", "]")
  doi <- stringr::str_remove(doi, "[.,;:]+$")
  doi
}

#: Grey literature ------------------------------------------------------------------

# Words that make a name an institution. Person names holding them as printed
# ("Bank, K.") are excluded because initials or a comma separate the parts.
institution_regex <- paste0(
  "\\b(bank|banque|banco|banca|bundesbank|reserve|board|committee|commission|council|",
  "fund|fonds|organi[sz]ation|office|agency|authority|ministry|minist[e\u00E8]re|ministerium|",
  "department|institute|institut|instituto|treasury|parliament|government|union|",
  "association|federation|system|secretariat|forum|eurosystem|eurostat|bureau|",
  "foundation|nations|tribunal|court|senate|congress|statistics|statistik|",
  "statistique|observatory|cour|conseil|comit[e\u00E9]|group|task force|network)\\b"
)

# Words also found in the titles and publishers of references by persons ("Princeton University Press", "The theory of the
# corporation"): rule out more before believing them (`institution_before_year()`).
institution_weak_regex <- paste0(
  "\\b(administration|corporation|services?|cent(?:er|re)|company|nationalbank|riksbank|autorit[e\u00E9]|",
  "university|society|consulting|ratings|exchange|ltd|llc|inc)\\b"
)

# Acronyms of institutions written alone as authors ("ECB (2019)").
institution_acronym_regex <- "^[A-Z][A-Z&\\-]{1,7}$"

# Report series: working, discussion, staff, occasional... papers.
month_regex <- paste0(
  "(?:jan(?:uary)?|feb(?:ruary)?|mar(?:ch)?|apr(?:il)?|may|june?|july?|aug(?:ust)?|sept?(?:ember)?|",
  "oct(?:ober)?|nov(?:ember)?|dec(?:ember)?|spring|summer|autumn|fall|winter)\\b\\.?"
)

#' Separate a month or season from the volume and the issue
#'
#' @description
#' anystyle keeps the month printed after a volume and an issue in the same field, and its
#' normalisation then shifts the values: "35, no. 4 (August)" gives volume 4, issue
#' "August". The volume and the issue are read again in the printed reference.
#'
#' @param volume,issue Character vectors.
#' @param full_ref The printed references.
#' @return A list: `volume`, `issue` and `changed` (logical).
#' @details The month stays the issue when no issue number is printed ("71, December"), as
#'   it then identifies the issue. Volumes are only replaced when the number given by
#'   anystyle is the issue number printed next to the month.
#' @noRd
split_month <- function(volume, issue, full_ref) {
  before <- list(volume, issue)
  rx <- function(...) stringr::regex(paste0(...), ignore_case = TRUE)
  months <- paste0(month_regex, "(?:\\s*[-/\u2010-\u2015]\\s*", month_regex, ")?") # "January-February" too
  only_month <- rx("^\\W*(", months, ")\\W*$")
  month_issue <- stringr::str_detect(issue, only_month) %in% TRUE

  # "35, no. 4 (August)" read as volume 4, issue "August"
  printed <- stringr::str_match(
    full_ref,
    rx("\\b(\\d+)\\s*(?:,|\\()?\\s*(?:nos?|n|number|issue)\\s*[.\u00B0\u00BA]*\\s*(\\d+(?:[-/\u2013]\\d+)?)\\s*\\)?\\s*,?\\s*\\(?", month_regex)
  )
  shifted <- month_issue & (volume == printed[, 3]) %in% TRUE
  volume[shifted] <- printed[shifted, 2]
  issue[shifted] <- printed[shifted, 3]

  # "3, June" as issue
  numbered <- stringr::str_match(issue, rx("^(\\d+(?:[-/\u2013]\\d+)?)\\W+", month_regex, "\\W*$"))[, 2]
  issue <- dplyr::coalesce(numbered, issue)

  # "71, December" or "December" as volume
  in_volume <- stringr::str_match(volume, rx("^(.*?)\\W*\\b(", months, ")\\W*$"))
  found <- !is.na(in_volume[, 1])
  rest <- in_volume[, 2]
  rest[rest %in% ""] <- NA_character_
  volume[found] <- rest[found]
  # "34, no. 1, February": the issue number is still in the volume, split afterwards
  use_month <- found & is.na(issue) & (is.na(rest) | stringr::str_detect(rest, "^\\d+$"))
  issue[use_month] <- in_volume[use_month, 3]

  same <- function(a, b) (is.na(a) & is.na(b)) | (a == b) %in% TRUE
  list(volume = volume, issue = issue, changed = !(same(volume, before[[1]]) & same(issue, before[[2]])))
}

report_series_regex <- paste0(
  "(working|discussion|staff|occasional|research|policy|technical|financial stability|",
  "conference|background|statistics|analytical|consultation|country|white|green|",
  "issues|briefing|position|occasional)\\s+(paper|report|note|study|brief)s?",
  "|\\bwp\\b|papers?\\s+series|\\bbis papers\\b|\\bcgfs papers?\\b|\\bnber\\b(?! macroeconomics annual)|\\bcepr\\b|",
  "documents? de travail|cahiers? de recherche|arbeitspapier|diskussionspapier|documentos? de trabajo"
)

speech_regex <- paste0(
  "\\b(speech|remarks|keynote|testimony|introductory statement|",
  "address(ed)? (at|to|before|given|delivered)|lecture (at|given|delivered)|discours|rede)\\b"
)

not_reference_regex <- paste0(
  "corresponding author|e-?mail:|views expressed|do(es)? not necessarily (reflect|represent)|",
  "disclaimer|all rights reserved|this paper should not be reported"
)

#' Institutional author printed before the year (internal)
#' @return For each reference, the institution, or `NA`.
#' @noRd
institution_before_year <- function(full_ref) {
  m <- stringr::str_match(
    full_ref,
    "^\\s*([^()\\[\\]]{2,150}?)\\s*[,.:]?\\s*(?:[(\\[]\\s*(?:1[5-9]|20)\\d{2}[a-z]?\\s*[)\\]]|[,.]\\s+(?:1[5-9]|20)\\d{2}[a-z]?[.,:])"
  )[, 2]
  m <- stringr::str_remove(stringr::str_squish(m), "^(the|The)\\s+")
  person_like <- stringr::str_detect(m, "\\b\\p{Lu}\\.|,|\\s(and|&|et|und)\\s+\\p{Lu}[\\p{Ll}]+,")
  keyword <- stringr::str_detect(m, stringr::regex(institution_regex, ignore_case = TRUE)) |
    stringr::str_detect(m, institution_acronym_regex)
  weak <- !keyword & stringr::str_detect(m, stringr::regex(institution_weak_regex, ignore_case = TRUE))
  # A title and its publisher ("Animal Spirits. Princeton University Press, 2009"): a mark, a second sentence or a press.
  weak <- weak & !stringr::str_detect(m, "[:?!\"\u201C\u201D\u2018]|^\\p{Pd}|\\p{Ll}{2}\\.\\s|\\b(?i:press)\\b")
  # Never a ditto mark and what follows it ("_____. A Program for Monetary Stability. New York: ...")
  keyword <- (keyword | weak) & !stringr::str_detect(m, "_")
  m[is.na(m) | person_like | !keyword] <- NA_character_
  m
}

normalise_text <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  stringr::str_replace_all(stringr::str_to_lower(x), "[^a-z0-9]", "")
}
