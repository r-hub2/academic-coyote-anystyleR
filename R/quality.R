#: Scores given by the parser ---------------------------------------------------------

# Cleaned fields that get a score, and the anystyle labels they come from. Volume and
# issue share the label `volume`.
score_fields <- list(
  author = "author", year = "date", title = "title",
  container_title = c("journal", "container-title"), volume = "volume",
  pages = "pages", publisher = "publisher"
)

# Lowest score of some labels in each reference (NA when the reference has none of them).
lowest_score <- function(by_label, labels) {
  vapply(by_label, function(x) {
    x <- x[names(x) %in% labels]
    if (length(x) == 0) NA_real_ else min(x)
  }, numeric(1), USE.NAMES = FALSE)
}

# Ruby that runs anystyle: the one named in the first line of its executable, else the
# one of the PATH.
ruby_path <- function() {
  first <- tryCatch(readLines(anystyle_path(), n = 1, warn = FALSE), error = function(e) "")
  ruby <- stringr::str_match(first, "^#!\\s*(\\S*ruby\\S*)")[, 2]
  if (!is.na(ruby) && file.exists(ruby)) return(ruby)
  unname(Sys.which("ruby"))
}

# Scores of a vector of references, as a tibble: `score` (lowest probability of a token),
# `score_mean`, `score_labels` (list-column: lowest probability by label).
# As in parse_chunk(), a chunk on which anystyle fails is split in two, down to the
# reference that fails, which has no score.
score_references <- function(refs, parser_model = NULL) {
  check_anystyle()
  ruby <- ruby_path()
  if (!nzchar(ruby)) {
    cli::cli_abort("{.code score = TRUE} needs the {.code ruby} command, which cannot be found.")
  }
  chunks <- split(refs, ceiling(seq_along(refs) / chunk_size))
  records <- unlist(lapply(chunks, score_chunk, ruby = ruby, parser_model = parser_model), recursive = FALSE, use.names = FALSE)
  value <- function(field) vapply(records, function(r) if (is.null(r[[field]])) NA_real_ else as.numeric(r[[field]]), numeric(1))
  tibble::tibble(
    score = value("min"), score_mean = value("mean"),
    score_labels = lapply(records, function(r) unlist(r$labels))
  )
}

# `canary`: as in parse_chunk(), a plain reference is tried before blaming the references
# (the ruby found may not have the gem).
score_chunk <- function(refs, ruby, parser_model = NULL, canary = TRUE) {
  input <- tempfile("refs_", fileext = ".txt")
  output <- tempfile("scores_", fileext = ".jsonl")
  on.exit(unlink(c(input, output)), add = TRUE)
  writeLines(enc2utf8(refs), input, useBytes = TRUE)
  script <- system.file("ruby", "score_references.rb", package = "anystyleR", mustWork = TRUE)
  err <- suppressWarnings(system2(
    ruby, quote_args(c(script, input, output, if (!is.null(parser_model)) path.expand(parser_model))),
    stdout = TRUE, stderr = TRUE
  ))
  lines <- if (file.exists(output)) readLines(output, warn = FALSE, encoding = "UTF-8") else character(0)
  if (is.null(attr(err, "status")) && length(lines) == length(refs)) return(lapply(lines, jsonlite::parse_json))
  if (canary && length(score_chunk(plain_reference, ruby, parser_model, canary = FALSE)[[1]]) == 0) {
    cli::cli_abort(c(
      "The scores cannot be computed with {.file {ruby}}.",
      "x" = "{.code {utils::head(err, 2)}}",
      "i" = "Is the {.pkg anystyle} gem installed for this ruby?"
    ), call = NULL)
  }
  if (length(refs) == 1) return(list(list()))
  half <- seq_len(length(refs) %/% 2)
  c(score_chunk(refs[half], ruby, parser_model, canary = FALSE), score_chunk(refs[-half], ruby, parser_model, canary = FALSE))
}

#: Checking references ------------------------------------------------------------------

#' Flag unreliable references
#'
#' @description
#' Adds to cleaned references a level of reliability and its reasons, to set aside the
#' lines that are not references and the doubtful parses. No row is removed.
#'
#' @param data Cleaned references: output of [parse_ref_to_df()], [find_ref_to_df()] or
#'   [clean_ref()].
#' @param min_score Number between 0 and 1. References with a `score` below it are
#'   `doubtful`. Used only when `data` has scores (`score = TRUE` in
#'   [parse_ref_to_df()]).
#' @param other Cleaned references: the same ones, in the same order, parsed with another
#'   model (`parser_model` in [parse_ref_to_df()]). References whose main fields differ
#'   between the two parses are `doubtful` (`models_disagree`). `NULL` (the default) to
#'   skip this check, which needs a second parse.
#' @return `data` with more columns:
#' * `quality`: a factor, `reliable`, `doubtful` (some information may be wrong or
#'   missing) or `unusable` (not a full reference);
#' * `issues`: the reasons, separated by `"; "` (`NA` if none);
#' * `reliability` (when `data` has scores): `score`, halved when another reason makes the
#'   reference doubtful, halved again when the two models disagree, and divided by 10 when
#'   it is unusable. It ranks references better than `score` alone; it is not a probability.
#'
#' @details
#' Reasons that make a reference `unusable`:
#' * `not_a_reference`: flagged by [clean_ref()], or neither author nor year;
#' * `anystyle_failed`: anystyle could not parse the line;
#' * `repeated_citation`: "ibid.", "op. cit.", "supra note"...;
#' * `short_citation`: names and a year only, as "Phillips (1978)", or a short title
#'   and a page without year nor source, as "Higgins, "Requirements for Rapid
#'   Development," pp. 157-58.", which refer to a full reference given elsewhere;
#' * `several_references`: names followed by a year, a title in quotation marks or a title,
#'   after a text that is already a reference, or an author or a title that the parser found
#'   after the pages: two references in one line, or the end of one and the beginning of the
#'   next;
#' * `truncated_start`: the line starts with a lower-case word (particles of names apart),
#'   a closing mark or a year in brackets that no name or ditto mark precedes;
#' * `truncated_end`: the line ends with a comma, a hyphen, a word that calls for another
#'   ("of", "the", "and"), "vol." or a quotation mark that is not closed;
#' * `running_text`: sentences (conjugated verbs and pronouns outside quotation marks) that
#'   hold no source and lack a main field, or that have no author, or whose author holds a verb;
#' * `note_or_notice`: note of a table, disclaimer, email address.
#'
#' Reasons that make it `doubtful`:
#' * `low_score`: `score` below `min_score`;
#' * `no_author`, `no_year`, `no_title`: an essential field is missing;
#' * `no_source`: no container, publisher, URL or DOI;
#' * `malformed_author`: the first author holds several names, or initials only, or is the "v." of a court case;
#' * `incomplete_pages`: the reference ends with a range of pages that was not read;
#' * `two_years`: two years in brackets, each after a name, which suggests two references
#'   in one line when no second reference was recognised;
#' * `reference_in_text`: sentences around a reference whose fields may be right, as "The
#'   method follows Smith, J. (1990), ...";
#' * `models_disagree`: the first author, year, title, container, volume or first page is not
#'   the same in `other`;
#' * `several_values`: anystyle found several values for a field that has one
#'   (`several_<field>` in `flag`).
#'
#' The last five reasons for `unusable` are rules on the text of the line more than on its fields:
#' a parser labels every word, so half a reference, or two of them, get plausible fields.
#' They favour precision. They miss a second reference that starts with a title or with an
#' author without initials nor year, footnotes that hold several works separated by
#' semicolons, and running text in other languages than English. [split_merged_ref()]
#' cuts lines that hold several references.
#'
#' The score is the lowest probability that the model gives to the label of a word: it
#' ranks references by how sure the model is, and is not the probability that the reference
#' is right. It says nothing of errors made after the labels, when names, volumes and pages
#' are separated: the other reasons look for these. Its link with errors depends on the
#' documents, so choose the threshold on a sample of yours with [evaluate_ref()]: a higher
#' one (0.7) keeps fewer wrong references and loses more right ones.
#' Discarding references with low scores is not neutral: old, foreign and grey
#' literature is discarded more often. Report how many are, by period and type.
#' @seealso [evaluate_ref()]
#' @examples
#' # References already parsed by anystyle, recorded with the package
#' raw <- readRDS(system.file("extdata", "example_parsed.rds", package = "anystyleR"))
#' check_ref(clean_ref(raw))[c("first_author", "year", "score", "quality", "issues")]
#' @examplesIf !is.na(anystyleR::anystyle_path())
#' refs <- parse_ref_to_df(
#'   c("Friedman, M. (1968). The Role of Monetary Policy. American Economic Review, 58(1), 1-17.",
#'     "Phillips (1978).",
#'     "of Money. American Economic Review, 58(1), 1-17. Phelps, E. S. (1967). Phillips Curves,"),
#'   score = TRUE
#' )
#' check_ref(refs)[c("full_ref", "score", "quality", "issues")]
#' @export
check_ref <- function(data, min_score = 0.5, other = NULL) {
  check_data_frame(data)
  if (!is.null(other)) check_data_frame(other)
  main_cols <- c("full_ref", "first_author", "year", "title", "flag")
  missing_cols <- setdiff(main_cols, names(data))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "{.arg data} must hold cleaned references (see {.fn clean_ref}).",
      "x" = "Missing column{?s}: {.field {missing_cols}}."
    ))
  }
  if (!is.null(other) && !all(main_cols %in% names(other))) {
    cli::cli_abort(c(
      "{.arg other} must hold cleaned references (see {.fn clean_ref}).",
      "x" = "Missing column{?s}: {.field {setdiff(main_cols, names(other))}}."
    ))
  }
  if (!is.numeric(min_score) || length(min_score) != 1 || is.na(min_score) || min_score < 0 || min_score > 1) {
    cli::cli_abort("{.arg min_score} must be a number between 0 and 1.")
  }
  if (!is.null(other) && (nrow(other) != nrow(data) || !identical(other$full_ref, data$full_ref))) {
    cli::cli_abort("{.arg other} must hold the same references as {.arg data}, in the same order.")
  }
  column <- function(name) if (name %in% names(data)) data[[name]] else rep(NA, nrow(data))
  flagged <- function(pattern) stringr::str_detect(data$flag, pattern) %in% TRUE
  no_source <- is.na(column("container_title")) & is.na(column("publisher")) & is.na(column("url")) & is.na(column("doi"))
  repeated <- stringr::str_detect(data$full_ref, stringr::regex(repeated_citation_regex, ignore_case = TRUE))
  short <- (stringr::str_detect(data$full_ref, short_citation_regex) |
    (is.na(data$year) & stringr::str_detect(data$full_ref, short_title_regex))) & no_source
  short <- short %in% TRUE

  # The reference ends with a range of pages whose first page was not found, or whose last
  # page was taken for the first one. Ranges of years and numbers with a letter are not pages.
  range <- stringr::str_match(data$full_ref, "(?:pp?\\.\\s*|[:,]\\s*)(\\d{1,4})\\s*[-\u2013\u2014]\\s*(\\d{1,4})\\W*$")
  first_page <- as.character(column("first_page"))
  incomplete_pages <- !is.na(range[, 1]) & !stringr::str_detect(dplyr::coalesce(range[, 1], ""), "(1[5-9]|20)\\d{2}\\D+(1[5-9]|20)\\d{2}|(1[5-9]|20)\\d{2}\\s*[-\u2013\u2014]\\s*\\d{2}\\s*\\)") &
    (is.na(first_page) | (first_page == range[, 3] & range[, 2] != range[, 3]))

  # Prose around a whole reference ("The method follows Smith (1990), ...") still gives fields
  # that can be used: it is doubtful, and unusable when a main field and the source are missing.
  defects <- text_defects(data$full_ref)
  line <- stringr::str_squish(dplyr::coalesce(as.character(data$full_ref), ""))
  # A comma after the pages of a whole reference: the end of an item of a list, nothing is cut
  whole <- !is.na(data$first_author) & !is.na(data$year) & !is.na(data$title) & !is.na(first_page)
  defects$truncated_end <- defects$truncated_end & !(whole & stringr::str_detect(line, "\\d\\s?[-\u2013\u2014]\\s?\\d+\\s?,$"))
  prose <- defects$running_text
  defects$running_text <- (prose & no_source & (is.na(data$first_author) | is.na(data$year) | is.na(data$title))) |
    text_without_author(data, line)
  defects$several_references <- defects$several_references | fields_out_of_order(data, line)
  unusable <- c(list(
    anystyle_failed = flagged("anystyle_failed"),
    not_a_reference = (flagged("not_a_reference") | (is.na(data$first_author) & is.na(data$year))) & !short,
    repeated_citation = repeated %in% TRUE,
    short_citation = short
  ), defects)
  doubtful <- list(
    low_score = (column("score") < min_score) %in% TRUE,
    no_author = is.na(data$first_author),
    no_year = is.na(data$year),
    no_title = is.na(data$title),
    no_source = no_source,
    malformed_author = stringr::str_detect(data$first_author, malformed_author_regex) %in% TRUE,
    incomplete_pages = incomplete_pages & !short,
    two_years = stringr::str_count(data$full_ref, name_year_regex) > 1 & !defects$several_references,
    several_values = flagged("several_"),
    reference_in_text = prose & !defects$running_text,
    models_disagree = if (is.null(other)) rep(FALSE, nrow(data)) else !same_fields(data, other)
  )
  any_of <- function(x) Reduce(`|`, x)
  data$quality <- factor(
    ifelse(any_of(unusable), "unusable", ifelse(any_of(doubtful), "doubtful", "reliable")),
    levels = c("reliable", "doubtful", "unusable")
  )
  if ("score" %in% names(data)) {
    signs <- any_of(doubtful[setdiff(names(doubtful), c("low_score", "models_disagree"))])
    data$reliability <- data$score * ifelse(any_of(unusable), 0.1, ifelse(signs, 0.5, 1) * ifelse(doubtful$models_disagree, 0.5, 1))
  }
  reasons <- do.call(cbind, c(unusable, doubtful))
  data$issues <- vapply(seq_len(nrow(data)), function(i) {
    found <- colnames(reasons)[reasons[i, ]]
    if (length(found) == 0) NA_character_ else paste(found, collapse = "; ")
  }, character(1))
  data
}

# Are the main fields the same in two parses of the same references?
same_fields <- function(x, y) {
  same <- lapply(c("first_author", "year", "title", "container_title", "volume", "first_page"), function(field) {
    a <- if (field %in% names(x)) normalise_value(x[[field]]) else rep(NA_character_, nrow(x))
    b <- if (field %in% names(y)) normalise_value(y[[field]]) else rep(NA_character_, nrow(y))
    (is.na(a) & is.na(b)) | (a == b) %in% TRUE
  })
  Reduce(`&`, same)
}

# Several names in one, or initials only: "Zivot, E. and D. W. K. Andrews", "K."
malformed_author_regex <- "[&;]| [-\u2013\u2014] |\\b(and|et|und)\\b.*\\p{Lu}\\.|\\.,|^(\\p{Lu}[.\\s-]+)*\\p{Lu}\\.?$|^vs?\\.?(,|$)"

# "ibid.", "op. cit.", "supra note 4", "loc. cit."
repeated_citation_regex <- "\\bibid(em)?\\b|\\bop\\.?\\s*cit|\\bloc\\.?\\s*cit|\\bsupra,? (note|n\\.)"

# "Higgins, "Requirements for Rapid Development," pp. 157-58.", "Loss, Securities
# Regulation, I, 692.": starts as a name or a title and ends with a page
short_title_regex <- "^[\"\u201C]?\\p{Lu}.{5,120}[,.\"\u201D]\\s*(pp?\\.?\\s*)?\\d+([-\u2013,&\\s]+\\d+)*\\W*$"

# Year in brackets just after a name or an initial: "Stock, J.H. and Watson, M. W. (2006)"
name_year_regex <- "\\p{Lu}[\\p{L}.'\u2019-]*,?\\s*[(\\[](1[5-9]|20)\\d{2}[a-z]?[)\\]]"

#: Measuring the quality of a parse --------------------------------------------------------

#' Compare parsed references with known fields
#'
#' @description
#' Measures how often the parsed fields agree with fields known from another source (a
#' sample coded by hand, a citation index), for all the references and for those whose
#' score is above given thresholds. It serves to compare models and to choose the
#' `min_score` of [check_ref()].
#'
#' @param data Cleaned references (see [clean_ref()]).
#' @param truth Data frame with the known fields, one row per row of `data`, in the same
#'   order. Its columns have the names of those of `data` (`first_author`, `year`,
#'   `title`...); `NA` where the field is not known. `first_author` is the family name
#'   alone ("Friedman", not "Friedman, M.").
#' @param fields Character vector. Fields to compare: by default, the columns that `data`
#'   and `truth` share.
#' @param min_score Numeric vector of thresholds. `0` keeps every reference.
#' @param by_field Logical. If `TRUE`, a field is kept according to its own score
#'   (`score_title`...) when it has one, and not to the score of the reference.
#' @return A tibble with a row per field and threshold: `n` (references where the field is
#'   known), `kept` (share of them above the threshold), `agree`, `differ` and `missing`
#'   (numbers among those kept), `precision` (`agree / (agree + differ)`: share of the
#'   values given that are right; `NaN` when nothing is kept) and `recall` (`agree / n`: share of the known values
#'   found).
#' @details
#' Values are compared without case, accents, spaces and punctuation. The comparison is
#' strict: a title cut by a word differs. A known field that is itself wrong counts as an
#' error, so with a source that is not checked by hand read the differences between
#' thresholds or models, not the levels.
#' @seealso [check_ref()]
#' @examples
#' # References already parsed by anystyle, recorded with the package
#' raw <- readRDS(system.file("extdata", "example_parsed.rds", package = "anystyleR"))
#' refs <- clean_ref(raw)
#' # Fields known from another source; here, a copy with one difference
#' truth <- refs[c("first_author", "year", "title")]
#' truth$year[2] <- 1900
#' evaluate_ref(refs, truth, min_score = c(0, 0.5, 0.8))
#' @examplesIf !is.na(anystyleR::anystyle_path())
#' refs <- parse_ref_to_df("Friedman, M. (1968). The Role of Monetary Policy. AER, 58, 1-17.",
#'                         score = TRUE)
#' truth <- data.frame(first_author = "Friedman", year = 1968, title = "The role of monetary policy")
#' evaluate_ref(refs, truth, min_score = c(0, 0.5, 0.8))
#' @export
evaluate_ref <- function(data, truth, fields = intersect(names(truth), names(data)), min_score = 0, by_field = FALSE) {
  check_data_frame(data)
  check_data_frame(truth)
  check_flag(by_field)
  if (!is.numeric(min_score) || length(min_score) == 0 || anyNA(min_score) || any(min_score < 0 | min_score > 1)) {
    cli::cli_abort("{.arg min_score} must hold numbers between 0 and 1.")
  }
  if (nrow(data) != nrow(truth)) {
    cli::cli_abort("{.arg data} has {nrow(data)} row{?s} and {.arg truth} {nrow(truth)}: they must describe the same references.")
  }
  unknown <- setdiff(fields, intersect(names(truth), names(data)))
  if (length(fields) == 0 || length(unknown) > 0) {
    cli::cli_abort("{.arg fields} must be columns of both {.arg data} and {.arg truth}{if (length(unknown) > 0) ': '}{.field {unknown}}")
  }
  if (any(min_score > 0) && !"score" %in% names(data)) {
    cli::cli_abort("{.arg data} has no score: parse the references with {.code score = TRUE}.")
  }
  own_score <- c(first_author = "score_author", authors = "score_author", issue = "score_volume",
                 first_page = "score_pages", last_page = "score_pages")
  rows <- lapply(fields, function(field) {
    known <- normalise_value(truth[[field]])
    value <- normalise_value(data[[field]])
    score <- if ("score" %in% names(data)) data$score else rep(NA_real_, nrow(data))
    column <- if (field %in% names(own_score)) own_score[[field]] else paste0("score_", field)
    if (by_field && column %in% names(data)) score <- data[[column]]
    n <- sum(!is.na(known))
    dplyr::bind_rows(lapply(min_score, function(threshold) {
      keep <- !is.na(known) & (threshold <= 0 | (score >= threshold) %in% TRUE)
      agree <- sum((value == known)[keep], na.rm = TRUE)
      missing <- sum(is.na(value[keep]))
      differ <- sum(keep) - agree - missing
      tibble::tibble(
        field = field, min_score = threshold, n = n, kept = sum(keep) / n,
        agree = agree, differ = differ, missing = missing,
        precision = agree / (agree + differ), recall = agree / n
      )
    }))
  })
  dplyr::bind_rows(rows)
}

# Comparison without case, accents, spaces and punctuation
normalise_value <- function(x) {
  x <- tolower(stringi::stri_trans_general(as.character(x), "Any-Latin; Latin-ASCII"))
  x <- stringr::str_remove_all(x, "[^a-z0-9]")
  x[x %in% ""] <- NA_character_
  x
}
