#' Find or parse references into a data frame
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' * `find_ref_to_df()` finds the references in PDF or text documents
#'   ([find_ref()]), then parses them.
#' * `parse_ref_to_df()` parses references you already have, one per element
#'   of a character vector or one per line of text files ([parse_ref()]).
#'
#' Both return one row per reference, with the reference as printed
#' (`full_ref`) and the fields found by anystyle, cleaned by [clean_ref()]
#' unless `clean = FALSE`.
#'
#' @param input For `find_ref_to_df()`, paths of PDF or text documents. For
#'   `parse_ref_to_df()`, a character vector of references, or paths of text
#'   files with one reference per line.
#' @param doc For `parse_ref_to_df()` with a vector of references: an optional
#'   vector of the same length giving the document each reference comes from
#'   (e.g. the identifier of the citing article). References are numbered
#'   within documents, and the cleaning rules that use neighbouring references
#'   (ditto marks) stay within a document. Ignored for files (the document is
#'   the file).
#' @param split Logical. If `TRUE`, each element of `input` (or each text
#'   file) is a block of text holding a whole bibliography without line
#'   breaks, which [split_ref()] cuts into references first. Default `FALSE`.
#' @param clean Logical. If `TRUE` (the default), the data frame is cleaned
#'   with [clean_ref()]. If `FALSE`, the raw anystyle fields are returned (see
#'   Value).
#' @param score Logical. If `TRUE`, adds how sure the model is of the labels it gives
#'   (see Details). It runs the model twice more: parsing takes longer. Default `FALSE`.
#' @inheritParams find_ref
#'
#' @return A tibble with one row per reference and the columns:
#' * `id_doc` (integer), `doc` (the argument `doc`, or the file name; the path as
#'   given in `input` when two files have the same name), `ref_order` (position in
#'   the document), `id_ref` (`"<id_doc>_<ref_order>"`), `full_ref` (the
#'   reference as given in `input` or found in the document, without repeated spaces);
#' * with `clean = TRUE`, the cleaned fields documented in [clean_ref()];
#' * with `clean = FALSE`, `type` and one list-column per field found by
#'   anystyle (CSL names, e.g. `container-title`): name fields (`author`,
#'   `editor`...) hold a tibble of name parts, other fields a character vector
#'   (anystyle may find several titles or dates in one reference), and `anystyle_failed` when
#'   anystyle could not parse some references;
#' * with `score = TRUE`, `score` and `score_mean`, then `score_author`, `score_year`,
#'   `score_title`, `score_container_title`, `score_volume` (volume and issue),
#'   `score_pages` and `score_publisher` (with `clean = FALSE`: `score_labels`, a
#'   list-column of named vectors).
#'
#' `parse_ref_to_df()` drops the empty and `NA` references, with a message: to join the result
#' with `input`, use `full_ref`, or identifiers given in `doc`, and not the position.
#'
#' @details
#' All the references of a call are parsed in one run of anystyle, which is
#' much faster than one run per document (starting anystyle takes about half a
#' second; parsing takes a few milliseconds per reference). The ditto marks
#' ("———", "-----") that stand for the authors of the previous reference are replaced by them
#' with `clean = TRUE`, within a document, whatever the order of `doc`; those that open a
#' document have no author (they are flagged by [clean_ref()]). The rows keep the order of `input`.
#'
#' `find_ref_to_df()` needs documents with a bibliography, for instance under a
#' heading "References". For a file that holds only references, one per line, use
#' `parse_ref_to_df()`.
#'
#' The parser gives a label to each word, and can give the probability of this label.
#' `score` is the lowest of these probabilities in the reference, `score_mean` their mean,
#' and the score of a field is the lowest one among its words. They say how sure the model
#' is, not whether it is right: a model can be sure and wrong. [check_ref()] uses them to
#' flag doubtful references, and [evaluate_ref()] to choose a threshold. Scores of two
#' models are not on the same scale. They need the `ruby` that runs anystyle; a reference
#' that anystyle cannot parse has no score.
#'
#' @examplesIf nzchar(Sys.which("pdftotext")) && !is.na(anystyleR::anystyle_path())
#' pdf <- system.file("extdata", "example_doc_1.pdf", package = "anystyleR")
#' refs <- find_ref_to_df(pdf)
#'
#' parse_ref_to_df(c(
#'   "Barro, R. J. (1983). Rules, discretion and reputation. J. Monet. Econ., 12, 101-121.",
#'   "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17."
#' ))
#' @seealso [clean_ref()] for the cleaning rules.
#' @export
find_ref_to_df <- function(input,
                           layout = TRUE,
                           solo = FALSE,
                           clean = TRUE,
                           score = FALSE,
                           finder_model = NULL,
                           parser_model = NULL) {
  check_flag(clean)
  check_flag(score)
  found <- find_ref(
    input,
    format = "ref",
    layout = layout,
    solo = solo,
    finder_model = finder_model,
    parser_model = parser_model
  )
  # Documents that cannot be read are NA: find_ref() has warned about them
  lines <- strsplit(dplyr::coalesce(found, ""), "\n", fixed = TRUE)
  docs <- rep(names(found), lengths(lines))
  refs <- unlist(lines, use.names = FALSE)
  keep <- nzchar(trimws(refs))
  if (!any(keep)) {
    return(empty_ref_df(clean, score))
  }
  data <- parse_references(refs[keep], docs[keep], parser_model, score)
  # Documents keep their position in `input`, even those without references.
  data$id_doc <- match(data$doc, names(found))
  data$id_ref <- paste0(data$id_doc, "_", data$ref_order)
  if (clean) data <- clean_ref(data)
  data
}

#' @rdname find_ref_to_df
#' @export
parse_ref_to_df <- function(input,
                            doc = NULL,
                            split = FALSE,
                            clean = TRUE,
                            score = FALSE,
                            parser_model = NULL) {
  check_flag(split)
  check_flag(clean)
  check_flag(score)
  check_model(parser_model)
  files <- NULL
  if (is_file_input(input)) {
    files <- doc_names(input)
    if (!is.null(doc)) cli::cli_warn("{.arg doc} is ignored: {.arg input} holds files, which are the documents.")
    lines <- lapply(input, read_utf8)
    if (split) lines <- lapply(lines, paste, collapse = " ")
    doc <- rep(files, lengths(lines))
    refs <- unlist(lines, use.names = FALSE)
  } else {
    if (!is.character(input)) {
      cli::cli_abort("{.arg input} must be a character vector of references or of file paths.")
    }
    refs <- to_utf8(input)
    if (is.null(doc)) doc <- rep("input", length(refs))
    if (!is.atomic(doc)) cli::cli_abort("{.arg doc} must be a vector, not {.cls {class(doc)}}.")
    if (length(doc) != length(refs)) {
      cli::cli_abort("{.arg doc} must have the same length as {.arg input} ({length(refs)}), not {length(doc)}.")
    }
  }
  if (split) {
    # Each element is a block of text holding several references.
    pieces <- split_ref(refs)
    doc <- rep(doc, lengths(pieces))
    refs <- unlist(pieces, use.names = FALSE)
    if (length(refs) == 0) return(empty_ref_df(clean, score))
  }
  refs <- stringr::str_squish(refs)
  keep <- !is.na(refs) & refs != ""
  if (any(!keep)) cli::cli_alert_info("{sum(!keep)} empty reference{?s} dropped.")
  if (!any(keep)) return(empty_ref_df(clean, score))

  data <- parse_references(refs[keep], as.character(doc[keep]), parser_model, score)
  if (!is.null(files)) {
    # As in find_ref_to_df(), files keep their position in `input`, even those without references
    data$id_doc <- match(data$doc, files)
    data$id_ref <- paste0(data$id_doc, "_", data$ref_order)
  }
  if (clean) data <- clean_ref(data)
  data
}

# Parse a vector of references in one anystyle run and build the raw tibble.
parse_references <- function(refs, docs, parser_model = NULL, score = FALSE) {
  refs <- stringr::str_squish(refs)
  n <- length(refs)
  to_parse <- normalise_for_parsing(refs)
  # anystyle gives to a ditto mark the authors of the previous line: the references of a
  # document must follow each other, even when `docs` alternates.
  by_doc <- order(match(docs, unique(docs)))
  chunks <- split(by_doc, ceiling(seq_len(n) / chunk_size))
  records <- vector("list", n)
  failed <- rep(FALSE, n)
  cli::cli_progress_bar(paste("Parsing", n, if (n == 1) "reference" else "references", "with anystyle"), total = n, clear = TRUE)
  for (chunk in chunks) {
    parsed <- parse_chunk(to_parse[chunk], parser_model)
    records[chunk] <- parsed$records
    failed[chunk] <- parsed$failed
    cli::cli_progress_update(inc = length(chunk))
  }
  cli::cli_progress_done()
  if (any(failed)) {
    cli::cli_alert_warning(c(
      "anystyle could not parse {sum(failed)} reference{?s} (flagged {.val anystyle_failed}): ",
      "{.val {stringr::str_trunc(refs[failed], 60)}}"
    ))
  }

  ids <- tibble::tibble(doc = docs, id_doc = match(docs, unique(docs))) |>
    dplyr::mutate(ref_order = seq_len(dplyr::n()), .by = "doc") |>
    dplyr::mutate(id_ref = paste0(.data$id_doc, "_", .data$ref_order), full_ref = refs) |>
    dplyr::relocate("id_doc", "doc", "ref_order", "id_ref", "full_ref")

  data <- dplyr::bind_cols(ids, records_to_tibble(records))
  if (any(failed)) data$anystyle_failed <- failed
  if (score) data <- dplyr::bind_cols(data, score_references(to_parse, parser_model))
  remove_leaked_ditto(data)
}

# References per run of anystyle: large enough to make the start-up time
# (about half a second) negligible, small enough to isolate quickly a line
# that makes anystyle fail.
chunk_size <- 1000

# Parse a chunk of references; if anystyle fails on it, split it in two and
# try again, down to the single reference that fails (returned as an empty
# record).
#
# If everything fails (the model is not one, a gem is missing), splitting would run anystyle
# twice per reference and blame them all: at the first failure, a plain reference is tried,
# and anystyle's error is reported if it fails too.
parse_chunk <- function(refs, parser_model = NULL, canary = TRUE) {
  result <- tryCatch(
    jsonlite::parse_json(parse_lines(refs, "json", parser_model), simplifyVector = FALSE),
    anystyleR_anystyle_error = function(e) NULL
  )
  if (is.null(result) && canary) check_parser(parser_model)
  if (!is.null(result)) {
    if (length(result) != length(refs)) {
      cli::cli_abort(c(
        "anystyle returned {length(result)} record{?s} for {length(refs)} reference{?s}.",
        "i" = "This should not happen: please report it with the references."
      ))
    }
    return(list(records = result, failed = rep(FALSE, length(refs))))
  }
  if (length(refs) == 1) {
    return(list(records = list(list(type = NULL)), failed = TRUE))
  }
  half <- seq_len(length(refs) %/% 2)
  first <- parse_chunk(refs[half], parser_model, canary = FALSE)
  second <- parse_chunk(refs[-half], parser_model, canary = FALSE)
  list(records = c(first$records, second$records), failed = c(first$failed, second$failed))
}

plain_reference <- "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17."

check_parser <- function(parser_model = NULL) {
  tryCatch(
    parse_lines(plain_reference, "json", parser_model),
    anystyleR_anystyle_error = function(e) {
      cli::cli_abort(c(
        "anystyle fails on any reference.",
        "i" = if (!is.null(parser_model)) "Is {.file {parser_model}} a parser model of anystyle?"
      ), parent = e, call = NULL)
    }
  )
  invisible(TRUE)
}

# Fields holding names (lists of name parts) in anystyle's output.
name_fields <- c("author", "editor", "translator", "director", "producer", "composer",
                 "illustrator", "interviewer", "collection-editor", "container-author")

# anystyle JSON records -> tibble: `type` as character, name fields as lists
# of tibbles, every other field as a list of character vectors. The schema
# depends only on the fields present, never on how many values they hold.
records_to_tibble <- function(records) {
  fields <- unique(unlist(lapply(records, names), use.names = FALSE))
  fields <- setdiff(fields, "type")
  type <- vapply(records, function(r) if (is.null(r$type)) NA_character_ else as.character(r$type), character(1))
  cols <- lapply(stats::setNames(fields, fields), function(f) {
    values <- lapply(records, `[[`, f)
    if (f %in% name_fields) {
      lapply(values, names_to_tibble)
    } else {
      lapply(values, function(v) if (is.null(v)) character(0) else as.character(unlist(v)))
    }
  })
  tibble::as_tibble(c(list(type = type), cols))
}

names_to_tibble <- function(x) {
  if (is.null(x) || length(x) == 0) return(empty_names())
  rows <- lapply(x, function(n) {
    n <- lapply(n, function(v) if (is.logical(v)) as.character(v) else as.character(unlist(v)))
    tibble::as_tibble(n)
  })
  dplyr::bind_rows(rows)
}

empty_names <- function() {
  tibble::tibble(family = character(), given = character())
}

# Result without rows, with the columns that a result with rows has.
empty_ref_df <- function(clean = FALSE, score = FALSE) {
  data <- tibble::tibble(id_doc = integer(), doc = character(), ref_order = integer(),
                         id_ref = character(), full_ref = character(), type = character())
  if (score) {
    data$score <- numeric()
    data$score_mean <- numeric()
    data$score_labels <- list()
  }
  if (clean) clean_ref(data) else data
}

# anystyle replaces a ditto mark by the last authors it has read. For the ditto marks that
# open a document (the first line, and those that follow as long as no line gives authors),
# they belong to another document. Names printed in the line itself are its own: "--- and
# K. Shimomura", or "- IMF. 2023." where the dash is that of a list.
remove_leaked_ditto <- function(data) {
  if (!"author" %in% names(data)) return(data)
  is_ditto <- stringr::str_detect(data$full_ref, stringr::regex(ditto_mark_regex, ignore_case = TRUE))
  gives_authors <- !is_ditto & vapply(data$author, nrow, integer(1)) > 0
  known <- stats::ave(as.integer(gives_authors), data$id_doc, FUN = cumsum) > 0
  leaked <- is_ditto & !known
  data$author[leaked] <- Map(function(names, line) {
    text <- rep(NA_character_, nrow(names))
    for (part in intersect(c("family", "literal", "given"), names(names))) text <- dplyr::coalesce(text, names[[part]])
    # anystyle writes "I.M.F." for "IMF"
    acronym <- stringr::str_detect(text, "^(\\p{Lu}\\.){2,}$") %in% TRUE
    text[acronym] <- stringr::str_remove_all(text[acronym], "\\.")
    whole_word <- paste0("(?<!\\p{L})", stringr::str_escape(text), "(?!\\p{L})")
    own <- (stringr::str_detect(line, whole_word) & !stringr::str_detect(text, ditto_mark_regex)) %in% TRUE
    if (any(own)) names[own, ] else empty_names()
  }, data$author[leaked], data$full_ref[leaked])
  data
}

# Light normalisation of the text given to anystyle (`full_ref` keeps the
# original): a closing quotation mark glued to the next word (",”Quarterly
# Journal") makes anystyle cut the word off the journal name; an initial
# glued to the family name ("H.Genberg") makes it merge two authors; an HTML
# entity ("Buchanan, J. M., &amp; Yoon, Y. J.") makes all the authors one name;
# a volume glued to the journal ("Econometrica46, 33-50") hides both.
normalise_for_parsing <- function(refs) {
  # XML tags of JSTOR, often with long attributes that are read as URLs: "<italic xmlns:xlink=...>Econometrica</italic>"
  refs <- stringr::str_replace_all(refs, "</?(italic|bold|sup|sub|sc|roman|underline|ext-link|named-content|i|b|em|strong|span)(\\s[^<>]*)?>", "")
  # After the tags: "&lt;b&gt;" is printed text
  refs <- decode_entities(refs)
  # Only a capitalised word of letters, and at most three digits: not a DOI nor a year
  refs <- stringr::str_replace_all(refs, "(?<=[\\s\"(]\\p{Lu}\\p{Ll}{3,20})(?=\\d{1,3}[\\s,:(])", " ")
  # The apostrophe of a name is not a closing quotation mark ("D\u2019Amico", "Dell\u2019Ariccia"). It is written straight, with
  # nothing around it: anystyle reads "D\u2019 Amico" as the name "Amico". The next rule leaves straight apostrophes alone.
  refs <- stringr::str_replace_all(refs, "(?<![\\p{L}\\p{N}'\u2019])([DOLNdln]|[Dd](?:ell|all|egl)|[AaNn](?:ll|ell)|[Ss](?:ull|ant))['\u2019\u02BC\u00B4`\u2018]\\s?(?=\\p{Lu}\\p{L})", "\\1'")
  # An opening straight mark gets a space too: leaving it out was tried on 16,000 references (December 2026), without any gain
  refs <- stringr::str_replace_all(refs, "([,.;:]?[\"\u201D\u2019])(?=\\p{Lu})", "\\1 ")
  # Separators that make anystyle read several authors as one name: "De Haan, J. \u2013 Klomp, J.",
  # "Inderst R. et Mueller H. M.", "T. -H. Kim"
  refs <- stringr::str_replace_all(refs, "(?<=, [\\p{L}. ]{1,30}) [\u2013\u2014] (?=\\p{Lu}[\\p{L}' -]{1,30}, \\p{Lu})", " and ")
  refs <- stringr::str_replace_all(refs, "(?<=\\b\\p{Lu}\\.) et (?=\\p{Lu}\\p{L}+ \\p{Lu}\\.)", " and ")
  refs <- stringr::str_replace_all(refs, "(?<=\\b\\p{Lu}\\.) -(?=\\p{Lu}\\.)", "-")
  # "Lassen, D. D., &Lassen", "Triandis, H. C.& Gelfand": the names around the sign were one
  refs <- stringr::str_replace_all(refs, "(?<=[\\p{L}.,])\\s?&\\s?(?=\\p{Lu}\\p{Ll}{2})", " & ")
  # "Blanchard, 0. J.": the initial O read as a zero
  refs <- stringr::str_replace_all(refs, "(?<=\\p{Ll}, )0\\.(?= ?\\p{Lu}\\.)", "O.")
  refs <- link_names(refs)
  # Last range of pages with a space after the dash ("50:1345- 1370"): only the end is read
  refs <- stringr::str_replace(refs, "(?<=[\\s:(]\\d{1,5})\\s?([-\u2013])\\s(?=\\d{1,5}\\W*$)", "\\1")
  # anystyle replaces a long ditto mark by the FIRST author of the previous line only, and forgets the names that follow
  # the mark ("---, Orphanides, A., and V. Wieland"). A single mark is left alone by anystyle: fill_ditto() does the work.
  # Several marks ("---, ---, and L. Lang") become one, or the "and" between them is read as a name; fill_ditto() counts
  # them in the original text.
  refs <- stringr::str_replace(refs, paste0("(?=^\\s*(?:[\\p{Pd}_\u2015\u2500]\\s?){2,}(?:[\\s.,:(]|\\p{L}))", ditto_marks_regex, "\\s*"), "_ ")
  refs <- stringr::str_replace(refs, "^_ (?=[.,:])", "_")
  # A mark glued to the title or the year ('_____,"Title"', "-(1991)"): the mark and the quotation mark became the author
  refs <- stringr::str_replace(refs, "^\\s*[\\p{Pd}_\u2015\u2500][.,:]?(?=[\"\u201C\u2018'\u00AB(\\[])", "_. ")
  refs <- stringr::str_replace_all(refs, "(?<=\\b\\p{Lu}\\.)(?=\\p{Lu}\\p{Ll}{2,})", " ")
  # anystyle skips empty lines: a reference made only of "&nbsp;" would shift all those that follow
  refs[!nzchar(stringr::str_squish(refs))] <- "."
  refs
}

# HTML entities, by number ("&#8211;", "&#x2013;") and by name for the letters and marks of Western European
# texts. Unknown ones are left as they are.
decode_entities <- function(refs) {
  coded <- which(stringr::str_detect(refs, "&#?\\w+;"))
  if (length(coded) == 0) return(refs)
  x <- stringr::str_replace_all(refs[coded], "&#(?:\\d{1,7}|[xX][0-9a-fA-F]{1,6});", function(entity) {
    vapply(entity, function(e) {
      hexadecimal <- grepl("^&#[xX]", e)
      code <- strtoi(gsub("^&#[xX]?|;$", "", e), base = if (hexadecimal) 16L else 10L)
      if (is.na(code) || code < 32 || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)) return(e)
      # 128 to 159: Windows-1252 written as numbers ("&#150;" for a dash)
      if (code >= 128 && code <= 159) return(dplyr::coalesce(iconv(rawToChar(as.raw(code)), "windows-1252", "UTF-8"), e))
      intToUtf8(code)
    }, character(1), USE.NAMES = FALSE)
  })
  x <- stringr::str_replace_all(x, "&\\w+;", function(entity) dplyr::coalesce(unname(named_entities[entity]), entity))
  # "&amp;" last, and the space that does not break
  x <- stringr::str_replace_all(x, stringr::fixed("&amp;"), "&")
  refs[coded] <- stringr::str_replace_all(x, "\u00A0", " ")
  refs
}

named_entities <- local({
  latin <- c(
    "nbsp", "iexcl", "cent", "pound", "curren", "yen", "brvbar", "sect", "uml", "copy", "ordf", "laquo", "not", "shy", "reg", "macr",
    "deg", "plusmn", "sup2", "sup3", "acute", "micro", "para", "middot", "cedil", "sup1", "ordm", "raquo", "frac14", "frac12", "frac34", "iquest",
    "Agrave", "Aacute", "Acirc", "Atilde", "Auml", "Aring", "AElig", "Ccedil", "Egrave", "Eacute", "Ecirc", "Euml", "Igrave", "Iacute", "Icirc", "Iuml",
    "ETH", "Ntilde", "Ograve", "Oacute", "Ocirc", "Otilde", "Ouml", "times", "Oslash", "Ugrave", "Uacute", "Ucirc", "Uuml", "Yacute", "THORN", "szlig",
    "agrave", "aacute", "acirc", "atilde", "auml", "aring", "aelig", "ccedil", "egrave", "eacute", "ecirc", "euml", "igrave", "iacute", "icirc", "iuml",
    "eth", "ntilde", "ograve", "oacute", "ocirc", "otilde", "ouml", "divide", "oslash", "ugrave", "uacute", "ucirc", "uuml", "yacute", "thorn", "yuml"
  )
  codes <- c(
    stats::setNames(160:255, latin),
    quot = 34L, apos = 39L, lt = 60L, gt = 62L, OElig = 338L, oelig = 339L, Scaron = 352L, scaron = 353L, ndash = 8211L, mdash = 8212L,
    lsquo = 8216L, rsquo = 8217L, sbquo = 8218L, ldquo = 8220L, rdquo = 8221L, bdquo = 8222L, hellip = 8230L, lsaquo = 8249L, rsaquo = 8250L
  )
  stats::setNames(vapply(codes, intToUtf8, character(1)), paste0("&", names(codes), ";"))
})

# A series of names with initials that opens the reference, joined by a dash or by "et", "e", "y", "und": anystyle
# reads it as one name ("Faini R. - Galli G. - Rossi F.", "Carre J.-J. et Malinvaud E."). The links become "and".
# Only names with initials: "Smith - Jones" can be one surname, "Schleswig-Holstein e Amburgo" a title.
link_names <- function(refs) {
  h <- stringr::str_extract(refs, name_series_regex)
  linked <- which(!is.na(h))
  if (length(linked) == 0) return(refs)
  rest <- substring(refs[linked], nchar(h[linked]) + 1)
  h <- stringr::str_replace_all(h[linked], "\\s?[-\u2013\u2014] (?=\\p{Lu}|v[ao]n |d[aeiu] )| (?:et|e|y|und) (?=\\p{L})", " and ")
  refs[linked] <- paste0(h, rest)
  refs
}

one_name_regex <- local({
  initials <- "\\p{Lu}\\p{Ll}?\\.(?:[ -]{0,2}\\p{Lu}\\p{Ll}?\\.){0,3}"
  word <- "\\p{Lu}[\\p{L}'\u2019]+"
  surname <- paste0("(?:(?:von|van|de|der|den|di|da|du|la|le|del|della) ){0,2}", word, "(?:-", word, ")?(?: ", word, ")?")
  paste0("(?:", surname, ",? ", initials, "|", initials, " ?", surname, ")")
})
name_series_regex <- paste0("^", one_name_regex, "(?:(?:\\s?[-\u2013\u2014] |, (?:and )?| (?:and|et|e|y|und) )", one_name_regex, ")+")
