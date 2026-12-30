#' Split a flattened bibliography into references
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' anystyle needs one reference per line. Text extracted from scanned
#' journals (OCR), from databases or from some PDFs often holds a whole
#' bibliography in one block, without line breaks, and `anystyle find` finds
#' nothing in it. `split_ref()` cuts such a block into references with rules
#' on where a reference starts.
#'
#' @param x A character vector: each element is a block of text holding one
#'   or several references.
#' @param heading Logical. Remove a leading heading ("References",
#'   "Bibliography", "Works cited"...)? Default `TRUE`.
#' @param min_chars Integer. Segments shorter than this are glued back to the
#'   previous reference (a cut inside an author list, a page number...).
#'   The first segment is kept as it is. Default 25.
#'
#' @details
#' A reference is taken to start, after the end of the previous one (a full
#' stop, a digit, a closing bracket or quotation mark), with
#' * an author written "Family, I." or "Family, Given" (also in capitals:
#'   "GRETHER, DAVID");
#' * an author written "Family I." or "Family IJ" (Vancouver and some
#'   economics styles);
#' * a ditto mark ("-----", "---.", "———") that stands for the author of the
#'   previous reference;
#' * a number in square brackets, such as `[12]`.
#'
#' In a numbered list ("1.", "(1)" or "1)"), the references are cut before each number and keep
#' it. A number alone may be a volume or a page: only numbers that follow each other are used.
#' Numbers without any mark ("1 Barro, R.") are not recognised.
#'
#' Rules like these are wrong when a publisher or a place looks like an
#' author ("Cambridge, Mass.") and miss references that start with a
#' title or an institution. They were checked on the references of Scopus
#' articles joined into one block, where the true boundaries are known (see
#' the article "How good is the parsing?"). Check the result before relying
#' on it, and prefer one reference per line when you can get it.
#'
#' @return A list with one character vector of references per element of `x`.
#'
#' @examples
#' block <- paste(
#'   "References Barro, R. J. (1983). Rules, discretion and reputation.",
#'   "Journal of Monetary Economics, 12, 101-121. Friedman, M. (1968).",
#'   "The role of monetary policy. American Economic Review, 58(1), 1-17.",
#'   "---. (1970). A theoretical framework for monetary analysis."
#' )
#' split_ref(block)
#' @seealso [parse_ref_to_df()], whose `split` argument calls this function.
#' @export
split_ref <- function(x, heading = TRUE, min_chars = 25) {
  if (!is.character(x)) {
    cli::cli_abort("{.arg x} must be a character vector, not {.cls {class(x)}}.")
  }
  check_flag(heading)
  if (!is.numeric(min_chars) || length(min_chars) != 1 || is.na(min_chars) || min_chars < 0) {
    cli::cli_abort("{.arg min_chars} must be a number, 0 or more.")
  }
  lapply(to_utf8(x), split_one, heading = heading, min_chars = min_chars)
}

# Name parts: a family name with optional particle.
.family <- "(?:(?:de|del|della|van|von|der|den|di|du|le|la|el|al|ten|ter|dos|da)\\s)?\\p{Lu}[\\p{L}'\u2019\\-]+"
.start_regex <- paste0(
  "(?:",
  # Family, I.  /  Family, Given
  .family, ",\\s+\\p{Lu}(?:\\.|\\p{Ll}+)",
  # FAMILY, GIVEN
  "|\\p{Lu}{2,}[\\p{Lu}'\u2019\\-]*,\\s+\\p{Lu}",
  # Family I.  /  Family IJ,  /  Family I J
  "|", .family, "\\s+\\p{Lu}{1,3}(?:[.,\\s]|$)",
  # I. Family  (initials first, Vancouver-like or note style)
  "|(?:\\p{Lu}\\.\\s?){1,3}", .family, "(?![\\p{L}.])",
  # ditto mark
  "|[\\p{Pd}_\u2015\u2500]{2,}\\.?",
  "|\\p{Pd}\\s?(?:\\(|\\.)",
  # [12]
  "|\\[\\d{1,3}\\]",
  ")"
)
# The previous reference ends with a full stop, a digit, a closing bracket or
# quotation mark, but not with a single initial (a cut inside "J. L. Smith") nor
# with the number of the next one ("[12] Smith, J.").
.boundary_regex <- paste0("(?<=[.)\\]\"\u201D\u2019'\\d])(?<!\\s\\p{Lu}\\.)(?<!^\\p{Lu}\\.)(?<!\\s\\[\\d{1,3}\\])(?<!^\\[\\d{1,3}\\])\\s+(?=", .start_regex, ")")
# A lower-case word after the heading means a title ("Sources of economic growth"), except the particle of a name.
.heading_regex <- paste0(
  "^\\s*(?i:references?(?:\\s+(?:and notes|cited|list))?|(?:selected|list of) references|(?:selected )?bibliography|bibliographie|literature(?: cited)?|",
  "works cited|sources|r\u00E9f\u00E9rences(?: bibliographiques)?|literatur(?:verzeichnis)?|referencias(?: bibliogr\u00E1ficas)?|bibliograf[i\u00ED]a|",
  "riferimenti bibliografici)\\s*[:.]?\\s+(?=[^\\p{Ll}]|(?:de|del|della|van|von|der|den|di|du|la|le)\\s\\p{Lu})"
)

# Numbers of a list: "12.", "(12)" or "12)" after the end of a reference and before a capital or a quotation mark
.item_number_regex <- "(?:^|(?<=[.)\\]\"\u201D\u2019'\\d]\\s))\\(?\\d{1,3}[.)](?=\\s+[\"\u201C\u2018\\p{Lu}])"

#' Numbers that make a list (internal)
#'
#' "12." may be a volume or a page. The numbers of a list follow each other: the longest series that grows by one is
#' kept, with gaps of one or two numbers misread. Three numbers make a list, or two when the first opens the text.
#' @return A data frame: `start` of each number in `text`, its value `number`; no row when there is no list.
#' @noRd
list_numbers <- function(text) {
  none <- data.frame(start = integer(0), number = integer(0))
  found <- stringr::str_locate_all(text, .item_number_regex)[[1]]
  if (nrow(found) < 2) return(none)
  number <- as.integer(stringr::str_extract(substring(text, found[, 1], found[, 2]), "\\d+"))
  best <- integer(0)
  # A list begins near the beginning of the text: the first numbers are tried
  for (first in seq_len(min(5L, length(number)))) {
    kept <- first
    for (i in seq_along(number)[-seq_len(first)]) {
      step <- number[[i]] - number[[kept[[length(kept)]]]]
      # A gap is accepted only when the next number of the list does not come later
      if (step == 1L || (step %in% 2:3 && !any(number[-seq_len(i)] == number[[kept[[length(kept)]]]] + 1L))) kept <- c(kept, i)
    }
    if (length(kept) > length(best)) best <- kept
  }
  consecutive <- sum(diff(number[best]) == 1L)
  enough <- consecutive >= 2 || (consecutive == 1 && length(best) == 2 && found[best[[1]], 1] == 1L)
  # In a bibliography without numbers, volumes and pages may follow each other by chance, far apart: the items
  # of a list have the length of a reference (at most 300 characters in the lists of old journals that were read)
  if (!enough || stats::median(diff(found[best, 1])) > 400) return(none)
  data.frame(start = unname(found[best, 1]), number = number[best])
}

split_one <- function(text, heading, min_chars) {
  if (is.na(text)) return(character(0))
  text <- stringr::str_squish(text)
  if (heading) text <- stringr::str_remove(text, .heading_regex)
  if (!nzchar(text)) return(character(0))
  items <- list_numbers(text)
  if (nrow(items) == 0) return(split_unnumbered(text, min_chars))
  starts <- unique(c(1L, items$start))
  parts <- stringr::str_trim(substring(text, starts, c(starts[-1] - 1L, nchar(text))))
  number <- c(if (items$start[[1]] > 1) NA, items$number)
  # A reference followed by the next number is whole. The others may hold several: what precedes the list, the
  # last one, those before a number that is missing or misread, and those that are too long.
  whole <- (dplyr::lead(number) == number + 1L) %in% TRUE & nchar(parts) <= 500
  unlist(lapply(seq_along(parts), function(i) {
    if (whole[[i]]) return(parts[[i]])
    label <- if (is.na(number[[i]])) "" else stringr::str_extract(parts[[i]], "^\\(?\\d{1,3}[.)]\\s+")
    pieces <- split_unnumbered(substring(parts[[i]], nchar(label) + 1L), min_chars)
    pieces[[1]] <- paste0(label, pieces[[1]])
    pieces
  }))
}

split_unnumbered <- function(text, min_chars) {
  cuts <- stringr::str_locate_all(text, .boundary_regex)[[1]]
  if (nrow(cuts) == 0) return(text)
  starts <- c(1L, cuts[, "end"] + 1L)
  ends <- c(cuts[, "start"] - 1L, nchar(text))
  parts <- substring(text, starts, ends)
  # Glue too short segments back to the previous reference.
  out <- character(0)
  for (p in parts) {
    if (length(out) > 0 && nchar(p) < min_chars) {
      out[[length(out)]] <- paste(out[[length(out)]], p)
    } else {
      out <- c(out, p)
    }
  }
  out
}
