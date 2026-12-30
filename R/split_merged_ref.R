#: Lines that hold several references --------------------------------------------------------

# Propose, then check. Nearly every space before a capital, a quotation mark or a ditto mark is
# proposed. It becomes a cut only when BOTH sides look like references. Three questions:
# * how does the left side end? With pages, a year, an address, a month ("closed"); with another
#   word and a full stop ("open": a publisher or a place, but also the end of a title); with a
#   quotation mark, a semicolon or no mark ("doubtful"); with an initial or an abbreviation
#   (never cut);
# * how does the right side begin? With a "strong" head (names and a year in brackets, names and
#   a quotation, a ditto mark), a "medium" head (names, then a title or a bare year), or none
#   that is known;
# * does each side have its own date? One work has one date: when only one side has it, the two
#   sides are probably the title and the publisher of the same work.
# The weaker the head, the better the two other answers must be (see check_cut()).

#: Heads ----

.m_months <- "January|February|March|April|May|June|July|August|September|October|November|December|Spring|Summer|Autumn|Fall|Winter"

# These patterns accept more forms than those of has_second_reference() ("Campbell John, 1995",
# "Kuttner, K and I Shim", "LAFAY (G.)"): the check of the left side allows it.
.m_surname <- paste0(.surname, "(?:\\s", .surname, ")?(?:,?\\s(?:Jr|Sr|III?)\\b\\.?)?")
.m_initials <- "(?:\\p{Lu}\\p{Ll}?\\.[\\s-]{0,2}){1,4}"
.m_letters <- "\\p{Lu}{1,3}\\b(?:[\\s-]\\p{Lu}\\b){0,2}\\.?"
.m_given <- paste0("\\p{Lu}[\\p{L}-]+(?:\\s\\p{Lu}[\\p{L}-]+)?(?:\\s", .m_initials, "|\\s\\p{Lu}\\b)?")
# "Friedman, M."   "Friedman M"   "M. Friedman"   "LAFAY (G.)"
.m_initialled <- paste0(
  "(?:", .m_surname, ",?\\s(?:", .m_initials, "|", .m_letters, "|\\(", .m_initials, "\\))(?:,\\sJr\\.?)?|", .m_initials, .m_surname, ")"
)
# The same, or "Friedman, Milton"
.m_name <- paste0("(?:", .m_initialled, "|", .m_surname, ",\\s", .m_given, ")")
# "Milton Friedman"   "Milton J. Friedman"
.m_full_name <- paste0("\\p{Lu}[\\p{Ll}-]\\p{L}*\\s(?:", .m_initials, "|\\p{Lu}\\p{Ll}+\\s)?", .surname)
.m_join <- "(?:\\s?[,;]\\s?(?:(?:and|AND|&|y|et|und|e|with)\\s)?|\\s?(?:and|AND|&|y|et|und|e|with)\\s|(?<=\\p{Lu}\\.)\\s)"
# Atomic group: a name once read is not read again in another way. Without it, the time doubles with each
# name, and a line with fifty authors never ends.
.m_others <- paste0(
  "(?>", .m_join, "(?:", .m_name, "|", .m_full_name, "|\\p{Lu}{1,2}\\s", .surname, "|", .m_surname, "|others|otros)){0,40}",
  "(?:,?\\set\\.?\\sal\\.?)?(?:,?\\s[\\[(]?[Ee]ds?\\b\\.?[)\\]]?)?"
)
.m_names <- paste0("(?:", .m_name, "|", .m_full_name, ")", .m_others)
# (2022)   (March 2022)   (2018, March)   (2008a, Monthly...: the bracket is sometimes not closed
.m_dated <- paste0("(?:[(\\[](?:\\p{Lu}\\p{Ll}+\\s)?", .year, "(?:,\\s[^)]{1,20}|/\\d+)?[)\\],]|\\([Ff]orthcoming\\))")
.m_quotation <- "(?:[\u201C\u2018\"`'\u201E\u00AB]|<<|\\(\\()\\s?[\\p{Lu}\\d]"
# Three words, the first with a capital
.m_title <- "\\p{Lu}[\\p{L}'\u2019-]*[:,]?(?:\\s[\\p{L}\\d(][\\p{L}\\d'\u2019)-]*[:,]?){2}"
# Words that open a part of a reference, not a reference
.m_not_a_head <- paste0(
  "(?!(?:In|Also|Reprint\\p{L}*|Available|Accessed|Retrieved|Translat\\p{L}*|Trans|Edited|Eds?|Vol|Volume|Nos?|Nr|Issue|Pp|Part|Chap\\p{L}*|",
  "Paper|Working|Discussion|Occasional|Jg|Bd|Hg|Hrsg|Heft|Blz|Anm|Forthcoming|Unpublished|Mimeo|Revised|Originally|See|Siehe|First|Second|Third|Fourth|", .m_months, ")\\b)"
)

merged_head_regex <- c(
  # Billi, R. M. and Walsh, C. E. (2022)
  names_dated = paste0(.m_not_a_head, .m_names, "[.,:]{0,2}\\s?", .m_dated),
  # Bank of England (2015)   /   IMF (2013)
  institution_dated = paste0(
    .m_not_a_head, "(?:U\\.S\\.|\\p{Lu}[\\p{L}'\u2019&/-]*)(?:\\s(?:U\\.S\\.|[(]?[\\p{L}'\u2019&/,-]+[)]?)){0,10}",
    "(?:\\s?", .m_dated, "|[.,]\\s", .year, "[.,:]\\s?", .m_quotation, ")"
  ),
  # Leet, D., "Population...   /   Gordon. "Differential changes...
  names_quotation = paste0(.m_not_a_head, .not_a_place, "(?:", .m_names, "|", .m_surname, ")[,.:]{0,2}\\s?", .m_quotation),
  # ---. (1970)   /   ____ and R. Jones   /   -, "Condorcet's paradox. One dash and a word may be a subtitle.
  ditto = paste0(
    "(?:and\\s)?(?:[\\p{Pd}_\u2015\u2500]\\s?){2,}[.,:]?\\s?(?:[(\"\u201C\u2018\\p{Lu}\\d]|and\\s)|",
    "[\\p{Pd}_\u2015\u2500](?:,\\s|\\.?\\s?[(\\[](?:", .year, "|[Ee]d)|\\s?[\"\u201C\u2018])"
  ),
  # Roubens, M. and Vincke, Ph.: 1985, Preference modelling   /   Solow, Robert. 1993. "Feminist
  names_year_title = paste0(
    .m_not_a_head, .not_a_place, "(?:", .m_names, "[.,:]{0,2}\\s", .year, "[.,:]?\\s?", .m_quotation,
    "|", .m_initialled, .m_others, "[.,:]{0,2}\\s", .year, "[.,:]\\s", .m_title, ")"
  ),
  # Barro R. 1983. Rules,   /   Humphrey, D.: 2000,
  names_year = paste0(.m_not_a_head, .not_a_place, .m_names, "[.,:]{0,2}\\s", .year, "(?:[.,:]|\\s[\\p{Lu}'\u2018\"\u201C])"),
  # Mansergh, N., The Commonwealth experience   /   Kuttner K.N. Monetary policy surprises
  names_title = paste0(
    .m_not_a_head, .not_a_place, "(?:", .m_name, .m_others, "(?:\\s?[:,.]|\\s\\p{Pd}|(?<=\\.))\\s", .m_title,
    "|", .m_initials, .surname, "\\s\\p{Lu}\\p{Ll}+\\s(?:\\p{L}+\\s)?\\p{Ll}{2,})"
  ),
  # Joan Robinson, The rate of interest
  full_names_title = paste0(.m_not_a_head, .not_a_place, .m_full_name, .m_others, ",\\s", .m_title)
)
# Patterns at the beginning of a text; accents may be written as separate characters
at_start <- function(regex) {
  regex <- stringr::str_replace_all(regex, stringr::fixed("[\\p{L}"), "[\\p{L}\\p{M}")
  paste0("^(?:", stringr::str_replace_all(regex, stringr::fixed("\\p{Ll}+"), "[\\p{Ll}\\p{M}]+"), ")")
}
anchored_head_regex <- stats::setNames(at_start(merged_head_regex), names(merged_head_regex))
# Heads that are hardly ever found inside a reference
strong_heads <- c("names_dated", "names_year_title", "institution_dated", "names_quotation", "ditto")

#: Ends ----

# How does the text before a proposed cut end?
merged_end_regex <- c(
  # An initial or an abbreviation: never the end of a reference
  no_end = paste0(
    "(?:^|[\\s.(\u2019\\p{Pd}])(?!Co\\.)(?<!\\bD\\.\\s?)\\p{Lu}\\p{Ll}?\\.$|\\b(?:[Vv]ol|[Nn]os?|(?<!\\d\\s)pp?|Ch|ch|chap|Rev|Amer|Econ|Univ|Dept|Assn|Ser|Suppl|Mass|Conn|",
    "Proc|Inst|Int|Quart|Pol|Stat|Bull|Prof|cf|Cf|Vgl|cit|trans|Hrsg|Calif|Ill|Jan|Feb|Mar|Apr|Aug|Sept?|Oct|Nov|Dec|Abt|Publ|Stud|Res|Sci|Soc|",
    "Fin|Bus|[Ee]ds?|[Ii]n|by|and|of|the|for|d|f|[Aa]lso|[Ss]ee)[.:]?$"
  ),
  address = "(?:https?://|www\\.|10\\.\\d{4,}/)\\S*[\\p{L}\\d][.)]*$",
  year = paste0("(?<![\\d\\p{Pd}/]|\\bp\\.\\s)", .year, "(?<!s)[\\s.)\\]]*$"),
  # 211-216.   /   p. 34.   /   No. 2020/12.   /   55: 77.
  number = "\\d\\s?\\p{Pd}\\s?\\p{L}?\\d+[\\p{L}]?[\\s.)\\]]*$|(?:\\b(?:pp?|S|[Nn]os?|[Vv]ol|Nr|n\u00B0)\\.?\\s?|[,:/]\\s?)\\p{L}{0,4}\\d+[.)]*$|\\d+[.)]+$|\\d\\s(?:pp|pages)\\.$",
  quotation = "[\u201D\u2019\"'][.]?$",
  semicolon = ";$",
  # The month of an issue, an unpublished work, a series without number
  word = paste0("\\b(?:", .m_months, "|mimeo|[Ff]orthcoming|[Pp]apers?|Review|Bulletin|Journal|Press)\\)?\\.$"),
  unstopped = "[\\p{Ll}\\p{Lu}]$"
)

closed_ends <- c("address", "year", "number", "word")
# A quotation is mostly a title, with its journal to come; semicolons and words without a full
# stop are mostly inside a reference
doubtful_ends <- c("quotation", "semicolon", "unstopped")

# Name of the first pattern found in each text
first_match <- function(text, regexes) {
  found <- rep(NA_character_, length(text))
  for (name in names(regexes)) {
    left <- which(is.na(found))
    found[left[stringr::str_detect(text[left], regexes[[name]])]] <- name
  }
  found
}

#: Proposals ----

date_regex <- paste0("(?<![\\d\\p{Pd}/:])", .year, "(?![\\d\\p{Pd}/])")
list_number_regex <- "\\[\\d{1,3}\\]"
proposal_regex <- paste0(
  "(?:(?<=[.)\\]\\d;\u201D\u2019\"'])|(?<=\\d\\p{L})|(?<=(?:https?://|www\\.)\\S{4,150})|",
  # Without any mark, only before a list number, or "Cugno, F. (1979)" (one surname, initials)
  "(?<=\\p{Ll})(?=\\s(?:", list_number_regex, "\\s\\p{Lu}|", .surname, ",?\\s(?:", .m_initials, "|(?:\\p{Lu}\\b\\s?){1,3})",
  .m_others, "[.,:]{0,2}\\s?", .m_dated, ")))",
  # The number of a list, "[12]", stays with the reference that follows it
  "(?<!^", list_number_regex, ")(?<!\\s", list_number_regex, ")\\s",
  "(?=[\\p{Lu}\\p{Pd}_\u2015\u2500\"\u201C\u2018\u201E\u00AB]|", list_number_regex, "\\s|(?:de|van|von|di|du|le|la|der|del)\\s\\p{Lu}|",
  # "and ____, 2000. Comparing...": the authors of the previous reference, and others
  "and\\s[\\p{Pd}_\u2015\u2500]{2})"
)
# "London: Free Press"   "Cambridge, Mass.: MIT Press"   "Washington, D.C."
place_regex <- paste0("^(?:\\p{Lu}[\\p{L}.,]*\\s){0,3}\\p{Lu}[\\p{L}.,]*\\s?:|^(?!", .not_a_place, ")")
# A quotation or three words that may be a title without author
title_regex <- paste0(
  "^", .m_not_a_head, "(?!(?:Journal|Review|University|Press)\\b)(?:", .m_title, "|[\"\u201C\u2018\u201E\u00AB])"
)

# "Federal Reserve Bank of Dallas Working Paper Series No. 2023"   "NBER Working Paper 7426.": the
# series in which the reference on the left was published, not a title
series_regex <- paste0(
  "^(?:The\\s)?(?:[\\p{Lu}(][\\p{L}'\u2019.&)-]*\\s(?:(?:of|and|in|on|for|the|&)\\s)*){0,10}",
  "(?:(?:[Ww]orking|[Dd]iscussion|[Oo]ccasional|[Tt]echnical|[Rr]esearch|[Pp]olicy|[Ss]taff)\\s",
  "(?:[Pp]apers?|[Ss]eries|[Rr]eports?|[Mm]emorand\\p{L}+)|Commission\\sStaff\\sWorking)\\b"
)

# Is the place inside a quotation or a bracket? The first mark met after it is then a closing one:
# "Migration in the 1950s. | Seasonal markets," Journal... A mark is a closing one when it is glued
# to the word before it only: texts read by OCR often have a space after an opening mark.
inside_regex <- paste0(
  "^[^\"\u201C\u201D\u201E]*(?:\u201D|(?<=[^\\s(\\[\\p{Pd}])\"(?=[\\s,.;:)]|$))|",
  "^[^()]*\\)|^[^\\[\\]]*\\]"
)

# One row per proposed cut: the line, the place where the right side begins, and what the text
# around says. A side shorter than 15 (left) or 20 characters (right) is not a reference.
propose_cuts <- function(text) {
  spaces <- stringr::str_locate_all(text, proposal_regex)
  proposed <- tibble::tibble(
    line = rep(seq_along(text), vapply(spaces, nrow, integer(1))),
    start = as.integer(unlist(lapply(spaces, function(s) s[, "end"]))) + 1L
  )
  left <- substr(text[proposed$line], pmax(1L, proposed$start - 200L), proposed$start - 2L)
  proposed$end <- dplyr::coalesce(first_match(left, merged_end_regex), "open")
  proposed$stopped <- stringr::str_detect(left, "[.)\\]]$")
  # Most proposals stop here: the heads, which are slow to find, are looked for in the others
  proposed <- proposed[proposed$end != "no_end" & proposed$start > 16L &
    nchar(text[proposed$line]) - proposed$start >= 20L, ]

  right <- substr(text[proposed$line], proposed$start, proposed$start + 400L)
  inside <- stringr::str_detect(right, inside_regex)
  proposed <- proposed[!inside, ]
  right <- right[!inside]
  numbered_regex <- paste0("^", list_number_regex, "\\s")
  proposed$numbered <- stringr::str_detect(right, numbered_regex)
  right <- stringr::str_remove(right, numbered_regex)
  proposed$head <- dplyr::coalesce(first_match(right, anchored_head_regex), "none")
  proposed$dated <- stringr::str_detect(right, date_regex)
  proposed$named <- stringr::str_detect(right, at_start(.m_name))
  proposed$initialled <- stringr::str_detect(
    right, at_start(paste0(.m_initialled, "|", .m_surname, ",\\s\\p{Lu}\\p{Ll}+\\s", .m_initials))
  )
  proposed$quotation <- stringr::str_detect(right, paste0("^", .m_quotation))
  proposed$place <- stringr::str_detect(right, place_regex)
  proposed$title <- stringr::str_detect(right, title_regex) & !stringr::str_detect(right, series_regex)
  proposed
}

#: Checks ----

# A head alone is not a reference: "Johnson, H. G. (1957). | Factor endowments..." The long
# pattern is tried only on the texts that end with a year.
head_only_regex <- at_start(paste0(
  "(?:[\\[(]?\\d{1,3}[\\]).]+\\s)?(?:", .m_names, "|(?:[\\p{Lu}(\\p{Pd}_][\\p{L}'\u2019&.,)\\p{Pd}_-]*\\s|(?:of|for|and|the|de|do|on|in|to|&|y|e|et|und)\\s){0,14})",
  "[.,:]{0,2}\\s?(?:[(\\[]?", .year, "|", .m_dated, ")\\W*$"
))
is_head_only <- function(left) {
  candidates <- which(stringr::str_detect(left, paste0("(?:", .year, "\\S*|", .m_dated, ")\\W*$")))
  found <- logical(length(left))
  found[candidates] <- stringr::str_detect(left[candidates], head_only_regex)
  found
}

# The end of a reference, then a head: "... 12(3), 101-121. Jeppe Druedahl. 2021. | A Guide on Solving..."
# The cut before these names was refused, or not proposed; a cut after them would be wrong.
trailing_head_regex <- paste0(
  "[.)\\]\\d\u201D\u2019\"']\\s", .m_not_a_head, "(?!The\\s)", .not_a_place,
  # "Edward Elgar, 2003." is a publisher as often as an author: full names need a bracket or a full stop
  "(?:", .m_names, "[.,:]{0,2}\\s?(?:", .m_dated, "|(?<=\\.\\s)", .year, ")|", .m_initialled, .m_others, "[.,:]{0,2}\\s", .year, ")[.,:]*$"
)
ends_with_head <- function(left) {
  candidates <- which(stringr::str_detect(left, paste0("(?:", .year, "|", .m_dated, ")[.,:]*$")))
  found <- logical(length(left))
  end <- stringr::str_sub(left[candidates], -200L)
  found[candidates] <- stringr::str_detect(end, trailing_head_regex)
  found
}

# Rule that accepts each proposal, given `left`, the text since the previous cut (NA: refused)
check_cut <- function(left, proposed) {
  strong <- proposed$head %in% strong_heads
  medium <- !strong & proposed$head != "none"
  closed <- proposed$end %in% closed_ends
  doubtful <- proposed$end %in% doubtful_ends
  left_dated <- stringr::str_detect(left, date_regex)
  # Each side has a date, or none has one (when the line is cut at both ends)
  same_dating <- left_dated == proposed$dated
  # The quotation that follows a year in brackets is the title of that head
  own_title <- proposed$quotation & proposed$end == "year" & stringr::str_detect(left, "[)\\]]\\W*$")
  # A year without a full stop may be in a title ("the 2008 | Bio-Economy Conference")
  whole <- closed & !is_head_only(left) & (proposed$stopped | proposed$end != "year")
  no_head <- whole & proposed$head == "none" & proposed$end != "word" & !proposed$place

  dplyr::case_when(
    nchar(left) < 15 | is_head_only(left) ~ NA,
    # [13] Iacovone, L. and V. Zavacka, 2009...
    proposed$numbered & (strong | medium) ~ "list_number",
    doubtful ~ ifelse(strong & proposed$initialled & left_dated, "strong_head_doubtful_end", NA),
    strong & closed ~ "strong_head_closed_end",
    strong & (left_dated | proposed$named | proposed$head == "ditto") ~ "strong_head_open_end",
    medium & closed & (whole | proposed$initialled) ~ "medium_head_closed_end",
    medium & same_dating & (proposed$initialled |
      (proposed$end == "open" & proposed$named & left_dated & !proposed$place)) ~ "medium_head_open_end",
    no_head & proposed$named & proposed$stopped ~ "name_closed_end",
    no_head & proposed$title & left_dated & proposed$dated & !own_title & !ends_with_head(left) ~ "title_closed_end"
  )
}

# The first proposal of every line is checked, then the second, against the text left since the
# last accepted cut. Each round handles all the lines at once.
accept_cuts <- function(text) {
  proposed <- propose_cuts(text)
  proposed$rule <- rep(NA_character_, nrow(proposed))
  round_of <- stats::ave(proposed$line, proposed$line, FUN = seq_along)
  from <- rep(1L, length(text))
  for (round in seq_len(max(0L, round_of))) {
    rows <- which(round_of == round)
    now <- proposed[rows, ]
    rule <- check_cut(substr(text[now$line], from[now$line], now$start - 2L), now)
    proposed$rule[rows] <- rule
    from[now$line[!is.na(rule)]] <- now$start[!is.na(rule)]
  }
  cuts <- proposed[!is.na(proposed$rule), c("line", "start", "rule", "head", "end")]
  numbered <- cut_numbers(text)
  items <- cut_items(text)
  items <- rbind(numbered, items[!items$line %in% numbered$line, ])
  rbind(cuts[!cuts$line %in% items$line, ], items)
}

# "- IMF. 2023. Title. - BIS. 2024. Title.": a line that opens with the dash or the bullet of a
# list is cut before each item, and nowhere else. A dash without a full stop, a digit or a
# bracket before it is a subtitle.
item_regex <- "^[-\u2013\u2022] (?=\\p{Lu})"
cut_items <- function(text) {
  lines <- which(stringr::str_detect(text, item_regex))
  places <- stringr::str_locate_all(text[lines], "(?<=[.)\\]\\d]) [-\u2013\u2022] (?=\\p{Lu})")
  n <- vapply(places, nrow, integer(1))
  tibble::tibble(
    line = rep(lines, n), start = as.integer(unlist(lapply(places, function(x) x[, "start"]))) + 1L,
    rule = rep("item", sum(n)), head = rep(NA_character_, sum(n)), end = rep(NA_character_, sum(n))
  )
}

# "1. Barro, R. (1983)... 2. Friedman, M. (1968)...": a numbered list is cut before its numbers, and nowhere else.
cut_numbers <- function(text) {
  lines <- which(stringr::str_count(text, .item_number_regex) >= 2)
  starts <- lapply(text[lines], function(line) setdiff(list_numbers(line)$start, 1L))
  n <- lengths(starts)
  tibble::tibble(
    line = rep(lines, n), start = as.integer(unlist(starts)),
    rule = rep("list_number", sum(n)), head = rep(NA_character_, sum(n)), end = rep(NA_character_, sum(n))
  )
}

#' Cut the lines that hold several references
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Lines extracted from documents sometimes hold two or more references, or the end of one and
#' the beginning of the next. [check_ref()] flags them (`several_references`);
#' `split_merged_ref()` cuts them, and leaves whole references whole.
#'
#' @param x A character vector: each element is a line, with one reference or several.
#'
#' @details
#' Every place where a reference might end is proposed, then checked on both sides. A cut is made
#' only when the left side ends as a reference does (pages, year, address, or at least a full
#' stop after a word that is not an abbreviation) and the right side begins as one: names and a
#' year, names and a title, an institution and a year in brackets, a ditto mark, the number of a
#' list (`[12]`). A title without author is accepted only after pages, a year or an address, and
#' when each side has its own date. Nothing is cut inside a quotation or a bracket. A
#' line that opens with the dash or the bullet of a list is cut before each item, and a numbered
#' list ("1.", "(1)" or "1)") before each number, when at least three numbers follow each other
#' (two when the first opens the line).
#'
#' The rules prefer a missed cut to a wrong one, which would destroy a good reference. They miss
#' the references that begin with a title after the name of a publisher, those that follow the
#' previous one without any mark, and the names in s p a c e d letters. Lines that hold several
#' works separated by semicolons (footnotes) are mostly left whole.
#'
#' For a whole bibliography in one block, use [split_ref()], which also removes the heading and is
#' much faster on long texts.
#'
#' @return A list with one character vector of references per element of `x`, in order. No word
#'   is changed, lost or added: only repeated spaces are removed. `NA` and empty lines give
#'   `character(0)`.
#'
#' @examples
#' split_merged_ref(c(
#'   paste(
#'     "Barro, R. J. (1983). Rules, discretion and reputation. Journal of Monetary Economics,",
#'     "12, 101-121. Bank of Ruritania (2013), Annual report, Strelsau."
#'   ),
#'   "Friedman, M. (1968). The role of monetary policy. American Economic Review, 58(1), 1-17."
#' ))
#' @seealso [split_ref()], [check_ref()]
#' @export
split_merged_ref <- function(x) {
  if (!is.character(x)) {
    cli::cli_abort("{.arg x} must be a character vector, not {.cls {class(x)}}.")
  }
  text <- stringr::str_squish(dplyr::coalesce(to_utf8(x), ""))
  cuts <- accept_cuts(text)
  parts <- as.list(text)
  parts[!nzchar(text)] <- list(character(0))
  starts <- split(cuts$start, cuts$line)
  lines <- as.integer(names(starts))
  parts[lines] <- Map(function(line, start) {
    substring(line, c(1L, start), c(start - 2L, nchar(line)))
  }, text[lines], starts)
  stats::setNames(parts, names(x))
}
