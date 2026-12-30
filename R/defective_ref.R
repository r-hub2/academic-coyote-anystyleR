#: Signs that a line is not one whole reference --------------------------------------------

# Most rules read the text of the line (`full_ref`), not the parsed fields: a parser labels
# every word, so it gives plausible fields to half a reference, or to two of them. The last
# two rules read the place of the fields in the line, which the text rules cannot see. They
# are used by check_ref(), where each type is a reason to call a reference `unusable`.
#
# Two ideas limit the false alarms:
# * a new reference is recognised by its head (names, then a year, a title in quotation marks
#   or a title), and only after a text that already holds the marks of a reference. Places
#   and publishers ("Reading, MA, 1980") look like names, but nothing complete precedes them;
# * the words of a title in quotation marks say nothing about the line, which may be a valid
#   reference to "What do we know about...": quotations are removed before looking for prose.

# Type of defect of each line: a list of logical vectors.
text_defects <- function(full_ref) {
  text <- stringr::str_squish(dplyr::coalesce(as.character(full_ref), ""))
  # Numbers of lists, "[12]", are not part of the reference
  text <- stringr::str_remove(text, "^[\\[(]\\d{1,3}[\\])]\\s*")
  list(
    several_references = has_second_reference(text),
    truncated_start = stringr::str_detect(text, truncated_start_regex),
    truncated_end = stringr::str_detect(text, truncated_end_regex) | open_quotation(text),
    running_text = is_running_text(text),
    note_or_notice = is_note_or_notice(text)
  )
}

#: Names ----

# One person in the forms that a head of reference takes: "Friedman, M.", "Friedman M",
# "M. Friedman", "Friedman, Milton". `next_name` also takes the forms used after the first
# author ("Milton Friedman", "Friedman", "others").
.particle <- "(?:(?:[Dd]e|[Dd]el|[Dd]ella|[Vv]an|[Vv]on|der|den|[Dd]i|[Dd]u|[Ll]e|[Ll]a|[Ee]l|[Aa]l|ten|ter|dos|da)\\s){0,2}"
.surname <- paste0(.particle, "\\p{Lu}(?:['\u2019]\\s?\\p{Lu})?[\\p{L}'\u2019\u2010-]+")
.initials <- "(?:(?:Jr\\.?\\s)?(?:\\p{Lu}\\p{Ll}?\\.[\\s-]?){1,4}|\\p{Lu}{1,3}\\b(?:\\s\\p{Lu}\\b){0,2})"
.given <- "\\p{Lu}[\\p{L}-]+(?:\\s(?:\\p{Lu}\\.\\s?){1,2})?"
.with_initials <- paste0(
  "(?:", .surname, "(?:\\s", .surname, ")?,\\s", .initials, "|", .surname, "\\s", .initials,
  "|", .surname, ",\\s\\p{Lu}[\\p{L}-]+\\s(?:\\p{Lu}\\.\\s?){1,2}|(?:\\p{Lu}\\.[\\s-]?){1,3}", .surname, ")"
)
.person <- paste0("(?:", .with_initials, "|", .surname, ",\\s", .given, ")")
.next_name <- paste0("(?:", .person, "|(?:\\p{Lu}[\\p{Ll}-]\\p{L}*\\s|\\p{Lu}{1,2}\\.?\\s){1,3}", .surname, "|", .surname, "|others|al\\.)")
.join <- "\\s?(?:[,;]\\s?(?:(?:and|&|y|et|und|e)\\s)?|(?:and|&|y|et|und|e)\\s)"
.more_names <- paste0("(?:", .join, .next_name, "){0,12}")
.year <- "(?:1[5-9]|20)\\d{2}[a-z]?"
# (2022)   /   (August 1990)   /   (2018, March)
.year_in_brackets <- paste0("[(\\[](?:\\p{Lu}\\p{Ll}+\\s)?", .year, "(?:,\\s\\p{Lu}\\p{Ll}+)?[)\\]]")

# "Reading, MA", "Washington, D.C.", "New York": places written as names
.not_a_place <- "(?!(?:\\p{L}+\\s)?\\p{L}+,?\\s(?:MA|NY|NJ|CA|CT|IL|PA|MD|DC|UK|USA?|N\\.\\s?[YJ]|D\\.\\s?C|U\\.\\s?[KS]|Mass|Conn|Calif|Ill)\\b)(?!(?:New|San|Los|St|In)\\s)"

#: Two references in one line ----

# The previous reference ends with a full stop, a digit, a bracket or a quotation mark (not a
# semicolon: footnotes that hold several works are left out), but not with an initial ("Smith, J. K. Arrow"). A single quotation mark needs a punctuation
# mark before it, or "O' Malley" would be cut.
.after_end <- "(?:(?<=[.)\\]\"\u201D\\d])|(?<=[.,?!]['\u2019]))(?<![\\s.\\-(]\\p{Lu}\\.)(?<!^\\p{Lu}\\.)\\s(?:\\[\\d{1,3}\\]\\s)?"
.editors <- "(?:,?\\s\\(?[Ee]ds?\\.?\\)?)?"

second_reference_regex <- c(
  # Billi, R. M. and Walsh, C. E. (2022)   /   Humphrey, D.: 2000,
  names_year = paste0(
    .after_end, .not_a_place,
    "(?:", .person, .more_names, .editors, "[.,:]{0,2}\\s?", .year_in_brackets,
    "|", .with_initials, .more_names, .editors, "[.,:]{0,2}\\s", .year, "(?:[.,:]|\\s\\p{Lu}\\p{Ll}+\\s\\p{Ll})",
    "|", .surname, ",\\s", .given, "\\.?\\s", .year, "\\.\\s?[\"\u201C\u2018\\p{Lu}]",
    "|", .person, .join, .next_name, .more_names, .editors, "[.,:]{0,2}\\s", .year, "[.,:])(?!\\s?\\d)"
  ),
  # Bank of England (2015), 'Record of...
  institution_year = paste0(
    .after_end, "(?!(?:[IVXLC]+|In|Vol|No|Paper|Papers|Journal|Review|University|Press)\\b)",
    "\\p{Lu}[\\p{L}'\u2019&-]+(?:\\s[\\p{L}'\u2019&-]+){0,9}\\s\\(", .year, "\\)[,:.]?\\s?[\u2018\u201C\"'`\\p{Lu}]"
  ),
  # Leet, D., "Population...   /   Pashigian, Peter B. "Environmental...
  names_quotation = paste0(
    .after_end, .not_a_place, "(?:", .person, .more_names, "[,.:]{1,2}|", .with_initials, ")\\s?[\u201C\u2018\"]\\s?\\p{Lu}"
  ),
  # Raut L.K. Subgame perfect manipulation
  names_title = paste0(
    .after_end, .not_a_place, "(?:", .surname, "(?:\\s", .surname, ")?\\s(?:Jr\\.?\\s)?(?:\\p{Lu}\\.[\\s-]?){1,3}", .join, "){0,8}",
    .surname, "(?:\\s", .surname, ")?\\s(?:Jr\\.?\\s)?(?:\\p{Lu}\\.-?){1,3}\\s\\p{Lu}\\p{L}*(?:\\s\\p{L}[\\p{L}-]+)?\\s\\p{Ll}[\\p{Ll}-]+"
  ),
  # K. Ritter, Zum Problem der
  initials_title = paste0(
    .after_end, "(?:\\p{Lu}\\.[\\s-]?){1,3}", .surname, ",\\s\\p{Lu}\\p{L}+(?:\\s\\p{L}+){0,2}\\s\\p{Ll}{2,}"
  ),
  # ---. (1970)   /   ____, "Condorcet's paradox   /   -, "Variable returns
  ditto = paste0(.after_end, "(?:(?:[\\p{Pd}_]\\s?){3,}[.,:]?\\s?[(\"\u201C\u2018\\p{Lu}\\d]|[\\p{Pd}_](?:,\\s?[\"\u201C\u2018]|\\.?\\s?\\(", .year, "\\)))")
)

# Is there a head of reference after a text that already looks like a reference (a year that
# is not in a range, pages, a volume)? The table has a row per head found.
has_second_reference <- function(text) {
  found <- logical(length(text))
  for (regex in second_reference_regex) {
    left <- which(!found)
    heads <- stringr::str_locate_all(text[left], regex)
    row <- rep(left, vapply(heads, nrow, integer(1)))
    if (length(row) == 0) next
    before <- substr(text[row], 1, unlist(lapply(heads, function(h) h[, "start"])) - 1L)
    complete <- nchar(before) >= 20 & stringr::str_detect(before, complete_regex) & !stringr::str_detect(before, "\\b[Ii]n:?$") &
      # "In The Economics of New Goods, ed. T. F. Bresnahan and R. J. Gordon", not "2nd ed. Rogerson, R."
      !(stringr::str_detect(before, "\\b[Ee]ds?\\.$") & !stringr::str_detect(before, edition_regex))
    found[row[complete]] <- TRUE
  }
  found
}
edition_regex <- stringr::regex("(?:\\d|\\d(?:st|nd|rd|th)|first|second|third|fourth|fifth|sixth|rev(?:ised|\\.)?|new|enl(?:arged|\\.)?|int(?:ernational|l\\.?))\\s+ed\\.$", ignore_case = TRUE)
complete_regex <- paste0(
  "(?<![\\d\\p{Pd}])", .year, "(?![\\d\\p{Pd}])|\\d\\s?\\p{Pd}\\s?\\d|",
  "\\b(?:[Vv]ol|[Nn]o|[Pp]p?)\\.?\\s?\\d|[.,][\"\u201D\u2019']|[\"\u201D\u2019'][.,]|\\b(?:Press|Journal|Review|Papers?|mimeo|Publish\\p{Ll}+)\\b"
)

#: Cut references ----

# Starts in the middle: a lower-case word that is neither a particle of a name nor a mark
# used by some lists, a closing mark, or a year in brackets without a ditto mark before it
truncated_start_regex <- paste0(
  "^(?!(?:de|del|della|dell|des|van|von|vom|der|den|di|du|le|la|el|al|ten|ter|dos|da|zu|zur|af|av|in|et|e|d|l|a|an|www|https?)\\b)\\p{Ll}{2,}[\\s,.]|",
  "^[,;:)\\]\u201D]|^\\(", .year, "\\)"
)

# Ends in the middle: a comma, a hyphen after a word, a word that calls for another one
truncated_end_regex <- "[,:]$|\\p{Ll}{3}-$|\\s(?:of|the|and|in|for|to|an?|on|with|from|by|at|its|und|der|et|de|&)$|(?<!\\d)\\s(?:[Vv]ol|[Nn]o|[Pp]p)\\.?$"

# A last quotation mark that opens and is not closed by any mark (only the curved double
# quotation marks tell an opening from a closing one)
open_quotation <- function(text) stringr::str_detect(text, "(?:^|[\u201D\"])[^\u201C]*\u201C[^\u201D\u201C\"\u2019']*$")

#: Running text ----

quotation_regex <- "[\u201C\"\u2018\u201E\u00AB][^\u201D\"\u00BB]{3,300}[\u201D\"\u2019\u00BB]"
# Words of sentences: conjugated verbs, pronouns. In lower case: titles have capitals in English
sentence_regex <- paste0(
  "\\b(?:is|are|was|were|be|been|has|have|had|does|did|we|they|their|he|his|it|its|these|those|this|which|that|",
  "would|will|may|might|can|could|should|not|only|also|there|such|who|than|because|however|both)\\b"
)

# Questions are removed too: they are titles ("Why are there so many banks?")
# A verb in the first words, before any mark: "The approach is based on Lewis, K., ..."
first_words_regex <- "^[^,.:;\\d(\"\u201C\u2018]{3,80}\\s(?:is|are|was|were|has|have)\\s\\p{Ll}"

is_running_text <- function(text) {
  # "See Wiles, P. ..." is a valid reference
  text <- stringr::str_remove(text, "^(?:[Ss]ee|[Cc]f\\.?)\\s(?:also\\s)?")
  text <- paste0(tolower(substr(text, 1, 1)), substring(text, 2))
  text <- stringr::str_remove_all(stringr::str_remove_all(text, quotation_regex), "[^.?]*\\?")
  n_words <- function(x) {
    vapply(stringr::str_extract_all(x, sentence_regex), function(w) length(unique(w)), integer(1))
  }
  n_words(stringr::str_remove(text, paste0("\\b", .year, "\\b.*$"))) >= 2 | n_words(text) >= 4 |
    stringr::str_detect(text, first_words_regex)
}

#: Notes of tables, contact details, disclaimers ----

notice_regex <- stringr::regex(paste0(
  "^(?:notes?|sources?)\\s?:|\\*{3}|\\bstandard errors (?:are|in)\\b|\\bin (?:basis points|per ?cent|percentage points)\\b|",
  "\\ball rights reserved\\b|\\bviews expressed\\b|\\berrors are (?:my|our) own\\b|\\bcorresponding author\\b"
), ignore_case = TRUE)
email_regex <- "[\\w.-]+@[\\w-]+\\.\\w"

is_note_or_notice <- function(text) {
  # "p-values" and an address are found in titles and in where to ask for a report: only without a year
  stringr::str_detect(stringr::str_remove_all(text, quotation_regex), notice_regex) |
    (stringr::str_detect(text, paste0(email_regex, "|\\b(?i:p-values?)\\b")) & !stringr::str_detect(text, paste0("\\b", .year, "\\b")))
}

#: Short citations ----

# "Phillips (1978).", "Gera, Gu and Lee 1998a", "Phillips (1978, 12)", "See Bank of England
# (2010)": at most three names, or an institution before a year in brackets, and nothing after
.cited_year <- paste0(.year, "(?:[,:]\\s?(?:pp?\\.\\s?)?\\d+(?:\\s?[-\u2013]\\s?\\d+)?)?")
.short_name <- paste0("(?:", .person, "|(?:\\p{Lu}\\.?\\s?){0,3}", .surname, ")")
short_citation_regex <- paste0(
  "^(?:[Ss]ee\\s|[Cc]f\\.?\\s)?(?:",
  .short_name, "(?:", .join, .short_name, "){0,2}(?:,?\\set al\\.?)?,?\\s?[(\\[]?", .cited_year,
  "|\\p{Lu}[\\p{L}'\u2019&-]+(?:\\s[\\p{L}'\u2019&-]+){0,8}\\s[(\\[]", .cited_year,
  ")[)\\]]?\\W*$"
)

#: Order of the parsed fields ----

# In a whole reference the authors open the line; title, container and pages follow. When an
# author, a title or a second title is found AFTER the pages, one reference has ended and
# another begins. This finds second references whose head has no form known above.

# Start and end of a value in its line (NA when it is not there as such: a field may have
# been corrected by clean_ref()). Values under four characters are found anywhere: ignored.
locate_value <- function(text, value) {
  value <- stringr::str_squish(as.character(value))
  value[nchar(value) < 4] <- NA_character_
  place <- stringi::stri_locate_first_fixed(text, value)
  list(start = place[, 1], end = place[, 2])
}

# Is `x` after `y`? FALSE when one of them is not known.
is_after <- function(x, y) (x > y) %in% TRUE



# A later edition, a translation or the book under review also bring a second title, year or
# list of names in the same reference.
same_work_regex <- "\\b(re-?print|re-?issue|translat|transl\\.|trans\\.|original|first published|review of|r\u00e9\u00e9d|traduction|traduit|\u00fcbers|neudruck)"
fields_out_of_order <- function(data, text) {
  column <- function(name) if (name %in% names(data)) as.character(data[[name]]) else rep(NA_character_, nrow(data))
  names_listed <- dplyr::coalesce(column("authors"), column("first_author"))
  first <- locate_value(text, stringr::str_extract(names_listed, "^[^,;]+"))
  last <- locate_value(text, stringr::str_extract(names_listed, "(?<=; )[^,;]+(?=(,[^;]*)?$)"))
  # An editor put in the place of a missing author stands after the title
  first$start[stringr::str_detect(data$flag, "editor_as_first_author") %in% TRUE] <- NA
  title <- locate_value(text, data$title)
  container <- locate_value(text, column("container_title"))
  # An institution is often the author and the name of its own series
  container$end[stringr::str_detect(names_listed, stringr::fixed(column("container_title"))) %in% TRUE |
    (container$start == first$start) %in% TRUE] <- NA
  second_title <- locate_value(text, stringr::str_remove(column("other_title"), " \\|.*"))
  # The last occurrence of the first page: the same number may be a volume before
  page <- column("first_page")
  page <- stringi::stri_locate_last_regex(text, ifelse(is.na(page), NA, paste0("\\b\\Q", page, "\\E\\b")))[, 1]
  second_year <- stringr::str_extract(column("other_date"), "\\b(1[5-9]|20)\\d{2}")
  other_year <- (second_year != as.character(data$year)) %in% TRUE

  # The end of a reference, then the beginning of another
  order_broken <- is_after(first$start, container$end) | is_after(first$start, page) |
    is_after(title$start, page)
  # A whole reference, then another. Editors come after the title too: a last author there
  # counts only after the pages, or with a second year.
  second_block <- is_after(second_title$start, page) | is_after(last$start, page) |
    ((is_after(second_title$start, container$end) | is_after(last$start, title$end)) & other_year)
  (order_broken | second_block) &
    !stringr::str_detect(text, stringr::regex(same_work_regex, ignore_case = TRUE))
}

#: Running text, with the parsed fields ----

# Verbs and pronouns of a sentence. Titles have some too ("What is money?"): they count only
# out of quotation marks and of an opening question, and when they are inside a name or when
# the line has no author, nor both a container and pages (an anonymous article).
verb_regex <- stringr::regex(paste0(
  "\\b(is|are|was|were|has|have|had|been|does|did|would|will|could|should|can|may|we|our|it|they|he|",
  "these|see|ist|sind|wird|wurden?|befindet|hat|sont|\u00e9tait|\u00e8|sono)\\b"
))

text_without_author <- function(data, text) {
  unquoted <- stringr::str_remove_all(text, "[\"\u201c][^\"\u201d]*[\"\u201d]|^[^.?]*[?]")
  missing_field <- function(name) if (name %in% names(data)) is.na(data[[name]]) else rep(TRUE, nrow(data))
  (stringr::str_detect(unquoted, verb_regex) & missing_field("first_author") & missing_field("editors") &
    (missing_field("container_title") | missing_field("first_page"))) |
    stringr::str_detect(data$first_author, verb_regex) %in% TRUE
}
