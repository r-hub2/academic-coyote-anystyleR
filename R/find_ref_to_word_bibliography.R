#' Build a Word bibliography from references found or parsed by anystyle
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Finds the references of a document ([find_ref_to_word_bibliography()]) or
#' parses references you already have ([parse_ref_to_word_bibliography()]),
#' and writes them as a formatted bibliography in a Word document, in the
#' citation style of your choice. Useful to recover the bibliography of an old
#' text, or to restyle a list of references for a manuscript.
#'
#' @param input For [find_ref_to_word_bibliography()], the path of one PDF or
#'   text document. For [parse_ref_to_word_bibliography()], a character vector
#'   of references or the path of one text file with one reference per line.
#' @param output_file Path of the Word document to write (`.docx`). There is no
#'   default: nothing is written without a path. A relative path starts from the
#'   working directory.
#' @param csl Optional path to a Citation Style Language file (`.csl`, see
#'   <https://www.zotero.org/styles>) giving the style of the bibliography.
#'   By default, pandoc's style (Chicago author-date).
#' @param overwrite Logical. Replace `output_file` if it exists? Default
#'   `FALSE`.
#' @inheritParams find_ref
#'
#' @details
#' anystyle writes the references as BibTeX in a temporary file; pandoc (2.11 or
#' later) formats them
#' with citeproc (`nocite: '@*'` puts every reference in the bibliography). pandoc
#' is looked for on the `PATH`, then in RStudio and in Quarto, which ship it.
#' The authors are those corrected by [clean_ref()] (institutions, ditto marks,
#' particles); the other fields are those of anystyle. The quality of the result
#' depends on the parsing: check it, for instance with [find_ref_to_df()], before
#' using it in a manuscript. Some styles, among which the default one, put capitals
#' to titles as in English: check the titles in other languages.
#'
#' @return Invisibly, the path of the Word document.
#'
#' @examplesIf nzchar(Sys.which("pdftotext")) && !is.na(anystyleR::anystyle_path()) && nzchar(Sys.which("pandoc"))
#' pdf <- system.file("extdata", "example_doc_1.pdf", package = "anystyleR")
#' output_file <- file.path(tempdir(), "bibliography.docx")
#' find_ref_to_word_bibliography(pdf, output_file = output_file, overwrite = TRUE)
#' # `csl = "apa.csl"` gives the APA style, with the file of this style from Zotero's repository
#' @export
find_ref_to_word_bibliography <- function(input,
                                          output_file,
                                          csl = NULL,
                                          layout = TRUE,
                                          overwrite = FALSE,
                                          solo = FALSE,
                                          finder_model = NULL,
                                          parser_model = NULL) {
  if (length(input) != 1) {
    cli::cli_abort("{.arg input} must be the path of one document, not {length(input)}.")
  }
  check_files(input, ext = c("pdf", "txt"))
  check_flag(layout)
  check_csl(csl)
  output_file <- check_word_output(output_file, overwrite)
  found <- find_ref(input, format = "ref", layout = layout, solo = solo, finder_model = finder_model, parser_model = parser_model)
  bib <- clean_bibtex(strsplit(found, "\n", fixed = TRUE)[[1]], parser_model)
  write_word_bibliography(bib, output_file, csl)
}

#' @rdname find_ref_to_word_bibliography
#' @export
parse_ref_to_word_bibliography <- function(input,
                                           output_file,
                                           csl = NULL,
                                           overwrite = FALSE,
                                           parser_model = NULL) {
  files <- is_file_input(input)
  if (files && length(input) > 1) {
    cli::cli_abort("{.arg input} must be the path of one text file, not {length(input)}.")
  }
  check_csl(csl)
  check_model(parser_model)
  output_file <- check_word_output(output_file, overwrite)
  bib <- clean_bibtex(prepare_references(if (files) read_utf8(input) else input), parser_model)
  write_word_bibliography(bib, output_file, csl)
}

check_csl <- function(csl, call = rlang::caller_env()) {
  if (is.null(csl)) return(invisible(NULL))
  check_string(csl, call = call)
  if (!file.exists(csl) || dir.exists(csl)) cli::cli_abort("The CSL file {.file {csl}} does not exist.", call = call)
}

# The path is made absolute: pandoc runs in a temporary directory, where a relative path would
# be written, then deleted.
check_word_output <- function(output_file, overwrite, call = rlang::caller_env()) {
  check_flag(overwrite, call = call)
  if (rlang::is_missing(output_file) || is.null(output_file)) {
    cli::cli_abort("{.arg output_file} is needed: the path of the {.file .docx} file to write.", call = call)
  }
  check_string(output_file, call = call)
  if (!grepl("\\.docx$", output_file, ignore.case = TRUE)) {
    cli::cli_abort("{.arg output_file} must end with {.file .docx}.", call = call)
  }
  folder <- dirname(path.expand(output_file))
  if (!dir.exists(folder)) {
    cli::cli_abort("The directory {.file {folder}} does not exist.", call = call)
  }
  output_file <- file.path(normalizePath(folder, winslash = "/"), basename(output_file))
  if (file.exists(output_file) && !overwrite) {
    cli::cli_abort(c(
      "{.file {output_file}} already exists.",
      "i" = "Use {.code overwrite = TRUE} to replace it."
    ), call = call)
  }
  output_file
}

write_word_bibliography <- function(bib, output_file, csl = NULL, call = rlang::caller_env()) {
  bib <- paste(bib, collapse = "\n")
  if (!nzchar(trimws(bib))) {
    cli::cli_abort("anystyle found no reference: no bibliography to write.", call = call)
  }
  pandoc <- pandoc_command()
  if (is.null(pandoc)) {
    cli::cli_abort("pandoc (or Quarto, which ships it) is needed to write the Word document: {.url https://pandoc.org/installing.html}.", call = call)
  }
  tmp <- tempfile("anystyleR_bib_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  bib_file <- file.path(tmp, "references.bib")
  md_file <- file.path(tmp, "bibliography.md")
  write_utf8(bib, bib_file)
  write_utf8(c("---", "nocite: '@*'", "---", "", "# References", ""), md_file)

  args <- c(
    pandoc[-1], md_file, "--to", "docx", "--output", output_file,
    "--citeproc", "--bibliography", bib_file, if (!is.null(csl)) c("--csl", normalizePath(csl))
  )
  cli::cli_progress_step("Writing the bibliography with pandoc")
  err <- suppressWarnings(system2(pandoc[[1]], quote_args(args), stdout = TRUE, stderr = TRUE))
  status <- attr(err, "status")
  if (!is.null(status) && status != 0) {
    reason <- paste(utils::head(err[nzchar(err)], 3), collapse = " ")
    cli::cli_abort(c(
      "pandoc could not write the bibliography (exit status {status}).",
      "x" = if (nzchar(reason)) "{reason}",
      "i" = if (!is.null(csl)) "Is {.file {csl}} a style of the Citation Style Language?"
    ), call = call)
  }
  cli::cli_progress_done()
  if (!file.exists(output_file)) {
    cli::cli_abort("pandoc did not write {.file {output_file}}.", call = call)
  }
  cli::cli_alert_success("Bibliography written in {.file {output_file}}.")
  invisible(output_file)
}

# How to call pandoc: the program, then its first arguments ("quarto pandoc" runs the pandoc
# shipped with Quarto). NULL when there is none.
pandoc_command <- function() {
  programs <- c(Sys.which("pandoc"), Sys.which(file.path(Sys.getenv("RSTUDIO_PANDOC", "no_rstudio"), "pandoc")))
  programs <- programs[nzchar(programs)]
  if (length(programs) > 0) return(programs[[1]])
  quarto <- c(Sys.which(Sys.getenv("QUARTO_PATH", "quarto")), Sys.which("quarto"))
  quarto <- quarto[nzchar(quarto)]
  if (length(quarto) > 0) return(c(quarto[[1]], "pandoc"))
  NULL
}

#' BibTeX of anystyle, with the authors corrected by clean_ref() (internal)
#'
#' anystyle reads institutions as persons ("Bank of England" gives "England, Bank"), forgets the particles
#' of names and gives a ditto mark the first of the previous authors only. The authors of each entry are
#' replaced by those of [parse_ref_to_df()], and so is the title when it was the institution.
#' @return A string of BibTeX, whose special characters are escaped.
#' @noRd
clean_bibtex <- function(refs, parser_model = NULL) {
  refs <- stringr::str_squish(refs)
  refs <- refs[nzchar(refs)]
  if (length(refs) == 0) return("")
  data <- parse_ref_to_df(refs, parser_model = parser_model)
  bib <- escape_bibtex(parse_lines(normalise_for_parsing(refs), "bib", parser_model))
  entries <- stringr::str_split(bib, "\n(?=@)")[[1]]
  if (length(entries) != nrow(data)) {
    cli::cli_warn("The authors of the bibliography are those of anystyle, without the corrections of {.fn clean_ref}.")
    return(bib)
  }
  authors <- mapply(bibtex_names, data$author, data$et_al)
  entries <- set_bibtex_field(entries, "author", authors)
  institution <- stringr::str_detect(data$flag, "institutional_author") %in% TRUE
  entries[institution] <- set_bibtex_field(entries[institution], "title", escape_latex(data$title[institution]))
  paste(entries, collapse = "\n")
}

# "von Last, Jr, First and {Bank of England}": institutions in braces, or their words are read as names
bibtex_names <- function(names, et_al = FALSE) {
  if (nrow(names) == 0) return(NA_character_)
  part <- function(field) escape_latex(dplyr::coalesce(names[[field]], ""))
  family <- stringr::str_squish(paste(part("particle"), part("family")))
  person <- paste0(family, ifelse(nzchar(part("suffix")), paste0(", ", part("suffix")), ""), ifelse(nzchar(part("given")), paste0(", ", part("given")), ""))
  person <- ifelse(nzchar(family), person, part("given"))
  person <- ifelse(is.na(names$literal), person, paste0("{", part("literal"), "}"))
  paste(c(person, if (isTRUE(et_al)) "others"), collapse = " and ")
}

# Replace a field of each entry, add it, or remove it when `value` is NA
set_bibtex_field <- function(entries, field, value) {
  entries <- stringr::str_remove(entries, paste0("\n\\s*", field, " = \\{.*\\}(,?)(?=\n)"))
  new <- !is.na(value)
  entries[new] <- vapply(which(new), function(i) sub("\n", paste0("\n  ", field, " = {", gsub("\\", "\\\\", value[[i]], fixed = TRUE), "},\n"), entries[[i]]), character(1))
  entries
}

# anystyle writes the text of the fields as it is, but pandoc reads BibTeX as LaTeX: a "%"
# starts a comment there and cuts the title. URLs and DOIs are read literally.
escape_bibtex <- function(bib) {
  lines <- strsplit(bib, "\n", fixed = TRUE)[[1]]
  field <- stringr::str_match(lines, "^(\\s*([\\w-]+) = \\{)(.*)(\\},?)$")
  text <- !is.na(field[, 1]) & !tolower(field[, 3]) %in% c("url", "doi")
  lines[text] <- paste0(
    field[text, 2],
    escape_latex(field[text, 4]),
    field[text, 5]
  )
  paste(lines, collapse = "\n")
}

# An unbalanced brace or a final backslash would make pandoc fail on the whole bibliography
escape_latex <- function(x) {
  special <- c(
    "\\" = "\\textbackslash{}", "{" = "\\textbraceleft{}", "}" = "\\textbraceright{}", "~" = "\\textasciitilde{}",
    "%" = "\\%", "$" = "\\$", "#" = "\\#", "&" = "\\&", "_" = "\\_"
  )
  stringr::str_replace_all(x, "[\\\\{}~%$#&_]", function(m) unname(special[m]))
}
