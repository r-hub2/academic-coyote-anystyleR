#' Parse bibliographic references with anystyle
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Runs `anystyle parse`, which splits each reference into its fields (authors,
#' date, title, journal, volume, pages...). anystyle reads **one reference per
#' line**. Use [parse_ref_to_df()] to get a tidy data frame directly.
#'
#' @param input Either a character vector of references (one reference per
#'   element), or paths to text files holding one reference per line. `input`
#'   is taken as files when all its elements are paths of existing files. A
#'   path of a text or PDF file that does not exist is an error; paths among references give a
#'   warning.
#' @param output_dir Directory where anystyle writes the output (one file per
#'   input file, named after it; `references.<format>` when `input` holds
#'   references). If `NULL` (the default), the output is returned.
#' @param format Output format: `"json"` (the default), `"bib"`, `"csl"` or
#'   `"xml"` (anystyle's tagged XML, the format used to train models).
#' @param parser_model Path to a custom anystyle parser model, or `NULL` for
#'   the model shipped with anystyle.
#' @param overwrite Logical. Overwrite existing files in `output_dir`? Default
#'   `FALSE`.
#'
#' @details
#' Line breaks inside a reference are replaced by spaces and empty references
#' are dropped before parsing: otherwise anystyle would read them as several
#' references, or skip them, and the output would not match the input. Note
#' that anystyle replaces a ditto mark (e.g. "———" for "same author") with the
#' first author of the previous line: keep the references of a document together
#' and in order. [parse_ref_to_df()] gives all the authors.
#'
#' @return If `output_dir` is `NULL`, a character vector with one element per
#'   input file (named after it, or after the path given in `input` when two
#'   files have the same name), or a single string when `input` holds
#'   references. Otherwise, invisibly, the paths of the written files.
#'
#' @examplesIf !is.na(anystyleR::anystyle_path())
#' parse_ref("Doe, J. (2020). Title of the article. Journal Name, 13(2), 123-456.")
#'
#' txt <- system.file("extdata", "example_references.txt", package = "anystyleR")
#' parse_ref(txt, format = "bib")
#' @seealso [parse_ref_to_df()], [find_ref()]
#' @export
parse_ref <- function(input,
                      output_dir = NULL,
                      format = c("json", "bib", "csl", "xml"),
                      parser_model = NULL,
                      overwrite = FALSE) {
  format <- rlang::arg_match(format)
  check_flag(overwrite)
  check_model(parser_model)
  from_files <- is_file_input(input)
  if (!from_files) refs <- prepare_references(input)
  if (is.na(anystyle_path())) check_anystyle() # explains how to install it

  tmp_dir <- tempfile("anystyleR_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  if (from_files) {
    names <- doc_names(input)
    files <- vapply(seq_along(input), function(i) anystyle_file(input[[i]], tmp_dir, i), character(1))
  } else {
    names <- "references.txt"
    files <- file.path(tmp_dir, names)
    write_utf8(refs, files)
  }
  outputs <- prepare_output_dir(if (from_files) input else files, output_dir, format, overwrite)

  result <- stats::setNames(character(length(files)), names)
  for (i in seq_along(files)) result[[i]] <- parse_file(files[[i]], format, parser_model)
  if (!is.null(output_dir)) return(write_outputs(result, outputs, rep(TRUE, length(files)), output_dir))
  if (!from_files) result <- unname(result)
  result
}

parse_file <- function(file, format = "json", parser_model = NULL) {
  args <- c(model_args(parser_model = parser_model), "--format", format, "--stdout", "parse", file)
  paste(run_anystyle(args), collapse = "\n")
}

# Output of anystyle for references that are ready: one line each, none empty
parse_lines <- function(refs, format = "json", parser_model = NULL) {
  file <- tempfile("anystyleR_", fileext = ".txt")
  on.exit(unlink(file))
  write_utf8(refs, file)
  parse_file(file, format, parser_model)
}

# One reference per line: squish internal line breaks and blanks, drop empty
# references (with a message).
prepare_references <- function(refs, call = rlang::caller_env()) {
  if (!is.character(refs) || length(refs) == 0) {
    cli::cli_abort("{.arg input} must be a character vector of references or of file paths.", call = call)
  }
  refs <- stringr::str_squish(to_utf8(refs))
  empty <- is.na(refs) | refs == ""
  if (any(empty)) {
    cli::cli_alert_info("{sum(empty)} empty reference{?s} dropped.")
  }
  refs[!empty]
}
