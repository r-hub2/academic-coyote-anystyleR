#' Find bibliographic references in documents with anystyle
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Runs `anystyle find` on PDF or text documents: anystyle locates the
#' bibliography (and, optionally, references outside it), segments it into
#' references and parses them. Use [find_ref_to_df()] to get a tidy data frame
#' directly.
#'
#' @param input Character vector of paths to PDF (`.pdf`) or text (`.txt`)
#'   documents.
#' @param output_dir Directory where anystyle writes one file per document
#'   (named after the document, with the extension of `format`; nothing is
#'   written for a document without references). It is created if needed. If
#'   `NULL` (the default), nothing is written and the output is returned.
#' @param format Output format: `"json"` (CSL-like JSON, the default), `"ref"`
#'   (one reference per line, as printed), `"bib"` (BibTeX), `"csl"` (CSL-JSON),
#'   `"xml"` (anystyle's tagged XML), `"txt"` (the extracted text) or `"ttx"`
#'   (the text with the label given by the finder to each line: useful to see
#'   why some references were missed). Like the other formats, `"txt"` and `"ttx"`
#'   are empty when anystyle finds no reference in the document.
#' @param layout Logical. If `TRUE` (the default), the text of PDFs is
#'   extracted with its layout (`pdftotext -layout`). Set it to `FALSE` for
#'   documents in several columns, whose lines are otherwise interleaved.
#' @param solo Logical. If `TRUE`, anystyle also returns references found
#'   outside reference sections (e.g. in footnotes). Default `FALSE`.
#' @param finder_model,parser_model Paths to custom anystyle models (`.mod`
#'   files created with `anystyle train`), or `NULL` for the models shipped
#'   with anystyle.
#' @param overwrite Logical. Overwrite existing files in `output_dir`? Default
#'   `FALSE`, in which case existing files make the function fail before
#'   anything is run.
#'
#' @return If `output_dir` is `NULL`, a named character vector with one element
#'   per document (named after the file, or after the path given in `input` when
#'   two files have the same name), holding the whole output of anystyle: an empty
#'   string when no reference is found, `NA` when the document
#'   cannot be read. Otherwise, invisibly, the paths of the written files.
#'
#' @details
#' anystyle looks for a bibliography in the text of a document, for instance
#' lines that follow a heading "References". It finds nothing in a file that
#' holds only a list of references, one per line: use [parse_ref()] for these.
#'
#' A document that anystyle cannot read (a damaged PDF) does not stop the
#' others: a warning names it at the end. The function fails when no document
#' can be read.
#'
#' @examplesIf nzchar(Sys.which("pdftotext")) && !is.na(anystyleR::anystyle_path())
#' pdf <- system.file("extdata", "example_doc_1.pdf", package = "anystyleR")
#'
#' # The references, as printed, one per line
#' refs <- find_ref(pdf, format = "ref")
#' cat(refs)
#'
#' # `format = "ttx"` shows the label given to each line of a document with references, and
#' # `output_dir = "bib", format = "bib"` writes a BibTeX file for each document.
#' @seealso [find_ref_to_df()], [parse_ref()]
#' @export
find_ref <- function(input,
                     output_dir = NULL,
                     format = c("json", "ref", "bib", "csl", "xml", "txt", "ttx"),
                     layout = TRUE,
                     solo = FALSE,
                     finder_model = NULL,
                     parser_model = NULL,
                     overwrite = FALSE) {
  format <- rlang::arg_match(format)
  check_files(input, ext = c("pdf", "txt"))
  check_flag(layout)
  check_flag(solo)
  check_flag(overwrite)
  check_model(finder_model)
  check_model(parser_model)
  check_anystyle()
  outputs <- prepare_output_dir(input, output_dir, format, overwrite)

  args_before <- c(model_args(finder_model, parser_model), "--format", format)
  args_find <- c("find", if (!layout) "--no-layout", if (solo) "--solo")

  names <- doc_names(input)
  tmp_dir <- tempfile("anystyleR_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result <- stats::setNames(character(length(input)), names)
  errors <- list()
  cli::cli_progress_bar("Finding references", total = length(input), clear = TRUE)
  for (i in seq_along(input)) {
    # A damaged document must not lose the work done on the others.
    out <- tryCatch(
      run_anystyle(c(args_before, "--stdout", args_find, anystyle_file(input[[i]], tmp_dir, i))),
      anystyleR_anystyle_error = function(e) e
    )
    if (inherits(out, "error")) {
      errors[[names[[i]]]] <- out
      result[[i]] <- NA_character_
    } else {
      result[[i]] <- paste(out, collapse = "\n")
    }
    cli::cli_progress_update()
  }
  cli::cli_progress_done()

  if (length(errors) == length(input)) {
    cli::cli_abort(
      "anystyle could not read {if (length(input) == 1) 'the document' else 'any of the documents'}: {.file {names(errors)}}.",
      parent = errors[[1]], class = "anystyleR_anystyle_error"
    )
  }
  if (length(errors) > 0) {
    cli::cli_warn(c(
      "anystyle could not read {length(errors)} document{?s}: {.file {names(errors)}}.",
      "i" = "{cli::qty(length(errors))}{?Its result is/Their results are} {.code NA}{if (!is.null(output_dir)) ', and no file is written'}."
    ))
  }
  empty <- !is.na(result) & (!nzchar(trimws(result)) | trimws(result) == "[]")
  if (any(empty)) {
    cli::cli_alert_warning("No reference found in {sum(empty)} document{?s}: {.file {names[empty]}}.")
  }
  if (is.null(output_dir)) return(result)
  write_outputs(result, outputs, !is.na(result) & !empty, output_dir)
}

# Write the outputs that hold something, and say how many files there are.
write_outputs <- function(result, outputs, write, output_dir) {
  for (i in which(write)) write_utf8(result[[i]], outputs[[i]])
  if (any(write)) cli::cli_alert_success("{sum(write)} file{?s} written in {.file {output_dir}}.")
  invisible(unname(outputs[write]))
}

# Check the output directory and the files that would be overwritten; return
# the output paths.
prepare_output_dir <- function(input, output_dir, format, overwrite, call = rlang::caller_env()) {
  if (is.null(output_dir)) return(NULL)
  check_string(output_dir, call = call)
  outputs <- file.path(output_dir, paste0(tools::file_path_sans_ext(basename(input)), ".", format))
  same <- input[outputs %in% outputs[duplicated(outputs)]]
  if (length(same) > 0) {
    cli::cli_abort(c(
      "Several documents would be written in the same file, named after them:",
      "x" = "{.file {same}}",
      "i" = "Use a different {.arg output_dir} for each."
    ), call = call)
  }
  existing <- outputs[file.exists(outputs)]
  if (!overwrite && length(existing) > 0) {
    cli::cli_abort(c(
      "{length(existing)} output file{?s} already exist{?s/}:",
      "x" = "{.file {existing}}",
      "i" = "Use {.code overwrite = TRUE} to replace {cli::qty(length(existing))}{?it/them}."
    ), call = call)
  }
  if (!dir.exists(output_dir) && !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
    cli::cli_abort("The directory {.file {output_dir}} cannot be created.", call = call)
  }
  outputs
}
