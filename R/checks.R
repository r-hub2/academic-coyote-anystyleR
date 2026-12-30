# Checks of arguments and input shared by the exported functions. A wrong
# argument must stop with a message that names it, before anystyle is run:
# otherwise it gives an error of base R, or a result that looks right.

# TRUE or FALSE
check_flag <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    cli::cli_abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}.", call = call)
  }
  invisible(x)
}

# One non-empty string (a path)
check_string <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(x)) {
    cli::cli_abort("{.arg {arg}} must be a single string.", call = call)
  }
  invisible(x)
}

# Path of a model, or NULL. Without this check, a mistyped path makes anystyle
# fail on every reference, which looks like references that cannot be parsed.
check_model <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (is.null(x)) return(invisible(NULL))
  check_string(x, arg = arg, call = call)
  if (!file.exists(x) || dir.exists(x)) {
    cli::cli_abort("The model given in {.arg {arg}} does not exist: {.file {x}}.", call = call)
  }
  invisible(x)
}

check_data_frame <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg {arg}} must be a data frame, not {.cls {class(x)}}.", call = call)
  }
  invisible(x)
}

check_files <- function(input, ext = NULL, arg = "input", call = rlang::caller_env()) {
  if (!is.character(input) || length(input) == 0 || anyNA(input)) {
    cli::cli_abort("{.arg {arg}} must be a non-empty character vector of file paths.", call = call)
  }
  missing <- input[!file.exists(input)]
  if (length(missing) > 0) {
    cli::cli_abort(c("{length(missing)} file{?s} do{?es/} not exist:", "x" = "{.file {missing}}"), call = call)
  }
  folders <- input[dir.exists(input)]
  if (length(folders) > 0) {
    cli::cli_abort(c("{.arg {arg}} must hold files, not directories:", "x" = "{.file {folders}}"), call = call)
  }
  if (!is.null(ext)) {
    bad <- input[!tolower(tools::file_ext(input)) %in% ext]
    if (length(bad) > 0) {
      cli::cli_abort(c("{.arg {arg}} must be {.or {paste0('.', ext)}} file{?s}:", "x" = "{.file {bad}}"), call = call)
    }
  }
  invisible(input)
}

# Is `input` a set of files (TRUE) or of references (FALSE)? It is taken as files when every
# element is an existing file: a reference is never the path of one.
#
# A mistyped path would then be parsed as a reference. Elements that look like the path of a
# `.txt`, `.pdf` or other common file are therefore an error when there is nothing else in `input`, and
# only a warning among references, which sometimes are the bare name of a file.
is_file_input <- function(input, call = rlang::caller_env()) {
  if (!is.character(input) || length(input) == 0) return(FALSE)
  # Letters that the encoding of the session does not have give a warning, not a file
  exists <- suppressWarnings(!is.na(input) & file.exists(input) & !dir.exists(input))
  is_pdf <- stringr::str_detect(input, "(?i)\\.pdf$") %in% TRUE
  if (all(exists)) {
    if (any(is_pdf)) {
      cli::cli_abort(c(
        "{.arg input} must hold text files with one reference per line, not PDFs: {.file {input[is_pdf]}}.",
        "i" = "Use {.fn find_ref} or {.fn find_ref_to_df} to find the references of a document."
      ), call = call)
    }
    return(TRUE)
  }
  if (length(input) == 1 && suppressWarnings(dir.exists(input)) %in% TRUE) {
    cli::cli_abort(c(
      "{.arg input} is a directory: {.file {input}}.",
      "i" = "List its files with {.code list.files(full.names = TRUE)}."
    ), call = call)
  }
  # A reference may end with the address of a file: a path has no space, or its directory exists
  file_name <- stringr::str_detect(input, "(?i)\\.(txt|pdf|md|csv|tsv|bib|docx?|odt|rtf|html?|json|xml)$") %in% TRUE &
    !stringr::str_detect(input, "://|(?i)\\bwww\\.") %in% TRUE
  folder <- stringr::str_match(input, "^(.+)[/\\\\]")[, 2]
  looks <- file_name & (exists | !stringr::str_detect(input, "\\s") |
    (!is.na(folder) & suppressWarnings(dir.exists(dplyr::coalesce(folder, "")))))
  if (all(looks)) {
    lost <- input[!exists]
    cli::cli_abort(c("{length(lost)} file{?s} do{?es/} not exist:", "x" = "{.file {lost}}"), call = call)
  }
  if (any(looks)) {
    cli::cli_warn(c(
      "{sum(looks)} element{?s} of {.arg input} look{?s/} like the path of a file, but {?is/are} parsed as {?a reference/references}: {.file {input[looks]}}.",
      "i" = "{.arg input} holds either paths of existing files or references, not both."
    ), call = call)
  }
  FALSE
}

# Names of the documents: the file names, or the paths as given for the files that share
# their name ("1990/report.pdf", "1991/report.pdf"), so that two documents are never merged.
doc_names <- function(input) {
  names <- basename(input)
  shared <- names %in% names[duplicated(names)]
  names[shared] <- input[shared]
  make.unique(names, sep = " #")
}

#: Encoding ----

# Text in UTF-8. Bytes that are not valid UTF-8 come from old files in a Western European
# encoding: they are read as Windows-1252, which extends Latin-1, with a warning.
to_utf8 <- function(x, source = NULL) {
  x <- enc2utf8(x)
  invalid <- !validUTF8(x)
  if (any(invalid)) {
    x[invalid] <- iconv(x[invalid], from = "windows-1252", to = "UTF-8", sub = "?")
    cli::cli_warn(c(
      "{if (is.null(source)) 'Some references are' else paste0('The file ', basename(source), ' is')} not in UTF-8: read as Windows-1252 (Latin-1).",
      "i" = "Convert the text to UTF-8 if accented letters are wrong."
    ))
  }
  x
}

read_utf8 <- function(path) {
  lines <- tryCatch(
    suppressWarnings({
      bytes <- readBin(path, "raw", file.size(path))
      if (any(bytes == 0)) read_utf16(bytes) else readLines(path, warn = FALSE, encoding = "UTF-8")
    }),
    error = function(e) {
      cli::cli_abort("The file {.file {path}} cannot be read.", parent = e, call = NULL, class = "anystyleR_anystyle_error")
    }
  )
  lines <- to_utf8(lines, source = path)
  # Byte order mark left by some editors
  if (length(lines) > 0) lines[[1]] <- sub("^\uFEFF", "", lines[[1]])
  lines
}

# UTF-16 ("Unicode" in Notepad): Latin letters have a zero byte, which no text in UTF-8 has. Without a
# byte order mark, the place of the zeros tells the order of the two bytes.
read_utf16 <- function(bytes) {
  start <- as.integer(utils::head(bytes, 2))
  zeros <- which(bytes == 0)
  little <- if (identical(start, c(255L, 254L))) TRUE else if (identical(start, c(254L, 255L))) FALSE else mean(zeros %% 2 == 0) > 0.5
  text <- iconv(list(bytes), from = if (little) "UTF-16LE" else "UTF-16BE", to = "UTF-8")
  if (is.na(text)) stop("The text is neither in UTF-8 nor in UTF-16.")
  strsplit(text, "\r\n|\r|\n")[[1]]
}

# Bytes are written as they are: a connection with an encoding goes through the encoding of
# the session, and writes "<U+00E9>" for an accent when the session is not in UTF-8.
write_utf8 <- function(lines, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, useBytes = TRUE)
}

# The file given to anystyle for a document: always a neutral name ("1.pdf") in `dir`, a temporary
# directory. The gem calls `pdftotext` through a shell, which would run a command written in the name of a
# PDF ("report $(command).pdf"), and a name that starts with a dash is read as an option. Text files are
# copied in UTF-8, with the line ends of the system.
anystyle_file <- function(path, dir, i = 1L) {
  copy <- file.path(dir, paste0(i, ".", tolower(tools::file_ext(path))))
  if (tolower(tools::file_ext(path)) == "pdf") {
    linked <- suppressWarnings(file.symlink(normalizePath(path), copy))
    if (!linked && !file.copy(path, copy)) {
      cli::cli_abort("The file {.file {path}} cannot be read.", call = NULL, class = "anystyleR_anystyle_error")
    }
  } else {
    if (!nzchar(tools::file_ext(path))) copy <- file.path(dir, paste0(i, ".txt"))
    write_utf8(read_utf8(path), copy)
  }
  copy
}
