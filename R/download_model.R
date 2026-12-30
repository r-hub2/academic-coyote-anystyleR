# Models trained for anystyle and published on Zenodo: their address, their size and their
# checksums. The file of a version never changes, so the checksums are written here and not read
# online: a file that differs from them is damaged, or is not the model that was tested.
published_models <- function() {
  list(
    anystyle_grey_v1 = list(
      url = "https://zenodo.org/records/25690568/files/anystyle_grey_v1.mod?download=1",
      doi = "10.5281/zenodo.25690568",
      size = "4.7 MB",
      sha256 = "0b71b12b72ef9ea4e2264320f039eb257229d8a4ab80297b74f31561c52f9cd9",
      md5 = "49eb2d583d20cc0c0bf7ccf429830bcb"
    )
  )
}

#' Download a parser model
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Downloads a parser model trained for anystyle, checks that the file is the published one, and
#' returns its path, to give to the argument `parser_model` of [parse_ref_to_df()] and the
#' other functions. The model is downloaded only once: the next calls check the file and
#' return its path, without a connection.
#'
#' @param model Name of the model. For now there is one, `"anystyle_grey_v1"` (see Details).
#' @param dir Directory where the model is kept, created if needed. The default is the data
#'   directory of the package for the user, `tools::R_user_dir("anystyleR", "data")`. Give a folder of
#'   your project to keep the model with your code.
#' @param overwrite Logical. If `TRUE`, the model is downloaded again and replaces the file already
#'   in `dir`. Default `FALSE`.
#'
#' @details
#' `anystyle_grey_v1` (4.7 MB) is trained for grey literature: the working papers, reports and
#' speeches cited by central banks and international organisations. For recent journal
#' articles there is little to gain, and it was not tested on other languages than English. Its
#' [documentation](https://codeberg.org/agoutsmedt/anystyle_training) says how it was trained and
#' tested. Please cite it if you use it: Goutsmedt, Aurélien (2026), *anystyle_grey: a parser
#' model of AnyStyle for grey literature*, version 1, Zenodo, \doi{10.5281/zenodo.25690568}. Its
#' licence is BSD 2-Clause: if you share the file, join the
#' [licence](https://codeberg.org/agoutsmedt/anystyle_training/src/branch/master/models/LICENSE).
#'
#' The checksum of a file is a short code computed from its content, which changes if the file does.
#' The function compares it with the one of the published model: SHA-256 with R 4.5 or later, MD5
#' with earlier versions. A download that does not match is deleted. A file already in
#' `dir` that does not match is an error, and is replaced only with `overwrite = TRUE`.
#'
#' If the download is too slow, increase `options(timeout = )` (at least 300 seconds are allowed).
#'
#' @return Invisibly, the path of the model.
#'
#' @examples
#' \dontrun{
#' model <- download_model()
#' parse_ref_to_df(
#'   "Bank for International Settlements (2014): 84th Annual Report, Basel, June.",
#'   parser_model = model
#' )
#' }
#' @seealso [parse_ref_to_df()], [install_anystyle()]
#' @export
download_model <- function(model = "anystyle_grey_v1",
                           dir = tools::R_user_dir("anystyleR", "data"),
                           overwrite = FALSE) {
  models <- published_models()
  check_string(model)
  if (!model %in% names(models)) {
    cli::cli_abort("{.arg model} must be {.or {.val {names(models)}}}, not {.val {model}}.")
  }
  check_string(dir)
  check_flag(overwrite)
  published <- models[[model]]
  dir <- path.expand(dir)
  path <- file.path(dir, paste0(model, ".mod"))

  if (file.exists(path) && !overwrite) {
    if (!is_published_model(path, published)) {
      cli::cli_abort(c(
        "{.file {path}} is not the published model {.val {model}}: its checksum is different.",
        "i" = "The file may be damaged. Replace it with {.code overwrite = TRUE}."
      ), class = "anystyleR_checksum_error")
    }
    return(invisible(path))
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dir)) cli::cli_abort("The directory {.file {dir}} cannot be created.")

  # Downloaded under another name, and renamed once checked: a download that is cut never leaves
  # a file that looks like the model, and never damages the one already there.
  partial <- tempfile(paste0(model, "_"), tmpdir = dir, fileext = ".part")
  on.exit(unlink(partial), add = TRUE)
  old <- options(timeout = max(300, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  cli::cli_progress_step("Downloading {.val {model}} ({published$size}) from Zenodo")
  failure <- tryCatch(
    {
      status <- suppressWarnings(utils::download.file(published$url, partial, mode = "wb", quiet = TRUE))
      if (status != 0 || !file.exists(partial)) "The download did not finish."
    },
    error = conditionMessage
  )
  if (!is.null(failure)) {
    cli::cli_abort(c(
      "The model {.val {model}} cannot be downloaded.",
      "x" = "{failure}",
      "i" = "Check your connection, or download it by hand from {.url https://doi.org/{published$doi}}."
    ), class = "anystyleR_download_error")
  }
  if (!is_published_model(partial, published)) {
    cli::cli_abort(c(
      "The downloaded file is not the published model {.val {model}}: its checksum is different. It was deleted.",
      "i" = "Try again, or download it by hand from {.url https://doi.org/{published$doi}}."
    ), class = "anystyleR_checksum_error")
  }
  if (!file.rename(partial, path)) cli::cli_abort("The model cannot be written to {.file {path}}.")
  cli::cli_progress_done()
  cli::cli_alert_success("Model checked and saved in {.file {path}}.")
  invisible(path)
}

# sha256sum() came to the package tools with R 4.5: NULL before.
sha256_function <- function() {
  get0("sha256sum", envir = asNamespace("tools"), mode = "function")
}

# Does the file have the checksum of the published model?
is_published_model <- function(path, published) {
  sha256sum <- sha256_function()
  if (is.null(sha256sum)) return(identical(unname(tools::md5sum(path)), published$md5))
  identical(unname(sha256sum(path)), published$sha256)
}
