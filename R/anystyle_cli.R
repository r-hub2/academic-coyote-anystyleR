# The command-line layer: finding the `anystyle` executable, running it, and
# installing it. Every call to anystyle goes through `run_anystyle()`, so that
# arguments are quoted (paths with spaces or quotes are safe; documents get a neutral
# name first, see `anystyle_file()`),
# errors are reported with anystyle's own message, and nothing is printed.

#' Locate the anystyle executable
#'
#' @description
#' `anystyle_path()` returns the path of the `anystyle` command-line tool used by
#' the package; `check_anystyle()` checks that it runs and returns its version.
#'
#' @details
#' The executable is searched, in order:
#' 1. in the option `anystyleR.anystyle` (e.g. `options(anystyleR.anystyle =
#'    "~/.local/share/gem/ruby/bin/anystyle")` in your `.Rprofile`);
#' 2. in the environment variable `ANYSTYLE_PATH`;
#' 3. on the `PATH` (`Sys.which("anystyle")`);
#' 4. in the user gem directories of RubyGems (where `gem install --user-install`
#'    puts it, often not on the `PATH`; a *gem* is a Ruby package), then in `~/bin`.
#'
#' A wrong path in the option or in the environment variable is ignored with a warning,
#' once per session.
#'
#' @return `anystyle_path()`: the path of the executable, or `NA` if it is not
#'   found. `check_anystyle()`: invisibly, the version string (e.g.
#'   `"anystyle version 1.6.0 (cli 1.5.0, data 1.3.0)"`); it fails with an
#'   informative error if anystyle cannot be run.
#'
#' @examples
#' anystyle_path()
#' @examplesIf !is.na(anystyleR::anystyle_path())
#' print(check_anystyle())
#' @seealso [install_anystyle()]
#' @export
anystyle_path <- function() {
  is_file <- function(path) file.exists(path) & !dir.exists(path)
  # A path given by the user that is wrong should not be ignored in silence
  given <- c(
    "option anystyleR.anystyle" = as.character(getOption("anystyleR.anystyle", ""))[1],
    "environment variable ANYSTYLE_PATH" = Sys.getenv("ANYSTYLE_PATH", "")
  )
  given <- given[nzchar(given) & !is.na(given)]
  wrong <- given[!is_file(given)]
  if (length(wrong) > 0) {
    cli::cli_warn(
      "The {names(wrong)[[1]]} is not the path of a file, it is ignored: {.file {wrong[[1]]}}.",
      .frequency = "once", .frequency_id = paste("anystyleR_wrong_path", wrong[[1]])
    )
  }
  candidates <- c(given, Sys.which("anystyle"))
  candidates <- unname(path.expand(candidates[nzchar(candidates)]))
  found <- candidates[is_file(candidates)]
  if (length(found) > 0) return(found[[1]])

  gem_bins <- gem_user_bin_dirs()
  found <- file.path(gem_bins, "anystyle")
  found <- found[file.exists(found)]
  if (length(found) > 0) return(found[[1]])
  NA_character_
}

#' @rdname anystyle_path
#' @export
check_anystyle <- function() {
  bin <- anystyle_path()
  if (is.na(bin)) {
    cli::cli_abort(c(
      "The {.code anystyle} executable cannot be found.",
      "i" = "Install it with {.run anystyleR::install_anystyle()} (needs Ruby and RubyGems).",
      "i" = "If it is installed outside the {.envvar PATH}, set {.code options(anystyleR.anystyle = \"/path/to/anystyle\")}."
    ), call = NULL)
  }
  version <- run_anystyle("--version")
  if (length(version) == 0 || !grepl("anystyle", version[[1]], ignore.case = TRUE)) {
    cli::cli_abort("{.file {bin}} is not the {.code anystyle} program: {.code --version} does not name it.", call = NULL)
  }
  invisible(version[[1]])
}

#' Install anystyle and anystyle-cli
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Installs the [anystyle](https://anystyle.io/) Ruby gems (the parser and its
#' command-line interface) with RubyGems. Ruby and the `gem` command must be
#' installed first (see <https://www.ruby-lang.org/en/downloads/>).
#'
#' @param user_install Logical. If `TRUE` (the default), the gems are installed
#'   in the user's gem directory (`gem install --user-install`), which needs no
#'   administrator rights. The executable then often lands outside the `PATH`:
#'   [anystyle_path()] looks there too.
#'
#' @details
#' Installing `anystyle-cli` also installs `anystyle` and its dependencies,
#' among which `wapiti`, a C extension: a C compiler and the Ruby development
#' headers (e.g. `ruby-devel` on Fedora, `ruby-dev` on Debian/Ubuntu) are needed.
#' Extracting text from PDFs ([find_ref()]) also needs `pdftotext` (Poppler).
#'
#' @return Invisibly, the path of the installed executable (or `NA`).
#'
#' @examples
#' \dontrun{
#' install_anystyle()
#' }
#' @export
install_anystyle <- function(user_install = TRUE) {
  check_flag(user_install)
  gem <- Sys.which("gem")
  if (!nzchar(gem)) {
    cli::cli_abort(c(
      "RubyGems ({.code gem}) is not on the {.envvar PATH}.",
      "i" = "Install Ruby first: {.url https://www.ruby-lang.org/en/downloads/}."
    ))
  }
  args <- c("install", if (user_install) "--user-install", "anystyle-cli")
  command <- paste(c("gem", args), collapse = " ")
  cli::cli_progress_step("Installing the anystyle gems with {.code {command}}")
  status <- system2(gem, args, stdout = FALSE, stderr = FALSE)
  if (!identical(status, 0L)) {
    cli::cli_abort(c(
      "{.code gem install} failed (exit status {status}).",
      "i" = "Run {.code {command}} in a terminal to see the error (a missing compiler or Ruby headers is the usual cause)."
    ))
  }
  cli::cli_progress_done()
  bin <- anystyle_path()
  if (is.na(bin)) {
    cli::cli_warn(c(
      "The gems are installed but the {.code anystyle} executable was not found.",
      "i" = "Find it with {.code gem contents anystyle-cli} and set {.code options(anystyleR.anystyle = ...)}."
    ))
  } else {
    cli::cli_alert_success("anystyle is installed at {.file {bin}}.")
    if (!nzchar(Sys.which("pdftotext"))) {
      cli::cli_alert_warning("{.code pdftotext} (Poppler) is not on the {.envvar PATH}: {.fn find_ref} needs it for PDFs.")
    }
  }
  invisible(bin)
}

# Quote arguments for system2(): the shell of Windows does not read single quotes.
quote_args <- function(args) {
  shQuote(args, type = if (.Platform$OS.type == "windows") "cmd" else "sh")
}

#' Run anystyle (internal)
#'
#' @param args Character vector of arguments, passed without a shell.
#' @return The standard output, as a character vector of lines (UTF-8).
#' @keywords internal
#' @noRd
run_anystyle <- function(args) {
  bin <- anystyle_path()
  if (is.na(bin)) check_anystyle()
  err_file <- tempfile("anystyle_err_")
  on.exit(unlink(err_file), add = TRUE)
  out <- suppressWarnings(
    system2(bin, args = quote_args(args), stdout = TRUE, stderr = err_file)
  )
  status <- attr(out, "status")
  err <- readLines(err_file, warn = FALSE, encoding = "UTF-8")
  # anystyle reports some failures (e.g. a line wapiti cannot label) on
  # stderr with an exit status of 0 and no output.
  failed <- (!is.null(status) && status != 0) || any(grepl("^Error processing", err))
  if (failed) {
    cli::cli_abort(c(
      "anystyle failed{if (!is.null(status)) paste0(' (exit status ', status, ')')}.",
      stats::setNames(gsub("([{}])", "\\1\\1", utils::head(err[nzchar(err)], 2)), rep("x", min(2, sum(nzchar(err)))))
    ), call = NULL, class = "anystyleR_anystyle_error")
  }
  attributes(out) <- NULL
  Encoding(out) <- "UTF-8"
  out
}

# Gem user directories, from `gem env`-like locations (no call to `gem`, which
# is slow): ~/.local/share/gem/ruby/bin, ~/.gem/ruby/<version>/bin, ~/bin.
gem_user_bin_dirs <- function() {
  home <- path.expand("~")
  versions <- c(
    Sys.glob(file.path(home, ".local", "share", "gem", "ruby", "[0-9]*", "bin")),
    Sys.glob(file.path(home, ".gem", "ruby", "[0-9]*", "bin"))
  )
  # The latest Ruby first: the gems of an older one often no longer run
  version <- numeric_version(basename(dirname(versions)), strict = FALSE)
  versions <- versions[order(version, decreasing = TRUE)]
  c(file.path(home, ".local", "share", "gem", "ruby", "bin"), versions, file.path(home, "bin"))
}

# Common global options of anystyle (models), as arguments.
model_args <- function(finder_model = NULL, parser_model = NULL) {
  c(
    if (!is.null(finder_model)) c("--finder-model", path.expand(finder_model)),
    if (!is.null(parser_model)) c("--parser-model", path.expand(parser_model))
  )
}
