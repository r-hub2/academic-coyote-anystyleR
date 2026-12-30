# anystyleR 0.1.0

Version planned for submission to CRAN very soon. Changes compared with the development version 0.0.999.

## Breaking changes

* The package was called *Ranystyle*.
* Arguments renamed: `path` is now `output_dir`, `output_format` is `format`,
  `clean_ref` is `clean`, `csl_path` is `csl`; `no_layout` is replaced by `layout`.
* `find_ref()` and `parse_ref()` return the output instead of writing files,
  unless `output_dir` is given. `output_file` is compulsory for Word bibliographies.
* The columns of `clean_ref()` have new names (see below), and so have those of
  the tables in `author`: `family`, `given`, `particle`, `suffix`, `literal` (for
  institutions) and `name`, instead of `author_family`, `author_given`...

## Renaming and infrastructure

* The repository and website of the package move to Codeberg (<https://agoutsmedt.codeberg.page/anystyler/>).
* The package now needs R >= 4.1 and no longer imports magrittr, purrr and
  tidyr (it imports stringi). It has tests (testthat), run with or without
  anystyle installed.
* The example documents are new: three short invented texts that cite real works,
  and `example_references.txt`, a list of references.
* New vignette, *What do central banks cite on climate change?*: from the
  references of 64 papers and speeches (in `inst/extdata`, with the output of
  anystyle recorded) to a citation dataset. Two articles are on the website: a workflow guide,
  *From documents to references*, and *How good is the parsing?*, which
  measures anystyle and the cleaning rules against Scopus references.
* New article on the website, *GROBID, language models or anystyle?*: what the other
  tools do better, and when anystyleR is the right choice.
* New `download_model()`: downloads `anystyle_grey_v1` from Zenodo, checks its checksum and
  returns its path.
* The README and the vignette present `anystyle_grey_v1`, a parser model trained
  for grey literature, to use with `parser_model`.
* The package no longer uses rmarkdown: Word bibliographies call pandoc directly,
  the one on the `PATH` or the one shipped with RStudio or Quarto.

## Running anystyle

* New `anystyle_path()` and `check_anystyle()`: the `anystyle` executable is
  looked for in the option `anystyleR.anystyle`, the environment variable
  `ANYSTYLE_PATH`, the `PATH` and the user gem directories. Functions fail
  early with an informative message when it is missing.
* Documents are given to anystyle under a neutral name: any file name works, with
  spaces, quotes, `$` or a dash at the start, and none can run a command.
  Its errors, including those it reports with a success exit status, stop
  the function with anystyle's message. Commands are no longer printed.
* Nothing is written in the working directory any more: temporary files go
  to a temporary directory and are removed.
* `install_anystyle()` installs the gems in the user's directory by default
  (`user_install = TRUE`, no administrator rights needed), reports where the
  executable is, and checks for `pdftotext`.
* Messages, warnings and errors use cli.

## `find_ref()` and `parse_ref()`

* Arguments renamed: `path` becomes `output_dir` (`NULL`, the default,
  returns the output instead of writing files), `output_format` becomes
  `format` (default `"json"`, validated with `rlang::arg_match()` instead of a
  warning), `no_layout` becomes `layout` (default `TRUE`).
* New arguments `finder_model` and `parser_model` to use custom anystyle
  models, and `solo` in `find_ref()` to keep references outside reference
  sections.
* `find_ref()` accepts text files as well as PDFs, and the `"csl"`, `"txt"`
  and `"ttx"` formats (`"ttx"` shows the label given to each line, to see
  why some references were missed). It shows a progress bar.
* The output is a named character vector (one element per document) instead
  of a list or a single element depending on the number of documents.
* `parse_ref()` takes input as files only when all elements are existing
  files (previously, any element without `.txt` made the whole input
  references). Line breaks inside a reference are replaced by spaces and
  empty references dropped, so that the output matches the input.
* Existing output files are checked before anything runs.
* A path that does not exist is an error, and no longer parsed as a reference.
  A PDF or a directory given to `parse_ref()` is an error too; paths of files
  among references give a warning.
* A document that anystyle cannot read (a damaged PDF) no longer stops
  `find_ref()` and `find_ref_to_df()`: a warning names it at the end, and its
  result is `NA`.
* `find_ref()` with `output_dir` reports and returns only the files that are
  written: there is none for a document without references. Documents with the
  same file name, whose outputs would overwrite each other, are an error.
* A wrong `finder_model` or `parser_model` is an error. The references were
  parsed one by one and all flagged `anystyle_failed`.
* Text files that are not in UTF-8 are read as Windows-1252 (Latin-1), with a
  warning, those in UTF-16 are converted, and accents are kept when R does not run
  in UTF-8.
* Arguments are checked: `clean = "yes"` or `min_chars = NA` give an error that
  names the argument.

## `find_ref_to_df()` and `parse_ref_to_df()`

* All the references of a call are parsed in one run of anystyle, in chunks
  of 1,000, instead of one run per document: much faster on many documents.
  A reference that makes anystyle fail no longer stops the run: it is
  isolated, returned empty and flagged `anystyle_failed`.
* `full_ref` is now aligned with the parsed fields by construction
  (previously, the two were joined by position and could be shifted).
* New `doc` argument in `parse_ref_to_df()`: the document each reference
  comes from, to number references within documents.
* New column `ref_order` (position of the reference in its document).
  `id_doc` is the position of the document in `input`.
* Argument `clean_ref` renamed `clean`; `no_layout` replaced by `layout`;
  new arguments `solo`, `finder_model` and `parser_model`.
* With `clean = FALSE`, the result has a stable structure: one list-column
  per anystyle field (a tibble of name parts for names), instead of columns
  unnested or not depending on the data.
* Ditto marks ("———", "--", "_.") take the authors of the previous reference of the
  same document, whatever the order of `doc`. "---" alone stands for all of them;
  several marks stand for one author each, and the names printed after a mark
  ("---, Eric French, and J. B. Jones") are kept.
* Documents with the same file name in different directories are kept apart:
  `doc` is then the path given in `input`.
* The columns documented in `clean_ref()` are always present, also when no
  reference has the field and when the result has no row.
* The text sent to anystyle is prepared, `full_ref` keeping the original, to avoid
  frequent errors of the parser:
    - HTML entities ("&amp;", "&#8211;", "&uuml;") are decoded and XML or HTML tags
      (`<italic>`, `<sup>`, `<i>`...) removed;
    - missing spaces are added after a closing quotation mark, after an initial
      ("H.Genberg"), around "&" and between a journal and its volume
      ("Econometrica46, 33-50");
    - names with a curly apostrophe ("D’Amico", "Dell’Ariccia") are read whole, and
      written with a straight one;
    - authors joined by a dash, "et", "e", "y" or "und" ("Faini R. - Galli G. - Rossi
      F.") are separated;
    - an initial O read as a zero ("Blanchard, 0. J.") and a range of pages with a
      space ("1345- 1370") are repaired.

## Quality of the parsing

* `parse_ref_to_df()` and `find_ref_to_df()` have a `score` argument: with
  `score = TRUE`, the probability that the model gives to its labels, for the
  whole reference (`score`, `score_mean`) and by field (`score_title`...).
* New `check_ref()`: flags the lines that are not full references and the
  doubtful parses (`quality`, `issues`), without removing any. Its
  `reliability` combines the score with these signs; the parses of two models
  can be compared (`other`).
* `check_ref()` reads the text of each line to find those that are not one whole
  reference, which are `unusable`: `several_references`, `truncated_start`,
  `truncated_end`, `running_text`, `note_or_notice`.
* New `evaluate_ref()`: compares parsed fields with known ones, by field and
  score threshold.

## `clean_ref()`

`clean_ref()` is rewritten. It returns flat columns (`first_author`,
`n_authors`, `authors`, `et_al`, `year`, `year_suffix`, `date`, `title`,
`container_title`, `volume`, `issue`, `number`, `pages`, `first_page`,
`last_page`, `editors`, `doi`...; field names use `_` instead of `-`), and a
`flag` column listing the rules that changed each reference. One-value
fields keep the first value anystyle found; further titles and dates go to
`other_title` and `other_date` (separated by `" | "` instead of line
breaks). It is much faster. Columns added by the user are kept unchanged. New rules,
each checked against Scopus fields, central bank bibliographies or references of old
journals (JSTOR):

* Names written "Family I." without comma, read by anystyle with the
  initials as family name, are swapped.
* Names in capitals split into initials by anystyle ("D.O.N.A.L.D.") are restored,
  among them compound and short surnames ("SALA-I-MARTIN X.", "LI, Wei"); a name printed
  alone ("Andersen (1970)") is a family name.
* Institutions read as persons ("Bank of England", "U.S. Department of the Treasury")
  or as titles ("Committee on the Global Financial System (2012)") become one literal
  name, and so do acronyms alone ("ECB").
* "et al." becomes `et_al`; "See", "Cf." or "ed." before a name is removed.
* The first editor stands for the author of an edited book without author
  in `first_author`.
* A month printed after the volume and the issue no longer shifts them:
  "35, no. 4 (August)", read by anystyle as volume 4, issue "August", gives
  volume 35, issue 4 (flag `month_in_volume`). "69, number 5" and "n. 4" are
  read too.
* Words left after the title ("Rebalancing', Speech at Reuters") are separated
  from it, where the quotation mark that opens the title is closed or before
  "Speech on", "Remarks at"... A book or a journal goes to `container_title`
  when it is empty, anything else to `note` (flag `title_tail_removed`).
* A publisher printed after the journal ("European Economic Review, Elsevier")
  goes to `publisher` (flag `publisher_from_container`).
* A named report series that anystyle takes for a genre, a collection or a
  publisher ("BIS Working Paper") goes to `container_title` (flag
  `series_to_container`); a bare "Working Paper" stays a genre.
* Years are read from the reference when anystyle finds no date (in
  brackets, or the only year of the reference); the letter of "1985a" is
  kept in `year_suffix`; a title made only of that year is dropped. Numbers of DOIs,
  reports and archives are not taken for years.
* Pages are split into `first_page` and `last_page`, abbreviated ranges
  ("1145-64") expanded.
* Names in capitals followed by initials ("COWELL R. G.") are read back, and
  the initials of the last author are removed from the title ("W.: Clubs and
  the market").
* Initials left after a family name ("van den Brink R") go to the given name.
* Pages glued to the issue ("no. 2:1-45") are separated (flag `pages_from_volume`), and
  so are a volume, an issue or a year printed before the pages ("14,5-36", "279 356-360";
  flag `volume_from_pages`).
* "Vol.", "v.", "voi." (misread by the OCR) and "No." are removed (no longer the "No"
  of "November"), anystyle's "ue 2" (from "Issue 2") is repaired, volume and issue
  printed together ("47 2", "21, núm. 2", "XVI, no. 63") split, roman volumes converted.
* Working papers and other report series are typed `report`, with their
  number in `number`; speeches, remarks and testimonies are typed `speech`. A report signed
  by an institution and read as a journal ("ECB, 2020. Financial Stability Review,
  November.") has its title in `title` (flag `title_from_container`).
* The DOI is taken from the `doi` field, the URL or the reference, without
  resolver and trailing punctuation.
* Quotation marks and unbalanced brackets around fields are removed
  (previously, all leading and trailing punctuation of every column,
  including closing brackets and question marks).
* Lines that are probably not references are flagged `not_a_reference`.
* The result for a reference does not depend on the others, ditto marks apart.

## Flattened bibliographies

* New `split_ref()` cuts a block of text holding a whole bibliography
  without line breaks (OCR, databases) into references, with rules on where a
  reference starts. On Scopus bibliographies joined into one block, 92% of
  cuts are right and 78% of true boundaries are found. The number of a list
  (`[12]`, "12.", "(12)") stays with the reference that follows it.
* `parse_ref_to_df()` gains `split = TRUE` to split blocks before parsing.
* New `split_merged_ref()` cuts the lines that hold two or more references, or the
  end of one and the beginning of the next (those that `check_ref()` calls
  `several_references`), and leaves whole references whole. A cut is made only
  when both sides look like references: the end of the first, the beginning of
  the second, and their dates.

## Word bibliographies

* `find_ref_to_word_bibliography()` and `parse_ref_to_word_bibliography()`
  call pandoc directly instead of rendering an R Markdown document, and
  share their code.
* Argument `csl_path` renamed `csl`; `no_layout` replaced by `layout`; new
  argument `overwrite`.
* `output_file` is compulsory (it was written in the home directory by default),
  and only `.docx` is accepted. The path is returned invisibly.
* A relative `output_file` is written in the working directory: it was written
  in a temporary directory and lost.
* The authors are those corrected by `clean_ref()`: institutions ("Bank of England"),
  particles, ditto marks.
* Characters that LaTeX reads as commands ("%", "&", "{", a backslash) no longer cut a title or
  stop the bibliography.
* New arguments `parser_model`, and `solo` and `finder_model` for documents.

# anystyleR 0.0.999

* First version, as *Ranystyle*: `install_anystyle()`, `find_ref()`,
  `parse_ref()`, `find_ref_to_df()`, `parse_ref_to_df()`, `clean_ref()`,
  `find_ref_to_word_bibliography()` and `parse_ref_to_word_bibliography()`.
