

<!-- README.md is generated from README.qmd. Please edit that file -->

# anystyleR <img src="man/figures/logo.png" align="right" alt="anystyleR logo" width="120" />

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

anystyleR turns the bibliographies of documents into research data.
Citation indexes such as the Web of Science or Scopus give the
references of journal articles, but many of the texts that matter for
the history and sociology of a discipline are outside them: books,
theses, older journals, working papers, central bank and international
organisation reports, speeches, policy documents. Their bibliographies
are only available as printed text. To ask who central bankers cite in
their speeches, how the literature mobilised by policy reports changed
over time, or how a research field built on grey literature, you first
need to turn these printed lists into a table with one row per reference
and its authors, year, title and journal.

The package does this with [anystyle](https://anystyle.io/), an open
source tool that finds the reference section of a PDF or text document,
segments it into references and splits each reference into its fields
with a machine learning model (a conditional random field). anystyleR
runs anystyle from R, returns tidy data frames, and adds a layer of
**cleaning rules** that correct the errors anystyle makes most often.
Each rule was written by comparing anystyle’s output with the fields
that Scopus gives for thousands of references, and with the
bibliographies of central bank documents, and was kept only when it
improved the result (see [how good is the
parsing?](https://agoutsmedt.codeberg.page/anystyler/articles/parsing-quality.html)).

## Installation

Install the package from Codeberg:

``` r
# install.packages("pak")
pak::pak("git::https://codeberg.org/agoutsmedt/anystyleR.git")
```

anystyle is a Ruby program. Install
[Ruby](https://www.ruby-lang.org/en/downloads/) first (with its
development headers and a C compiler, e.g. `ruby-devel` and `gcc` on
Fedora, `ruby-dev` and `build-essential` on Debian or Ubuntu; on
Windows, [RubyInstaller](https://rubyinstaller.org/) with its DevKit),
and Poppler’s `pdftotext` to read PDFs (`poppler-utils` on Linux,
`poppler` in Homebrew on macOS). The package is developed and tested on
Linux. Then install anystyle from R:

``` r
anystyleR::install_anystyle()
anystyleR::check_anystyle()
```

`install_anystyle()` installs the gems in your user directory; if the
`anystyle` executable is not found afterwards, give its path with
`options(anystyleR.anystyle = "/path/to/anystyle")` (see
`?anystyle_path`).

## A first look

The package ships three short documents as examples (their text is
invented, the works they cite are real). `find_ref_to_df()` finds their
references and returns one row per reference:

``` r
library(anystyleR)

pdfs <- list.files(system.file("extdata", package = "anystyleR"), "\\.pdf$", full.names = TRUE)
references <- find_ref_to_df(pdfs)

references |>
  dplyr::select(doc, first_author, year, title, container_title, type)
#> # A tibble: 57 × 6
#>    doc               first_author  year title                        container_title type 
#>    <chr>             <chr>        <int> <chr>                        <chr>           <chr>
#>  1 example_doc_1.pdf Barro         1983 Rules, discretion and reput… Journal of Mon… arti…
#>  2 example_doc_1.pdf Béland        2009 Ideas, institutions, and po… Journal of Eur… arti…
#>  3 example_doc_1.pdf Best          2018 Technocratic exceptionalism… International … arti…
#>  4 example_doc_1.pdf Carpenter     2010 Reputation and power: Organ… <NA>            book 
#>  5 example_doc_1.pdf Denny         2018 Text preprocessing for unsu… Political Anal… arti…
#>  6 example_doc_1.pdf Dietsch       2018 Do central banks serve the … <NA>            book 
#>  7 example_doc_1.pdf Epstein       2005 Financialization and the wo… <NA>            book 
#>  8 example_doc_1.pdf Ferrara       2019 The battle of ideas on the … Journal of Eur… arti…
#>  9 example_doc_1.pdf Gabor         2016 Banking on bonds: The new l… Journal of Com… arti…
#> 10 example_doc_1.pdf Grimmer       2022 Text as data: A new framewo… <NA>            book 
#> # ℹ 47 more rows
```

You can also parse references you already have, for instance a column of
a data frame, keeping track of the document each reference comes from:

``` r
parsed <- parse_ref_to_df(
  c(
    "Bank of England (2015) ‘The Financial Policy Committee’s powers over housing tools’, Policy Statement, July 2015",
    "Mody, A. and Sandri, D. (2011), “The Eurozone Crisis: How Banks and Sovereigns Came to be Joined at the Hip”, IMF Working Papers, WP/11/269.",
    "Brainard W.C., Tobin J. On the internationalization of portfolios. Oxford Economic Papers. 44:1992;433-565."
  ),
  doc = c("speech_1", "speech_1", "article_2")
)
parsed |>
  dplyr::select(doc, authors, year, title, container_title, number, type, flag)
#> # A tibble: 3 × 8
#>   doc       authors                   year title        container_title number type  flag 
#>   <chr>     <chr>                    <int> <chr>        <chr>           <chr>  <chr> <chr>
#> 1 speech_1  Bank of England           2015 The Financi… Policy Stateme… <NA>   arti… inst…
#> 2 speech_1  Mody, A.; Sandri, D.      2011 The Eurozon… IMF Working Pa… WP/11… repo… repo…
#> 3 article_2 Brainard, W.C.; Tobin, J  1992 On the inte… Oxford Economi… <NA>   arti… fami…
```

The `flag` column says which cleaning rules changed a reference: here,
an institution read by anystyle as a person named “England, Bank”, a
working paper typed as a journal article, and names written “Family I.”
without a comma, whose initials anystyle took for the family name.

## A model for grey literature

The parser model shipped with anystyle learnt mostly from academic
references. We have trained another one,
[`anystyle_grey_v1`](https://codeberg.org/agoutsmedt/anystyle_training),
for grey literature: the working papers, reports and speeches cited by
central banks and international organisations. On 183 references of
this kind, drawn at random and judged by hand, the share with every word
in the right field goes from 64.2% with the model of anystyle to 85.8%
with this one, before any cleaning (+21.7 points, 95% interval 12.7 to
30.2). For recent journal articles there is little to gain, and the
model was not tested on other languages than English.

The model is a file of 4.7 MB, published on [Zenodo](https://doi.org/10.5281/zenodo.25690568).
`download_model()` downloads it the first time, checks that the file is the published one, and
returns its path, to give to the argument `parser_model`:

```r
parse_ref_to_df(references, parser_model = download_model())
```

## What is in the package

- `find_ref_to_df()` and `parse_ref_to_df()`: from documents or
  reference strings to a tidy data frame, with the reference as printed
  (`full_ref`) and its cleaned fields.
- `clean_ref()`: the cleaning rules (names, institutions, ditto marks,
  years, pages, volumes, DOIs, working papers, speeches), each recorded
  in a `flag` column so that you can check what was changed.
- `check_ref()`: tells reliable references from doubtful ones and from
  lines that are not references, with the reasons. `evaluate_ref()`
  compares parsed fields with known ones.
- `split_ref()`: cuts a flattened bibliography (OCR text with no line
  breaks) into references, which anystyle needs. `split_merged_ref()`
  cuts the lines that hold two references.
- `find_ref()` and `parse_ref()`: anystyle itself, with all its output
  formats (JSON, BibTeX, CSL-JSON, tagged XML for training a model).
  They accept other models than those of anystyle (`finder_model`,
  `parser_model`).
- `find_ref_to_word_bibliography()` and
  `parse_ref_to_word_bibliography()`: a formatted Word bibliography in
  any citation style.

The guide [From documents to
references](https://agoutsmedt.codeberg.page/anystyler/articles/from-documents-to-references.html)
walks through a complete workflow, from a folder of PDFs to a citation
dataset.

Other tools parse references, above all [GROBID](https://github.com/grobidOrg/grobid), and
language models can do it too. [GROBID, language models or
anystyle?](https://agoutsmedt.codeberg.page/anystyler/articles/which-tool.html)
compares them and says when a light tool that runs from R is the right choice.

## What comes next

The cleaning rules will keep growing, tested on new kinds of documents.

## Citation

    Goutsmedt A (2026). _anystyleR: Find, Parse and Clean Bibliographic References
    with anystyle_. R package version 0.1.0,
    <https://codeberg.org/agoutsmedt/anystyleR>.

Please also cite anystyle, by Sylvester Keil: <https://anystyle.io/>.
