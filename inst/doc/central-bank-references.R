## -----------------------------------------------------------------------------
#| label: setup
#| include: false
options(width = 90, cli.progress_show_after = Inf)


## -----------------------------------------------------------------------------
#| label: data
#| message: false
library(anystyleR)
library(dplyr)

file <- system.file("extdata", "central_bank_climate.rds", package = "anystyleR")
climate <- readRDS(file)
documents <- climate$documents

documents |>
  count(bank, kind, name = "documents") |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: parse
#| eval: false
# parsed <- parse_ref_to_df(
#   references$text,
#   doc = references$doc,
#   clean = FALSE,
#   score = TRUE
# )


## -----------------------------------------------------------------------------
#| label: parsed
parsed <- climate$parsed
nrow(parsed)


## -----------------------------------------------------------------------------
#| label: clean
references <- clean_ref(parsed)

examples <- c(
  "^European Systemic Risk Board, .Positively green",
  "^Batten, S, Sowerbutts, R and Tanaka, M \\(2016\\) .*no\\. 603, London",
  "^Carney, M\\. \\(2015\\), .*speech at Lloyd.s of London, September\\.$",
  "^Cassola N\\., C\\. Morana"
)
rows <- unname(sapply(examples, \(x) grep(x, references$full_ref)[1]))
writeLines(strwrap(references$full_ref[rows], width = 80, exdent = 4))


## -----------------------------------------------------------------------------
#| label: before-after
# First author as anystyle splits it: "family, given"
raw_author <- sapply(
  parsed$author[rows],
  \(a) paste0(a$family[1], ", ", a$given[1])
)

tibble(
  `anystyle: author` = raw_author,
  `anystyle: type` = parsed$type[rows],
  `cleaned: author` = references$first_author[rows],
  `cleaned: type` = references$type[rows],
  `cleaned: number` = references$number[rows]
) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: flags
flags <- strsplit(references$flag, "; ")
tibble(flag = unlist(flags)) |>
  filter(!is.na(flag)) |>
  count(flag, sort = TRUE) |>
  slice_head(n = 6) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: ditto
references |>
  filter(grepl("ditto_filled", flag), grepl("cost of carbon", full_ref)) |>
  select(full_ref, authors) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: check
references <- check_ref(references) |>
  left_join(select(documents, doc, bank, kind), by = "doc")

references |>
  count(kind, quality) |>
  mutate(share = paste0(round(100 * n / sum(n)), "%"), .by = kind) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: unusable
references |>
  filter(quality == "unusable", nchar(full_ref) < 200) |>
  slice_head(n = 4) |>
  select(full_ref, issues) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: keep
usable <- filter(references, quality != "unusable")
nrow(usable)


## -----------------------------------------------------------------------------
#| label: categories
# `literal` holds the names of institutions
signed_by_institution <- sapply(
  usable$author,
  \(a) nrow(a) > 0 && !is.na(a$literal[1])
)

usable <- usable |>
  mutate(
    category = case_when(
      signed_by_institution ~ "Institution as author",
      type == "article-journal" ~ "Journal article",
      type == "report" ~ "Working paper or report",
      type == "speech" ~ "Speech",
      type %in% c("book", "chapter") ~ "Book or chapter",
      .default = "Other or unknown"
    )
  )
shares <- usable |>
  count(kind, category) |>
  mutate(share = n / sum(n), .by = kind)


## -----------------------------------------------------------------------------
#| label: fig-categories
#| echo: false
#| eval: !expr requireNamespace("ggplot2", quietly = TRUE)
#| fig-cap: "Categories of the references cited in the 27 papers and 37 speeches."
#| fig-width: 9
#| fig-height: 5
#| out-width: 100%
#| fig-alt: "Bar chart of the share of references by category. Journal articles are 53% of the references of papers and 31% of those of speeches. Institutions as authors are 9% and 21%, speeches 1% and 14%, working papers and reports 18% and 13%, books and chapters 10% and 11%, others 8% and 11%."
library(ggplot2)
shares |>
  mutate(
    category = reorder(category, share, FUN = max),
    kind = factor(kind, c("speech", "paper"), c("Speeches", "Papers"))
  ) |>
  ggplot(aes(share, category, fill = kind)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_x_continuous(labels = \(x) paste0(round(100 * x), "%"), expand = expansion(mult = c(0, 0.05))) +
  # Okabe-Ito colours, readable by colour-blind readers
  scale_fill_manual(values = c(Papers = "#0072B2", Speeches = "#E69F00"), breaks = c("Papers", "Speeches")) +
  labs(x = "Share of the references", y = NULL, fill = NULL) +
  theme_minimal(base_size = 16) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())


## -----------------------------------------------------------------------------
#| label: shares
#| include: false
pct <- function(k, c) paste0(round(100 * shares$share[shares$kind == k & shares$category == c]), "%")


## -----------------------------------------------------------------------------
#| label: key
normalise <- function(x) {
  gsub("[^a-z0-9]", "", tolower(stringi::stri_trans_general(x, "Latin-ASCII")))
}

usable <- usable |>
  filter(!is.na(first_author), !is.na(year), !is.na(title)) |>
  mutate(
    short_title = substr(normalise(title), 1, 20),
    work = paste(normalise(first_author), year, short_title, sep = "_")
  )

usable |>
  summarise(
    title = first(title),
    documents = n_distinct(doc),
    papers = n_distinct(doc[kind == "paper"]),
    speeches = n_distinct(doc[kind == "speech"]),
    .by = c(work, first_author, year)
  ) |>
  arrange(desc(documents)) |>
  slice_head(n = 8) |>
  select(first_author, year, title, papers, speeches) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: carney
usable |>
  filter(first_author == "Carney", grepl("breakingthetragedy", work)) |>
  count(work) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: institutions
usable |>
  filter(grepl("^NGFS$|Greening the Financial System", first_author)) |>
  count(first_author, sort = TRUE) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: alias
aliases <- c(
  "Network for Greening the Financial System" = "NGFS",
  "Network of Central Banks and Supervisors for Greening the Financial System" =
    "NGFS",
  "European Central Bank" = "ECB",
  "International Monetary Fund" = "IMF",
  "European Environment Agency" = "EEA",
  "International Energy Agency" = "IEA"
)

usable |>
  mutate(institution = coalesce(aliases[first_author], first_author)) |>
  filter(category == "Institution as author") |>
  summarise(references = n(), documents = n_distinct(doc), .by = institution) |>
  arrange(desc(documents)) |>
  slice_head(n = 8) |>
  knitr::kable()


## -----------------------------------------------------------------------------
#| label: grey-model
#| eval: false
# parsed <- parse_ref_to_df(
#   references$text,
#   doc = references$doc,
#   clean = FALSE,
#   score = TRUE,
#   parser_model = download_model()
# )

