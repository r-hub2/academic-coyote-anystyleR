# Raw tibble built from a recorded anystyle output (fixtures/references.json,
# made with `anystyle -f json parse fixtures/references.txt`, anystyle 1.6.0),
# so that the cleaning rules are tested without anystyle.
fixture_raw <- function(doc = NULL) {
  refs <- readLines(test_path("fixtures", "references.txt"), encoding = "UTF-8")
  records <- jsonlite::read_json(test_path("fixtures", "references.json"), simplifyVector = FALSE)
  if (is.null(doc)) doc <- rep("doc_a", length(refs))
  ids <- tibble::tibble(doc = doc, id_doc = match(doc, unique(doc))) |>
    dplyr::mutate(ref_order = seq_len(dplyr::n()), .by = "doc") |>
    dplyr::mutate(id_ref = paste0(id_doc, "_", ref_order), full_ref = refs) |>
    dplyr::relocate("id_doc", "doc", "ref_order", "id_ref", "full_ref")
  dplyr::bind_cols(ids, records_to_tibble(records))
}

skip_if_no_anystyle <- function() {
  skip_if(is.na(anystyle_path()), "anystyle is not installed")
}
