library(testthat)
library(data.table)
library(here)

source(here("R/fnt_corpus.R"), encoding = "UTF-8")

SPACY_MODEL <- here("models/spacy_fr_gsd_alsi_v1")

EXAMPLE_TEXTS <- c(
  sent1 = "La fille est heureuse.",
  sent2 = "Ce livre que les enfants lisent est facile.",
  sent3 = "Je crois que 80% des statistiques sont inventées."
)

EXPECTED_COLS <- c("doc_id", "sentence_id", "token_id", "token", "lemma",
                   "upos", "dep_rel", "head_token_id")

VALID_UPOS <- c("ADJ","ADP","ADV","AUX","CCONJ","DET","INTJ","NOUN","NUM",
                "PART","PRON","PROPN","PUNCT","SCONJ","SYM","VERB","X")

# ============================================================================
# Error handling — no model needed
# ============================================================================

test_that("spaCy: errors on duplicate doc_ids in data.frame input", {
  dupes <- data.table(doc_id = c("a", "a"), text = c("Bonjour.", "Au revoir."))
  expect_error(
    parse_text(dupes, backend = "spacy", spacy_model = "/irrelevant"),
    "duplicate doc_id"
  )
})

test_that("spaCy: errors on duplicate names in character vector input", {
  dupes <- c(a = "Bonjour.", a = "Au revoir.")
  expect_error(
    parse_text(dupes, backend = "spacy", spacy_model = "/irrelevant"),
    "duplicate doc_id"
  )
})

test_that("spaCy: errors when explicit model path does not exist", {
  expect_error(
    parse_text(EXAMPLE_TEXTS, backend = "spacy", spacy_model = "/no/such/model"),
    "spaCy model not found at"
  )
})

test_that("spaCy: errors when default model directory is absent", {
  skip_if(dir.exists(here("models/spacy_fr_gsd_alsi_v1")),
          "default spaCy model is present — skip default-missing test")
  expect_error(
    parse_text(EXAMPLE_TEXTS, backend = "spacy"),
    "spaCy model not found at"
  )
})

# ============================================================================
# Output correctness — requires the model
# ============================================================================

test_that("spaCy: returns expected columns and non-empty result", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "spacy", spacy_model = SPACY_MODEL)
  expect_true(is.data.table(dt))
  expect_true(nrow(dt) > 0)
  for (col in EXPECTED_COLS)
    expect_true(col %in% names(dt), info = paste("missing column:", col))
})

test_that("spaCy: doc_ids match input names", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "spacy", spacy_model = SPACY_MODEL)
  expect_setequal(unique(dt$doc_id), names(EXAMPLE_TEXTS))
})

test_that("spaCy: token_id is integer with no NAs (no MWT rows)", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "spacy", spacy_model = SPACY_MODEL)
  expect_true(is.integer(dt$token_id))
  expect_false(any(is.na(dt$token_id)))
})

test_that("spaCy: produces only valid UPOS tags", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "spacy", spacy_model = SPACY_MODEL)
  bad <- setdiff(unique(dt$upos), VALID_UPOS)
  expect_equal(bad, character(0), info = paste("unexpected UPOS:", paste(bad, collapse = ", ")))
})

test_that("spaCy: copular être is a VERB heading its clause", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "spacy", spacy_model = SPACY_MODEL)
  cop_rows <- dt[token == "est" & ud_dep_rel == "cop"]
  expect_true(nrow(cop_rows) > 0)
  expect_true(all(cop_rows$upos == "VERB"))
  expect_false(any(cop_rows$dep_rel == "cop"))
})

test_that("spaCy: accepts data.frame input", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  df_in <- data.table(doc_id = names(EXAMPLE_TEXTS), text = unname(EXAMPLE_TEXTS))
  dt <- parse_text(df_in, backend = "spacy", spacy_model = SPACY_MODEL)
  expect_true(is.data.table(dt))
  expect_true(nrow(dt) > 0)
})

test_that("spaCy: returns empty data.table for zero-row input", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  empty <- data.table(doc_id = character(0), text = character(0))
  dt <- parse_text(empty, backend = "spacy", spacy_model = SPACY_MODEL)
  expect_equal(nrow(dt), 0L)
})

# spaCy keeps any whitespace beyond a single space as a token of its own.
parse_spacy_cols <- function(text) {
  as.data.frame(parse_text(c(d = text), backend = "spacy", spacy_model = SPACY_MODEL)[
    , .(sentence_id, token_id, token, upos, head_token_id, dep_rel)])
}

test_that("spaCy: extra whitespace does not change the parse", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  expect_equal(parse_spacy_cols("Il dort\nsur le lit."), parse_spacy_cols("Il dort sur le lit."))
  expect_equal(parse_spacy_cols("\n\n  Il  dort\tsur le lit. \n"), parse_spacy_cols("Il dort sur le lit."))
  expect_equal(parse_spacy_cols("Il dit\u00a0: \u00ab\u202fBonjour\u202f\u00bb."),
               parse_spacy_cols("Il dit : \u00ab Bonjour \u00bb."))
})

test_that("spaCy: a blank line ends the sentence and is not a word", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  second <- parse_spacy_cols("Elle mange une pomme.")
  for (gap in c("\n\n", "\r\n\r\n", "\n \t\n\n")) {
    dt <- parse_spacy_cols(paste0("Le titre", gap, "Elle mange une pomme."))
    expect_false(any(grepl("^\\s*$", dt$token)))
    expect_equal(dt$token[dt$sentence_id == 1L], c("Le", "titre"))
    last <- dt[dt$sentence_id == 2L, ]
    expect_equal(last$token, second$token)
    expect_equal(last$token_id, second$token_id)
    expect_equal(last$head_token_id, second$head_token_id)
  }
})

test_that("spaCy: paragraphs are numbered and sentence numbers continue across them", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  dt <- parse_text(c(d = "Il dort. Elle rit.\n\nIl mange."), backend = "spacy", spacy_model = SPACY_MODEL)
  ids <- unique(dt[, .(paragraph_id, sentence_id)])
  expect_equal(ids$paragraph_id, c(1L, 1L, 2L))
  expect_equal(ids$sentence_id, 1:3)
})

test_that("spaCy: whitespace-only documents give no rows and keep others intact", {
  skip_if_not(dir.exists(SPACY_MODEL), "spaCy model not available")
  dt <- parse_text(c(a = "\n\n \u00a0", b = "Il dort."), backend = "spacy", spacy_model = SPACY_MODEL)
  expect_equal(unique(dt$doc_id), "b")
  expect_equal(dt$token, c("Il", "dort", "."))
})
