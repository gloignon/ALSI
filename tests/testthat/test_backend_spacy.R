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
