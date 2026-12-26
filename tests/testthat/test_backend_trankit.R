library(testthat)
library(data.table)
library(here)

source(here("R/fnt_corpus.R"), encoding = "UTF-8")

TRANKIT_MODEL <- here("models/trankit_fr_v1")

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

test_that("Trankit: errors on duplicate doc_ids in data.frame input", {
  dupes <- data.table(doc_id = c("a", "a"), text = c("Bonjour.", "Au revoir."))
  expect_error(
    parse_text(dupes, backend = "trankit", trankit_model = "/irrelevant"),
    "duplicate doc_id"
  )
})

test_that("Trankit: errors on duplicate names in character vector input", {
  dupes <- c(a = "Bonjour.", a = "Au revoir.")
  expect_error(
    parse_text(dupes, backend = "trankit", trankit_model = "/irrelevant"),
    "duplicate doc_id"
  )
})

test_that("Trankit: errors when explicit model path does not exist", {
  expect_error(
    parse_text(EXAMPLE_TEXTS, backend = "trankit", trankit_model = "/no/such/model"),
    "Trankit model not found at"
  )
})

test_that("Trankit: a model path with a separator is treated as a local directory, not a release name", {
  # NULL / bare names go to the released-model registry (needs the fork + network on first use);
  # anything containing a path separator must exist locally and fail before Python starts.
  expect_error(
    parse_text(EXAMPLE_TEXTS, backend = "trankit", trankit_model = "models/does_not_exist"),
    "Trankit model not found at"
  )
})

# ============================================================================
# Output correctness — requires the model
# ============================================================================

test_that("Trankit: returns expected columns and non-empty result", {
  skip_if_not(dir.exists(TRANKIT_MODEL), "Trankit model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "trankit", trankit_model = TRANKIT_MODEL)
  expect_true(is.data.table(dt))
  expect_true(nrow(dt) > 0)
  for (col in EXPECTED_COLS)
    expect_true(col %in% names(dt), info = paste("missing column:", col))
})

test_that("Trankit: doc_ids match input names", {
  skip_if_not(dir.exists(TRANKIT_MODEL), "Trankit model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "trankit", trankit_model = TRANKIT_MODEL)
  expect_setequal(unique(dt$doc_id), names(EXAMPLE_TEXTS))
})

test_that("Trankit: produces only valid UPOS tags", {
  skip_if_not(dir.exists(TRANKIT_MODEL), "Trankit model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "trankit", trankit_model = TRANKIT_MODEL)
  bad <- setdiff(unique(dt$upos), VALID_UPOS)
  expect_equal(bad, character(0), info = paste("unexpected UPOS:", paste(bad, collapse = ", ")))
})

test_that("Trankit: copular être is a VERB heading its clause", {
  skip_if_not(dir.exists(TRANKIT_MODEL), "Trankit model not available")
  dt <- parse_text(EXAMPLE_TEXTS, backend = "trankit", trankit_model = TRANKIT_MODEL)
  cop_rows <- dt[token == "est" & ud_dep_rel == "cop"]
  expect_true(nrow(cop_rows) > 0)
  expect_true(all(cop_rows$upos == "VERB"))
  expect_false(any(cop_rows$dep_rel == "cop"))
})

test_that("Trankit: accepts data.frame input", {
  skip_if_not(dir.exists(TRANKIT_MODEL), "Trankit model not available")
  df_in <- data.table(doc_id = names(EXAMPLE_TEXTS), text = unname(EXAMPLE_TEXTS))
  dt <- parse_text(df_in, backend = "trankit", trankit_model = TRANKIT_MODEL)
  expect_true(is.data.table(dt))
  expect_true(nrow(dt) > 0)
})

test_that("Trankit: returns empty data.table for zero-row input", {
  skip_if_not(dir.exists(TRANKIT_MODEL), "Trankit model not available")
  empty <- data.table(doc_id = character(0), text = character(0))
  dt <- parse_text(empty, backend = "trankit", trankit_model = TRANKIT_MODEL)
  expect_equal(nrow(dt), 0L)
})
