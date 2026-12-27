library(testthat)
library(data.table)
library(here)

source(here("R/fnt_corpus.R"), encoding = "UTF-8")

TEXTS <- c(
  copula = "La fille est heureuse. Nous pourrions observer le chat du voisin.",
  plain  = "Ce livre que les enfants lisent raconte une histoire."
)

parse_native <- function(txt, ...) {
  parse_text(txt, backend = "trankit_native", show_progress = FALSE, ...)
}

skip_without_native <- function() {
  skip_if_not_installed("trankitnative")
  home <- Sys.getenv("TRANKIT_MODEL_HOME", "~/.cache/trankit-alsi")
  skip_if_not(file.exists(file.path(home, "alsi-fr.trankit")),
              "alsi-fr.trankit not available")
}

test_that("trankit_native: input errors are reported before loading a model", {
  expect_error(parse_native(c(a = "Bonjour.", a = "Au revoir.")),
               "duplicate doc_id")
  expect_error(parse_native(TEXTS, trankit_model = "/no/such.trankit"),
               "model file not found at")
  expect_error(parse_native(TEXTS, trankit_model = "no-such-model"),
               "no-such-model.trankit")
  # A folder is a Python checkpoint, not a packed model.
  expect_error(parse_native(TEXTS, trankit_model = tempdir()),
               "model file not found at")
})

test_that("trankit_native: gives words, lemmas and the ALSI copula tree", {
  skip_without_native()
  dt <- parse_native(TEXTS)

  expect_identical(names(dt), c(
    "doc_id", "paragraph_id", "sentence_id", "term_id", "token_id", "token",
    "lemma", "upos", "xpos", "feats", "head_token_id", "dep_rel",
    "ud_head_token_id", "ud_dep_rel"
  ))
  expect_identical(unique(dt$doc_id), names(TEXTS))
  expect_identical(dt$term_id, seq_len(nrow(dt)))

  first <- dt[doc_id == "copula" & sentence_id == 1L]
  expect_identical(first$token, c("La", "fille", "est", "heureuse", "."))
  expect_identical(first$ud_dep_rel[3], "cop")
  expect_identical(first$head_token_id[3], 0L)
  expect_identical(first$dep_rel[3:4], c("root", "xcomp"))
  expect_identical(first$upos[3], "VERB")

  second <- dt[doc_id == "copula" & sentence_id == 2L]
  expect_identical(second$lemma[2], "pouvoir")
  expect_identical(second$token[6:7], c("de", "le"))

  ud <- parse_native(TEXTS, reparse_copulas = FALSE)
  expect_identical(ud$dep_rel, dt$ud_dep_rel)
  expect_identical(ud$head_token_id, dt$ud_head_token_id)
})

test_that("trankit_native: a model can be given by name or by path", {
  skip_without_native()
  home <- Sys.getenv("TRANKIT_MODEL_HOME", "~/.cache/trankit-alsi")
  by_path <- parse_native(TEXTS,
                          trankit_model = file.path(home, "alsi-fr.trankit"))
  expect_equal(parse_native(TEXTS, trankit_model = "alsi-fr"), by_path)
  expect_equal(parse_native(TEXTS), by_path)
})

test_that("trankit_native: chunks, data.frames and empty input", {
  skip_without_native()
  df <- data.frame(doc_id = names(TEXTS), text = unname(TEXTS))
  expect_equal(parse_native(df, chunk_size = 1L), parse_native(TEXTS))
  expect_equal(nrow(parse_native(df[0, ])), 0L)
  expect_equal(nrow(parse_native(c(a = "", b = " "))), 0L)
})
