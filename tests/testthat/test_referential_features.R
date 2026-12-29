library(testthat)
library(data.table)

source("../../R/fnt_counters.R", encoding = "UTF-8")

test_that("contracted forms without a tag count as words only", {
  # "Il parle du chat": the row for "du" has no UPOS, and its parts "de" and
  # "le" are not countable, as after post_process_lexicon().
  corpus <- data.table(
    doc_id = "d",
    token  = c("il", "parle", "du", "de", "le", "chat"),
    upos   = c("PRON", "VERB", NA, "ADP", "DET", "NOUN"),
    feats  = c("Person=3|PronType=Prs", NA, NA, NA, "Definite=Def", NA),
    compte = c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE)
  )
  result <- referential_features(corpus)
  expect_equal(result$ref_pron_per_noun, 1)
  expect_equal(result$ref_pron_per_word, 1 / 4)
  expect_equal(result$ref_personal_pron_per_word, 1 / 4)
  expect_equal(result$ref_def_art_per_noun, 0)
  expect_equal(result$ref_def_art_per_word, 0)
})

test_that("a document without nouns has missing noun ratios", {
  corpus <- data.table(doc_id = "d", upos = c("PRON", NA), feats = NA_character_,
                       compte = TRUE)
  result <- referential_features(corpus)
  expect_true(is.na(result$ref_pron_per_noun))
  expect_equal(result$ref_pron_per_word, 1 / 2)
})
