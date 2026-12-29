library(testthat)
library(data.table)

source("../../R/fnt_pos_surprisal_nn.R", encoding = "UTF-8")

MODEL <- "../../models/pos_lm_fr_gsd_alsi.Rds"

# Three sentences in two documents, of different lengths.
make_tagged_corpus <- function() {
  data.table(
    doc_id = rep(c("doc1", "doc2"), c(7L, 4L)),
    sentence_id = rep(c(1L, 2L, 1L), c(4L, 3L, 4L)),
    token_id = as.character(c(1:4, 1:3, 1:4)),
    upos = c("DET", "NOUN", "VERB", "PUNCT", "PRON", "VERB", "ADV",
             "PRON", "VERB", "NOUN", "PUNCT")
  )
}

test_that("scores equal the PyTorch scorer's", {
  # Values from py/pos_lm_scoring.py in single precision.
  dt <- data.table(doc_id = "d", sentence_id = 1L, token_id = as.character(1:2),
                   upos = c("DET", "NOUN"))
  scores <- pos_surprisal_nn(dt, MODEL)$token_surprisal
  expect_equal(scores$pos_surprisal_nn, c(1.4641863, 0.2703798),
               tolerance = 1e-5)
})

test_that("each sentence is scored alone, whatever the batch", {
  model <- .read_pos_lm(MODEL)
  sequences <- list(c("DET", "NOUN", "VERB", "PUNCT"), "INTJ", character(0),
                    c("PRON", "VERB"), c("NOUN", "NEWTAG", "VERB"))
  alone <- lapply(sequences, function(x) .score_tag_sequences(list(x), model))
  for (batch_size in c(1L, 2L, 256L)) {
    together <- .score_tag_sequences(sequences, model, batch_size)
    for (measure in c("surprisal", "entropy")) {
      expect_equal(together[[measure]],
                   unlist(lapply(alone, `[[`, measure)), tolerance = 1e-12)
    }
  }
  # Only the unknown tag's own surprisal is missing.
  expect_identical(which(is.na(together$surprisal)), 9L)
  expect_false(anyNA(together$entropy))
})

test_that("scores stay on their tokens when sentences are interleaved", {
  corpus <- make_tagged_corpus()
  shuffled <- corpus[order(as.integer(token_id))]
  key <- c("doc_id", "sentence_id", "token_id")
  a <- pos_surprisal_nn(corpus, MODEL)$token_surprisal
  b <- pos_surprisal_nn(shuffled, MODEL)$token_surprisal
  expect_equal(b[a, on = key]$pos_surprisal_nn, a$pos_surprisal_nn)
  expect_equal(b[a, on = key]$pos_entropy_reduction_nn,
               a$pos_entropy_reduction_nn)
})

test_that("excluded tags and rows without a tag leave the context", {
  corpus <- make_tagged_corpus()
  full <- pos_surprisal_nn(corpus[upos != "PUNCT"], MODEL)
  expect_equal(pos_surprisal_nn(corpus, MODEL, exclude_pos = "PUNCT"), full)
  corpus[upos == "PUNCT", upos := NA_character_]
  expect_equal(pos_surprisal_nn(corpus, MODEL), full)
  expect_named(full, c("token_surprisal", "sent_surprisal", "doc_surprisal"))
})

test_that("a PyTorch checkpoint is refused with directions", {
  expect_error(pos_surprisal_nn(make_tagged_corpus(), "models/x.pt"), "Rds")
})
