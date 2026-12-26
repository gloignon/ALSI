# Copular être heads its clause, as sembler does (ALSI convention).

library(data.table)
library(testthat)
source("../../R/fnt_corpus.R", encoding = "UTF-8")

ud_sentence <- function() {
  data.table(
    doc_id = "d1", paragraph_id = 1L, sentence_id = 1L,
    token_id = c("1", "2", "3"), token = c("Il", "est", "gris"),
    lemma = c("il", "être", "gris"), upos = c("PRON", "AUX", "ADJ"),
    xpos = NA_character_, feats = NA_character_,
    head_token_id = c("3", "3", "0"), dep_rel = c("nsubj", "cop", "root")
  )
}

# Stands in for a parser: sees the substituted forms, returns a given tree.
fake_reparser <- function(head, rel, seen = new.env()) {
  function(words) {
    seen$verbs <- c(seen$verbs, words$token[2])
    words[, .(.sent, token, head_token_id = head, dep_rel = rel)]
  }
}

test_that("the copula takes the head and tag, and the UD tree is kept", {
  seen <- new.env()
  out <- reparse_copular_etre(
    ud_sentence(), fake_reparser(c("2", "0", "2"), c("nsubj", "root", "xcomp"), seen))

  expect_identical(seen$verbs, "parait")
  expect_identical(out$token, c("Il", "est", "gris"))
  expect_identical(out$lemma, c("il", "être", "gris"))
  expect_identical(out$upos, c("PRON", "VERB", "ADJ"))
  expect_identical(out$head_token_id, c("2", "0", "2"))
  expect_identical(out$dep_rel, c("nsubj", "root", "xcomp"))

  ud <- restore_ud_tree(out)
  expect_identical(ud$head_token_id, c("3", "3", "0"))
  expect_identical(ud$dep_rel, c("nsubj", "cop", "root"))
})

test_that("unusable parses keep the original tree, with a warning", {
  bad <- list(
    still_cop = fake_reparser(c("3", "3", "0"), c("nsubj", "cop", "root")),
    two_roots = fake_reparser(c("0", "0", "2"), c("root", "root", "xcomp")),
    cycle     = fake_reparser(c("3", "0", "1"), c("nsubj", "root", "xcomp")),
    no_result = function(words) data.table()
  )
  for (reparser in bad) {
    expect_warning(out <- reparse_copular_etre(ud_sentence(), reparser), "1 of 1")
    expect_identical(out$dep_rel, c("nsubj", "cop", "root"))
    expect_identical(out$upos[2], "VERB")
  }
})

test_that("sembler is tried when paraitre fails", {
  seen <- new.env()
  reparser <- function(words) {
    seen$verbs <- c(seen$verbs, words$token[2])
    if (words$token[2] == "parait") return(data.table())
    words[, .(.sent, token, head_token_id = c("2", "0", "2"),
              dep_rel = c("nsubj", "root", "xcomp"))]
  }
  out <- reparse_copular_etre(ud_sentence(), reparser)
  expect_identical(seen$verbs, c("parait", "semble"))
  expect_identical(out$dep_rel[2], "root")
})

test_that("sentences without copular être are never reparsed", {
  fail <- function(words) stop("should not be called")
  auxiliary <- ud_sentence()[2, dep_rel := "aux:tense"]
  english <- ud_sentence()[2, lemma := "be"]
  expect_identical(reparse_copular_etre(auxiliary, fail)$upos[2], "AUX")
  expect_identical(reparse_copular_etre(english, fail)$dep_rel[2], "cop")
})

test_that("substituted forms keep case and cover unknown forms", {
  expect_identical(.substitute_etre_form(c("est", "Est", "EST", "sera"), "paraitre"),
                   c("parait", "Parait", "PARAIT", "paraitra"))
  expect_identical(.substitute_etre_form("fussions", "sembler"), "sembler")
  expect_length(unique(lengths(.etre_substitutes)), 1L)
})

test_that("être and sembler get the same tree from the default UDPipe model", {
  model <- "../../models/french_gsd-remix_3.udpipe"
  skip_if_not(file.exists(model), "UDPipe model not available")
  shape <- function(x, ...) {
    d <- parse_text(x, ud_model = model, show_progress = FALSE, ...)
    paste(d$head_token_id, d$dep_rel)
  }
  pairs <- list(c("Il est gris.", "Il semble gris."),
                c("Paul est souvent malade.", "Paul semble souvent malade."),
                c("Paul est très malade.", "Paul semble très malade."),
                c("Marie croit que Paul est malade.",
                  "Marie croit que Paul semble malade."))
  for (p in pairs) expect_identical(shape(p[1]), shape(p[2]), info = p[1])
  # Off switch: the parser's own tree.
  expect_false(identical(shape("Il est gris.", reparse_copulas = FALSE),
                         shape("Il semble gris.")))
})
