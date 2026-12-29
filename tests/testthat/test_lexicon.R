library(testthat)
library(data.table)
library(here)

source(here("R/fnt_corpus.R"), encoding = "UTF-8")

entry <- function(form, lemma, upos, feats = NA_character_) {
  data.table(form, lemma, upos, feats)
}
LEXICON <- rbind(
  entry("paiement", "paiement", "NOUN", "Gender=Masc|Number=Sing"),
  entry("semblent", "sembler", "VERB",
        c("Mood=Ind|Tense=Pres|VerbForm=Fin", "Mood=Sub|Tense=Pres|VerbForm=Fin")),
  entry("veuillez", "vouloir", "VERB", "Mood=Imp|Tense=Pres|VerbForm=Fin"),
  entry("suis", c("\u00eatre", "suivre"), "VERB", "Mood=Ind|Tense=Pres|VerbForm=Fin"),
  entry("vis", c("vivre", "voir"), "VERB",
        c("Mood=Ind|Tense=Pres|VerbForm=Fin", "Mood=Ind|Tense=Past|VerbForm=Fin")),
  entry("ferme", c("ferme", "fermer"), c("NOUN", "VERB")),
  entry("paris", "Paris", "PROPN"),
  entry("lui-m\u00eame", "lui-m\u00eame", "PRON")
)

words <- function(token, upos, lemma = token, feats = NA_character_) {
  data.table(doc_id = "d", paragraph_id = 1L, sentence_id = 1L,
             token_id = as.character(seq_along(token)), token, lemma, upos,
             xpos = "x", feats, head_token_id = "0", dep_rel = "root")
}
fix <- function(dt, ...) .apply_lexicon(dt, .load_parse_lexicon(LEXICON), ...)

test_that("tags: only an impossible tag with one alternative is corrected", {
  before <- words(c("Paiement", "semblent", "ferme", "paris", "inconnu", "paiement"),
                  c("ADV", "ADJ", "ADJ", "NOUN", "ADV", "NOUN"))
  dt <- fix(before, fix_tags = TRUE)
  expect_identical(dt$upos, c("NOUN", "VERB", "ADJ", "NOUN", "ADV", "NOUN"))
  expect_identical(dt$model_upos, before$upos)
  # One bundle of features is copied. Several are ambiguous.
  expect_identical(dt$feats[1:2], c("Gender=Masc|Number=Sing", NA))
  expect_identical(dt$xpos, c(NA, NA, "x", "x", "x", "x"))
  # The new tag gives access to the lemma.
  expect_identical(dt$lemma[2], "sembler")
  # The input is not modified.
  expect_identical(before$upos[1], "ADV")
  expect_false("model_lemma" %in% names(before))
})

test_that("tags: names, numbers, symbols and missing tags are left alone", {
  dt <- fix(words(rep("paiement", 6), c("PROPN", "X", "NUM", "SYM", "PUNCT", NA)),
            fix_tags = TRUE)
  expect_identical(dt$upos, dt$model_upos)
  expect_identical(dt$lemma, dt$model_lemma)
})

test_that("lemmas: corrected only when a single one fits", {
  fin <- function(tense) paste0("Mood=Ind|Tense=", tense, "|VerbForm=Fin")
  dt <- fix(words(
    token = c("Veuillez", "suis", "vis", "vis", "vis", "lui-m\u00eame", "ferme"),
    upos  = c("VERB", "VERB", "VERB", "VERB", "VERB", "PRON", "ADJ"),
    lemma = c("veuiller", "suir", "vir", "vir", "vir", "lui", "ferm"),
    feats = c(NA, fin("Pres"), fin("Pres"), fin("Past"), NA, NA, NA)))
  expect_identical(dt$lemma,
                   c("vouloir", "suir", "vivre", "voir", "vir", "lui", "ferm"))
  expect_false("model_upos" %in% names(dt))
})

test_that("lexicon: errors are reported, and a newer file is read again", {
  expect_error(parse_text("a", backend = "spacy", lexicon = LEXICON), "only works with")
  expect_error(.load_parse_lexicon("/no/such.rds"), "Dictionary not found at")
  expect_error(.load_parse_lexicon(1), "data.frame or the path")
  expect_error(.load_parse_lexicon(data.frame(form = "a")), "columns form, lemma and upos")
  expect_error(.load_parse_lexicon(entry("a", NA_character_, "NOUN")), "must not be missing")
  expect_null(.load_parse_lexicon(NULL))

  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file))
  saveRDS(LEXICON, file)
  expect_equal(.load_parse_lexicon(file), .load_parse_lexicon(LEXICON))
  saveRDS(LEXICON[1], file)
  Sys.setFileTime(file, Sys.time() + 5)
  expect_equal(.load_parse_lexicon(file), .load_parse_lexicon(LEXICON[1]))
})

test_that("a sentence that cannot be parsed again stops with a message", {
  expect_error(fix(words("paiement", "ADV"), fix_tags = TRUE,
                   reparser = function(x) x[0]), "could not be parsed again")
})

test_that("udpipe: a corrected tag changes the tree of its sentence only", {
  model <- here("models/french_gsd-remix_3.udpipe")
  skip_if_not(file.exists(model), "French UDPipe model not available")
  skip_if_not_installed("udpipefast")
  parse <- function(...) {
    parse_text(c(a = "Le chat dort. La belle ferme la porte du parc.",
                 b = "Les enfants jouent au parc."),
               ud_model = model, show_progress = FALSE, ...)
  }
  plain <- parse(reparse_copulas = FALSE)
  # An artificial entry that forces another tag on a word of one sentence.
  target <- plain[doc_id == "a" & sentence_id == 2L & token == "ferme"]
  other <- if (target$upos == "VERB") "NOUN" else "VERB"
  forced <- entry("ferme", if (other == "VERB") "fermer" else "ferme", other)
  fixed <- parse(reparse_copulas = FALSE, lexicon = forced)

  expect_identical(fixed[token == "ferme", upos], other)
  expect_identical(fixed$model_upos, plain$upos)
  expect_identical(fixed$model_lemma, plain$lemma)
  same <- fixed$doc_id == "b" | fixed$sentence_id == 1L
  expect_equal(fixed[same, names(plain), with = FALSE], plain[same])
  tree <- c("head_token_id", "dep_rel")
  expect_false(isTRUE(all.equal(fixed[!same, ..tree], plain[!same, ..tree])))
  # Contracted words stay in place, without a head.
  expect_identical(fixed$token_id, plain$token_id)
  expect_true(all(is.na(fixed[grepl("-", token_id), head_token_id])))

  # The copula step starts from the corrected tree.
  with_copulas <- parse(lexicon = forced)
  expect_identical(with_copulas$ud_head_token_id, fixed$head_token_id)
  # Without a parser, tags are corrected and there is no tree.
  tagged <- parse(lexicon = forced, parser = "none", reparse_copulas = FALSE)
  expect_identical(tagged$upos, fixed$upos)
  expect_true(all(is.na(tagged$head_token_id)))
  # Nothing to correct: nothing changes.
  none <- parse(lexicon = entry("zzz", "zzz", "NOUN"))
  usual <- as.data.frame(parse())
  expect_equal(as.data.frame(none)[names(usual)], usual)
})
