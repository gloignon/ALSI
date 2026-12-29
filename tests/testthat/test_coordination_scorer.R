library(testthat)
library(data.table)
source(test_path("..", "..", "R", "fnt_corpus.R"), encoding = "UTF-8")

scorer_path <- test_path("..", "..", "R", "coordination-v1.rds")
model_path <- Sys.getenv("ALSI_COORDINATION_MODEL",
                         unset = "/Volumes/Shared/ALSI_dev/training/models/fr_gsd_alsi_20261227_075156.udpipe")
embedded_path <- Sys.getenv("ALSI_EMBEDDED_MODEL", unset = "")
texts <- c(a = "Le ciel est bleu et les oiseaux chantent.",
           b = "Les films de médecins et scientifiques fous.",
           c = "Il parle du travail des chercheurs et des étudiants.",
           d = "Je sens qu'entre ça et les films de médecins et scientifiques fous que nous avons déjà vus, nous pourrions entreprendre un autre chemin pour l'origine.")

test_that("coordination scoring requires a dependency parser and compatible model", {
  expect_error(parse_text(texts, backend = "spacy", coordination_scorer = scorer_path), "requires UDPipe")
  expect_error(parse_text(texts, parser = "none", coordination_scorer = scorer_path), "requires UDPipe")
  expect_error(parse_text(texts, coordination_scorer = tempfile()), "existing RDS")
  skip_if_not(file.exists(model_path))
  bad <- readRDS(scorer_path)
  bad$model_sha256 <- strrep("0", 64L)
  file <- tempfile()
  on.exit(unlink(file))
  saveRDS(bad, file)
  expect_error(parse_text(texts, ud_model = model_path, coordination_scorer = file,
                          show_progress = FALSE), "SHA-256")
})

test_that("an embedded scorer is applied once and matches the separate scorer", {
  skip_if_not(file.exists(embedded_path) && file.exists(model_path))
  original <- parse_text(texts, ud_model = model_path, coordination_scorer = scorer_path,
                         show_progress = FALSE)
  embedded <- parse_text(texts, ud_model = embedded_path, show_progress = FALSE)
  expect_identical(embedded, original)
  expect_error(parse_text(texts, ud_model = embedded_path, coordination_scorer = scorer_path),
               "already contains")
  tags <- parse_text(texts, ud_model = embedded_path, parser = "none",
                     reparse_copulas = FALSE, show_progress = FALSE)
  expect_false("pre_coordination_head_token_id" %in% names(tags))
})

test_that("the optional scorer runs after corrections and is independent of chunking", {
  skip_if_not(file.exists(model_path))
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
  lexicon <- data.table(form = "médecins", lemma = "médecin", upos = "NOUN")
  for (copulas in c(FALSE, TRUE)) {
    run <- function(...) parse_text(texts, ud_model = model_path, lexicon = lexicon,
                                    show_progress = FALSE, chunk_size = 1L,
                                    reparse_copulas = copulas, ...)
    original <- run()
    expect_identical(original, run(coordination_scorer = NULL))
    scored <- run(coordination_scorer = scorer_path)
    expect_identical(scored$pre_coordination_head_token_id, original$head_token_id)
    expect_identical(scored[, !c("head_token_id", "pre_coordination_head_token_id")],
                     original[, !"head_token_id"])
    changed <- which(scored$head_token_id != original$head_token_id)
    expect_gt(length(changed), 0L)
    expect_true(all(scored$dep_rel[changed] == "conj"))
    expect_identical(scored$head_token_id[which(original$dep_rel == "xcomp")],
                     original$head_token_id[which(original$dep_rel == "xcomp")])
    parallel <- run(coordination_scorer = scorer_path, n_cores = 2L,
                    future_plan = future::multisession)
    expect_identical(parallel, scored)
  }
})
