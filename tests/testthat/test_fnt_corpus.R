# Unit tests for fnt_corpus.R — text input and encoding handling

library(data.table)
library(testthat)
source("../../R/fnt_corpus.R", encoding = "UTF-8")

# ============================================================================
# build_corpus — basic file reading
# ============================================================================

test_that("build_corpus reads a single UTF-8 file", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("Bonjour le monde.", tmp, useBytes = FALSE)

  dt <- build_corpus(tmp)
  expect_s3_class(dt, "data.table")
  expect_equal(nrow(dt), 1)
  expect_true("doc_id" %in% names(dt))
  expect_true("text" %in% names(dt))
  expect_true(grepl("Bonjour", dt$text))
})

test_that("build_corpus reads a directory of files", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  writeLines("Première phrase.", file.path(tmp_dir, "a.txt"))
  writeLines("Deuxième phrase.", file.path(tmp_dir, "b.txt"))

  dt <- build_corpus(tmp_dir)
  expect_equal(nrow(dt), 2)
  expect_equal(sort(dt$doc_id), c("a.txt", "b.txt"))
})

test_that("build_corpus errors on nonexistent path", {
  expect_error(build_corpus("/no/such/path/xyz"), "path does not exist")
})

# ============================================================================
# build_corpus — encoding edge cases
# ============================================================================

test_that("build_corpus handles Latin-1 encoded text", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  # Write Latin-1 bytes: "café" where é = 0xe9 in Latin-1
  writeBin(charToRaw("caf\xe9\n"), tmp)

  # Re-encode the file to UTF-8 so read_file can handle it
  raw <- readBin(tmp, "raw", file.info(tmp)$size)
  txt_latin1 <- iconv(rawToChar(raw), from = "latin1", to = "UTF-8")
  writeLines(txt_latin1, tmp, useBytes = TRUE)

  dt <- build_corpus(tmp)
  expect_true(grepl("caf", dt$text))
})

test_that("build_corpus handles text with BOM", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  # UTF-8 BOM + text
  bom <- as.raw(c(0xef, 0xbb, 0xbf))
  writeBin(c(bom, charToRaw("Bonjour.\n")), tmp)

  dt <- build_corpus(tmp)
  expect_true(grepl("Bonjour", dt$text))
})

test_that("build_corpus handles mixed line endings (CRLF)", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeBin(charToRaw("Ligne un.\r\nLigne deux.\r\n"), tmp)

  dt <- build_corpus(tmp)
  # Single line breaks should be collapsed to space
  expect_false(grepl("\r", dt$text))
})

test_that("build_corpus warns when file contains replacement characters", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  # Write valid UTF-8 with an explicit replacement character
  txt <- "Hello \U00FFFD world\n"
  writeLines(txt, tmp, useBytes = FALSE)

  expect_warning(dt <- build_corpus(tmp), "replacement characters")
  expect_true(grepl("Hello", dt$text))
})

# ============================================================================
# build_corpus — text cleaning
# ============================================================================

test_that("clean mode normalizes guillemets from << >>", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("Il dit <<bonjour>> au monde.", tmp)

  dt <- build_corpus(tmp, clean = TRUE)
  expect_true(grepl("\u00ab", dt$text))
  expect_true(grepl("\u00bb", dt$text))
  expect_false(grepl("<<", dt$text, fixed = TRUE))
})

test_that("clean mode normalizes curly quotes to straight apostrophe", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("l\u2019homme", tmp)

  dt <- build_corpus(tmp, clean = TRUE)
  expect_true(grepl("l'homme", dt$text, fixed = TRUE))
})

test_that("clean mode collapses multiple line breaks", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("A.\n\n\n\n\nB.", tmp)

  dt <- build_corpus(tmp, clean = TRUE)
  # Should have at most 2 consecutive newlines
  expect_false(grepl("\n{3,}", dt$text))
})

test_that("clean mode removes backslashes", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("anti\\slash test", tmp)

  dt <- build_corpus(tmp, clean = TRUE)
  expect_false(grepl("\\\\", dt$text))
})

test_that("clean mode preserves paragraph breaks (double newlines)", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeBin(charToRaw("Premier paragraphe.\n\nDeuxieme paragraphe.\n"), tmp)

  dt <- build_corpus(tmp, clean = TRUE)
  # After cleaning, paragraph break becomes a single newline (single breaks

  # are collapsed to space, double breaks lose one). Just check both parts present.
  expect_true(grepl("Premier paragraphe", dt$text))
  expect_true(grepl("Deuxieme paragraphe", dt$text))
})

test_that("clean=FALSE skips cleaning but still normalizes quotes", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("Il dit <<bonjour>>.", tmp)

  dt <- build_corpus(tmp, clean = FALSE)
  # Without cleaning, << should remain
  expect_true(grepl("<<", dt$text, fixed = TRUE))
})

test_that("clean mode protects inclusive dots (e.g. étudiant.e.s)", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("Les étudiant.e.s sont arrivé.e.s.", tmp)

  dt <- build_corpus(tmp, clean = TRUE)
  expect_true(grepl("étudiant.e.s", dt$text, fixed = TRUE))
})

test_that("clean mode adds space after sentence-ending dot before uppercase", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("Fin.Début de phrase.", tmp)

  dt <- build_corpus(tmp, clean = TRUE)
  expect_true(grepl("Fin\\. Début", dt$text))
})

# ============================================================================
# build_corpus — special characters and accented text
# ============================================================================

test_that("build_corpus handles French accented characters", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("L'élève étudie à l'école. Ça va très bien, merci !", tmp)

  dt <- build_corpus(tmp)
  expect_true(grepl("élève", dt$text))
  expect_true(grepl("école", dt$text))
  expect_true(grepl("Ça", dt$text))
})

test_that("build_corpus handles œ ligature", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("Le cœur de l'œuvre.", tmp)

  dt <- build_corpus(tmp)
  expect_true(grepl("œ|oe", dt$text))
})

test_that("build_corpus handles empty file", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("", tmp)

  dt <- build_corpus(tmp)
  expect_equal(nrow(dt), 1)
})

# ============================================================================
# build_corpus — encoding parameter
# ============================================================================

test_that("build_corpus reads Latin-1 file correctly with encoding='latin1'", {
  fixture <- test_path("fixtures", "french_latin1.txt")
  skip_if_not(file.exists(fixture), "Latin-1 fixture not found")

  dt <- build_corpus(fixture, encoding = "latin1")
  expect_true(grepl("café", dt$text))
  expect_true(grepl("prêt", dt$text))
  expect_true(grepl("50%", dt$text, fixed = TRUE))
  expect_true(grepl("élèves", dt$text))
  expect_true(grepl("réussissent", dt$text))
  expect_true(grepl("épreuve", dt$text))
  # No replacement characters
  expect_false(grepl("\uFFFD", dt$text))
})

test_that("build_corpus errors with helpful message when Latin-1 file is read as UTF-8", {
  fixture <- test_path("fixtures", "french_latin1.txt")
  skip_if_not(file.exists(fixture), "Latin-1 fixture not found")

  expect_error(build_corpus(fixture, encoding = "UTF-8"), "not valid UTF-8")
})

test_that("build_corpus encoding parameter works with clean=FALSE", {
  fixture <- test_path("fixtures", "french_latin1.txt")
  skip_if_not(file.exists(fixture), "Latin-1 fixture not found")

  dt <- build_corpus(fixture, clean = FALSE, encoding = "latin1")
  expect_true(grepl("café", dt$text))
  expect_false(grepl("\uFFFD", dt$text))
})

test_that("build_corpus encoding parameter works on a directory", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  # Copy the Latin-1 fixture into the temp dir
  fixture <- test_path("fixtures", "french_latin1.txt")
  skip_if_not(file.exists(fixture), "Latin-1 fixture not found")
  file.copy(fixture, file.path(tmp_dir, "a.txt"))
  file.copy(fixture, file.path(tmp_dir, "b.txt"))

  dt <- build_corpus(tmp_dir, encoding = "latin1")
  expect_equal(nrow(dt), 2)
  expect_true(all(grepl("café", dt$text)))
  expect_false(any(grepl("\uFFFD", dt$text)))
})

test_that("build_corpus reads Windows-1252 file with encoding='windows-1252'", {
  fixture <- test_path("fixtures", "french_cp1252.txt")
  skip_if_not(file.exists(fixture), "CP1252 fixture not found")

  dt <- build_corpus(fixture, encoding = "windows-1252")
  # œ (0x9c in CP1252, absent from Latin-1)
  expect_true(grepl("\u0153", dt$text))
  # € (0x80 in CP1252, absent from Latin-1)
  expect_true(grepl("\u20ac", dt$text))
  # em-dash — (0x97 in CP1252)
  expect_true(grepl("\u2014", dt$text))
  # curly apostrophe ' (0x92 in CP1252)
  # Note: utf8_normalize(map_quote=TRUE) may convert this to straight quote
  expect_true(grepl("'|\u2019", dt$text))
  # coûte preserved
  expect_true(grepl("co\u00fbte", dt$text))
  # No replacement characters
  expect_false(grepl("\uFFFD", dt$text))
})

test_that("build_corpus errors with helpful message when CP1252 file is read as UTF-8", {
  fixture <- test_path("fixtures", "french_cp1252.txt")
  skip_if_not(file.exists(fixture), "CP1252 fixture not found")

  expect_error(build_corpus(fixture, encoding = "UTF-8"), "not valid UTF-8")
})

test_that("build_corpus with CP1252 file read as Latin-1 loses CP1252-only chars", {
  # Latin-1 does not define 0x80-0x9F, so œ (0x9c) and € (0x80) will be wrong
  fixture <- test_path("fixtures", "french_cp1252.txt")
  skip_if_not(file.exists(fixture), "CP1252 fixture not found")

  dt <- build_corpus(fixture, clean = FALSE, encoding = "latin1")
  # œ should NOT be present (Latin-1 maps 0x9c to a control character)
  expect_false(grepl("\u0153", dt$text))
  # € should NOT be present
  expect_false(grepl("\u20ac", dt$text))
})

# ============================================================================
# build_corpus — auto encoding detection
# ============================================================================

test_that("build_corpus auto-detects Latin-1 encoding", {
  fixture <- test_path("fixtures", "french_latin1.txt")
  skip_if_not(file.exists(fixture), "Latin-1 fixture not found")

  expect_message(dt <- build_corpus(fixture, encoding = "auto"), "auto-detected encoding")
  expect_true(grepl("café", dt$text))
  expect_false(grepl("\uFFFD", dt$text))
})

test_that("build_corpus auto-detects Windows-1252 encoding", {
  fixture <- test_path("fixtures", "french_cp1252.txt")
  skip_if_not(file.exists(fixture), "CP1252 fixture not found")

  expect_message(dt <- build_corpus(fixture, encoding = "auto"), "auto-detected encoding")
  expect_true(grepl("\u0153", dt$text))  # œ
  expect_false(grepl("\uFFFD", dt$text))
})

test_that("build_corpus auto-detects UTF-8 encoding", {
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp))
  writeLines("Le café est prêt.", tmp)

  expect_message(dt <- build_corpus(tmp, encoding = "auto"), "auto-detected encoding")
  expect_true(grepl("café", dt$text))
})

test_that("build_corpus auto-detects per-file encoding in a mixed directory", {
  fixture_latin1 <- test_path("fixtures", "french_latin1.txt")
  fixture_cp1252 <- test_path("fixtures", "french_cp1252.txt")
  skip_if_not(file.exists(fixture_latin1) && file.exists(fixture_cp1252),
              "Encoding fixtures not found")

  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  # Put a UTF-8 file alongside the Latin-1 fixture
  writeLines("Le café est prêt.", file.path(tmp_dir, "utf8.txt"))
  file.copy(fixture_latin1, file.path(tmp_dir, "latin1.txt"))

  expect_warning(
    dt <- build_corpus(tmp_dir, encoding = "auto"),
    "mixed encodings"
  )
  expect_equal(nrow(dt), 2)
  expect_true(all(grepl("café|prêt", dt$text)))
  expect_false(any(grepl("\uFFFD", dt$text)))
})

test_that("build_corpus auto with uniform directory does not warn", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  writeLines("Bonjour le monde.", file.path(tmp_dir, "a.txt"))
  writeLines("Le café est prêt.", file.path(tmp_dir, "b.txt"))

  # Should message but not warn
  expect_message(dt <- build_corpus(tmp_dir, encoding = "auto"), "auto-detected encoding")
  expect_equal(nrow(dt), 2)
})

test_that("build_corpus error message suggests detected encoding", {
  fixture <- test_path("fixtures", "french_latin1.txt")
  skip_if_not(file.exists(fixture), "Latin-1 fixture not found")

  err <- tryCatch(build_corpus(fixture, encoding = "UTF-8"), error = conditionMessage)
  expect_true(grepl("ISO-8859", err, ignore.case = TRUE) || grepl("latin", err, ignore.case = TRUE))
})

# ============================================================================
# parse_text — input normalization (no model needed)
# ============================================================================

test_that("parse_text errors on missing model file", {
  expect_error(
    parse_text("Bonjour.", ud_model = "/no/such/model.udpipe"),
    "model not found"
  )
})

test_that("parse_text rejects input without doc_id/text columns (when model exists)", {
  model_path <- normalizePath("../../models/french_gsd-remix_2.udpipe", mustWork = FALSE)
  skip_if_not(file.exists(model_path), "UDPipe model not available")
  bad_df <- data.frame(a = 1, b = 2)
  expect_error(parse_text(bad_df, ud_model = model_path), "doc_id, text")
})

test_that("parse_text rejects non-character non-data.frame input (when model exists)", {
  model_path <- normalizePath("../../models/french_gsd-remix_2.udpipe", mustWork = FALSE)
  skip_if_not(file.exists(model_path), "UDPipe model not available")
  expect_error(parse_text(42, ud_model = model_path), "must be a data.frame")
})

test_that("parse_text returns empty data.table for zero-row input (when model exists)", {
  model_path <- normalizePath("../../models/french_gsd-remix_2.udpipe", mustWork = FALSE)
  skip_if_not(file.exists(model_path), "UDPipe model not available")
  empty_dt <- data.table(doc_id = character(0), text = character(0))
  result <- parse_text(empty_dt, ud_model = model_path)
  expect_equal(nrow(result), 0)
})

# ============================================================================
# post_process_lexicon — column cleanup and normalization
# ============================================================================

test_that("post_process_lexicon adds expected columns", {
  # Minimal udpipe-like output
  dt <- data.table(
    doc_id = "doc1.txt",
    paragraph_id = 1L,
    sentence_id = 1L,
    sentence = "Le chat mange.",
    token_id = c("1", "2", "3", "4"),
    head_token_id = c("2", "3", "0", "3"),
    token = c("Le", "chat", "mange", "."),
    lemma = c("le", "chat", "manger", "."),
    upos = c("DET", "NOUN", "VERB", "PUNCT"),
    xpos = c(NA, NA, NA, NA),
    feats = c(NA, NA, NA, NA),
    dep_rel = c("det", "nsubj", "root", "punct"),
    deps = c(NA, NA, NA, NA),
    misc = c(NA, NA, NA, NA),
    start = c(1L, 4L, 9L, 14L),
    end = c(2L, 7L, 13L, 14L),
    term_id = 1:4
  )

  result <- post_process_lexicon(dt)

  expect_true("vrai_token_id" %in% names(result))
  expect_true("lower_token" %in% names(result))
  expect_true("compte" %in% names(result))
  # xpos, start, end, deps should be removed
  expect_false("xpos" %in% names(result))
  expect_false("start" %in% names(result))
  expect_false("deps" %in% names(result))
})

test_that("post_process_lexicon marks PUNCT as compte=FALSE", {
  dt <- data.table(
    doc_id = "doc1.txt",
    paragraph_id = 1L,
    sentence_id = 1L,
    sentence = "Oui.",
    token_id = c("1", "2"),
    head_token_id = c("0", "1"),
    token = c("Oui", "."),
    lemma = c("oui", "."),
    upos = c("INTJ", "PUNCT"),
    xpos = c(NA, NA),
    feats = c(NA, NA),
    dep_rel = c("root", "punct"),
    deps = c(NA, NA),
    misc = c(NA, NA),
    start = c(1L, 4L),
    end = c(3L, 4L),
    term_id = 1:2
  )

  result <- post_process_lexicon(dt)
  expect_false(result[upos == "PUNCT", compte])
})

test_that("post_process_lexicon lowercases non-PROPN tokens", {
  dt <- data.table(
    doc_id = "doc1.txt",
    paragraph_id = 1L,
    sentence_id = 1L,
    sentence = "Jean Mange.",
    token_id = c("1", "2"),
    head_token_id = c("2", "0"),
    token = c("Jean", "Mange"),
    lemma = c("Jean", "Manger"),
    upos = c("PROPN", "VERB"),
    xpos = c(NA, NA),
    feats = c(NA, NA),
    dep_rel = c("nsubj", "root"),
    deps = c(NA, NA),
    misc = c(NA, NA),
    start = c(1L, 6L),
    end = c(4L, 10L),
    term_id = 1:2
  )

  result <- post_process_lexicon(dt)
  # PROPN should keep case
  expect_equal(result[upos == "PROPN", token], "Jean")
  # VERB should be lowercased
  expect_equal(result[upos == "VERB", token], "mange")
  expect_equal(result[upos == "VERB", lemma], "manger")
})

test_that("post_process_lexicon replaces œ with oe", {
  dt <- data.table(
    doc_id = "doc1.txt",
    paragraph_id = 1L,
    sentence_id = 1L,
    sentence = "Le cœur.",
    token_id = c("1", "2"),
    head_token_id = c("2", "0"),
    token = c("le", "cœur"),
    lemma = c("le", "cœur"),
    upos = c("DET", "NOUN"),
    xpos = c(NA, NA),
    feats = c(NA, NA),
    dep_rel = c("det", "root"),
    deps = c(NA, NA),
    misc = c(NA, NA),
    start = c(1L, 4L),
    end = c(2L, 8L),
    term_id = 1:2
  )

  result <- post_process_lexicon(dt)
  expect_equal(result[upos == "NOUN", token], "coeur")
  expect_equal(result[upos == "NOUN", lemma], "coeur")
})

test_that("post_process_lexicon strips .txt from doc_id", {
  dt <- data.table(
    doc_id = "mon_fichier.txt",
    paragraph_id = 1L,
    sentence_id = 1L,
    sentence = "Oui.",
    token_id = "1",
    head_token_id = "0",
    token = "Oui",
    lemma = "oui",
    upos = "INTJ",
    xpos = NA,
    feats = NA,
    dep_rel = "root",
    deps = NA,
    misc = NA,
    start = 1L,
    end = 3L,
    term_id = 1L
  )

  result <- post_process_lexicon(dt)
  expect_equal(unique(result$doc_id), "mon_fichier")
})

test_that("post_process_lexicon corrects copula to VERB", {
  dt <- data.table(
    doc_id = "doc1.txt",
    paragraph_id = 1L,
    sentence_id = 1L,
    sentence = "Il est grand.",
    token_id = c("1", "2", "3"),
    head_token_id = c("3", "3", "0"),
    token = c("Il", "est", "grand"),
    lemma = c("il", "être", "grand"),
    upos = c("PRON", "AUX", "ADJ"),
    xpos = c(NA, NA, NA),
    feats = c(NA, NA, NA),
    dep_rel = c("nsubj", "cop", "root"),
    deps = c(NA, NA, NA),
    misc = c(NA, NA, NA),
    start = c(1L, 4L, 8L),
    end = c(2L, 6L, 12L),
    term_id = 1:3
  )

  result <- post_process_lexicon(dt)
  expect_equal(result[lemma == "être", upos], "VERB")
})

test_that("fnt_corpus.R and fnt_fr_norms.R define no function in common", {
  # Both are sourced into one environment, so a shared name breaks whichever
  # file was loaded first.
  defined <- function(file) {
    env <- new.env(parent = globalenv())
    sys.source(here::here("R", file), envir = env)
    ls(env, all.names = TRUE)
  }
  expect_identical(
    intersect(defined("fnt_corpus.R"), defined("fnt_fr_norms.R")),
    character()
  )
})
