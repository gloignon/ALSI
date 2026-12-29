# ALSI / ILSA
#
# Analyseur Lexicosyntaxique intégré
# Integrated lexicosyntactic analyzer
#
# Author : Guillaume Loignon <loignon.guillaume@uqam.ca>
# Last update: 2026-05-25
#
# ---------------------------------------------------------------------------
# This script is the main demo pipeline for ALSI. It runs every feature
# family on the bundled Vikidia/Wikipedia demo corpus and saves the results
# to out/. It is intended as both a working example and a vignette-style
# walkthrough of ALSI's capabilities.
#
# Sections 1–14 require only R packages (listed below).
# Sections 15–16 (embeddings and LLM surprisal) additionally require Python.
#   - Python is managed automatically via reticulate::py_require(); no manual
#     venv setup is needed.
#   - If Python is not available on your machine those sections are skipped
#     with a warning.
#
# Prerequisites:
#   R packages : data.table, udpipefast, tidyverse, utf8, zoo, future,
#                future.apply, reticulate, effsize
#   Models     : models/french_gsd-remix_3.udpipe
#                models/pos_trigram_fr_gsd_alsi.Rds
#   Lexical DBs: lexical_dbs/dt_eqol.Rds, dt_franqus.rds,
#                dt_manulex_token.Rds, dt_corpus_flelex.Rds
#   Demo corpus: demo_corpora/viki_wiki.zip (200 paired Vikidia/Wikipedia docs)
#
# Output:
#   out/demo_corpus_parsed.Rds          — parsed corpus
#   out/demo_corpus_with_features.Rds   — full features list incl. parsed corpus
#   out/demo_corpus_features_only.Rds   — features only (no parsed corpus)
# ---------------------------------------------------------------------------

library(data.table)
library(udpipefast)
library(tidyverse)
library(utf8)
library(zoo)
library(future)
library(future.apply)

source("R/fnt_setup.R",         encoding = "UTF-8")
source("R/fnt_corpus.R",        encoding = "UTF-8")
source("R/fnt_lexical.R",       encoding = "UTF-8")
source("R/fnt_heights.R",       encoding = "UTF-8")
source("R/fnt_counters.R",      encoding = "UTF-8")
source("R/fnt_pos_surprisal.R", encoding = "UTF-8")
source("R/fnt_pos_surprisal_nn.R", encoding = "UTF-8")
source("R/fnt_deprel_surprisal.R", encoding = "UTF-8")
source("R/fnt_syntactic_complexity.R",  encoding = "UTF-8")
source("R/fnt_tunits.R",     encoding = "UTF-8")
source("R/fnt_morphology.R", encoding = "UTF-8")
source("R/fnt_cohesion.R",      encoding = "UTF-8")
source("R/fnt_utility.R",       encoding = "UTF-8")
source("R/fnt_embeddings.R",    encoding = "UTF-8")
source("R/fnt_burstiness.R",    encoding = "UTF-8")
udmodel_french <- udpipe_load_model(file = "models/french_gsd-remix_3.udpipe")

# Demo workflow ----
# Each block showcases a capability (parsing, counts, lexical enrichment, syntax,
# surprisal, embeddings, and outputs), with saved artifacts in `out/` folder.

# 1) Read the demo corpus (unzips demo_corpora/viki_wiki.zip on first use)
dt_txt <- load_demo_corpus()

# 2) Parse with UDPipe
dt_parsed_raw <- parse_text(dt_txt, n_cores = parallel::detectCores() - 1L)

# 3) Post-process (token-level cleaning and normalization)
dt_parsed_edit <- post_process_lexicon(dt_parsed_raw)

saveRDS(dt_parsed_edit, "out/demo_corpus_parsed.Rds")

features <- list(parsed_corpus = dt_parsed_edit)

# 4) Load lexical frequency databases
dt_eqol    <- readRDS("lexical_dbs/dt_eqol.Rds")
# fetch_eqol.R stores the word form as `word` and EQOL's frequency per million as
# `acq_grade`.
setnames(dt_eqol, c("word", "acq_grade"), c("token", "freq_u"))
dt_franqus <- readRDS("lexical_dbs/dt_franqus.rds")
dt_manulex <- readRDS("lexical_dbs/dt_manulex_token.Rds")
dt_flelex  <- readRDS("lexical_dbs/dt_corpus_flelex.Rds")

# 5) Simple counts
features$simple_counts <- simple_count_features(features$parsed_corpus)

# 6) Verb tense counts
features$verb_tenses <- verb_tense_features(
  features$parsed_corpus,
  features$simple_counts$doc_level_counts
)

# 7) Lexical database matching (fuzzy)
features$lexical_db$eqol    <- fuzzy_match_lexical_db(features$parsed_corpus, dt_eqol,    prefix = "eqol")
features$lexical_db$franqus <- fuzzy_match_lexical_db(features$parsed_corpus, dt_franqus, prefix = "franqus")
features$lexical_db$manulex <- fuzzy_match_lexical_db(features$parsed_corpus, dt_manulex, prefix = "manulex")
features$lexical_db$flelex  <- fuzzy_match_lexical_db(features$parsed_corpus, dt_flelex,  prefix = "flelex")
features$lexical_db$flelex_doc <- flelex_level_freq_p20(
  features$parsed_corpus, dt_flelex
)

# 8) Lexical diversity
features$lexical_diversity <- lexical_diversity_general(
  df = features$parsed_corpus, window_size = 50
)

# 9) Dependency tree depth and distance features
features$heights <- docwise_graph_stats(features$parsed_corpus)

# 10) Clausal and dependency complexity (Lu 2010, Liu 2008)
features$syntactic <- extra_syntactic_features(features$parsed_corpus)

# 10b) T-unit indices (Lu 2010)
features$tunits <- tunit_features(features$parsed_corpus)

# 10c) Dependency-relation shares and referential-expression ratios
features$ud_relations <- ud_relation_proportions(features$parsed_corpus)
features$referential  <- referential_features(features$parsed_corpus)
features$nominals    <- nominal_dependent_features(features$parsed_corpus)

# 10d) Inflectional profile (UD feats)
features$morphology <- inflectional_profile(features$parsed_corpus)

# 11) POS trigram surprisal — uses the distributed model (PUNCT/SYM excluded,
#     sentence boundaries enabled). Swap for a custom model if needed.
pos_model <- readRDS("models/pos_trigram_fr_gsd_alsi.Rds")
features$pos_surprisal <- pos_surprisal(
  features$parsed_corpus, pos_model,
  use_sentence_boundaries = TRUE
)

# 11a-nn) Neural POS surprisal — same UPOS sequences scored with a GRU language
#     model conditioned on the full left context (not just two prior tags).
#     Columns are suffixed _nn so they coexist with the trigram measures above.
#     Runs in R, without Python.
features$pos_surprisal_nn <- pos_surprisal_nn(
  features$parsed_corpus,
  model_path  = "models/pos_lm_fr_gsd_alsi.Rds",
  exclude_pos = c("PUNCT", "SYM")
)

# 11b) Dependency-triple surprisal — (head_pos, dep_rel, dep_pos) over tree
#      arcs, scored with the distributed model (PUNCT/SYM excluded). Stupid
#      Backoff handles the sparser triple space.
#      The *_alsi tables need trees with `cop`, which restore_ud_tree() brings
#      back below. A parser trained on trees without `cop` has none to restore:
#      use the *_converted tables with it, here and in 11c.
deprel_model <- readRDS("models/deprel_trigram_fr_gsd_alsi.Rds")
# The model was trained on standard UD trees, where copular être is not a head.
dt_ud_tree <- restore_ud_tree(features$parsed_corpus)
features$deprel_surprisal <- deprel_surprisal(
  dt_ud_tree, deprel_model,
  exclude_pos   = c("PUNCT", "SYM"),
  backoff_scale = 0.4
)

# 11c) Dependency-attachment surprisal — same triples, flipped target:
#      predicts the relation from (head_pos, dep_pos), i.e. how ambiguous the
#      attachment label is. Built from the same counts as the deprel model.
attach_model <- readRDS("models/attach_trigram_fr_gsd_alsi.Rds")
features$attach_surprisal <- attach_surprisal(
  dt_ud_tree, attach_model,
  exclude_pos   = c("PUNCT", "SYM"),
  backoff_scale = 0.4
)

# 12) Lexical cohesion
features$lexical_cohesion <- simple_lexical_cohesion(features$parsed_corpus)

# 13) Word burstiness (Altmann et al. 2009; Church & Gale 1995)
features$burstiness <- burstiness_doc_features(features$parsed_corpus)

# 14–15) Embeddings and LLM surprisal — require Python ----
#
# reticulate::py_require() manages the Python environment automatically.
# If Python is not installed on this machine these sections are skipped.

# data.table and torch each load their own OpenMP runtime. With several threads,
# R can crash or hang while loading the models.
Sys.setenv(OMP_NUM_THREADS = "1")

# Declare the packages before anything starts Python: reticulate refuses changes
# to them afterwards.
reticulate::py_require(c(
  "transformers>=4.41,<5",
  "torch",
  "tokenizers",
  "sentence-transformers",
  "numpy",
  "scipy"
))

if (!reticulate::py_available(initialize = TRUE)) {
  warning(
    "Python not available — skipping sections 14-15 ",
    "(embeddings and LLM surprisal). ",
    "Install Python and rerun to include these features."
  )
} else {

  library(reticulate)

  # 14) Embeddings and embedding coherence ----
  features$embeddings <- corpus_embeddings(
    dt_corpus  = features$parsed_corpus,
    batch_size = 8
  )

  # 15) LLM surprisal and entropy ----
  source("R/fnt_surprisal.R", encoding = "UTF-8")

  features$surprisal$mlm <- llm_surprisal_entropy(
    features$parsed_corpus,
    model_name = "almanach/moderncamembert-base",
    mode       = "mlm",
    batch_size = 8
  )

  features$surprisal$ar <- llm_surprisal_entropy(
    features$parsed_corpus,
    model_name       = "lightonai/pagnol-small",
    mode             = "ar",
    batch_size       = 8,
    add_prefix_space = TRUE
  )

}

# 16) Demo labels: Vikidia = 1, Wikipedia = 2
features$doc_classes <- data.table(
  doc_id = features$simple_counts$doc_level_counts$doc_id,
  class  = ifelse(grepl("^viki_", features$simple_counts$doc_level_counts$doc_id), 1L, 2L)
)

# 17) Save ----
saveRDS(features, "out/demo_corpus_with_features.Rds")

features_without_corpus <- features
features_without_corpus$parsed_corpus <- NULL
saveRDS(features_without_corpus, "out/demo_corpus_features_only.Rds")
