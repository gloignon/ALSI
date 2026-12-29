# This script contains functions for processing and analyzing text data.
library(data.table)
library(tidyverse)
library(utf8)
library(udpipefast)

# Resolve the optional scorer relative to this script, even when sourced
# from a different working directory.
.coordination_script <- local({
  files <- unlist(lapply(sys.frames(), function(frame) frame$ofile), use.names = FALSE)
  files <- files[basename(as.character(files)) == "fnt_corpus.R"]
  path <- if (length(files)) tail(files, 1L) else "R/fnt_corpus.R"
  file.path(dirname(normalizePath(path, mustWork = FALSE)), "coordination-predict.R")
})

#' Build a Corpus from Text Files
#'
#' Reads text files from a directory or a single file path and returns a
#' two-column data.table. Optionally cleans French text (normalises
#' punctuation, guillemets, line breaks, inclusive writing dots, etc.).
#'
#' @param path Path to a directory of text files or to a single file.
#' @param verbose Logical; if TRUE, prints progress messages.
#' @param clean Logical; if TRUE (default), applies French-specific text
#'   cleaning via an internal \code{clean_text} helper.
#' @param encoding Character; file encoding passed to \code{readr::read_file}.
#'   Defaults to \code{"UTF-8"}. Use \code{"latin1"} or \code{"windows-1252"}
#'   for legacy French text files. Use \code{"auto"} to auto-detect encoding
#'   from the first file (all files in a directory are assumed to share the
#'   same encoding).
#' @returns A \code{data.table} with columns \code{doc_id} (file basename) and
#'   \code{text}.
build_corpus <- function(path, verbose = FALSE, clean = TRUE, encoding = "UTF-8") {
  if (dir.exists(path)) {
    file_paths <- list.files(path = path, full.names = TRUE)
    if (verbose) message("build_corpus | directory detected")
  } else if (file_test("-f", path)) {
    file_paths <- normalizePath(path)
  } else {
    stop("build_corpus | path does not exist")
  }

  # Auto-detect encoding (per-file when processing a directory)
  per_file_encoding <- NULL
  if (tolower(encoding) == "auto") {
    per_file_encoding <- purrr::map_chr(file_paths, function(fp) {
      guess <- readr::guess_encoding(fp)
      if (nrow(guess) == 0 || guess$confidence[1] < 0.2) {
        stop("build_corpus | could not detect encoding for '", basename(fp),
             "'. Please specify encoding manually (e.g. encoding = 'latin1').")
      }
      guess$encoding[1]
    })

    # Treat ASCII as UTF-8 (ASCII is a strict subset)
    per_file_encoding[per_file_encoding == "ASCII"] <- "UTF-8"

    unique_enc <- unique(per_file_encoding)
    if (length(unique_enc) == 1) {
      message("build_corpus | auto-detected encoding: ", unique_enc)
    } else {
      enc_table <- table(per_file_encoding)
      enc_summary <- paste0(names(enc_table), " (", enc_table, " file",
                            ifelse(enc_table > 1, "s", ""), ")",
                            collapse = ", ")
      warning("build_corpus | mixed encodings detected: ", enc_summary,
              ". Each file will be read with its detected encoding.",
              call. = FALSE)
    }
    # Set encoding to the first file's for fallback/reporting
    encoding <- per_file_encoding[1]
  }

  get_locale <- function(file_path) {
    if (!is.null(per_file_encoding)) {
      idx <- match(file_path, file_paths)
      locale(encoding = per_file_encoding[idx])
    } else {
      locale(encoding = encoding)
    }
  }

  read_file_safe <- function(file_path) {
    file_locale <- get_locale(file_path)
    tryCatch(
      read_file(file_path, locale = file_locale),
      error = function(e) {
        # Try to guess the correct encoding for a helpful message
        guess <- readr::guess_encoding(file_path)
        suggestion <- if (nrow(guess) > 0) {
          paste0("Detected encoding may be '", guess$encoding[1],
                 "' (confidence: ", round(guess$confidence[1], 2),
                 "). Try: build_corpus(..., encoding = '", guess$encoding[1], "')")
        } else {
          "Try: encoding = 'latin1' or encoding = 'windows-1252'"
        }
        stop("build_corpus | failed to read '", basename(file_path),
             "' as ", encoding, ".\n", suggestion, call. = FALSE)
      }
    )
  }

  normalize_safe <- function(contenu, file_path) {
    tryCatch(
      utf8_normalize(contenu, map_quote = TRUE),
      error = function(e) {
        guess <- readr::guess_encoding(file_path)
        suggestion <- if (nrow(guess) > 0) {
          paste0("Detected encoding may be '", guess$encoding[1],
                 "' (confidence: ", round(guess$confidence[1], 2),
                 "). Try: build_corpus(..., encoding = '", guess$encoding[1], "')")
        } else {
          "Try: encoding = 'latin1' or encoding = 'windows-1252'"
        }
        stop("build_corpus | '", basename(file_path),
             "' is not valid UTF-8.\n", suggestion, call. = FALSE)
      }
    )
  }

  clean_text <- function(file_path) {
    if (verbose) message("working on ", file_path)
    contenu <- read_file_safe(file_path)
    contenu <- normalize_safe(contenu, file_path)
    
    # Remove backslashes
    contenu <- gsub("\\\\", "", contenu)
    
    # Preserve true paragraph breaks (double line breaks), only remove single ones
    contenu <- gsub("\r?\n(?=[^\r\n])", " ", contenu, perl = TRUE)  # single line breaks → space
    contenu <- gsub("(\\r?\\n)\\s+", "\\1", contenu)                # remove space at beginning of line
    contenu <- str_replace_all(contenu, "\r", "")                   # normalize returns
    contenu <- str_replace_all(contenu, "\n{3,}", "\n\n")           # max two line breaks
    
    # Clean punctuation
    # << should be replaced with the right French guillemet
    contenu <- str_replace_all(contenu, "<<", "«")
    # and >> will also become a guillemet
    contenu <- str_replace_all(contenu, ">>", "»")
    contenu <- str_replace_all(contenu, "’", "'")
    contenu <- str_replace_all(contenu, "''", "'")
    contenu <- str_replace_all(contenu, "«", " « ")
    contenu <- str_replace_all(contenu, "»", " » ")
    contenu <- str_replace_all(contenu, "!", "! ")
    contenu <- str_replace_all(contenu, ";", " ; ")
    contenu <- str_replace_all(contenu, ":", " : ")
    # Protect dot(s) between lowercase letters (covers étudiant.e and étudiant.e.s)
    contenu <- gsub("([a-zà-öù-ÿ])\\.([a-zà-öù-ÿ])", "\\1§DOT§\\2", contenu, perl = TRUE)
    # Repeat to catch cases like e.s (two successive substitutions)
    while (grepl("([a-zà-öù-ÿ])\\.([a-zà-öù-ÿ])", contenu, perl = TRUE)) {
      contenu <- gsub("([a-zà-öù-ÿ])\\.([a-zà-öù-ÿ])", "\\1§DOT§\\2", contenu, perl = TRUE)
    }
    # Add a space after true sentence-ending dots (before uppercase/digit)
    contenu <- gsub("\\.(?=\\s*[A-Z0-9ÀÉÈÙ])", ". ", contenu, perl = TRUE)
    # Restore protected dots
    contenu <- gsub("§DOT§", ".", contenu, fixed = TRUE)
    
    contenu <- gsub("\\,(?=[A-Za-zÀÉÈÙ0-9])", ", ", contenu, perl = TRUE)
    contenu <- gsub("\\)(?=[A-Za-zÀÉÈÙ0-9])", ") ", contenu, perl = TRUE)
    
    # Clean extra spaces
    contenu <- str_replace_all(contenu, " {3,}", "  ")
    contenu <- str_replace_all(contenu, " {2}", " ")
    
    return(contenu)
  }
  
  # Create corpus
  dt_corpus <- data.table(
    doc_id = basename(file_paths),
    text = if (clean) unlist(lapply(file_paths, clean_text)) else unlist(lapply(file_paths, function(p) {
      normalize_safe(read_file_safe(p), p)
    }))
  )

  # Warn if replacement characters appear (sign of encoding mismatch)
  has_replacement <- grepl("\uFFFD", dt_corpus$text)
  if (any(has_replacement)) {
    bad_files <- dt_corpus$doc_id[has_replacement]
    warning(
      "build_corpus | replacement characters (\uFFFD) detected in: ",
      paste(bad_files, collapse = ", "),
      ". Check the 'encoding' parameter (current: '", encoding, "').",
      call. = FALSE
    )
  }

  return(dt_corpus)
}

#' Parse Text with UDPipe
#'
#' Tokenises, tags, and dependency-parses text using a UDPipe model. Supports
#' parallel processing via the \pkg{future} / \pkg{future.apply} framework.
#'
#' @param txt Either a data.frame with columns \code{doc_id} and \code{text},
#'   or a character vector of texts.
#' @param backend One of \code{"udpipe"} (default), \code{"spacy"},
#'   \code{"trankit"}, or \code{"trankit_native"}. The trankit backend requires
#'   Python. It uses the ALSI fork of Trankit (github.com/gloignon/trankit), not
#'   the official package, and downloads the released ALSI model plus its
#'   CamemBERT encoder (~0.5 GB) on first use. The trankit_native backend runs the same model
#'   without Python and returns the same table. It needs the R package
#'   \pkg{trankitnative} and a \code{.trankit} model file.
#' @param ud_model Path to a UDPipe \code{.udpipe} model file.
#'   Ignored when \code{backend != "udpipe"}.
#' @param trankit_model \code{NULL} (default) uses the released ALSI French
#'   model \code{"alsi-fr"}, fetched once from the ALSI GitHub release. A
#'   released model name, or the path to a local model directory (the folder
#'   containing \code{<embedding>/<category>/}, see \code{trankit_embedding}).
#'   For \code{"trankit_native"}, a model name such as \code{"alsi-fr"} (the
#'   default), looked up as \code{alsi-fr.trankit} in \code{$TRANKIT_MODEL_HOME}
#'   or \code{~/.cache/trankit-alsi}, or the path to a \code{.trankit} file.
#'   Ignored by the other backends.
#' @param trankit_category Category name used when training the Trankit model.
#'   Default \code{"customized-mwt"}. Not used by \code{"trankit_native"}.
#' @param trankit_gpu Logical; use GPU for Trankit inference. Default FALSE.
#'   Not used by \code{"trankit_native"}, which runs on the CPU.
#' @param n_cores Number of parallel workers (1 = sequential, udpipe only).
#' @param chunk_size Number of documents per chunk when parallelising.
#' @param show_progress Logical; if TRUE, shows a progress bar or messages.
#' @param future_plan Optional \pkg{future} plan. If NULL, uses the current
#'   plan or falls back to sequential.
#' @param trankit_embedding Encoder of a local model directory (default
#'   \code{"xlm-roberta-base"}, as for the v1 model). Ignored for released models.
#' @param reparse_copulas Logical; if TRUE (default), copular \emph{être} heads
#'   its clause, as \emph{sembler} does. Applies to every backend. See
#'   \code{\link{reparse_copular_etre}}.
#' @param lexicon Dictionary used to correct words that the parser analyses in a
#'   way the dictionary does not allow. Only for \code{backend = "udpipe"} and
#'   \code{"trankit_native"}. The path to an \code{.rds} file, or a data.frame,
#'   with one row per reading of a word and the columns \code{form},
#'   \code{lemma}, \code{upos} and, if available, \code{feats}. Default
#'   \code{NULL}: no correction. Both backends correct lemmas, such as
#'   \emph{veuiller} for \emph{vouloir}. With \code{"udpipe"}, part-of-speech
#'   tags are corrected first and the sentences concerned are parsed again. See
#'   \code{.correct_tags} and \code{.correct_lemmas} for the rules.
#' @param coordination_scorer Optional path to a versioned RDS scorer for
#'   UDPipe dependency parsing. Applied after dictionary and copula corrections.
#'   The model must match the scorer's SHA-256 fingerprint. When enabled,
#'   \code{pre_coordination_head_token_id} records the head before scoring.
#'   A model with embedded coordination weights activates its scorer automatically.
#' @returns A \code{data.table} in CoNLL-U format (one row per token). With
#'   \code{reparse_copulas = TRUE}, \code{ud_head_token_id} and
#'   \code{ud_dep_rel} hold the parser's original tree. With a \code{lexicon},
#'   \code{model_lemma} holds the parser's original lemma and, for
#'   \code{"udpipe"}, \code{model_upos} and \code{model_feats} its original tag
#'   and features. The original tree of a sentence parsed again is not kept.
parse_text <- function(txt,
                       backend          = c("udpipe", "spacy", "trankit",
                                        "trankit_native"),
                       ud_model         = "models/french_gsd-remix_3.udpipe",
                       spacy_model      = "models/spacy_fr_gsd_alsi_v1",
                       trankit_model    = NULL,
                       trankit_category = "customized-mwt",
                       trankit_gpu      = FALSE,
                       n_cores          = 1,
                       chunk_size       = 10,
                       show_progress    = TRUE,
                       future_plan      = NULL,
                       parser           = "default",
                       reparse_copulas  = TRUE,
                       trankit_embedding = "xlm-roberta-base",
                       lexicon          = NULL,
                       coordination_scorer = NULL) {

  backend <- match.arg(backend)
  if (!is.null(coordination_scorer)) {
    if (backend != "udpipe" || identical(parser, "none")) {
      stop("parse_text | coordination_scorer requires UDPipe dependency parsing.", call. = FALSE)
    }
    if (!is.character(coordination_scorer) || length(coordination_scorer) != 1L ||
        is.na(coordination_scorer) || !file.exists(coordination_scorer)) {
      stop("parse_text | coordination_scorer must be an existing RDS file.", call. = FALSE)
    }
    scorer <- readRDS(coordination_scorer)
  }
  if (!is.null(lexicon) && !backend %in% c("udpipe", "trankit_native")) {
    stop("parse_text | lexicon only works with the backends \"udpipe\" and ",
         "\"trankit_native\".", call. = FALSE)
  }
  lexicon <- .load_parse_lexicon(lexicon)

  if (backend %in% c("trankit", "trankit_native")) {
    parse_trankit <- function(x, progress) {
      if (backend == "trankit_native") {
        return(.parse_text_trankit_native(x, trankit_model, progress, chunk_size))
      }
      .parse_text_trankit(
        txt              = x,
        trankit_model    = trankit_model,
        trankit_category = trankit_category,
        trankit_gpu      = trankit_gpu,
        show_progress    = progress,
        chunk_size       = chunk_size,
        trankit_embedding = trankit_embedding
      )
    }
    result <- parse_trankit(txt, show_progress)
    if (!is.null(lexicon)) result <- .apply_lexicon(result, lexicon)
    if (reparse_copulas) {
      result <- reparse_copular_etre(
        result, .text_reparser(function(x) parse_trankit(x, FALSE)))
    }
    return(result)
  }

  if (backend == "spacy") {
    parse_spacy <- function(x, progress) {
      .parse_text_spacy(
        txt           = x,
        spacy_model   = spacy_model,
        show_progress = progress,
        chunk_size    = chunk_size
      )
    }
    result <- parse_spacy(txt, show_progress)
    if (reparse_copulas) {
      result <- reparse_copular_etre(
        result, .text_reparser(function(x) parse_spacy(x, FALSE)))
    }
    return(result)
  }

  # ── UDPipe backend (original implementation) ─────────────────────────────────

  # Check if the model file exists
  if (!file.exists(ud_model)) {
    stop(paste("UDPipe model not found at:", ud_model))
  }
  model_bytes <- Inf
  if (parser != "none") {
    embedded <- local({
      con <- file(ud_model, "rb")
      on.exit(close(con))
      magic <- charToRaw("ALSI-CONJ-1")
      if (file.size(ud_model) < length(magic)) return(FALSE)
      seek(con, -length(magic), origin = "end")
      identical(readBin(con, "raw", length(magic)), magic)
    })
    if (embedded || !is.null(coordination_scorer)) {
      scoring <- new.env(parent = environment(parse_text))
      sys.source(.coordination_script, envir = scoring)
    }
    if (embedded) {
      if (!is.null(coordination_scorer)) {
        stop("parse_text | The model already contains a coordination scorer.", call. = FALSE)
      }
      sys.source(file.path(dirname(.coordination_script), "coordination-model.R"), envir = scoring)
      bundle <- scoring$read_coordination(ud_model)
      scorer <- bundle$scorer
      model_bytes <- bundle$model_bytes
    }
  }
  
  normalize_input <- function(x) {
    if (is.data.frame(x)) {
      if (!all(c("doc_id", "text") %in% names(x))) {
        stop("parse_text | data.frame must contain columns: doc_id, text")
      }
      dt <- as.data.table(x[, c("doc_id", "text")])
      dups <- dt$doc_id[duplicated(dt$doc_id)]
      if (length(dups) > 0)
        stop("parse_text | duplicate doc_id values: ",
             paste(unique(dups), collapse = ", "),
             "\nEach document must have a unique doc_id.")
      return(dt)
    }
    if (is.character(x)) {
      ids <- if (!is.null(names(x))) names(x) else paste0("doc_", seq_along(x))
      dt  <- data.table(doc_id = ids, text = unname(x))
      dups <- dt$doc_id[duplicated(dt$doc_id)]
      if (length(dups) > 0)
        stop("parse_text | duplicate doc_id values: ",
             paste(unique(dups), collapse = ", "),
             "\nEach document must have a unique doc_id.")
      return(dt)
    }
    stop("parse_text | txt must be a data.frame with doc_id/text or a character vector")
  }
  
  txt_dt <- normalize_input(txt)
  n_docs <- nrow(txt_dt)
  if (show_progress) {
    message("parse_text | ", n_docs, " text(s) to process")
  }
  if (n_docs == 0) {
    return(data.table())
  }
  
  chunk_size <- max(1, as.integer(chunk_size))
  idx <- split(seq_len(n_docs), ceiling(seq_len(n_docs) / chunk_size))
  chunks <- lapply(idx, function(i) txt_dt[i, , drop = FALSE])
  
  worker_parse <- function(chunk, model_path) {
    parsed <- udpipefast::udpipe(x = chunk, object = .cached_udpipe_model(model_path),
                             trace = FALSE, parser = parser)
    data.table::as.data.table(parsed)
  }
  
  parse_sequential <- function() {
    if (show_progress) {
      pb <- utils::txtProgressBar(min = 0, max = length(chunks), style = 3)
      on.exit(close(pb), add = TRUE)
    }
    res <- vector("list", length(chunks))
    for (i in seq_along(chunks)) {
      res[[i]] <- worker_parse(chunks[[i]], ud_model)
      if (show_progress) utils::setTxtProgressBar(pb, i)
    }
    data.table::rbindlist(res, use.names = TRUE, fill = TRUE)
  }
  
  finish_parse <- function(result) {
    if (!is.null(lexicon)) {
      result <- .apply_lexicon(
        result, lexicon, fix_tags = TRUE,
        reparser = if (parser != "none") .udpipe_reparser(ud_model))
    }
    if (reparse_copulas) {
      result <- reparse_copular_etre(result, .udpipe_reparser(ud_model))
    }
    if (!is.null(coordination_scorer) || is.finite(model_bytes)) {
      original_heads <- result$head_token_id
      result <- scoring$score_coordination(result, scorer, ud_model, model_bytes)
      result[, pre_coordination_head_token_id := original_heads]
    }
    return(result)
  }

  if (n_cores <= 1 || length(chunks) == 1) {
    return(finish_parse(parse_sequential()))
  }
  
  n_cores <- min(n_cores, length(chunks))
  
  if (!requireNamespace("future", quietly = TRUE) ||
      !requireNamespace("future.apply", quietly = TRUE)) {
    if (show_progress) {
      message("parse_text | future/future.apply not available, falling back to sequential")
    }
    return(finish_parse(parse_sequential()))
  }
  
  safe_worker <- function(chunk, model_path) {
    tryCatch(
      worker_parse(chunk, model_path),
      error = function(e) {
        structure(list(error = conditionMessage(e)), class = "parse_text_error")
      }
    )
  }
  
  old_plan <- future::plan()
  on.exit(future::plan(old_plan), add = TRUE)
  
  if (!is.null(future_plan)) {
    if (is.function(future_plan)) {
      future::plan(future_plan, workers = n_cores)
    } else {
      future::plan(future_plan)
    }
  } else {
    if (inherits(old_plan, "sequential") || inherits(old_plan, "SequentialFuture")) {
      return(finish_parse(parse_sequential()))
    }
    if (future::supportsMulticore()) {
      future::plan(future::multicore, workers = n_cores)
    } else {
      future::plan(future::multisession, workers = n_cores)
    }
  }
  
  run_future <- function() {
    if (show_progress) {
      message("parse_text | running in parallel with future.apply")
    }
    future.apply::future_lapply(
      chunks,
      function(chunk) safe_worker(chunk, ud_model),
      future.seed = TRUE
    )
  }
  
  res <- tryCatch(
    run_future(),
    error = function(e) {
      if (inherits(e, "FutureInterruptError") || inherits(e, "FutureError")) {
        if (show_progress) {
          message("parse_text | parallel interrupted, falling back to sequential")
        }
        return(parse_sequential())
      }
      stop(e)
    }
  )
  
  err_idx <- purrr::map_lgl(res, inherits, "parse_text_error")
  if (any(err_idx)) {
    msg <- paste(purrr::map_chr(res[err_idx], "error"), collapse = "\n- ")
    stop(paste0("parse_text | worker error(s):\n- ", msg))
  }

  result <- data.table::rbindlist(res, use.names = TRUE, fill = TRUE)

  return(finish_parse(result))
}

# ── Shared Python setup ───────────────────────────────────────────────────────
#
# reticulate::py_require() can only set `python_version` (and the package
# list as a whole) BEFORE Python initializes; once a backend has triggered
# initialization (e.g. via source_python()), later calls may only `action =
# "add"` new packages — passing `python_version` again throws, even with an
# identical value. Since spaCy and Trankit can both run in the same session
# and Trankit needs Python 3.10, we declare the full combined requirement
# exactly once, on whichever backend initializes Python first.
.alsi_py_state <- new.env(parent = emptyenv())

# The ALSI fork supplies CamemBERT support and the released model registry.
.alsi_trankit_fork_ref <- "6f013eab37e7d67a857fce79ce1780cde36439e8"
#' Identify the ALSI Trankit Python dependency
#'
#' @returns A Python requirement string for the pinned fork or local checkout.
#' @keywords internal
.alsi_trankit_requirement <- function() {
  src <- Sys.getenv("ALSI_TRANKIT_SRC", "")
  if (nzchar(src)) {
    return(paste0("trankit @ file://", normalizePath(src, mustWork = TRUE)))
  }
  return(paste0("trankit @ git+https://github.com/gloignon/trankit.git@",
                .alsi_trankit_fork_ref))
}
.alsi_py_state$declared <- FALSE

.alsi_py_require <- function() {
  if (!isTRUE(.alsi_py_state$declared)) {
    reticulate::py_require(
      packages = c("spacy>=3.8.14,<3.9.0", "click",
                   .alsi_trankit_requirement(), "adapters==1.0.0",
                   "transformers>=4.40,<4.44", "huggingface_hub<0.26",
                   "numpy<2", "syntok",
                   # This Apple Silicon build avoids a second OpenMP runtime.
                   paste0("torch==2.0.1; sys_platform == \"darwin\"",
                          " and platform_machine == \"arm64\"")),
      python_version = "3.10"
    )
    .alsi_py_state$declared <- TRUE
  }
  return(invisible(NULL))
}

#' Check and Tabulate the Texts Given to parse_text
#'
#' @param x A data.frame with \code{doc_id} and \code{text}, or a character
#'   vector, whose names become the document identifiers.
#' @returns A \code{data.table} with columns \code{doc_id} and \code{text}.
#'   Duplicate identifiers are an error.
#' @keywords internal
.parse_text_input <- function(x) {
  if (is.data.frame(x)) {
    if (!all(c("doc_id", "text") %in% names(x)))
      stop("parse_text | data.frame must contain columns: doc_id, text")
    dt <- as.data.table(x[, c("doc_id", "text")])
    dups <- dt$doc_id[duplicated(dt$doc_id)]
    if (length(dups) > 0)
      stop("parse_text | duplicate doc_id values: ",
           paste(unique(dups), collapse = ", "),
           "\nEach document must have a unique doc_id.")
    return(dt)
  }
  if (is.character(x)) {
    ids <- if (!is.null(names(x))) names(x) else paste0("doc_", seq_along(x))
    dt  <- data.table(doc_id = ids, text = unname(x))
    dups <- dt$doc_id[duplicated(dt$doc_id)]
    if (length(dups) > 0)
      stop("parse_text | duplicate doc_id values: ",
           paste(unique(dups), collapse = ", "),
           "\nEach document must have a unique doc_id.")
    return(dt)
  }
  stop("parse_text | txt must be a data.frame with doc_id/text or a character vector")
}

# ── spaCy backend ─────────────────────────────────────────────────────────────

.parse_text_spacy <- function(txt, spacy_model, show_progress, chunk_size = 50L) {
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    stop("Package 'reticulate' is required. Install it with install.packages('reticulate').")
  }

  .alsi_py_require()

  reticulate::source_python(
    system.file("py/spacy_backend.py", package = "ALSI", mustWork = FALSE) |>
      (\(p) if (nzchar(p)) p else here::here("py/spacy_backend.py"))()
  )

  txt_dt <- .parse_text_input(txt)

  if (!dir.exists(spacy_model)) {
    stop("parse_text | spaCy model not found at: ", spacy_model,
         "\nPlace the model folder under models/ or pass spacy_model = <path>.")
  }

  n <- nrow(txt_dt)
  if (show_progress)
    message("parse_text (spacy) | ", n, " text(s) to process")

  chunks <- split(seq_len(n), ceiling(seq_len(n) / chunk_size))
  pb <- if (show_progress && n > 1L)
    utils::txtProgressBar(min = 0, max = n, style = 3)
  else
    NULL
  on.exit(if (!is.null(pb)) close(pb), add = TRUE)

  rows <- vector("list", length(chunks))
  for (i in seq_along(chunks)) {
    idx <- chunks[[i]]
    rows[[i]] <- reticulate::py$spacy_parse_texts(
      texts      = as.list(txt_dt$text[idx]),
      doc_ids    = as.list(txt_dt$doc_id[idx]),
      model_path = spacy_model
    )
    if (!is.null(pb)) utils::setTxtProgressBar(pb, idx[length(idx)])
  }
  rows <- unlist(rows, recursive = FALSE)

  if (length(rows) == 0L) return(data.table())

  dt <- data.table::rbindlist(lapply(rows, as.list), use.names = TRUE, fill = TRUE)

  dt[, token_id      := as.integer(token_id)]
  dt[, head_token_id := as.integer(head_token_id)]
  dt[, feats         := ifelse(feats == "NA", NA_character_, feats)]
  dt[, paragraph_id  := as.integer(paragraph_id)]
  dt[, term_id       := .I]

  data.table::setcolorder(dt, intersect(
    c("doc_id", "paragraph_id", "sentence_id", "term_id",
      "token_id", "token", "lemma", "upos", "xpos", "feats",
      "head_token_id", "dep_rel"),
    names(dt)
  ))

  return(dt)
}

# ── Trankit backend ────────────────────────────────────────────────────────────

#' Resolve a Trankit checkpoint and its encoder
#'
#' @param model Registry name, local checkpoint directory, or NULL for alsi-fr.
#' @param category Checkpoint category for a local directory.
#' @param embedding Encoder for a local directory.
#' @returns A list with model directory, encoder and category.
#' @keywords internal
.trankit_resolve_model <- function(model, category, embedding) {
  if (!is.null(model) && dir.exists(model)) {
    return(list(dir = model, embedding = embedding, category = category))
  }
  if (is.null(model)) model <- "alsi-fr"
  resolver <- reticulate::import("trankit.service.models")
  resolved <- resolver$resolve(model)
  return(list(dir = resolved[[1]], embedding = resolved[[2]],
              category = resolved[[3]]))
}

.parse_text_trankit <- function(txt, trankit_model, trankit_category,
                                trankit_gpu, show_progress,
                                chunk_size = 50L,
                                trankit_embedding = "xlm-roberta-base") {
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    stop("Package 'reticulate' is required. Install it with install.packages('reticulate').")
  }

  txt_dt <- .parse_text_input(txt)
  if (!nrow(txt_dt)) return(data.table::data.table())

  # Validate a local model path before starting Python (released names are resolved by the fork).
  if (!is.null(trankit_model) && grepl("[/\\\\]", trankit_model) && !dir.exists(trankit_model))
    stop("parse_text | Trankit model not found at: ", trankit_model)

  .alsi_py_require()

  backend <- reticulate::import("trankit.service.backend")

  m <- .trankit_resolve_model(trankit_model, trankit_category,
                              trankit_embedding)
  model_dir <- m$dir
  n         <- nrow(txt_dt)

  # Warm up the model before the progress bar so loading messages appear first.
  backend$trankit_load(model_dir, m$category, trankit_gpu, embedding = m$embedding)

  if (show_progress)
    message("parse_text (trankit) | ", n, " text(s) to process")

  chunks <- split(seq_len(n), ceiling(seq_len(n) / chunk_size))
  pb <- if (show_progress && n > 1L)
    utils::txtProgressBar(min = 0, max = n, style = 3)
  else
    NULL
  on.exit(if (!is.null(pb)) close(pb), add = TRUE)

  rows <- vector("list", length(chunks))
  for (i in seq_along(chunks)) {
    idx <- chunks[[i]]
    rows[[i]] <- backend$trankit_parse_texts(
      texts     = as.list(txt_dt$text[idx]),
      doc_ids   = as.list(txt_dt$doc_id[idx]),
      model_dir = model_dir,
      category  = m$category,
      gpu       = trankit_gpu,
      embedding = m$embedding
    )
    if (!is.null(pb)) utils::setTxtProgressBar(pb, idx[length(idx)])
  }
  rows <- unlist(rows, recursive = FALSE)

  if (length(rows) == 0L) return(data.table())

  dt <- data.table::rbindlist(lapply(rows, as.list), use.names = TRUE, fill = TRUE)

  dt[, feats := ifelse(feats == "NA", NA_character_, feats)]
  return(.format_trankit_rows(dt))
}

#' Put Trankit Rows in the ALSI Column Layout
#'
#' @param dt A \code{data.table} with one row per syntactic word.
#' @returns \code{dt} with \code{paragraph_id} and \code{term_id} added, integer
#'   token numbers, and columns in the order shared by the backends.
#' @keywords internal
.format_trankit_rows <- function(dt) {
  dt[, token_id      := as.integer(token_id)]
  dt[, head_token_id := as.integer(head_token_id)]
  dt[, paragraph_id  := 1L]
  dt[, term_id       := .I]
  data.table::setcolorder(dt, c(
    "doc_id", "paragraph_id", "sentence_id", "term_id",
    "token_id", "token", "lemma", "upos", "xpos", "feats",
    "head_token_id", "dep_rel"
  ))
  return(dt)
}

.alsi_trankit_native <- new.env(parent = emptyenv())

#' Load a Packed Trankit Model, Once per Session
#'
#' @param model Path to a \code{.trankit} file, or the name of one, without its
#'   extension, in \code{$TRANKIT_MODEL_HOME} or \code{~/.cache/trankit-alsi},
#'   the folder used by the Python backend. NULL means \code{"alsi-fr"}.
#' @returns A model from \code{trankitnative::trankit_load_model}. The last one
#'   is kept in memory until another file, or a newer version of it, is asked for.
#' @keywords internal
.load_trankit_native <- function(model) {
  if (is.null(model)) model <- "alsi-fr"
  if (!grepl("[/\\\\]|\\.trankit$", model)) {
    model <- file.path(
      Sys.getenv("TRANKIT_MODEL_HOME", "~/.cache/trankit-alsi"),
      paste0(model, ".trankit")
    )
  }
  if (!utils::file_test("-f", model)) {
    stop("parse_text | Trankit model file not found at: ", model,
         "\nThe trankit_native backend needs a .trankit file.", call. = FALSE)
  }
  if (!requireNamespace("trankitnative", quietly = TRUE)) {
    stop("parse_text | The trankit_native backend needs the R package ",
         "'trankitnative'. Install it from its source folder.", call. = FALSE)
  }
  path <- normalizePath(model)
  key <- paste(path, file.mtime(path))
  if (!identical(.alsi_trankit_native$key, key)) {
    .alsi_trankit_native$model <- trankitnative::trankit_load_model(path)
    .alsi_trankit_native$key <- key
  }
  return(.alsi_trankit_native$model)
}

#' Parse Text with Trankit, without Python
#'
#' @param txt,show_progress,chunk_size See \code{\link{parse_text}}.
#' @param trankit_model See \code{.load_trankit_native}.
#' @returns The same \code{data.table} as \code{.parse_text_trankit}.
#' @keywords internal
.parse_text_trankit_native <- function(txt, trankit_model, show_progress,
                                       chunk_size = 50L) {
  txt_dt <- .parse_text_input(txt)
  n <- nrow(txt_dt)
  if (n == 0L) return(data.table())
  model <- .load_trankit_native(trankit_model)

  pb <- NULL
  if (show_progress) {
    message("parse_text (trankit_native) | ", n, " text(s) to process")
    if (n > 1L) {
      pb <- utils::txtProgressBar(min = 0, max = n, style = 3)
      on.exit(close(pb), add = TRUE)
    }
  }

  chunks <- split(seq_len(n), ceiling(seq_len(n) / chunk_size))
  rows <- vector("list", length(chunks))
  for (i in seq_along(chunks)) {
    idx <- chunks[[i]]
    rows[[i]] <- trankitnative::trankit_parse(
      model, as.character(txt_dt$text[idx]), doc_id = txt_dt$doc_id[idx])
    if (!is.null(pb)) utils::setTxtProgressBar(pb, idx[length(idx)])
  }
  dt <- data.table::rbindlist(rows)
  if (nrow(dt) == 0L) return(data.table())
  dt[, c("start", "end", "contraction") := NULL]
  return(.format_trankit_rows(dt))
}

# ── Corrections with a dictionary ─────────────────────────────────────────────

.alsi_lexicon <- new.env(parent = emptyenv())

# Names, numbers, punctuation and symbols are open lists: never corrected.
.lexicon_skip_upos <- c("PROPN", "X", "NUM", "SYM", "PUNCT")
.lexicon_verb_feats <- c("VerbForm", "Tense", "Mood")

# Case and the two apostrophes do not distinguish words.
.lexicon_key <- function(x) gsub("\u2019", "'", tolower(x), fixed = TRUE)

# Values of VerbForm, Tense and Mood, NA when absent.
.lexicon_verb_values <- function(feats) {
  values <- unique(feats)
  found <- lapply(.lexicon_verb_feats, function(name) {
    pattern <- paste0("^(?:.*\\|)?", name, "=([^|]*).*$")
    ifelse(grepl(pattern, values, perl = TRUE),
           sub(pattern, "\\1", values, perl = TRUE), NA_character_)
  })
  row <- match(feats, values)
  return(data.table::setnames(data.table::as.data.table(
    lapply(found, function(x) x[row])), .lexicon_verb_feats))
}

#' Load a Dictionary, Once per Session for a File
#'
#' @param lexicon See \code{\link{parse_text}}.
#' @returns NULL, or a list with \code{readings} (one row per reading) and
#'   \code{single_tag} (the words with one possible tag). The last file is kept
#'   in memory until another one, or a newer version of it, is asked for.
#' @keywords internal
.load_parse_lexicon <- function(lexicon) {
  if (is.null(lexicon)) return(NULL)
  if (is.data.frame(lexicon)) return(.prepare_lexicon(lexicon))
  if (!is.character(lexicon) || length(lexicon) != 1L || is.na(lexicon)) {
    stop("parse_text | lexicon must be a data.frame or the path to an .rds file.",
         call. = FALSE)
  }
  if (!utils::file_test("-f", lexicon)) {
    stop("parse_text | Dictionary not found at: ", lexicon, call. = FALSE)
  }
  path <- normalizePath(lexicon)
  key <- paste(path, file.mtime(path))
  if (!identical(.alsi_lexicon$key, key)) {
    .alsi_lexicon$lexicon <- .prepare_lexicon(readRDS(path))
    .alsi_lexicon$key <- key
  }
  return(.alsi_lexicon$lexicon)
}

.prepare_lexicon <- function(x) {
  needed <- c("form", "lemma", "upos")
  if (!is.data.frame(x) || !all(needed %in% names(x))) {
    stop("parse_text | lexicon must have the columns form, lemma and upos.",
         call. = FALSE)
  }
  x <- as.data.table(x)
  if (!"feats" %in% names(x)) x[, feats := NA_character_]
  if (anyNA(x$form) || anyNA(x$lemma) || anyNA(x$upos)) {
    stop("parse_text | form, lemma and upos of the lexicon must not be missing.",
         call. = FALSE)
  }
  readings <- unique(x[, .(form = .lexicon_key(form), upos = as.character(upos),
                           right = .lexicon_key(lemma), feats = as.character(feats))])
  readings[, (.lexicon_verb_feats) := .lexicon_verb_values(feats)]

  tags <- unique(readings[, .(form, upos, feats)])
  one <- tags[, .(n_upos = uniqueN(upos), n_feats = uniqueN(feats),
                  upos = upos[1L], feats = feats[1L]), by = form]
  one <- one[n_upos == 1L & !upos %in% .lexicon_skip_upos]
  one[n_feats > 1L, feats := NA_character_]
  return(list(readings = readings, single_tag = one[, .(form, upos, feats)]))
}

#' Correct Impossible Part-of-Speech Tags
#'
#' A word takes the tag of the dictionary if the dictionary lists the word with
#' a single, different tag. Its features become those of the dictionary, or NA
#' if several are possible, and its \code{xpos} becomes NA. Names, numbers,
#' punctuation, symbols and words tagged \code{X} keep their tag, and no word
#' takes one of these tags.
#'
#' @param dt Parsed table, modified by reference.
#' @param lexicon Output of \code{.load_parse_lexicon}.
#' @returns The rows changed.
#' @keywords internal
.correct_tags <- function(dt, lexicon) {
  found <- match(.lexicon_key(dt$token), lexicon$single_tag$form)
  rows <- which(!is.na(found) & !is.na(dt$upos) &
                  !dt$upos %in% .lexicon_skip_upos &
                  dt$upos != lexicon$single_tag$upos[found])
  if (length(rows) > 0L) {
    dt[rows, `:=`(upos  = lexicon$single_tag$upos[found[rows]],
                  feats = lexicon$single_tag$feats[found[rows]],
                  xpos  = NA_character_)]
  }
  return(rows)
}

#' Correct Lemmas That the Dictionary Does Not Allow
#'
#' A lemma is replaced if the dictionary has the word with this tag, but not
#' with this lemma, and a single other lemma fits. \code{VerbForm},
#' \code{Tense} and \code{Mood} must agree when both sides give them. Names,
#' numbers, punctuation, symbols, words tagged \code{X} and pronouns in
#' \emph{-même} are never changed. Same rule as
#' \code{trankitnative::trankit_lexicon}.
#'
#' @inheritParams .correct_tags
#' @returns The rows changed.
#' @keywords internal
.correct_lemmas <- function(dt, lexicon) {
  words <- dt[, .(row = .I, form = .lexicon_key(token), upos,
                  lemma = .lexicon_key(lemma), feats)]
  words <- words[!is.na(upos) & !upos %in% .lexicon_skip_upos &
                   !grepl("-m\u00eames?$", form)]
  words <- words[!lexicon$readings, on = c("form", "upos", "lemma" = "right")]
  words <- words[, c(.(row = row, form = form, upos = upos),
                     .lexicon_verb_values(feats))]
  options <- lexicon$readings[words, on = c("form", "upos"), nomatch = NULL,
                              allow.cartesian = TRUE]
  if (nrow(options) == 0L) return(integer())
  fits <- rep(TRUE, nrow(options))
  for (name in .lexicon_verb_feats) {
    ours <- options[[name]]
    theirs <- options[[paste0("i.", name)]]
    fits <- fits & (is.na(ours) | is.na(theirs) | ours == theirs)
  }
  choice <- unique(options[fits, .(row, right)])
  choice <- choice[!row %in% row[duplicated(row)]]
  dt[choice$row, lemma := choice$right]
  return(choice$row)
}

#' Correct a Parsed Table with a Dictionary
#'
#' @param dt Parsed table.
#' @param lexicon Output of \code{.load_parse_lexicon}.
#' @param fix_tags Logical; also correct tags, before lemmas.
#' @param reparser NULL, or a function that parses given tokens and tags, such
#'   as \code{.udpipe_reparser}. Used for the sentences with a corrected tag.
#' @returns A corrected copy of \code{dt}, with the original values in
#'   \code{model_lemma} and, with \code{fix_tags}, \code{model_upos} and
#'   \code{model_feats}.
#' @keywords internal
.apply_lexicon <- function(dt, lexicon, fix_tags = FALSE, reparser = NULL) {
  dt <- copy(as.data.table(dt))
  if (nrow(dt) == 0L) return(dt)
  dt[, model_lemma := lemma]
  if (fix_tags) {
    dt[, `:=`(model_upos = upos, model_feats = feats)]
    changed <- .correct_tags(dt, lexicon)
    if (length(changed) > 0L && !is.null(reparser)) {
      dt <- .reparse_sentences(dt, changed, reparser)
    }
  }
  .correct_lemmas(dt, lexicon)
  return(dt[])
}

# Parses again the sentences of the given rows, from their current tags.
.reparse_sentences <- function(dt, rows, reparser) {
  dt[, .sent := .GRP, by = .(doc_id, paragraph_id, sentence_id)]
  # Contracted words (du = de + le) have no head and are left untouched.
  old <- dt[, .row := .I][.sent %in% unique(.sent[rows]) & !is.na(head_token_id) &
                            !grepl("[-.]", token_id)]
  new <- as.data.table(reparser(old))
  if (nrow(new) != nrow(old) || !identical(new$.sent, old$.sent) ||
      !identical(new$token, old$token)) {
    stop("parse_text | The sentences with a corrected tag could not be parsed again.",
         call. = FALSE)
  }
  dt[old$.row, `:=`(
    head_token_id = methods::as(new$head_token_id, class(dt$head_token_id)[1L]),
    dep_rel       = new$dep_rel
  )]
  dt[, c(".row", ".sent") := NULL]
  return(dt)
}

# Forms that stand in for copular être while a sentence is reparsed. Ported from
# alsi_ud_train/scripts/udpipe_api_fr.R, with the missing tenses added.
.etre_substitutes <- local({
  etre <- c("suis", "es", "est", "sommes", "êtes", "sont",
            "étais", "était", "étions", "étiez", "étaient",
            "fus", "fut", "fûmes", "fûtes", "furent",
            "serai", "seras", "sera", "serons", "serez", "seront",
            "serais", "serait", "serions", "seriez", "seraient",
            "sois", "soit", "soyons", "soyez", "soient", "fût", "fussent",
            "été", "étant", "être")
  paraitre <- c("parais", "parais", "parait", "paraissons", "paraissez", "paraissent",
                "paraissais", "paraissait", "paraissions", "paraissiez", "paraissaient",
                "parus", "parut", "parûmes", "parûtes", "parurent",
                "paraitrai", "paraitras", "paraitra", "paraitrons", "paraitrez", "paraitront",
                "paraitrais", "paraitrait", "paraitrions", "paraitriez", "paraitraient",
                "paraisse", "paraisse", "paraissions", "paraissiez", "paraissent", "parût", "parussent",
                "paru", "paraissant", "paraitre")
  sembler <- c("semble", "sembles", "semble", "semblons", "semblez", "semblent",
               "semblais", "semblait", "semblions", "sembliez", "semblaient",
               "semblai", "sembla", "semblâmes", "semblâtes", "semblèrent",
               "semblerai", "sembleras", "semblera", "semblerons", "semblerez", "sembleront",
               "semblerais", "semblerait", "semblerions", "sembleriez", "sembleraient",
               "semble", "semble", "semblions", "sembliez", "semblent", "semblât", "semblassent",
               "semblé", "semblant", "sembler")
  list(paraitre = stats::setNames(paraitre, etre),
       sembler  = stats::setNames(sembler, etre))
})

.substitute_etre_form <- function(form, verb) {
  out <- unname(.etre_substitutes[[verb]][tolower(form)])
  out[is.na(out)] <- verb
  is_upper <- nchar(form) > 1L & form == toupper(form)
  is_title <- !is_upper & grepl("^[[:upper:]]", form)
  out[is_upper] <- toupper(out[is_upper])
  out[is_title] <- paste0(toupper(substr(out[is_title], 1L, 1L)),
                          substring(out[is_title], 2L))
  return(out)
}

#' Make Copular Être the Head of Its Clause
#'
#' In standard UD, the predicate heads a copular clause and \emph{être} is its
#' \code{cop} dependent, so \emph{Il est gris} and \emph{Il semble gris} get
#' different trees. In the ALSI convention both verbs head the clause and the
#' predicate is an \code{xcomp}.
#'
#' Each sentence with an \emph{être} attached as \code{cop} is parsed again with
#' the matching form of \emph{paraitre} (then \emph{sembler} for sentences where
#' that fails). Only heads and relations are copied back, and the copula is
#' tagged \code{VERB}. Changing the lemma alone has no effect, because the
#' parsers read word forms.
#'
#' A sentence keeps its original tree, with a warning, if the new parse does not
#' have the same tokens, a single root and one head per token, or if a copula is
#' still a \code{cop}. The rest of the tree can also change, since the whole
#' sentence is reparsed.
#'
#' @param dt A \code{data.table} of raw parser output (from \code{parse_text}).
#' @param reparser A function taking a table of sentences (columns
#'   \code{.sent}, \code{token_id}, \code{token}, \code{lemma}, \code{upos},
#'   \code{xpos}, \code{feats}) and returning \code{.sent}, \code{token},
#'   \code{head_token_id} and \code{dep_rel} for the sentences it could parse.
#' @returns \code{dt} with updated \code{head_token_id}, \code{dep_rel} and
#'   \code{upos}, and the original tree in \code{ud_head_token_id} and
#'   \code{ud_dep_rel}.
reparse_copular_etre <- function(dt, reparser) {
  dt <- copy(as.data.table(dt))
  if (nrow(dt) == 0L) return(dt)
  dt[, `:=`(ud_head_token_id = head_token_id, ud_dep_rel = dep_rel)]

  dt[, .row := .I]
  dt[, .sent := .GRP, by = .(doc_id, paragraph_id, sentence_id)]
  dt[, .cop := !is.na(dep_rel) & sub(":.*", "", dep_rel) == "cop" &
       tolower(lemma) %in% c("être", "etre")]
  # Multiword ranges and empty nodes have no head and are left untouched.
  words <- dt[.sent %in% unique(dt$.sent[dt$.cop]) & !is.na(head_token_id) &
                !grepl("[-.]", token_id)]
  todo <- unique(words$.sent)
  n_todo <- length(todo)

  for (verb in names(.etre_substitutes)) {
    if (length(todo) == 0L) break
    input <- words[.sent %in% todo]
    input[.cop == TRUE, `:=`(token = .substitute_etre_form(token, verb),
                             lemma = verb, upos = "VERB")]
    parsed <- as.data.table(reparser(input))
    if (nrow(parsed) == 0L) next
    new <- split(parsed, by = ".sent")

    for (old in split(input, by = ".sent")) {
      tree <- new[[as.character(old$.sent[1L])]]
      if (is.null(tree) || !.is_valid_reparse(old, tree)) next
      dt[old$.row, `:=`(
        head_token_id = methods::as(tree$head_token_id, class(dt$head_token_id)[1L]),
        dep_rel       = tree$dep_rel
      )]
      todo <- setdiff(todo, old$.sent[1L])
    }
  }

  dt[.cop == TRUE & upos == "AUX", upos := "VERB"]
  if (length(todo) > 0L) {
    warning("reparse_copular_etre | ", length(todo), " of ", n_todo,
            " copular sentence(s) kept their original tree.", call. = FALSE)
  }
  dt[, c(".row", ".sent", ".cop") := NULL]
  return(dt[])
}

# Same tokens, one root, every token reaching it, and no copula left as cop.
.is_valid_reparse <- function(old, new) {
  if (nrow(old) != nrow(new) || !all(tolower(old$token) == tolower(new$token))) return(FALSE)
  ids  <- as.integer(old$token_id)
  head <- as.integer(new$head_token_id)
  if (anyNA(head) || sum(head == 0L) != 1L || !all(head %in% c(0L, ids))) return(FALSE)
  if (any(sub(":.*", "", new$dep_rel[old$.cop]) == "cop")) return(FALSE)
  parent <- match(head, ids)
  node <- seq_along(ids)
  for (i in seq_along(ids)) node <- parent[node]
  return(all(is.na(node)))
}

# Load a UDPipe model once per session, reloading if another path is asked for.
.cached_udpipe_model <- function(path) {
  cached <- get0(".udpipe_model", envir = .GlobalEnv)
  same <- !is.null(cached) &&
    identical(normalizePath(cached$file, mustWork = FALSE),
              normalizePath(path, mustWork = FALSE))
  if (!same) {
    cached <- udpipefast::udpipe_load_model(file = path)
    assign(".udpipe_model", cached, envir = .GlobalEnv)
  }
  return(cached)
}

# Reparse given tokens with a UDPipe model, keeping its tags.
.udpipe_reparser <- function(ud_model) {
  force(ud_model)
  function(words) {
    model <- .cached_udpipe_model(ud_model)
    blank <- function(x) ifelse(is.na(x) | x == "", "_", as.character(x))
    # Some models emit FEATS with spaces, which UDPipe refuses to read back.
    feats <- blank(words$feats)
    feats[grepl("[[:space:]]", feats)] <- "_"
    lines <- paste(blank(words$token_id), blank(words$token), blank(words$lemma),
                   blank(words$upos), blank(words$xpos), feats,
                   "_", "_", "_", "_", sep = "\t")

    parse_one <- function(idx) {
      ann <- udpipefast::udpipe_annotate(
        model, x = paste0(paste(lines[idx], collapse = "\n"), "\n\n"),
        tokenizer = "conllu", tagger = "none", parser = "default")
      out <- strsplit(ann$conllu, "\n", fixed = TRUE)[[1L]]
      out <- strsplit(out[grepl("^[0-9]+\t", out)], "\t", fixed = TRUE)
      if (length(out) == 0L) return(NULL)
      data.table(.sent = words$.sent[idx[1L]],
                 token = vapply(out, `[`, "", 2L),
                 head_token_id = vapply(out, `[`, "", 7L),
                 dep_rel = vapply(out, `[`, "", 8L))
    }
    return(rbindlist(lapply(split(seq_len(nrow(words)), words$.sent), parse_one)))
  }
}

# Reparse sentences with a backend that only takes running text.
.text_reparser <- function(parse) {
  force(parse)
  function(words) {
    texts <- words[, .(text = gsub("(['\u2019]) ", "\\1", paste(token, collapse = " "))),
                   by = .sent]
    parsed <- parse(data.frame(doc_id = as.character(texts$.sent), text = texts$text))
    if (nrow(parsed) == 0L) return(data.table())
    parsed <- parsed[!is.na(head_token_id)]
    parsed[, .(.sent = as.integer(doc_id), token, head_token_id, dep_rel)]
  }
}

#' Restore the Parser's Original UD Tree
#'
#' Needed by features whose reference model was trained on standard UD trees,
#' such as \code{deprel_surprisal()} and \code{attach_surprisal()}.
#'
#' @param dt Output of \code{parse_text}, optionally post-processed.
#' @returns A copy of \code{dt} with the original heads and relations, or an
#'   unchanged copy if they were not kept.
restore_ud_tree <- function(dt) {
  dt <- copy(as.data.table(dt))
  if (all(c("ud_head_token_id", "ud_dep_rel") %in% names(dt))) {
    dt[, `:=`(head_token_id = ud_head_token_id, dep_rel = ud_dep_rel)]
  }
  return(dt[])
}

#' Post-Process UDPipe Output
#'
#' Cleans and enriches raw UDPipe output: adds unique token IDs, strips file
#' extensions from doc IDs, handles double tokens introduced by the parser,
#' removes punctuation/particles from countable tokens, reclassifies copulas
#' as VERB, normalises case and ligatures, and sorts for consistent ordering.
#'
#' @param dt A data.table or data.frame of raw UDPipe output.
#' @returns A cleaned \code{data.table} with additional columns
#'   \code{vrai_token_id}, \code{compte} (logical flag for countable tokens),
#'   and \code{lower_token}.
post_process_lexicon <- function(dt) {
  dt_out <- setDT(copy(dt))

  
  # Add a unique token ID
  dt_out[, vrai_token_id := 1:.N]
  
  # Clean document IDs
  dt_out[, doc_id := str_remove_all(doc_id, "\\.txt$")]
  
  # Remove rows with missing tokens
  dt_out <- dt_out[!is.na(token)]
  
  # Handle double tokens introduced by parsing
  dt_out[, is_double_token := is.na(head_token_id) & is.na(upos)]
  dt_intrus <- dt_out[is_double_token == TRUE, .(
    doc_id, term_id = c(term_id + 1, term_id + 2)
  )][, is_intruder := TRUE]

  dt_out$compte <- TRUE
  dt_out <- merge(dt_out, dt_intrus, all = TRUE)
  dt_out[is_intruder == TRUE, compte := FALSE]
  dt_out[, c("is_intruder", "is_double_token") := NULL]
  
  # Remove punctuation and particles from counts
  dt_out[upos %in% c("PUNCT", "PART"), compte := FALSE]
  
  # Ensure copula UPOS is VERB (fallback for any remaining cop relations)
  dt_out[dep_rel == "cop", upos := "VERB"]
  
  # Remove duplicates
  dt_out <- dt_out[!duplicated(dt_out[, .(doc_id, term_id)])]
  
  # Clean columns
  cols_to_remove <- c("start", "end", "xpos", "deps")
  dt_out <- dt_out[, .SD, .SDcols = setdiff(names(dt_out), cols_to_remove)]
  
  # Reclassify relative pronouns as PRON
  dt_out[upos == "ADV" & feats == "PronType=Rel", upos := "PRON"]
  
  # Normalize tokens and lemmas
  dt_out[upos != "PROPN", `:=`(
    token = str_to_lower(token),
    lemma = str_to_lower(lemma)
  )]
  dt_out[, `:=`(
    token = str_replace_all(token, "œ", "oe"),
    lemma = str_replace_all(lemma, "œ", "oe")
  )]
  dt_out[!is.na(token) & str_starts(token, "['-]"), 
              token := str_sub(token, 2)]
  
  # Sort for consistent ordering
  dt_out <- dt_out[order(doc_id, paragraph_id, sentence_id, term_id)]
  
  # Add lowercase token column
  dt_out[, lower_token := tolower(token)]
  
  return(dt_out)
}


#' Segment texts into sentences with syntok (Python)
#'
#' A lightweight alternative to \code{parse_text()} when only sentence
#' boundaries are needed and installing a UDPipe model is undesirable.
#' Calls \code{py/segment_sentences.py} via \pkg{reticulate}.
#'
#' @param txt Either a \code{data.frame}/\code{data.table} with columns
#'   \code{doc_id} and \code{text}, or a character vector of texts.
#' @param min_sent_len Integer. Trailing sentences shorter than this many
#'   tokens are merged into the preceding sentence. Set to 0 to disable.
#'   Default 4.
#' @param merge_colon_semicolon Logical; if TRUE, sentences ending with
#'   \code{:} or \code{;} are merged with the following sentence when safe.
#'   Default FALSE.
#' @param max_prev_len,max_next_len,max_merged_len Token-length guards for
#'   the colon/semicolon merge heuristic. See \code{segment_sentences.py}.
#' @returns A \code{data.table} with columns \code{doc_id},
#'   \code{sentence_id} (restarts at 1 per document), and \code{sentence}.
segment_sentences_syntok <- function(txt,
                                     min_sent_len = 4L,
                                     merge_colon_semicolon = FALSE,
                                     max_prev_len = 35L,
                                     max_next_len = 35L,
                                     max_merged_len = 60L) {
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    stop("Package 'reticulate' is required. Install it with install.packages('reticulate').")
  }
  .alsi_py_require()
  reticulate::source_python(
    system.file("py/segment_sentences.py", package = "ALSI",
                mustWork = FALSE) |>
      (\(p) if (nzchar(p)) p else "py/segment_sentences.py")()
  )

  normalize_input <- function(x) {
    if (is.data.frame(x)) {
      if (!all(c("doc_id", "text") %in% names(x))) {
        stop("segment_sentences_syntok | data.frame must have columns: doc_id, text")
      }
      dt <- as.data.table(x[, c("doc_id", "text")])
      dups <- dt$doc_id[duplicated(dt$doc_id)]
      if (length(dups) > 0)
        stop("parse_text | duplicate doc_id values: ",
             paste(unique(dups), collapse = ", "),
             "\nEach document must have a unique doc_id.")
      return(dt)
    }
    if (is.character(x)) {
      ids <- if (!is.null(names(x))) names(x) else paste0("doc_", seq_along(x))
      dt  <- data.table(doc_id = ids, text = unname(x))
      dups <- dt$doc_id[duplicated(dt$doc_id)]
      if (length(dups) > 0)
        stop("parse_text | duplicate doc_id values: ",
             paste(unique(dups), collapse = ", "),
             "\nEach document must have a unique doc_id.")
      return(dt)
    }
    stop("segment_sentences_syntok | txt must be a data.frame with doc_id/text or a character vector")
  }

  txt_dt <- normalize_input(txt)

  rows <- vector("list", nrow(txt_dt))
  for (i in seq_len(nrow(txt_dt))) {
    did  <- txt_dt$doc_id[i]
    text <- txt_dt$text[i]
    sents <- reticulate::py$segment_text_syntok(
      text,
      min_sent_len         = as.integer(min_sent_len),
      merge_colon_semicolon = merge_colon_semicolon,
      max_prev_len         = as.integer(max_prev_len),
      max_next_len         = as.integer(max_next_len),
      max_merged_len       = as.integer(max_merged_len)
    )
    if (length(sents) == 0L) next
    rows[[i]] <- data.table(
      doc_id      = did,
      sentence_id = seq_along(sents),
      sentence    = as.character(sents)
    )
  }

  return(data.table::rbindlist(rows, use.names = TRUE))
}


#' Read a wikiviki TSV dump into a long-format corpus table
#'
#' The wikiviki TSV has one article per row with columns
#' \code{doc_id_hard}, \code{hard_text}, \code{doc_id_easy}, \code{easy_text}.
#' This function reshapes it to a \code{data.table(doc_id, text)} suitable for
#' \code{parse_text()}.
#'
#' @param path Path to the TSV file.
#' @param which One of \code{"both"} (default), \code{"hard"}, or \code{"easy"}.
#' @returns A \code{data.table} with columns \code{doc_id} and \code{text}.
