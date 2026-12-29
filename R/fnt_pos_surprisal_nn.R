library(data.table)

#' Score neural (full-context) POS surprisal and entropy on a parsed corpus
#'
#' A neural counterpart to \code{pos_surprisal()}. Instead of a fixed-order
#' trigram, surprisal and entropy are computed from a small GRU language model
#' over UPOS tag sequences, conditioned on the \emph{entire} left context of the
#' sentence:
#' \deqn{surprisal(t_i) = -\log_2 P(t_i \mid \langle bos\rangle, t_1, ..., t_{i-1})}
#' \deqn{entropy(t_i)   = H(P(\cdot \mid \langle bos\rangle, t_1, ..., t_{i-1}))}
#' both in bits. Because the model sees a \code{<bos>} marker, every token is
#' scored — including the first one, which the trigram model cannot score
#' without explicit sentence boundaries.
#'
#' The model is the ALSI verb-modified scheme (copular \code{etre} tagged
#' \code{VERB}, not \code{AUX}), trained on
#' \code{fr_gsd-ud-train_alsi-verbpos.conllu}. Score a corpus parsed with the
#' matching ALSI UDPipe model.
#'
#' Output columns are suffixed \code{_nn} so they sit alongside the trigram
#' \code{pos_surprisal()} columns in the same feature table for direct
#' comparison.
#'
#' Scoring runs in R, without Python. A tag absent from the model's vocabulary
#' gets \code{NA} surprisal and enters the context as \code{<pad>}.
#'
#' @param dt_corpus data.table with at minimum \code{doc_id},
#'   \code{sentence_id}, \code{token_id}, \code{upos}. Rows must be in surface
#'   order within each sentence.
#' @param model_path Path to the model weights, an \code{.Rds} list with the
#'   vocabulary \code{itos} and the weight matrices \code{state_dict}. Default
#'   \code{"models/pos_lm_fr_gsd_alsi.Rds"}.
#' @param exclude_pos Character vector of UPOS tags to drop before forming tag
#'   sequences (so they do not interrupt the context). Mirror the choice used
#'   for \code{pos_surprisal()} when comparing the two.
#' @returns A named list of three data.tables:
#'   \describe{
#'     \item{\code{token_surprisal}}{\code{doc_id}, \code{sentence_id},
#'       \code{token_id}, \code{upos}, \code{pos_surprisal_nn},
#'       \code{pos_entropy_nn}, \code{pos_entropy_reduction_nn}.}
#'     \item{\code{sent_surprisal}}{Per-sentence mean/sd of the three measures.}
#'     \item{\code{doc_surprisal}}{Per-document mean/sd of the three measures.}
#'   }
pos_surprisal_nn <- function(dt_corpus,
                             model_path = "models/pos_lm_fr_gsd_alsi.Rds",
                             exclude_pos = character(0)) {
  model <- .read_pos_lm(model_path)

  dt <- setDT(copy(dt_corpus))[, .(doc_id, sentence_id, token_id, upos)]
  dt[, .ord := .I]  # preserve global surface order

  # Drop multi-word-token range rows (e.g. "des" spanning "de"+"les"): UD
  # gives them no upos of their own. Left in, the GRU would encode the
  # missing tag as <pad> and carry that corrupted context through the rest
  # of the sentence's hidden state.
  dt <- dt[!is.na(upos)]

  if (length(exclude_pos) > 0L) {
    dt <- dt[!upos %chin% exclude_pos]
  }

  # One tag sequence per sentence, in surface order. by= keeps groups in order
  # of first appearance; order(.ord) guarantees within-group order.
  sents <- dt[order(.ord), .(tags = list(upos)), by = .(doc_id, sentence_id)]

  rows <- dt[order(.ord), .(rows = list(.I)), by = .(doc_id, sentence_id)]$rows
  scored <- .score_tag_sequences(sents$tags, model)

  # `scored` follows the sentences; put each value back on its own token, since
  # the rows of a sentence need not be adjacent.
  dt <- dt[order(.ord)]
  dt[unlist(rows), `:=`(pos_surprisal_nn = scored$surprisal,
                        pos_entropy_nn   = scored$entropy)]
  # Entropy reduction: drop in predictive uncertainty from the previous token's
  # context to this one's (positive = uncertainty fell). Mirrors pos_surprisal().
  dt[, pos_entropy_reduction_nn := shift(pos_entropy_nn, 1L) - pos_entropy_nn,
     by = .(doc_id, sentence_id)]

  token_dt <- dt[, .(doc_id, sentence_id, token_id, upos,
                     pos_surprisal_nn, pos_entropy_nn, pos_entropy_reduction_nn)]

  agg <- function(by_cols) {
    token_dt[, .(
      mean_pos_surprisal_nn         = mean(pos_surprisal_nn,         na.rm = TRUE),
      sd_pos_surprisal_nn           = sd(pos_surprisal_nn,           na.rm = TRUE),
      mean_pos_entropy_nn           = mean(pos_entropy_nn,           na.rm = TRUE),
      sd_pos_entropy_nn             = sd(pos_entropy_nn,             na.rm = TRUE),
      mean_pos_entropy_reduction_nn = mean(pos_entropy_reduction_nn, na.rm = TRUE),
      sd_pos_entropy_reduction_nn   = sd(pos_entropy_reduction_nn,   na.rm = TRUE)
    ), by = by_cols]
  }

  list(
    token_surprisal = token_dt,
    sent_surprisal  = agg(c("doc_id", "sentence_id")),
    doc_surprisal   = agg("doc_id")
  )
}

# --- GRU inference -----------------------------------------------------------
# Same code as predict_metrics() in the ALSI Golden Library, where it is
# checked against py/pos_lm_scoring.py.

.read_pos_lm <- function(model_path) {
  if (grepl("\\.pt$", model_path)) {
    stop("pos_surprisal_nn() now reads R weights, not PyTorch checkpoints. ",
         "Use models/pos_lm_fr_gsd_alsi.Rds.", call. = FALSE)
  }
  weights <- readRDS(model_path)
  state <- weights$state_dict
  n_layers <- sum(grepl("^gru\\.weight_ih_l[0-9]+$", names(state)))
  parts <- c("weight_ih", "weight_hh", "bias_ih", "bias_hh")
  model <- list(
    vocabulary = weights$itos,
    pad_id     = match("<pad>", weights$itos),
    bos_id     = match("<bos>", weights$itos),
    embedding  = state[["embed.weight"]],
    projection = state[["proj.weight"]],
    projection_bias = state[["proj.bias"]],
    hidden_dim = ncol(state[["proj.weight"]]),
    layers = lapply(seq_len(n_layers) - 1L, function(i) {
      layer <- state[paste0("gru.", parts, "_l", i)]
      names(layer) <- parts
      layer
    })
  )
  if (n_layers == 0L || anyNA(c(model$pad_id, model$bos_id)) ||
      nrow(model$embedding) != length(model$vocabulary) ||
      nrow(model$projection) != length(model$vocabulary)) {
    stop("Invalid POS language model: ", model_path, call. = FALSE)
  }
  return(model)
}

# Score tag sequences together. Sequences are sorted by decreasing length, so
# at each position the unfinished ones are the first columns of every matrix
# and no padding is needed. Returns surprisal and entropy (bits) in the order
# of unlist(sequences).
.score_tag_sequences <- function(sequences, model, batch_size = 256L) {
  lengths <- lengths(sequences)
  tag_ids <- match(unlist(sequences, use.names = FALSE), model$vocabulary)
  offsets <- cumsum(lengths) - lengths
  output <- list(surprisal = rep(NA_real_, sum(lengths)),
                 entropy   = rep(NA_real_, sum(lengths)))
  by_length <- order(lengths, decreasing = TRUE)
  by_length <- by_length[lengths[by_length] > 0L]
  batches <- split(by_length, (seq_along(by_length) - 1L) %/% batch_size)

  for (batch in batches) {
    hidden <- lapply(model$layers, function(layer) {
      matrix(0, nrow = model$hidden_dim, ncol = length(batch))
    })
    input_ids <- rep(model$bos_id, length(batch))
    for (position in seq_len(lengths[batch[1L]])) {
      active <- seq_len(sum(lengths[batch] >= position))
      hidden <- lapply(hidden, function(h) h[, active, drop = FALSE])
      hidden <- .gru_step(
        t(model$embedding[input_ids[active], , drop = FALSE]), hidden, model
      )
      cells <- offsets[batch[active]] + position
      observed_ids <- tag_ids[cells]

      # <pad> and <bos> can never be the next tag.
      logits <- model$projection %*% hidden[[length(hidden)]] +
        model$projection_bias
      logits[c(model$pad_id, model$bos_id), ] <- -Inf
      top <- logits[cbind(max.col(t(logits), ties.method = "first"), active)]
      logits <- logits - rep(top, each = nrow(logits))
      log_p <- logits - rep(log(colSums(exp(logits))), each = nrow(logits))
      p <- exp(log_p)
      terms <- p * log_p
      terms[p == 0] <- 0
      output$surprisal[cells] <- -log_p[cbind(observed_ids, active)] / log(2)
      output$entropy[cells]   <- -colSums(terms) / log(2)

      input_ids <- observed_ids
      input_ids[is.na(input_ids)] <- model$pad_id
    }
  }
  return(output)
}

# One recurrent step. `input` and each element of `hidden` have one column per
# sequence; weight rows are ordered reset, update, new, as in PyTorch.
.gru_step <- function(input, hidden, model) {
  h <- model$hidden_dim
  for (i in seq_along(model$layers)) {
    layer <- model$layers[[i]]
    from_input  <- layer$weight_ih %*% input + layer$bias_ih
    from_hidden <- layer$weight_hh %*% hidden[[i]] + layer$bias_hh
    gates  <- plogis(from_input + from_hidden)
    reset  <- gates[seq_len(h), , drop = FALSE]
    update <- gates[h + seq_len(h), , drop = FALSE]
    new    <- 2L * h + seq_len(h)
    candidate <- tanh(from_input[new, , drop = FALSE] +
                        reset * from_hidden[new, , drop = FALSE])
    input <- (1 - update) * candidate + update * hidden[[i]]
    hidden[[i]] <- input
  }
  return(hidden)
}
