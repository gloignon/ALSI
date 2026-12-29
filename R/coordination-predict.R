coordination_features <- c(
    "original", "same_pos", "same_family", "same_lemma", "left_pos",
    "right_pos", "adjacent", "log_dist", "original_nearer",
    "original_farther", "other_conj", "root", "parent_of_old",
    "child_of_old", "parallel_role", "parallel_governor", "same_parent",
    "role_match", "same_prep", "has_prep", "prep_mismatch", "same_det",
    "has_det", "det_mismatch", "same_mods", "mods", "child_diff",
    "cc_match", "same_number", "same_verbform", "near_match",
    "original_match", "nominal", "verbal", "coord_noun", "coord_verb",
    "case_parallel", "role_parallel", "adjacent_parallel", "punctuation"
  )

coordination_base <- function(x) sub(":.*", "", x)

coordination_empty_pairs <- function() {
  data.table::data.table(
    dep = integer(), candidate = integer(), gold = logical(),
    original = logical(), distance = integer(), same_pos = integer(),
    same_family = integer(), same_lemma = integer(), left_pos = integer(),
    right_pos = integer(), adjacent = logical(), log_dist = numeric(),
    original_nearer = logical(), original_farther = logical(),
    other_conj = logical(), root = logical(), parent_of_old = integer(),
    child_of_old = integer(), parallel_role = integer(),
    parallel_governor = integer(), same_parent = integer(),
    role_match = integer(), same_prep = logical(), has_prep = logical(),
    prep_mismatch = logical(), same_det = logical(), has_det = logical(),
    det_mismatch = logical(), same_mods = logical(), mods = integer(),
    child_diff = integer(), cc_match = logical(), same_number = integer(),
    same_verbform = integer(), near_match = numeric(),
    original_match = integer(), nominal = logical(), verbal = logical(),
    coord_noun = logical(), coord_verb = logical(), case_parallel = logical(),
    role_parallel = integer(), adjacent_parallel = integer(),
    punctuation = logical()
  )
}

candidates <- function(p, g = NULL, window = 40L) {
  if (!is.null(g)) {
    stopifnot(identical(p$form, g$form), identical(p$s, g$s),
              identical(p$i, g$i))
  }
  d <- data.table::copy(p)
  d[, row := .I]
  d[, role := coordination_base(rel)]
  d[, parent := row - i + head]
  d[head == 0L, parent := NA_integer_]
  d[, group := row]
  for (step in seq_len(max(d$i, 0L))) {
    change <- which(d$role[d$group] == "conj" &
                      !is.na(d$parent[d$group]))
    if (!length(change)) break
    d$group[change] <- d$parent[d$group[change]]
  }
  d[, `:=`(external = role[group], governor = upos[parent[group]],
           before = data.table::shift(upos, fill = "start"),
           after = data.table::shift(upos, type = "lead", fill = "end"),
           next_word = data.table::shift(form, type = "lead", fill = "end")),
    by = s]
  d[, `:=`(prep = "", det = "", cc = "", nmods = 0L,
           child_count = 0L)]
  kids <- d[!is.na(parent),
            list(prep = paste(lemma[role == "case"], collapse = " "),
                 det = paste(lemma[role == "det"], collapse = " "),
                 cc = paste(lemma[role == "cc"], collapse = " "),
                 nmods = sum(role %in% c("amod", "nmod", "advmod", "acl",
                                         "obl")),
                 child_count = sum(!role %in% c("punct", "cc", "conj"))),
            by = parent]
  d[kids, on = c(row = "parent"),
    `:=`(prep = i.prep, det = i.det, cc = i.cc, nmods = i.nmods,
         child_count = i.child_count)]
  target <- d[role == "conj" & head > 0L & head < i, row]
  if (!length(target)) return(coordination_empty_pairs())
  pairs <- data.table::rbindlist(lapply(target, function(j) {
    from <- max(j - d$i[j] + 1L, j - window)
    heads <- unique(c(d$parent[j], seq.int(from, j - 1L)))
    heads <- heads[!d$upos[heads] %in%
                     c("PUNCT", "CCONJ", "SCONJ", "DET", "ADP", "PART") |
                     heads == d$parent[j]]
    data.table::data.table(dep = j, candidate = heads)
  }))
  a <- pairs$candidate
  b <- pairs$dep
  old <- d$parent[b]
  same <- function(x, y) as.integer(!is.na(x) & !is.na(y) & x == y)
  distance <- b - a
  pairs[, `:=`(
    original = a == old,
    gold = if (is.null(g)) FALSE else
      g$head[b] == d$i[a] & coordination_base(g$rel[b]) == "conj",
    distance = distance,
    same_pos = same(d$upos[a], d$upos[b]),
    same_family = same(d$upos[a] %in% c("NOUN", "PROPN", "PRON"),
                       d$upos[b] %in% c("NOUN", "PROPN", "PRON")),
    same_lemma = same(d$lemma[a], d$lemma[b]),
    left_pos = same(d$before[a], d$before[b]),
    right_pos = same(d$after[a], d$after[b]),
    adjacent = distance <= 2L,
    log_dist = log1p(distance),
    original_nearer = a > old,
    original_farther = a < old,
    other_conj = d$role[a] == "conj",
    root = d$role[a] == "root",
    parent_of_old = same(d$parent[old], a),
    child_of_old = same(d$parent[a], old),
    parallel_role = same(d$external[a], d$external[old]),
    parallel_governor = same(d$governor[a], d$governor[old]),
    same_parent = same(d$parent[a], d$parent[old]),
    role_match = same(d$role[a], d$role[old]),
    same_prep = d$prep[a] != "" & d$prep[a] == d$prep[b],
    has_prep = d$prep[a] != "",
    prep_mismatch = d$prep[a] != d$prep[b],
    same_det = d$det[a] != "" & d$det[a] == d$det[b],
    has_det = d$det[a] != "",
    det_mismatch = d$det[a] != d$det[b],
    same_mods = d$nmods[a] == d$nmods[b],
    mods = pmin(4L, d$nmods[a]),
    child_diff = pmin(5L, abs(d$child_count[a] - d$child_count[b])),
    cc_match = d$cc[a] != "" & d$cc[a] == d$cc[b],
    same_number = same(grepl("Number=Plur", d$feats[a]),
                       grepl("Number=Plur", d$feats[b])),
    same_verbform = same(grepl("VerbForm=Part", d$feats[a]),
                         grepl("VerbForm=Part", d$feats[b]))
  )]
  pairs[, `:=`(
    near_match = same_pos * log_dist,
    original_match = original * same_pos,
    nominal = d$upos[a] %in% c("NOUN", "PROPN"),
    verbal = d$upos[a] == "VERB",
    coord_noun = d$upos[b] %in% c("NOUN", "PROPN"),
    coord_verb = d$upos[b] == "VERB",
    case_parallel = same_prep * same_pos,
    role_parallel = parallel_role * same_pos,
    adjacent_parallel = adjacent * same_pos,
    punctuation = d$next_word[a] %in% c(",", ";")
  )]
  pairs
}

rank_heads <- function(pairs, weights) {
  fields <- names(weights)
  d <- data.table::copy(pairs)
  d[, score := as.vector(as.matrix(d[, fields, with = FALSE]) %*% weights)]
  d[, margin := score - score[original], by = dep]
  d[!original & margin > 0][order(-margin), .SD[1L], by = dep]
}

check_trees <- function(p) {
  valid <- p[, sum(head == 0L) == 1L &
               all(!is.na(head) & head >= 0L & head <= .N), by = s]$V1
  if (length(valid) && !all(valid)) {
    stop("Each sentence must have one root and valid head indices.",
         call. = FALSE)
  }
  parent <- seq_len(nrow(p)) - p$i + p$head
  parent[p$head == 0L] <- NA_integer_
  for (k in seq_len(max(p$i, 0L))) {
    if (all(is.na(parent))) break
    parent <- parent[parent]
  }
  if (!all(is.na(parent))) {
    stop("Dependency tree contains a cycle.", call. = FALSE)
  }
  invisible(TRUE)
}

apply_heads <- function(p, ranking, threshold) {
  out <- data.table::copy(p)
  changes <- ranking[margin > threshold][order(-margin)]
  for (k in seq_len(nrow(changes))) {
    dep <- changes$dep[k]
    candidate <- changes$candidate[k]
    offset <- dep - p$i[dep]
    cursor <- candidate
    while (cursor != dep && out$head[cursor] != 0L) {
      cursor <- offset + out$head[cursor]
    }
    if (cursor != dep) out$head[dep] <- p$i[candidate]
  }
  out
}

coordination_validate_scorer <- function(scorer, ud_model, model_bytes = Inf) {
  required <- c("version", "weights", "window", "threshold", "model_sha256")
  if (!is.list(scorer) || is.null(names(scorer)) ||
      anyDuplicated(names(scorer)) || !setequal(names(scorer), required)) {
    stop("scorer must contain exactly version, weights, window, threshold, and model_sha256.",
         call. = FALSE)
  }
  if (!is.integer(scorer$version) || length(scorer$version) != 1L ||
      is.na(scorer$version) || scorer$version != 1L) {
    stop("Unsupported scorer version.", call. = FALSE)
  }
  weights <- scorer$weights
  if (!is.numeric(weights) || is.complex(weights) || !length(weights) ||
      is.null(names(weights)) || anyNA(names(weights)) ||
      any(!nzchar(names(weights))) || anyDuplicated(names(weights)) ||
      any(!is.finite(weights))) {
    stop("scorer weights must be finite named numeric values.", call. = FALSE)
  }
  if (!is.integer(scorer$window) || length(scorer$window) != 1L ||
      is.na(scorer$window) || scorer$window < 1L) {
    stop("scorer window must be a positive integer.", call. = FALSE)
  }
  if (!is.numeric(scorer$threshold) ||
      length(scorer$threshold) != 1L ||
      !is.finite(scorer$threshold)) {
    stop("scorer threshold must be one finite number.", call. = FALSE)
  }
  expected_sha <- scorer$model_sha256
  if (!is.character(expected_sha) || length(expected_sha) != 1L ||
      is.na(expected_sha) || !grepl("^[[:xdigit:]]{64}$", expected_sha)) {
    stop("scorer model_sha256 must be a 64-character hexadecimal SHA-256.",
         call. = FALSE)
  }
  if (!is.character(ud_model) || length(ud_model) != 1L ||
      is.na(ud_model) || !file.exists(ud_model) || dir.exists(ud_model)) {
    stop("ud_model must name an existing model file.", call. = FALSE)
  }
  actual_sha <- digest::digest(file = ud_model, algo = "sha256", length = model_bytes)
  if (!identical(tolower(expected_sha), tolower(actual_sha))) {
    stop("ud_model SHA-256 does not match scorer$model_sha256.",
         call. = FALSE)
  }
  simple <- c("original", "log_dist", "same_pos", "same_family",
              "adjacent", "near_match", "original_match",
              "adjacent_parallel")
  if (!setequal(names(weights), simple) &&
      !identical(names(weights), coordination_features)) {
    stop("scorer weights must match a supported simple or parallel model.",
         call. = FALSE)
  }
  invisible(scorer)
}

coordination_normalize_parsed <- function(parsed) {
  required <- c("doc_id", "paragraph_id", "sentence_id", "token_id",
                "token", "lemma", "upos", "feats", "head_token_id",
                "dep_rel")
  if (!data.table::is.data.table(parsed) ||
      !all(required %in% names(parsed))) {
    stop("parsed must be a data.table with the required ALSI token columns.",
         call. = FALSE)
  }
  out <- data.table::copy(parsed)
  if (!nrow(out)) {
    return(list(parsed = out, words = data.table::data.table(
      i = integer(), form = character(), lemma = character(), upos = character(),
      feats = character(), head = integer(), rel = character(),
      s = integer(), source_row = integer(), token_number = integer())))
  }
  if (anyNA(out$doc_id) || anyNA(out$paragraph_id) ||
      anyNA(out$sentence_id)) {
    stop("Document, paragraph, and sentence IDs must not be missing.",
         call. = FALSE)
  }
  ids <- as.character(out$token_id)
  if (anyNA(ids)) {
    stop("token_id must not be missing.", call. = FALSE)
  }
  word <- grepl("^[0-9]+$", ids)
  nonword <- grepl("^[0-9]+-[0-9]+$|^[0-9]+\\.[0-9]+$", ids)
  if (any(!word & !nonword)) {
    stop("token_id must be a word integer, a contraction range, or an empty-node ID.",
         call. = FALSE)
  }
  token_number <- suppressWarnings(as.integer(ids[word]))
  if (anyNA(token_number) || any(token_number < 1L)) {
    stop("Word token IDs must be positive integers.", call. = FALSE)
  }
  rows <- which(word)
  map <- data.table::data.table(
    source_row = rows,
    doc_id = out$doc_id[rows],
    paragraph_id = out$paragraph_id[rows],
    sentence_id = out$sentence_id[rows],
    token_number = token_number
  )
  if (anyDuplicated(map[, list(doc_id, paragraph_id, sentence_id,
                               token_number)])) {
    stop("Word token IDs must be unique within each sentence.",
         call. = FALSE)
  }
  map[, s := .GRP, by = c("doc_id", "paragraph_id", "sentence_id")]
  data.table::setorder(map, s, token_number, source_row)
  map[, i := seq_len(.N), by = s]
  if (anyNA(out$token[rows]) || anyNA(out$upos[rows]) ||
      anyNA(out$dep_rel[rows]) || anyNA(out$head_token_id[rows])) {
    stop("Syntactic-word annotations must not be missing.", call. = FALSE)
  }
  map[, `:=`(
    form = as.character(out$token[source_row]),
    lemma = data.table::fifelse(is.na(out$lemma[source_row]), "_", as.character(out$lemma[source_row])),
    upos = as.character(out$upos[source_row]),
    feats = data.table::fifelse(is.na(out$feats[source_row]), "_", as.character(out$feats[source_row])),
    rel = as.character(out$dep_rel[source_row])
  )]
  map[, head := {
    values <- suppressWarnings(as.integer(as.character(
      out$head_token_id[source_row]
    )))
    if (anyNA(values) || any(values < 0L)) {
      stop("Word heads must be root 0 or a positive integer token ID.",
           call. = FALSE)
    }
    index <- match(values, token_number)
    if (any(values == 0L & !is.na(index)) ||
        any(values != 0L & is.na(index))) {
      stop("Each word head must be root 0 or another word in its sentence.",
           call. = FALSE)
    }
    index[values == 0L] <- 0L
    as.integer(index)
  }, by = s]
  words <- map[, list(i, form, lemma, upos, feats, head, rel, s, source_row,
                      token_number)]
  list(parsed = out, words = words)
}

score_coordination <- function(parsed, scorer, ud_model, model_bytes = Inf) {
  coordination_validate_scorer(scorer, ud_model, model_bytes)
  normalized <- coordination_normalize_parsed(parsed)
  words <- normalized$words
  check_trees(words)
  if (!nrow(words)) return(normalized$parsed)
  pairs <- candidates(words, window = scorer$window)
  ranking <- rank_heads(pairs, scorer$weights)
  revised <- apply_heads(words, ranking, scorer$threshold)
  check_trees(revised)
  changed <- which(revised$head != words$head)
  if (length(changed)) {
    if (any(words$rel[changed] != "conj")) {
      stop("Internal error: coordination scorer proposed a non-conjunct change.",
           call. = FALSE)
    }
    source_rows <- words$source_row[changed]
    candidate_key <- paste(words$s, words$i, sep = "\r")
    candidate_rows <- words$source_row[
      match(paste(words$s[changed], revised$head[changed], sep = "\r"),
            candidate_key)
    ]
    normalized$parsed$head_token_id[source_rows] <-
      normalized$parsed$token_id[candidate_rows]
  }
  normalized$parsed
}
