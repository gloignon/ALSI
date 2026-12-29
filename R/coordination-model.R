coordination_magic <- charToRaw("ALSI-CONJ-1")
read_coordination <- function(model) {
  size <- file.size(model)
  payload_size <- 64L + 4L + 41L * 8L
  footer_size <- payload_size + 64L + length(coordination_magic)
  if (is.na(size) || size <= footer_size) stop("Missing coordination extension.")
  con <- file(model, "rb")
  on.exit(close(con))
  seek(con, size - footer_size, origin = "start")
  payload <- readBin(con, "raw", payload_size)
  checksum <- rawToChar(readBin(con, "raw", 64L))
  magic <- readBin(con, "raw", length(coordination_magic))
  stopifnot(identical(magic, coordination_magic),
            identical(checksum, digest::digest(payload, algo = "sha256", serialize = FALSE)))
  weights <- readBin(payload[-seq_len(68L)], "double", 41L, endian = "little")
  scorer <- list(version = 1L, model_sha256 = rawToChar(payload[1:64]),
                 window = readBin(payload[65:68], "integer", 1L, endian = "little"),
                 threshold = weights[1L], weights = setNames(weights[-1L], coordination_features))
  coordination_validate_scorer(scorer, model, size - footer_size)
  list(scorer = scorer, model_bytes = size - footer_size)
}
