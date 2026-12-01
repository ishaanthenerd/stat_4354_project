# ------------------------------------------------------------------------------
# SECTION 1 - IMPORTS

# imports

library(tidyverse)
library(reticulate)
library(data.table)

# python imports

np = import("numpy")

# start of AI code
py_require("mahjong")
Shanten <- import("mahjong.shanten")$Shanten
shanten_calc <- Shanten()

py_run_string("
from functools import lru_cache
from mahjong.shanten import Shanten

_sh = Shanten()

@lru_cache(maxsize=None)
def shanten_t(t):
    return _sh.calculate_shanten(list(t))

def ukeire_batch(hands, remaining):
    # hands: n x 34 (after the discard is removed)
    # remaining: n x 34, already zeroed for tiles that shouldn't be tried
    out = []
    for h, rem in zip(hands.tolist(), remaining.tolist()):
        base = shanten_t(tuple(h))
        u = 0
        for t in range(34):
            r = rem[t]
            if r <= 0:
                continue
            h[t] += 1
            if shanten_t(tuple(h)) < base:
                u += r
            h[t] -= 1
        out.append(u)
    return out

def shanten_batch(hands):
    return [shanten_t(tuple(h)) for h in hands.tolist()]
")
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# SECTION 2 - SEEDING

# receiving and setting the seed

# temporary
# seed_arg = 67

# start of AI code
seed_arg <- as.integer(this.path::progArgs()[1])
# end of AI code

set.seed(seed_arg)

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# SECTION 3 - EXTRACTING LOGS

# extract logs for simulation study

archive = "C:/Users/ishaa/Downloads/archive"
discards = "C:/Users/ishaa/Downloads/archive/discard_datasets"
md_round = "C:/Users/ishaa/Downloads/archive/log_round_meta.csv"
md_game = "C:/Users/ishaa/Downloads/archive/log_game_data.csv"
md_game_df = read_csv(md_game)

# start of AI code
csv_file <- file.path(md_round)
rds_file <- file.path(archive, "log_round_meta.rds")

# ---- round metadata: fread + validated cache ----
load_round_meta <- function(csv_file, rds_file) {
  info  <- file.info(csv_file)
  stamp <- list(size = info$size, mtime = as.numeric(info$mtime))
  
  if (file.exists(rds_file)) {
    cached <- tryCatch(readRDS(rds_file), error = function(e) NULL)
    if (is.list(cached) && identical(cached$stamp, stamp)) {
      return(cached$value)
    }
    message("Round metadata cache is stale or unreadable; rebuilding.")
  }
  
  dt <- fread(csv_file, colClasses = list(character = "log_id"))
  setkey(dt, log_id)
  
  # write to a temp file, then rename, so an interrupted save
  # can never leave a corrupt cache behind
  tmp <- paste0(rds_file, ".tmp")
  saveRDS(list(stamp = stamp, value = dt), tmp, compress = FALSE)
  file.rename(tmp, rds_file)
  dt
}

md_round_dt <- load_round_meta(csv_file, rds_file)
cat("Round metadata:", nrow(md_round_dt), "rows,",
    uniqueN(md_round_dt$log_id), "games\n")

# ---- npz file list: cached, with a quick sanity check ----
refresh_npz <- FALSE   # set TRUE after adding/removing .npz files

cache_file <- file.path(discards, "npz_files.rds")
npz_files <- NULL
if (!refresh_npz && file.exists(cache_file)) {
  npz_files <- tryCatch(readRDS(cache_file), error = function(e) NULL)
  # discard the cache if it's empty or points to files that no longer exist
  if (length(npz_files) == 0 ||
      !file.exists(npz_files[1]) ||
      !file.exists(npz_files[length(npz_files)])) {
    npz_files <- NULL
  }
}
if (is.null(npz_files)) {
  npz_files <- sort(list.files(
    path = discards,
    pattern = "\\.npz$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  ))
  saveRDS(npz_files, cache_file)
}
npz_ids <- tools::file_path_sans_ext(basename(npz_files))

# ---- coverage report ----
has_md <- npz_ids %in% md_round_dt$log_id
cat(length(npz_ids), "npz files;", sum(has_md), "have round metadata\n")

# ---- lookup used by the rest of the script ----
extract_metadata = function(game_id) {
  return (as.data.frame(md_round_dt[.(game_id), nomatch = NULL]))
}
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# SECTION 4 - EXTRACTING DATA

# note to self about each row's composition:
# 1 - round wind
# 2 - dealer
# 3 - POV player
# 4 - # of honba sticks
# 5 - # of riichi sticks
# 6 - # of tiles in live wall
# 7~10 - player scores, divided by 1k and rounded
# 11~14 - player riichi status
# 35~68 - dora
# 69~102 - POV player's hand
# next four rows - P0~P3, melds
# next four rows - P0~P3, discard pool (center of table)
# next four rows - P0~P3, discard pool + discards that got called
# 511 - POV player's discarded tile

# -----

# convert a single file's data into a non-sparse array

# start of AI code
extract_file_data = function(filename) {
  game <- np$load(filename)
  indptr  <- as.integer(game[["indptr"]])
  indices <- as.integer(game[["indices"]])
  values  <- as.numeric(game[["data"]])
  N <- length(indptr) - 1
  result <- matrix(0, nrow = N, ncol = 511)
  rows <- rep.int(seq_len(N), diff(indptr))
  result[cbind(rows, indices + 1L)] <- values
  result
}
# end of AI code

# splitting out rounds

# start of AI code
extract_rounds = function(filedata) {
  m <- as.matrix(filedata[, c(1, 2, 4), with = FALSE])
  changes <- which(rowSums(abs(diff(m))) > 0)
  c(0, changes, nrow(m))
}
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# SECTION 5 - ADDING RESPONSES AND PREDICTORS

# constructing Xs

# start of AI code
add_X1 = function(filedata) {
  hands <- as.matrix(filedata[, 69:102, with = FALSE])
  filedata[, X1 := (14 - rowSums(hands)) %/% 3]
}

add_X2 <- function(filedata) {
  tile_counts <- as.matrix(filedata[, 69:102, with = FALSE])
  storage.mode(tile_counts) <- "integer"
  
  filedata[, X2 := as.integer(unlist(py$shanten_batch(tile_counts)))]
  invisible(NULL)
}

add_X3 <- function(filedata) {
  n <- nrow(filedata)
  
  hands          <- as.matrix(filedata[, 69:102,  with = FALSE])
  storage.mode(hands) <- "integer"
  dora           <- as.matrix(filedata[, 35:68,   with = FALSE])
  storage.mode(dora) <- "integer"
  meld_blocks    <- as.matrix(filedata[, 103:238, with = FALSE])
  storage.mode(meld_blocks) <- "integer"
  discard_blocks <- as.matrix(filedata[, 239:374, with = FALSE])
  storage.mode(discard_blocks) <- "integer"
  discards       <- as.integer(filedata[[511]])
  n_melds        <- as.integer(filedata$X1)
  
  sum_blocks <- function(m) {
    return (m[, 1:34] + m[, 35:68] + m[, 69:102] + m[, 103:136])
  }
  visible <- dora + hands + sum_blocks(meld_blocks) + 
    sum_blocks(discard_blocks)
  
  # validation (vectorized)
  if (any(rowSums(hands) != 14L - 3L * n_melds)) {
    stop("Unexpected hand size.")
  }
  if (anyNA(discards) || any(discards < 0L | discards > 33L)) {
    stop("Invalid actual discard.")
  }
  didx <- discards + 1L
  pos <- cbind(seq_len(n), didx)
  if (any(hands[pos] < 1L)) {
    stop("Discarded tile absent from hand.")
  }
  
  # remove the discarded tile
  hands[pos] <- hands[pos] - 1L
  
  # relevance mask: tiles within 2 ranks of a held tile (same suit)
  # or held honors
  N <- matrix(0L, 34L, 34L)
  for (s in 0:2) {
    idx <- s * 9L + 1:9
    for (a in idx) for (b in idx) if (abs(a - b) <= 2L) N[a, b] <- 1L
  }
  for (h in 28:34) N[h, h] <- 1L
  relevant <- (hands %*% N) > 0L
  yaochuu <- c(1L, 9L, 10L, 18L, 19L, 27L, 28:34)
  no_meld <- n_melds == 0L
  relevant[no_meld, yaochuu] <- TRUE
  
  remaining <- 4L - visible
  remaining[!relevant | hands >= 4L | remaining < 0L] <- 0L
  storage.mode(remaining) <- "integer"
  
  filedata[, X3 := as.numeric(unlist(py$ukeire_batch(hands, remaining)))]
  invisible(NULL)
}

add_X4 = function(filedata) {
  d <- as.matrix(filedata[, 35:68, with = FALSE])
  h <- as.matrix(filedata[, 69:102, with = FALSE])
  filedata[, X4 := rowSums(d * h)]
}
# end of AI code

# constructing Ys

# start of AI code
add_Y1 = function(filedata, file_metadata, file_ends) {
  lens   <- diff(file_ends)
  winner <- rep(file_metadata[[5]][seq_along(lens)], times = lens)
  pov    <- filedata[[3]]
  y <- numeric(nrow(filedata))
  last <- file_ends[-1]                       # last row of each round
  w_last <- file_metadata[[5]][seq_along(lens)]
  y[last] <- ifelse(w_last != -1, as.numeric(pov[last] != w_last), 0)
  filedata[, Y1 := y]
}

add_Y2 = function(filedata, file_metadata, file_ends) {
  lens   <- diff(file_ends)
  winner <- rep(file_metadata[[5]][seq_along(lens)], times = lens)
  filedata[, Y2 := as.numeric(filedata[[3]] == winner)]
}
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# SECTION 6 - IMPLEMENTING MLE CALCULATION

# MLE calculator

# start of AI code
fit_model <- function(X, Y) {
  
  # Add intercept
  X <- cbind(1, as.matrix(X))
  
  # Map {0,1} into (0,1) w/ Smithson-Verkuilen adjustment
  n <- length(Y)
  Y_adj <- (Y * (n - 1) + 0.5) / n
  Z <- qlogis(Y_adj)
  
  # Fit linear regression
  fit <- lm.fit(X, Z)
  beta_hat <- fit$coefficients
  
  # Calculate MLE of variance
  residuals <- Z - X %*% beta_hat
  sigma2_hat <- sum(residuals^2) / nrow(X)
  
  return (list(
    beta = beta_hat,
    sigma2 = sigma2_hat,
    residuals = residuals
  ))
}
# end of AI code

compute_beta_hat = function(X, Y1, Y2) {
  fit_Y1 = fit_model(X, Y1)
  fit_Y2 = fit_model(X, Y2)
  beta_hat = unname(c(fit_Y1$beta, fit_Y2$beta))
  return (beta_hat)
}

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# SECTION 7 - IMPLEMENTING BOOTSTRAPPING

generate_file_from_id = function(game_id) {
  return (paste(discards, "/", substring(game_id, 1, 4), "/", 
                game_id, ".npz", sep = ""))
}

# generate files that contain at least one player of each rank

# start of AI code
# dans for every game in npz_ids (NA row if the game has no entry)
dan_mat <- as.matrix(md_game_df[match(npz_ids, md_game_df$log_id),
                                c("p0-dan", "p1-dan", "p2-dan", "p3-dan")])

has_md <- npz_ids %in% md_round_dt$log_id & !is.na(dan_mat[, 1])

eligible_pool <- function(rank) {
  allowed <- if (rank == -1) 16:20 else if (rank >= 19) c(19, 20) else rank
  hit <- matrix(dan_mat %in% allowed, nrow = nrow(dan_mat)) 
  which(has_md & rowSums(hit) > 0)
}
# end of AI code

# implement the bootstrapping algorithm!

# start of AI code
cache_dir <- file.path(archive, "processed_games")
dir.create(cache_dir, showWarnings = FALSE)

process_game <- function(game_id) {
  cache <- file.path(cache_dir, paste0(game_id, ".rds"))
  if (file.exists(cache)) return(readRDS(cache))
  
  md_idx <- match(game_id, md_game_df$log_id)
  game_metadata <- extract_metadata(game_id)
  if (is.na(md_idx) || nrow(game_metadata) == 0) return(NULL)
  
  g <- data.table(extract_file_data(generate_file_from_id(game_id)))
  game_rounds <- extract_rounds(g)
  if (nrow(game_metadata) < length(game_rounds) - 1) return(NULL)  # incomplete metadata
  
  add_X1(g)
  add_Y1(g, game_metadata, game_rounds)
  add_Y2(g, game_metadata, game_rounds)
  
  # attach each row's POV dan, keep only ranks the study uses
  dans <- unlist(md_game_df[md_idx, c("p0-dan", "p1-dan", "p2-dan", "p3-dan")])
  g[, dan := dans[g[[3]] + 1L]]
  g <- g[dan %in% 16:20]
  if (nrow(g) > 0) {
    add_X2(g); add_X3(g); add_X4(g)
  }
  out <- g[, .(dan, X1, X2, X3, X4, Y1, Y2)]
  
  # atomic write so parallel runs never read a half-written file
  tmp <- paste0(cache, ".", Sys.getpid(), ".tmp")
  saveRDS(out, tmp)
  file.rename(tmp, cache)
  out
}

bootstrap_data = function(bootstrap_size, rank) {
  pool   = eligible_pool(rank)
  choice = pool[sample.int(length(pool), bootstrap_size, replace = TRUE)]
  allowed_ranks = if (rank == -1) 16:20 else if (rank >= 19) c(19, 20) else rank

  parts <- lapply(npz_ids[choice], function(id) {
    g <- process_game(id)
    if (is.null(g)) return(NULL)
    g[dan %in% allowed_ranks]
  })
  d <- rbindlist(parts)
  if (nrow(d) == 0) return(list(X = NULL, Y1 = NULL, Y2 = NULL))

  list(X  = as.matrix(d[, .(X1, X2, X3, X4)]),
       Y1 = matrix(d$Y1, ncol = 1),
       Y2 = matrix(d$Y2, ncol = 1))
}

# OLD VERSION
# bootstrap_data = function(bootstrap_size, rank, verbose = FALSE) {
#   cat("running bootstrap:\nsize = ", bootstrap_size, 
#       "\nrank = ", rank, "\n", sep = "")
#   pool = eligible_pool(rank)
#   choice = pool[sample.int(length(pool), bootstrap_size, replace = TRUE)]
#   if (verbose) {
#     cat("last five choices = ", 
#         choice[(length(choice) - 4) : length(choice)],
#         "\n---\n")
#   }
#   X_list  = list()
#   Y1_list = list()
#   Y2_list = list()
#   
#   # rank 19/20 are grouped together (-1 means don't filter)
#   allowed_ranks = if (rank >= 19) c(19, 20) else rank
#   if (rank == -1) allowed_ranks = seq(16, 20)
#   
#   for (choice_idx in choice) {
#     game_id = npz_ids[choice_idx]
#     game_file = generate_file_from_id(game_id)
#     game_extract  = data.table(extract_file_data(game_file))
#     game_metadata = extract_metadata(game_id)
#     game_rounds   = extract_rounds(game_extract)
#     
#     if (verbose) {
#       cat("choice_idx = ", choice_idx, "\n")
#       cat("game_id = ", game_id, "\n")
#       cat("game_file = ", game_file, "\n")
#       cat("dim of game_extract = ", dim(game_extract), "\n")
#       cat("dim of game_metadata = ", dim(game_metadata), "\n")
#       cat("---\n")
#     }
#     
#     # cheap features and responses (need the full game)
#     add_X1(game_extract)
#     add_Y1(game_extract, game_metadata, game_rounds)
#     add_Y2(game_extract, game_metadata, game_rounds)
#     
#     # filter rows by rank
#     md_idx = match(game_id, md_game_df$log_id)
#     if (is.na(md_idx)) next
#     dans = unlist(md_game_df[md_idx, c("p0-dan", "p1-dan", "p2-dan", "p3-dan")])
#     ranked_players = which(dans %in% allowed_ranks) - 1L
#     game_extract = game_extract[game_extract[[3]] %in% ranked_players]
#     if (nrow(game_extract) == 0) next
#     
#     # expensive features, only on surviving rows
#     add_X2(game_extract)
#     add_X3(game_extract)
#     add_X4(game_extract)
#     
#     # collect this game's contribution
#     X_list[[length(X_list) + 1]] =
#       as.matrix(game_extract[, .(X1, X2, X3, X4)])
#     Y1_list[[length(Y1_list) + 1]] =
#       matrix(as.numeric(game_extract[["Y1"]]), ncol = 1)
#     Y2_list[[length(Y2_list) + 1]] =
#       matrix(as.numeric(game_extract[["Y2"]]), ncol = 1)
#   }
#   
#   return (list(
#     X  = do.call(rbind, X_list),    # K x 4
#     Y1 = do.call(rbind, Y1_list),   # K x 1
#     Y2 = do.call(rbind, Y2_list)    # K x 1
#   ))
# }
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# SECTION 8 - DRIVER CODE

bootstrap_size = 20

# appending to a file

append_vec_to_file = function(vec, file_path) {
  df <- as.data.frame(t(vec), stringsAsFactors = FALSE)
  if (!file.exists(file_path)) {
    write.csv(df, file_path, row.names = FALSE)
  } else {
    write.table(df, file_path, row.names = FALSE, col.names = FALSE, 
                append = TRUE, sep = ",")
  }
}

# if seed == 1, delete the five files
# start of AI code
output_files <- c(
  normal  = "final_params_v2_normal.csv",
  setNames(paste0("final_params_v2_rank_", 16:19, ".csv"),
           paste0("rank_", 16:19))
)
if (seed_arg == 1) {
  unlink(output_files)
}
# end of AI code

# normal

cat("no rank restriction\n")
data = bootstrap_data(bootstrap_size, -1)
while (is.null(data$X)) data = bootstrap_data(bootstrap_size, -1)
beta_hat = compute_beta_hat(data$X, data$Y1, data$Y2)
append_vec_to_file(beta_hat, output_files["normal"])

# grouped by rank

for (rank in seq(16, 19)) {
  cat("moving on to rank = ", rank, "\n", sep = "")
  rank_output_path = paste0("final_params_v2_rank_", rank, ".csv")
  data = bootstrap_data(bootstrap_size, rank)
  while (is.null(data$X)) data = bootstrap_data(bootstrap_size, rank)
  beta_hat = compute_beta_hat(data$X, data$Y1, data$Y2)
  append_vec_to_file(beta_hat, output_files[paste0("rank_", rank)])
}

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# AI ACKNOWLEDGEMENT

# The author of this document is Ishaan Gupta. 
# Artificial intelligence was used in the creation of this script to
# generate syntax as indicated in comments above/below the relevant code.
# ------------------------------------------------------------------------------