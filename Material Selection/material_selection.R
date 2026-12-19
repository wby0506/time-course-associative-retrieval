#builds the stimuli of the experiment: 122 object-word triplets, each object re-paired
#with another object's word pair, 72 objects in 12 blocks of 6, study/test trials,
#practice pairs
#reads:  object_categories.csv, SUBTLEX-US.xlsx,
#        THINGSplus/category53_wide-format.tsv, block_search_result_12Blocks.rds;
#        word2vec Google News model in ~/gensim-data (downloaded on first run, ~1.6 GB)
#writes: output/: top_20_word_pairs_by_category.csv,
#        ranked_word_pairs_by_category.csv, globally_optimized_pair_review.csv,
#        globally_selected_pairs_final.csv, unrelated_word_pairs_after_globally_selected.csv,
#        super_categories.xlsx, study_test_trials_by_block_12Blocks.xlsx,
#        practice_word_pairs.csv; block_search_result_12Blocks.rds only if the search reruns
#run with this folder as the working directory: Rscript material_selection.R
#word2vec needs about 8 GB of memory. without the saved block search result, #10 reruns
#the search (about 20 minutes)

library(word2vec)
library(readxl)
library(dplyr)
library(tidyr)
library(readr)
library(SnowballC)
library(ompr)
library(ompr.roi)
library(ROI)
library(ROI.plugin.glpk)
#also used via pkg::fun: clue, writexl

#0. Paths ----
IN   <- "."      #inputs: this folder
OUT  <- "output" #outputs
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
W2V_PATH <- path.expand(
  "~/gensim-data/word2vec-google-news-300/GoogleNews-vectors-negative300.bin"
)

#1. Word2vec embeddings (Google News, 300d) ----
#download from gensim-data and unzip if the model isn't on disk yet
ensure_w2v_model <- function(path) {
  if (file.exists(path)) return(invisible(path))

  url <- paste0("https://github.com/piskvorky/gensim-data/releases/download/",
                "word2vec-google-news-300/word2vec-google-news-300.gz")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  gz <- file.path(dirname(path), "word2vec-google-news-300.gz")

  old <- options(timeout = 7200) #big file (~1.6 GB), allow up to 2 hours
  on.exit(options(old), add = TRUE)

  if (!file.exists(gz)) {
    message("Downloading word2vec model (~1.6 GB)...")
    tmp <- paste0(gz, ".part") #only rename once the download is complete
    download.file(url, destfile = tmp, mode = "wb")
    file.rename(tmp, gz)
  }

  message("Decompressing...")
  con_in  <- gzfile(gz, "rb");  on.exit(close(con_in),  add = TRUE)
  tmp_bin <- paste0(path, ".part")
  con_out <- file(tmp_bin, "wb")
  repeat { #unzip in 128 MB chunks
    chunk <- readBin(con_in, "raw", n = 128L * 1024L^2)
    if (length(chunk) == 0L) break
    writeBin(chunk, con_out)
  }
  close(con_out)
  file.rename(tmp_bin, path)
  invisible(path)
}

ensure_w2v_model(W2V_PATH)
w2v      <- read.word2vec(W2V_PATH, normalize = TRUE)
emb_norm <- as.matrix(w2v)
emb_norm <- emb_norm / sqrt(rowSums(emb_norm^2)) #unit-normalized rows
rm(w2v); invisible(gc())

#2. One query vector per object label ----
objects <- read_csv(file.path(IN, "object_categories.csv"))
original_labels <- unique(tolower(objects$object_label))

##2a. Swap labels with the wrong dominant sense ----
#some labels are dominated by an unrelated sense in word2vec (the modal "can",
#the adjective "key", financial "net", ...), so their neighbors are wrong.
#swap each for a word whose dominant sense is the intended object
LABEL_FIX <- c(
  can = "canister", key = "keys", log = "firewood", tie = "necktie",
  speaker = "loudspeaker", net = "nets", plate = "plates", pot = "saucepan",
  column = "pilaster", orange = "oranges", chair = "chairs", rock = "boulder",
  clock = "clocks", shell = "seashells", umbrella = "umbrellas",
  ring = "rings", mug = "mugs", comb = "combs"
)

#keep track of which label became which
label_map <- tibble(
  original_label = original_labels,
  object_label   = ifelse(original_labels %in% names(LABEL_FIX),
                          LABEL_FIX[original_labels], original_labels)
)
object_labels <- label_map$object_label

##2b. Sense anchors for labels that are still ambiguous ----
#some labels have no good unambiguous synonym, so their neighbors still lean
#toward the wrong sense (e.g. knife as a weapon, basket as in basketball).
#instead of swapping the word, we pull its vector toward the intended sense
#with a few context words (weighted centroid of the label + anchors).
#the label gets LABEL_WEIGHT, each anchor gets 1
#e.g.) 2 / (2 + 1 + 1 + 1) means the label carries 40% of the weight
SENSE_ANCHORS <- list(
  basket   = c("wicker", "container", "easter"),
  canister = c("tin", "container", "storage"),
  knife    = c("kitchen", "cutting", "utensil"),
  sponge   = c("kitchen", "dish", "scrub", "cleaning"),
  plates   = c("dish", "dinner", "ceramic"),
  razor    = c("shaving", "beard", "bathroom"),
  broom    = c("sweep", "floor", "cleaning")
)
LABEL_WEIGHT <- 2

#plain label vector if there are no anchors, weighted centroid otherwise
make_query_vector <- function(label, anchors = NULL, label_weight = LABEL_WEIGHT) {
  if (is.null(anchors)) return(emb_norm[label, ])
  words <- c(label, anchors)
  w     <- c(label_weight, rep(1, length(anchors)))
  v     <- colSums(emb_norm[words, , drop = FALSE] * w) / sum(w)
  v / sqrt(sum(v^2))
}

query_vectors <- t(vapply(object_labels,
                          function(l) make_query_vector(l, SENSE_ANCHORS[[l]]),
                          numeric(ncol(emb_norm))))
#at this point we have two matrices that everything below works from:
#emb_norm: one unit-length vector per word in the word2vec vocab (~3M, case-sensitive,
#phrases joined by "_"); this is where we look up candidate words and their vectors
#query_vectors: one unit-length vector per object (rows named by the swapped label);
#this stands for the object in every cosine below

#3. Candidate neighbors for each object ----

##3a. SUBTLEX-US frequency and part of speech ----
subtlex <- read_excel(file.path(IN, "SUBTLEX-US.xlsx"))

#lowercase word -> Zipf (collapse casing duplicates by max Zipf)
zipf_lookup <- subtlex |>
  transmute(word = tolower(Word), zipf = `Zipf-value`) |>
  group_by(word) |>
  summarise(zipf = max(zipf, na.rm = TRUE), .groups = "drop")

#lowercase word -> dominant PoS (keep the first row per word)
pos_lookup <- subtlex |>
  transmute(word = tolower(Word), pos = Dom_PoS_SUBTLEX) |>
  group_by(word) |>
  slice(1) |>
  ungroup()

##3b. Settings ----
#keep every neighbor at least this similar to the object (instead of a fixed top-N)
COS_THR <- 0.32
#zipf band for moderately/highly frequent everyday words
ZIPF_LO <- 3
ZIPF_HI <- 6
#neighbor length in letters
LEN_MIN <- 4
LEN_MAX <- 8

#size of the SUBTLEX word pool on its own (the number reported in the methods)
word_pool <- zipf_lookup |>
  inner_join(pos_lookup, by = "word") |>
  filter(zipf >= ZIPF_LO, zipf <= ZIPF_HI,
         pos == "Noun",
         nchar(word) >= LEN_MIN, nchar(word) <= LEN_MAX)
nrow(word_pool)

##3c. Cosine search ----
sims  <- emb_norm %*% t(query_vectors) #cosine of every word with every object
vocab <- rownames(emb_norm)

raw_neighbors <- lapply(seq_along(object_labels), function(j) {
  lab <- object_labels[j]
  col <- sims[, j]
  col[lab] <- -Inf #exclude the label itself
  idx <- which(col >= COS_THR)
  tibble(object_label = lab, neighbor = vocab[idx], cosine = col[idx])
}) |>
  bind_rows()

rm(sims)

##3d. Keep frequent nouns only ----
neighbors <- raw_neighbors |>
  mutate(
    zipf = zipf_lookup$zipf[match(tolower(neighbor), zipf_lookup$word)],
    pos  = pos_lookup$pos[match(tolower(neighbor), pos_lookup$word)]
  ) |>
  filter(zipf >= ZIPF_LO, zipf <= ZIPF_HI, pos == "Noun")

##3e. Clean up the neighbors ----
#1) merge case variants (Plane/plane, BIKE/bike -> one word)
#the lowercase form is its own token in word2vec, so recompute the cosine with
#the lowercase vector (that's the one used downstream) and keep the best copy
neighbors <- neighbors |>
  mutate(neighbor = tolower(neighbor)) |>
  filter(neighbor %in% vocab) |>
  mutate(cosine = rowSums(emb_norm[neighbor, , drop = FALSE] *
                            query_vectors[object_label, , drop = FALSE])) |>
  filter(cosine >= COS_THR) |>
  group_by(object_label, neighbor) |>
  slice_max(cosine, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(object_label, desc(cosine)) |>
  select(object_label, neighbor, cosine, zipf, pos)

#2) drop neighbors identical to their own label (shows up after lowercasing)
neighbors <- neighbors |> filter(neighbor != object_label)

#3) collapse regular singular/plural variants within each object
#reg_plurals(w): every regular plural spelling of w
#is_reg_plural(a, b): TRUE if a and b are a regular singular/plural pair
#(order doesn't matter; irregulars like foot/feet are not handled)
reg_plurals <- function(w) {
  c(paste0(w, "s"), paste0(w, "es"),
    if (grepl("[^aeiou]y$", w)) sub("y$",  "ies", w),   #party -> parties
    if (grepl("fe$", w))        sub("fe$", "ves", w),   #knife -> knives
    if (grepl("f$",  w))        sub("f$",  "ves", w))   #leaf  -> leaves
}
is_reg_plural <- function(a, b) {
  if (nchar(a) == nchar(b)) return(FALSE)
  s <- if (nchar(a) < nchar(b)) a else b   #shorter = singular
  l <- if (nchar(a) < nchar(b)) b else a   #longer  = candidate plural
  l %in% reg_plurals(s)
}

#cluster plural-related words (the label itself is included as a node):
#a cluster that contains the label (e.g. bird -> "birds") is dropped entirely,
#any other cluster (e.g. plane/planes) keeps its highest-cosine member
neighbors <- neighbors |>
  group_split(object_label) |>
  lapply(function(df_lab) {
    words <- c(df_lab$object_label[1], df_lab$neighbor)
    n     <- length(words)
    comp  <- seq_len(n)
    for (i in 1:(n - 1)) for (k in (i + 1):n)
      if (is_reg_plural(words[i], words[k])) comp[comp == comp[k]] <- comp[i]
    label_comp  <- comp[1]
    df_lab$comp <- comp[-1]
    df_lab |>
      filter(comp != label_comp) |>
      group_by(comp) |>
      slice_max(cosine, n = 1, with_ties = FALSE) |>
      ungroup() |>
      select(-comp)
  }) |>
  bind_rows()

#4) keep neighbors between LEN_MIN and LEN_MAX letters
neighbors <- neighbors |>
  filter(nchar(neighbor) >= LEN_MIN, nchar(neighbor) <= LEN_MAX)

##3f. How many candidates per object ----
candidate_counts <- tibble(object_label = object_labels) |>
  left_join(count(neighbors, object_label, name = "n_candidates"), by = "object_label") |>
  mutate(n_candidates = replace_na(n_candidates, 0L)) |>
  arrange(n_candidates)

candidate_counts |>
  summarise(
    min    = min(n_candidates),
    median = median(n_candidates),
    zero   = sum(n_candidates == 0),
    fewer_than_2  = sum(n_candidates < 2),
    fewer_than_5  = sum(n_candidates < 5),
    fewer_than_10 = sum(n_candidates < 10)
  )

candidate_counts #fewest: clocks 10, bowl 13, nets 14, loudspeaker 15, pen 16

#at this point neighbors has one row per object x candidate word (lowercase),
#with its cosine to the object's query vector, zipf and pos.
#the number of candidates varies a lot by object

#4. Word pairs within each object ----
#we want object - word pairs where
#- the object is strongly associated with word1 and word2
#- word1 and word2 are strongly associated with each other
#- word1 and word2 are associated with the object for similar reasons

##4a. Every unique pair of candidates ----
#word1 always comes before word2 in neighbors (i.e. has the higher cosine)
make_pairs <- function(df_lab) {
  if (nrow(df_lab) < 2L) return(NULL)
  lab   <- df_lab$object_label[1]
  words <- df_lab$neighbor
  W     <- emb_norm[words, , drop = FALSE]
  q     <- query_vectors[lab, ]

  label_sims <- as.numeric(W %*% q)
  word_sims  <- tcrossprod(W)

  idx <- which(upper.tri(word_sims), arr.ind = TRUE)
  i1  <- idx[, 1]
  i2  <- idx[, 2]

  #cosine between the object and the normalized centroid of the two words
  cen <- W[i1, , drop = FALSE] + W[i2, , drop = FALSE]
  cen <- cen / sqrt(rowSums(cen^2))

  tibble(
    object_label    = lab,
    word1           = words[i1],
    word2           = words[i2],
    label_cos1      = label_sims[i1],
    label_cos2      = label_sims[i2],
    pair_cosine     = word_sims[idx],
    centroid_cosine = as.numeric(cen %*% q),
    zipf1           = df_lab$zipf[i1],
    zipf2           = df_lab$zipf[i2]
  )
}

all_pairs <- neighbors |>
  group_split(object_label) |>
  lapply(make_pairs) |>
  bind_rows()

##4b. Ranking measures ----
all_pairs <- all_pairs |>
  mutate(
    #weaker of the two object-word associations
    label_floor = pmin(label_cos1, label_cos2),
    #weakest of all three links: cos(label, word1), cos(label, word2), cos(word1, word2)
    weakest_link = pmin(label_cos1, label_cos2, pair_cosine),
    #overall semantic cohesion
    triangle_mean = (label_cos1 + label_cos2 + pair_cosine) / 3,
    #difference in how strongly the two words relate to the object
    label_imbalance = abs(label_cos1 - label_cos2),
    #difference in word frequency
    zipf_imbalance = abs(zipf1 - zipf2)
  )

##4c. Top 20 pairs per object ----
#both words are already strongly associated with the object,
#so we rank by how strongly the two words are associated with each other
top_pairs <- all_pairs |>
  group_by(object_label) |>
  arrange(
    desc(pair_cosine),
    desc(triangle_mean), #if tie, rank by triangle mean
    desc(weakest_link),  #if tie, rank by the weakest of the 3 links
    label_imbalance,
    zipf_imbalance,
    .by_group = TRUE
  ) |>
  mutate(pair_rank = row_number()) |>
  slice_head(n = 20) |>
  ungroup()

write_csv(top_pairs, file.path(OUT, "top_20_word_pairs_by_category.csv"))

#at this point top_pairs has up to 20 ranked word pairs per object

#5. Screen out word-form overlap ----
#some pairs are related by spelling rather than meaning (door/doorway,
#novel/novelist, clothes/clothing), so we drop any pair where the label and a
#word, or the two words, share a root

##5a. Overlap helpers ----
normalize_word <- function(x) gsub("[^a-z]", "", tolower(x))

#longest shared beginning of two words, e.g. "novel" for novel/novelist
longest_common_prefix <- function(a, b) {
  a <- strsplit(a, "")[[1]]
  b <- strsplit(b, "")[[1]]
  n <- min(length(a), length(b))
  same <- a[seq_len(n)] == b[seq_len(n)]
  k <- if (all(same)) n else which(!same)[1] - 1L
  paste(a[seq_len(k)], collapse = "")
}

#endings that can follow a shared root (bowl-er / bowl-ing)
MORPH_ENDINGS <- c("", "s", "es", "ed", "d", "ing", "er", "ers", "or", "ors",
                   "ly", "ness", "ment", "al", "ic", "y", "ist")

has_morphological_root_overlap <- function(a, b, min_root_chars = 4L) {
  a <- normalize_word(a)
  b <- normalize_word(b)
  root <- longest_common_prefix(a, b)
  if (nchar(root) < min_root_chars) return(FALSE)
  substring(a, nchar(root) + 1L) %in% MORPH_ENDINGS &&
    substring(b, nchar(root) + 1L) %in% MORPH_ENDINGS
}

#TRUE if two words overlap in form in any of these ways
has_form_overlap <- function(a, b, min_chars = 4L) {
  a <- normalize_word(a)
  b <- normalize_word(b)

  #1. exact match
  if (identical(a, b)) return(TRUE)

  #2. regular singular/plural pair
  if (is_reg_plural(a, b)) return(TRUE)

  #3. one word is contained in the other
  shorter <- if (nchar(a) <= nchar(b)) a else b
  longer  <- if (nchar(a) <= nchar(b)) b else a
  if (nchar(shorter) >= min_chars && grepl(shorter, longer, fixed = TRUE)) return(TRUE)

  #4. same Snowball stem
  stem_a <- SnowballC::wordStem(a, language = "english")
  stem_b <- SnowballC::wordStem(b, language = "english")
  if (identical(stem_a, stem_b) && nchar(stem_a) >= min_chars) return(TRUE)

  #5. shared root followed by common endings
  has_morphological_root_overlap(a, b, min_root_chars = min_chars)
}

##5b. Drop overlapping pairs and re-rank ----
#rank by pair_cosine, for ties by the weaker object-word association
ranked_pairs <- top_pairs |>
  mutate(
    overlap_label_word1 = mapply(has_form_overlap, object_label, word1, USE.NAMES = FALSE),
    overlap_label_word2 = mapply(has_form_overlap, object_label, word2, USE.NAMES = FALSE),
    overlap_word1_word2 = mapply(has_form_overlap, word1, word2, USE.NAMES = FALSE)
  ) |>
  filter(!(overlap_label_word1 | overlap_label_word2 | overlap_word1_word2)) |>
  select(-starts_with("overlap_")) |>
  group_by(object_label) |>
  arrange(
    desc(pair_cosine),
    desc(label_floor),
    desc(triangle_mean),
    label_imbalance,
    zipf_imbalance,
    .by_group = TRUE
  ) |>
  mutate(final_rank = row_number()) |>
  ungroup()

##5c. Flag words that are another object's label ----
#e.g. jacket shows up for hat but is itself an object.
#these are only flagged here, not excluded
object_labels_norm <- normalize_word(object_labels)

ranked_pairs <- ranked_pairs |>
  mutate(
    word1_is_object_label = normalize_word(word1) %in% object_labels_norm,
    word2_is_object_label = normalize_word(word2) %in% object_labels_norm,
    contains_object_label = word1_is_object_label | word2_is_object_label
  )

write_csv(ranked_pairs, file.path(OUT, "ranked_word_pairs_by_category.csv"))

#at this point ranked_pairs has the pairs without form overlap, re-ranked
#within each object (final_rank), up to 20 per object

#6. Pick one pair per object (optimization) ----
#picking the top pair for each object on its own reuses many words across
#objects, so we choose all pairs at once: exactly one pair per object and no
#word in more than one pair, maximizing the total score

##6a. Candidate pairs and their score ----
#harmonic mean of pair_cosine and label_floor: a pair only scores high if the
#two words are close to each other AND both are close to the object
candidate_pairs <- ranked_pairs |>
  mutate(
    candidate_id = row_number(),
    word1_norm = normalize_word(word1),
    word2_norm = normalize_word(word2),
    pair_label_hmean = 2 * pair_cosine * label_floor / (pair_cosine + label_floor),
    selection_score = pair_label_hmean + 0.05 * triangle_mean - 0.02 * label_imbalance
  )

#which words appear in which candidate pair
pair_words <- candidate_pairs |>
  select(candidate_id, word1_norm, word2_norm) |>
  pivot_longer(c(word1_norm, word2_norm), values_to = "associate_norm") |>
  distinct(candidate_id, associate_norm)

nrow(candidate_pairs)                     #2352 candidate pairs
n_distinct(candidate_pairs$object_label)  #123 objects
n_distinct(pair_words$associate_norm)     #941 unique words

##6b. Solve ----
n_cand <- nrow(candidate_pairs)

mip <- MIPModel() |>
  add_variable(x[i], i = 1:n_cand, type = "binary") |>
  set_objective(sum_expr(candidate_pairs$selection_score[i] * x[i], i = 1:n_cand),
                sense = "max")

#exactly one pair per object
for (obj in unique(candidate_pairs$object_label)) {
  ids <- candidate_pairs$candidate_id[candidate_pairs$object_label == obj]
  mip <- add_constraint(mip, sum_expr(x[i], i = ids) == 1)
}

#each word used at most once
for (w in unique(pair_words$associate_norm)) {
  ids <- pair_words$candidate_id[pair_words$associate_norm == w]
  mip <- add_constraint(mip, sum_expr(x[i], i = ids) <= 1)
}

mip_result <- solve_model(mip, with_ROI(solver = "glpk", verbose = TRUE))

selected_ids <- get_solution(mip_result, x[i]) |>
  filter(value > 0.5) |>
  pull(i)

globally_selected_pairs <- candidate_pairs |>
  filter(candidate_id %in% selected_ids) |>
  arrange(object_label)


##6c. Review sheet ----
#flag pairs worth a closer look: the two words are much closer to each other
#than to the object, the object-word link is weak, or the pair comes from deep
#in the ranking
manual_review <- globally_selected_pairs |>
  mutate(
    label_mean          = (label_cos1 + label_cos2) / 2,
    pair_dominance      = pair_cosine - label_mean,
    low_label_floor     = label_floor < 0.42,
    high_pair_dominance = pair_dominance > 0.20,
    low_centroid        = centroid_cosine < 0.50,
    deep_candidate      = final_rank > 10,
    semantic_review_flag = low_label_floor | high_pair_dominance |
                           low_centroid | deep_candidate,
    semantic_decision = NA_character_,
    rejection_reason  = NA_character_,
    reviewer_notes    = NA_character_
  ) |>
  select(object_label, word1, word2, final_rank, pair_cosine, label_cos1,
         label_cos2, label_floor, centroid_cosine, pair_dominance,
         semantic_review_flag, semantic_decision, rejection_reason,
         reviewer_notes, everything()) |>
  arrange(desc(semantic_review_flag), desc(pair_dominance), desc(final_rank))

write_csv(manual_review, file.path(OUT, "globally_optimized_pair_review.csv"))

#at this point globally_selected_pairs has one pair per object with no word
#shared across objects; manual_review is the same table with review flags

#7. Manual revisions ----
#after going through the review sheet, these pairs needed a fix:
#--ladder: stairway, stairs (morphological associates)
#--mouse: mice, monkeys (mice is the plural of mouse)
#--motorcycle: bike, bicycle (same word)
#--bird: goose, geese (plural word)
#--knife: pistol, handgun (wrong sense for a kitchen knife)
#--window: hood, bonnet (not the window we show)
#--basket: jumper, pointer (basketball sense, but ours is a container)
#--balloon: meteor, comet (low label_floor)
#--keys: wallet, drawer (low pair_cosine)
#--truck: airplane, aircraft (low label_floor)
revise_objects <- c("ladder", "mouse", "motorcycle", "bird", "knife",
                    "window", "basket", "balloon", "keys", "truck")

##7a. Shortlist for the revised objects ----
#all other pairs stay as they are, and their words can't be reused
frozen_pairs <- globally_selected_pairs |>
  filter(!object_label %in% revise_objects)
reserved_words <- unique(c(frozen_pairs$word1_norm, frozen_pairs$word2_norm))

shortlist <- candidate_pairs |>
  filter(object_label %in% revise_objects,
         !word1_norm %in% reserved_words,
         !word2_norm %in% reserved_words)
nrow(shortlist) #104

##7b. Chosen replacements ----
#within the shortlist we took the pair with the highest harmonic mean, unless
#--the two words are morphological associates
#--a word is another object's label
#--the words reflect a use of the object other than the one shown
#  (e.g. knife with pistol, handgun)
#--a word is too technical or item-specific (e.g. science terms)
manual_choices <- tribble(
  ~object_label, ~word1,     ~word2,
  "basket",      "holly",    "fern",     #[121] best once other object labels and the basketball sense are out
  "bird",        "deer",     "moose",    #[215] best after goose/geese
  "knife",       "waiter",   "waitress", #[1223] the only option without a weapon sense
  "ladder",      "ledge",    "stairs",   #[1247] ledge/stairway was slightly higher, but stairs is closer in length to ledge
  "motorcycle",  "accident", "crash",    #[1414] best without another object label (e.g. bicycle)
  "mouse",       "rodent",   "critter",  #[1437] best without mice, science or computer terms
  "truck",       "cargo",    "freight",  #[2228] best without another object label
  "window",      "burglar",  "intruder"  #[2334] best without morphological associates (note wallet has thief/robber)
)
#balloon keeps meteor/comet from the optimization, still the best available
#keys is dropped, none of its options worked

manual_replacements <- shortlist |>
  semi_join(manual_choices, by = c("object_label", "word1", "word2"))

##7c. Final pairs ----
globally_selected_pairs_final <- globally_selected_pairs |>
  filter(!object_label %in% manual_replacements$object_label) |>
  bind_rows(manual_replacements) |>
  filter(object_label != "keys") |>
  arrange(object_label)

nrow(globally_selected_pairs_final) #122

write_csv(globally_selected_pairs_final,
          file.path(OUT, "globally_selected_pairs_final.csv"))

#at this point globally_selected_pairs_final has the 122 object-word triplets
#used in the experiment

#8. Re-pair each object with another object's word pair ----
#at study, each object is shown with two words that are unrelated to it but
#related to each other. so every object gets the word pair of another object,
#chosen so that objects and their new pairs are as unrelated as possible overall
triplets <- globally_selected_pairs_final

##8a. Cost of giving object A the pair of object B ----
#cosine between object A and the normalized centroid of B's two words
L_obj <- query_vectors[triplets$object_label, , drop = FALSE]
pair_centroid <- emb_norm[triplets$word1, , drop = FALSE] +
                 emb_norm[triplets$word2, , drop = FALSE]
pair_centroid <- pair_centroid / sqrt(rowSums(pair_centroid^2))
centroid_cost <- L_obj %*% t(pair_centroid)

#solve_LSAP needs costs >= 0, so shift [-1, 1] to [0, 2], and block every
#object from getting its own pair back (e.g. airplane with aircraft, plane)
cost <- centroid_cost + 1
diag(cost) <- max(cost) + 1e6

##8b. Assignment ----
#Hungarian algorithm: minimizes the total cosine over the whole assignment
assigned_idx <- as.integer(clue::solve_LSAP(cost))

unrelated_pairs <- tibble(
  object_label        = triplets$object_label,
  assigned_label      = triplets$object_label[assigned_idx], #whose pair it was
  unrelated_word1     = triplets$word1[assigned_idx],
  unrelated_word2     = triplets$word2[assigned_idx],
  centroid_cosine_new = centroid_cost[cbind(seq_along(assigned_idx), assigned_idx)],
  label_cos1_new      = as.numeric(rowSums(L_obj * emb_norm[unrelated_word1, , drop = FALSE])),
  label_cos2_new      = as.numeric(rowSums(L_obj * emb_norm[unrelated_word2, , drop = FALSE]))
)

write_csv(unrelated_pairs,
          file.path(OUT, "unrelated_word_pairs_after_globally_selected.csv"))

#at this point every object has the word pair of another object; the new
#object-pair cosines are around 0 (about -0.11 to 0.12)

#9. Conflict rules for the blocks ----
#design: 12 blocks, each with 6 objects. every object is shown twice (e.g.
#airplane1, airplane2), each time with one word of its new pair, so a block has
#12 study trials. 12 x 6 = 72 of the 122 objects are used (144 trials), 50 are not.
#within a block we don't want objects similar to each other, word pairs similar to
#each other, or an object similar to another object's words. two objects that
#would break any of these rules "conflict" and never go into the same block

##9a. Similarity thresholds ----
labs <- unrelated_pairs$object_label

L  <- query_vectors[labs, , drop = FALSE]                       #object vectors
W1 <- emb_norm[unrelated_pairs$unrelated_word1, , drop = FALSE] #new word1 vectors
W2 <- emb_norm[unrelated_pairs$unrelated_word2, , drop = FALSE] #new word2 vectors
C  <- W1 + W2
C  <- C / sqrt(rowSums(C^2))                                    #new word-pair centroids
rownames(C) <- rownames(W1) <- rownames(W2) <- labs

So  <- L %*% t(L) #object vs object
Scc <- C %*% t(C) #word pair vs word pair
diag(So)  <- 0
diag(Scc) <- 0

#the most similar 10% of the 7381 pairs can't share a block
BAN_FRAC <- 0.10
u  <- upper.tri(So)
tL <- quantile(So[u],  1 - BAN_FRAC) #0.310
tC <- quantile(Scc[u], 1 - BAN_FRAC) #0.339

#object vs another object's words. e.g. airplane with knife/cleaver and jar with
#airfield/airstrip pass both thresholds above, yet airplane sits next to airfield.
#participants read single words, so use each word rather than the centroid, and
#keep the worse of the two directions (a's label vs b's words, b's label vs a's)
Sxw     <- pmax(L %*% t(W1), L %*% t(W2))
Sxw_sym <- pmax(Sxw, t(Sxw))
diag(Sxw_sym) <- 0
#threshold: the weakest link any object has with its own original words
tX <- min(pmax(triplets$label_cos1, triplets$label_cos2)) #0.328

##9b. Higher-level categories from THINGSplus ----
#cosine only tells whether words show up in the same kind of text. e.g. deer/moose
#and mare/filly are all animals, but the two pairs are only 0.157 apart. so we also
#use the 53 higher-level categories of THINGSplus (Stoinski et al., 2023)
cat53 <- read.delim(file.path(IN, "THINGSplus", "category53_wide-format.tsv"),
                    check.names = FALSE)

#our labels that THINGS writes differently
things_id <- c(
  #plural here, singular in THINGS
  chairs = "chair", clocks = "clock", combs = "comb", mugs = "mug",
  nets = "net", oranges = "orange", plates = "plate", rings = "ring",
  sandals = "sandal", shoes = "shoe", umbrellas = "umbrella",
  #a different name or sense id in THINGS
  bicycle = "bike", necktie = "tie", saucepan = "pot",
  loudspeaker = "speaker", seashells = "shell2", pilaster = "column",
  bat = "bat2", mouse = "mouse1", chicken = "chicken2", camera = "camera1",
  phone = "cellphone"
)
things_row <- match(ifelse(labs %in% names(things_id), things_id[labs], labs),
                    cat53$uniqueID)

#category names of one cat53 row
cat53_cats <- function(j) names(cat53)[-(1:2)][as.logical(cat53[j, -(1:2)])]

#categories THINGSplus gives each of our objects
things_cats <- lapply(things_row, function(j) if (is.na(j)) character(0) else cat53_cats(j))
names(things_cats) <- labs

#all THINGS senses of a word, one category vector per sense
word_senses <- function(w) {
  i <- which(cat53$Word == w)
  if (length(i) == 0L) i <- which(cat53$Word == sub("s$", "", w))
  lapply(i, cat53_cats)
}
#categories of one word. if it has several senses, keep the ones that share a
#category with its partner word
word_cats <- function(w, partner) {
  s <- word_senses(w)
  if (length(s) == 0L) return(character(0))
  if (length(s) == 1L) return(s[[1]])
  p <- unlist(word_senses(partner))
  as.character(unique(unlist(s[vapply(s, function(v) any(v %in% p), logical(1))])))
}

#categories of both words of each original pair, and where they came from.
#a word with no category of its own borrows from its partner, and if the partner
#has none either, from the object the pair was made for
pair_cats <- lapply(seq_len(nrow(triplets)), function(i) {
  w1  <- triplets$word1[i]
  w2  <- triplets$word2[i]
  obj <- things_cats[[triplets$object_label[i]]]

  c1 <- word_cats(w1, w2)
  c2 <- word_cats(w2, w1)

  #record the source before filling the gaps, or every word would look like "own"
  s1 <- if (length(c1)) "own" else if (length(c2)) "partner" else
        if (length(obj)) "donor" else NA_character_
  s2 <- if (length(c2)) "own" else if (length(c1)) "partner" else
        if (length(obj)) "donor" else NA_character_

  if (!length(c1)) c1 <- if (length(c2)) c2 else obj
  if (!length(c2)) c2 <- c1

  list(cats = list(c1, c2), source = c(s1, s2))
})

#spread a list of category vectors over super_category1, 2, ... columns
cat_cols <- function(cs) {
  k <- max(lengths(cs))
  out <- lapply(seq_len(k), function(j)
    vapply(cs, function(v) if (length(v) >= j) v[j] else NA_character_, character(1)))
  names(out) <- paste0("super_category", seq_len(k))
  as.data.frame(out, stringsAsFactors = FALSE)
}

object_supercats <- cbind(object_label = labs, cat_cols(things_cats))

#one row per word
word_categories <- data.frame(
  word         = c(triplets$word1, triplets$word2),
  object_label = rep(triplets$object_label, 2),
  source       = c(vapply(pair_cats, function(p) p$source[1], character(1)),
                   vapply(pair_cats, function(p) p$source[2], character(1))),
  stringsAsFactors = FALSE
)
word_cs <- c(lapply(pair_cats, function(p) p$cats[[1]]),
             lapply(pair_cats, function(p) p$cats[[2]]))
o <- order(word_categories$object_label, word_categories$word)
word_categories <- cbind(word_categories[o, ], cat_cols(word_cs[o]))
rownames(word_categories) <- NULL

##9c. Fill in categories by hand ----
#replace the categories of the rows whose key is in labels
set_cats <- function(df, key, labels, cats) {
  cc <- grep("^super_category", names(df))
  i  <- which(df[[key]] %in% labels)
  df[i, cc] <- rep(c(cats, rep(NA_character_, length(cc) - length(cats))), each = length(i))
  df
}
#add categories on top of what a row already has
add_cats <- function(df, key, extra) {
  cc <- grep("^super_category", names(df))
  for (k in names(extra)) {
    cur <- as.character(na.omit(unlist(df[df[[key]] == k, cc])))
    df  <- set_cats(df, key, k, unique(c(cur, extra[[k]])))
  }
  df
}

#objects and words THINGSplus could not place (or placed wrongly)
m_object_cats <- list(
  "building material"     = c("brick", "boulder", "firewood"),
  "electronic device"     = c("camera", "clocks", "loudspeaker"),
  "part of building"      = c("door", "window", "gate", "fence"),
  "outdoor decoration"    = c("fountain", "pilaster"),
  "plant"                 = c("hay", "leaf"),
  "money"                 = "coin",
  "fishing equipment"     = "nets",
  "dinnerware"            = "plates",
  "sea animal"            = "seashells",
  "cleaning supply"       = "sponge",
  "personal hygiene item" = "towel",
  "clothing accessory"    = "umbrellas"
)
m_word_cats <- list(
  "building material"     = c("stones", "rocks", "lumber", "timber", "tile", "granite", "stone"),
  "part of building"      = c("door", "window", "house", "bedroom", "exterior", "interior",
                              "bathroom", "restroom", "patio", "porch", "stairs", "ledge"),
  "vehicle"               = c("driveway", "sidewalk"),
  "money"                 = c("nickels", "pennies"),
  "dinnerware"            = c("dinner", "supper"),
  "fishing equipment"     = c("traps", "bait"),
  "personal hygiene item" = "towels",
  "home decor"            = "blankets",
  "plant"                 = c("buds", "blossoms"),
  "celestial body"        = c("comet", "meteor"),
  "person"                = c("waiter", "waitress", "burglar", "intruder",
                              "thief", "robber", "catcher", "pitcher"),
  "electronic device"     = c("camera", "lens")
)
for (k in names(m_object_cats))
  object_supercats <- set_cats(object_supercats, "object_label", m_object_cats[[k]], k)
for (k in names(m_word_cats))
  word_categories  <- set_cats(word_categories, "word", m_word_cats[[k]], k)

#extra categories on top of THINGSplus
object_supercats <- add_cats(object_supercats, "object_label",
                             list(goggles = "clothing accessory",
                                  fork    = "kitchen tool"))
word_extra <- list(marble   = "building material",
                   fish     = "fishing equipment",
                   banister = "part of building",
                   stair    = "part of building",
                   goggles  = "clothing")
word_categories <- add_cats(word_categories, "word", word_extra)

#heap and pile get no category
cc_w <- grep("^super_category", names(word_categories))
word_categories[word_categories$word %in% c("heap", "pile"), cc_w] <- NA_character_
word_categories$source[word_categories$word %in% c("heap", "pile")] <- "manual"
word_categories$source[word_categories$word %in%
                         c(unlist(m_word_cats), names(word_extra))] <- "manual"

#all kinds of clothing also count as one coarse category, "wearable"
wearable_members <- c("clothing", "clothing accessory", "outerwear",
                      "women's clothing", "protective clothing",
                      "headwear", "footwear")

add_coarse_tag <- function(df, key, members, tag) {
  cc  <- grep("^super_category", names(df))
  hit <- which(apply(df[, cc], 1, function(r) any(na.omit(r) %in% members)))
  need <- max(rowSums(!is.na(df[hit, cc]))) + 1L
  while (length(cc) < need) { #add a column if there is no room for the tag
    df[[paste0("super_category", length(cc) + 1L)]] <- NA_character_
    cc <- grep("^super_category", names(df))
  }
  for (i in hit) {
    cur <- as.character(na.omit(unlist(df[i, cc])))
    if (!tag %in% cur) df <- set_cats(df, key, df[[key]][i], c(cur, tag))
  }
  df
}
object_supercats <- add_coarse_tag(object_supercats, "object_label",
                                   wearable_members, "wearable")
word_categories  <- add_coarse_tag(word_categories, "word",
                                   wearable_members, "wearable")

#anything still without a category, for the record
uncategorised <- rbind(
  data.frame(unit         = "object label",
             label        = object_supercats$object_label,
             object_label = object_supercats$object_label,
             stringsAsFactors = FALSE)[
               rowSums(!is.na(object_supercats[, -1])) == 0, ],
  data.frame(unit         = "word",
             label        = word_categories$word,
             object_label = word_categories$object_label,
             stringsAsFactors = FALSE)[
               rowSums(!is.na(word_categories[, -(1:3)])) == 0, ]
)
uncategorised[paste0("super_category", 1:3)] <- NA_character_
rownames(uncategorised) <- NULL

writexl::write_xlsx(
  list(objects       = object_supercats,
       words         = word_categories,
       uncategorised = uncategorised),
  file.path(OUT, "super_categories.xlsx")
)

##9d. CONFLICT matrix ----
#object x category and word pair x category membership
cc_o <- grep("^super_category", names(object_supercats))
cc_w <- grep("^super_category", names(word_categories))
all_cats <- sort(unique(c(
  as.character(na.omit(unlist(object_supercats[, cc_o]))),
  as.character(na.omit(unlist(word_categories[, cc_w]))))))

M <- matrix(0L, nrow = length(labs), ncol = length(all_cats),
            dimnames = list(labs, all_cats))
for (i in seq_along(labs))
  M[i, as.character(na.omit(unlist(object_supercats[i, cc_o])))] <- 1L

MW <- matrix(0L, nrow = nrow(triplets), ncol = length(all_cats),
             dimnames = list(triplets$object_label, all_cats))
for (i in seq_len(nrow(triplets))) {
  w <- which(word_categories$object_label == triplets$object_label[i])
  MW[i, as.character(na.omit(unlist(word_categories[w, cc_w])))] <- 1L
}

#categories of the new word pair each object is shown with
D <- MW[unrelated_pairs$assigned_label, ]
rownames(D) <- labs

#TRUE = the two share at least one category
SAME_SUPERCAT_O <- (M %*% t(M)) > 0 #object vs object
SAME_SUPERCAT_W <- (D %*% t(D)) > 0 #word pair vs word pair
X_cat <- (M %*% t(D)) > 0           #object vs another object's word pair
SAME_SUPERCAT_X <- X_cat | t(X_cat)
diag(SAME_SUPERCAT_O) <- diag(SAME_SUPERCAT_W) <- diag(SAME_SUPERCAT_X) <- FALSE

#CONFLICT[a, b] = TRUE means a and b can't share a block
CONFLICT <- (So > tL) | (Scc > tC) | (Sxw_sym > tX) |
  SAME_SUPERCAT_O | SAME_SUPERCAT_W | SAME_SUPERCAT_X
diag(CONFLICT) <- FALSE

#extra conflicts spotted by eye
manual_bans <- list(
  c(object = "couch", pair_owner = "umbrellas") #couch vs blankets/towels, 0.324
)
for (m in manual_bans) {
  d <- unrelated_pairs$object_label[unrelated_pairs$assigned_label == m[["pair_owner"]]]
  CONFLICT[m[["object"]], d] <- CONFLICT[d, m[["object"]]] <- TRUE
}

#at this point CONFLICT says which objects may share a block

#10. Assign objects to blocks ----
#goal: pick 72 objects and split them into 12 blocks of 6 so that, within each
#block, objects are spread apart, word pairs are spread apart, and objects are
#far from the other objects' word pairs. all three count equally.
#
#for 6 unit vectors, the sum of their 15 pairwise cosines is
#    (||sum of the 6 vectors||^2 - 6) / 2
#so making a block spread out = making that squared norm small. same for the
#word-pair centroids. for objects vs the other objects' pairs (6 x 6 - 6 = 30 cosines):
#    S_L . S_C - sum_i (L_i . C_i)
#where S_L and S_C are the sums of the object and centroid vectors.
#the three sit on different scales, so each is standardized against random blocks
#and the score of a block is z_object + z_word + z_cross (lower is better).
#the search minimizes the sum of the 12 block scores, using only legal blocks
#(no CONFLICT inside)

##10a. Baseline from random blocks ----
#draw 6 objects at random 20000 times
set.seed(7)
B  <- 20000
S6 <- replicate(B, sample(nrow(L), 6))

fL <- apply(S6, 2, function(i) sum(colSums(L[i, ])^2))
fC <- apply(S6, 2, function(i) sum(colSums(C[i, ])^2))
fX <- apply(S6, 2, function(i)
  sum(colSums(L[i, ]) * colSums(C[i, ])) - sum(L[i, ] * C[i, ]))

muL <- mean(fL); sdL <- sd(fL) #11.37, 1.07
muC <- mean(fC); sdC <- sd(fC) #11.64, 1.20
muX <- mean(fX); sdX <- sd(fX) #5.44, 0.78

#score of one block (lower = more spread out)
block_score <- function(i) {
  zL <- (sum(colSums(L[i, ])^2) - muL) / sdL
  zC <- (sum(colSums(C[i, ])^2) - muC) / sdC
  zX <- (sum(colSums(L[i, ]) * colSums(C[i, ])) - sum(L[i, ] * C[i, ]) - muX) / sdX
  zL + zC + zX
}

##10b. Starting blocks ----
#build one legal block of k objects from pool: start from a random object, then keep
#adding an object that conflicts with no one already in and keeps the block spread
#out. picking at random among the best few (not always the best) lets a retry try
#somewhere new. returns NULL if no object can be added
grow_block <- function(pool, k = 6, top = 3) {
  b <- sample(pool, 1)

  while (length(b) < k) {
    cand <- setdiff(pool, b)
    cand <- cand[!apply(CONFLICT[cand, b, drop = FALSE], 1, any)]
    if (length(cand) == 0) return(NULL)

    cost <- sapply(cand, function(x) block_score(c(b, x)))
    pick <- order(cost)[seq_len(min(top, length(cand)))]
    b    <- c(b, cand[if (length(pick) == 1L) pick else sample(pick, 1)])
  }

  b
}

#build all blocks one after another from what is left. a block that can't be
#completed is retried on its own, so the blocks already built are kept
grow_blocks <- function(n_blocks = 12, k = 6, max_try = 200) {
  pool   <- labs
  blocks <- vector("list", n_blocks)

  for (b in 1:n_blocks) {
    blk <- NULL
    for (attempt in 1:max_try) {
      blk <- grow_block(pool, k)
      if (!is.null(blk)) break
    }
    if (is.null(blk)) return(NULL) #nothing legal left in the pool
    blocks[[b]] <- blk
    pool <- setdiff(pool, blk)
  }

  blocks
}

##10c. Improving the blocks ----
#move 1: in one block, swap one of its objects for an unused object.
#returns the best legal improvement, or NULL
best_swap_in <- function(blk, unused) {
  base <- block_score(blk)
  best <- NULL
  best_gain <- 0

  for (out in blk) {
    kept <- setdiff(blk, out)
    for (inn in unused) {
      cand <- c(kept, inn)
      if (any(CONFLICT[cand, cand])) next
      gain <- block_score(cand) - base
      if (gain < best_gain) {
        best_gain <- gain
        best <- list(out = out, inn = inn, blk = cand, gain = gain)
      }
    }
  }
  best
}

#move 2: swap one object between two blocks.
#returns the best legal improvement, or NULL
best_swap_between <- function(blocks) {
  best <- NULL
  best_gain <- 0
  n <- length(blocks)

  for (i in 1:(n - 1)) for (j in (i + 1):n) {
    base <- block_score(blocks[[i]]) + block_score(blocks[[j]])

    for (x in blocks[[i]]) for (y in blocks[[j]]) {
      new_i <- c(setdiff(blocks[[i]], x), y)
      new_j <- c(setdiff(blocks[[j]], y), x)
      if (any(CONFLICT[new_i, new_i]) || any(CONFLICT[new_j, new_j])) next

      gain <- block_score(new_i) + block_score(new_j) - base
      if (gain < best_gain) {
        best_gain <- gain
        best <- list(i = i, j = j, new_i = new_i, new_j = new_j, gain = gain)
      }
    }
  }
  best
}

#keep taking the single best move of either kind until neither lowers the score
improve <- function(blocks, max_iter = 1000) {
  for (it in 1:max_iter) {
    unused <- setdiff(labs, unlist(blocks))

    mv_in   <- NULL
    mv_in_b <- NA
    for (b in seq_along(blocks)) {
      s <- best_swap_in(blocks[[b]], unused)
      if (!is.null(s) && (is.null(mv_in) || s$gain < mv_in$gain)) {
        mv_in   <- s
        mv_in_b <- b
      }
    }

    mv_between <- best_swap_between(blocks)

    if (is.null(mv_in) && is.null(mv_between)) break

    if (is.null(mv_between) || (!is.null(mv_in) && mv_in$gain <= mv_between$gain)) {
      blocks[[mv_in_b]] <- mv_in$blk
    } else {
      blocks[[mv_between$i]] <- mv_between$new_i
      blocks[[mv_between$j]] <- mv_between$new_j
    }
  }
  blocks
}

##10d. Search ----
#repeat n_restart times: build starting blocks, improve them, keep the best.
#most restarts find no legal starting point (the rules are strict), which is fine,
#we only need the best legal solution
search_blocks <- function(n_restart = 50, seed = 1, report_every = 10) {
  set.seed(seed)

  best       <- NULL
  best_score <- Inf
  history    <- data.frame(restart     = seq_len(n_restart),
                           start       = NA_real_,
                           final       = NA_real_,
                           best_so_far = NA_real_)

  for (r in seq_len(n_restart)) {
    b0 <- grow_blocks()
    if (is.null(b0)) next #no legal starting point this time
    b1 <- improve(b0)

    s0 <- sum(sapply(b0, block_score))
    s1 <- sum(sapply(b1, block_score))

    if (s1 < best_score) {
      best_score <- s1
      best       <- b1
    }

    history$start[r]       <- s0
    history$final[r]       <- s1
    history$best_so_far[r] <- best_score

    if (r %% report_every == 0) {
      cat(sprintf("restart %d/%d   best so far %.2f\n", r, n_restart, best_score))
      flush.console()
    }
  }

  list(blocks = best, score = best_score, history = history)
}

#the search takes about 20 minutes, so the saved result is read if it is there.
#without it the search reruns and gives the same blocks (seed 1)
res_path <- file.path(IN, "block_search_result_12Blocks.rds")
if (file.exists(res_path)) {
  res <- readRDS(res_path)
} else {
  res <- search_blocks(n_restart = 1000)
  saveRDS(res, file.path(OUT, "block_search_result_12Blocks.rds"))
}

#at this point res$blocks has the 12 blocks of 6 objects

#11. Study and test trials ----

##11a. Study trials ----
#each object becomes two items (e.g. airplane1, airplane2), one for each word of
#its new pair. the object-word cosine goes with the word on its row, the centroid
#cosine is for the whole pair and is copied to both rows
trial_items <- unrelated_pairs |>
  mutate(word_index = 1L) |>
  bind_rows(unrelated_pairs |> mutate(word_index = 2L)) |>
  mutate(
    object_item    = paste0(object_label, word_index),
    unrelated_word = if_else(word_index == 1L, unrelated_word1, unrelated_word2),
    label_cos      = if_else(word_index == 1L, label_cos1_new, label_cos2_new)
  ) |>
  select(object_item, unrelated_word, centroid_cosine_new, label_cos,
         object_label, word_index) |>
  arrange(object_label, word_index)

block_map <- data.frame(
  block        = rep(seq_along(res$blocks), lengths(res$blocks)),
  object_label = unlist(res$blocks),
  stringsAsFactors = FALSE
)

#every word belongs to the object it was originally chosen for
word_owner <- with(triplets, setNames(rep(object_label, 2), c(word1, word2)))

study_trials <- block_map |>
  left_join(trial_items, by = "object_label") |>
  arrange(block, object_label, word_index) |>
  mutate(word_owner_label = unname(word_owner[unrelated_word])) |>
  select(block, object_label, object_item, unrelated_word, word_owner_label,
         word_index, centroid_cosine_new, label_cos)

#shuffle the order within each block
set.seed(11)
study_trials <- study_trials |>
  group_by(block) |>
  slice_sample(prop = 1) |>
  mutate(trial = row_number()) |>
  ungroup() |>
  select(block, trial, object_label, object_item, unrelated_word,
         word_owner_label, word_index, centroid_cosine_new, label_cos)

##11b. Test trials ----
#each block has 12 test trials, 4 of each probe type:
#--intact: the object item with the word it was studied with
#--related: the object item with the other word of the same pair
#--unrelated: the object item with a word from a different pair in the block
#every object item and every word is tested once per block
make_test_trials <- function(study_trials, seed = 1, max_try = 10000) {
  set.seed(seed)
  n_each <- 4

  out <- lapply(sort(unique(study_trials$block)), function(k) {
    d <- study_trials[study_trials$block == k, ]

    #the other word of the same pair, for the related probes
    partner <- d$unrelated_word
    for (p in unique(d$word_owner_label)) {
      i <- which(d$word_owner_label == p)
      partner[i] <- rev(d$unrelated_word[i])
    }
    owner_of <- setNames(d$word_owner_label, d$unrelated_word)

    for (attempt in seq_len(max_try)) {
      type  <- sample(rep(c("intact", "related", "unrelated"), each = n_each))
      probe <- ifelse(type == "intact",  d$unrelated_word,
               ifelse(type == "related", partner, NA_character_))

      #an object with one intact and one related item would need the same word twice
      if (anyDuplicated(probe[!is.na(probe)])) next

      free <- setdiff(d$unrelated_word, probe[!is.na(probe)])
      u    <- which(is.na(probe))

      #hand the leftover words to the unrelated items, none from its own pair
      for (inner in 1:50) {
        cand <- sample(free)
        if (all(owner_of[cand] != d$word_owner_label[u])) {
          probe[u] <- cand
          break
        }
      }
      if (!anyNA(probe)) break
    }

    o <- sample(nrow(d)) #test order is independent of study order
    data.frame(block              = k,
               trial              = seq_len(nrow(d)),
               probe_type         = type[o],
               object_item        = d$object_item[o],
               probe_word         = probe[o],
               probe_word_owner   = unname(owner_of[probe[o]]),
               studied_word       = d$unrelated_word[o],
               studied_word_owner = d$word_owner_label[o],
               stringsAsFactors   = FALSE)
  })

  do.call(rbind, out)
}

test_trials <- make_test_trials(study_trials, seed = 161)

#both phases in one workbook, one sheet each
writexl::write_xlsx(
  list(study = study_trials,
       test  = test_trials),
  file.path(OUT, "study_test_trials_by_block_12Blocks.xlsx")
)

#12. Word pairs left for the practice trials ----
#whole pairs that were not used anywhere in the main study or test
used_words <- unique(tolower(c(study_trials$unrelated_word,
                               test_trials$probe_word, test_trials$studied_word)))

all_words <- unrelated_pairs |>
  transmute(word_owner_label = assigned_label,
            paired_object    = object_label, #the object this pair went to in the main design
            word1 = unrelated_word1, word2 = unrelated_word2) |>
  pivot_longer(c(word1, word2), names_to = "word_index", values_to = "word") |>
  mutate(word_index = as.integer(sub("word", "", word_index))) |>
  group_by(word_owner_label) |>
  mutate(partner = rev(word)) |> #the other word of the same pair
  ungroup() |>
  mutate(used_in_main = tolower(word) %in% used_words)

free_words <- all_words |>
  group_by(word_owner_label) |>
  filter(!any(used_in_main)) |>
  ungroup() |>
  arrange(word_owner_label, word_index) |>
  select(word_owner_label, word_index, word, partner)

write_csv(free_words, file.path(OUT, "practice_word_pairs.csv"))

#at this point study_trials and test_trials hold the main experiment, and
#free_words the 50 unused pairs available for practice
