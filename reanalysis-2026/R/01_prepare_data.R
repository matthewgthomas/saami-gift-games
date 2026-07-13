source(file.path("reanalysis-2026", "R", "common.R"))

wide_path <- file.path(repo_root, "data", "herders-gifts-wide.csv")
node_path <- file.path(repo_root, "data", "herders.csv")
gift_path <- file.path(repo_root, "data", "gifts.csv")

wide <- utils::read.csv(wide_path, check.names = FALSE)
nodes <- utils::read.csv(node_path, check.names = FALSE)
gifts <- utils::read.csv(gift_path, check.names = FALSE)

stopifnot(
  nrow(nodes) == 75L,
  nrow(gifts) == 71L,
  !anyDuplicated(nodes$id),
  !anyDuplicated(wide[c("Ego", "Alter")]),
  all(wide$Ego != wide$Alter),
  sum(wide$GiftGiven) == 71L,
  all(nodes$id %in% wide$Ego),
  all(nodes$id %in% wide$Alter)
)

eligible <- wide$Ego.Interviewed == 1L
dyads <- wide[eligible, ]
stopifnot(nrow(dyads) == 30L * 74L, length(unique(dyads$Ego)) == 30L)

dyads$Ego <- factor(dyads$Ego, levels = nodes$id)
dyads$Alter <- factor(dyads$Alter, levels = nodes$id)
dyads$duration <- 1L
dyads$RelatednessMissing <- as.integer(is.na(dyads$r))
dyads$r_legacy_zero <- ifelse(is.na(dyads$r), 0, dyads$r)
dyads$AgeDiffDecade <- dyads$AgeDiff / 10
dyads$Relatedness2SD <- scale_2sd(dyads$r_legacy_zero)
dyads$SameSiida2SD <- scale_2sd(dyads$SameSiida)
dyads$AlterHerd2SD <- scale_2sd(dyads$Alter.num.reindeer.z)
dyads$AlterSex <- factor(dyads$Alter.Sex)
dyads$EgoSex <- factor(dyads$Ego.Sex)

node_ids <- as.character(nodes$id)
nodes <- nodes[match(as.integer(node_ids), nodes$id), ]
nodes$node_id <- factor(nodes$id, levels = nodes$id)
nodes$Siida <- factor(nodes$SiidaName)
nodes$AgeDecadeCentered <- (nodes$Age - mean(nodes$Age, na.rm = TRUE)) / 10
nodes$Herd2SD <- scale_2sd(nodes$num.reindeer.z)
nodes$Sex <- factor(nodes$Sex)
nodes$Leader <- factor(nodes$leaderYN)

n <- nrow(nodes)
gift_matrix <- matrix(0L, n, n, dimnames = list(node_ids, node_ids))
relatedness_matrix <- matrix(0, n, n, dimnames = list(node_ids, node_ids))
same_siida_matrix <- matrix(0L, n, n, dimnames = list(node_ids, node_ids))

wide_i <- match(wide$Ego, nodes$id)
wide_j <- match(wide$Alter, nodes$id)
gift_matrix[cbind(wide_i, wide_j)] <- wide$GiftGiven
relatedness_matrix[cbind(wide_i, wide_j)] <- ifelse(is.na(wide$r), 0, wide$r)
same_siida_matrix[cbind(wide_i, wide_j)] <- wide$SameSiida

mask_matrix <- matrix(0L, n, n, dimnames = list(node_ids, node_ids))
mask_matrix[nodes$Interviewed != 1L, ] <- 1L
diag(mask_matrix) <- 1L
diag(gift_matrix) <- 0L
diag(relatedness_matrix) <- 0
diag(same_siida_matrix) <- 0L

stopifnot(
  sum(gift_matrix) == 71L,
  sum(mask_matrix == 0L) == nrow(dyads),
  all(mask_matrix[nodes$Interviewed != 1L, ] == 1L)
)

nodes$InDegree <- colSums(gift_matrix)
nodes$OutDegreeObserved <- rowSums(gift_matrix)

strand_input <- list(
  outcome = gift_matrix,
  mask = mask_matrix,
  relatedness_z = scale_1sd(relatedness_matrix),
  same_siida_z = scale_1sd(same_siida_matrix),
  blocks = data.frame(Siida = nodes$Siida, row.names = node_ids),
  node_ids = node_ids
)

saveRDS(strand_input, file.path(output_root, "data", "strand-input.rds"))
write_csv(dyads, file.path(output_root, "data", "observed-giver-dyads.csv"))
write_csv(nodes, file.path(output_root, "data", "node-analysis-data.csv"))

qa <- data.frame(
  check = c(
    "district_nodes", "interviewed_givers", "eligible_directed_dyads",
    "observed_gifts", "same_siida_gifts", "kin_gifts_r_gt_0",
    "masked_unobserved_or_diagonal_cells", "eligible_cells_in_strand_likelihood",
    "dyads_missing_age", "dyads_missing_either_herd_size"
  ),
  value = c(
    nrow(nodes), sum(nodes$Interviewed == 1L), nrow(dyads), sum(dyads$GiftGiven),
    sum(dyads$GiftGiven[dyads$SameSiida == 1L]),
    sum(dyads$GiftGiven[dyads$r > 0]),
    sum(mask_matrix == 1L), sum(mask_matrix == 0L),
    sum(is.na(dyads$AgeDiff)),
    sum(is.na(dyads$Ego.num.reindeer.z) | is.na(dyads$Alter.num.reindeer.z))
  )
)
write_csv(qa, file.path(output_root, "data", "data-qa.csv"))

message("Prepared data: ", nrow(dyads), " eligible dyads and ", sum(dyads$GiftGiven), " gifts.")
