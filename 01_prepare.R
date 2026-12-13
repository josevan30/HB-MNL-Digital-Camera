# Stage 1: prepare data and the agreed within-ID/usage validation split.
# Matching IDs across usage files are provisionally treated as one person.

# hb_data was created by 00_data.R.
hb_predictors <- cscc_predictors
X_all <- as.matrix(hb_data[, hb_predictors, drop = FALSE])
stopifnot(qr(X_all)$rank == ncol(X_all))
stopifnot(max(abs(X_all[hb_data$none == 1, , drop = FALSE])) == 0)
hb_work <- hb_data[order(
  hb_data$respondent_id, hb_data$scenario, hb_data$task, hb_data$product
), ]
hb_ids <- unique(hb_work$respondent_id)
lgtdata <- lapply(hb_ids, function(id) {
  d <- hb_work[hb_work$respondent_id == id, , drop = FALSE]
  stopifnot(nrow(d) %% 3 == 0, all(d$product == rep(1:3, length.out = nrow(d))))
  choice_matrix <- matrix(d$choice, ncol = 3L, byrow = TRUE)
  stopifnot(all(rowSums(choice_matrix) == 1))
  list(
    y = as.integer(max.col(choice_matrix, ties.method = "first")),
    X = as.matrix(d[, hb_predictors, drop = FALSE])
  )
})
names(lgtdata) <- as.character(hb_ids)
set.seed(20261208)
hb_split <- lapply(seq_along(lgtdata), function(i) {
  d <- hb_work[hb_work$respondent_id == hb_ids[i], , drop = FALSE]
  screens <- d[seq(1L, nrow(d), by = 3L),
    c("respondent_id", "scenario", "task", "choice_set"), drop = FALSE]
  groups <- split(seq_len(nrow(screens)), screens$scenario, drop = TRUE)
  stopifnot(all(lengths(groups) == 10L))
  test <- sort(unlist(lapply(groups, function(idx) {
    idx[sample.int(length(idx), size = 2L)]
  }), use.names = FALSE))
  screens$sample <- "train"
  screens$sample[test] <- "test"
  list(
    train = setdiff(seq_len(nrow(screens)), test),
    test = test, manifest = screens
  )
})

cscc_subset_screens <- function(person, tasks) {
  rows <- as.vector(rbind(3 * tasks - 2, 3 * tasks - 1, 3 * tasks))
  list(y = person$y[tasks], X = person$X[rows, , drop = FALSE])
}
lgtdata_train <- lapply(seq_along(lgtdata), function(i) {
  cscc_subset_screens(lgtdata[[i]], hb_split[[i]]$train)
})
lgtdata_test <- lapply(seq_along(lgtdata), function(i) {
  cscc_subset_screens(lgtdata[[i]], hb_split[[i]]$test)
})
names(lgtdata_train) <- names(lgtdata)
names(lgtdata_test) <- names(lgtdata)
Data_hb_train <- list(p = 3L, lgtdata = lgtdata_train)
Data_hb_test <- list(p = 3L, lgtdata = lgtdata_test)
validation_split <- do.call(rbind, lapply(hb_split, function(x) x$manifest))

# Preserve an existing split if it is the same; stop if it differs.
split_file <- "CSCC_validation_split.csv"
if (file.exists(split_file)) {
  old_split <- read.csv(split_file, stringsAsFactors = FALSE)
  key <- function(d) paste(d$respondent_id, d$scenario, d$task, d$sample, sep = "|")
  if (!identical(key(old_split), key(validation_split))) {
    stop("The new split differs from the saved split. Review inputs before replacing it.")
  }
} else {
  write.csv(validation_split, split_file, row.names = FALSE)
}
saveRDS(list(
  predictors = hb_predictors, respondent_ids = names(lgtdata),
  training_data = Data_hb_train, validation_data = Data_hb_test,
  validation_split = validation_split,
  grouping_assumption = "Matching IDs across usage files identify the same person."
), "CSCC_HB_inputs.rds")
cat("\nPrepared inputs saved. No model has been estimated in this stage.\n")
print(table(validation_split$sample))
