# LEARNING COPY: 01_prepare.R
#
# THE PROJECT IDEA
# People chose between Camera 1, Camera 2, and "buy neither".
# Later, we want to learn their preferences and predict choices for new offers.
# File 00 combined the three usage datasets and prepared the input columns.
# This file organizes those records and sets some questions aside for testing.
# File 02 will estimate the preference coefficients. We do not estimate them here.
#
# WHAT WE ARE BUILDING HERE
# 1. One entry per respondent ID, containing their answers and the offers shown.
# 2. A plan saying which questions are for learning and which are for testing.
# 3. Separate training and test inputs, ready for the later files.
#
# HOW TO STUDY IT
# Run 00_data.R first in the SAME R session, so hb_data and cscc_predictors exist.
# Keep using the same working folder as file 00.
# Run each numbered section, including its preview, from top to bottom.
# Select complete statements, including the closing ")", "}", or "})".
# A line beginning with # is an explanation. R does not execute it.
# View(...) opens a table. if (interactive()) opens it in RStudio and skips it
# when the script is run in the background without an interactive viewer.
# Objects starting with preview01_ are only for looking at the intermediate work.
# The original analysis statements and object names below are preserved.
#
# Original line numbers in the headings refer to your attached 76-line file.
# This learning copy has more lines because explanations and previews were added.
#
# WORDS USED IN THIS FILE
# Respondent / ID: the person who answered the survey, identified by a number.
# Scenario / usage: Day Trip, Big Event, or Both Usages.
# Question / screen / choice set: one occasion showing three alternatives.
# Alternative / product: Camera 1, Camera 2, or "buy neither".
# Predictor: a numeric input column describing a camera feature or its price.
# Coefficient: the preference weight learned for an input later in file 02.
# Train: questions used later to learn those preference weights.
# Test / held out: questions kept out of that learning, for checking predictions.
# We already know their recorded answers; we reserve them for that later check.
#
# TWO IMPORTANT OBJECTS INSIDE EACH ID'S ENTRY
# y = the chosen alternative for each question: 1, 2, or 3.
# X = the inputs for ALL three alternatives in every question.
# Example: 30 questions give 30 answers in y and 90 rows in X.
# X has 22 columns here. These are product inputs, not fitted coefficients.
# The reference levels selected in file 00 still apply; we do not change them.
#
# SIMPLE R NOTATION
# <- stores a result under a name. $ selects a named part or column.
# [[i]] selects entry i inside a list. A list can hold several related objects.
# [rows, columns] selects rows and columns; an empty position keeps all of them.
# drop = FALSE keeps the result in table/matrix form after selecting columns.
# lapply(...) repeats a job for each entry and collects the results in a list.
# stopifnot(...) checks a rule: if it is true, R continues without printing a table.
# 3L, 10L, and similar numbers are whole numbers; the L does not change their value.
#

# 01. Choose and check the input columns (original lines 1-8) ----
# We continue from file 00; there is no need to read or combine the CSVs again.
# The grouping below ASSUMES that an ID repeated across usages is the same person.
# The code does not establish whether that assumption is true.
# Stage 1: prepare data and the agreed within-ID/usage validation split.
# Matching IDs across usage files are provisionally treated as one person.

# hb_data was created by 00_data.R.

# Copy the list of 22 input-column names prepared in file 00.
hb_predictors <- cscc_predictors

# Keep those columns from the combined data and turn them into a numeric matrix.
# A matrix is a rectangular table of values. X_all still has one row per alternative.
X_all <- as.matrix(hb_data[, hb_predictors, drop = FALSE])

# Check that the selected input columns do not contain an exact redundancy.
# In simple terms, none should be an exact combination of the other input columns.
# qr(...)$rank and ncol(...) compare the usable column count with the total count.
stopifnot(qr(X_all)$rank == ncol(X_all))

# Select the "buy neither" rows (none == 1) and check that all their inputs are zero.
# abs(...) ignores plus/minus signs; max(...) finds the largest absolute value.
# Zero inputs give "buy neither" its reference utility in the later model.
# They do NOT mean that nobody can choose "buy neither".
stopifnot(max(abs(X_all[hb_data$none == 1, , drop = FALSE])) == 0)


# LOOK 01: the first two questions' identifying columns and 22 actual input values.
# A 0/1 feature value describes an offer; it is not that person's preference weight.
# The identifying columns are added ONLY for this preview; X_all is unchanged.
preview01_input_values <- data.frame(
  hb_data[seq_len(min(6L, nrow(hb_data))),
    c("respondent_id", "scenario", "task", "product", "choice"), drop = FALSE],
  as.data.frame(X_all[seq_len(min(6L, nrow(X_all))), , drop = FALSE]),
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview01_input_values, title = "01 - Inputs, not coefficients")
}


# 02. Put the records in a consistent order (original lines 9-12) ----
# Sort by person, then usage, then original question number, then alternative.
# This places the three rows for each question together, in product order 1, 2, 3.
# It changes the row order, not the answers or the camera specifications.
hb_work <- hb_data[order(
  hb_data$respondent_id, hb_data$scenario, hb_data$task, hb_data$product
), ]

# unique(...) makes a list of IDs with each ID appearing only once.
hb_ids <- unique(hb_work$respondent_id)


# LOOK 02: the first nine sorted rows, showing how questions now stay together.
preview01_sorted_rows <- hb_work[seq_len(min(9L, nrow(hb_work))),
  c("respondent_id", "scenario", "task", "product", "choice", "choice_set"),
  drop = FALSE]
if (interactive()) {
  View(preview01_sorted_rows, title = "02 - Sorted survey rows")
}


# 03. Make one entry for each respondent ID (original lines 13-23) ----
# lapply repeats the following steps for every ID in hb_ids.
# Each resulting entry will have two parts: y (answers) and X (offer inputs).
lgtdata <- lapply(hb_ids, function(id) {

  # Take all rows for this ID, across whichever usages this ID appears in.
  d <- hb_work[hb_work$respondent_id == id, , drop = FALSE]

  # Check that the number of rows is divisible by 3 (%% gives the remainder).
  # Also check that product labels repeat 1, 2, 3, 1, 2, 3, and so on.
  stopifnot(nrow(d) %% 3 == 0, all(d$product == rep(1:3, length.out = nrow(d))))

  # Put the recorded 0/1 choice marks into three columns, one row per question.
  # Example: 0, 1, 0 means the person chose alternative 2 in that question.
  # byrow = TRUE fills each question's row before starting the next one.
  choice_matrix <- matrix(d$choice, ncol = 3L, byrow = TRUE)

  # Check that each question has exactly one selected alternative.
  stopifnot(all(rowSums(choice_matrix) == 1))

  # Store the answers and inputs together in this person's entry.
  list(

    # Find the position of the 1 in each row: 1 = Camera 1, 2 = Camera 2, 3 = neither.
    # The check above means there should be no tied choices to resolve.
    y = as.integer(max.col(choice_matrix, ties.method = "first")),

    # Keep the 22 input values for all three alternatives in every question.
    X = as.matrix(d[, hb_predictors, drop = FALSE])
  )
})

# Label each entry in lgtdata with its ID, so we can identify the person later.
# as.character(...) turns the ID into text suitable for an entry name.
names(lgtdata) <- as.character(hb_ids)


# LOOK 03a: one row per ID, with the size of their organized data.
# Some IDs appear in one usage (10 questions), some in two (20), some in three (30).
# Questions are counted from y; alternative rows are counted from X.
preview01_id_overview <- data.frame(
  respondent_id = names(lgtdata),
  questions = vapply(lgtdata, function(person) length(person$y), integer(1)),
  alternative_rows = vapply(lgtdata, function(person) nrow(person$X), integer(1)),
  row.names = NULL
)
if (interactive()) {
  View(preview01_id_overview, title = "03a - Questions per ID")
}

# Choose the first ID with 30 questions for the detailed examples below.
# If none has 30, use the first ID. This is only a display choice, not a random draw.
preview01_example_position <- which(preview01_id_overview$questions == 30L)[1]
if (is.na(preview01_example_position)) preview01_example_position <- 1L
preview01_example_id <- names(lgtdata)[preview01_example_position]
preview01_example_person <- lgtdata[[preview01_example_position]]
preview01_example_rows <- hb_work[
  as.character(hb_work$respondent_id) == preview01_example_id, , drop = FALSE]

# LOOK 03b: this example ID's answers, with usage and original question labels.
# question_order counts questions across this ID's organized usages.
# task keeps the original survey question number; these two columns differ.
# chosen_alternative: 1 = Camera 1, 2 = Camera 2, 3 = buy neither.
preview01_example_answers <- data.frame(
  question_order = seq_along(preview01_example_person$y),
  preview01_example_rows[seq(1L, nrow(preview01_example_rows), by = 3L),
    c("respondent_id", "scenario", "task", "choice_set"), drop = FALSE],
  chosen_alternative = preview01_example_person$y,
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview01_example_answers, title = "03b - Example ID's recorded answers")
}

# LOOK 03c: all the inputs in this ID's X, with identifying labels beside them.
# Three rows belong to one question. choice = 1 marks its actual selected row.
# For a 30-question ID this has 90 rows, but only 30 choices were made.
preview01_example_offers <- data.frame(
  question_order = rep(seq_along(preview01_example_person$y), each = 3L),
  preview01_example_rows[,
    c("respondent_id", "scenario", "task", "product", "choice"), drop = FALSE],
  as.data.frame(preview01_example_person$X),
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview01_example_offers, title = "03c - Example ID's offers and inputs")
}


# 04. Decide which questions are for training and testing (original lines 24-40) ----
# Keep 8 of each usage's 10 questions for training; reserve 2 for testing.
# This selects QUESTIONS for existing IDs, not a separate set of new people.
# set.seed fixes the starting point for the random selection, so the same ordered
# data and the same R random-number setup give the same split when run again.
# 20261208 is a chosen seed, not a question count or an estimation setting.
set.seed(20261208)

# Repeat the split for every ID. i is the position of that ID in our list.
hb_split <- lapply(seq_along(lgtdata), function(i) {

  # Retrieve this ID's already sorted survey rows.
  d <- hb_work[hb_work$respondent_id == hb_ids[i], , drop = FALSE]

  # Take rows 1, 4, 7, ... to get ONE set of identifying labels per question.
  # The three alternatives share these labels. Their input rows remain in lgtdata.
  # screens is just the name used here for the table of questions.
  screens <- d[seq(1L, nrow(d), by = 3L),
    c("respondent_id", "scenario", "task", "choice_set"), drop = FALSE]

  # Group this person's question positions by usage.
  # drop = TRUE leaves out usages that this ID did not answer.
  groups <- split(seq_len(nrow(screens)), screens$scenario, drop = TRUE)

  # Check that each usage actually present for this ID contains 10 questions.
  # It does not require every ID to appear in all three usages.
  stopifnot(all(lengths(groups) == 10L))

  # In each usage, randomly pick two positions for testing.
  # unlist combines the selected positions; sort puts them back in question order.
  test <- sort(unlist(lapply(groups, function(idx) {

    # size = 2L means two different questions, selected without replacement.
    idx[sample.int(length(idx), size = 2L)]
  }), use.names = FALSE))

  # Start by marking all questions "train".
  screens$sample <- "train"

  # Change the selected questions' labels to "test".
  screens$sample[test] <- "test"

  # Store the two sets of positions and the table recording their labels.
  # Positions refer to this ID's organized question sequence, not original task IDs.
  list(

    # setdiff keeps every question position except those selected for testing.
    train = setdiff(seq_len(nrow(screens)), test),

    # manifest is the table showing the ID, usage, original task, and train/test label.
    test = test, manifest = screens
  )
})


# LOOK 04: the same example ID, now with a train/test label for each question.
# For a 30-question ID, each of its three usages has 8 train and 2 test questions.
# This shows the PLAN; section 06 will copy the selected answers and input rows.
preview01_example_split <- data.frame(
  question_order = seq_len(nrow(hb_split[[preview01_example_position]]$manifest)),
  hb_split[[preview01_example_position]]$manifest,
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview01_example_split, title = "04 - Example ID's train and test plan")
}



# 05. Define how to copy selected questions (original lines 42-45) ----
# This small function is a reusable instruction; it runs when called in section 06.
# person means one entry from lgtdata, containing that ID's y and X.
# tasks means the organized question POSITIONS we want to keep.
cscc_subset_screens <- function(person, tasks) {

  # Question t occupies X rows 3*t-2, 3*t-1, and 3*t.
  # For example, questions 2 and 5 need rows 4, 5, 6, 13, 14, and 15.
  # rbind puts the three row numbers together; as.vector lists them question by question.
  rows <- as.vector(rbind(3 * tasks - 2, 3 * tasks - 1, 3 * tasks))

  # Keep the selected answers AND the matching three alternative rows per question.
  list(y = person$y[tasks], X = person$X[rows, , drop = FALSE])
}

# 06. Actually create the training and test lists (original lines 46-53) ----
# Call the function above for each ID, using that ID's training positions.
lgtdata_train <- lapply(seq_along(lgtdata), function(i) {
  cscc_subset_screens(lgtdata[[i]], hb_split[[i]]$train)
})

# Do the same for the reserved test positions.
# The test answers remain here so file 04 can compare predictions with real choices.
# File 02 learns from Data_hb_train, which will contain only the training questions.
lgtdata_test <- lapply(seq_along(lgtdata), function(i) {
  cscc_subset_screens(lgtdata[[i]], hb_split[[i]]$test)
})

# Give the new training and test entries the same ID labels as the complete list.
names(lgtdata_train) <- names(lgtdata)
names(lgtdata_test) <- names(lgtdata)


# LOOK 06a: the example ID's ACTUAL extracted training inputs.
# question_order keeps the position in that person's complete question sequence.
# The labels come from the split table; input values come from lgtdata_train.
# recorded_choice = 1 identifies the chosen row; it does not predict a choice.
# For 30 original questions, this contains 24 training questions and 72 input rows.
preview01_train_person <- lgtdata_train[[preview01_example_position]]
preview01_train_inputs <- data.frame(
  question_order = rep(hb_split[[preview01_example_position]]$train, each = 3L),
  preview01_example_rows[
    as.vector(rbind(3L * hb_split[[preview01_example_position]]$train - 2L,
                   3L * hb_split[[preview01_example_position]]$train - 1L,
                   3L * hb_split[[preview01_example_position]]$train)),
    c("respondent_id", "scenario", "task", "product"), drop = FALSE],
  recorded_choice = as.integer(
    rep(1:3, times = length(preview01_train_person$y)) ==
      rep(preview01_train_person$y, each = 3L)),
  as.data.frame(preview01_train_person$X),
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview01_train_inputs, title = "06a - Example ID's training inputs")
}

# LOOK 06b: the same ID's ACTUAL extracted test inputs.
# For 30 original questions, this contains 6 test questions and 18 input rows.
# These questions did not go into this ID's training inputs above.
preview01_test_person <- lgtdata_test[[preview01_example_position]]
preview01_test_inputs <- data.frame(
  question_order = rep(hb_split[[preview01_example_position]]$test, each = 3L),
  preview01_example_rows[
    as.vector(rbind(3L * hb_split[[preview01_example_position]]$test - 2L,
                   3L * hb_split[[preview01_example_position]]$test - 1L,
                   3L * hb_split[[preview01_example_position]]$test)),
    c("respondent_id", "scenario", "task", "product"), drop = FALSE],
  recorded_choice = as.integer(
    rep(1:3, times = length(preview01_test_person$y)) ==
      rep(preview01_test_person$y, each = 3L)),
  as.data.frame(preview01_test_person$X),
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview01_test_inputs, title = "06b - Example ID's reserved test inputs")
}


# 07. Put the lists into the format the model expects (original lines 54-55) ----
# Each object contains p and lgtdata. The later estimation code expects these names.
# p = 3 means THREE ALTERNATIVES per question, including "buy neither".
# It is not the number of predictors: X still has 22 input columns.
Data_hb_train <- list(p = 3L, lgtdata = lgtdata_train)
Data_hb_test <- list(p = 3L, lgtdata = lgtdata_test)


# LOOK 07: the sizes of the complete training and test inputs across all IDs.
# Both include the same people, but different questions for each person.
# input_columns counts predictors; alternatives_per_question is the separate p value.
preview01_input_sizes <- data.frame(
  sample = c("train", "test"),
  respondent_ids = c(length(lgtdata_train), length(lgtdata_test)),
  questions = c(
    sum(vapply(lgtdata_train, function(person) length(person$y), integer(1))),
    sum(vapply(lgtdata_test, function(person) length(person$y), integer(1)))
  ),
  alternative_rows = c(
    sum(vapply(lgtdata_train, function(person) nrow(person$X), integer(1))),
    sum(vapply(lgtdata_test, function(person) nrow(person$X), integer(1)))
  ),
  input_columns = length(hb_predictors),
  alternatives_per_question = c(Data_hb_train$p, Data_hb_test$p)
)
if (interactive()) {
  View(preview01_input_sizes, title = "07 - Training and test input sizes")
}


# 08. Combine everyone's question-assignment tables (original line 56) ----
# x$manifest takes one ID's labels from hb_split.
# do.call(rbind, ...) stacks all those tables into one table called validation_split.
# One row here is one question, not one alternative.
validation_split <- do.call(rbind, lapply(hb_split, function(x) x$manifest))


# LOOK 08: the full split table, with one row per question across all IDs.
# Read respondent_id, scenario, and task together to identify a question.
# sample says whether it was assigned to training or testing.
if (interactive()) {
  View(validation_split, title = "08 - All questions and their train or test labels")
}



# 09. Save the split, or check an existing copy (original lines 58-68) ----
# This keeps later runs tied to the same training/test questions.
# The CSV is a record of the split; it does not contain estimated preferences.
# Preserve an existing split if it is the same; stop if it differs.

# This filename is relative to the current working folder, just like the CSVs in 00.
split_file <- "CSCC_validation_split.csv"

# If the split file is already there, read it and compare it with today's split.
if (file.exists(split_file)) {
  old_split <- read.csv(split_file, stringsAsFactors = FALSE)

  # Make one comparison label per question by joining ID, usage, task, and sample.
  # sample here means the text "train" or "test". It is not a new random selection.
  key <- function(d) paste(d$respondent_id, d$scenario, d$task, d$sample, sep = "|")

  # identical checks that the saved and current labels match in the same row order.
  if (!identical(key(old_split), key(validation_split))) {

    # Stop if they differ, leaving the saved CSV unchanged for you to review.
    stop("The new split differs from the saved split. Review inputs before replacing it.")
  }

# If no split file exists yet, create it.
} else {

  # row.names = FALSE avoids adding a separate row-number column to the CSV.
  write.csv(validation_split, split_file, row.names = FALSE)
}

# 10. Save the prepared inputs for later use (original lines 69-74) ----
# saveRDS saves R objects together in one file, keeping their lists and matrices.
# This saves PREPARED DATA, not a fitted model or preference coefficients.
# After a successful split check, this RDS is written with the current inputs.
saveRDS(list(

  # Include the 22 input names and the respondent IDs.
  predictors = hb_predictors, respondent_ids = names(lgtdata),

  # Include the separate training and test inputs.
  training_data = Data_hb_train, validation_data = Data_hb_test,

  # Include the combined table saying which questions went into each set.
  validation_split = validation_split,

  # Record the same-ID grouping assumption so it travels with the saved data.
  grouping_assumption = "Matching IDs across usage files identify the same person."
), "CSCC_HB_inputs.rds")

# 11. Print a completion message and question counts (original lines 75-76) ----
# cat prints text. table counts how many questions have each sample label.
# These totals count QUESTIONS. Each question still has three alternative rows.
# With your current three CSVs: train = 10,928 questions; test = 2,732 questions.
# Next, file 02 uses the training data to estimate preferences.
cat("\nPrepared inputs saved. No model has been estimated in this stage.\n")
print(table(validation_split$sample))
