# LEARNING COPY: 04_validation.R
#
# WHERE WE ARE IN THE PROJECT
# File 00 combined the camera data. File 01 separated training and test questions.
# File 02 learned preference weights from the TRAINING questions.
# File 03 summarized those weights and checked the sampling.
# THIS FILE uses the fitted weights to predict the reserved TEST questions,
# then compares those predictions with the answers actually recorded in the survey.
# It does not estimate preference weights again.
#
# WHAT DOES "HELD OUT" MEAN?
# These are the questions set aside in file 01, before estimating the model.
# We know their survey answers, but file 02 did not use those answers to learn weights.
# We now use them to check how well the model predicts other questions for the same IDs.
# Example: an ID with 30 original questions has 24 training questions and 6 test questions.
# This check concerns people already represented in training, not a new group of people.
# We still assume that matching IDs across usages are the same person, and that
# each ID has the same preferences across their available usages in this pooled model.
#
# WHAT WE ARE BUILDING HERE
# 1. Three choice probabilities for each test question: Camera 1, Camera 2, buy neither.
# 2. A table showing those probabilities beside the actual recorded choice.
# 3. Scores comparing the predictions with simple benchmark rules.
# 4. Separate scores by usage and a check of how similar the runs' predictions are.
#
# THE MAIN CALCULATION
# Camera input values X, from file 01, describe the three alternatives shown.
# A coefficient draw, from file 02, supplies a possible set of preference weights.
# Multiply each input by its weight, then add: this gives an alternative's utility score.
# Convert the three utility scores into three choice probabilities that add to 1.
# Repeat using 500 selected draws from each run, and average the PROBABILITIES.
# This uses stored fitted draws. It is not 500 new estimation steps.
# All three runs get equal weight when combining their average probabilities.
#
# A utility is a model score, not a probability, a price, or a percentage.
# A probability such as 0.60 means 60% for that alternative IN THAT QUESTION.
# The three probabilities sum to 1, meaning 100% across the available alternatives.
# Camera 1 / Camera 2 identify the alternatives shown in each question; their specs
# can differ between questions. The probabilities concern those specific offers.
# These are predictions for the original test offers. Product-editing applications
# can later apply the same prediction idea to different offers.
#
# SIMPLE BENCHMARKS USED HERE
# Uniform baseline: give all three alternatives probability 1/3 in every test question.
# Training-frequency baseline: use how often alternatives 1, 2, and 3 were chosen in
# ALL training answers, and give every test question that same probability vector.
# These baseline rules provide comparisons for the HB model's predictions.
# The feature reference levels selected in file 00 still apply inside X.
#
# HOW TO READ THE SCORES
# screens: number of test questions being scored, not the number of people.
# accuracy_percent: how often the top-probability prediction matches the recorded choice.
# When top probabilities tie exactly, the score gives expected credit for choosing
# randomly among the tied alternatives. It calculates that credit without making a random draw.
# mean_log_loss: penalizes assigning a small probability to the actual choice; lower is better.
# multiclass_brier: compares all three probabilities with the actual 0/1 choice marks;
# lower is better. This script uses the sum over three alternatives, giving a 0-to-2 scale.
# Accuracy is better when higher; log loss and Brier score are better when lower.
# Agreement between runs asks whether predictions are similar; actual-choice scores
# ask how well predictions match the survey. These are different questions.
#
# HOW TO STUDY IT
# Run files 00, 01, 02, and 03 first in the SAME R session and working folder.
# Work through the numbered sections in order, including their LOOK previews.
# Run complete statements, including the closing ) or }.
# Section 03 contains a loop inside lapply; run that whole statement together.
# Section 04 contains nested for loops; run that whole section together.
# A # line is an explanation. View(...) opens an actual table in RStudio.
# if (interactive()) skips that display during background runs.
# Objects starting with preview04_ are for looking at intermediate work only.
# They do not change the original fitted models, predictions, scores, or saved CSVs.
# The single-question walkthrough reads your actual inputs and fitted weights;
# its numerical values appear when YOU run the file, and are not invented here.
#
# Original line numbers in the headings refer to your attached 182-line file.
# This copy is longer because of the added explanations and table previews.
#
# SIMPLE R NOTATION
# <- stores a result. $ selects a named part. [[i]] selects list entry i.
# [rows, columns] selects rows/columns; a blank position keeps all entries there.
# %*% multiplies matrices: here it calculates input-times-weight sums.
# rowMeans(...) averages across columns separately for each row.
# apply(..., directions, job) applies a job while keeping the stated directions.
# cbind(...) puts columns side by side; rbind(...) stacks rows.
# stopifnot(...) checks a rule and stops if it fails.
# drop = FALSE keeps selected results in table/matrix form.
#
# References for the prediction formula and scoring definitions:
# https://eml.berkeley.edu/books/choice2nd/Ch06_p134-150.pdf
# https://scikit-learn.org/stable/modules/model_evaluation.html#log-loss
# https://scikit-learn.org/stable/modules/generated/sklearn.metrics.brier_score_loss.html
# These are explanations of the methods; the calculations below use your original R code.
#
# Stage 04: predict held-out choices using the fitted runs from stage 02.
# The training/test split was created in stage 01.
# This assesses new questions for IDs represented in training, not new people.
# Matching-ID linkage and constant preferences across contexts are assumptions.


# 01. Retrieve the prepared inputs and check their order (original lines 1-16) ----
# Take the per-ID training list prepared in file 01.
train_data <- Data_hb_train$lgtdata

# Take the separate per-ID list of reserved test questions.
test_data <- Data_hb_test$lgtdata

# Read the ID labels in the training-list order.
respondent_ids <- names(train_data)

# Count the IDs: currently 516.
n_ids <- length(train_data)

# Count the input columns: currently 22.
n_predictors <- length(hb_predictors)

# Count the fitted runs: currently three. Each is also called a chain.
n_chains <- length(hb_runs)

# Check for three alternatives per question, at least two fitted runs,
# the right number of ID labels, and exactly matching train/test ID order.
# Matching order matters: a person's fitted weights must be paired with THEIR inputs.
if (Data_hb_train$p != 3 || Data_hb_test$p != 3 || n_chains < 2L ||
    length(respondent_ids) != n_ids ||
    !identical(names(test_data), respondent_ids)) {
  stop("Check the alternative count and matching train/test respondent order.")
}


# LOOK 01: the sizes of the supplied training and test data.
# Both include the same IDs, with different questions reserved for training/testing.
preview04_setup <- data.frame(
  respondent_ids = n_ids,
  input_columns = n_predictors,
  fitted_runs = n_chains,
  training_questions = sum(vapply(train_data, function(person) length(person$y), integer(1))),
  test_questions = sum(vapply(test_data, function(person) length(person$y), integer(1))),
  test_alternative_rows = sum(vapply(test_data, function(person) nrow(person$X), integer(1)))
)
if (interactive()) {
  View(preview04_setup, title = "01 - Training and reserved test question counts")
}



# 02. Select stored draws to use for prediction (original lines 18-29) ----
# Start with the same later portion selected in file 03.
# Retain the same later portion of the runs used for diagnostics.

# Leave out the initial 6,000 sampling steps when choosing prediction draws.
initial_cutoff <- 6000L

# Use up to 500 of the later stored draws from EACH run to reduce prediction work.
# This is a chosen computation setting. All other fitted draws stay in hb_runs.
prediction_draws_per_chain <- 500L

# Read the number of stored coefficient draws from run 1: currently 4,000.
n_stored <- dim(hb_runs[[1]]$betadraw)[3]

# Translate stored positions 1, 2, 3, ... into sampling steps 5, 10, 15, ... .
stored_iterations <- seq_len(n_stored) * hb_main_settings$keep

# Keep stored positions after step 6,000: currently positions 1,201 through 4,000.
# That gives 2,800 candidate draws per run.
retained_index <- which(stored_iterations > initial_cutoff)

# Stop if there are fewer than 20 later stored draws available.
if (length(retained_index) < 20L) stop("Too few later draws are available.")

# Pick evenly spaced positions through those candidates, including the first and last.
# seq(...) makes positions between 1 and 2,800; length.out requests up to 500 positions.
# round(...) turns them into whole positions; unique(...) removes any duplicates.
# retained_index[...] translates those positions back into the stored-draw numbers.
# This is a fixed selection, not another random sample or a new model fit.
prediction_index <- retained_index[unique(round(seq(
  1L, length(retained_index),
  length.out = min(prediction_draws_per_chain, length(retained_index))
)))]

# Count how many draws were actually selected: currently 500 per run, 1,500 across three runs.
n_prediction_draws <- length(prediction_index)


# LOOK 02: the exact stored draws selected for prediction, in the order used.
# Currently there are 500 rows, starting at stored draw 1,201 (step 6,005)
# and ending at stored draw 4,000 (step 20,000). The same positions are used in each run.
preview04_prediction_selection <- data.frame(
  prediction_position = seq_len(n_prediction_draws),
  stored_draw = prediction_index,
  original_sampling_step = stored_iterations[prediction_index]
)
if (interactive()) {
  View(preview04_prediction_selection, title = "02 - Stored draws used for prediction")
}



# 03. Attach identifying labels and recorded answers to the test questions (lines 31-54) ----
# One question has three input rows but needs only one set of identifying labels.
# Recover one row of identifying information per held-out screen.

# Repeat this mapping job for every ID. i is that ID's list position.
test_maps <- lapply(seq_len(n_ids), function(i) {

  # Take only this ID's TEST rows from the train/test assignment table.
  map <- validation_split[

    # as.character makes the numeric ID comparable with its text list label.
    as.character(validation_split$respondent_id) == respondent_ids[i] &

      # Require the assignment label to be "test" as well.
      validation_split$sample == "test",

    # Keep these four identifying columns; drop = FALSE keeps a table.
    c("respondent_id", "scenario", "task", "choice_set"),
    drop = FALSE
  ]

  # Sort these labels by usage and task to match the question order in the person's inputs.
  map <- map[order(map$scenario, map$task), , drop = FALSE]

  # Retrieve that ID's test answers y and alternative-input matrix X.
  person <- test_data[[i]]

  # Check the connection between labels, answers, and inputs before predicting.
  stopifnot(

    # One row of labels per answer/question.
    nrow(map) == length(person$y),

    # Exactly three alternative-input rows per question.
    nrow(person$X) == 3L * length(person$y),

    # The expected number of input columns.
    ncol(person$X) == n_predictors,

    # Exactly the same input-column names in the same order as the fitted weights.
    identical(colnames(person$X), hb_predictors),

    # Every recorded answer is alternative 1, 2, or 3.
    all(person$y %in% 1:3)
  )

  # Return this ID's label table to the list of maps.
  map
})

# Stack everyone's test-question labels into one table, in the same ID order.
test_manifest <- do.call(rbind, test_maps)

# Replace old row labels with ordinary sequential row labels.
row.names(test_manifest) <- NULL

# Combine the recorded test answers into one sequence called truth, in that same order.
# 1 = Camera 1, 2 = Camera 2, 3 = buy neither. These are the answers used to SCORE predictions.
truth <- as.integer(unlist(lapply(test_data, function(x) x$y), use.names = FALSE))

# Count the test questions: currently 2,732.
n_test <- length(truth)

# Check that all questions have labels and that no choice_set appears twice.
stopifnot(nrow(test_manifest) == n_test, !anyDuplicated(test_manifest$choice_set))


# LOOK 03a: all reserved questions with their actual answers and identifying labels.
# Each row is one test question. Its three alternatives remain in test_data[[i]]$X.
preview04_test_questions <- data.frame(
  test_manifest,
  recorded_choice = truth,
  row.names = NULL
)
if (interactive()) {
  View(preview04_test_questions, title = "03a - Reserved test questions and actual choices")
}

# Choose an ID with six test questions, where available: this corresponds to 30
# original questions under the split from file 01. Otherwise use the first ID.
# This display selection also works without the commented versions of files 01-03.
preview04_test_counts <- vapply(test_data, function(person) length(person$y), integer(1))
preview04_example_position <- which(preview04_test_counts == 6L)[1]
if (is.na(preview04_example_position)) preview04_example_position <- 1L
preview04_example_id <- respondent_ids[preview04_example_position]
preview04_example_person <- test_data[[preview04_example_position]]
preview04_example_labels <- test_maps[[preview04_example_position]][1L, , drop = FALSE]

# LOOK 03b: the THREE actual alternatives in this ID's FIRST reserved question.
# The input columns are the actual X values. recorded_choice = 1 marks the chosen row.
# We will follow this same question through a single-draw calculation after section 04.
preview04_example_X <- preview04_example_person$X[1:3, , drop = FALSE]
preview04_example_offers <- data.frame(
  respondent_id = preview04_example_id,
  scenario = as.character(preview04_example_labels$scenario),
  original_task = preview04_example_labels$task,
  alternative = c("Camera 1", "Camera 2", "Buy neither"),
  recorded_choice = as.integer(1:3 == preview04_example_person$y[1]),
  as.data.frame(preview04_example_X),
  row.names = NULL, check.names = FALSE
)
if (interactive()) {
  View(preview04_example_offers, title = "03b - Offers in one real test question")
}



# 04. Calculate the test-question probabilities (original lines 56-94) ----
# Run the WHOLE section, including both for loops and the checks at the end.
# We first calculate probabilities using each draw's weights, then average the probabilities.
# Taking average weights first would generally give different probabilities.
# Average choice probabilities across posterior draws, rather than computing
# probabilities from average coefficients. Normalize separately within each
# three-alternative screen and each draw, with stable exponentiation.

# Prepare room for test questions x three alternatives x runs: currently 2,732 x 3 x 3.
# NA_real_ marks cells awaiting calculated probabilities; the loop fills them below.
probabilities_by_run <- array(NA_real_, dim = c(n_test, 3L, n_chains))

# Outer loop: handle one fitted run at a time.
for (j in seq_len(n_chains)) {

  # Take this run's fitted output.
  fit <- hb_runs[[j]]

  # Check the ID count, input count, and stored-draw count against what we expect.
  stopifnot(identical(dim(fit$betadraw), c(n_ids, n_predictors, n_stored)))

  # Print which run is being used for prediction.
  cat("Predicting held-out choices: run", j, "of", n_chains, "\n")

  # offset counts how many test questions have already been filled for earlier IDs.
  offset <- 0L

  # Inner loop: handle each ID using that ID's weights and test offers.
  for (i in seq_len(n_ids)) {

    # Get this person's test answers and inputs.
    person <- test_data[[i]]

    # Count their test questions. Only the answer COUNT is needed for prediction here.
    n_tasks <- length(person$y)

    # Extract this person's 22 weights at each of the 500 selected draws.
    # beta has inputs down the rows and selected draws across columns: currently 22 x 500.
    beta <- matrix(
      fit$betadraw[i, , prediction_index, drop = FALSE],
      nrow = n_predictors, ncol = n_prediction_draws
    )

    # Multiply camera inputs by weights and add them to obtain utility scores.
    # Each row is an alternative; each column is a draw.
    # A person with six test questions has X = 18 x 22, so utilities = 18 x 500.
    utilities <- person$X %*% beta

    # Take alternative 1's rows: positions 1, 4, 7, ... .
    # Result: questions x draws, for Camera 1.
    u1 <- utilities[seq(1L, 3L * n_tasks, by = 3L), , drop = FALSE]

    # Take alternative 2's rows: positions 2, 5, 8, ... , for Camera 2.
    u2 <- utilities[seq(2L, 3L * n_tasks, by = 3L), , drop = FALSE]

    # Take alternative 3's rows: positions 3, 6, 9, ... , for buy neither.
    u3 <- utilities[seq(3L, 3L * n_tasks, by = 3L), , drop = FALSE]

    # Find the largest of the three utilities separately for every question and draw.
    u_max <- pmax(u1, u2, u3)

    # Subtract that common maximum before exponentiating to keep the arithmetic stable.
    # This leaves the final choice probabilities unchanged.
    # exp(...) converts the adjusted utilities into positive values.
    e1 <- exp(u1 - u_max)
    e2 <- exp(u2 - u_max)
    e3 <- exp(u3 - u_max)

    # Add the three positive values separately within each question and draw.
    denominator <- e1 + e2 + e3

    # Divide each alternative's value by the total, giving probabilities that sum to 1.
    # Then average over the selected draws, separately for each question and alternative.
    # offset puts this person's question rows in the correct part of the full output.
    probabilities_by_run[offset + seq_len(n_tasks), , j] <- cbind(

      # Camera 1's average probability across the selected draws.
      rowMeans(e1 / denominator),

      # Camera 2's average probability.
      rowMeans(e2 / denominator),

      # Buy neither's average probability.
      rowMeans(e3 / denominator)
    )

    # Move the output position forward by the number of questions just filled.
    offset <- offset + n_tasks
  }

  # Once all IDs are handled, check that every test-question position was filled.
  stopifnot(offset == n_test)
}

# Check that every run's probabilities are finite and nonnegative,
# and that the three alternatives sum to 1 for every test question, allowing rounding error.
# 1e-10 is a tiny numerical tolerance, not a prediction-quality threshold.
stopifnot(
  all(is.finite(probabilities_by_run)),
  all(probabilities_by_run >= 0),
  max(abs(apply(probabilities_by_run, c(1L, 3L), sum) - 1)) < 1e-10
)


# LOOK 04a: a walkthrough using that SAME question and ONE actual stored draw of run 1.
# Each row below is an input. Its contribution is input value times its sampled weight.
# Adding each alternative's 22 contributions gives that alternative's utility.
# This small calculation is only a display example; it does not change the predictions.
preview04_example_draw <- prediction_index[1]
preview04_example_weights <- as.numeric(hb_runs[[1]]$betadraw[
  preview04_example_position, , preview04_example_draw])
preview04_contributions <- data.frame(
  input = hb_predictors,
  weight_at_this_draw = preview04_example_weights,
  camera_1_input = as.numeric(preview04_example_X[1L, ]),
  camera_1_contribution = as.numeric(preview04_example_X[1L, ]) * preview04_example_weights,
  camera_2_input = as.numeric(preview04_example_X[2L, ]),
  camera_2_contribution = as.numeric(preview04_example_X[2L, ]) * preview04_example_weights,
  neither_input = as.numeric(preview04_example_X[3L, ]),
  neither_contribution = as.numeric(preview04_example_X[3L, ]) * preview04_example_weights,
  row.names = NULL
)
if (interactive()) {
  View(preview04_contributions, title = "04a - Input times weight for one question and draw")
}

# LOOK 04b: turn that question's three utilities into three probabilities at this ONE draw.
# Compare utility with probability: they are different columns with different meanings.
# This example's probabilities sum to 1. The final predictions average over many draws.
preview04_example_utilities <- as.numeric(preview04_example_X %*% preview04_example_weights)
preview04_example_exp <- exp(preview04_example_utilities - max(preview04_example_utilities))
preview04_example_probabilities <- preview04_example_exp / sum(preview04_example_exp)
preview04_one_draw_prediction <- data.frame(
  respondent_id = preview04_example_id,
  run = 1L,
  stored_draw = preview04_example_draw,
  sampling_step = preview04_example_draw * hb_main_settings$keep,
  alternative = c("Camera 1", "Camera 2", "Buy neither"),
  utility_score = preview04_example_utilities,
  probability_at_this_draw = preview04_example_probabilities,
  row.names = NULL
)
if (interactive()) {
  View(preview04_one_draw_prediction, title = "04b - From utility to probability at one draw")
}

# LOOK 04c: the example ID's test-question probabilities AFTER averaging over draws,
# shown separately for each run. These are actual values from probabilities_by_run.
# Each row is a question/run pair; the same question appears once for each run.
preview04_example_test_rows <- which(
  as.character(test_manifest$respondent_id) == preview04_example_id)
preview04_example_by_run <- do.call(rbind, lapply(seq_len(n_chains), function(run_number) {
  data.frame(
    test_manifest[preview04_example_test_rows, , drop = FALSE],
    run = run_number,
    actual_choice = truth[preview04_example_test_rows],
    probability_camera_1 = probabilities_by_run[preview04_example_test_rows, 1L, run_number],
    probability_camera_2 = probabilities_by_run[preview04_example_test_rows, 2L, run_number],
    probability_buy_neither = probabilities_by_run[preview04_example_test_rows, 3L, run_number],
    row.names = NULL
  )
}))
if (interactive()) {
  View(preview04_example_by_run, title = "04c - Example ID's average probabilities by run")
}



# 05. Combine runs and create benchmark predictions (original lines 96-102) ----
# Pool the runs equally. Predictions remain exploratory while diagnostics
# or model assumptions are unresolved.

# Average over runs, keeping questions (direction 1) and alternatives (direction 2).
# Each run gets equal weight. Current pooled_probability size: 2,732 x 3.
pooled_probability <- apply(probabilities_by_run, c(1L, 2L), mean)

# Collect only the TRAINING answers to build the frequency benchmark.
training_choices <- as.integer(unlist(lapply(train_data, function(x) x$y), use.names = FALSE))

# Count choices 1, 2, and 3 in training, then divide by the total training-answer count.
# This produces three frequencies that add to 1.
training_frequency <- tabulate(training_choices, nbins = 3L) / length(training_choices)

# Repeat that same three-frequency vector for every test question.
frequency_probability <- matrix(rep(training_frequency, each = n_test), nrow = n_test)

# For the uniform benchmark, give every alternative probability 1/3 in every question.
uniform_probability <- matrix(1 / 3, nrow = n_test, ncol = 3L)


# LOOK 05: the three probabilities supplied by each simple benchmark.
# These values repeat for every test question, while HB probabilities depend on the ID and offers.
# The frequency column is calculated only from training answers, not test answers.
preview04_baselines <- data.frame(
  alternative = c("Camera 1", "Camera 2", "Buy neither"),
  uniform_probability = rep(1 / 3, 3L),
  training_frequency_probability = training_frequency,
  row.names = NULL
)
if (interactive()) {
  View(preview04_baselines, title = "05 - Simple benchmark probabilities")
}



# 06. Define how to score a table of probabilities (original lines 104-119) ----
# This stores a reusable instruction. It runs when called in sections 07 and 08.
# probability: one row per question, columns for alternatives 1, 2, 3.
# outcomes: the actual recorded choices. label: the name to put beside its scores.
score_probabilities <- function(probability, outcomes, label) {

  # Count the questions being scored.
  n <- length(outcomes)

  # For each question, retrieve the probability assigned to the ACTUAL chosen alternative.
  # cbind(row position, actual alternative) supplies the matrix cell to retrieve.
  chosen <- probability[cbind(seq_len(n), outcomes)]

  # Turn each actual answer into three 0/1 marks for comparison with the probabilities.
  # For example, answer 2 gives the marks 0, 1, 0. + 0 converts TRUE/FALSE to 1/0.
  observed <- outer(outcomes, 1:3, "==") + 0

  # Mark all alternatives tied for the highest probability in each question.
  tied_maximum <- probability == apply(probability, 1L, max)
  # For exact ties, report expected accuracy under random tie-breaking.

  # Give credit 1 if the actual choice is uniquely top, 0 if it is not top,
  # or fractional credit when it shares the top probability.
  # A three-way tie gives credit 1/3; a two-way tie including the actual choice gives 1/2.
  expected_correct <- tied_maximum[cbind(seq_len(n), outcomes)] /
    rowSums(tied_maximum)

  # Return one row of scores for this prediction method.
  data.frame(

    # Record the method name.
    model = label,

    # Record how many test questions were scored.
    screens = n,

    # Average the accuracy credits and express the result as a percentage.
    accuracy_percent = 100 * mean(expected_correct),

    # Log loss: average the negative log probability of the actual chosen alternative.
    # A confident wrong prediction receives a large penalty. Lower is better.
    # pmax with a tiny positive number avoids trying to calculate log(0).
    mean_log_loss = -mean(log(pmax(chosen, .Machine$double.xmin))),

    # Brier score: square the gaps between all three probabilities and the 0/1 marks,
    # add within each question, then average over questions. Lower is better.
    multiclass_brier = mean(rowSums((probability - observed)^2))
  )
}


# 07. Score both benchmarks, each fitted run, and the pooled prediction (lines 121-133) ----
# Call the scoring function for the two simple benchmark probability tables first.
score_rows <- list(
  score_probabilities(uniform_probability, truth, "Uniform baseline"),
  score_probabilities(frequency_probability, truth, "Training-frequency baseline")
)

# Add one score row for each individual HB run, using the same actual test answers.
for (j in seq_len(n_chains)) {
  score_rows[[length(score_rows) + 1L]] <- score_probabilities(
    probabilities_by_run[, , j], truth, paste("HB run", j)
  )
}

# Add a score row for the equally pooled HB probabilities.
# "exploratory" keeps the model's unresolved diagnostic/assumption limits visible.
score_rows[[length(score_rows) + 1L]] <- score_probabilities(
  pooled_probability, truth, "HB pooled (exploratory)"
)

# Stack the rows into one comparison table: currently six methods/versions.
hb_validation_scores <- do.call(rbind, score_rows)


# LOOK 07: overall test scores, comparing the SAME reserved questions across methods.
# Read across each row: accuracy higher is better; log loss and Brier lower are better.
# For the uniform rule all three alternatives tie, so expected accuracy is 33.33%.
# These are scores of predictions, not preference coefficients or market-share estimates.
if (interactive()) {
  View(hb_validation_scores, title = "07 - Overall held-out prediction scores")
}



# 08. Calculate scores separately for each usage (original lines 135-145) ----
# Repeat the comparison within each usage, using only that usage's test questions.
hb_validation_by_usage <- do.call(rbind, lapply(

  # List the usages actually present in the test-question labels.
  unique(as.character(test_manifest$scenario)), function(usage) {

    # TRUE identifies question rows belonging to this usage.
    mask <- as.character(test_manifest$scenario) == usage

    # Score the uniform rule, training-frequency rule, and pooled HB predictions.
    # The frequency rule still uses the overall TRAINING frequencies prepared above.
    scores <- rbind(
      score_probabilities(uniform_probability[mask, , drop = FALSE], truth[mask], "Uniform baseline"),
      score_probabilities(frequency_probability[mask, , drop = FALSE], truth[mask], "Training-frequency baseline"),
      score_probabilities(pooled_probability[mask, , drop = FALSE], truth[mask], "HB pooled (exploratory)")
    )

    # Add the usage label beside its three score rows.
    cbind(scenario = usage, scores)
  }
))


# LOOK 08: the same three comparison rules scored separately within each usage.
# screens counts questions in that usage; it can differ between usages.
if (interactive()) {
  View(hb_validation_by_usage, title = "08 - Prediction scores by usage")
}



# 09. Compare probabilities between runs (original lines 147-157) ----
# With three runs, make the pairs 1 versus 2, 1 versus 3, and 2 versus 3.
run_pairs <- utils::combn(seq_len(n_chains), 2L)

# Repeat the following comparison for each pair.
hb_prediction_agreement <- do.call(rbind, lapply(seq_len(ncol(run_pairs)), function(i) {

  # Identify the first run in this pair.
  a <- run_pairs[1L, i]

  # Identify the second run in this pair.
  b <- run_pairs[2L, i]

  # Compare probabilities for every test question and alternative, ignoring plus/minus signs.
  difference <- abs(probabilities_by_run[, , a] - probabilities_by_run[, , b])
  data.frame(

    # Name the pair.
    run_pair = paste(a, "versus", b),

    # Average absolute gap across all those probability cells.
    mean_absolute_probability_difference = mean(difference),

    # Largest absolute gap found in any one probability cell.
    # A gap of 0.02 means 2 percentage points. Smaller gaps mean more similar predictions.
    # Agreement alone does not establish accuracy or resolve the sampling flags from file 03.
    maximum_absolute_probability_difference = max(difference)
  )
}))


# LOOK 09: how much the predictions differ between pairs of fitted runs.
# Difference values are on the 0-to-1 probability scale; multiply by 100 for percentage points.
if (interactive()) {
  View(hb_prediction_agreement, title = "09 - Probability differences between runs")
}



# 10. Build the question-by-question results table (original lines 159-166) ----
# Put the identifying labels, actual choice, predicted choice, and probabilities side by side.
hb_validation_predictions <- cbind(

  # ID, usage, original task, and choice-set label.
  test_manifest,

  # The actual recorded answer: 1, 2, or 3.
  chosen_alternative = truth,

  # Choose the alternative with the highest pooled probability as the displayed prediction.
  # For an exact tie, this DISPLAY chooses the first tied alternative.
  # The accuracy score above instead uses fractional expected credit for ties.
  predicted_alternative = max.col(pooled_probability, ties.method = "first"),

  # Pooled probability of Camera 1 for this question.
  probability_camera_1 = pooled_probability[, 1L],

  # Pooled probability of Camera 2.
  probability_camera_2 = pooled_probability[, 2L],

  # Pooled probability of buying neither camera.
  probability_buy_neither = pooled_probability[, 3L]
)


# LOOK 10: the full final table of actual answers, predictions, and pooled probabilities.
# Every row refers to a particular ID, usage, and test question.
# chosen_alternative is what the person actually selected.
# predicted_alternative is the highest-probability option (first tied option if needed).
# probability_camera_1 + probability_camera_2 + probability_buy_neither = 1 per row.
# 0.60 means 60%. A highest probability below 0.50 can still be highest among three options.
if (interactive()) {
  View(hb_validation_predictions, title = "10 - Actual choices and final predicted probabilities")
}


# 11. Save four validation tables as CSV files (original lines 167-170) ----
# These go to the current working folder and replace CSVs with the same names.
# row.names = FALSE avoids adding a separate row-number column.
# First save the overall score comparison.
write.csv(hb_validation_scores, "CSCC_HB_Validation_Scores.csv", row.names = FALSE)

# Save the separate score comparisons by usage.
write.csv(hb_validation_by_usage, "CSCC_HB_Validation_By_Usage.csv", row.names = FALSE)

# Save the between-run probability differences.
write.csv(hb_prediction_agreement, "CSCC_HB_Prediction_Agreement.csv", row.names = FALSE)

# Save the actual choices, displayed predictions, and three probabilities per question.
write.csv(hb_validation_predictions, "CSCC_HB_Validation_Predictions.csv", row.names = FALSE)


# 12. Print the main results and reminders (original lines 172-182) ----
# Print the overall scores, then scores by usage, then between-run differences.
# digits = 5 controls printed precision; it does not change the calculated numbers.
cat("\nOUTPUT 1: held-out prediction scores\n")
print(hb_validation_scores, row.names = FALSE, digits = 5)
cat("\nOUTPUT 2: held-out scores by usage\n")
print(hb_validation_by_usage, row.names = FALSE, digits = 5)
cat("\nOUTPUT 3: prediction agreement between runs\n")
print(hb_prediction_agreement, row.names = FALSE, digits = 5)

# Remind us which score directions indicate better predictions.
cat("\nHigher accuracy is better; lower log loss and Brier score are better.\n")

# Show the actual selected-draw count used per run.
cat("Prediction draws used per run:", n_prediction_draws, "\n")

# Keep the existing assumptions and sampling limits visible when interpreting these scores.
cat("Matching-ID linkage and the pooled specification remain assumptions.\n")
cat("This check does not resolve outstanding convergence flags.\n")

# Print the working folder that received the four CSV files.
cat("CSV files saved in:", getwd(), "\n")
