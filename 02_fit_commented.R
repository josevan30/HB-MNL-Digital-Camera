# LEARNING COPY: 02_fit.R
#
# THE PROJECT IDEA
# We want to learn how camera features and prices affect people's choices.
# File 00 combined the datasets and prepared the input columns.
# File 01 organized the answers and reserved some questions for testing.
# THIS FILE uses the training questions to estimate preference weights.
# Later files check those estimates, test predictions, and show readable results.
#
# WHAT WE ARE BUILDING HERE
# The model allows each ID to have their own 22 preference weights.
# It learns about each ID using their answers and shared information across IDs.
# We fit the same model three times, using a different random seed for each run.
# Each run includes all available usages together, using the SAME training split.
# Within this model, an ID's weights are shared across their available usages.
#
# INPUT VALUES VERSUS LEARNED WEIGHTS
# X from file 01 contains product inputs: for example, video_yes = 1 or price100 = 5.5.
# A coefficient is a learned preference WEIGHT applied to one of those input columns.
# For example, a negative price coefficient means a higher price lowers utility,
# with the other inputs held the same. price100 changes by 1 when price rises by 100.
# The feature comparison levels chosen in file 00 still apply here.
#
# WHY THERE ARE MANY STORED WEIGHTS
# The model uses a repeated sampling process called MCMC.
# It samples possible sets of preference weights based on the training choices
# and the model assumptions, rather than returning just one weight per input.
# One draw is one sampled set of weights. It includes all IDs and all 22 inputs.
# Different draws can give different weights for the same person and input.
# They let later files summarize uncertainty as well as an average estimate.
# Draws are linked steps in a sampling process; they are not new survey answers.
#
# CURRENT SETTINGS, IN ORDINARY WORDS
# Each run takes 20,000 sampling steps and stores a draw at steps 5, 10, 15, ... .
# That gives 4,000 stored draws per run, or 12,000 across three completed runs.
# A progress message is printed every 2,000 steps while a new run is being fitted.
# These are different jobs: R controls steps, keep controls storage, nprint controls messages.
# File 03 later leaves out the first 6,000 steps of each run when checking results.
# Here we keep the complete output. The previews below are examples, not final summaries.
#
# HOW TO STUDY IT
# 1. Run 00_data.R and 01_prepare.R first, in the SAME R session and working folder.
# 2. Run sections 01 and 02, including the two previews before the fitting loop.
# 3. Run ALL of section 03 together: from for (j ...) through its matching closing }.
#    The A/B/C/D labels inside that loop explain its parts; they are not separate scripts.
#    Do not run only an else block or only a single argument from a function call.
# 4. A missing run needs to be estimated and can take time. Watch the Console messages.
#    If a compatible completed run is already saved, the code reads it instead.
# 5. After the whole loop finishes, run section 04 and its previews.
# 6. A # line is an explanation. View(...) opens an actual table in RStudio.
#    if (interactive()) skips that display during background runs.
# 7. Objects starting with preview02_ are for looking at the work only.
#    The later files still use the original hb_runs and hb_main_settings objects.
#
# Original line numbers in the headings refer to your attached 65-line file.
# Extra comments and previews make this learning copy longer.
# The original fitting, compatibility checks, random seeds, and saving code are preserved.
#
# SIMPLE R NOTATION
# <- stores a result under a name. $ selects a named part of an object.
# [[j]] selects list entry j: for example, hb_runs[[1]] holds run 1.
# list(...) keeps related objects together under names.
# for (...) repeats a block. j will be 1, then 2, then 3 here.
# if (...) chooses a branch; else gives the other branch.
# && means both checks must pass. ! means "not".
# paste0(...) joins text with no spaces; paste(...) normally adds spaces.
# cat(...) prints a message. \n inside quoted text starts a new Console line.
# A function call can span many lines. Include its closing ) when running it.
#
# Package help used to check the settings and stored-output layout:
# https://cran.r-project.org/web/packages/bayesm/bayesm.pdf
# See the entry for rhierMnlRwMixture.
#
# Stage 02: estimate the three HB-MNL runs, or reuse compatible saved runs.
# This is the first stage that estimates a model.
# Lecture estimator: bayesm::rhierMnlRwMixture, p = 3, ncomp = 1.
# The three runs estimate the SAME pooled model with different random seeds.


# 01. Check that the estimation package is installed (original lines 6-8) ----
# bayesm supplies the function that learns the preference weights.
# requireNamespace checks for the package; quietly = TRUE keeps that check quiet.
# If it is missing, stop and show the installation command.
# The stop message does not install it for you: run install.packages("bayesm")
# in the Console once if needed, then run this section again.
if (!requireNamespace("bayesm", quietly = TRUE)) {
  stop("Install bayesm first: install.packages('bayesm')")
}


# 02. Set up three runs of the same model (original lines 10-12) ----
# A seed fixes a random sequence so we can reproduce a run under the same setup.
# These three chosen numbers give three different random sequences.
# They do not refer to respondent IDs, usages, or camera alternatives.
# Later, file 03 compares the runs to check whether their results agree reasonably.
hb_seeds <- c(123, 456, 789)

# R = 20000: take 20,000 sampling steps in EACH run.
# keep = 5: store every fifth draw, giving 20,000 / 5 = 4,000 stored draws per run.
# nprint = 2000: print a progress/time message every 2,000 steps, not every step.
# These are chosen settings; 5 and 2,000 are not special mathematical requirements.
# Keeping every fifth draw reduces storage. It does not guarantee independent draws.
# More steps can help sampling, but file 03 must still check its quality.
hb_main_settings <- list(R = 20000, keep = 5, nprint = 2000)

# Create a list with three empty slots, one for each run's result.
# The model has not been estimated by this statement.
hb_runs <- vector("list", length(hb_seeds))


# LOOK 02a: the plan for all three runs, BEFORE estimating or reading them.
# file_present_before_run tells us whether a saved file is there already.
# Its presence alone does not establish compatibility; the loop checks that next.
preview02_run_plan <- data.frame(
  run = seq_along(hb_seeds),
  seed = hb_seeds,
  sampling_steps = hb_main_settings$R,
  save_every = hb_main_settings$keep,
  expected_stored_draws = floor(hb_main_settings$R / hb_main_settings$keep),
  progress_every = hb_main_settings$nprint,
  saved_file = paste0("CSCC_HB_run_", seq_along(hb_seeds), ".rds"),
  file_present_before_run = file.exists(
    paste0("CSCC_HB_run_", seq_along(hb_seeds), ".rds")),
  row.names = NULL
)
if (interactive()) {
  View(preview02_run_plan, title = "02a - Plan for the three estimation runs")
}

# LOOK 02b: the size of the training data that EACH run will use.
# All runs use this same dataset. Three alternative rows still make one question.
# These are counts of the supplied data, not estimated preferences.
preview02_training_inputs <- data.frame(
  respondent_ids = length(Data_hb_train$lgtdata),
  training_questions = sum(vapply(Data_hb_train$lgtdata,
    function(person) length(person$y), integer(1))),
  alternative_rows = sum(vapply(Data_hb_train$lgtdata,
    function(person) nrow(person$X), integer(1))),
  input_columns = length(hb_predictors),
  alternatives_per_question = Data_hb_train$p
)
if (interactive()) {
  View(preview02_training_inputs, title = "02b - Training data used by every run")
}



# 03. Load or estimate the three runs (original lines 14-63) ----
# RUN THIS WHOLE LOOP TOGETHER, including both branches and the final closing }.
# For each j, it first checks the saved file. It fits that run only when the file is absent.
# After one run finishes, the loop moves to the next run.
for (j in seq_along(hb_seeds)) {

  # A. Make the saved filename for this run (original lines 14-15).
  # j = 1 gives CSCC_HB_run_1.rds; j = 2 gives CSCC_HB_run_2.rds; and so on.
  # No folder path is given, so R uses the current working folder.
  filename <- paste0("CSCC_HB_run_", j, ".rds")


  # B. If that run's file already exists, read and check it (original lines 17-38).
  # An .rds file can hold the fitted model and its supporting information together.
  if (file.exists(filename)) {
    # A second execution can reuse the completed run.
    # Check that it represents the data and settings used in this execution.

    # Read that saved bundle into an object called saved.
    saved <- readRDS(filename)

    # Build one TRUE/FALSE answer called compatible.
    # All checks joined with && must pass before this saved model is reused.
    # First: are the predictor names in exactly the same order?
    compatible <- identical(saved$predictors, hb_predictors) &&

      # Are the respondent IDs in the same order?
      identical(saved$respondent_ids, names(lgtdata)) &&

      # Was this run made with the seed assigned to this run number?
      identical(saved$seed, hb_seeds[j]) &&

      # Are the sampling settings the same?
      identical(saved$mcmc_settings, hb_main_settings) &&

      # Is the question-by-question training/test split the same?
      identical(saved$validation_split, validation_split) &&

      # Are the stored training inputs equal to the current training inputs
      # under all.equal's comparison rules?
      # check.attributes = FALSE leaves out checks of extra object attributes.
      # isTRUE(...) turns the comparison result into one TRUE/FALSE answer.
      isTRUE(all.equal(
        saved$training_data, Data_hb_train, check.attributes = FALSE
      )) &&

      # Also compare the stored test inputs with the current test inputs.
      # This checks that the saved run belongs to this prepared analysis.
      # It does not use test answers to estimate the preference weights.
      isTRUE(all.equal(
        saved$validation_data, Data_hb_test, check.attributes = FALSE
      ))

    # If any comparison fails, stop and explain the mismatch.
    # This leaves the existing saved file unchanged.
    if (!compatible) {
      stop(paste(filename,
                 "does not match the current inputs/settings. Use a separate working folder."))
    }

    # If the checks pass, put the fitted model into slot j of hb_runs.
    hb_runs[[j]] <- saved$model

    # Remove the temporary saved bundle from memory, not the file on disk.
    # The model we just put in hb_runs stays available.
    rm(saved)

    # Tell us that this run was read from its saved file.
    cat("Reusing completed run", j, "from", filename, "\n")
    

  # C. If no saved file exists, estimate this run (original lines 40-48).
  } else {
    # On a first execution this branch estimates and saves the missing run.

    # Start the random sequence chosen for this run.
    set.seed(hb_seeds[j])

    # Announce which run is starting. Progress messages follow during estimation.
    cat("Estimating HB-MNL run", j, "of", length(hb_seeds), "\n")

    # THIS IS THE CALL THAT ACTUALLY ESTIMATES THE MODEL.
    # bayesm:: says to use this function from the bayesm package.
    # It samples individual preference weights and shared population information,
    # then stores the fitted output in slot j of hb_runs.
    hb_runs[[j]] <- bayesm::rhierMnlRwMixture(

      # Give it the TRAINING answers and alternative-input rows prepared in file 01.
      # Data_hb_train also supplies p = 3 alternatives per question.
      Data = Data_hb_train,

      # ncomp = 1 uses one shared bell-shaped population distribution for the weights.
      # Individuals can still have different weights within that population.
      # This 1 is the number of population components, not the number of people.
      # Other prior settings are left at the package defaults.
      Prior = list(ncomp = 1),

      # Apply the 20,000-step, keep-every-5, print-every-2,000 settings from above.
      Mcmc = hb_main_settings
    )

    # D. Save this completed run with its supporting information (original lines 49-61).
    # This runs only after the estimation call above has returned its result.
    # The list holds several objects; saveRDS writes them into the run's .rds file.
    # Each completed run is saved before the next run starts.
    saveRDS(list(

      # The fitted output, including the stored coefficient draws.
      model = hb_runs[[j]],

      # The random seed used for this run.
      seed = hb_seeds[j],

      # The sampling settings used for this run.
      mcmc_settings = hb_main_settings,

      # The input-column names, in the order used by the model.
      predictors = hb_predictors,

      # The respondent IDs, in the order used by the model.
      respondent_ids = names(lgtdata),

      # The table recording the training/test question assignments.
      validation_split = validation_split,

      # The training answers and inputs actually supplied to the estimator.
      training_data = Data_hb_train,

      # The reserved test answers and inputs, kept for checking predictions later.
      validation_data = Data_hb_test,

      # Record the installed bayesm version as text for reference.
      # The reuse checks above do not compare this version field.
      bayesm_version = as.character(utils::packageVersion("bayesm")),

      # Record the same-ID grouping assumption carried over from files 00 and 01.
      # This statement documents the assumption; it does not confirm it from the survey.
      grouping_assumption = "Matching IDs across usage files identify the same person."
    ), filename)

    # Tell us that this run has been completed and saved.
    cat("Saved completed run", j, "to", filename, "\n")
  }
}


# 04. Confirm that all three fitted runs are available (original line 65) ----
# This message appears after the full loop finishes successfully.
# hb_runs[[1]], hb_runs[[2]], and hb_runs[[3]] now contain the three fitted outputs.
# A run may have been estimated now or read from a compatible saved file.
# Next, file 03 checks the stored samples; file 04 checks predictions on reserved questions.
cat("\nThe three fitted runs are now available in hb_runs.\n")


# LOOK 04a: the sizes of the ACTUAL stored coefficient output in each completed run.
# betadraw stores three directions: ID, input/weight, and stored draw.
# With your current data/settings, each run should show 516 IDs, 22 weights per ID,
# and 4,000 stored draws. One draw includes a set of 22 weights for EVERY ID.
# These counts describe the output size; they do not prove that sampling was good.
preview02_result_sizes <- data.frame(
  run = seq_along(hb_runs),
  respondent_ids = vapply(hb_runs,
    function(fit) dim(fit$betadraw)[1], integer(1)),
  weights_per_id = vapply(hb_runs,
    function(fit) dim(fit$betadraw)[2], integer(1)),
  stored_draws = vapply(hb_runs,
    function(fit) dim(fit$betadraw)[3], integer(1))
)
if (interactive()) {
  View(preview02_result_sizes, title = "04a - Actual coefficient output sizes")
}

# Pick the same kind of example as in the commented file 01: the first ID with
# 30 original questions, or the first ID if none has 30. This changes only the display.
# It also works if you used the original file 01 without its added preview objects.
preview02_question_counts <- vapply(lgtdata,
  function(person) length(person$y), integer(1))
preview02_example_position <- which(preview02_question_counts == 30L)[1]
if (is.na(preview02_example_position)) preview02_example_position <- 1L
preview02_example_id <- names(lgtdata)[preview02_example_position]
preview02_last_draw <- dim(hb_runs[[1]]$betadraw)[3]

# LOOK 04b: ONE ID's 22 learned weights at ONE stored draw from run 1.
# We show the last stored draw, with its draw number and original sampling step.
# predictor tells you which input the weight belongs to; coefficient is its sampled weight.
# Unlike the X table in file 01, these numbers are estimated weights, not camera specs.
# This one draw is an example, not an average or a final report of this person's preferences.
preview02_one_draw <- data.frame(
  run = 1L,
  respondent_id = preview02_example_id,
  stored_draw = preview02_last_draw,
  sampling_step = preview02_last_draw * hb_main_settings$keep,
  predictor = hb_predictors,
  coefficient = as.numeric(hb_runs[[1]]$betadraw[
    preview02_example_position, , preview02_last_draw]),
  row.names = NULL
)
if (interactive()) {
  View(preview02_one_draw, title = "04b - One ID's weights at one stored draw")
}

# LOOK 04c: the SAME ID's price weight at the last ten stored draws of EACH run.
# Each row is a sampled price weight, not a survey question or a product price.
# For example, stored draw 4,000 comes from sampling step 20,000 when keep = 5.
# The same ID can have different price weights across draws because we are sampling
# possible preferences. Later files summarize many draws and check their reliability.
# This display selects a few values to look at; it does not discard other stored draws.
preview02_price_index <- match("price100", hb_predictors)
preview02_price_draws <- do.call(rbind, lapply(seq_along(hb_runs), function(run_number) {
  preview02_draw_positions <- tail(seq_len(dim(hb_runs[[run_number]]$betadraw)[3]), 10L)
  data.frame(
    run = run_number,
    respondent_id = preview02_example_id,
    stored_draw = preview02_draw_positions,
    sampling_step = preview02_draw_positions * hb_main_settings$keep,
    price_coefficient = as.numeric(hb_runs[[run_number]]$betadraw[
      preview02_example_position, preview02_price_index, preview02_draw_positions]),
    row.names = NULL
  )
}))
if (interactive()) {
  View(preview02_price_draws, title = "04c - Same ID's price weight across draws")
}

# LOOK 04d: the three saved run files that are now available in the working folder.
# They were either already present and compatible, or created after estimation.
# The previews only read the results. They do not fit another model or change hb_runs.
preview02_saved_files <- data.frame(
  run = seq_along(hb_runs),
  saved_file = paste0("CSCC_HB_run_", seq_along(hb_runs), ".rds"),
  file_present_after_run = file.exists(
    paste0("CSCC_HB_run_", seq_along(hb_runs), ".rds")),
  row.names = NULL
)
if (interactive()) {
  View(preview02_saved_files, title = "04d - Available saved run files")
}

# WHERE THIS LEAVES US
# We now HAVE fitted models and stored coefficient draws.
# File 03 examines their sampling quality and summarizes the later part of each run.
# File 04 uses fitted weights to predict reserved test choices.
# File 05 presents the readable results. This file's small previews help you see
# what was created before you move on to those checks and summaries.
