# LEARNING COPY: 00_data.R
#
# THE PROJECT IDEA
# People answered questions showing Camera 1, Camera 2, and "buy neither".
# We want to learn how camera features and prices affect their choices.
# Later, we will change the offers and predict how the choices would change.
# That helps the group study competitors and pricing.
#
# WHAT THIS FILE DOES
# It brings the three usage datasets together and prepares useful columns.
# It keeps one row for each alternative: three rows still make one question.
# It does not estimate preference coefficients. That happens in file 02.
#
# HOW TO STUDY IT
# 1. Keep the three original CSV files in R's working folder.
# 2. Run one numbered block at a time, including its preview below it.
# 3. Select complete statements, including the closing ")" or "})".
# 4. A line starting with # is an explanation; R ignores it.
# 5. View(...) opens a table so you can see what has been created.
#    if (interactive()) opens it in RStudio and skips it in a background run.
# 6. Objects called preview_... are only for looking at intermediate steps.
#    Later analysis files still use the same hb_data and predictor objects.
#
# Original line numbers below refer to the file you attached.
# This learning copy has more lines because explanations and previews were added.
# The original data-processing statements and object names are preserved.
#
# SIMPLE R WORDS USED BELOW
# <- stores a result under a name.
# c(...) collects several items into one list of values.
# data.frame(...) makes a table.
# $ selects a column from a table.
# [[1]] selects the first table inside a list of tables.
# [rows, columns] selects rows and columns; an empty row position keeps all rows.
#
# REFERENCE LEVELS
# A predictor is an input column that the model will use later.
# A coefficient is the preference weight that the model will learn for that input.
# For a feature such as camera type, we choose one level for comparison.
# Here DSLR is compared with digital. Resolution levels are compared with 3 MP.
# A zero in a feature column means its extra comparison is not switched on.
# It does not mean that the entire camera has no value.
#
# Stage 00: name the variables, read the three CSVs, and combine the data.
# Start here when studying the analysis. Run in the folder containing the CSVs.
# No fitted models or previous R objects are needed.


# 01. Prepare the English column-name list (original lines 5-21) ----
# These are the names we want to use for the 40 original columns.
# At this point we are writing the names, not reading or renaming data yet.
# Quotation marks mean that each item is text.
cscc_english_names <- c(

# Identify who answered, which question, and which of its three alternatives.
  "respondent_id", "task", "product",

# The two camera-type columns: digital or DSLR.
  "camera_type_digital", "camera_type_dslr",

# The two lens columns: fixed or interchangeable.
  "lens_fixed", "lens_interchangeable",

# Five possible resolution levels; the list continues onto the next line.
  "resolution_3mp", "resolution_5mp", "resolution_8mp",
  "resolution_10mp", "resolution_12mp",

# Three possible optical-zoom levels.
  "optical_zoom_3x", "optical_zoom_8x", "optical_zoom_12x",

# Three possible display sizes.
  "display_2_5inch", "display_2_7inch", "display_3inch",

# Four shooting-mode options; the list continues onto the next line.
  "shooting_modes_5_manual", "shooting_modes_5",
  "shooting_modes_10", "shooting_modes_20",

# Whether video is absent or present.
  "video_no", "video_yes",

# Three possible shutter-lag values.
  "shutter_lag_0_2s", "shutter_lag_0_5s", "shutter_lag_0_8s",

# Standard battery or rechargeable power.
  "power_standard_battery", "power_rechargeable",

# Four possible camera weights.
  "weight_115g", "weight_170g", "weight_250g", "weight_550g",

# Five original price indicators: 1 marks the price shown for that camera.
  "price_130", "price_200", "price_330", "price_550", "price_700",

# none identifies "buy neither"; choice identifies the selected alternative.
# These two columns have different jobs.
  "none", "choice"
)

# LOOK: a table of the 40 English names we have written.
# seq_along supplies the positions 1, 2, 3, ... in this name list.
preview_english_names <- data.frame(
  position = seq_along(cscc_english_names),
  english_name = cscc_english_names
)
if (interactive()) {
  View(preview_english_names, title = "01 - English column names")
}


# 02. Choose the model's input columns (original lines 23-32) ----
# We list 22 input columns for the later preference model.
# The combined table still keeps its other columns; this list does not delete them.
# The entries below are column NAMES, not estimated preference weights.
# IDs and question numbers help organize the records; choice is the answer.
# Those identifying columns and answers are not included in this input list.
# We leave one level out of each feature group to provide the comparison level.
# camera_offer and price100 will be created near the end of this file.
cscc_predictors <- c(

# camera_offer distinguishes cameras from "buy neither".
# DSLR is compared with digital; interchangeable lens is compared with fixed.
  "camera_offer", "camera_type_dslr", "lens_interchangeable",

# These four resolutions will be compared with the 3 MP reference level.
  "resolution_5mp", "resolution_8mp", "resolution_10mp", "resolution_12mp",

# These zoom levels will be compared with 3x zoom.
  "optical_zoom_8x", "optical_zoom_12x",

# These display sizes will be compared with a 2.5-inch display.
  "display_2_7inch", "display_3inch",

# These modes will be compared with the '5 modes + manual' reference option.
  "shooting_modes_5", "shooting_modes_10", "shooting_modes_20",

# Video is compared with no video; these lag values are compared with 0.2 s.
  "video_yes", "shutter_lag_0_5s", "shutter_lag_0_8s",

# Rechargeable is compared with standard power; these weights with 115 g.
  "power_rechargeable", "weight_170g", "weight_250g", "weight_550g",

# Later we create one numeric price column measured in hundreds of price units.
  "price100"
)

# LOOK: the 22 input names selected for the later model.
# This still shows names, not product values or preference coefficients.
preview_predictors <- data.frame(
  position = seq_along(cscc_predictors),
  predictor = cscc_predictors
)
if (interactive()) {
  View(preview_predictors, title = "02 - Selected model inputs")
}


# 03. Make a plain-language guide to the 22 inputs (original lines 34-59) ----
# This table explains each input name and the comparison it represents.
# It contains labels only. No preference coefficients have been estimated yet.
cscc_coefficient_dictionary <- data.frame(

# First column: use the same 22 input names, in the same order.
  predictor = cscc_predictors,

# Second column: give each input an easy-to-read feature heading.
  Attribute = c(

# The first three headings correspond to camera_offer, camera type, and lens.
    "Camera constant", "Camera type", "Lens",

# rep("Resolution", 4) writes the heading Resolution four times.
    rep("Resolution", 4), rep("Optical zoom", 2),

# Repeat headings to cover the display-size and shooting-mode inputs.
    rep("Display size", 2), rep("Shooting modes", 3),

# Continue the headings for video, shutter lag, and power.
    "Video", rep("Shutter lag", 2), "Power",

# Finish with three weight comparisons and one numeric price input.
    rep("Weight", 3), "Price"
  ),

# Third column: explain exactly what each input compares.
  Comparison = c(

# The camera constant is the starting value for the reference camera at price 0.
# An actual offer's feature and price effects will be added to that starting value.
# Price 0 is a reference point, not an actual free-camera offer in our survey.
    "Reference camera at price zero versus buy neither",

# Explain the camera-type and lens comparisons.
    "DSLR versus digital", "Interchangeable versus fixed",

# Explain the first two resolution comparisons against 3 MP.
    "5 MP versus 3 MP", "8 MP versus 3 MP",

# Explain the remaining resolution comparisons against 3 MP.
    "10 MP versus 3 MP", "12 MP versus 3 MP",

# Explain the zoom comparisons against 3x.
    "8x versus 3x", "12x versus 3x",

# Explain the display-size comparisons against 2.5 inches.
    "2.7 inch versus 2.5 inch", "3 inch versus 2.5 inch",

# Explain the first shooting-mode comparison.
    "5 modes versus 5 modes + manual",

# Explain the second shooting-mode comparison.
    "10 modes versus 5 modes + manual",

# Explain the third shooting-mode comparison.
    "20 modes versus 5 modes + manual",

# Explain the video and shutter-lag comparisons.
    "Yes versus no", "0.5 s versus 0.2 s", "0.8 s versus 0.2 s",

# Explain the power comparison.
    "Rechargeable versus standard battery",

# Explain the three weight comparisons against 115 g.
    "170 g versus 115 g", "250 g versus 115 g", "550 g versus 115 g",

# Explain the unit of the price coefficient that will be estimated later.
    "An increase of 100 survey price units"
  ),

# Keep the explanations as ordinary text.
  stringsAsFactors = FALSE
)

# LOOK: read the input names beside their plain-language comparisons.
if (interactive()) {
  View(cscc_coefficient_dictionary, title = "03 - What each input means")
}


# 04. Read the three original CSV files (original lines 61-66) ----
# The three filenames below must be in R's current working folder.
# To check that folder, run getwd() in the Console.
# raw is a container holding three separate tables:
# raw[[1]] = Day Trip; raw[[2]] = Big Event; raw[[3]] = Both Usages.
# read.csv opens a CSV. latin1 tells R how to read its text characters.
# Read the files using their exact names in the working folder.
raw <- list(

# Read the Day Trip file.
  read.csv("digi2_conjoint1.csv", fileEncoding = "latin1"),

# Read the Big Event file.
  read.csv("digi3_conjoint1.csv", fileEncoding = "latin1"),

# Read the Both Usages file.
  read.csv("digi4_conjoint1.csv", fileEncoding = "latin1")
)

# LOOK: confirm that all three files were read.
# Each row in this small overview describes one source file.
# The rows column counts alternatives; dividing by 3 counts choice questions.
preview_file_summary <- data.frame(
  usage = c("Day Trip", "Big Event", "Both Usages"),
  file = c("digi2_conjoint1.csv", "digi3_conjoint1.csv", "digi4_conjoint1.csv"),
  rows = c(nrow(raw[[1]]), nrow(raw[[2]]), nrow(raw[[3]])),
  columns = c(ncol(raw[[1]]), ncol(raw[[2]]), ncol(raw[[3]])),
  questions = c(nrow(raw[[1]]), nrow(raw[[2]]), nrow(raw[[3]])) / 3
)
if (interactive()) {
  View(preview_file_summary, title = "04 - The three files we read")
}
# To inspect actual original records as well, run this optional line:
# View(raw[[1]])


# 05. Rename and align the columns (original lines 68-75) ----
# Use the Day Trip file's original names as the starting list.
source_names <- names(raw[[1]])

# Check that the original-name list and English-name list have the same size.
stopifnot(length(source_names) == length(cscc_english_names))

# Pair each original name with its English name, like a translation list.
name_map <- setNames(cscc_english_names, source_names)

# Repeat the renaming for each of the three tables.
# Inside this small task, d means the table currently being handled.
renamed <- lapply(raw, function(d) {

# Check that column names are not repeated and that all expected columns exist.
  stopifnot(!anyDuplicated(names(d)), setequal(names(d), source_names))

# Look up each original column name and replace it with its English name.
# Matching by name matters: the Big Event file has some columns in another order.
  names(d) <- name_map[names(d)]

# Keep all rows and put columns into the same English order in every file.
# drop = FALSE keeps the result in table form.
  d[, cscc_english_names, drop = FALSE]
})

# LOOK: see how the original names were translated.
# unname removes the old labels from the English-name values in this preview.
preview_name_translation <- data.frame(
  original_name = names(name_map),
  english_name = unname(name_map),
  stringsAsFactors = FALSE
)
if (interactive()) {
  View(preview_name_translation, title = "05 - Original and English names")
}
# To inspect the renamed Day Trip records as well, run this optional line:
# View(renamed[[1]])

# 06. Add usage labels and stack the records (original lines 76-79) ----
# These labels follow the same order as the three tables in raw and renamed.
usages <- c("Day Trip", "Big Event", "Both Usages")

# Add the matching usage label as a new scenario column in each table.
for (j in seq_along(renamed)) renamed[[j]]$scenario <- usages[j]

# Put the three tables underneath each other to form one combined table, d.
# rbind stacks rows; do.call applies that stacking to our list of tables.
# Combining rows does not confirm whether matching IDs refer to the same person.
d <- do.call(rbind, renamed)

# Tell R that the usage names represent three categories.
# This label records the usage; it does not estimate separate usage effects.
d$scenario <- factor(d$scenario)

# 07. Label each choice question (original line 80) ----
# Combine usage, respondent ID, and original question number into one label.
# The three alternatives in the SAME question receive the SAME choice_set.
# Question numbers can repeat for other IDs/usages, so we use all three details.
# drop = TRUE keeps labels for combinations that actually occur in the data.
d$choice_set <- interaction(d$scenario, d$respondent_id, d$task, drop = TRUE)

# LOOK: one example question from each usage situation.
# Each head(..., 3) takes the first three alternative rows for that usage.
# These are preview rows only. The full combined table is still in d.
preview_question_positions <- c(
  head(which(d$scenario == "Day Trip"), 3),
  head(which(d$scenario == "Big Event"), 3),
  head(which(d$scenario == "Both Usages"), 3)
)
preview_question_labels <- d[
  preview_question_positions,
  c("respondent_id", "scenario", "task", "product", "choice_set", "none", "choice"),
  drop = FALSE
]
# Give only this small preview fresh display row numbers.
row.names(preview_question_labels) <- NULL
if (interactive()) {
  View(preview_question_labels, title = "07 - Three alternatives per question")
}
# Notice: three rows share a choice_set, while only one has choice = 1.

# 08. Create readable numeric price columns (original lines 81-85) ----
# The original price columns contain 0/1 indicators.
# Multiply each indicator by its price and add the results for each row.
# Example: price_550 = 1 and all other price indicators = 0 gives price = 550.
# with(d, ...) lets us use column names inside d without repeating d$ each time.
d$price <- with(d,

# Convert the indicators for prices 130, 200, and 330 into their price amounts.
  price_130 * 130 + price_200 * 200 + price_330 * 330 +

# Add the amounts for prices 550 and 700.
    price_550 * 550 + price_700 * 700
)

# Divide by 100: a price of 550 becomes 5.5.
# This makes the later price coefficient describe an increase of 100 price units.
d$price100 <- d$price / 100

# 09. Identify a camera alternative (original line 86) ----
# A camera row has none = 0, so camera_offer becomes 1.
# A "buy neither" row has none = 1, so camera_offer becomes 0.
# camera_offer describes the option. choice still says whether it was selected.
# The "buy neither" row has no camera price, so its price values are 0.
d$camera_offer <- 1 - d$none

# LOOK: follow the price conversion and camera/non-camera coding.
# head(..., 6) shows just six rows: the first two choice questions.
preview_price_and_camera <- head(d[, c(
  "task", "product",
  "price_130", "price_200", "price_330", "price_550", "price_700",
  "price", "price100", "none", "camera_offer", "choice"
), drop = FALSE], 6)
if (interactive()) {
  View(preview_price_and_camera, title = "09 - Prices and camera alternatives")
}

# 10. Check the prepared table (original lines 87-90) ----
# stopifnot continues quietly when every condition is true.
# If a condition is false, it stops so we can inspect the problem.
stopifnot(

# Check that no values are missing and that every question has three rows.
# ! means "not"; anyNA asks whether there are missing values.
  !anyNA(d), all(table(d$choice_set) == 3),

# Add the 0/1 choice marks within each question.
# Each question must have exactly one selected alternative, giving a total of 1.
  all(tapply(d$choice, d$choice_set, sum) == 1)
)

# 11. Keep the finished table under its analysis name (original line 91) ----
# Later files use the name hb_data for this completed table.
# With the supplied files, it has 40,980 alternative rows and 45 columns.
# Those rows represent 13,660 questions, each with three alternatives.
hb_data <- d

# LOOK: this is the complete combined table, including the five added columns.
if (interactive()) {
  View(hb_data, title = "11 - Complete combined camera data")
}


# 12. Print a short completion summary (original lines 93-95) ----
# cat prints a message. nrow counts rows and ncol counts columns.
# \n starts a new line; sep = "" avoids adding extra spaces.
cat("\nCombined camera data: ", nrow(hb_data), " rows and ",
    ncol(hb_data), " columns.\n", sep = "")

# Count the alternative rows belonging to each usage situation and print them.
print(table(hb_data$scenario))


# 13. See the actual product inputs selected for later modelling ----
# These are the first six alternative rows, restricted to our 22 input columns.
# A 0/1 value describes a camera feature. It is not a learned preference weight.
# price100 is the numerical price divided by 100.
preview_model_inputs <- head(hb_data[, cscc_predictors, drop = FALSE], 6)
if (interactive()) {
  View(preview_model_inputs, title = "13 - Product values the model will use")
}

# WHAT WE HAVE BUILT
# hb_data: the combined observations, with English names and useful new columns.
# cscc_predictors: the names of the 22 inputs selected for the later model.
# cscc_coefficient_dictionary: the meaning of each of those inputs.
# preview_... objects: small learning tables, not new estimation results.
#
# The five added data columns are:
# scenario, choice_set, price, price100, and camera_offer.
#
# This file reads the original CSVs without rewriting them.
# It does not save model files or estimate preferences.
# Next, 01_prepare.R will arrange choices and camera inputs by respondent ID.

