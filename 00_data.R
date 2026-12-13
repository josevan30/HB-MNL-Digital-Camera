# Stage 00: name the variables, read the three CSVs, and combine the data.
# Start here when studying the analysis. Run in the folder containing the CSVs.
# No fitted models or previous R objects are needed.

cscc_english_names <- c(
  "respondent_id", "task", "product",
  "camera_type_digital", "camera_type_dslr",
  "lens_fixed", "lens_interchangeable",
  "resolution_3mp", "resolution_5mp", "resolution_8mp",
  "resolution_10mp", "resolution_12mp",
  "optical_zoom_3x", "optical_zoom_8x", "optical_zoom_12x",
  "display_2_5inch", "display_2_7inch", "display_3inch",
  "shooting_modes_5_manual", "shooting_modes_5",
  "shooting_modes_10", "shooting_modes_20",
  "video_no", "video_yes",
  "shutter_lag_0_2s", "shutter_lag_0_5s", "shutter_lag_0_8s",
  "power_standard_battery", "power_rechargeable",
  "weight_115g", "weight_170g", "weight_250g", "weight_550g",
  "price_130", "price_200", "price_330", "price_550", "price_700",
  "none", "choice"
)

cscc_predictors <- c(
  "camera_offer", "camera_type_dslr", "lens_interchangeable",
  "resolution_5mp", "resolution_8mp", "resolution_10mp", "resolution_12mp",
  "optical_zoom_8x", "optical_zoom_12x",
  "display_2_7inch", "display_3inch",
  "shooting_modes_5", "shooting_modes_10", "shooting_modes_20",
  "video_yes", "shutter_lag_0_5s", "shutter_lag_0_8s",
  "power_rechargeable", "weight_170g", "weight_250g", "weight_550g",
  "price100"
)

cscc_coefficient_dictionary <- data.frame(
  predictor = cscc_predictors,
  Attribute = c(
    "Camera constant", "Camera type", "Lens",
    rep("Resolution", 4), rep("Optical zoom", 2),
    rep("Display size", 2), rep("Shooting modes", 3),
    "Video", rep("Shutter lag", 2), "Power",
    rep("Weight", 3), "Price"
  ),
  Comparison = c(
    "Reference camera at price zero versus buy neither",
    "DSLR versus digital", "Interchangeable versus fixed",
    "5 MP versus 3 MP", "8 MP versus 3 MP",
    "10 MP versus 3 MP", "12 MP versus 3 MP",
    "8x versus 3x", "12x versus 3x",
    "2.7 inch versus 2.5 inch", "3 inch versus 2.5 inch",
    "5 modes versus 5 modes + manual",
    "10 modes versus 5 modes + manual",
    "20 modes versus 5 modes + manual",
    "Yes versus no", "0.5 s versus 0.2 s", "0.8 s versus 0.2 s",
    "Rechargeable versus standard battery",
    "170 g versus 115 g", "250 g versus 115 g", "550 g versus 115 g",
    "An increase of 100 survey price units"
  ),
  stringsAsFactors = FALSE
)

# Read the files using their exact names in the working folder.
raw <- list(
  read.csv("digi2_conjoint1.csv", fileEncoding = "latin1"),
  read.csv("digi3_conjoint1.csv", fileEncoding = "latin1"),
  read.csv("digi4_conjoint1.csv", fileEncoding = "latin1")
)

source_names <- names(raw[[1]])
stopifnot(length(source_names) == length(cscc_english_names))
name_map <- setNames(cscc_english_names, source_names)
renamed <- lapply(raw, function(d) {
  stopifnot(!anyDuplicated(names(d)), setequal(names(d), source_names))
  names(d) <- name_map[names(d)]
  d[, cscc_english_names, drop = FALSE]
})
usages <- c("Day Trip", "Big Event", "Both Usages")
for (j in seq_along(renamed)) renamed[[j]]$scenario <- usages[j]
d <- do.call(rbind, renamed)
d$scenario <- factor(d$scenario)
d$choice_set <- interaction(d$scenario, d$respondent_id, d$task, drop = TRUE)
d$price <- with(d,
  price_130 * 130 + price_200 * 200 + price_330 * 330 +
    price_550 * 550 + price_700 * 700
)
d$price100 <- d$price / 100
d$camera_offer <- 1 - d$none
stopifnot(
  !anyNA(d), all(table(d$choice_set) == 3),
  all(tapply(d$choice, d$choice_set, sum) == 1)
)
hb_data <- d

cat("\nCombined camera data: ", nrow(hb_data), " rows and ",
    ncol(hb_data), " columns.\n", sep = "")
print(table(hb_data$scenario))

