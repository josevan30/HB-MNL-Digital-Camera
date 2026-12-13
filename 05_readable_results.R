# Stage 05: present the results created by stages 00 through 04.
# The functions below format the tables and calculate a probability illustration.
# They are used in THIS stage; study them after the estimation and checks.

cscc_market_probability <- function(X, bundle, draws_per_run = 100L) {
  # Lecture anchors: Mixed Logit example lines 183-190 and 270-279.
  # Average logit probabilities across individual coefficients and draws.
  # Subtracting the maximum utility improves numerical stability without
  # changing the probabilities (First MNL example lines 233-237).
  stopifnot(identical(colnames(X), bundle$predictors), nrow(X) == 3L)
  per_run <- lapply(bundle$models, function(fit) {
    stopifnot(dim(fit$betadraw)[2] == ncol(X))
    stored <- seq_len(dim(fit$betadraw)[3]) * bundle$settings$keep
    later <- which(stored > 6000L)
    if (!length(later)) stop("No draws remain after the current initial cutoff.")
    take <- later[unique(round(seq(
      1L, length(later), length.out = min(draws_per_run, length(later))
    )))]
    # Rows of B are respondent-by-draw combinations, columns are coefficients.
    b <- fit$betadraw[, , take, drop = FALSE]
    B <- matrix(aperm(b, c(1L, 3L, 2L)), ncol = ncol(X))
    u <- X %*% t(B)
    u <- sweep(u, 2L, apply(u, 2L, max), "-")
    e <- exp(u)
    p <- sweep(e, 2L, colSums(e), "/")
    rowMeans(p)
  })
  probability <- colMeans(do.call(rbind, per_run))
  stopifnot(all(is.finite(probability)), abs(sum(probability) - 1) < 1e-10)
  probability
}

cscc_decode_profile <- function(row) {
  if (row$none == 1) return(rep("Not applicable", 11L))
  level <- function(columns, labels) {
    active <- which(as.numeric(unlist(
      row[1, columns, drop = FALSE], use.names = FALSE
    )) == 1)
    if (length(active) != 1L) stop("A camera attribute has ambiguous coding.")
    labels[active]
  }
  c(
    level(c("camera_type_digital", "camera_type_dslr"), c("Digital", "DSLR")),
    level(c("lens_fixed", "lens_interchangeable"), c("Fixed", "Interchangeable")),
    level(paste0("resolution_", c(3, 5, 8, 10, 12), "mp"), paste(c(3, 5, 8, 10, 12), "MP")),
    level(paste0("optical_zoom_", c(3, 8, 12), "x"), paste0(c(3, 8, 12), "x")),
    level(c("display_2_5inch", "display_2_7inch", "display_3inch"), c("2.5 inch", "2.7 inch", "3 inch")),
    level(c("shooting_modes_5_manual", "shooting_modes_5", "shooting_modes_10", "shooting_modes_20"),
      c("5 modes + manual", "5 modes", "10 modes", "20 modes")),
    level(c("video_no", "video_yes"), c("No", "Yes")),
    level(c("shutter_lag_0_2s", "shutter_lag_0_5s", "shutter_lag_0_8s"), c("0.2 s", "0.5 s", "0.8 s")),
    level(c("power_standard_battery", "power_rechargeable"), c("Standard battery", "Rechargeable")),
    level(paste0("weight_", c(115, 170, 250, 550), "g"), paste(c(115, 170, 250, 550), "g")),
    as.character(row$price)
  )
}

cscc_html_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

cscc_html_table <- function(d, digits = 3L) {
  if (is.null(d) || !nrow(d)) return("<p>No table available.</p>")
  cells <- lapply(d, function(x) {
    if (is.numeric(x)) {
      x <- ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
    }
    cscc_html_escape(x)
  })
  rows <- vapply(seq_len(nrow(d)), function(i) {
    values <- vapply(cells, function(col) col[i], character(1))
    paste0("<tr><td>", paste(values, collapse = "</td><td>"), "</td></tr>")
  }, character(1))
  paste0(
    '<div class="table-wrap"><table><thead><tr><th>',
    paste(cscc_html_escape(names(d)), collapse = "</th><th>"),
    "</th></tr></thead><tbody>", paste(rows, collapse = ""),
    "</tbody></table></div>"
  )
}

# Use the tables already produced in stages 03 and 04.
# No pre-existing summary CSV files are needed.
cscc_pop <- hb_population_summary
cscc_ind <- hb_price_summary
cscc_diag <- hb_diagnostics
cscc_scores <- hb_validation_scores
cscc_by_usage <- hb_validation_by_usage
cscc_predictions <- hb_validation_predictions
cscc_overview <- hb_diagnostic_overview

if (!is.null(cscc_scores)) names(cscc_scores) <- c(
  "Model", "Choice screens", "Accuracy (%)", "Mean log loss", "Brier score"
)
if (!is.null(cscc_by_usage)) names(cscc_by_usage) <- c(
  "Usage", "Model", "Choice screens", "Accuracy (%)", "Mean log loss", "Brier score"
)
if (!is.null(cscc_overview)) names(cscc_overview) <- c(
  "Runs", "Later draws per run", "Quantities checked", "Maximum R-hat",
  "Minimum bulk ESS", "Minimum tail ESS", "R-hat flags", "ESS flags"
)

# A regression-style table of population mean preferences.
cscc_keys <- sub("^population_mean__", "", cscc_pop$variable)
cscc_order <- match(cscc_predictors, cscc_keys)
if (anyNA(cscc_order)) stop("The preference CSV does not contain the expected 22 coefficients.")
cscc_pop <- cscc_pop[cscc_order, , drop = FALSE]
cscc_sign <- ifelse(cscc_pop$q025 > 0, "Positive mean supported",
  ifelse(cscc_pop$q975 < 0, "Negative mean supported", "Sign uncertain"))
HB_readable_coefficients <- data.frame(
  Attribute = cscc_coefficient_dictionary$Attribute,
  Comparison = cscc_coefficient_dictionary$Comparison,
  Posterior_mean = cscc_pop$mean,
  Posterior_SD = cscc_pop$sd,
  Lower_95 = cscc_pop$q025,
  Upper_95 = cscc_pop$q975,
  Sign = cscc_sign,
  Diagnostic_status = cscc_screen_status(cscc_pop),
  stringsAsFactors = FALSE
)
names(HB_readable_coefficients) <- c(
  "Attribute", "Comparison", "Posterior mean", "Posterior SD",
  "Lower 95%", "Upper 95%", "Sign", "Diagnostic status"
)

# Individual price estimates: their intervals describe uncertainty for each ID.
cscc_ids <- cscc_ind$respondent_id
if (is.numeric(cscc_ids)) cscc_ids <- formatC(cscc_ids, format = "f", digits = 0)
HB_readable_individual_prices <- data.frame(
  ID = as.character(cscc_ids),
  Price_coefficient = cscc_ind$mean,
  Lower_95 = cscc_ind$q025,
  Upper_95 = cscc_ind$q975,
  Probability_negative_percent = 100 * cscc_ind$probability_negative,
  Diagnostic_status = cscc_screen_status(cscc_ind),
  stringsAsFactors = FALSE
)
names(HB_readable_individual_prices) <- c(
  "ID", "Price coefficient", "Lower 95%", "Upper 95%",
  "Probability coefficient is negative (%)", "Diagnostic status"
)
cscc_sorted <- order(cscc_ind$mean)
cscc_examples <- cscc_sorted[unique(round(seq(
  1L, length(cscc_sorted), length.out = 5L
)))]
cscc_heterogeneity <- cscc_diag[
  cscc_diag$variable == "sample_price_sd",
  c("mean", "q025", "q975", "rhat", "ess_bulk", "ess_tail"),
  drop = FALSE
]
names(cscc_heterogeneity) <- c(
  "Estimated spread", "Lower 95%", "Upper 95%", "R-hat", "Bulk ESS", "Tail ESS"
)

# One observed set of camera specifications and the model's choice probabilities.
# Prefer a held-out screen so its respondent-specific probability is already saved.
HB_example_profiles <- NULL
HB_example_probabilities <- NULL
HB_example_price_change <- NULL
cscc_example_note <- ""
cscc_market_note <- ""
cscc_example_error <- NULL
tryCatch({
  cscc_camera <- hb_data
  if (!is.null(cscc_predictions) && nrow(cscc_predictions)) {
    demo <- cscc_predictions[1, , drop = FALSE]
    keep <- cscc_camera$respondent_id == demo$respondent_id &
      as.character(cscc_camera$scenario) == demo$scenario &
      cscc_camera$task == demo$task
    individual_probability <- as.numeric(unlist(demo[1, c(
      "probability_camera_1", "probability_camera_2", "probability_buy_neither"
    )], use.names = FALSE))
  } else {
    first <- cscc_camera[1, , drop = FALSE]
    keep <- cscc_camera$respondent_id == first$respondent_id &
      cscc_camera$scenario == first$scenario & cscc_camera$task == first$task
    individual_probability <- NULL
  }
  screen <- cscc_camera[keep, , drop = FALSE]
  screen <- screen[order(screen$product), , drop = FALSE]
  stopifnot(nrow(screen) == 3L, all(screen$product == 1:3))
  HB_example_profiles <- data.frame(
    Attribute = c(
      "Camera type", "Lens", "Resolution", "Optical zoom", "Display size",
      "Shooting modes", "Video", "Shutter lag", "Power", "Weight",
      "Price (survey units)"
    ),
    Camera_1 = cscc_decode_profile(screen[1, , drop = FALSE]),
    Camera_2 = cscc_decode_profile(screen[2, , drop = FALSE]),
    Buy_neither = cscc_decode_profile(screen[3, , drop = FALSE]),
    stringsAsFactors = FALSE
  )
  names(HB_example_profiles) <- c("Attribute", "Camera 1", "Camera 2", "Buy neither")
  HB_example_probabilities <- data.frame(
    Alternative = c("Camera 1", "Camera 2", "Buy neither"),
    Recorded_choice_on_screen = ifelse(screen$choice == 1, "Selected", ""),
    stringsAsFactors = FALSE
  )
  names(HB_example_probabilities)[2] <- "Recorded choice on this screen"
  if (!is.null(individual_probability)) {
    HB_example_probabilities[["This ID's held-out probability (%)"]] <-
      100 * individual_probability
  }
  cscc_example_note <- paste(
    "Specifications from ID", formatC(screen$respondent_id[1], format = "f", digits = 0),
    "| Usage:", as.character(screen$scenario[1]), "| Task:", screen$task[1]
  )

  # A market illustration across all ID groups, with equal weight per ID.
  bundle <- list(
    models = hb_runs, predictors = hb_predictors, settings = hb_main_settings
  )
  X_market <- as.matrix(screen[, cscc_predictors, drop = FALSE])
  p_original <- cscc_market_probability(X_market, bundle, draws_per_run = 100L)
  HB_example_probabilities[["Sample-average illustration (%)"]] <- 100 * p_original

  # Change only Camera 1's price to an adjacent experimentally observed level.
  price_levels <- c(130, 200, 330, 550, 700)
  original_price <- screen$price[1]
  price_position <- match(original_price, price_levels)
  if (!is.na(price_position)) {
    new_price <- if (price_position > 1L) {
      price_levels[price_position - 1L]
    } else {
      price_levels[price_position + 1L]
    }
    X_changed <- X_market
    X_changed[1, match("price100", cscc_predictors)] <- new_price / 100
    p_changed <- cscc_market_probability(X_changed, bundle, draws_per_run = 100L)
    HB_example_price_change <- data.frame(
      Alternative = c("Camera 1", "Camera 2", "Buy neither"),
      Original_probability_percent = 100 * p_original,
      Changed_probability_percent = 100 * p_changed,
      Difference_percentage_points = 100 * (p_changed - p_original)
    )
    names(HB_example_price_change) <- c(
      "Alternative", paste0("Camera 1 price = ", original_price, ": probability (%)"),
      paste0("Camera 1 price = ", new_price, ": probability (%)"),
      "Difference (percentage points)"
    )
  }
  cscc_market_note <- paste(
    "The sample-average illustration gives equal weight to all",
    dim(bundle$models[[1]]$betadraw)[1],
    "ID groups and uses 100 later stored draws per run.",
    "It pools usage contexts under the current model.",
    "It is a hypothetical choice calculation, not an observed market share.",
    "The individual column refers to this ID only; it uses the previously saved",
    "held-out prediction, calculated with 500 draws per run."
  )
}, error = function(e) {
  cscc_example_error <<- conditionMessage(e)
})

# Write readable tables next to the existing results.
write.csv(HB_readable_coefficients,
  "CSCC_HB_Readable_Coefficients.csv", row.names = FALSE)
write.csv(HB_readable_individual_prices,
  "CSCC_HB_Readable_Individual_Prices.csv", row.names = FALSE)
if (!is.null(HB_example_profiles)) write.csv(HB_example_profiles,
  "CSCC_HB_Example_Camera_Profiles.csv", row.names = FALSE)
if (!is.null(HB_example_probabilities)) write.csv(HB_example_probabilities,
  "CSCC_HB_Example_Choice_Probabilities.csv", row.names = FALSE)
if (!is.null(HB_example_price_change)) write.csv(HB_example_price_change,
  "CSCC_HB_Example_Price_Change.csv", row.names = FALSE)

cscc_sections <- c(
  "<h1>HB-MNL: readable results</h1>",
  "<p class='subtitle'>Your estimated preferences and the choice probabilities they imply</p>",
  "<div class='notice'><strong>Current status: preliminary.</strong> The model is fitted. Inspect the numerical diagnostics before final interpretation. Matching IDs across usage files are assumed to identify the same person. Standard MNL comparison and final pricing decisions remain part of the group project.</div>",
  "<h2>1. Preference coefficients: the regression-style table</h2>",
  "<p>These are the <strong>population mean preference coefficients</strong>. Each individual ID also has its own estimated coefficients. Positive means favor the listed level relative to its reference; negative means favor the reference on average. These are utility coefficients, rather than percentage changes in purchase probability.</p>",
  "<p><strong>Posterior mean</strong> is the estimated average effect. <strong>Posterior SD</strong> and the <strong>95% credible interval</strong> describe uncertainty about that average. They do not measure the spread of consumers' individual tastes. <strong>Review</strong> marks an outstanding R-hat or effective-sample-size flag.</p>",
  cscc_html_table(HB_readable_coefficients),
  "<p>The camera constant is an intercept at the reference features and price zero. Interpret it as part of the complete utility expression; price zero is outside the camera prices observed in this study.</p>",
  "<h2>2. From camera specifications to choice probabilities</h2>",
  "<p>For each ID and stored draw, the model multiplies each feature by its coefficient, adds those contributions to obtain utility, and converts the three utilities into probabilities with exp(utility) / sum(exp(utility)). The calculation includes buy neither. We then average probabilities across draws and, for the sample-average illustration, across IDs.</p>",
  paste0("<p><strong>", cscc_html_escape(cscc_example_note), "</strong></p>"),
  cscc_html_table(HB_example_profiles),
  cscc_html_table(HB_example_probabilities, digits = 2L),
  paste0("<p>", cscc_html_escape(cscc_market_note), "</p>"),
  "<p>A choice probability describes uncertainty. The option with the highest probability need not be the option selected on one particular screen. The recorded choice belongs to the single ID shown above.</p>",
  "<h3>One change: adjust only Camera 1's price</h3>",
  "<p>The configurations and Camera 2's price stay fixed. Only Camera 1's price changes. These are sample-average illustrative predictions; they do not optimize price.</p>",
  cscc_html_table(HB_example_price_change, digits = 2L),
  "<h2>3. The heterogeneous part: individual price coefficients</h2>",
  "<p>Below are five examples selected across the ordered individual posterior mean price coefficients. They illustrate the output structure and uncertainty; they are not established consumer segments.</p>",
  cscc_html_table(HB_readable_individual_prices[cscc_examples, , drop = FALSE]),
  "<details><summary>Open the complete individual price table</summary>",
  cscc_html_table(HB_readable_individual_prices), "</details>",
  "<h3>Estimated spread of latent price coefficients across the sample</h3>",
  "<p>This summarizes the across-ID standard deviation computed separately at each posterior draw. It describes variation among latent individual coefficients under the current model. A positive estimate alone is not a formal test against a homogeneous model.</p>",
  cscc_html_table(cscc_heterogeneity),
  "<h2>4. Held-out prediction performance</h2>",
  "<p>Higher accuracy and lower log loss/Brier score are better. These scores assess new tasks for IDs represented in training. Comparison with Person B's standard MNL still needs the same held-out screens and compatible predictor coding.</p>",
  cscc_html_table(cscc_scores),
  "<details><summary>Performance by usage situation</summary>",
  cscc_html_table(cscc_by_usage), "</details>",
  "<h2>5. Numerical checks and remaining work</h2>",
  "<p>The numerical diagnostics check the sampling algorithm. They are separate from the preference and probability tables above. Good held-out scores do not remove outstanding convergence flags. Review the flagged results before final interpretations or pricing recommendations.</p>",
  cscc_html_table(cscc_overview),
  "<p>The current model uses one normal distribution of individual coefficients and a linear price effect in utility. Explicit usage interactions have not been added. This report organizes the existing analysis; it does not change or refit the model.</p>",
  "<p class='footer'>Generated from your existing R results. All preference and simulation results remain conditional on the stated model, coding, grouping, and market assumptions.</p>"
)
if (!is.null(cscc_example_error)) {
  cscc_sections <- append(cscc_sections, paste0(
    "<div class='notice'><strong>Example calculation needs attention:</strong> ",
    cscc_html_escape(cscc_example_error),
    ". The available coefficient tables above are still displayed.</div>"
  ), after = 1L)
}
cscc_html <- paste0(
  "<!doctype html><html><head><meta charset='utf-8'>",
  "<meta name='viewport' content='width=device-width, initial-scale=1'>",
  "<title>HB-MNL readable results</title><style>",
  "body{font-family:Arial,sans-serif;color:#17212b;background:#f4f6f8;margin:0;line-height:1.55}",
  "main{max-width:1280px;margin:32px auto;background:white;padding:30px;border-radius:12px}",
  "h1{font-size:30px;margin:0}h2{font-size:23px;margin-top:34px;border-top:1px solid #dfe5eb;padding-top:24px}",
  "h3{font-size:18px}.subtitle{color:#536273;font-size:17px}",
  ".notice{padding:14px 18px;background:#fff2cf;border-left:4px solid #c78c00;margin:20px 0}",
  ".table-wrap{overflow-x:auto;margin:18px 0}table{border-collapse:collapse;width:100%;font-size:14px}",
  "th,td{text-align:left;padding:9px 11px;border-bottom:1px solid #dde4ea;vertical-align:top}",
  "th{background:#e8eff5;color:#17364e}tbody tr:nth-child(even){background:#f8fafc}",
  "summary{cursor:pointer;font-weight:bold;padding:10px;background:#eef3f8}",
  ".footer{font-size:13px;color:#536273}@media print{body{background:white}main{margin:0;padding:0}}",
  "</style></head><body><main>", paste(cscc_sections, collapse = "\n"),
  "</main></body></html>"
)
cscc_report_path <- "CSCC_HB_Readable_Results.html"
writeLines(enc2utf8(cscc_html), cscc_report_path, useBytes = TRUE)
cat("\nREADABLE COEFFICIENT TABLE\n")
print(HB_readable_coefficients, row.names = FALSE, digits = 4)
cat("\nEXAMPLE CHOICE PROBABILITIES\n")
print(HB_example_probabilities, row.names = FALSE, digits = 4)
cat("\nReadable report saved at:\n", cscc_report_path, "\n")
cat("Reporting finished. Open the HTML report to read the tables.\n")
cscc_report_absolute <- normalizePath(cscc_report_path, winslash = "/", mustWork = TRUE)
cscc_file_prefix <- if (grepl("^[A-Za-z]:", cscc_report_absolute)) "file:///" else "file://"
cscc_report_url <- paste0(cscc_file_prefix, utils::URLencode(cscc_report_absolute, reserved = FALSE))
if (interactive()) try(utils::browseURL(cscc_report_url), silent = TRUE)
