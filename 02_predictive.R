# =============================================================================
# DSCI 726 OPERATIONAL ANALYTICS
# PREDICTIVE ANALYSIS — SEOUL BIKE SHARING DEMAND
# Project: Hourly Bicycle Demand Prediction and Optimal Bicycle Availability
# Author: Vincent Mutungi
#
# Purpose:
#   Predict one-hour-ahead bicycle rental demand during functioning periods.
#   The script compares simple historical benchmarks with supervised-learning
#   models using a chronological validation period.
#
# Models:
#   1. Daily seasonal naive      (demand 24 hours earlier)
#   2. Weekly seasonal naive     (demand 168 hours earlier)
#   3. Multiple Linear Regression
#   4. Random Forest
#   5. Gradient Boosting
#
# Validation design:
#   Training   : through August 31, 2018
#   Validation : September 1, 2018 through November 30, 2018
#
# Important modeling choices:
#   - Lagged predictors are created BEFORE non-functioning hours are removed.
#     Therefore Lag1, Lag24, and Lag168 represent true elapsed clock hours.
#   - Model fitting uses functioning hours only because closure zeros do not
#     represent customer demand.
#   - Each validation prediction is one-step-ahead: the previous observed
#     demand is available when Lag1 is used.
#   - Future predictions beyond the dataset would also require future weather
#     and calendar inputs; this script does not invent those inputs.
# =============================================================================


# =============================================================================
# SECTION 0 — PROJECT SETUP
# =============================================================================

getwd()
# Run from the repository root.
# Install once if needed:
# install.packages(c(
#   "dplyr", "tidyr", "ggplot2", "lubridate", "zoo",
#   "randomForest", "gbm", "car", "corrplot",
#   "flextable", "officer", "scales"
# ))

required.packages <- c(
  "dplyr", "tidyr", "ggplot2", "lubridate", "zoo",
  "randomForest", "gbm", "car", "corrplot",
  "flextable", "officer", "scales"
)

missing.packages <- setdiff(
  required.packages,
  rownames(installed.packages())
)

if (length(missing.packages) > 0) {
  stop(
    paste(
      "Install the following packages before running the script:",
      paste(missing.packages, collapse = ", ")
    )
  )
}

library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(zoo)
library(randomForest)
library(gbm)
library(car)
library(corrplot)
library(flextable)
library(officer)
library(scales)

set.seed(726)

data.file <- "SeoulBikeData.csv"

for (d in c(
  "outputs/predictive/plots",
  "outputs/predictive/tables",
  "outputs/predictive/data",
  "outputs/predictive/models",
  "outputs/predictive/report"
)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

plots.dir  <- "outputs/predictive/plots/"
tables.dir <- "outputs/predictive/tables/"
data.dir   <- "outputs/predictive/data/"
models.dir <- "outputs/predictive/models/"
report.dir <- "outputs/predictive/report/"

plot.theme <- theme_minimal(base_size = 11)


# =============================================================================
# SECTION 1 — HELPER FUNCTIONS
# =============================================================================

# Save a report-ready flextable as CSV and DOCX.
save_table <- function(df, stem, caption, footer = NULL) {
  write.csv(
    df,
    file.path(tables.dir, paste0(stem, ".csv")),
    row.names = FALSE,
    na = ""
  )

  ft <- flextable(df) |>
    set_caption(caption) |>
    bold(part = "header") |>
    bg(part = "header", bg = "#2C3E50") |>
    color(part = "header", color = "white") |>
    valign(valign = "center", part = "all") |>
    autofit()

  if (!is.null(footer)) {
    ft <- ft |> add_footer_lines(footer)
  }

  save_as_docx(
    ft,
    path = file.path(tables.dir, paste0(stem, ".docx"))
  )

  invisible(df)
}


# Save a ggplot as a high-resolution PNG.
save_plot <- function(p, filename, width = 10, height = 5.5, dpi = 300) {
  path <- file.path(plots.dir, filename)

  ggsave(
    filename = path,
    plot = p,
    width = width,
    height = height,
    dpi = dpi,
    bg = "white"
  )

  path
}


# Demand cannot be negative. Keep continuous predictions for evaluation.
clamp_prediction <- function(x) {
  pmax(as.numeric(x), 0)
}


# Calculate common predictive-accuracy measures.
model_metrics <- function(actual, predicted) {
  actual <- as.numeric(actual)
  predicted <- as.numeric(predicted)

  ok <- complete.cases(actual, predicted)
  actual <- actual[ok]
  predicted <- predicted[ok]

  error <- actual - predicted

  rmse <- sqrt(mean(error^2))
  mae  <- mean(abs(error))

  # Functioning-hour demand is positive, so ordinary MAPE is defined.
  mape <- mean(abs(error / actual)) * 100

  sse <- sum(error^2)
  sst <- sum((actual - mean(actual))^2)
  r2  <- 1 - sse / sst

  data.frame(
    RMSE = rmse,
    MAE = mae,
    MAPE = mape,
    R2 = r2
  )
}


# Convert a fitted-model VIF result to a clean table.
vif_table <- function(model) {
  v <- car::vif(model)

  if (is.matrix(v)) {
    out <- data.frame(
      Term = rownames(v),
      GVIF = v[, 1],
      Df = v[, 2],
      Adjusted.GVIF = v[, 3],
      row.names = NULL
    )
  } else {
    out <- data.frame(
      Term = names(v),
      VIF = as.numeric(v),
      row.names = NULL
    )
  }

  out
}


# Create a table of high pairwise correlations among numeric predictors.
high_correlation_pairs <- function(data, variables, threshold = 0.80) {
  cm <- cor(
    data[, variables],
    use = "pairwise.complete.obs",
    method = "pearson"
  )

  idx <- which(
    abs(cm) >= threshold & upper.tri(cm),
    arr.ind = TRUE
  )

  if (nrow(idx) == 0) {
    return(data.frame(
      Predictor.1 = NA_character_,
      Predictor.2 = NA_character_,
      Correlation = NA_real_,
      Abs.Correlation = NA_real_,
      Review = paste0("No numeric predictor pairs reached |r| >= ", threshold)
    ))
  }

  out <- data.frame(
    Predictor.1 = rownames(cm)[idx[, 1]],
    Predictor.2 = colnames(cm)[idx[, 2]],
    Correlation = cm[idx],
    Abs.Correlation = abs(cm[idx])
  ) |>
    arrange(desc(Abs.Correlation)) |>
    mutate(
      Review = ifelse(
        Abs.Correlation >= 0.90,
        "Strong redundancy review required",
        "Review for possible redundancy"
      )
    )

  out
}


# Extract Random Forest permutation importance.
rf_importance_table <- function(model) {
  imp <- randomForest::importance(model)

  if (is.matrix(imp)) {
    if ("%IncMSE" %in% colnames(imp)) {
      score <- imp[, "%IncMSE"]
    } else {
      score <- imp[, 1]
    }
  } else {
    score <- imp
  }

  data.frame(
    Predictor = names(score),
    Importance = as.numeric(score),
    row.names = NULL
  ) |>
    arrange(desc(Importance))
}


# Extract Gradient Boosting relative influence.
gbm_importance_table <- function(model) {
  summary(model, plotit = FALSE) |>
    transmute(
      Predictor = var,
      Importance = rel.inf
    ) |>
    arrange(desc(Importance))
}


# =============================================================================
# SECTION 2 — IMPORT AND PREPARE THE COMPLETE HOURLY SERIES
# =============================================================================

bike.raw <- read.csv(
  data.file,
  stringsAsFactors = FALSE,
  fileEncoding = "latin1",
  check.names = FALSE
)

names(bike.raw) <- c(
  "Date",
  "Rented.Bike.Count",
  "Hour",
  "Temperature.C",
  "Humidity.Pct",
  "Wind.Speed.ms",
  "Visibility.10m",
  "Dew.Point.C",
  "Solar.Radiation.MJm2",
  "Rainfall.mm",
  "Snowfall.cm",
  "Season",
  "Holiday",
  "Functioning.Day"
)

bike <- bike.raw

bike$Date <- as.Date(
  bike$Date,
  format = "%d/%m/%Y"
)

bike$DateTime <- as.POSIXct(
  paste(
    format(bike$Date, "%Y-%m-%d"),
    sprintf("%02d:00:00", bike$Hour)
  ),
  format = "%Y-%m-%d %H:%M:%S",
  tz = "Asia/Seoul"
)

bike <- bike |>
  arrange(DateTime)

# Validate the hourly sequence before creating lags.
hour.gaps <- diff(as.numeric(bike$DateTime)) / 3600

if (any(hour.gaps != 1)) {
  stop("The source data are not a complete hourly sequence. Review DateTime before modeling.")
}

# Calendar fields.
bike <- bike |>
  mutate(
    Month.Num = month(Date),
    Day.Of.Week = factor(
      as.character(
        wday(
          Date,
          label = TRUE,
          abbr = FALSE,
          week_start = 1
        )
      ),
      levels = c(
        "Monday", "Tuesday", "Wednesday", "Thursday",
        "Friday", "Saturday", "Sunday"
      )
    ),
    Holiday = factor(Holiday),
    Season = factor(
      Season,
      levels = c("Winter", "Spring", "Summer", "Autumn")
    ),
    Functioning.Day = factor(
      Functioning.Day,
      levels = c("Yes", "No")
    )
  )

# Cyclical time variables.
bike <- bike |>
  mutate(
    Hour.Sin = sin(2 * pi * Hour / 24),
    Hour.Cos = cos(2 * pi * Hour / 24),
    Month.Sin = sin(2 * pi * Month.Num / 12),
    Month.Cos = cos(2 * pi * Month.Num / 12)
  )

# Zero-inflated precipitation transformations.
bike <- bike |>
  mutate(
    Rain.Flag = as.integer(Rainfall.mm > 0),
    Rain.Log = log1p(Rainfall.mm),
    Snow.Flag = as.integer(Snowfall.cm > 0),
    Snow.Log = log1p(Snowfall.cm)
  )

# Lagged demand predictors are created on the COMPLETE hourly sequence.
# This is essential: Lag24 must mean 24 elapsed hours, not 24 functioning rows.
bike <- bike |>
  mutate(
    Lag1 = lag(Rented.Bike.Count, 1),
    Lag24 = lag(Rented.Bike.Count, 24),
    Lag168 = lag(Rented.Bike.Count, 168),
    Rolling24 = zoo::rollmeanr(
      lag(Rented.Bike.Count, 1),
      k = 24,
      fill = NA
    )
  )

# Keep only functioning periods for customer-demand modeling.
model.data <- bike |>
  filter(Functioning.Day == "Yes") |>
  drop_na(
    Lag1,
    Lag24,
    Lag168,
    Rolling24
  )

# Save the prepared modeling data.
write.csv(
  model.data,
  file.path(data.dir, "predictive_modeling_data.csv"),
  row.names = FALSE
)


# =============================================================================
# SECTION 3 — PREDICTOR DESIGN AND MODEL FORMULA
# =============================================================================

# Predictors intentionally removed:
# - Dew.Point.C: highly correlated with Temperature.C in descriptive analysis.
# - Functioning.Day: constant after restricting to functioning periods.
# - Raw Rainfall/Snowfall: represented by occurrence + log(amount).
# - Season: month sine/cosine provide a continuous annual-seasonality encoding.
# - Weekend: redundant with Day.Of.Week.
removed.predictors <- data.frame(
  Variable = c(
    "Dew.Point.C",
    "Functioning.Day",
    "Rainfall.mm",
    "Snowfall.cm",
    "Season",
    "Weekend"
  ),
  Decision = c(
    "Removed",
    "Removed",
    "Replaced",
    "Replaced",
    "Not included",
    "Not included"
  ),
  Reason = c(
    "High correlation with Temperature.C; reduce redundancy and multicollinearity.",
    "No variation after modeling sample is restricted to functioning hours.",
    "Represented using Rain.Flag and Rain.Log because rainfall is zero-inflated.",
    "Represented using Snow.Flag and Snow.Log because snowfall is zero-inflated.",
    "Annual seasonality represented with Month.Sin and Month.Cos.",
    "Day.Of.Week already contains weekend information."
  )
)

save_table(
  removed.predictors,
  "table01_predictor_decisions",
  "Table 1: Predictor Inclusion and Removal Decisions"
)

predictor.vars <- c(
  "Temperature.C",
  "Humidity.Pct",
  "Wind.Speed.ms",
  "Visibility.10m",
  "Solar.Radiation.MJm2",
  "Rain.Flag",
  "Rain.Log",
  "Snow.Flag",
  "Snow.Log",
  "Hour.Sin",
  "Hour.Cos",
  "Month.Sin",
  "Month.Cos",
  "Day.Of.Week",
  "Holiday",
  "Lag1",
  "Lag24",
  "Lag168",
  "Rolling24"
)

model.formula <- as.formula(
  paste(
    "Rented.Bike.Count ~",
    paste(predictor.vars, collapse = " + ")
  )
)

transformation.table <- data.frame(
  Transformation = c(
    "Functioning-hours subset",
    "Hour sine/cosine",
    "Month sine/cosine",
    "Rain occurrence flag",
    "log(1 + rainfall)",
    "Snow occurrence flag",
    "log(1 + snowfall)",
    "Lag 1 hour",
    "Lag 24 hours",
    "Lag 168 hours",
    "Trailing 24-hour mean",
    "Nonnegative prediction floor"
  ),
  Purpose = c(
    "Model customer demand rather than structural closure zeros.",
    "Represent daily cyclicality without treating 23:00 and 00:00 as distant.",
    "Represent smooth annual seasonality.",
    "Separate whether rainfall occurred from the amount.",
    "Reduce extreme right-skew in positive rainfall amounts.",
    "Separate whether snowfall occurred from the amount.",
    "Reduce extreme right-skew in positive snowfall amounts.",
    "Capture immediate one-hour demand persistence.",
    "Capture same-hour daily recurrence.",
    "Capture same-hour weekly recurrence.",
    "Capture recent demand level using only information available before hour t.",
    "Prevent impossible negative bicycle-demand predictions."
  )
)

save_table(
  transformation.table,
  "table02_transformations",
  "Table 2: Predictive Data Transformations"
)


# =============================================================================
# SECTION 4 — CHRONOLOGICAL TRAINING / VALIDATION SPLIT
# =============================================================================

validation.start <- as.Date("2018-09-01")

train.data <- model.data |>
  filter(Date < validation.start)

valid.data <- model.data |>
  filter(Date >= validation.start)

if (nrow(train.data) == 0 || nrow(valid.data) == 0) {
  stop("Training or validation set is empty. Check validation.start.")
}

split.summary <- data.frame(
  Set = c("Training", "Validation"),
  Start.Date = c(
    as.character(min(train.data$Date)),
    as.character(min(valid.data$Date))
  ),
  End.Date = c(
    as.character(max(train.data$Date)),
    as.character(max(valid.data$Date))
  ),
  Observations = c(
    nrow(train.data),
    nrow(valid.data)
  )
)

save_table(
  split.summary,
  "table03_train_validation_split",
  "Table 3: Chronological Training and Validation Split",
  "The validation period is later in time than every training observation."
)

# Visualize the split using daily average demand to keep the figure readable.
split.plot.data <- model.data |>
  group_by(Date) |>
  summarise(
    Mean.Demand = mean(Rented.Bike.Count),
    .groups = "drop"
  ) |>
  mutate(
    Sample = ifelse(Date < validation.start, "Training", "Validation")
  )

p.split <- ggplot(
  split.plot.data,
  aes(x = Date, y = Mean.Demand, linetype = Sample)
) +
  geom_line(linewidth = 0.7) +
  geom_vline(
    xintercept = as.numeric(validation.start),
    linetype = 2
  ) +
  labs(
    title = "Chronological Training and Validation Split",
    subtitle = "Daily mean functioning-hour bicycle demand",
    x = "Date",
    y = "Average Rented Bike Count",
    linetype = "Sample"
  ) +
  plot.theme

fig01 <- save_plot(
  p.split,
  "fig01_train_validation_split.png",
  width = 10,
  height = 5
)


# =============================================================================
# SECTION 5 — COLLINEARITY REVIEW
# =============================================================================

# Pairwise-correlation review for numeric predictors used by non-LR methods.
numeric.model.predictors <- c(
  "Temperature.C",
  "Humidity.Pct",
  "Wind.Speed.ms",
  "Visibility.10m",
  "Solar.Radiation.MJm2",
  "Rain.Flag",
  "Rain.Log",
  "Snow.Flag",
  "Snow.Log",
  "Hour.Sin",
  "Hour.Cos",
  "Month.Sin",
  "Month.Cos",
  "Lag1",
  "Lag24",
  "Lag168",
  "Rolling24"
)

high.cor.pairs <- high_correlation_pairs(
  train.data,
  numeric.model.predictors,
  threshold = 0.80
) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 4)
    )
  )

save_table(
  high.cor.pairs,
  "table04_pairwise_correlations",
  "Table 4: Numeric Predictor Pairs with |r| >= 0.80"
)

cor.matrix <- cor(
  train.data[, numeric.model.predictors],
  use = "pairwise.complete.obs"
)

png(
  file.path(plots.dir, "fig02_predictor_correlation_heatmap.png"),
  width = 2600,
  height = 2200,
  res = 300
)

corrplot(
  cor.matrix,
  method = "color",
  type = "upper",
  tl.cex = 0.75,
  tl.srt = 45,
  diag = TRUE,
  mar = c(0, 0, 2, 0),
  title = "Pairwise Correlation of Numeric Predictors — Training Data"
)

dev.off()

fig02 <- file.path(
  plots.dir,
  "fig02_predictor_correlation_heatmap.png"
)


# =============================================================================
# SECTION 6 — MODEL 1 AND 2: SEASONAL-NAIVE BENCHMARKS
# =============================================================================

# Daily benchmark: same clock hour one day earlier.
train.pred.daily <- clamp_prediction(train.data$Lag24)
valid.pred.daily <- clamp_prediction(valid.data$Lag24)

# Weekly benchmark: same clock hour one week earlier.
train.pred.weekly <- clamp_prediction(train.data$Lag168)
valid.pred.weekly <- clamp_prediction(valid.data$Lag168)


# =============================================================================
# SECTION 7 — MODEL 3: MULTIPLE LINEAR REGRESSION
# =============================================================================

fit.lm <- lm(
  model.formula,
  data = train.data
)

train.pred.lm <- clamp_prediction(
  predict(fit.lm, newdata = train.data)
)

valid.pred.lm <- clamp_prediction(
  predict(fit.lm, newdata = valid.data)
)

saveRDS(
  fit.lm,
  file.path(models.dir, "linear_regression_training.rds")
)

# VIF/GVIF applies to the linear-regression model.
lm.vif <- vif_table(fit.lm) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 4)
    )
  )

save_table(
  lm.vif,
  "table05_linear_regression_vif",
  "Table 5: Linear Regression VIF / Adjusted GVIF"
)

# Coefficient table for interpretation.
lm.coef <- as.data.frame(summary(fit.lm)$coefficients)
lm.coef$Term <- rownames(lm.coef)
rownames(lm.coef) <- NULL

lm.coef <- lm.coef |>
  select(
    Term,
    Estimate,
    `Std. Error`,
    `t value`,
    `Pr(>|t|)`
  ) |>
  mutate(
    across(
      c(Estimate, `Std. Error`, `t value`),
      ~ round(.x, 4)
    )
  )

save_table(
  lm.coef,
  "table06_linear_regression_coefficients",
  "Table 6: Multiple Linear Regression Coefficients"
)


# =============================================================================
# SECTION 8 — MODEL 4: RANDOM FOREST
# =============================================================================

rf.mtry <- max(
  2,
  floor(length(predictor.vars) / 3)
)

fit.rf <- randomForest(
  formula = model.formula,
  data = train.data,
  ntree = 500,
  mtry = rf.mtry,
  importance = TRUE,
  na.action = na.omit
)

train.pred.rf <- clamp_prediction(
  predict(fit.rf, newdata = train.data)
)

valid.pred.rf <- clamp_prediction(
  predict(fit.rf, newdata = valid.data)
)

saveRDS(
  fit.rf,
  file.path(models.dir, "random_forest_training.rds")
)

rf.settings <- data.frame(
  Parameter = c("Trees", "mtry", "Importance"),
  Value = c(500, rf.mtry, "Permutation + node purity")
)

save_table(
  rf.settings,
  "table07_random_forest_settings",
  "Table 7: Random Forest Model Settings"
)


# =============================================================================
# SECTION 9 — MODEL 5: GRADIENT BOOSTING
# =============================================================================

gbm.trees <- 1200
gbm.depth <- 4
gbm.shrinkage <- 0.03

fit.gbm <- gbm(
  formula = model.formula,
  data = train.data,
  distribution = "gaussian",
  n.trees = gbm.trees,
  interaction.depth = gbm.depth,
  shrinkage = gbm.shrinkage,
  n.minobsinnode = 10,
  bag.fraction = 0.70,
  train.fraction = 1.0,
  verbose = FALSE
)

train.pred.gbm <- clamp_prediction(
  predict(
    fit.gbm,
    newdata = train.data,
    n.trees = gbm.trees,
    type = "response"
  )
)

valid.pred.gbm <- clamp_prediction(
  predict(
    fit.gbm,
    newdata = valid.data,
    n.trees = gbm.trees,
    type = "response"
  )
)

saveRDS(
  fit.gbm,
  file.path(models.dir, "gradient_boosting_training.rds")
)

gbm.settings <- data.frame(
  Parameter = c(
    "Trees",
    "Interaction depth",
    "Shrinkage",
    "Minimum observations per node",
    "Bag fraction"
  ),
  Value = c(
    gbm.trees,
    gbm.depth,
    gbm.shrinkage,
    10,
    0.70
  )
)

save_table(
  gbm.settings,
  "table08_gradient_boosting_settings",
  "Table 8: Gradient Boosting Model Settings"
)


# =============================================================================
# SECTION 10 — MODEL PERFORMANCE COMPARISON
# =============================================================================

model.predictions <- list(
  "Daily Seasonal Naive" = list(
    train = train.pred.daily,
    valid = valid.pred.daily
  ),
  "Weekly Seasonal Naive" = list(
    train = train.pred.weekly,
    valid = valid.pred.weekly
  ),
  "Multiple Linear Regression" = list(
    train = train.pred.lm,
    valid = valid.pred.lm
  ),
  "Random Forest" = list(
    train = train.pred.rf,
    valid = valid.pred.rf
  ),
  "Gradient Boosting" = list(
    train = train.pred.gbm,
    valid = valid.pred.gbm
  )
)

comparison <- bind_rows(
  lapply(names(model.predictions), function(model.name) {
    train.metrics <- model_metrics(
      train.data$Rented.Bike.Count,
      model.predictions[[model.name]]$train
    )

    valid.metrics <- model_metrics(
      valid.data$Rented.Bike.Count,
      model.predictions[[model.name]]$valid
    )

    data.frame(
      Model = model.name,
      Train.RMSE = train.metrics$RMSE,
      Train.MAE = train.metrics$MAE,
      Train.MAPE = train.metrics$MAPE,
      Train.R2 = train.metrics$R2,
      Valid.RMSE = valid.metrics$RMSE,
      Valid.MAE = valid.metrics$MAE,
      Valid.MAPE = valid.metrics$MAPE,
      Valid.R2 = valid.metrics$R2
    )
  })
) |>
  mutate(
    Rank.RMSE = rank(Valid.RMSE, ties.method = "min"),
    Rank.MAE = rank(Valid.MAE, ties.method = "min")
  ) |>
  arrange(Rank.RMSE) |>
  mutate(
    across(
      c(
        Train.RMSE,
        Train.MAE,
        Train.MAPE,
        Valid.RMSE,
        Valid.MAE,
        Valid.MAPE
      ),
      ~ round(.x, 2)
    ),
    across(
      c(Train.R2, Valid.R2),
      ~ round(.x, 4)
    )
  )

save_table(
  comparison,
  "table09_model_comparison",
  "Table 9: Predictive Model Performance Comparison",
  paste(
    "Primary model-selection criterion: validation RMSE.",
    "MAE is secondary; MAPE is supplementary because percentage error",
    "can be unstable during low-demand hours."
  )
)

# Comparison chart for RMSE and MAE.
comparison.long <- comparison |>
  select(Model, Valid.RMSE, Valid.MAE) |>
  pivot_longer(
    cols = c(Valid.RMSE, Valid.MAE),
    names_to = "Metric",
    values_to = "Error"
  ) |>
  mutate(
    Metric = recode(
      Metric,
      Valid.RMSE = "RMSE",
      Valid.MAE = "MAE"
    )
  )

p.comparison <- ggplot(
  comparison.long,
  aes(x = reorder(Model, Error), y = Error, fill = Metric)
) +
  geom_col(
    position = "dodge"
  ) +
  coord_flip() +
  labs(
    title = "Validation Error by Predictive Method",
    subtitle = "Lower values indicate better out-of-sample performance",
    x = NULL,
    y = "Bicycles per Hour",
    fill = "Metric"
  ) +
  plot.theme

fig03 <- save_plot(
  p.comparison,
  "fig03_model_comparison_rmse_mae.png",
  width = 9,
  height = 5.5
)


# =============================================================================
# SECTION 11 — SAVE ALL VALIDATION PREDICTIONS
# =============================================================================

validation.predictions <- valid.data |>
  select(
    DateTime,
    Date,
    Hour,
    Rented.Bike.Count
  ) |>
  mutate(
    Daily.Naive = valid.pred.daily,
    Weekly.Naive = valid.pred.weekly,
    Linear.Regression = valid.pred.lm,
    Random.Forest = valid.pred.rf,
    Gradient.Boosting = valid.pred.gbm
  )

write.csv(
  validation.predictions,
  file.path(data.dir, "validation_predictions_all_models.csv"),
  row.names = FALSE
)


# =============================================================================
# SECTION 12 — SELECT BEST MODEL BY VALIDATION RMSE
# =============================================================================

best.model <- comparison$Model[1]
best.rmse <- comparison$Valid.RMSE[1]
best.mae <- comparison$Valid.MAE[1]
best.mape <- comparison$Valid.MAPE[1]
best.r2 <- comparison$Valid.R2[1]

best.valid.pred <- switch(
  best.model,
  "Daily Seasonal Naive" = valid.pred.daily,
  "Weekly Seasonal Naive" = valid.pred.weekly,
  "Multiple Linear Regression" = valid.pred.lm,
  "Random Forest" = valid.pred.rf,
  "Gradient Boosting" = valid.pred.gbm
)

best.train.pred <- switch(
  best.model,
  "Daily Seasonal Naive" = train.pred.daily,
  "Weekly Seasonal Naive" = train.pred.weekly,
  "Multiple Linear Regression" = train.pred.lm,
  "Random Forest" = train.pred.rf,
  "Gradient Boosting" = train.pred.gbm
)

selection.summary <- data.frame(
  Selection.Item = c(
    "Selected model",
    "Primary criterion",
    "Validation RMSE",
    "Validation MAE",
    "Validation MAPE",
    "Validation R-squared",
    "Validation period"
  ),
  Result = c(
    best.model,
    "Lowest validation RMSE",
    best.rmse,
    best.mae,
    paste0(best.mape, "%"),
    best.r2,
    paste(
      min(valid.data$Date),
      "to",
      max(valid.data$Date)
    )
  )
)

save_table(
  selection.summary,
  "table10_selected_model",
  "Table 10: Selected Predictive Model"
)


# =============================================================================
# SECTION 13 — SELECTED-MODEL VALIDATION DIAGNOSTICS
# =============================================================================

selected.validation <- valid.data |>
  select(
    DateTime,
    Date,
    Hour,
    Day.Of.Week,
    Holiday,
    Rented.Bike.Count
  ) |>
  mutate(
    Predicted = best.valid.pred,
    Residual = Rented.Bike.Count - Predicted,
    Absolute.Error = abs(Residual)
  )

write.csv(
  selected.validation,
  file.path(data.dir, "selected_model_validation_predictions.csv"),
  row.names = FALSE
)

# Actual vs predicted across the full validation period.
p.actual.pred <- ggplot(
  selected.validation,
  aes(x = DateTime)
) +
  geom_line(
    aes(y = Rented.Bike.Count, linetype = "Actual"),
    linewidth = 0.55
  ) +
  geom_line(
    aes(y = Predicted, linetype = "Predicted"),
    linewidth = 0.55
  ) +
  labs(
    title = paste0(best.model, " — Validation: Actual vs Predicted"),
    x = "Date",
    y = "Rented Bike Count",
    linetype = NULL
  ) +
  plot.theme

fig04 <- save_plot(
  p.actual.pred,
  "fig04_selected_actual_vs_predicted.png",
  width = 12,
  height = 5
)

# Zoom to the final 14 validation days.
zoom.start <- max(selected.validation$DateTime) - days(14)

p.actual.pred.zoom <- selected.validation |>
  filter(DateTime >= zoom.start) |>
  ggplot(aes(x = DateTime)) +
  geom_line(
    aes(y = Rented.Bike.Count, linetype = "Actual"),
    linewidth = 0.7
  ) +
  geom_line(
    aes(y = Predicted, linetype = "Predicted"),
    linewidth = 0.7
  ) +
  labs(
    title = paste0(best.model, " — Final 14 Validation Days"),
    x = "Date / Time",
    y = "Rented Bike Count",
    linetype = NULL
  ) +
  plot.theme

fig05 <- save_plot(
  p.actual.pred.zoom,
  "fig05_selected_actual_vs_predicted_zoom.png",
  width = 12,
  height = 5
)

# Predicted versus actual.
p.scatter <- ggplot(
  selected.validation,
  aes(x = Rented.Bike.Count, y = Predicted)
) +
  geom_point(alpha = 0.25, size = 0.8) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = 2
  ) +
  labs(
    title = paste0(best.model, " — Predicted vs Actual"),
    subtitle = "Dashed line represents perfect prediction",
    x = "Actual Rented Bike Count",
    y = "Predicted Rented Bike Count"
  ) +
  plot.theme

fig06 <- save_plot(
  p.scatter,
  "fig06_selected_predicted_vs_actual.png",
  width = 6.5,
  height = 6
)

# Residuals over time.
p.resid <- ggplot(
  selected.validation,
  aes(x = DateTime, y = Residual)
) +
  geom_point(alpha = 0.30, size = 0.7) +
  geom_hline(
    yintercept = 0,
    linetype = 2
  ) +
  labs(
    title = paste0(best.model, " — Validation Residuals"),
    x = "Date",
    y = "Actual - Predicted"
  ) +
  plot.theme

fig07 <- save_plot(
  p.resid,
  "fig07_selected_residuals_over_time.png",
  width = 10,
  height = 5
)

# Residual autocorrelation.
png(
  file.path(plots.dir, "fig08_selected_residual_acf.png"),
  width = 2400,
  height = 1500,
  res = 250
)

acf(
  selected.validation$Residual,
  lag.max = 168,
  main = paste0(best.model, " — Validation Residual ACF"),
  xlab = "Lag (hours)"
)

dev.off()

fig08 <- file.path(
  plots.dir,
  "fig08_selected_residual_acf.png"
)

# Error by hour: useful for operational interpretation.
hour.error <- selected.validation |>
  group_by(Hour) |>
  summarise(
    MAE = mean(Absolute.Error),
    RMSE = sqrt(mean(Residual^2)),
    N = n(),
    .groups = "drop"
  )

save_table(
  hour.error |>
    mutate(
      MAE = round(MAE, 2),
      RMSE = round(RMSE, 2)
    ),
  "table11_error_by_hour",
  "Table 11: Selected Model Validation Error by Hour"
)

p.hour.error <- ggplot(
  hour.error,
  aes(x = Hour, y = MAE)
) +
  geom_col() +
  scale_x_continuous(
    breaks = 0:23
  ) +
  labs(
    title = paste0(best.model, " — Mean Absolute Error by Hour"),
    x = "Hour of Day",
    y = "MAE (Bicycles)"
  ) +
  plot.theme

fig09 <- save_plot(
  p.hour.error,
  "fig09_selected_mae_by_hour.png",
  width = 9,
  height = 5
)


# =============================================================================
# SECTION 14 — FEATURE IMPORTANCE / MODEL INTERPRETATION
# =============================================================================

rf.importance <- rf_importance_table(fit.rf)

save_table(
  rf.importance |>
    mutate(Importance = round(Importance, 3)),
  "table12_random_forest_importance",
  "Table 12: Random Forest Predictor Importance"
)

p.rf.imp <- rf.importance |>
  slice_head(n = 15) |>
  ggplot(
    aes(
      x = reorder(Predictor, Importance),
      y = Importance
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Random Forest — Top Predictor Importance",
    x = NULL,
    y = "Permutation Importance"
  ) +
  plot.theme

fig10 <- save_plot(
  p.rf.imp,
  "fig10_random_forest_importance.png",
  width = 8,
  height = 6
)

gbm.importance <- gbm_importance_table(fit.gbm)

save_table(
  gbm.importance |>
    mutate(Importance = round(Importance, 3)),
  "table13_gradient_boosting_importance",
  "Table 13: Gradient Boosting Relative Influence"
)

p.gbm.imp <- gbm.importance |>
  slice_head(n = 15) |>
  ggplot(
    aes(
      x = reorder(Predictor, Importance),
      y = Importance
    )
  ) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Gradient Boosting — Top Predictor Relative Influence",
    x = NULL,
    y = "Relative Influence"
  ) +
  plot.theme

fig11 <- save_plot(
  p.gbm.imp,
  "fig11_gradient_boosting_importance.png",
  width = 8,
  height = 6
)


# =============================================================================
# SECTION 15 — REFIT SELECTED MODEL ON ALL ELIGIBLE FUNCTIONING HOURS
# =============================================================================

# Refit only after model selection. This follows the validation-first logic used
# in the prior forecasting project. These full-data fitted values are not a
# second independent validation result.
if (best.model == "Multiple Linear Regression") {

  final.model <- lm(
    model.formula,
    data = model.data
  )

  final.fitted <- clamp_prediction(
    predict(final.model, newdata = model.data)
  )

} else if (best.model == "Random Forest") {

  final.model <- randomForest(
    formula = model.formula,
    data = model.data,
    ntree = 500,
    mtry = rf.mtry,
    importance = TRUE,
    na.action = na.omit
  )

  final.fitted <- clamp_prediction(
    predict(final.model, newdata = model.data)
  )

} else if (best.model == "Gradient Boosting") {

  final.model <- gbm(
    formula = model.formula,
    data = model.data,
    distribution = "gaussian",
    n.trees = gbm.trees,
    interaction.depth = gbm.depth,
    shrinkage = gbm.shrinkage,
    n.minobsinnode = 10,
    bag.fraction = 0.70,
    train.fraction = 1.0,
    verbose = FALSE
  )

  final.fitted <- clamp_prediction(
    predict(
      final.model,
      newdata = model.data,
      n.trees = gbm.trees,
      type = "response"
    )
  )

} else if (best.model == "Daily Seasonal Naive") {

  final.model <- NULL
  final.fitted <- clamp_prediction(model.data$Lag24)

} else {

  final.model <- NULL
  final.fitted <- clamp_prediction(model.data$Lag168)
}

if (!is.null(final.model)) {
  saveRDS(
    final.model,
    file.path(
      models.dir,
      "selected_model_refit_full_data.rds"
    )
  )
}

full.fitted.output <- model.data |>
  select(
    DateTime,
    Date,
    Hour,
    Rented.Bike.Count
  ) |>
  mutate(
    Selected.Model = best.model,
    Fitted.Demand = final.fitted,
    Estimate.Type = "Full-data fitted value after model selection"
  )

write.csv(
  full.fitted.output,
  file.path(data.dir, "selected_model_full_data_fitted_values.csv"),
  row.names = FALSE
)

# The validation predictions are the preferred unbiased demand estimates for
# demonstrating the downstream prescriptive model.
prescriptive.input <- selected.validation |>
  transmute(
    DateTime,
    Hour,
    Actual.Demand = Rented.Bike.Count,
    Predicted.Demand = Predicted,
    Prediction.Source = paste0(
      best.model,
      " chronological validation prediction"
    )
  )

write.csv(
  prescriptive.input,
  file.path(data.dir, "prescriptive_input_validation_predictions.csv"),
  row.names = FALSE
)


# =============================================================================
# SECTION 16 — METHODS TRIED / MEMO FACT TABLE
# =============================================================================

methods.table <- data.frame(
  Method = c(
    "Daily Seasonal Naive",
    "Weekly Seasonal Naive",
    "Multiple Linear Regression",
    "Random Forest",
    "Gradient Boosting"
  ),
  Type = c(
    "Benchmark",
    "Benchmark",
    "Supervised regression",
    "Ensemble supervised learning",
    "Boosted supervised learning"
  ),
  Purpose = c(
    "Test whether yesterday's same-hour demand is an adequate predictor.",
    "Test whether last week's same-hour demand is an adequate predictor.",
    "Provide an interpretable linear benchmark with engineered predictors.",
    "Capture nonlinearities and interactions without specifying them manually.",
    "Capture nonlinear structure through sequentially boosted regression trees."
  )
)

save_table(
  methods.table,
  "table14_methods_tried",
  "Table 14: Predictive Methods Tried"
)

key.findings <- data.frame(
  Finding = c(
    "Modeling target",
    "Modeling unit",
    "Training observations",
    "Validation observations",
    "Training period",
    "Validation period",
    "Primary evaluation metric",
    "Selected model",
    "Selected validation RMSE",
    "Selected validation MAE",
    "Selected validation MAPE",
    "Selected validation R-squared",
    "Linear-model collinearity diagnostic",
    "Non-LR collinearity diagnostic",
    "Prescriptive handoff file"
  ),
  Result = c(
    "One-hour-ahead Rented Bike Count",
    "Functioning system hour",
    format(nrow(train.data), big.mark = ","),
    format(nrow(valid.data), big.mark = ","),
    paste(min(train.data$Date), "to", max(train.data$Date)),
    paste(min(valid.data$Date), "to", max(valid.data$Date)),
    "Validation RMSE",
    best.model,
    best.rmse,
    best.mae,
    paste0(best.mape, "%"),
    best.r2,
    "VIF / adjusted GVIF",
    "Pairwise Pearson correlations",
    "prescriptive_input_validation_predictions.csv"
  )
)

save_table(
  key.findings,
  "table15_key_predictive_findings",
  "Table 15: Key Predictive Findings for the Memorandum"
)


# =============================================================================
# SECTION 17 — REPRODUCIBILITY / RUN SUMMARY
# =============================================================================

run.summary <- data.frame(
  Item = c(
    "Source observations",
    "Eligible modeling observations",
    "Training observations",
    "Validation observations",
    "Random seed",
    "Selected model",
    "Selected validation RMSE"
  ),
  Value = c(
    nrow(bike),
    nrow(model.data),
    nrow(train.data),
    nrow(valid.data),
    726,
    best.model,
    best.rmse
  )
)

save_table(
  run.summary,
  "table16_run_summary",
  "Table 16: Predictive Analysis Run Summary"
)

sink(
  file.path(report.dir, "R_session_info.txt")
)
print(sessionInfo())
sink()

cat("\n============================================================\n")
cat("PREDICTIVE ANALYSIS COMPLETE\n")
cat("============================================================\n")
cat("Training observations   :", nrow(train.data), "\n")
cat("Validation observations :", nrow(valid.data), "\n")
cat("Selected model          :", best.model, "\n")
cat("Validation RMSE         :", best.rmse, "\n")
cat("Validation MAE          :", best.mae, "\n")
cat("Validation MAPE         :", best.mape, "%\n")
cat("Validation R-squared    :", best.r2, "\n")
cat("------------------------------------------------------------\n")
cat("Tables :", normalizePath(tables.dir, mustWork = FALSE), "\n")
cat("Plots  :", normalizePath(plots.dir, mustWork = FALSE), "\n")
cat("Data   :", normalizePath(data.dir, mustWork = FALSE), "\n")
cat("Models :", normalizePath(models.dir, mustWork = FALSE), "\n")
cat("============================================================\n")

# End of predictive-analysis script
