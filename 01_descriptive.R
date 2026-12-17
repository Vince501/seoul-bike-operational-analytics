# =============================================================================
# DSCI 726 OPERATIONAL ANALYTICS
# DESCRIPTIVE ANALYSIS — SEOUL BIKE SHARING DEMAND
# Project: Hourly Bicycle Demand Prediction and Optimal Bicycle Availability
# Author: Vincent Mutungi
#
# Purpose:
#   Build a complete descriptive-analysis output package for the DSCI 726
#   descriptive-analysis memorandum. Covers data acquisition and validation,
#   descriptive statistics, dispersion, distribution charts, correlations,
#   outliers (z-score and 1.5×IQR), high leverage/influence, missing data,
#   temporal/categorical patterns, and report-ready outputs.
#
# IMPORTANT:
#   1. Put "SeoulBikeData.csv" in your R working directory.
#   2. The original CSV uses Latin-1 encoding because of the degree symbol.
#   3. Do NOT automatically delete flagged outliers — review and explain them.
#   4. Non-functioning hours are structural zero-demand periods, not missing data.
# =============================================================================


# =============================================================================
# SECTION 0 — PROJECT SETUP
# =============================================================================

getwd()
# Run from the repository root.
# Uncomment once if needed:
# install.packages(c(
#   "dplyr", "tidyr", "ggplot2", "lubridate", "flextable",
#   "officer", "corrplot", "scales"
# ))

library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(flextable)
library(officer)
library(corrplot)
library(scales)

# ---- File and output folders ----
data.file <- "SeoulBikeData.csv"

for (d in c("outputs/descriptive/plots",  "outputs/descriptive/tables",
            "outputs/descriptive/data",   "outputs/descriptive/report")) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

plots.dir  <- "outputs/descriptive/plots/"
tables.dir <- "outputs/descriptive/tables/"
data.dir   <- "outputs/descriptive/data/"
report.dir <- "outputs/descriptive/report/"


# =============================================================================
# SECTION 1 — HELPERS AND CANONICAL VARIABLE DEFINITIONS
# =============================================================================

# ---- Shared plot theme: one definition, used everywhere ----
plot_theme <- theme_minimal(base_size = 11)

# ---- Round all numeric columns in a data frame ----
round_df <- function(df, digits = 2) {
  df |> mutate(across(where(is.numeric), ~round(.x, digits)))
}

# ---- Consistent report-ready flextable style ----
make_ft <- function(df, caption, footer = NULL) {
  ft <- flextable(df) |>
    set_caption(caption) |>
    bold(part = "header") |>
    bg(part = "header", bg = "#2C3E50") |>
    color(part = "header", color = "white") |>
    valign(valign = "center", part = "all") |>
    autofit()
  if (!is.null(footer)) ft <- ft |> add_footer_lines(footer)
  ft
}

# ---- Save table as CSV and DOCX ----
save_table <- function(df, stem, caption, footer = NULL) {
  write.csv(df, file.path(tables.dir, paste0(stem, ".csv")), row.names = FALSE, na = "")
  save_as_docx(make_ft(df, caption, footer), path = file.path(tables.dir, paste0(stem, ".docx")))
  invisible(df)
}

# ---- Save ggplot as high-resolution PNG ----
save_plot <- function(p, filename, width = 9, height = 5.5, dpi = 300) {
  out <- file.path(plots.dir, filename)
  ggsave(filename = out, plot = p, width = width, height = height, dpi = dpi, bg = "white")
  out
}

# ---- Descriptive statistics for a set of numeric variables ----
numeric_summary <- function(data, variables) {
  bind_rows(lapply(variables, function(v) {
    x       <- data[[v]]
    x.valid <- x[!is.na(x)]
    x.mean  <- mean(x.valid)
    x.sd    <- sd(x.valid)
    skew    <- if (length(x.valid) > 2 && !is.na(x.sd) && x.sd > 0)
      mean(((x.valid - x.mean) / x.sd)^3) else NA_real_
    data.frame(
      Variable = v,
      N        = length(x.valid),
      Missing  = sum(is.na(x)),
      Minimum  = min(x.valid),
      Q1       = unname(quantile(x.valid, 0.25)),
      Median   = median(x.valid),
      Mean     = x.mean,
      Q3       = unname(quantile(x.valid, 0.75)),
      Maximum  = max(x.valid),
      SD       = x.sd,
      IQR      = IQR(x.valid),
      Range    = max(x.valid) - min(x.valid),
      Skewness = skew,
      check.names = FALSE
    )
  }))
}

# ---- Grouped demand summary ----
group_demand_summary <- function(data, group.variable) {
  data |>
    group_by(Level = as.character(.data[[group.variable]])) |>
    summarise(
      N             = n(),
      Mean.Demand   = mean(Rented.Bike.Count, na.rm = TRUE),
      Median.Demand = median(Rented.Bike.Count, na.rm = TRUE),
      SD.Demand     = sd(Rented.Bike.Count, na.rm = TRUE),
      Min.Demand    = min(Rented.Bike.Count, na.rm = TRUE),
      Q1.Demand     = quantile(Rented.Bike.Count, 0.25, na.rm = TRUE),
      Q3.Demand     = quantile(Rented.Bike.Count, 0.75, na.rm = TRUE),
      Max.Demand    = max(Rented.Bike.Count, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(Group.Variable = group.variable, .before = 1)
}

# ---- P-value formatter for report tables ----
# Extremely small p-values can underflow to zero in R. For reporting,
# values below 2.2e-16 are shown using the conventional threshold.
format_p <- function(p) {
  ifelse(
    is.na(p),
    NA_character_,
    ifelse(p < 2.2e-16, "< 2.2e-16",
           formatC(p, digits = 4, format = "e"))
  )
}

# ---- Pearson response-correlation table ----
response_correlations <- function(data, predictors, label) {
  bind_rows(lapply(predictors, function(v) {
    x   <- data[[v]]
    y   <- data$Rented.Bike.Count
    ok  <- complete.cases(x, y)
    tst <- cor.test(y[ok], x[ok], method = "pearson")
    r   <- unname(tst$estimate)

    data.frame(
      Dataset   = label,
      Predictor = v,
      Pearson.r = r,
      Abs.r     = abs(r),
      p.value   = tst$p.value,
      Meets.r50 = ifelse(abs(r) >= 0.50, "Yes", "No"),
      Direction = ifelse(r >= 0, "Positive", "Negative"),
      stringsAsFactors = FALSE
    )
  })) |>
    arrange(desc(Abs.r))
}

# ---- Canonical variable sets — single source of truth ----
# All other variable lists are derived from these two.
numeric.predictors <- c(
  "Hour", "Temperature.C", "Humidity.Pct", "Wind.Speed.ms",
  "Visibility.10m", "Dew.Point.C", "Solar.Radiation.MJm2",
  "Rainfall.mm", "Snowfall.cm"
)
numeric.vars     <- c("Rented.Bike.Count", numeric.predictors)
categorical.vars <- c("Season", "Holiday", "Functioning.Day", "Weekend", "Month", "Day.Of.Week")
group.vars       <- c("Hour", "Season", "Month", "Day.Of.Week", "Holiday", "Functioning.Day", "Weekend")


# =============================================================================
# SECTION 2 — IMPORT AND INSPECT
# =============================================================================

# Latin-1 encoding is required for the degree symbol in the original headers.
bike.raw <- read.csv(
  data.file, stringsAsFactors = FALSE,
  fileEncoding = "latin1", check.names = FALSE
)

head(bike.raw)
str(bike.raw)
dim(bike.raw)

names(bike.raw) <- c(
  "Date", "Rented.Bike.Count", "Hour",
  "Temperature.C", "Humidity.Pct", "Wind.Speed.ms", "Visibility.10m",
  "Dew.Point.C", "Solar.Radiation.MJm2", "Rainfall.mm", "Snowfall.cm",
  "Season", "Holiday", "Functioning.Day"
)

bike <- bike.raw


# =============================================================================
# SECTION 3 — DATA CLEANING AND FEATURE ENGINEERING
# =============================================================================

# Date (source format: dd/mm/yyyy) and Seoul hourly timestamp.
bike$Date <- as.Date(bike$Date, format = "%d/%m/%Y")
bike$DateTime <- as.POSIXct(
  paste(format(bike$Date, "%Y-%m-%d"), sprintf("%02d:00:00", bike$Hour)),
  format = "%Y-%m-%d %H:%M:%S", tz = "Asia/Seoul"
)

# Validate date conversion.
sum(is.na(bike$Date))
range(bike$Date, na.rm = TRUE)

# Calendar features.
bike$Month.Num   <- month(bike$Date)
bike$Month       <- month(bike$Date, label = TRUE, abbr = TRUE)
bike$Day.Of.Week <- wday(bike$Date, label = TRUE, abbr = FALSE, week_start = 1)
bike$Weekend     <- factor(
  ifelse(bike$Day.Of.Week %in% c("Saturday", "Sunday"), "Weekend", "Weekday"),
  levels = c("Weekday", "Weekend")
)

# Ordered categorical factors.
bike$Season          <- factor(bike$Season, levels = c("Winter", "Spring", "Summer", "Autumn"))
bike$Holiday         <- factor(bike$Holiday)
bike$Functioning.Day <- factor(bike$Functioning.Day, levels = c("Yes", "No"))

# Binary flags (useful for checks; not required as final predictors).
bike$Holiday.Flag     <- as.integer(as.character(bike$Holiday)       == "Holiday")
bike$Functioning.Flag <- as.integer(as.character(bike$Functioning.Day) == "Yes")

# Structural zeros: zero rentals during non-functioning periods.
bike$Structural.Zero <- (
  bike$Rented.Bike.Count == 0 &
    as.character(bike$Functioning.Day) == "No"
)

# Analytical subsets.
bike.functioning    <- bike |> filter(Functioning.Day == "Yes")
bike.nonfunctioning <- bike |> filter(Functioning.Day == "No")

# Save cleaned copies for later project stages.
write.csv(bike,             file.path(data.dir, "SeoulBikeData_cleaned_full.csv"),      row.names = FALSE)
write.csv(bike.functioning, file.path(data.dir, "SeoulBikeData_functioning_hours.csv"), row.names = FALSE)


# =============================================================================
# SECTION 4 — DATA QUALITY OVERVIEW
# =============================================================================

# Completeness checks.
# Note: duplicate.rows is checked on bike.raw (as-received data), which is intentional.
missing.total       <- sum(is.na(bike.raw))
duplicate.rows      <- sum(duplicated(bike.raw))
duplicate.date.hour <- sum(duplicated(bike[, c("Date", "Hour")]))

expected.grid      <- crossing(Date = seq(min(bike$Date), max(bike$Date), by = "day"), Hour = 0:23)
missing.date.hours <- anti_join(expected.grid, select(bike, Date, Hour), by = c("Date", "Hour"))
extra.date.hours   <- bike |> count(Date, Hour, name = "Rows") |> filter(Rows > 1)

data.overview <- data.frame(
  Metric = c(
    "Observations", "Original Variables", "Start Date", "End Date",
    "Calendar Days Covered", "Expected Hourly Observations",
    "Missing Values", "Duplicate Full Rows", "Duplicate Date-Hour Combinations",
    "Missing Date-Hour Combinations", "Functioning Hours",
    "Non-Functioning Hours", "Structural Zero Hours"
  ),
  Value = c(
    format(nrow(bike), big.mark = ","),
    ncol(bike.raw),
    as.character(min(bike$Date)),
    as.character(max(bike$Date)),
    as.numeric(max(bike$Date) - min(bike$Date)) + 1,
    format(nrow(expected.grid), big.mark = ",", trim = TRUE),
    missing.total, duplicate.rows, duplicate.date.hour,
    nrow(missing.date.hours),
    format(nrow(bike.functioning), big.mark = ",", trim = TRUE),
    format(nrow(bike.nonfunctioning), big.mark = ",", trim = TRUE),
    format(sum(bike$Structural.Zero), big.mark = ",", trim = TRUE)
  )
)

data.overview
save_table(data.overview, "table01_data_overview",
           "Table 1: Seoul Bike Sharing Dataset Overview")

# Data dictionary.
data.dictionary <- data.frame(
  Variable = c(
    "Date", "Rented.Bike.Count", "Hour",
    "Temperature.C", "Humidity.Pct", "Wind.Speed.ms", "Visibility.10m",
    "Dew.Point.C", "Solar.Radiation.MJm2", "Rainfall.mm", "Snowfall.cm",
    "Season", "Holiday", "Functioning.Day"
  ),
  Role = c(
    "Time identifier", "Response",
    rep("Predictor", 9),
    "Categorical predictor", "Categorical predictor", "Operational predictor"
  ),
  Description = c(
    "Calendar date of the hourly observation",
    "Number of bicycles rented during the hour",
    "Hour of day, 0 through 23",
    "Air temperature in degrees Celsius",
    "Relative humidity percentage",
    "Wind speed in meters per second",
    "Visibility measured in units of 10 meters",
    "Dew point temperature in degrees Celsius",
    "Solar radiation in megajoules per square meter",
    "Rainfall in millimeters",
    "Snowfall in centimeters",
    "Season: Winter, Spring, Summer, or Autumn",
    "Holiday / No Holiday indicator",
    "Whether the bike-sharing system was functioning"
  )
)

save_table(data.dictionary, "table02_data_dictionary",
           "Table 2: Variable Definitions and Analytical Roles")

# Verify the structural-zero pattern.
functioning.zero.table <- bike |>
  mutate(Zero.Rentals = Rented.Bike.Count == 0) |>
  count(Functioning.Day, Zero.Rentals, name = "Hours") |>
  group_by(Functioning.Day) |>
  mutate(Percent.Within.Status = 100 * Hours / sum(Hours)) |>
  ungroup()

save_table(
  functioning.zero.table, "table03_functioning_zero_check",
  "Table 3: Zero Rentals by Functioning-Day Status",
  "Non-functioning zero rentals are structural closure periods, not missing observations."
)


# =============================================================================
# SECTION 5 — MISSING DATA IDENTIFICATION AND REMEDY
# =============================================================================

# Assess only the 14 source variables. Engineered fields are excluded.
missing.summary <- data.frame(
  Variable        = names(bike.raw),
  Data.Type       = sapply(bike.raw, function(x) class(x)[1]),
  Missing.Count   = sapply(bike.raw, function(x) sum(is.na(x))),
  Missing.Percent = sapply(bike.raw, function(x) mean(is.na(x)) * 100),
  stringsAsFactors = FALSE
) |>
  mutate(
    Suggested.Remedy = case_when(
      Missing.Count == 0                      ~ "None required",
      Data.Type %in% c("numeric", "integer")  ~
        "Investigate source; if imputation is justified, document a robust numerical method",
      TRUE ~
        "Investigate source; if imputation is justified, document a categorical method"
    )
  )

missing.summary
save_table(
  missing.summary, "table04_missing_data",
  "Table 4: Missing-Data Assessment",
  "The source dataset should not be automatically imputed. Any future remedy must be justified and documented."
)

if (sum(missing.summary$Missing.Count) == 0) {
  message("Missing-data result: no missing observations. No remedy is required.")
} else {
  warning("Missing values were detected. Investigate them before predictive modeling.")
}


# =============================================================================
# SECTION 6 — REQUIRED DESCRIPTIVE STATISTICS
# Measures of location, central tendency, and dispersion
# =============================================================================

# Compute once, round once — no repeated across() blocks.
descriptive.full        <- numeric_summary(bike,            numeric.vars) |> round_df(3)
descriptive.functioning <- numeric_summary(bike.functioning, numeric.vars) |> round_df(3)

descriptive.full
save_table(
  descriptive.full, "table05_descriptive_statistics_full",
  "Table 5: Descriptive Statistics — Full Dataset",
  "Includes operating and non-operating hours. Required statistics: min, Q1, median, mean, Q3, max, and SD."
)
save_table(
  descriptive.functioning, "table06_descriptive_statistics_functioning",
  "Table 6: Descriptive Statistics — Functioning Hours",
  "Functioning-hours statistics describe demand when customers could actually rent bicycles."
)


# =============================================================================
# SECTION 7 — CATEGORICAL FREQUENCIES AND GROUPED DEMAND
# =============================================================================

categorical.frequencies <- bind_rows(lapply(categorical.vars, function(v) {
  bike |>
    count(Level = as.character(.data[[v]]), name = "N") |>
    mutate(Variable = v, Percent = round(100 * N / sum(N), 2), .before = 1)
}))

save_table(categorical.frequencies, "table07_categorical_frequencies",
           "Table 7: Frequencies of Categorical and Calendar Variables")

grouped.demand <- bind_rows(lapply(group.vars, function(v) group_demand_summary(bike, v))) |>
  round_df(2)

save_table(grouped.demand, "table08_grouped_demand",
           "Table 8: Bicycle Demand by Time, Season, Holiday, and Operating Status")

# Focused summaries — also reused in Sections 9 and 14.
hour.summary <- bike.functioning |>
  group_by(Hour) |>
  summarise(
    N             = n(),
    Mean.Demand   = mean(Rented.Bike.Count),
    Median.Demand = median(Rented.Bike.Count),
    SD.Demand     = sd(Rented.Bike.Count),
    Max.Demand    = max(Rented.Bike.Count),
    .groups = "drop"
  ) |>
  round_df(2)

save_table(hour.summary, "table09_hourly_demand",
           "Table 9: Average Bicycle Demand by Hour — Functioning Hours")

season.summary <- bike.functioning |>
  group_by(Season) |>
  summarise(
    N             = n(),
    Mean.Demand   = mean(Rented.Bike.Count),
    Median.Demand = median(Rented.Bike.Count),
    SD.Demand     = sd(Rented.Bike.Count),
    Min.Demand    = min(Rented.Bike.Count),
    Max.Demand    = max(Rented.Bike.Count),
    .groups = "drop"
  ) |>
  round_df(2)

save_table(season.summary, "table10_seasonal_demand",
           "Table 10: Bicycle Demand by Season — Functioning Hours")


# =============================================================================
# SECTION 8 — DISTRIBUTION CHARTS
# Histogram · Cumulative frequency · Box plots · Scatter diagrams
# =============================================================================

# ---- Figure 1: Histogram ----
fig01 <- ggplot(bike.functioning, aes(x = Rented.Bike.Count)) +
  geom_histogram(bins = 40, boundary = 0, color = "white") +
  geom_vline(xintercept = mean(bike.functioning$Rented.Bike.Count),   linetype = 2, linewidth = 0.8) +
  geom_vline(xintercept = median(bike.functioning$Rented.Bike.Count), linetype = 3, linewidth = 0.8) +
  labs(
    title    = "Distribution of Hourly Bicycle Rentals",
    subtitle = "Functioning hours only; dashed = mean, dotted = median",
    x = "Rented Bike Count", y = "Number of Hours"
  ) + plot_theme

fig01 <- save_plot(fig01, "fig01_histogram_hourly_demand.png", width = 8, height = 5)

# ---- Figure 2: Cumulative frequency / ECDF ----
fig02 <- ggplot(bike.functioning, aes(x = Rented.Bike.Count)) +
  stat_ecdf(geom = "step", linewidth = 0.9) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Cumulative Distribution of Hourly Bicycle Rentals",
    x = "Rented Bike Count", y = "Cumulative Percentage of Functioning Hours"
  ) + plot_theme

fig02 <- save_plot(fig02, "fig02_cumulative_frequency_demand.png", width = 8, height = 5)

# ---- Figure 3: Overall demand box plot ----
fig03 <- ggplot(bike.functioning, aes(y = Rented.Bike.Count)) +
  geom_boxplot(width = 0.35, outlier.alpha = 0.35) +
  labs(title = "Box Plot of Hourly Bicycle Demand", x = NULL, y = "Rented Bike Count") +
  plot_theme

fig03 <- save_plot(fig03, "fig03_boxplot_hourly_demand.png", width = 6.5, height = 5)

# ---- Figure 4: Demand box plot by season ----
fig04 <- ggplot(bike.functioning, aes(x = Season, y = Rented.Bike.Count)) +
  geom_boxplot(outlier.alpha = 0.25) +
  labs(title = "Hourly Bicycle Demand by Season", x = "Season", y = "Rented Bike Count") +
  plot_theme

fig04 <- save_plot(fig04, "fig04_boxplot_demand_by_season.png", width = 8, height = 5)

# ---- Figure 5: Scatter diagrams for all numeric predictors ----
# Sample for plotting performance; analysis tables still use all observations.
set.seed(726)
scatter.data <- if (nrow(bike.functioning) > 5000) slice_sample(bike.functioning, n = 5000) else bike.functioning

scatter.long <- scatter.data |>
  select(Rented.Bike.Count, all_of(numeric.predictors)) |>
  pivot_longer(all_of(numeric.predictors), names_to = "Predictor", values_to = "Predictor.Value")

fig05 <- ggplot(scatter.long, aes(x = Predictor.Value, y = Rented.Bike.Count)) +
  geom_point(alpha = 0.15, size = 0.6) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 0.7, span = 0.75) +
  facet_wrap(~Predictor, scales = "free_x", ncol = 3) +
  labs(
    title    = "Hourly Bicycle Demand versus Numeric Predictors",
    subtitle = "Functioning hours; LOESS lines show descriptive patterns",
    x = "Predictor Value", y = "Rented Bike Count"
  ) + plot_theme

fig05 <- save_plot(fig05, "fig05_scatterplots_numeric_predictors.png", width = 11, height = 10)


# =============================================================================
# SECTION 9 — TIME-BASED AND SEASONAL DEMAND PATTERNS
# =============================================================================

daily.summary <- bike |>
  group_by(Date) |>
  summarise(
    Daily.Rentals      = sum(Rented.Bike.Count, na.rm = TRUE),
    Mean.Hourly.Demand = mean(Rented.Bike.Count, na.rm = TRUE),
    Functioning.Hours  = sum(as.character(Functioning.Day) == "Yes"),
    .groups = "drop"
  )

save_table(daily.summary, "table11_daily_summary", "Table 11: Daily Bicycle-Rental Summary")

date.range.label <- paste(
  format(min(bike$Date), "%b %d, %Y"), "to", format(max(bike$Date), "%b %d, %Y")
)

# ---- Figure 6: Daily rentals over the year ----
fig06 <- ggplot(daily.summary, aes(x = Date, y = Daily.Rentals)) +
  geom_line(linewidth = 0.45) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Daily Bicycle Rentals Across the Study Year",
    subtitle = date.range.label,
    x = "Date", y = "Total Daily Rentals"
  ) + plot_theme

fig06 <- save_plot(fig06, "fig06_daily_rentals_timeseries.png", width = 10, height = 5)

# ---- Figure 7: Average demand by hour ----
fig07 <- ggplot(hour.summary, aes(x = Hour, y = Mean.Demand)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title    = "Average Bicycle Demand by Hour of Day",
    subtitle = "Functioning hours only",
    x = "Hour of Day", y = "Average Rented Bike Count"
  ) + plot_theme

fig07 <- save_plot(fig07, "fig07_average_demand_by_hour.png", width = 9, height = 5)

# ---- Figure 8: Hourly demand profile by season ----
hour.season <- bike.functioning |>
  group_by(Season, Hour) |>
  summarise(Mean.Demand = mean(Rented.Bike.Count), .groups = "drop")

fig08 <- ggplot(hour.season, aes(x = Hour, y = Mean.Demand, group = Season, linetype = Season)) +
  geom_line(linewidth = 0.9) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  labs(
    title    = "Hourly Bicycle-Demand Profile by Season",
    x = "Hour of Day", y = "Average Rented Bike Count", linetype = "Season"
  ) + plot_theme

fig08 <- save_plot(fig08, "fig08_hourly_profile_by_season.png", width = 9, height = 5.5)

# ---- Figure 9: Average demand by month ----
month.summary <- bike.functioning |>
  group_by(Month.Num, Month) |>
  summarise(
    Mean.Demand   = mean(Rented.Bike.Count),
    Median.Demand = median(Rented.Bike.Count),
    .groups = "drop"
  )

fig09 <- ggplot(month.summary, aes(x = Month.Num, y = Mean.Demand)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(
    title = "Average Hourly Bicycle Demand by Month",
    x = "Month", y = "Average Rented Bike Count"
  ) + plot_theme

fig09 <- save_plot(fig09, "fig09_average_demand_by_month.png", width = 9, height = 5)


# =============================================================================
# SECTION 10 — CORRELATION ANALYSIS
# Primary method: Pearson Product-Moment Correlation
# =============================================================================

# Response correlations for both datasets — one bind, one round pass.
cor.response.compare <- bind_rows(
  response_correlations(bike,             numeric.predictors, "Full Dataset"),
  response_correlations(bike.functioning, numeric.predictors, "Functioning Hours")
) |>
  mutate(
    Pearson.r = round(Pearson.r, 4),
    Abs.r     = round(Abs.r,     4),
    p.value   = format_p(p.value)
  )

save_table(
  cor.response.compare, "table12_response_correlations",
  "Table 12: Pearson Correlations with Rented Bike Count",
  "Functioning-hours results are primary; full-dataset results include structural-zero closure periods."
)

# Correlation matrix (response + all predictors).
cor.matrix.functioning <- cor(
  bike.functioning[, numeric.vars],
  use = "pairwise.complete.obs", method = "pearson"
)

cor.matrix.table <- data.frame(
  Variable = rownames(cor.matrix.functioning),
  round(cor.matrix.functioning, 4),
  check.names = FALSE, row.names = NULL
)

save_table(cor.matrix.table, "table13_correlation_matrix",
           "Table 13: Pearson Correlation Matrix — Functioning Hours")

# Ranked predictor table — derived from cor.response.compare (already rounded).
cor.rank <- cor.response.compare |>
  filter(Dataset == "Functioning Hours") |>
  select(Predictor, Pearson.r, Abs.r, p.value, Meets.r50, Direction)

save_table(cor.rank, "table14_correlation_ranking",
           "Table 14: Predictors Ranked by Absolute Pearson Correlation with Demand")

# ---- Figure 10: Correlation heatmap ----
fig10 <- file.path(plots.dir, "fig10_correlation_heatmap.png")
png(fig10, width = 2600, height = 2200, res = 300)
corrplot(
  cor.matrix.functioning, method = "color", type = "upper",
  order = "original", addCoef.col = "black",
  number.cex = 0.65, tl.cex = 0.8, tl.srt = 45, diag = TRUE,
  mar = c(0, 0, 2, 0), title = "Pearson Correlation Matrix — Functioning Hours"
)
dev.off()

# Predictor-predictor pairs with |r| > 0.90.
predictor.cor  <- cor(bike.functioning[, numeric.predictors],
                      use = "pairwise.complete.obs", method = "pearson")
high.cor.index <- which(abs(predictor.cor) > 0.90 & upper.tri(predictor.cor), arr.ind = TRUE)

if (nrow(high.cor.index) > 0) {
  high.cor.pairs <- data.frame(
    Predictor.1     = rownames(predictor.cor)[high.cor.index[, 1]],
    Predictor.2     = colnames(predictor.cor)[high.cor.index[, 2]],
    Correlation     = round(predictor.cor[high.cor.index], 4),
    Abs.Correlation = round(abs(predictor.cor[high.cor.index]), 4),
    Review          = "Correlation exceeds 0.90; assess redundancy / multicollinearity."
  ) |>
    arrange(desc(Abs.Correlation))
} else {
  high.cor.pairs <- data.frame(
    Predictor.1 = NA_character_, Predictor.2 = NA_character_,
    Correlation = NA_real_,      Abs.Correlation = NA_real_,
    Review = "No predictor-predictor correlation exceeded 0.90."
  )
}

save_table(high.cor.pairs, "table15_high_predictor_correlations",
           "Table 15: Predictor Pairs with Absolute Correlation Above 0.90")


# =============================================================================
# SECTION 11 — RESPONSE OUTLIER ANALYSIS
# Required methods: z-score and 1.5×IQR
# =============================================================================

# Use functioning hours so structural zeros from closures are excluded.
# All flags computed in a single mutate for clarity.
outlier.data <- bike.functioning |>
  mutate(
    Demand.Z    = as.numeric(scale(Rented.Bike.Count)),
    Z.Outlier   = abs(Demand.Z) > 3,
    IQR.Outlier = {
      q1v <- quantile(Rented.Bike.Count, 0.25)
      q3v <- quantile(Rented.Bike.Count, 0.75)
      Rented.Bike.Count < q1v - 1.5 * IQR(Rented.Bike.Count) |
        Rented.Bike.Count > q3v + 1.5 * IQR(Rented.Bike.Count)
    },
    Outlier.Any  = Z.Outlier | IQR.Outlier,
    Outlier.Both = Z.Outlier & IQR.Outlier
  )

# Derive thresholds for the summary table.
x         <- outlier.data$Rented.Bike.Count
q1.val    <- quantile(x, 0.25)
q3.val    <- quantile(x, 0.75)
iqr.val   <- IQR(x)

outlier.summary <- data.frame(
  Method = c("|z| > 3", "1.5 x IQR", "Flagged by either method", "Flagged by both methods"),
  Lower.Threshold = round(c(mean(x) - 3 * sd(x), q1.val - 1.5 * iqr.val, NA, NA), 2),
  Upper.Threshold = round(c(mean(x) + 3 * sd(x), q3.val + 1.5 * iqr.val, NA, NA), 2),
  Flagged.Observations = c(
    sum(outlier.data$Z.Outlier),  sum(outlier.data$IQR.Outlier),
    sum(outlier.data$Outlier.Any), sum(outlier.data$Outlier.Both)
  )
) |>
  mutate(Percent.of.Functioning.Hours = round(100 * Flagged.Observations / nrow(outlier.data), 3))

outlier.footer <- paste(
  "Outliers are flagged for investigation; the script does not delete them automatically.",
  "Because demand is nonnegative and right-skewed, the calculated lower fences fall",
  "below zero; therefore no practical lower-response outliers exist."
)

save_table(
  outlier.summary, "table16_outlier_thresholds",
  "Table 16: Response-Outlier Detection Results",
  outlier.footer
)

flagged.outliers <- outlier.data |>
  filter(Outlier.Any) |>
  select(DateTime, Rented.Bike.Count, Demand.Z, Z.Outlier, IQR.Outlier, Outlier.Both,
         Hour, Season, Holiday, Temperature.C, Humidity.Pct, Rainfall.mm, Snowfall.cm) |>
  arrange(desc(Rented.Bike.Count)) |>
  mutate(Demand.Z = round(Demand.Z, 3))

save_table(flagged.outliers, "table17_flagged_response_outliers",
           "Table 17: Hourly Demand Observations Flagged as Outliers")

outlier.resolution <- data.frame(
  Issue = c(
    "High-demand response outliers",
    "Non-functioning zero-demand hours",
    "Influential or high-leverage records"
  ),
  Proposed.Resolution = c(
    "Retain unless source validation identifies an error. Peak demand is operationally meaningful and deleting legitimate peaks could understate required bicycle capacity.",
    "Retain in the descriptive source dataset but analyze separately from functioning-hour demand. These zeros result from system closure.",
    "Review individually. Do not remove solely because a diagnostic threshold is exceeded; compare model sensitivity before deciding."
  )
)

save_table(outlier.resolution, "table18_outlier_resolution",
           "Table 18: Proposed Treatment of Outliers and Influential Observations")

# ---- Figure 11: Response outliers over time ----
fig11 <- ggplot(outlier.data, aes(x = DateTime, y = Rented.Bike.Count, shape = Outlier.Any)) +
  geom_point(alpha = 0.45, size = 0.8) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 8)) +
  labs(
    title    = "Hourly Bicycle Demand with Flagged Response Outliers",
    subtitle = "Flag = |z-score| > 3 and/or outside 1.5×IQR fences",
    x = "Date", y = "Rented Bike Count", shape = "Flagged Outlier"
  ) + plot_theme

fig11 <- save_plot(fig11, "fig11_response_outliers_over_time.png", width = 10, height = 5)


# =============================================================================
# SECTION 12 — HIGH-LEVERAGE AND INFLUENTIAL OBSERVATIONS
# Diagnostic regression for descriptive-analysis rubric only — NOT the final model.
# =============================================================================

screen.model <- lm(
  Rented.Bike.Count ~
    Hour + Temperature.C + Humidity.Pct + Wind.Speed.ms +
    Visibility.10m + Dew.Point.C + Solar.Radiation.MJm2 +
    Rainfall.mm + Snowfall.cm + Season + Holiday + Weekend,
  data = bike.functioning
)
summary(screen.model)

n.model       <- nobs(screen.model)
p.model       <- length(coef(screen.model))
lev.threshold <- 2 * p.model / n.model
cook.threshold <- 4 / n.model
dfb.threshold  <- 2 / sqrt(n.model)

influence.data <- bike.functioning |>
  mutate(
    Leverage                   = hatvalues(screen.model),
    Cooks.D                    = cooks.distance(screen.model),
    Studentized.Residual       = rstudent(screen.model),
    Max.Abs.DFBETA             = apply(abs(dfbetas(screen.model)), 1, max, na.rm = TRUE),
    High.Leverage              = Leverage > lev.threshold,
    High.CooksD                = Cooks.D  > cook.threshold,
    High.DFBETA                = Max.Abs.DFBETA > dfb.threshold,
    Large.Studentized.Residual = abs(Studentized.Residual) > 3,
    Influential.Any            = High.Leverage | High.CooksD | High.DFBETA | Large.Studentized.Residual
  )

influence.summary <- data.frame(
  Diagnostic = c("High leverage", "Cook's distance",
                 "Maximum absolute DFBETA", "|Studentized residual|"),
  Threshold  = signif(c(lev.threshold, cook.threshold, dfb.threshold, 3), 5),
  Flagged.Observations = c(
    sum(influence.data$High.Leverage),
    sum(influence.data$High.CooksD),
    sum(influence.data$High.DFBETA),
    sum(influence.data$Large.Studentized.Residual)
  )
) |>
  mutate(Percent.of.Model.Records = round(100 * Flagged.Observations / n.model, 3))

influence.footer <- paste(
  "Diagnostic regression is for influence screening only; it is not the final predictive model.",
  "The 2/sqrt(n) DFBETA cutoff is a sensitive screening heuristic and becomes smaller",
  "as sample size grows. Interpret DFBETA together with Cook's distance and",
  "studentized residuals rather than using it as an automatic deletion rule."
)

save_table(
  influence.summary, "table19_influence_summary",
  "Table 19: High-Leverage and Influence Diagnostic Summary",
  influence.footer
)

top.influential <- influence.data |>
  filter(Influential.Any) |>
  select(DateTime, Rented.Bike.Count, Hour, Season, Temperature.C, Rainfall.mm,
         Leverage, Cooks.D, Studentized.Residual, Max.Abs.DFBETA,
         High.Leverage, High.CooksD, High.DFBETA, Large.Studentized.Residual) |>
  arrange(desc(Cooks.D)) |>
  slice_head(n = 50) |>
  mutate(across(c(Leverage, Cooks.D, Studentized.Residual, Max.Abs.DFBETA), ~signif(.x, 5)))

save_table(top.influential, "table20_top_influential_observations",
           "Table 20: Most Influential Observations from Screening Regression")

# ---- Figure 12: Leverage vs studentized residual ----
fig12 <- ggplot(influence.data, aes(x = Leverage, y = Studentized.Residual, size = Cooks.D)) +
  geom_point(alpha = 0.30) +
  geom_vline(xintercept = lev.threshold, linetype = 2) +
  geom_hline(yintercept = c(-3, 3), linetype = 3) +
  scale_size_continuous(range = c(0.5, 5)) +
  labs(
    title    = "High-Leverage and Influential Observation Screening",
    subtitle = "Point size represents Cook's distance",
    x = "Leverage", y = "Studentized Residual", size = "Cook's D"
  ) + plot_theme

fig12 <- save_plot(fig12, "fig12_leverage_influence_plot.png", width = 9, height = 5.5)

# ---- Figure 13: Cook's distance by observation ----
fig13 <- ggplot(
  data.frame(Observation = seq_len(nrow(influence.data)), Cooks.D = influence.data$Cooks.D),
  aes(x = Observation, y = Cooks.D)
) +
  geom_point(alpha = 0.5, size = 0.7) +
  geom_hline(yintercept = cook.threshold, linetype = 2) +
  labs(
    title    = "Cook's Distance — Screening Regression",
    subtitle = paste0("Reference threshold = 4/n = ", signif(cook.threshold, 4)),
    x = "Observation Index", y = "Cook's Distance"
  ) + plot_theme

fig13 <- save_plot(fig13, "fig13_cooks_distance.png", width = 9, height = 5)


# =============================================================================
# SECTION 13 — DATA TRANSFORMATION / ANALYSIS DECISION LOG
# =============================================================================

# Precipitation variables are strongly zero-inflated. Retain their raw form for
# descriptive reporting; evaluate occurrence flags and log1p(amount) later.
rain.zero.pct <- 100 * mean(bike.functioning$Rainfall.mm == 0, na.rm = TRUE)
snow.zero.pct <- 100 * mean(bike.functioning$Snowfall.cm == 0, na.rm = TRUE)

transformation.log <- data.frame(
  Step = c(
    "Import", "Variable names", "Date conversion", "Date-time construction",
    "Categorical encoding", "Calendar features", "Structural zero identification",
    "Functioning-hours subset", "Outlier treatment", "High-correlation review",
    "Rainfall zero inflation", "Snowfall zero inflation"
  ),
  Decision = c(
    "Read source CSV using Latin-1 encoding",
    "Rename source columns to analysis-friendly names",
    "Parse source date as day/month/year",
    "Combine date and hour into Seoul hourly timestamp",
    "Convert season, holiday, functioning day, and weekend to factors",
    "Derive month and day-of-week for descriptive patterns",
    "Tag zero rentals during non-functioning periods",
    "Create separate functioning-hours analytical subset",
    "Flag only; do not automatically delete",
    "Flag predictor pairs with |r| > 0.90 for later model review",
    "Retain raw rainfall for descriptive analysis; evaluate rainfall-occurrence flag and log1p(amount) in predictive modeling",
    "Retain raw snowfall for descriptive analysis; evaluate snowfall-occurrence flag and log1p(amount) in predictive modeling"
  ),
  Rationale = c(
    "Required to preserve original degree-symbol headers",
    "Improves reproducibility and coding clarity",
    "Ensures correct temporal ordering",
    "Supports hourly trend and anomaly analysis",
    "Correctly represents categorical information",
    "Supports seasonal and calendar demand descriptions",
    "Distinguishes closure from observed customer demand",
    "Avoids distorting operating-demand relationships with closure zeros",
    "Extreme demand may be genuine and operationally important",
    "Reduces risk of redundant predictors and multicollinearity",
    paste0(round(rain.zero.pct, 1), "% of functioning-hour rainfall observations are zero"),
    paste0(round(snow.zero.pct, 1), "% of functioning-hour snowfall observations are zero")
  ),
  stringsAsFactors = FALSE
)

save_table(transformation.log, "table21_transformation_log",
           "Table 21: Data Preparation and Transformation Decision Log")


# =============================================================================
# SECTION 14 — KEY FINDINGS TABLE FOR MEMO WRITING
# =============================================================================

# Derive from already-computed summaries — no re-aggregation needed.
peak.hour     <- slice_max(hour.summary,   Mean.Demand, n = 1, with_ties = FALSE)
low.hour      <- slice_min(hour.summary,   Mean.Demand, n = 1, with_ties = FALSE)
high.season   <- slice_max(season.summary, Mean.Demand, n = 1, with_ties = FALSE)
low.season    <- slice_min(season.summary, Mean.Demand, n = 1, with_ties = FALSE)
strongest.cor <- cor.response.compare |>
  filter(Dataset == "Functioning Hours") |>
  slice_max(Abs.r, n = 1, with_ties = FALSE)

# Formatters for repeated label patterns.
fmt_hr  <- function(r) paste0(r$Hour,   ":00 (mean = ", round(r$Mean.Demand, 2), ")")
fmt_sea <- function(r) paste0(r$Season, " (mean = ",    round(r$Mean.Demand, 2), ")")

r50.predictors <- cor.response.compare |>
  filter(Dataset == "Functioning Hours", Abs.r >= 0.50)

r50.description <- if (nrow(r50.predictors) == 0) {
  "None"
} else {
  paste0(
    r50.predictors$Predictor, " (r = ",
    sprintf("%.3f", r50.predictors$Pearson.r), ")",
    collapse = "; "
  )
}

high.cor.description <- if (all(is.na(high.cor.pairs$Predictor.1))) {
  "None"
} else {
  paste0(
    high.cor.pairs$Predictor.1, " & ", high.cor.pairs$Predictor.2,
    " (r = ", sprintf("%.3f", high.cor.pairs$Correlation), ")",
    collapse = "; "
  )
}

dfbeta.pct <- influence.summary |>
  filter(Diagnostic == "Maximum absolute DFBETA") |>
  pull(Percent.of.Model.Records)

key.findings <- data.frame(
  Finding = c(
    "Study period",
    "Total hourly observations",
    "Functioning hours",
    "Non-functioning hours",
    "Missing values",
    "Duplicate rows",
    "Mean hourly demand — full dataset",
    "Median hourly demand — full dataset",
    "Maximum observed hourly demand",
    "Peak average-demand hour",
    "Lowest average-demand hour",
    "Highest-demand season",
    "Lowest-demand season",
    "Strongest numeric Pearson relationship with demand",
    "Predictors meeting |r| >= 0.50",
    "Predictor pairs with |r| > 0.90",
    "Rainfall zeros — functioning hours",
    "Snowfall zeros — functioning hours",
    "z-score response outliers",
    "1.5×IQR response outliers",
    "DFBETA screening flags"
  ),
  
  Result = c(
    paste(
      format(min(bike$Date), "%Y-%m-%d"),
      "to",
      format(max(bike$Date), "%Y-%m-%d")
    ),
    
    format(nrow(bike), big.mark = ","),
    
    format(
      nrow(bike.functioning),
      big.mark = ","
    ),
    
    format(
      nrow(bike.nonfunctioning),
      big.mark = ","
    ),
    
    missing.total,
    
    duplicate.rows,
    
    round(
      mean(bike$Rented.Bike.Count),
      2
    ),
    
    round(
      median(bike$Rented.Bike.Count),
      2
    ),
    
    max(bike$Rented.Bike.Count),
    
    fmt_hr(peak.hour),
    
    fmt_hr(low.hour),
    
    fmt_sea(high.season),
    
    fmt_sea(low.season),
    
    paste0(
      strongest.cor$Predictor,
      " (r = ",
      round(strongest.cor$Pearson.r, 3),
      ")"
    ),
    
    r50.description,
    
    high.cor.description,
    
    paste0(
      round(rain.zero.pct, 1),
      "%"
    ),
    
    paste0(
      round(snow.zero.pct, 1),
      "%"
    ),
    
    sum(outlier.data$Z.Outlier),
    
    sum(outlier.data$IQR.Outlier),
    
    paste0(
      round(dfbeta.pct, 1),
      "% of screening-model records"
    )
  ),
  
  stringsAsFactors = FALSE
)

save_table(key.findings, "table22_key_findings",
           "Table 22: Key Descriptive Findings for the Memorandum")


# =============================================================================
# SECTION 15 — OPTIONAL RESPONSE-TRANSFORMATION DIAGNOSTIC
# Do not replace the original response solely because the distribution is skewed.
# =============================================================================

fig14 <- ggplot(
  mutate(bike.functioning, Log1p.Count = log1p(Rented.Bike.Count)),
  aes(x = Log1p.Count)
) +
  geom_histogram(bins = 40, color = "white") +
  labs(
    title = "Log(1 + Demand) Distribution — Diagnostic Only",
    x = "log(1 + Rented Bike Count)", y = "Number of Hours"
  ) + plot_theme

fig14 <- save_plot(fig14, "fig14_log1p_demand_histogram_diagnostic.png", width = 8, height = 5)


# =============================================================================
# SECTION 16 — RUBRIC COVERAGE CHECKLIST
# =============================================================================

rubric.checklist <- data.frame(
  Rubric.Requirement = c(
    "Project context: who, what, where, how, why",
    "Measures of location / central tendency", "Measures of dispersion",
    "Histogram", "Cumulative frequency", "Box plot", "Scatter diagrams",
    "Correlation analysis and chart",
    "Response outliers using z-score", "Response outliers using 1.5\u00d7IQR",
    "Outlier resolution", "High-leverage / influential observations",
    "Missing-data identification", "Missing-data remedy",
    "Data acquisition / source structure", "Data transformation decisions"
  ),
  Output = c(
    "Write narrative using project proposal + Tables 1-3 and Figures 6-9",
    "Tables 5-6", "Tables 5-6", "Figure 1", "Figure 2",
    "Figures 3-4", "Figure 5", "Tables 12-15 and Figure 10",
    "Tables 16-17 and Figure 11", "Tables 16-17 and Figure 11",
    "Table 18", "Tables 19-20 and Figures 12-13",
    "Table 4", "Table 4; no remedy if zero missing",
    "Tables 1-3 and data dictionary", "Table 21"
  ),
  Status = "Covered"
)

save_table(rubric.checklist, "table23_rubric_checklist",
           "Table 23: DSCI 726 Descriptive Analysis Rubric Coverage")

hour.cor.row <- cor.response.compare |>
  filter(Dataset == "Functioning Hours", Predictor == "Hour")

cook.pct <- influence.summary |>
  filter(Diagnostic == "Cook's distance") |>
  pull(Percent.of.Model.Records)

student.pct <- influence.summary |>
  filter(Diagnostic == "|Studentized residual|") |>
  pull(Percent.of.Model.Records)

memo.notes <- data.frame(
  Topic = c(
    "Linear predictor strength",
    "Predictor redundancy",
    "Precipitation zero inflation",
    "Influence diagnostics"
  ),
  Interpretation = c(
    paste0(
      "Temperature.C is the only numeric predictor meeting the |r| >= 0.50 guideline (r = ",
      sprintf("%.3f", strongest.cor$Pearson.r),
      "). Hour is moderately related to demand (r = ",
      sprintf("%.3f", hour.cor.row$Pearson.r),
      "). Curved scatterplot patterns support evaluating nonlinear effects and interactions later."
    ),
    paste0(
      high.cor.description,
      ". Review these variables for redundancy or multicollinearity before final predictive modeling."
    ),
    paste0(
      "Rainfall is zero in ", round(rain.zero.pct, 1),
      "% and snowfall is zero in ", round(snow.zero.pct, 1),
      "% of functioning hours. Consider occurrence indicators and transformed positive amounts in the predictive stage."
    ),
    paste0(
      "The 2/sqrt(n) DFBETA screen flags ", round(dfbeta.pct, 1),
      "% of records. Interpret this with Cook's D (", round(cook.pct, 1),
      "%) and |studentized residual| > 3 (", round(student.pct, 1),
      "%), rather than using DFBETA alone as a deletion criterion."
    )
  ),
  stringsAsFactors = FALSE
)

save_table(
  memo.notes,
  "table24_memo_interpretation_notes",
  "Table 24: Interpretation Notes for the Descriptive Analysis Memorandum"
)


# =============================================================================
# SECTION 17 — OPTIONAL REPORT OUTPUT PACK (WORD)
# Evidence scaffold — not a substitute for the written memorandum.
# =============================================================================

# Start a new Word document.
doc <- read_docx() |>
  
  # ---------------------------------------------------------------------------
# DOCUMENT TITLE AND PROJECT DESCRIPTION
# ---------------------------------------------------------------------------

body_add_par(
  "DSCI 726 Operational Analytics — Descriptive Analysis Output Pack",
  style = "centered"
) |>
  
  body_add_par(
    paste(
      "Project: Hourly Bicycle Demand Prediction and Optimal Bicycle",
      "Availability Planning for the Seoul Bike Sharing System"
    ),
    style = "Normal"
  ) |>
  
  body_add_par(
    paste0(
      "The dataset contains ",
      format(nrow(bike), big.mark = ","),
      " hourly records from ",
      format(min(bike$Date), "%B %d, %Y"),
      " through ",
      format(max(bike$Date), "%B %d, %Y"),
      ". The response variable is Rented Bike Count."
    ),
    style = "Normal"
  ) |>
  
  
  # ===========================================================================
# 1. DATA DESCRIPTION AND QUALITY
# ===========================================================================

body_add_par(
  "Data Description and Quality",
  style = "heading 1"
) |>
  
  body_add_flextable(
    make_ft(
      data.overview,
      "Table 1: Seoul Bike Sharing Dataset Overview"
    )
  ) |>
  
  body_add_par(
    "",
    style = "Normal"
  ) |>
  
  body_add_flextable(
    make_ft(
      data.dictionary,
      "Table 2: Variable Definitions and Analytical Roles"
    )
  ) |>
  
  
  # ===========================================================================
# 2. DESCRIPTIVE STATISTICS
# ===========================================================================

body_add_par(
  "Descriptive Statistics",
  style = "heading 1"
) |>
  
  body_add_flextable(
    make_ft(
      descriptive.full,
      "Table 5: Descriptive Statistics — Full Dataset"
    )
  ) |>
  
  body_add_par(
    "",
    style = "Normal"
  ) |>
  
  body_add_flextable(
    make_ft(
      descriptive.functioning,
      "Table 6: Descriptive Statistics — Functioning Hours"
    )
  ) |>
  
  
  # ===========================================================================
# 3. DEMAND DISTRIBUTION
# ===========================================================================

body_add_par(
  "Demand Distribution",
  style = "heading 1"
) |>
  
  body_add_par(
    "Figure 1: Distribution of Hourly Bicycle Rentals — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig01,
    width = 6.5,
    height = 4.1
  ) |>
  
  body_add_par(
    "Figure 2: Cumulative Distribution of Hourly Bicycle Rentals — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig02,
    width = 6.5,
    height = 4.1
  ) |>
  
  body_add_par(
    "Figure 3: Box Plot of Hourly Bicycle Demand — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig03,
    width = 5.5,
    height = 4.2
  ) |>
  
  body_add_par(
    "Figure 4: Hourly Bicycle Demand by Season — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig04,
    width = 6.5,
    height = 4.1
  ) |>
  
  
  # ===========================================================================
# 4. TIME AND SEASONAL PATTERNS
# ===========================================================================

body_add_par(
  "Time and Seasonal Patterns",
  style = "heading 1"
) |>
  
  body_add_par(
    "Figure 6: Daily Bicycle Rentals Across the Study Year",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig06,
    width = 6.7,
    height = 3.6
  ) |>
  
  body_add_par(
    "Figure 7: Average Bicycle Demand by Hour of Day — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig07,
    width = 6.5,
    height = 3.8
  ) |>
  
  body_add_par(
    "Figure 8: Hourly Bicycle-Demand Profile by Season — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig08,
    width = 6.5,
    height = 4.0
  ) |>
  
  body_add_par(
    "Figure 9: Average Hourly Bicycle Demand by Month — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig09,
    width = 6.5,
    height = 3.8
  ) |>
  
  
  # ===========================================================================
# 5. PREDICTOR RELATIONSHIPS AND CORRELATIONS
# ===========================================================================

body_add_par(
  "Predictor Relationships and Correlations",
  style = "heading 1"
) |>
  
  body_add_flextable(
    make_ft(
      cor.rank,
      "Table 14: Predictors Ranked by Absolute Pearson Correlation with Demand"
    )
  ) |>
  
  body_add_par(
    "",
    style = "Normal"
  ) |>
  
  body_add_flextable(
    make_ft(
      high.cor.pairs,
      "Table 15: Predictor Pairs with Absolute Correlation Above 0.90"
    )
  ) |>
  
  body_add_par(
    "Figure 10: Pearson Correlation Matrix — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig10,
    width = 6.5,
    height = 5.5
  ) |>
  
  body_add_par(
    "Figure 5: Hourly Bicycle Demand versus Numeric Predictors — Functioning Hours",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig05,
    width = 6.7,
    height = 6.1
  ) |>
  
  
  # ===========================================================================
# 6. OUTLIERS AND INFLUENTIAL OBSERVATIONS
# ===========================================================================

body_add_par(
  "Outliers and Influential Observations",
  style = "heading 1"
) |>
  
  body_add_flextable(
    make_ft(
      outlier.summary,
      "Table 16: Response-Outlier Detection Results",
      outlier.footer
    )
  ) |>
  
  body_add_par(
    "Figure 11: Hourly Bicycle Demand with Flagged Response Outliers",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig11,
    width = 6.7,
    height = 3.7
  ) |>
  
  body_add_par(
    "",
    style = "Normal"
  ) |>
  
  body_add_flextable(
    make_ft(
      influence.summary,
      "Table 19: High-Leverage and Influence Diagnostic Summary",
      influence.footer
    )
  ) |>
  
  body_add_par(
    "Figure 12: High-Leverage and Influential Observation Screening",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig12,
    width = 6.5,
    height = 4.0
  ) |>
  
  body_add_par(
    "Figure 13: Cook's Distance — Screening Regression",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig13,
    width = 6.5,
    height = 3.8
  ) |>
  
  body_add_par(
    "",
    style = "Normal"
  ) |>
  
  body_add_flextable(
    make_ft(
      outlier.resolution,
      "Table 18: Proposed Treatment of Outliers and Influential Observations"
    )
  ) |>
  
  
  # ===========================================================================
# 7. MISSING DATA AND DATA-PREPARATION DECISIONS
# ===========================================================================

body_add_par(
  "Missing Data and Data-Preparation Decisions",
  style = "heading 1"
) |>
  
  body_add_flextable(
    make_ft(
      missing.summary,
      "Table 4: Missing-Data Assessment",
      paste(
        "Only the 14 original source variables are assessed;",
        "engineered analytical fields are excluded."
      )
    )
  ) |>
  
  body_add_par(
    "",
    style = "Normal"
  ) |>
  
  body_add_flextable(
    make_ft(
      transformation.log,
      "Table 21: Data Preparation and Transformation Decision Log"
    )
  ) |>
  
  body_add_par(
    "Figure 14: Log(1 + Demand) Distribution — Diagnostic Only",
    style = "Image Caption"
  ) |>
  
  body_add_img(
    src = fig14,
    width = 6.5,
    height = 4.0
  ) |>
  
  
  # ===========================================================================
# 8. KEY FINDINGS
# ===========================================================================

body_add_par(
  "Key Findings for Narrative Development",
  style = "heading 1"
) |>
  
  body_add_flextable(
    make_ft(
      key.findings,
      "Table 22: Key Descriptive Findings for the Memorandum"
    )
  ) |>
  
  body_add_par(
    "",
    style = "Normal"
  ) |>
  
  body_add_flextable(
    make_ft(
      memo.notes,
      "Table 24: Interpretation Notes for the Descriptive Analysis Memorandum"
    )
  ) |>
  
  body_add_par(
    paste(
      "Use the tables and figures above to write the descriptive-analysis",
      "memorandum as a coherent business and operational narrative.",
      "Explain what the observed demand patterns imply for the later",
      "predictive and prescriptive stages."
    ),
    style = "Normal"
  )


# =============================================================================
# SAVE THE WORD DOCUMENT
# =============================================================================

report.path <- file.path(
  report.dir,
  "Seoul_Bike_Descriptive_Analysis_Output_Pack.docx"
)

print(
  doc,
  target = report.path
)

message(
  "Word output pack created at: ",
  report.path
)

# =============================================================================
# SECTION 18 — SESSION INFORMATION / REPRODUCIBILITY
# =============================================================================

sink(file.path(report.dir, "R_session_info.txt"))
print(sessionInfo())
sink()

cat("\n============================================================\n")
cat("DESCRIPTIVE ANALYSIS COMPLETE\n")
cat("============================================================\n")
cat("Tables: ", normalizePath(tables.dir, mustWork = FALSE), "\n")
cat("Plots:  ", normalizePath(plots.dir,  mustWork = FALSE), "\n")
cat("Data:   ", normalizePath(data.dir,   mustWork = FALSE), "\n")
cat("Report: ", normalizePath(report.dir, mustWork = FALSE), "\n")
cat("============================================================\n")

# End of script

