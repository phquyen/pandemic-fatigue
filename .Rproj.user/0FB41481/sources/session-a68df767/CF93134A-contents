# =============================================================================
# PROJECT:  Understanding Drivers of Protective Behaviours
#           COVID-19 Compliance Fatigue Analysis — Part B
# FILE:     PartB_Covid19_Fatigue_Hidden_Pattern_Investigate.R
# AUTHOR:   Thi Thuy Quyen Pham (Student ID: 1919118)
# PURPOSE:  Data preparation, exploratory data analysis, visualisation,
#           modelling, and hidden pattern investigation to identify which
#           demographic groups experience compliance fatigue fastest
# OUTPUT:   Analysis/*.csv  —  saved tables for report
#           Plots rendered to R graphics device
# =============================================================================
# TABLE OF CONTENTS
# -----------------
# SECTION 1:  Data Loading             (line  ~24)
# SECTION 2:  Data Cleaning            (line  ~45)
# SECTION 3:  Data Exploration         (line  ~95)
#   3.1  Demographic distributions
#   3.2  Stay-at-home policy activity
#   3.3  Compliance response distribution
#   3.4  Compliance trend visualisation — overall
#   3.5  Compliance trend — by age group
#   3.6  Compliance trend — by gender
#   3.7  Compliance trend — by employment group
# SECTION 4:  Hidden Pattern Investigation  (line ~460)
#   4.1  Unusual weeks detection
#   4.2  Policy context lookup
# SECTION 5:  Modelling                (line ~703)
#   5.1  Stringency merge
#   5.2  Stringency × gender × employment model
#   5.3  Retired men by state analysis
# SECTION 6:  Discussion Support Analysis  (line ~843)
#   6.1  Age non-compliance (i10_health, fear)
#   6.2  Fear of COVID per week — by age group
#   6.3  Fear of COVID — all groups combined
#   6.4  Depression (PHQ4_2, PHQ4_3) — by age group
#   6.5  Household size and children — by age group
#   6.6  Employment group breakdown
# SECTION 7:  Save Environment         (line ~1124)
# =============================================================================


# =============================================================================
# SECTION 1: DATA LOADING
# =============================================================================

# ---- 1.1 OxCGRT — Policy Tracker (filtered to Australia) ----
df_oxcgrt <- read.csv(
  "C:/Users/Quyen/OneDrive/OneDrive - Adelaide University/Anthony Mays's files - Covid_Pham_Q/Code/scripts/data/raw/oxcgrt-data/OxCGRT_nat_latest.csv",
  na.strings     = c("Missing value", "missing value", "", " "),
  stringsAsFactors = FALSE
)
df_oxcgrt <- df_oxcgrt[df_oxcgrt$CountryName == "Australia", ]

# ---- 1.2 YouGov — Behaviour Survey (extracted from zip) ----
tmp_dir  <- tempdir()
zip_path <- "C:/Users/Quyen/OneDrive/OneDrive - Adelaide University/Anthony Mays's files - Covid_Pham_Q/Code/scripts/data/raw/covid-19-tracker/data/australia.zip"
csv_name <- unzip(zip_path, list = TRUE)$Name[1]
unzip(zip_path, files = csv_name, exdir = tmp_dir)
df_yougov <- read.csv(file.path(tmp_dir, csv_name), stringsAsFactors = FALSE)

# Extract numeric week number from "week 1" → 1
df_yougov$qweek <- as.integer(
  regmatches(df_yougov$qweek,
             regexpr("[0-9]+", df_yougov$qweek))
)


# =============================================================================
# SECTION 2: DATA CLEANING
# =============================================================================

# ---- 2.1 Standardise missing value markers ----
df_yougov[df_yougov == "Missing value"] <- NA
df_yougov[df_yougov == "missing value"] <- NA
df_yougov[df_yougov == " "]             <- NA
df_yougov[df_yougov == ""]              <- NA

# ---- 2.2 Basic shape and duplicate checks ----
cat("YouGov shape:", nrow(df_yougov), "x", ncol(df_yougov), "\n") # 53833 x 513
cat("OxCGRT shape:", nrow(df_oxcgrt), "x", ncol(df_oxcgrt), "\n") # 202819 x 61
cat("YouGov duplicates:", sum(duplicated(df_yougov)), "\n")         # 0
cat("OxCGRT duplicates:", sum(duplicated(df_oxcgrt)), "\n")         # 0

# ---- 2.3 Missing value summary function ----
# Returns a data frame of columns with missing values, sorted by % missing
# Categorised as: >80% (likely unusable), >50% (caution), <=50% (usable)
data_exploration <- function(df) {
  missing_count <- colSums(is.na(df))
  missing_pct   <- round(missing_count / nrow(df) * 100, 2)
  missing_sum   <- data.frame(missing_count, missing_pct)
  missing_sum   <- missing_sum[missing_sum$missing_count > 0, ]
  missing_sum   <- missing_sum[order(-missing_sum$missing_pct), ]
  
  cat("Total columns:", ncol(df), "\n")
  cat("Total missing cols:", nrow(missing_sum), "\n")
  cat("Total no-missing:", ncol(df) - nrow(missing_sum), "\n")
  
  high <- missing_sum[missing_sum$missing_pct >  80, ]
  med  <- missing_sum[missing_sum$missing_pct >  50 & missing_sum$missing_pct <= 80, ]
  low  <- missing_sum[missing_sum$missing_pct >   0 & missing_sum$missing_pct <= 50, ]
  
  cat(">80% missing:", nrow(high), "cols:", paste(rownames(high), collapse = ", "), "\n")
  cat(">50% missing:", nrow(med),  "cols:", paste(rownames(med),  collapse = ", "), "\n")
  cat("<=50% missing:", nrow(low), "cols:", paste(rownames(low),  collapse = ", "), "\n")
  
  return(missing_sum)
}

data_exploration(df_yougov) # 447 cols >80% missing; 38 cols >50%
data_exploration(df_oxcgrt) # 3 cols >80% missing;  5 cols >50%

# ---- 2.4 Date parsing — YouGov ----
# endtime → date components (date, year, month, week, day_of_year, fortnight)
df_yougov$endtime_date <- as.POSIXct(
  trimws(df_yougov$endtime),
  format = "%d/%m/%Y %H:%M",
  tz     = "UTC"
)
df_yougov$date        <- as.Date(df_yougov$endtime_date)
df_yougov$year        <- as.integer(format(df_yougov$endtime_date, "%Y"))
df_yougov$month       <- as.integer(format(df_yougov$endtime_date, "%m"))
df_yougov$week        <- as.integer(format(df_yougov$endtime_date, "%V"))  # ISO week
df_yougov$day_of_year <- as.integer(format(df_yougov$endtime_date, "%j"))
df_yougov$fortnight   <- ((df_yougov$day_of_year - 1) %/% 14) + 1

# ---- 2.5 Date parsing — OxCGRT ----
# Date stored as integer 20200101 → converted to Date type
df_oxcgrt$date_parsed <- as.Date(as.character(df_oxcgrt$Date), format = "%Y%m%d")
df_oxcgrt$year        <- as.integer(format(df_oxcgrt$date_parsed, "%Y"))
df_oxcgrt$month       <- as.integer(format(df_oxcgrt$date_parsed, "%m"))
df_oxcgrt$day         <- as.integer(format(df_oxcgrt$date_parsed, "%d"))
df_oxcgrt$day_of_year <- as.integer(format(df_oxcgrt$date_parsed, "%j"))
df_oxcgrt$fortnight   <- ((df_oxcgrt$day_of_year - 1) %/% 14) + 1

# ---- 2.6 Encode compliance variable (i12_health_6: avoid going out) ----
# Text response → ordinal numeric: Not at all=1, Rarely=2, Sometimes=3,
#                                  Frequently=4, Always=5
compliance_order       <- c("Not at all" = 1, "Rarely" = 2, "Sometimes" = 3,
                            "Frequently" = 4, "Always" = 5)
df_yougov$i12_health_6 <- compliance_order[df_yougov$i12_health_6]
# ---- 2.7 Sample size check per survey wave ----
social_distancing_response_by_qweek <- tapply(
  df_yougov$i12_health_6, df_yougov$qweek,
  function(x) sum(!is.na(x))
)
social_distancing_response_by_qweek

# ---- 2.8 Create age_group variable ----
# Continuous age → four ordinal categories
df_yougov$age_group <- cut(
  df_yougov$age,
  breaks = c(0, 30, 45, 60, 100),
  labels = c("18-30", "30-45", "45-60", "Over 60")
)

# Age group counts and percentages
age_group_count <- table(df_yougov$age_group)
age_group_pct   <- round(prop.table(age_group_count) * 100, 2)
age_group_df    <- data.frame(
  Age_Group = names(age_group_count),
  Count     = as.integer(age_group_count),
  Percent   = as.numeric(age_group_pct)
)

# Age continuous distribution
age_count <- table(df_yougov$age)
age_pct   <- round(prop.table(age_count) * 100, 2)
age_df    <- data.frame(
  Age     = names(age_count),
  Count   = as.integer(age_count),
  Percent = as.numeric(age_pct)
)


# =============================================================================
# SECTION 3: DATA EXPLORATION
# =============================================================================

# ---- 3.1 Demographic distributions ----

## Gender: count and percentage
gender_count <- table(df_yougov$gender)
gender_pct   <- round(prop.table(gender_count) * 100, 2)
data.frame(count = as.integer(gender_count), pct = as.numeric(gender_pct),
           row.names = names(gender_count))

## Age: summary statistics and boxplot
summary(df_yougov$age)
boxplot(df_yougov$age, main = "Age distribution", ylab = "Age", col = "steelblue")

## Employment status: raw and percentage
table(df_yougov$employment_status)
round(prop.table(table(df_yougov$employment_status)) * 100, 2)

## Household size: frequency table
table(df_yougov$household_size)

# ---- 3.2 Stay-at-home policy activity (OxCGRT: C6M) ----
# Use run-length encoding to identify consecutive active/inactive periods
# and their durations in days
stay_home_policy       <- df_oxcgrt[, c("date_parsed", "C6M_Stay.at.home.requirements")]
stay_home_policy       <- stay_home_policy[order(stay_home_policy$date_parsed), ]

r         <- rle(stay_home_policy$C6M_Stay.at.home.requirements)
end_idx   <- cumsum(r$lengths)
start_idx <- end_idx - r$lengths + 1

stay_at_home_result            <- data.frame(
  value    = r$values,
  min_date = stay_home_policy$date_parsed[start_idx],
  max_date = stay_home_policy$date_parsed[end_idx]
)
stay_at_home_result$days_count <- as.integer(
  stay_at_home_result$max_date - stay_at_home_result$min_date
) + 1
stay_at_home_result  # shows on/off cycles of the policy

# ---- 3.3 Compliance response distribution (overall and per wave) ----

## Overall distribution of i12_health_6 responses
avoid_social_res_count     <- table(df_yougov$i12_health_6)
avoid_social_res_count_pct <- round(prop.table(avoid_social_res_count) * 100, 2)
data.frame(
  value = names(avoid_social_res_count),
  count = as.integer(avoid_social_res_count),
  pct   = as.numeric(avoid_social_res_count_pct)
)

## Response distribution per survey wave (qweek)
avoid_social_res_count_qweek     <- table(df_yougov$qweek, df_yougov$i12_health_6)
avoid_social_res_count_qweek_pct <- round(
  prop.table(avoid_social_res_count_qweek, margin = 1) * 100, 2
)
avoid_social_res_count_qweek_result           <- as.data.frame(avoid_social_res_count_qweek_pct)
names(avoid_social_res_count_qweek_result)    <- c("qweek", "value", "pct")
avoid_social_res_count_qweek_result

# ---- 3.4 Compliance trend visualisation — overall ----

## Prepare data types for plotting
avoid_social_res_count_qweek_result$qweek <- as.integer(
  as.character(avoid_social_res_count_qweek_result$qweek)
)
avoid_social_res_count_qweek_result$value <- as.integer(
  as.character(avoid_social_res_count_qweek_result$value)
)

values     <- sort(unique(avoid_social_res_count_qweek_result$value))
colors_line <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")
labels      <- c("1 - Not at all", "2 - Rarely", "3 - Sometimes",
                 "4 - Frequently", "5 - Always")

## 3.4a Combined chart — all 5 levels on one plot
plot(NULL,
     xlim = range(avoid_social_res_count_qweek_result$qweek),
     ylim = c(0, max(avoid_social_res_count_qweek_result$pct)),
     xlab = "qweek", ylab = "% of responses",
     main = "Avoid Social Compliance trend by qweek")

for (i in seq_along(values)) {
  sub <- avoid_social_res_count_qweek_result[
    avoid_social_res_count_qweek_result$value == values[i], ]
  sub <- sub[order(sub$qweek), ]
  lines(sub$qweek, sub$pct, col = colors_line[i], lwd = 2)
}
legend("topright", legend = paste("value", values), col = colors_line, lwd = 2, cex = 0.7)

## 3.4b Separate panel per level (with phase boundary markers at qweek 30 and 40)
par(mfrow = c(3, 2), oma = c(0, 0, 3, 0), mar = c(4, 4, 2, 1))

for (i in seq_along(values)) {
  sub <- avoid_social_res_count_qweek_result[
    avoid_social_res_count_qweek_result$value == values[i], ]
  sub <- sub[order(sub$qweek), ]
  
  plot(sub$qweek, sub$pct, type = "l", lwd = 2, col = colors_line[i],
       xlab = "qweek", ylab = "% of responses",
       main = labels[i])
  grid()
  abline(v = 30, col = "red", lty = 2, lwd = 1.2)  # Phase 1/2 boundary
  abline(v = 40, col = "red", lty = 2, lwd = 1.2)  # Phase 2/3 boundary
}

# 6th panel: shared legend
plot.new()
legend("left", legend = labels, col = colors_line, lwd = 2,
       title = "Response Level", bty = "n", cex = 1.1)

mtext("Compliance Response Trend Over Time", outer = TRUE, cex = 1.3, font = 2, line = 1)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))


# ---- 3.5 Compliance trend — by age group ----

## 3.5a All 5 levels per age group (one panel per age group)
level_order <- 1:5
colors_line <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")
age_groups  <- levels(df_yougov$age_group)

par(mfrow = c(3, 2))

for (g in age_groups) {
  sub_age <- df_yougov[df_yougov$age_group == g, ]
  
  tab    <- table(sub_age$qweek, sub_age$i12_health_6)
  tab    <- tab[, as.character(level_order)]
  pct    <- round(prop.table(tab, margin = 1) * 100, 2)
  qweeks <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks), ylim = c(0, max(pct, na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Age group:", g))
  
  for (i in seq_along(level_order)) {
    lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  }
  legend("topright", legend = paste("value", level_order),
         col = colors_line, lwd = 2, cex = 0.6, bty = "n")
}

par(mfrow = c(1, 1))

## 3.5b Each response level across all age groups — table + plot
# Prints table AND saves CSV for each level, then renders a combined chart

colors_age   <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba")
labels_level <- c("1 - Not at all", "2 - Rarely", "3 - Sometimes",
                  "4 - Frequently", "5 - Always")

par(mfrow = c(3, 2), oma = c(0, 0, 3, 0), mar = c(4, 4, 2, 1))

for (lvl in 1:5) {
  # Print table
  cat("\n", rep("=", 50), "\n", sep = "")
  cat("LEVEL", lvl, ":", labels_level[lvl], "\n")
  cat(rep("=", 50), "\n", sep = "")
  
  age_level_compl_result <- do.call(rbind, lapply(age_groups, function(g) {
    sub_age <- df_yougov[df_yougov$age_group == g, ]
    tab     <- table(sub_age$qweek, sub_age$i12_health_6)
    tab     <- tab[, as.character(1:5)]
    pct     <- round(prop.table(tab, margin = 1) * 100, 1)
    row     <- pct[, as.character(lvl)]
    names(row) <- paste0("qweek_", names(row))
    row
  }))
  rownames(age_level_compl_result) <- age_groups
  print(age_level_compl_result)
  
  # Save CSV
  write.csv(
    as.data.frame(age_level_compl_result),
    paste0("compliance_level_", lvl, "_", gsub(" - ", "_", labels_level[lvl]), ".csv")
  )
  cat("Saved: compliance_level_", lvl, "\n")
  
  # Plot panel for this level
  plot(NULL, xlim = range(as.integer(df_yougov$qweek), na.rm = TRUE),
       ylim = c(0, 50), xlab = "qweek", ylab = "% of responses",
       main = labels_level[lvl])
  
  for (i in seq_along(age_groups)) {
    sub_age <- df_yougov[df_yougov$age_group == age_groups[i], ]
    tab     <- table(sub_age$qweek, sub_age$i12_health_6)
    tab     <- tab[, as.character(1:5)]
    pct     <- round(prop.table(tab, margin = 1) * 100, 2)
    qweeks  <- as.integer(rownames(pct))
    lines(qweeks, pct[, as.character(lvl)], col = colors_age[i], lwd = 2)
  }
}

# 6th panel: shared legend
plot.new()
legend("left", legend = age_groups, col = colors_age, lwd = 2,
       title = "Age Group", bty = "n", cex = 1.1)

mtext("Compliance Response Trend by Age Group", outer = TRUE, cex = 1.3, font = 2, line = 1)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))

## 3.5c Overall age distribution by compliance level
tab_age_dist <- table(df_yougov$age_group, df_yougov$i12_health_6)
round(prop.table(tab_age_dist, margin = 1) * 100, 2)


# ---- 3.6 Compliance trend — by gender ----

gender_groups <- unique(na.omit(df_yougov$gender))
colors_line   <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")

## 3.6a One panel per gender, all 5 levels
par(mfrow = c(1, length(gender_groups)))

for (g in gender_groups) {
  sub_gender <- df_yougov[df_yougov$gender == g, ]
  tab        <- table(sub_gender$qweek, sub_gender$i12_health_6)
  tab        <- tab[, as.character(1:5)]
  pct        <- round(prop.table(tab, margin = 1) * 100, 2)
  qweeks     <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks), ylim = c(0, max(pct, na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Gender:", g))
  
  for (i in 1:5) lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  legend("topright", legend = paste("value", 1:5),
         col = colors_line, lwd = 2, cex = 0.6, bty = "n")
}
par(mfrow = c(1, 1))

## 3.6b Gender — low compliance (levels 1-2) only
par(mfrow = c(1, length(gender_groups)))

for (g in gender_groups) {
  sub_gender <- df_yougov[df_yougov$gender == g, ]
  tab        <- table(sub_gender$qweek, sub_gender$i12_health_6)
  tab        <- tab[, as.character(1:5)]
  pct        <- round(prop.table(tab, margin = 1) * 100, 2)
  qweeks     <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks),
       ylim = c(0, max(pct[, c("1", "2")], na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Gender:", g, "Level 1-2"))
  
  for (i in 1:2) lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  legend("topright", legend = paste("value", 1:2),
         col = colors_line[1:2], lwd = 2, cex = 0.6, bty = "n")
}

## 3.6c Gender — mid-high compliance (levels 3-5) only
par(mfrow = c(1, length(gender_groups)))

for (g in gender_groups) {
  sub_gender <- df_yougov[df_yougov$gender == g, ]
  tab        <- table(sub_gender$qweek, sub_gender$i12_health_6)
  tab        <- tab[, as.character(1:5)]
  pct        <- round(prop.table(tab, margin = 1) * 100, 2)
  qweeks     <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks),
       ylim = c(0, max(pct[, c("3", "4", "5")], na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Gender:", g, "Level 3-5"))
  
  for (i in 3:5) lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  legend("topright", legend = paste("value", 3:5),
         col = colors_line[3:5], lwd = 2, cex = 0.6, bty = "n")
}
par(mfrow = c(1, 1))

## 3.6d Compare male vs female per response level (5-panel chart)
colors_gender <- c("#377eb8", "#e41a1c")  # blue = male, red = female
labels_level  <- c("1 - Not at all", "2 - Rarely", "3 - Sometimes",
                   "4 - Frequently", "5 - Always")

par(mfrow = c(3, 2), oma = c(0, 0, 3, 0), mar = c(4, 4, 2, 1))

for (lvl in 1:5) {
  plot(NULL, xlim = range(as.integer(df_yougov$qweek), na.rm = TRUE),
       ylim = c(0, 50), xlab = "qweek", ylab = "% of responses",
       main = labels_level[lvl])
  
  # Commented-out phase shading (available if needed):
  #rect(xleft = 30, xright = 40,
  #     ybottom = par("usr")[3], ytop = par("usr")[4],
  #     col = rgb(1, 0, 0, alpha = 0.1), border = NA)
  
  for (i in seq_along(gender_groups)) {
    sub_gender <- df_yougov[df_yougov$gender == gender_groups[i], ]
    tab        <- table(sub_gender$qweek, sub_gender$i12_health_6)
    tab        <- tab[, as.character(1:5)]
    pct        <- round(prop.table(tab, margin = 1) * 100, 2)
    qweeks     <- as.integer(rownames(pct))
    lines(qweeks, pct[, as.character(lvl)], col = colors_gender[i], lwd = 2)
  }
}

plot.new()
legend("center", legend = gender_groups, col = colors_gender, lwd = 2,
       title = "Gender", bty = "n", cex = 1.1)

mtext("Compliance Response Trend by Gender", outer = TRUE, cex = 1.3, font = 2, line = 1)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))


# ---- 3.7 Compliance trend — by employment group ----

## 3.7a Create employment_group variable (grouped from employment_status)
df_yougov$employment_group <- NA
df_yougov$employment_group[df_yougov$employment_status %in%
                             c("Full time employment",
                               "Working full time (35 or more hours per week)")] <- "Full-time"

df_yougov$employment_group[df_yougov$employment_status %in%
                             c("Part time employment",
                               "Working part time (8-34 hours a week)",
                               "Working part time (Less than 8 hours a week)")] <- "Part-time"

df_yougov$employment_group[df_yougov$employment_status %in%
                             c("Not working",
                               "Not working - looking for work",
                               "Not working - not looking for work",
                               "Unemployed")] <- "Not working"

df_yougov$employment_group[df_yougov$employment_status == "Retired"] <- "Retired"

table(df_yougov$employment_group, useNA = "always")

## Employment group counts and percentages
employment_group_df         <- as.data.frame(table(df_yougov$employment_group))
names(employment_group_df)  <- c("Employment_Group", "Count")
employment_group_df$Percent <- round(
  employment_group_df$Count / sum(employment_group_df$Count) * 100, 2
)
employment_group_df

## Raw employment status count and percentage
emp_count <- table(df_yougov$employment_status)
emp_pct   <- round(prop.table(emp_count) * 100, 2)
data.frame(status = names(emp_count), count = as.integer(emp_count),
           percent = as.numeric(emp_pct))

## 3.7b One panel per employment group, all 5 levels
emp_groups  <- unique(na.omit(df_yougov$employment_group))
colors_line <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")

par(mfrow = c(2, 2))

for (g in emp_groups) {
  sub_emp <- df_yougov[df_yougov$employment_group == g, ]
  tab     <- table(sub_emp$qweek, sub_emp$i12_health_6)
  
  # Fill missing compliance levels with 0 to avoid column mismatch
  missing_cols <- setdiff(as.character(1:5), colnames(tab))
  if (length(missing_cols) > 0) {
    for (mc in missing_cols) {
      tab <- cbind(tab, matrix(0, nrow = nrow(tab), ncol = 1,
                               dimnames = list(NULL, mc)))
    }
  }
  tab    <- tab[, as.character(1:5)]
  pct    <- round(prop.table(tab, margin = 1) * 100, 2)
  qweeks <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks), ylim = c(0, max(pct, na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = g, cex.main = 0.9)
  
  for (i in 1:5) lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  legend("topright", legend = paste("value", 1:5),
         col = colors_line, lwd = 2, cex = 0.6, bty = "n")
}
par(mfrow = c(1, 1))

## 3.7c Compare all employment groups per response level (5-panel chart)
colors_emp   <- c("#d7191c", "#fdae61", "#2b83ba", "#31962D")
labels_level <- c("1 - Not at all", "2 - Rarely", "3 - Sometimes",
                  "4 - Frequently", "5 - Always")

par(mfrow = c(3, 2), oma = c(0, 0, 3, 0), mar = c(4, 4, 2, 1))

for (lvl in 1:5) {
  plot(NULL, xlim = range(as.integer(df_yougov$qweek), na.rm = TRUE),
       ylim = c(0, 50), xlab = "qweek", ylab = "% of responses",
       main = labels_level[lvl])
  
  for (i in seq_along(emp_groups)) {
    sub_emp <- df_yougov[df_yougov$employment_group == emp_groups[i], ]
    tab     <- table(sub_emp$qweek, sub_emp$i12_health_6)
    
    missing_cols <- setdiff(as.character(1:5), colnames(tab))
    if (length(missing_cols) > 0) {
      for (mc in missing_cols) {
        tab <- cbind(tab, matrix(0, nrow = nrow(tab), ncol = 1,
                                 dimnames = list(NULL, mc)))
      }
    }
    tab    <- tab[, as.character(1:5)]
    pct    <- round(prop.table(tab, margin = 1) * 100, 2)
    qweeks <- as.integer(rownames(pct))
    lines(qweeks, pct[, as.character(lvl)], col = colors_emp[i], lwd = 2)
  }
}

plot.new()
legend("center", legend = emp_groups, col = colors_emp, lwd = 2,
       title = "Employment Group", bty = "n", cex = 1.1)

mtext("Compliance Response Trend by Employment Group",
      outer = TRUE, cex = 1.3, font = 2, line = 1)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))

## 3.7d Retired group: gender comparison
sub_retired <- df_yougov[df_yougov$employment_group == "Retired", ]
table(sub_retired$gender, useNA = "always")

# One panel per gender within Retired group, all 5 levels
gender_groups <- unique(na.omit(sub_retired$gender))
colors_line   <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")

par(mfrow = c(1, length(gender_groups)))

for (g in gender_groups) {
  sub_g <- sub_retired[sub_retired$gender == g, ]
  tab   <- table(sub_g$qweek, sub_g$i12_health_6)
  
  missing_cols <- setdiff(as.character(1:5), colnames(tab))
  if (length(missing_cols) > 0) {
    for (mc in missing_cols) {
      tab <- cbind(tab, matrix(0, nrow = nrow(tab), ncol = 1,
                               dimnames = list(NULL, mc)))
    }
  }
  tab    <- tab[, as.character(1:5)]
  pct    <- round(prop.table(tab, margin = 1) * 100, 2)
  qweeks <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks), ylim = c(0, max(pct, na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Retired -", g))
  
  for (i in 1:5) lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  legend("topright", legend = paste("value", 1:5),
         col = colors_line, lwd = 2, cex = 0.6, bty = "n")
}
par(mfrow = c(1, 1))

## 3.7e Retired group: per level comparison by gender (5-panel chart)
sub_retired   <- df_yougov[df_yougov$employment_group == "Retired", ]
gender_groups <- unique(na.omit(sub_retired$gender))
colors_gender <- c("#377eb8", "#e41a1c")
labels_level  <- c("1 - Not at all", "2 - Rarely", "3 - Sometimes",
                   "4 - Frequently", "5 - Always")

par(mfrow = c(3, 2), oma = c(0, 0, 3, 0), mar = c(4, 4, 2, 1))

for (lvl in 1:5) {
  plot(NULL, xlim = range(as.integer(sub_retired$qweek), na.rm = TRUE),
       ylim = c(0, 50), xlab = "qweek", ylab = "% of responses",
       main = labels_level[lvl])
  
  for (i in seq_along(gender_groups)) {
    sub_g <- sub_retired[sub_retired$gender == gender_groups[i], ]
    tab   <- table(sub_g$qweek, sub_g$i12_health_6)
    
    missing_cols <- setdiff(as.character(1:5), colnames(tab))
    if (length(missing_cols) > 0) {
      for (mc in missing_cols) {
        tab <- cbind(tab, matrix(0, nrow = nrow(tab), ncol = 1,
                                 dimnames = list(NULL, mc)))
      }
    }
    tab    <- tab[, as.character(1:5)]
    pct    <- round(prop.table(tab, margin = 1) * 100, 2)
    qweeks <- as.integer(rownames(pct))
    lines(qweeks, pct[, as.character(lvl)], col = colors_gender[i], lwd = 2)
  }
}

plot.new()
legend("center", legend = gender_groups, col = colors_gender, lwd = 2,
       title = "Gender", bty = "n", cex = 1.1)

mtext("Compliance Response Trend - Retired Group by Gender",
      outer = TRUE, cex = 1.3, font = 2, line = 1)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))


# =============================================================================
# SECTION 4: HIDDEN PATTERN INVESTIGATION
# =============================================================================

# ---- 4.1 Identify unusual weeks (qweeks 30-50) ----
# Extract date ranges for each survey wave in the region of interest
hidden_sub              <- df_yougov[df_yougov$qweek %in% 30:50, c("qweek", "date")]
hidden_min_dates        <- aggregate(date ~ qweek, data = hidden_sub, FUN = min)
hidden_max_dates        <- aggregate(date ~ qweek, data = hidden_sub, FUN = max)
hidden_pattern_durations <- data.frame(
  qweek    = hidden_min_dates$qweek,
  min_date = hidden_min_dates$date,
  max_date = hidden_max_dates$date
)
hidden_pattern_durations

# ---- 4.2 Look up policy context during unusual weeks ----
# For each unusual qweek, extract corresponding OxCGRT policy data
df_oxcgrt_sub <- data.frame()
for (i in seq_len(nrow(hidden_pattern_durations))) {
  rows <- df_oxcgrt[df_oxcgrt$date_parsed >= hidden_pattern_durations$min_date[i] &
                      df_oxcgrt$date_parsed <= hidden_pattern_durations$max_date[i], ]
  rows$qweek  <- hidden_pattern_durations$qweek[i]
  df_oxcgrt_sub <- rbind(df_oxcgrt_sub, rows)
}
df_oxcgrt_sub[, c("qweek", "date_parsed", "StringencyIndex_Average",
                  "C6M_Stay.at.home.requirements", "ConfirmedCases")]


# =============================================================================
# SECTION 5: MODELLING
# =============================================================================

# ---- 5.1 Compute average stringency per survey wave (qweek) ----
# OxCGRT is daily; we aggregate to the survey wave period to merge with YouGov
qweek_range <- aggregate(date ~ qweek, data = df_yougov,
                         FUN = function(x) c(min = min(x), max = max(x)))
qweek_range <- data.frame(
  qweek    = qweek_range$qweek,
  min_date = as.Date(qweek_range$date[, "min"], origin = "1970-01-01"),
  max_date = as.Date(qweek_range$date[, "max"], origin = "1970-01-01")
)

# For each qweek, find the mean stringency across corresponding OxCGRT days
qweek_stringency_avg <- data.frame()
for (i in seq_len(nrow(qweek_range))) {
  current_qweek        <- qweek_range$qweek[i]
  qweek_start          <- qweek_range$min_date[i]
  qweek_end            <- qweek_range$max_date[i]
  oxcgrt_rows_in_qweek <- df_oxcgrt[df_oxcgrt$date_parsed >= qweek_start &
                                      df_oxcgrt$date_parsed <= qweek_end, ]
  avg_stringency       <- mean(oxcgrt_rows_in_qweek$StringencyIndex_Average, na.rm = TRUE)
  qweek_stringency_avg <- rbind(qweek_stringency_avg,
                                data.frame(qweek = current_qweek,
                                           stringency_avg = avg_stringency))
}

# Plot stringency over time with phase boundaries shaded
plot(qweek_stringency_avg$qweek, qweek_stringency_avg$stringency_avg,
     type = "n",
     xlab = "qweek", ylab = "Stringency Index (avg)",
     main = "Policy Stringency over Time")

rect(xleft = 30, xright = 40,                          # Phase 2 transition period
     ybottom = par("usr")[3], ytop = par("usr")[4],
     col = rgb(1, 0, 0, alpha = 0.15), border = NA)

lines(qweek_stringency_avg$qweek, qweek_stringency_avg$stringency_avg,
      lwd = 2, col = "steelblue")
abline(v = 30, col = "red", lty = 2, lwd = 1.2)       # Phase 1/2 boundary
abline(v = 40, col = "red", lty = 2, lwd = 1.2)       # Phase 2/3 boundary
grid()

# ---- 5.2 Merge stringency with YouGov and fit interaction model ----
df_yougov_with_stringency <- merge(df_yougov, qweek_stringency_avg, by = "qweek")

# Model: compliance ~ stringency × gender × employment
# Tests whether stringency interacts with demographics to predict compliance
gender_employment_model <- lm(
  i12_health_6 ~ stringency_avg * gender * employment_group,
  data = df_yougov_with_stringency
)
summary(gender_employment_model)

# ---- 5.3 Retired men by state — compliance level analysis ----
sub_retired_men <- df_yougov[df_yougov$employment_group == "Retired" &
                               df_yougov$gender == "Male", ]

# Average compliance by state (for ordering)
state_compliance <- aggregate(i12_health_6 ~ state, data = sub_retired_men,
                              FUN = mean, na.rm = TRUE)
state_compliance <- state_compliance[order(-state_compliance$i12_health_6), ]

# Restrict to 5 major Australian states
states_to_keep           <- c("New South Wales", "Queensland", "Victoria",
                              "South Australia", "Western Australia")
sub_retired_men_filtered <- sub_retired_men[sub_retired_men$state %in% states_to_keep, ]
colors_state             <- c("#e41a1c", "#377eb8", "#4daf4a", "#984ea3", "#ff7f00")

## Line chart: Level 1 (Not at all) by state over time
plot(NULL, xlim = range(as.integer(sub_retired_men_filtered$qweek), na.rm = TRUE),
     ylim = c(0, 50),
     xlab = "qweek", ylab = "% of responses (Level 1 - Not at all)",
     main = "Retired Men - Level 1 by State (major states only)")

for (i in seq_along(states_to_keep)) {
  sub_state    <- sub_retired_men_filtered[sub_retired_men_filtered$state == states_to_keep[i], ]
  tab          <- table(sub_state$qweek, sub_state$i12_health_6)
  missing_cols <- setdiff(as.character(1:5), colnames(tab))
  if (length(missing_cols) > 0) {
    for (mc in missing_cols) {
      tab <- cbind(tab, matrix(0, nrow = nrow(tab), ncol = 1, dimnames = list(NULL, mc)))
    }
  }
  tab    <- tab[, as.character(1:5)]
  pct    <- round(prop.table(tab, margin = 1) * 100, 2)
  qweeks <- as.integer(rownames(pct))
  lines(qweeks, pct[, "1"], col = colors_state[i], lwd = 2)
}
legend("topright", legend = states_to_keep, col = colors_state, lwd = 2, cex = 0.7, bty = "n")

## Stacked area chart: share of Level 1 responses by state
all_qweeks   <- sort(unique(as.integer(sub_retired_men_filtered$qweek)))
count_matrix <- matrix(0, nrow = length(states_to_keep), ncol = length(all_qweeks),
                       dimnames = list(states_to_keep, all_qweeks))

for (i in seq_along(states_to_keep)) {
  sub_state              <- sub_retired_men_filtered[sub_retired_men_filtered$state == states_to_keep[i], ]
  level1_count           <- table(sub_state$qweek[sub_state$i12_health_6 == 1])
  count_matrix[i, names(level1_count)] <- level1_count
}

total_per_qweek          <- colSums(count_matrix)
pct_matrix               <- t(t(count_matrix) / total_per_qweek) * 100
pct_matrix[is.nan(pct_matrix)] <- 0
cum_matrix               <- apply(pct_matrix, 2, cumsum)

plot(NULL, xlim = range(all_qweeks), ylim = c(0, 100),
     xlab = "qweek", ylab = "% share of Level 1 responses")

for (i in seq_along(states_to_keep)) {
  upper <- cum_matrix[i, ]
  lower <- if (i == 1) rep(0, length(all_qweeks)) else cum_matrix[i - 1, ]
  polygon(c(all_qweeks, rev(all_qweeks)), c(upper, rev(lower)),
          col = colors_state[i], border = NA)
}
legend("topleft", legend = states_to_keep, fill = colors_state, cex = 0.7, bty = "n")


# =============================================================================
# SECTION 6: DISCUSSION SUPPORT ANALYSIS
# =============================================================================
# These checks provide supporting evidence for findings discussed in the report.
# Results are saved to Analysis/ folder for direct reference.

# ---- 6.1 Age non-compliance — ease of isolation and fear ----

## i10_health: How easy/difficult to self-isolate for 7 days (by age group)
i10_by_age     <- table(df_yougov$age_group, df_yougov$i10_health)
i10_by_age_pct <- round(prop.table(i10_by_age, margin = 1) * 100, 1)
print(i10_by_age)
cat("\n% within age group:\n")
print(i10_by_age_pct)

## Fear of COVID (WCRV_4) by age group
# Confirms Over 60 has lowest fear despite highest clinical risk
fear_by_age <- round(
  prop.table(table(df_yougov$age_group, df_yougov$WCRV_4), margin = 1) * 100, 1
)
cat("FEAR OF COVID BY AGE GROUP\n")
print(fear_by_age)
write.csv(fear_by_age, "Analysis/fear_covid_all_level.csv")


# ---- 6.2 Fear of COVID per week — by individual age group ----

## 18-30 group: fear per survey wave
sub_18_30       <- df_yougov[df_yougov$age_group == "18-30", ]
fear_18_30_week <- round(
  prop.table(table(sub_18_30$qweek, sub_18_30$WCRV_4), margin = 1) * 100, 1
)
fear_transposed <- t(as.data.frame.matrix(fear_18_30_week))  # weeks as columns
cat("FEAR OF COVID — 18-30 (weeks on columns)\n")
print(fear_transposed)
write.csv(fear_transposed, "Analysis/fear_covid_18_30_per_week.csv")

## 30-45 group: fear per survey wave
sub_30_45          <- df_yougov[df_yougov$age_group == "30-45", ]
fear_30_45_week    <- round(
  prop.table(table(sub_30_45$qweek, sub_30_45$WCRV_4), margin = 1) * 100, 1
)
fear_30_45_transposed <- t(as.data.frame.matrix(fear_30_45_week))
cat("FEAR OF COVID — 30-45 (weeks on columns)\n")
print(fear_30_45_transposed)
write.csv(fear_30_45_transposed, "Analysis/fear_covid_30_45_per_week.csv")


# ---- 6.3 Fear of COVID — all groups, each response level saved separately ----
# Saves one CSV per fear response level, all age groups as rows

all_groups <- c("18-30", "30-45", "45-60", "Over 60")

response_labels <- c(
  "Very_scared"     = "I am very scared that I will contract the Coronavirus (COVID-19)",
  "Fairly_scared"   = "I am fairly scared that I will contract the Coronavirus (COVID-19)",
  "Not_very_scared" = "I am not very scared that I will contract the Coronavirus (COVID-19)",
  "Not_at_all"      = "I am not at all scared that I will contract the Coronavirus (COVID-19)",
  "Dont_know"       = "Don't know",
  "Already_had"     = "Not applicable - I have already contracted Coronavirus (COVID-19)"
)

for (short_name in names(response_labels)) {
  full_label <- response_labels[short_name]
  
  result <- do.call(rbind, lapply(all_groups, function(g) {
    sub <- df_yougov[df_yougov$age_group == g, ]
    tab <- round(
      prop.table(table(sub$qweek, sub$WCRV_4), margin = 1) * 100, 1
    )
    if (!full_label %in% colnames(tab)) return(NULL)
    row        <- tab[, full_label]
    names(row) <- paste0("week_", names(row))
    row
  }))
  
  rownames(result) <- all_groups
  filename         <- paste0("Analysis/fear_", short_name, "_all_groups.csv")
  write.csv(as.data.frame(result), filename)
  cat("Saved:", filename, "\n")
}


# ---- 6.4 Depression (PHQ4_2, PHQ4_3) — by age group per week ----
# PHQ4_2 = feeling down/depressed/hopeless
# PHQ4_3 = feeling nervous/anxious/on edge
# Higher "Nearly every day" % = worse mental health burden

## 18-30 group
sub_18_30    <- df_yougov[df_yougov$age_group == "18-30", ]

phq4_2_week <- round(
  prop.table(table(sub_18_30$qweek, sub_18_30$PHQ4_2), margin = 1) * 100, 1
)
print(phq4_2_week)
write.csv(t(as.data.frame.matrix(phq4_2_week)), "Analysis/PHQ4_2_18_30_per_week.csv")

phq4_3_week <- round(
  prop.table(table(sub_18_30$qweek, sub_18_30$PHQ4_3), margin = 1) * 100, 1
)
print(phq4_3_week)
write.csv(t(as.data.frame.matrix(phq4_3_week)), "Analysis/PHQ4_3_18_30_per_week.csv")

## 45-60 and Over 60 groups
for (g in c("45-60", "Over 60")) {
  sub <- df_yougov[df_yougov$age_group == g, ]
  
  phq4_2_week <- round(
    prop.table(table(sub$qweek, sub$PHQ4_2), margin = 1) * 100, 1
  )
  cat("\n", rep("=", 50), "\n", sep = "")
  cat("PHQ4_2 (Depressed) — Age Group:", g, "\n")
  cat(rep("=", 50), "\n", sep = "")
  print(phq4_2_week)
  write.csv(t(as.data.frame.matrix(phq4_2_week)),
            paste0("Analysis/PHQ4_2_", gsub(" ", "_", g), "_per_week.csv"))
  
  phq4_3_week <- round(
    prop.table(table(sub$qweek, sub$PHQ4_3), margin = 1) * 100, 1
  )
  cat("\n", rep("=", 50), "\n", sep = "")
  cat("PHQ4_3 (Anxious) — Age Group:", g, "\n")
  cat(rep("=", 50), "\n", sep = "")
  print(phq4_3_week)
  write.csv(t(as.data.frame.matrix(phq4_3_week)),
            paste0("Analysis/PHQ4_3_", gsub(" ", "_", g), "_per_week.csv"))
  
  cat("Saved files for", g, "\n")
}

## PHQ4_2 across all age groups — "Nearly every day" level only (worst depression)
phq4_2_by_age    <- round(
  prop.table(
    table(df_yougov$age_group, df_yougov$qweek, df_yougov$PHQ4_2),
    margin = c(1, 2)
  ) * 100, 1
)
nearly_every_day <- phq4_2_by_age[, , "Nearly every day"]
nearly_every_day
write.csv(as.data.frame(nearly_every_day), "Analysis/PHQ4_2_nearly_every_day_by_age.csv")

## PHQ4_2 and PHQ4_3 across all employment groups per week
phq4_2_by_emp <- round(
  prop.table(
    table(df_yougov$employment_group, df_yougov$qweek, df_yougov$PHQ4_2),
    margin = c(1, 2)
  ) * 100, 1
)
phq4_3_by_emp <- round(
  prop.table(
    table(df_yougov$employment_group, df_yougov$qweek, df_yougov$PHQ4_3),
    margin = c(1, 2)
  ) * 100, 1
)
write.csv(as.data.frame(phq4_2_by_emp), "Analysis/PHQ4_2_by_employment.csv")
write.csv(as.data.frame(phq4_3_by_emp), "Analysis/PHQ4_3_by_employment.csv")


# ---- 6.5 Household size and children — by age group ----
# Used to support the 30-45 family protection motivation argument

## Household size: 30-45 group only
household_tab <- round(prop.table(table(sub_30_45$household_size)) * 100, 1)
print(household_tab)

## Household size: all age groups
household_all <- round(
  prop.table(table(df_yougov$age_group, df_yougov$household_size), margin = 1) * 100, 1
)
print(household_all)
write.csv(as.data.frame(household_all), "Analysis/household_size_all_level.csv")

## Children under 18 in household: all age groups
children_all <- round(
  prop.table(table(df_yougov$age_group, df_yougov$household_children), margin = 1) * 100, 1
)
write.csv(as.data.frame(children_all), "Analysis/children_all.csv")


# ---- 6.6 Employment group breakdown ----
# Supports analysis of not working vs full-time fatigue patterns

## Age composition within each employment group
# Answers: "Is the not working group mostly young people?"
age_within_emp <- round(
  prop.table(table(df_yougov$employment_group, df_yougov$age_group), margin = 1) * 100, 1
)
print(age_within_emp)

## Ease of self-isolation by employment group (i10_health)
# Used to test whether practical barriers explain not working group fatigue
i10_emp <- round(
  prop.table(table(df_yougov$employment_group, df_yougov$i10_health), margin = 1) * 100, 1
)
print(i10_emp)

## Life satisfaction (Cantril ladder) by employment group
# Lower score for not working → supports financial stress argument
df_yougov$cantril_num <- as.numeric(df_yougov$cantril_ladder)
cantril_emp <- tapply(
  df_yougov$cantril_num,
  df_yougov$employment_group,
  function(x) round(mean(x, na.rm = TRUE), 2)
)
print(cantril_emp)


# =============================================================================
# SECTION 7: SAVE ENVIRONMENT
# =============================================================================
# Save key dataframes to .RData for use in the models script
# Includes: df_yougov, df_oxcgrt, df_oxcgrt_sub,
#           df_yougov_with_stringency, qweek_stringency_avg

save(df_yougov, df_oxcgrt, df_oxcgrt_sub, df_yougov_with_stringency,
     qweek_stringency_avg,
     file = "Covid_data_prepared.RData")

cat("Environment saved to Covid_data_prepared.RData\n")
