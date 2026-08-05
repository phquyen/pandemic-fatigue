# 1. LOADING DATASETS 
## OXCGRT - Policy trackers
df_oxcgrt <- read.csv(
  "C:/Users/Quyen/OneDrive/OneDrive - Adelaide University/Anthony Mays's files - Covid_Pham_Q/Code/scripts/data/raw/oxcgrt-data/OxCGRT_nat_latest.csv",
  na.strings = c("Missing value", "missing value", "", " "),
  stringsAsFactors = FALSE
)
df_oxcgrt <- df_oxcgrt[df_oxcgrt$CountryName == "Australia", ]

## YOUGOV - Behaviour survey
tmp_dir  <- tempdir()
zip_path <- "C:/Users/Quyen/OneDrive/OneDrive - Adelaide University/Anthony Mays's files - Covid_Pham_Q/Code/scripts/data/raw/covid-19-tracker/data/australia.zip"
csv_name <- unzip(zip_path, list = TRUE)$Name[1]
unzip(zip_path, files = csv_name, exdir = tmp_dir)
df_yougov <- read.csv(file.path(tmp_dir, csv_name), stringsAsFactors = FALSE)
df_yougov$qweek <- as.integer(
  regmatches(df_yougov$qweek,
             regexpr("[0-9]+", df_yougov$qweek))
)

# 2. EDA 
## Standardize missing markers
na_markers <- c("Missing value", "missing value", " ", "")
df_yougov[df_yougov == "Missing value"] <- NA
df_yougov[df_yougov == "missing value"] <- NA
df_yougov[df_yougov == " "] <- NA
df_yougov[df_yougov == ""] <- NA

## Basic checks

cat("YouGov shape:", nrow(df_yougov), "x", ncol(df_yougov), "\n") # 53833 x 513
cat("OxCGRT shape:", nrow(df_oxcgrt), "x", ncol(df_oxcgrt), "\n") # 202819 x 61
cat("YouGov duplicates:", sum(duplicated(df_yougov)), "\n") # 0
cat("OxCGRT duplicates:", sum(duplicated(df_oxcgrt)), "\n") # 0

## Data missing 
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
data_exploration(df_yougov) # 447 cols over 80% missing values - 38 cols 50%
data_exploration(df_oxcgrt) # 3 cols over 80% missing values - 5 cols 50%

## Date parse
df_yougov$endtime_date <- as.POSIXct(
  trimws(df_yougov$endtime),
  format = "%d/%m/%Y %H:%M",   # adjust if format differs
  tz = "UTC"
)
df_yougov$date <- as.Date(df_yougov$endtime_date)
df_yougov$year <- as.integer(format(df_yougov$endtime_date, "%Y"))
df_yougov$month <- as.integer(format(df_yougov$endtime_date, "%m"))
df_yougov$week <- as.integer(format(df_yougov$endtime_date, "%V"))  # ISO week
df_yougov$day_of_year <- as.integer(format(df_yougov$endtime_date, "%j"))
df_yougov$fortnight <- ((df_yougov$day_of_year - 1) %/% 14) + 1

df_oxcgrt$date_parsed <- as.Date(as.character(df_oxcgrt$Date), format = "%Y%m%d")
df_oxcgrt$year <- as.integer(format(df_oxcgrt$date_parsed, "%Y"))
df_oxcgrt$month <- as.integer(format(df_oxcgrt$date_parsed, "%m"))
df_oxcgrt$day <- as.integer(format(df_oxcgrt$date_parsed, "%d"))
df_oxcgrt$day_of_year <- as.integer(format(df_oxcgrt$date_parsed, "%j"))
df_oxcgrt$fortnight <- ((df_oxcgrt$day_of_year - 1) %/% 14) + 1

## Encode response value
compliance_order <- c("Not at all" = 1, "Rarely" = 2, "Sometimes" = 3,
                      "Frequently" = 4, "Always" = 5)
df_yougov$i12_health_6 <- compliance_order[df_yougov$i12_health_6]

## Age group adding
df_yougov$age_group <- cut(
  df_yougov$age,
  breaks = c(0, 30, 45, 60, 100),
  labels = c("18-30", "30-45", "45-60", "Over 60")
)

# 3. DATA EXPLORATION
## gender count 
table(df_yougov$gender)
gender_count <- table(df_yougov$gender)
gender_pct <- round(prop.table(gender_count) * 100, 2)
data.frame(count = as.integer(gender_count), pct = as.numeric(gender_pct),
           row.names = names(gender_count))

## age 
summary(df_yougov$age)
boxplot(df_yougov$age, main = "Age distribution", ylab = "Age", col = "steelblue")

## employment status
table(df_yougov$employment_status)
round(prop.table(table(df_yougov$employment_status)) * 100, 2)

## household size
table(df_yougov$household_size)

## Staying at home policy requirement 
stay_home_policy <- df_oxcgrt[, c("date_parsed", "C6M_Stay.at.home.requirements")]
stay_home_policy <- stay_home_policy[order(stay_home_policy$date_parsed), ]

r <- rle(stay_home_policy$C6M_Stay.at.home.requirements)
end_idx   <- cumsum(r$lengths)
start_idx <- end_idx - r$lengths + 1

stay_at_home_result <- data.frame(
  value    = r$values,
  min_date = stay_home_policy$date_parsed[start_idx],
  max_date = stay_home_policy$date_parsed[end_idx]
)
stay_at_home_result$days_count <- as.integer(stay_at_home_result$max_date - stay_at_home_result$min_date) + 1
stay_at_home_result # usually switch on-off 

## Response value level
avoid_social_res_count <- table(df_yougov$i12_health_6)
avoid_social_res_count_pct <- round(prop.table(avoid_social_res_count) * 100, 2)
data.frame(
  value = names(avoid_social_res_count),
  count = as.integer(avoid_social_res_count),
  pct   = as.numeric(avoid_social_res_count_pct)
)

## Response value level per qweek
avoid_social_res_count_qweek <- table(df_yougov$qweek, df_yougov$i12_health_6)
avoid_social_res_count_qweek_pct <- round(prop.table(avoid_social_res_count_qweek, margin = 1) * 100, 2)
avoid_social_res_count_qweek_result <- as.data.frame(avoid_social_res_count_qweek_pct)
names(avoid_social_res_count_qweek_result) <- c("qweek", "value", "pct")
avoid_social_res_count_qweek_result

### Overall response value 
avoid_social_res_count_qweek_result$qweek <- as.integer(as.character(avoid_social_res_count_qweek_result$qweek))
avoid_social_res_count_qweek_result$value <- as.integer(as.character(avoid_social_res_count_qweek_result$value))
values <- sort(unique(avoid_social_res_count_qweek_result$value))
colors_line <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")

plot(NULL, xlim = range(avoid_social_res_count_qweek_result$qweek),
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

### Display separately
avoid_social_res_count_qweek_result$qweek <- as.integer(as.character(avoid_social_res_count_qweek_result$qweek))
avoid_social_res_count_qweek_result$value <- as.integer(as.character(avoid_social_res_count_qweek_result$value))

values <- sort(unique(avoid_social_res_count_qweek_result$value))
colors_line <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")

par(mfrow = c(3, 2))  

for (i in seq_along(values)) {
  sub <- avoid_social_res_count_qweek_result[
    avoid_social_res_count_qweek_result$value == values[i], ]
  sub <- sub[order(sub$qweek), ]
  
  plot(sub$qweek, sub$pct, type = "l", lwd = 2, col = colors_line[i],
       xlab = "qweek", ylab = "% of responses",
       main = paste("value", values[i]))
  grid()
}

par(mfrow = c(1, 1))


## ------ AGE GROUP
## Response level per age group 
level_order  <- 1:5
colors_line  <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")
age_groups   <- levels(df_yougov$age_group)

par(mfrow = c(3, 2))

for (g in age_groups) {
  sub_age <- df_yougov[df_yougov$age_group == g, ]
  
  tab <- table(sub_age$qweek, sub_age$i12_health_6)
  tab <- tab[, as.character(level_order)]  
  pct <- round(prop.table(tab, margin = 1) * 100, 2)
  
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

## Response level (each level, all age groups in one chart)
age_groups   <- levels(df_yougov$age_group)
colors_age   <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba")

par(mfrow = c(3, 2))

for (lvl in 1:5) {
  plot(NULL, xlim = range(as.integer(df_yougov$qweek), na.rm = TRUE),
       ylim = c(0, 50),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Level", lvl))
  
  for (i in seq_along(age_groups)) {
    sub_age <- df_yougov[df_yougov$age_group == age_groups[i], ]
    
    tab <- table(sub_age$qweek, sub_age$i12_health_6)
    tab <- tab[, as.character(1:5)]
    pct <- round(prop.table(tab, margin = 1) * 100, 2)
    
    qweeks <- as.integer(rownames(pct))
    lines(qweeks, pct[, as.character(lvl)], col = colors_age[i], lwd = 2)
  }
  
  legend("topright", legend = age_groups, col = colors_age,
         lwd = 2, cex = 0.6, bty = "n")
}

par(mfrow = c(1, 1))

## -------- GENDER
## Response level per gender
gender_groups <- unique(na.omit(df_yougov$gender))
colors_line   <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")

par(mfrow = c(1, length(gender_groups)))

for (g in gender_groups) {
  sub_gender <- df_yougov[df_yougov$gender == g, ]
  
  tab <- table(sub_gender$qweek, sub_gender$i12_health_6)
  tab <- tab[, as.character(1:5)]
  pct <- round(prop.table(tab, margin = 1) * 100, 2)
  
  qweeks <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks), ylim = c(0, max(pct, na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Gender:", g))
  
  for (i in 1:5) {
    lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  }
  
  legend("topright", legend = paste("value", 1:5),
         col = colors_line, lwd = 2, cex = 0.6, bty = "n")
}

par(mfrow = c(1, 1))


## Response level per gender - split low (1-2) vs mid-high (3-5)
gender_groups <- unique(na.omit(df_yougov$gender))
colors_line   <- c("#d7191c", "#fdae61", "#75460D", "#2b83ba", "#31962D")
# Group 1: value 1-2 (low compliance) 
par(mfrow = c(1, length(gender_groups)))

for (g in gender_groups) {
  sub_gender <- df_yougov[df_yougov$gender == g, ]
  
  tab <- table(sub_gender$qweek, sub_gender$i12_health_6)
  tab <- tab[, as.character(1:5)]
  pct <- round(prop.table(tab, margin = 1) * 100, 2)
  
  qweeks <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks), ylim = c(0, max(pct[, c("1","2")], na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Gender:", g, "Level 1-2"))
  
  for (i in 1:2) {
    lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  }
  
  legend("topright", legend = paste("value", 1:2),
         col = colors_line[1:2], lwd = 2, cex = 0.6, bty = "n")
}

# Group 2: value 3-5 (mid-high compliance) 
par(mfrow = c(1, length(gender_groups)))

for (g in gender_groups) {
  sub_gender <- df_yougov[df_yougov$gender == g, ]
  
  tab <- table(sub_gender$qweek, sub_gender$i12_health_6)
  tab <- tab[, as.character(1:5)]
  pct <- round(prop.table(tab, margin = 1) * 100, 2)
  
  qweeks <- as.integer(rownames(pct))
  
  plot(NULL, xlim = range(qweeks), ylim = c(0, max(pct[, c("3","4","5")], na.rm = TRUE)),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Gender:", g, "Level 3-5"))
  
  for (i in 3:5) {
    lines(qweeks, pct[, i], col = colors_line[i], lwd = 2)
  }
  
  legend("topright", legend = paste("value", 3:5),
         col = colors_line[3:5], lwd = 2, cex = 0.6, bty = "n")
}

par(mfrow = c(1, 1))

## Compare each level for male and female 
gender_groups <- unique(na.omit(df_yougov$gender))
colors_gender <- c("#377eb8", "#e41a1c")  # blue male/ red female

par(mfrow = c(3, 2))

for (lvl in 1:5) {
  plot(NULL, xlim = range(as.integer(df_yougov$qweek), na.rm = TRUE),
       ylim = c(0, 50),
       xlab = "qweek", ylab = "% of responses",
       main = paste("Level", lvl))
  
  for (i in seq_along(gender_groups)) {
    sub_gender <- df_yougov[df_yougov$gender == gender_groups[i], ]
    
    tab <- table(sub_gender$qweek, sub_gender$i12_health_6)
    tab <- tab[, as.character(1:5)]
    pct <- round(prop.table(tab, margin = 1) * 100, 2)
    
    qweeks <- as.integer(rownames(pct))
    lines(qweeks, pct[, as.character(lvl)], col = colors_gender[i], lwd = 2)
  }
  
  legend("topright", legend = gender_groups, col = colors_gender,
         lwd = 2, cex = 0.6, bty = "n")
}

par(mfrow = c(1, 1))
