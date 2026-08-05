# 1. LOADING DATASETS 
## OXCGRT - Policy trackers
df_oxcgrt <- read.csv(
  "C:/Users/Quyen/OneDrive/OneDrive - Adelaide University/Anthony Mays's files - Covid_Pham_Q/Code/scripts/data/raw/oxcgrt-data/OxCGRT_nat_latest.csv",
  na.strings = c("Missing value", "missing value", "", " "),
  stringsAsFactors = FALSE
)

## YOUGOV - Behaviour survey
tmp_dir  <- tempdir()
zip_path <- "C:/Users/Quyen/OneDrive/OneDrive - Adelaide University/Anthony Mays's files - Covid_Pham_Q/Code/scripts/data/raw/covid-19-tracker/data/australia.zip"
csv_name <- unzip(zip_path, list = TRUE)$Name[1]
unzip(zip_path, files = csv_name, exdir = tmp_dir)
df_yougov <- read.csv(file.path(tmp_dir, csv_name), stringsAsFactors = FALSE)
df_yougov

# 2. EDA 
## Standardise missing markers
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

## Data exploration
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

# 2. DATA EXPLORATION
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
