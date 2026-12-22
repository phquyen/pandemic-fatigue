# 01_prepare_data.R
# Downloads the two public sources, cleans them, and joins each survey response
# to the rules in force in that person's state on that day.
# Output: data/survey.rds (not committed: the survey microdata is YouGov copyright)

suppressPackageStartupMessages(library(dplyr))

yougov_url <- "https://raw.githubusercontent.com/YouGov-Data/covid-19-tracker/master/data/australia.zip"
policy_url <- "https://raw.githubusercontent.com/OxCGRT/covid-policy-tracker/master/data/Australia/OxCGRT_AUS_latest.csv"

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
fetch <- function(url, dest) {
  if (!file.exists(dest)) download.file(url, dest, mode = "wb", quiet = TRUE)
  dest
}
yougov_zip <- fetch(yougov_url, "data/raw/yougov_australia.zip")
policy_csv <- fetch(policy_url, "data/raw/oxcgrt_australia_states.csv")

# --- Survey -------------------------------------------------------------------
csv_name <- unzip(yougov_zip, list = TRUE)$Name[1]
raw <- read.csv(unz(yougov_zip, csv_name), stringsAsFactors = FALSE,
                na.strings = c("", " ", "Missing value", "missing value"))

response_scale <- c("Not at all" = 1, "Rarely" = 2, "Sometimes" = 3,
                    "Frequently" = 4, "Always" = 5)

survey <- raw |>
  transmute(
    wave   = as.integer(gsub("[^0-9]", "", qweek)),
    date   = as.Date(trimws(endtime), format = "%d/%m/%Y"),
    state, gender, age, weight,
    # "Avoided going out in general", 1 = Not at all ... 5 = Always
    avoid_out = unname(response_scale[i12_health_6]),
    # Asked only in some waves: fear in waves 4-16, children in waves 39-54
    scared = case_when(grepl("very scared|fairly scared", WCRV_4) & !grepl("not very", WCRV_4) ~ TRUE,
                       grepl("not very|not at all", WCRV_4) ~ FALSE),
    children = case_when(household_children %in% c("1", "2", "3", "4", "5 or more") ~ TRUE,
                         household_children == "0" | grepl("^None", household_children) ~ FALSE),
    age_group = cut(age, c(17, 30, 45, 60, Inf),
                    labels = c("18-30", "31-45", "46-60", "61+")),
    employment = case_when(
      grepl("full time", employment_status, ignore.case = TRUE) ~ "Full-time",
      grepl("part time", employment_status, ignore.case = TRUE) ~ "Part-time",
      employment_status == "Retired" ~ "Retired",
      grepl("not working|unemployed", employment_status, ignore.case = TRUE) ~ "Not working"
    )
  )

# --- State-level policy -------------------------------------------------------
policy <- read.csv(policy_csv, stringsAsFactors = FALSE) |>
  filter(Jurisdiction == "STATE_TOTAL") |>
  transmute(state = RegionName,
            date = as.Date(as.character(Date), "%Y%m%d"),
            stringency = StringencyIndex_Average,
            # 0 none, 1 recommended, 2-3 required to stay home (with exceptions)
            stay_home_level = C6M_Stay.at.home.requirements)

survey <- survey |>
  left_join(policy, by = c("state", "date"), relationship = "many-to-one") |>
  mutate(order = factor(case_when(stay_home_level >= 2 ~ "Order",
                                  stay_home_level == 1 ~ "Advice",
                                  stay_home_level == 0 ~ "None"),
                        levels = c("None", "Advice", "Order")),
         state_wave = paste(state, wave))

# --- Checks: stop the pipeline if anything looks wrong --------------------------
stopifnot(
  "unexpected row count"       = nrow(survey) == 53833,
  "expected 54 survey waves"   = identical(sort(unique(survey$wave)), 1:54),
  "missing values after join"  = !anyNA(select(survey, -scared, -children)),
  "outcome outside 1-5"        = all(survey$avoid_out %in% 1:5),
  "dates outside study period" = all(survey$date >= as.Date("2020-04-01") &
                                       survey$date <= as.Date("2022-03-31"))
)

saveRDS(survey, "data/survey.rds")
cat("Prepared", nrow(survey), "responses,", length(unique(survey$wave)), "waves\n")
