df_oxcgrt_lockdown_check  <- read.csv(
  "C:/Users/Quyen/OneDrive/OneDrive - Adelaide University/Anthony Mays's files - Covid_Pham_Q/Code/scripts/data/raw/oxcgrt-data/OxCGRT_nat_latest.csv",
  na.strings = c("Missing value", "missing value", "", " "),
  stringsAsFactors = FALSE
)

names(df_oxcgrt_lockdown_check)[grepl("C6", names(df_oxcgrt_lockdown_check), ignore.case = TRUE)]

lockdown_summary <- df_oxcgrt_lockdown_check %>%
  select(CountryName, CountryCode, Date, C6M_Stay.at.home.requirements) %>%
  filter(!is.na(C6M_Stay.at.home.requirements))

countries_any_lockdown <- lockdown_summary %>%
  filter(C6M_Stay.at.home.requirements >= 1) %>%
  distinct(CountryName, CountryCode) %>%
  arrange(CountryName)

countries_full_lockdown <- lockdown_summary %>%
  filter(C6M_Stay.at.home.requirements == 3) %>%
  distinct(CountryName, CountryCode) %>%
  arrange(CountryName)

lockdown_by_country <- lockdown_summary %>%
  group_by(CountryName, CountryCode) %>%
  summarise(
    max_C6_level = max(C6M_Stay.at.home.requirements, na.rm = TRUE),
    days_full_lockdown = sum(C6M_Stay.at.home.requirements == 3, na.rm = TRUE),
    days_partial_lockdown = sum(C6M_Stay.at.home.requirements == 2, na.rm = TRUE),
    days_recommended = sum(C6M_Stay.at.home.requirements == 1, na.rm = TRUE),
    first_lockdown_date = min(Date[C6M_Stay.at.home.requirements >= 1], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(max_C6_level), desc(days_full_lockdown))

write.csv(lockdown_by_country, "lockdown_summary_by_country.csv", row.names = FALSE)
