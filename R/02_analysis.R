# 02_analysis.R
# Q1. Which age groups reduced "avoiding going out" first, and by how much?
# Q2. Was it fatigue, or did behaviour follow the rules?
# All results are written to outputs/tables/.

suppressPackageStartupMessages({library(dplyr); library(sandwich); library(MASS)})
select <- dplyr::select
survey <- readRDS("data/survey.rds")
save_table <- function(x, name) {
  write.csv(x, file.path("outputs/tables", paste0(name, ".csv")), row.names = FALSE)
  cat("\n==", name, "==\n"); print(as.data.frame(x), digits = 3)
}

# People answering in the same state and wave share the same conditions, so
# standard errors are clustered by state x wave. Estimates use survey weights.
fit <- function(formula, data) {
  environment(formula) <- environment()
  lm(formula, data = data, weights = weight)
}
tidy_fit <- function(model, cluster) {
  b <- coef(model); se <- sqrt(diag(vcovCL(model, cluster = cluster)))
  data.frame(term = names(b), estimate = b, se = se, low = b - 1.96 * se,
             high = b + 1.96 * se, p = 2 * pnorm(-abs(b / se)), row.names = NULL)
}

# --- 0. Version 1 result, reproduced --------------------------------------------
v1_data <- mutate(survey, phase = cut(wave, c(0, 30, 40, 54), labels = c("P1", "P2", "P3")))
v1 <- lm(avoid_out ~ phase * age_group, v1_data)
save_table(data.frame(term = names(coef(v1)), estimate = coef(v1)), "v1_reproduced")

# --- 1. Change from April 2020, by age --------------------------------------------
windows <- list("Apr 2020" = 1:4, "Oct-Nov 2020" = 17:20,
                "Jul-Sep 2021" = 36:40, "Mar 2022" = 53:54)
in_window <- survey |>
  mutate(window = factor(rep(names(windows), lengths(windows))[
    match(wave, unlist(windows))], levels = names(windows))) |>
  filter(!is.na(window))

save_table(in_window |> group_by(age_group, window) |>
             summarise(mean = weighted.mean(avoid_out, weight), n = n(), .groups = "drop"),
           "mean_by_age_window")

change <- bind_rows(lapply(levels(survey$age_group), function(g) {
  d <- filter(in_window, age_group == g)
  tidy_fit(fit(avoid_out ~ window, d), d$state_wave) |>
    filter(term != "(Intercept)") |>
    mutate(age_group = g, window = sub("window", "", term)) |>
    select(age_group, window, estimate, low, high)
}))
save_table(change, "change_since_april_2020")

# Is each group's change different from that of 18-30s?
m_gap <- fit(avoid_out ~ window * age_group, in_window)
save_table(tidy_fit(m_gap, in_window$state_wave) |> filter(grepl(":", term)),
           "change_vs_18_30")

# --- 2. Change in 2020 after allowing for the rules in force ------------------------
y2020 <- survey |> filter(date < as.Date("2020-12-01")) |>
  mutate(months = as.numeric(date - as.Date("2020-04-01")) / 30.4)
f_2020 <- avoid_out ~ age_group * months + order + stringency + state + gender + employment
m_2020 <- fit(f_2020, y2020)
save_table(tidy_fit(m_2020, y2020$state_wave) |> filter(grepl("months|order", term)),
           "decline_2020_policy_adjusted")

# --- 3. How much does a stay-at-home order move behaviour? ------------------------
# Compares states with and without an order in the same wave (state + wave effects).
f_order <- avoid_out ~ order + age_group + gender + employment + state + factor(wave)
m_order <- fit(f_order, survey)
save_table(tidy_fit(m_order, survey$state_wave) |> filter(grepl("^order", term)), "order_effect")

save_table(survey |> filter(order == "Order",
                            date < as.Date("2020-05-01") |
                            (date >= as.Date("2021-06-01") & date < as.Date("2021-10-01"))) |>
             group_by(period = if_else(date < as.Date("2020-05-01"),
                                       "Apr 2020", "Jun-Sep 2021")) |>
             summarise(mean = weighted.mean(avoid_out, weight), n = n()),
           "under_orders_then_and_later")

# Same states (NSW + Victoria) only, so the mix of states cannot drive the result
save_table(survey |> filter(order == "Order", state %in% c("Victoria", "New South Wales"),
                            date < as.Date("2020-05-01") |
                            (date >= as.Date("2021-06-01") & date < as.Date("2021-10-01"))) |>
             group_by(state, period = if_else(date < as.Date("2020-05-01"),
                                              "Apr 2020", "Jun-Sep 2021")) |>
             summarise(mean = weighted.mean(avoid_out, weight), n = n(), .groups = "drop"),
           "under_orders_nsw_vic")

# --- 4. Do the conclusions survive other reasonable choices? ------------------------
pick <- function(model, cluster, term_wanted, check) {
  tidy_fit(model, cluster) |> filter(term == term_wanted) |>
    transmute(check, result = term_wanted, estimate, low, high)
}
t60 <- "age_group61+:months"; ord <- "orderOrder"
robust <- bind_rows(
  pick(m_2020, y2020$state_wave, t60, "Main model"),
  pick(m_2020, y2020$state, t60, "Cluster by state (only 8 clusters)"),
  pick(lm(f_2020, y2020), y2020$state_wave, t60, "No survey weights"),
  pick(m_order, survey$state_wave, ord, "Main model"),
  pick(m_order, survey$state, ord, "Cluster by state (only 8 clusters)"),
  pick(lm(f_order, survey), survey$state_wave, ord, "No survey weights"),
  bind_rows(lapply(c("Victoria", "New South Wales"), function(s) {
    a <- filter(y2020, state != s); b <- filter(survey, state != s)
    bind_rows(pick(fit(f_2020, a), a$state_wave, t60, paste("Without", s)),
              pick(fit(f_order, b), b$state_wave, ord, paste("Without", s)))
  }))
)
save_table(robust, "robustness")

# The 1-5 answer is ordinal, so repeat with an ordered logit (log-odds scale).
ordinal <- function(f, d, term) {
  d$avoid_out <- factor(d$avoid_out)
  m <- polr(f, d, Hess = TRUE)
  s <- coef(summary(m))[term, ]
  data.frame(result = term, log_odds = s[[1]], se = s[[2]])
}
save_table(bind_rows(ordinal(f_2020, mutate(y2020, months = months), t60),
                     ordinal(f_order, survey, ord)), "robustness_ordinal")
