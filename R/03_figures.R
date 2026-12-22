# 03_figures.R - the three figures used in the README

suppressPackageStartupMessages({library(dplyr); library(ggplot2)})
survey <- readRDS("data/survey.rds")

blue <- "#257de0"; orange <- "#f47230"; grey <- "#b5b5b5"
ink <- "#191919"; ink2 <- "#666666"
theme_set(theme_minimal(base_size = 12) + theme(
  text = element_text(colour = ink), axis.text = element_text(colour = ink2),
  plot.title = element_text(face = "bold", size = 15),
  plot.subtitle = element_text(colour = ink2, margin = margin(b = 12)),
  plot.caption = element_text(colour = ink2, size = 8.5, hjust = 0),
  plot.title.position = "plot", plot.caption.position = "plot",
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
  panel.grid.major.y = element_line(colour = "#e8e8e8", linewidth = 0.3),
  strip.text = element_text(face = "bold", size = 12, hjust = 0),
  plot.background = element_rect(fill = "white", colour = NA),
  plot.margin = margin(14, 16, 10, 14)))
source_note <- "Source: Imperial College London / YouGov COVID-19 Behaviour Tracker; OxCGRT. Weighted means."
save_fig <- function(p, name, h) ggsave(file.path("outputs/figures", paste0(name, ".png")),
                                        p, width = 9, height = h, dpi = 200)
month_axis <- scale_x_date(date_breaks = "4 months", date_labels = "%b %Y")
y_lab <- "Avoided going out (1 = not at all, 5 = always)"

# --- Figure 1: behaviour follows stay-at-home orders --------------------------------
regions <- c("Victoria", "New South Wales", "Other states and territories")
by_region <- survey |>
  mutate(region = factor(if_else(state %in% regions, state, regions[3]), levels = regions)) |>
  group_by(region, wave) |>
  summarise(date = mean(date), mean = weighted.mean(avoid_out, weight),
            share_order = weighted.mean(order == "Order", weight), .groups = "drop")
bands <- by_region |> group_by(region) |>
  mutate(start = date - (date - lag(date, default = first(date) - 8)) / 2,
         end = date + (lead(date, default = last(date) + 8) - date) / 2) |>
  mutate(in_order = share_order > 0.5, run = cumsum(in_order != lag(in_order, default = FALSE))) |>
  filter(in_order) |> group_by(region, run) |>   # merge neighbouring waves into one band
  summarise(start = min(start), end = max(end), .groups = "drop")

p1 <- ggplot(by_region, aes(date, mean)) +
  geom_rect(data = bands, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = orange, alpha = 0.18) +
  geom_line(colour = blue, linewidth = 0.9) +
  facet_wrap(~region, ncol = 1) + month_axis +
  scale_y_continuous(limits = c(2.4, 4.4), breaks = c(2.5, 3, 3.5, 4)) +
  labs(title = "People stayed in when told to, and went out when the order ended",
       subtitle = "Shaded: most respondents in that survey wave were under a stay-at-home order",
       x = NULL, y = y_lab, caption = source_note)
save_fig(p1, "01_behaviour_follows_orders", 7.5)

# --- Figure 2: change since April 2020 by age ------------------------------------------
change <- read.csv("outputs/tables/change_since_april_2020.csv") |>
  filter(window != "Jul-Sep 2021") |>
  mutate(window = factor(window, c("Oct-Nov 2020", "Mar 2022"),
                         c("By Oct-Nov 2020", "By March 2022")),
         age_group = factor(age_group, c("61+", "46-60", "31-45", "18-30")))
p2 <- ggplot(change, aes(estimate, age_group)) +
  geom_linerange(aes(xmin = low, xmax = high), colour = blue, linewidth = 1) +
  geom_point(size = 3.6, colour = blue) +
  geom_text(aes(label = sprintf("%.2f", estimate)), vjust = -1.1, size = 3.6, colour = ink) +
  facet_wrap(~window) +
  scale_x_continuous(limits = c(-1.6, 0), breaks = c(-1.5, -1, -0.5, 0)) +
  labs(title = "Over-45s pulled back first. Young adults caught up later",
       subtitle = "Change in average score since April 2020, with 95% confidence intervals",
       x = "Change in points on the 1-5 scale", y = "Age", caption = source_note) +
  theme(panel.grid.major.x = element_line(colour = "#e8e8e8", linewidth = 0.3),
        panel.grid.major.y = element_blank(), panel.spacing = unit(24, "pt"))
save_fig(p2, "02_change_by_age", 4.6)

# --- Figure 3: why version 1 missed it -----------------------------------------------
by_age <- survey |> filter(age_group %in% c("18-30", "61+")) |>
  group_by(age_group, wave) |>
  summarise(date = mean(date), mean = weighted.mean(avoid_out, weight), .groups = "drop") |>
  filter(wave <= 30)
phase1 <- survey |> filter(wave <= 30, age_group %in% c("18-30", "61+")) |>
  group_by(age_group) |> summarise(mean = weighted.mean(avoid_out, weight))
p3 <- ggplot(by_age, aes(date, mean, colour = age_group)) +
  geom_segment(data = phase1, aes(x = min(by_age$date), xend = max(by_age$date), yend = mean),
               linetype = "dashed", linewidth = 0.6) +
  geom_line(linewidth = 0.9) +
  geom_text(data = phase1, aes(x = max(by_age$date) + 6, y = mean,
                               label = paste0(age_group, " average\n", sprintf("%.2f", mean))),
            hjust = 0, size = 3.4, lineheight = 0.95, colour = ink, show.legend = FALSE) +
  scale_colour_manual(values = c("18-30" = blue, "61+" = orange), name = "Age") +
  scale_x_date(breaks = as.Date(c("2020-04-01", "2020-07-01", "2020-10-01", "2021-01-01", "2021-04-01")),
               date_labels = "%b %Y",
               expand = expansion(mult = c(0.02, 0.17))) +
  labs(title = "A 13-month average hid the biggest drop",
       subtitle = "Waves 1-30. Dashed: the single 'Phase 1' average used in version 1 of this project",
       x = NULL, y = y_lab, caption = source_note) +
  theme(legend.position = "top", legend.justification = "left")
save_fig(p3, "03_why_the_average_misled", 4.8)
cat("Figures saved to outputs/figures\n")
