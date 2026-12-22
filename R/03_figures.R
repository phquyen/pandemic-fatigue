# 03_figures.R - the figures used in the README.
# Run with options(figures.dark = TRUE) for the dark versions used on the website
# (R/04_site_figures.R does this).

suppressPackageStartupMessages({library(dplyr); library(ggplot2)})
survey <- readRDS("data/survey.rds")

dark <- isTRUE(getOption("figures.dark"))
out_dir <- if (dark) "outputs/figures/site" else "outputs/figures"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
if (dark) {
  blue <- "#338ced"; orange <- "#e76624"; ink <- "#fafafa"; ink2 <- "#a3a3a3"
  surface <- "#141414"; grid <- "#262626"; band_alpha <- 0.22
} else {
  blue <- "#257de0"; orange <- "#f47230"; ink <- "#191919"; ink2 <- "#666666"
  surface <- "white"; grid <- "#e8e8e8"; band_alpha <- 0.18
}
theme_set(theme_minimal(base_size = 12) + theme(
  text = element_text(colour = ink), axis.text = element_text(colour = ink2),
  plot.title = element_text(face = "bold", size = 15),
  plot.subtitle = element_text(colour = ink2, margin = margin(b = 12)),
  plot.caption = element_text(colour = ink2, size = 8.5, hjust = 0),
  plot.title.position = "plot", plot.caption.position = "plot",
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
  panel.grid.major.y = element_line(colour = grid, linewidth = 0.3),
  strip.text = element_text(face = "bold", size = 12, hjust = 0, colour = ink),
  plot.background = element_rect(fill = surface, colour = NA),
  legend.text = element_text(colour = ink), legend.title = element_text(colour = ink),
  plot.margin = margin(14, 16, 10, 14)))
source_note <- "Source: Imperial College London / YouGov COVID-19 Behaviour Tracker; OxCGRT. Weighted means."
save_fig <- function(p, name, h) ggsave(file.path(out_dir, paste0(name, ".png")),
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

plot_regions <- function(lines, shading) ggplot(lines, aes(date, mean)) +
  geom_rect(data = shading, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = orange, alpha = band_alpha) +
  geom_line(colour = blue, linewidth = 0.9) +
  facet_wrap(~region, ncol = 1) + month_axis +
  scale_y_continuous(limits = c(2.4, 4.4), breaks = c(2.5, 3, 3.5, 4)) +
  labs(title = "People stayed in when told to, and went out when the order ended",
       subtitle = "Shaded: most respondents in that survey wave were under a stay-at-home order",
       x = NULL, y = y_lab, caption = source_note)
p1 <- plot_regions(by_region, bands)
save_fig(p1, "01_behaviour_follows_orders", 7.5)
if (dark) {  # wide cover for the website's project card (crops from the top left)
  ggsave(file.path(out_dir, "cover.png"),
         plot_regions(filter(by_region, region != regions[3]),
                      filter(bands, region != regions[3])) + labs(caption = NULL),
         width = 7.6, height = 5.25, dpi = 200)
}

# --- Figure 2: change since April 2020 by age ------------------------------------------
change <- bind_rows(
  read.csv("outputs/tables/change_since_april_2020.csv") |>
    filter(window == "Oct-Nov 2020") |> mutate(window = "Early: April to Oct-Nov 2020"),
  read.csv("outputs/tables/change_mid_2021_to_march_2022.csv") |>
    mutate(window = "Late: mid-2021 lockdowns to March 2022")) |>
  mutate(window = factor(window, unique(window)),
         age_group = factor(age_group, c("61+", "46-60", "31-45", "18-30")))
p2 <- ggplot(change, aes(estimate, age_group)) +
  geom_linerange(aes(xmin = low, xmax = high), colour = blue, linewidth = 1) +
  geom_point(size = 3.6, colour = blue) +
  geom_text(aes(label = sprintf("%.2f", estimate)), vjust = -1.1, size = 3.6, colour = ink) +
  facet_wrap(~window) +
  scale_x_continuous(limits = c(-1.6, 0), breaks = c(-1.5, -1, -0.5, 0)) +
  labs(title = "Older people relaxed first. Young adults relaxed most at the end",
       subtitle = "Change in average score over each period, with 95% confidence intervals",
       x = "Change in points on the 1-5 scale", y = "Age", caption = source_note) +
  theme(panel.grid.major.x = element_line(colour = grid, linewidth = 0.3),
        panel.grid.major.y = element_blank(), panel.spacing = unit(24, "pt"))
save_fig(p2, "02_change_by_age", 4.6)

cat("Figures saved to", out_dir, "\n")
