# Who got tired of COVID-19 rules first?

Australia, April 2020 to March 2022. 53,833 survey responses, each matched to the rules in that person's state on the day they answered.

## Key findings

1. **Lockdown orders worked every time.** People stayed home much more under a stay-at-home order: +0.57 points on a 5-point scale (95% CI 0.50 to 0.65). In New South Wales, the average was 4.03 in the first lockdown (April 2020) and 4.03 again in the 2021 lockdown.
2. **Older people relaxed first.** All ages started at about 4.0. By late 2020, people over 60 had dropped 1.29 points and people aged 18-30 had dropped 0.81.
3. **Young adults relaxed most at the end.** From the 2021 lockdowns to March 2022, 18-30s dropped 0.88 points, more than any other age group.
4. **People aged 31-45 stayed the most careful.** They dropped least at the end (0.55). Half had children at home, and they were the most afraid of catching COVID.
5. **Gender made little difference.** Men scored 0.09 points lower than women.

![Avoidance of going out over time in Victoria, New South Wales and other states, with stay-at-home orders shaded](outputs/figures/01_behaviour_follows_orders.png)

![Change in avoidance by age group, early and late in the pandemic](outputs/figures/02_change_by_age.png)

## Why the age groups differed

| Age | Scared of catching COVID (2020) | Children under 18 at home (2021-22) | Pattern |
|---|---|---|---|
| 18-30 | 42% | 30% | Relaxed most at the end |
| 31-45 | **52%** | **50%** | Stayed the most careful |
| 46-60 | 42% | 28% | Relaxed early |
| 61+ | **39%** | 4% | Relaxed first |

Over-60s were the least afraid of catching COVID, even though they faced the most risk, and they relaxed first. People aged 31-45 were the most afraid and the most likely to have children at home, who could not be vaccinated for much of this period. These links are descriptive: they fit the pattern but don't prove the cause.

**What this means for public health:** people do follow orders, even a year later. The challenge is the time between orders. Older people need risk messages early, and young adults need them later in a long pandemic.

## Skills shown

| | |
|---|---|
| **Analysis and communication** | Turning a broad question into a measurable one; charts that each make one point; plain-language findings with a recommendation |
| **Statistics and modelling** | Regression with state and time fixed effects; standard errors clustered by state and wave; survey weights; ordered logit; robustness checks |
| **Data engineering in R** | Joining survey data to daily state policy data by state and date; automated data checks; a pipeline that rebuilds everything with one command |
| **Judgement** | Separating correlation from cause; stating the limits |

## Method

- **Outcome:** "avoided going out in general", from 1 (not at all) to 5 (always).
- **Change by age:** weighted averages in set time windows. Early: April 2020 to October-November 2020. Late: July-September 2021 to March 2022.
- **Effect of orders:** linear regression with state and survey-wave fixed effects, controlling for age, gender and employment. This compares states with and without an order in the same week, so national news can't pass for an effect of the order.
- **Uncertainty:** standard errors clustered by state and wave, because people in the same state and week share the same conditions. Survey weights throughout.
- **Checks:** the results hold without survey weights, with clustering by state, without Victoria, without New South Wales, and with an ordered logit. See [`robustness.csv`](outputs/tables/robustness.csv).

## Limits

- Each wave surveys different people, so this shows how groups changed, not individuals.
- Answers are self-reported.
- Orders usually came with outbreaks, so part of the order effect may be fear of infection.
- The fear and children questions were asked in different waves (4-16 and 39-54).
- Going out when no order applies breaks no rule. The score measures caution, not strict compliance.
- The time windows were chosen after looking at the data, so the age results are exploratory.

## Run it

Needs R 4.2 or later and an internet connection. It takes about 30 seconds.

```r
install.packages(c("dplyr", "ggplot2", "sandwich", "MASS"))
```
```sh
Rscript run_all.R
```

| File | Purpose |
|---|---|
| `R/01_prepare_data.R` | Download, clean, join and check the data |
| `R/02_analysis.R` | Estimates and robustness checks, saved to `outputs/tables/` |
| `R/03_figures.R` | Figures, saved to `outputs/figures/` |
| `R/04_site_figures.R` | Dark versions of the figures for a website |

## Data

- Jones, S. P., Imperial College London Big Data Analytical Unit and YouGov Plc (2020). [Imperial College London YouGov Covid Data Hub](https://github.com/YouGov-Data/covid-19-tracker), v1.0. Copyright YouGov Plc, provided for educational and academic research.
- Hale, T. et al. (2021). A global panel database of pandemic policies (Oxford COVID-19 Government Response Tracker). *Nature Human Behaviour* 5, 529-538. [Data](https://github.com/OxCGRT/covid-policy-tracker).

**Author:** Thi Thuy Quyen (Quinn) Pham. Supervised by Anthony Mays.
