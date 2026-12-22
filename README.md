# Did Australians get tired of lockdown, or did they follow the rules?

Analysis of 53,833 survey responses from Australia, April 2020 to March 2022, joined to the COVID-19 rules in force in each person's state on the day they answered.

**Short answer:** mostly, they followed the rules. When stay-at-home orders returned in mid-2021, people avoided going out almost as much as they had in April 2020. Between orders, people aged over 45 relaxed first, not young adults.

![Avoidance of going out over time in Victoria, New South Wales and other states, with stay-at-home orders shaded](outputs/figures/01_behaviour_follows_orders.png)

## Key findings

1. **Stay-at-home orders moved behaviour by about 0.57 points on a 5-point scale** (95% CI 0.50 to 0.65). This compares states with and without an order in the same survey wave.
2. **The response came back almost in full a year later.** Under orders, the average score was 4.03 in April 2020 and 3.95 in June-September 2021. In New South Wales it was 4.03 both times.
3. **Over-45s relaxed first.** All age groups started at about 4.0. By October-November 2020, the 61+ group had fallen 1.29 points and 18-30s 0.81. By March 2022 the two groups had fallen by similar amounts (1.33 and 1.27).
4. **There was some fading during long lockdowns.** In Victoria's 2020 lockdown the score fell from 4.14 in August to 3.59 in October with the order still in place, although some other rules eased over the same weeks.

![Change in avoidance since April 2020 by age group](outputs/figures/02_change_by_age.png)

**What this suggests for public health teams:** a drop in caution between lockdowns does not mean people will ignore the next one. Messages meant to keep people careful when no order is in place should include over-45s early, as well as young adults.

## Skills shown

| | |
|---|---|
| **Analysis and communication** | Turning a broad question into a measurable one; charts that each make one point; plain-language findings with a recommendation |
| **Statistics and modelling** | Regression with state and time fixed effects; standard errors clustered by state and wave; survey weights; ordered logit; robustness checks |
| **Data engineering in R** | Joining survey data to daily state policy data by state and date; automated data checks; a pipeline that rebuilds everything with one command |
| **Judgement** | Finding and correcting an error in my own earlier conclusion; separating correlation from cause; stating the limits |

## What I corrected from my first version

This began as a university research project. My original report concluded that young adults tired fastest and that older Australians "never complied". When I rebuilt it, I found that this conclusion came from how I had grouped time.

I had averaged the first 30 survey waves, 13 months, into a single "Phase 1". Older people started with the *highest* scores and fell quickly, but the average showed only a low number.

![Weekly scores for ages 18-30 and 61+, compared with the single Phase 1 average](outputs/figures/03_why_the_average_misled.png)

| | Version 1 | This version |
|---|---|---|
| Time | Three long phases | Change measured from April 2020 |
| Rules | National index, used only for context | State rules on the day of each response, in the model |
| Uncertainty | Treated all responses as independent | Grouped by state and wave, with survey weights |
| Running it | Paths to one laptop | One command, downloads its own data |
| Conclusion | Young adults tired first | Over-45s relaxed first, and orders still worked |

The original report and code are still in this repository (`Report/`, `Code/`), and [`v1_reproduced.csv`](outputs/tables/v1_reproduced.csv) reproduces its main model.

## Method

- **Outcome:** "avoided going out in general", from 1 (not at all) to 5 (always).
- **Change by age:** weighted averages in set time windows, compared with April 2020.
- **Change in 2020 allowing for rules:** linear regression with age × time, controlling for stay-at-home orders, overall policy stringency, state, gender and employment. The 61+ group still fell 0.06 points a month faster than 18-30s (95% CI 0.04 to 0.08).
- **Effect of orders:** linear regression with state and survey-wave effects, controlling for age, gender and employment.
- **Checks:** both main results hold without survey weights, with standard errors clustered by state, without Victoria, without New South Wales, and with an ordered logit model. See [`robustness.csv`](outputs/tables/robustness.csv) and [`robustness_ordinal.csv`](outputs/tables/robustness_ordinal.csv).

## Limits

- Each wave surveys different people, so this shows how groups changed, not individuals.
- Answers are self-reported.
- Orders usually came with outbreaks. Some of the 0.57 points may be fear of infection rather than the order itself.
- The policy data records the strictest rule anywhere in a state, so some people counted as "under an order" were not.
- Going out when no order applies is not breaking a rule. The score measures caution, not strict compliance.
- I chose the time windows after looking at the data, so the age findings are exploratory.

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

## Data

- Jones, S. P., Imperial College London Big Data Analytical Unit and YouGov Plc (2020). [Imperial College London YouGov Covid Data Hub](https://github.com/YouGov-Data/covid-19-tracker), v1.0. Copyright YouGov Plc, provided for educational and academic research.
- Hale, T. et al. (2021). A global panel database of pandemic policies (Oxford COVID-19 Government Response Tracker). *Nature Human Behaviour* 5, 529-538. [Data](https://github.com/OxCGRT/covid-policy-tracker).

**Author:** Thi Thuy Quyen (Quinn) Pham. Original project supervised by Anthony Mays.
