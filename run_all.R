# Rebuild everything from the public sources:  Rscript run_all.R
# Packages: install.packages(c("dplyr", "ggplot2", "sandwich", "MASS"))
for (script in c("R/01_prepare_data.R", "R/02_analysis.R", "R/03_figures.R",
                "R/04_site_figures.R")) {
  cat("\n>>>", script, "\n")
  source(script, local = new.env())
}
