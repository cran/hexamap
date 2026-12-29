## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 7,
  fig.height = 5.5,
  fig.align = "center",
  dpi = 72,
  fig.retina = 1
)

## ----setup--------------------------------------------------------------------
library(hexamap)

## ----data---------------------------------------------------------------------
head(overdose_white_men_long)
table(overdose_white_men_long$flag)

## ----figure-1, fig.height = 6.5, fig.alt = "Lexis diagram and hexamap of drug overdose death rates among white men, ages 15 to 70, 1999 to 2018. Rates rise sharply after 2015, mainly between ages 25 and 55, and are low below age 18."----
oldpar <- par(mfrow = c(1, 2))
lexis_map(overdose_white_men, colorbar_range = c(0, 40), legend = FALSE,
          title_text = "C. Lexis diagram")
hexamap(overdose_white_men, colorbar_range = c(0, 40),
        scale_units = "Deaths per\n100,000", na_label = "Suppressed",
        title_text = "D. Hexamap")
par(oldpar)

## ----cohort-1975, fig.height = 6.5, fig.alt = "Lexis diagram and hexamap with the 1975 birth cohort and age 25 highlighted in white. On the Lexis diagram the cohort line is longer and drawn at 45 degrees; on the hexamap both lines have the same length."----
oldpar <- par(mfrow = c(1, 2))
highlight <- list(cohort = 1975, age = 25, col = "white", lwd = 2)
lexis_map(overdose_white_men, colorbar_range = c(0, 40), legend = FALSE,
          highlight = highlight, title_text = "Lexis diagram")
hexamap(overdose_white_men, colorbar_range = c(0, 40), legend = FALSE,
        highlight = highlight, title_text = "Hexamap")
par(oldpar)

## ----cohort-table-------------------------------------------------------------
d <- overdose_white_men_long
cohort_1975 <- d[d$year - d$age == 1975, c("year", "age", "rate")]
age_25 <- d[d$age == 25, c("year", "age", "rate")]
merge(cohort_1975, age_25, by = "year", suffixes = c("_cohort_1975", "_age_25"))

## ----ratio, fig.height = 6.5, fig.alt = "Hexamap of rate ratios relative to 2005 on a diverging log scale. Ratios rise above 1 after 2005 at most ages, most strongly among men in their sixties, and fall below 1 for teenagers."----
ratio <- overdose_white_men / overdose_white_men[, "2005"]
hexamap(ratio, colorbar_scale = "log", midpoint = 1,
        scale_units = "Rate ratio\nvs 2005", na_label = "Suppressed",
        highlight = list(cohort = 1975, col = "black"))

## ----ratio-2018---------------------------------------------------------------
round(summary(ratio[, "2018"]), 2)
round(ratio[c("17", "30", "45", "65"), "2018"], 1)

## ----quantile, fig.height = 6.5, fig.alt = "Hexamap of the overdose rates on a quantile color scale, with percentiles on the left of the colorbar and rates on the right."----
hexamap(overdose_white_men, colorbar_scale = "quantile",
        scale_units = "Deaths per 100,000", na_label = "Suppressed")

