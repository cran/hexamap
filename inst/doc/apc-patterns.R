## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 7,
  fig.height = 5,
  fig.align = "center",
  dpi = 72,
  fig.retina = 1
)

## ----setup--------------------------------------------------------------------
library(hexamap)

## ----effects------------------------------------------------------------------
ages <- 15:70
periods <- 1999:2018

age <- function(a) -((a - 45) / 15)^2
period <- function(p) 0.12 * pmax(p - 2010, 0)
cohort <- function(c) ifelse(c >= 1955 & c <= 1965, log(2), 0)

## ----helper-------------------------------------------------------------------
compare <- function(rates, title) {
  op <- par(mfrow = c(1, 2), oma = c(0, 0, 1.5, 0))
  on.exit(par(op))
  lexis_map(rates, legend = FALSE, highlight = list(cohort = 1960, col = "white"))
  hexamap(rates, highlight = list(cohort = 1960, col = "white"))
  mtext(title, outer = TRUE, font = 2, cex = 1.2)
}

## ----age, fig.alt = "Lexis diagram and hexamap of an age effect: a band of high rates around age 45 runs along the age isolines."----
compare(simulate_apc(ages, periods, age_effect = age), "Age effect")

## ----period, fig.alt = "Lexis diagram and hexamap of a period effect: rates increase from left to right after 2010, in vertical bands."----
compare(simulate_apc(ages, periods, period_effect = period), "Period effect")

## ----cohort, fig.alt = "Lexis diagram and hexamap of a cohort effect: a band of high rates for the 1955 to 1965 birth cohorts runs along the cohort isolines."----
compare(simulate_apc(ages, periods, cohort_effect = cohort), "Cohort effect")

## ----age-period, fig.alt = "Lexis diagram and hexamap of age and period effects combined: the age band around 45 brightens after 2010."----
compare(simulate_apc(ages, periods, age_effect = age, period_effect = period),
        "Age and period effects")

## ----age-cohort, fig.alt = "Lexis diagram and hexamap of age and cohort effects combined: the high-risk cohort band is brightest where it crosses age 45."----
compare(simulate_apc(ages, periods, age_effect = age, cohort_effect = cohort),
        "Age and cohort effects")

## ----period-cohort, fig.alt = "Lexis diagram and hexamap of period and cohort effects combined: the high-risk cohort band brightens after 2010."----
compare(simulate_apc(ages, periods, period_effect = period, cohort_effect = cohort),
        "Period and cohort effects")

## ----all, fig.alt = "Lexis diagram and hexamap of age, period and cohort effects combined: the brightest cells are where the high-risk cohorts are around age 45 after 2010."----
apc <- simulate_apc(ages, periods, age_effect = age, period_effect = period,
                    cohort_effect = cohort)
compare(apc, "Age, period and cohort effects")

## ----noise, fig.alt = "Lexis diagram and hexamap of the same three effects with Poisson noise."----
set.seed(2020)
noisy <- simulate_apc(ages, periods, age_effect = age, period_effect = period,
                      cohort_effect = cohort, population = 5e4)
compare(noisy, "Age, period and cohort effects, with noise")

## ----identification-----------------------------------------------------------
ap <- simulate_apc(ages, periods,
                   age_effect = function(a) 0.02 * a,
                   period_effect = function(p) 0.02 * p)
ac <- simulate_apc(ages, periods,
                   age_effect = function(a) 0.04 * a,
                   cohort_effect = function(c) 0.02 * c)
all.equal(ap, ac)

