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

## ----mesh, fig.height = 3.6, fig.alt = "Two small grids. On the square Lexis grid, cohort isolines are diagonals and the highlighted cell touches its cohort neighbours only at corners. On the hexagonal grid, age, period and cohort isolines meet at 60 degree angles and the highlighted tile shares an edge with its neighbours on every axis."----
mesh <- matrix(1, nrow = 5, ncol = 5, dimnames = list(1:5, 1:5))
mesh[3, 3] <- 2
oldpar <- par(mfrow = c(1, 2))
lexis_map(mesh, color_map = c("grey94", "grey60"), hex_border = "white",
          hex_border_width = 2, isoline_interval = 1, legend = FALSE,
          line_color = "grey30", title_text = "Square tiles")
hexamap(mesh, color_map = c("grey94", "grey60"), hex_border = "white",
        hex_border_width = 2, isoline_interval = 1, legend = FALSE,
        line_color = "grey30", title_text = "Hexagonal tiles")
par(oldpar)

## ----data---------------------------------------------------------------------
dim(overdose_white_men)
overdose_white_men[1:4, 1:5]

## ----long---------------------------------------------------------------------
long <- expand.grid(age = seq(20, 80, by = 10), period = seq(1980, 2020, by = 10))
long$rate <- with(long, exp(age / 25) * (1 + (period - 1980) / 40))
rates_10y <- as_apc_matrix(long, value = "rate")
rates_10y

## ----first, fig.height = 6.5, fig.alt = "Hexamap of drug overdose death rates among white men, ages 15 to 70, 1999 to 2018, with age, period and cohort isolines every 10 years."----
hexamap(overdose_white_men, scale_units = "Deaths per 100,000")

## ----isolines, fig.height = 6.5, fig.alt = "Hexamap with isolines every 5 years labeled with full words, and the 1975 birth cohort and the year 2015 highlighted in white."----
hexamap(overdose_white_men,
        isoline_interval = 5,
        labels = c(age = "Age ", period = "", cohort = "Born "),
        highlight = list(cohort = 1975, period = 2015, col = "white", lwd = 2),
        colorbar_range = c(0, 40),
        scale_units = "Deaths per 100,000")

## ----scales, fig.height = 5.5, fig.alt = "Two hexamaps of the overdose data, one with the viridis palette on a log scale and one with the jet palette on a quantile scale with percentiles on the colorbar."----
oldpar <- par(mfrow = c(1, 2))
hexamap(overdose_white_men, palette = "viridis", colorbar_scale = "log",
        title_text = "viridis, log scale")
hexamap(overdose_white_men, colorbar_scale = "quantile",
        title_text = "jet, quantile scale")
par(oldpar)

## ----ratio, fig.height = 6.5, fig.alt = "Hexamap of rate ratios relative to 2010 on a blue-white-red diverging log scale centered at 1. Rates are lower than in 2010 before 2010 and higher after, most strongly after 2015."----
ratio <- overdose_white_men / overdose_white_men[, "2010"]
hexamap(ratio, colorbar_scale = "log", midpoint = 1,
        scale_units = "Rate ratio\nvs 2010")

## ----layout-------------------------------------------------------------------
lay <- hexamap_layout(overdose_white_men, colorbar_range = c(0, 40))
lay
head(lay$cells)

## ----annotate, fig.height = 6.5, fig.alt = "Hexamap of the overdose data with a white point marking the cell with the highest rate."----
plot(lay, scale_units = "Deaths per 100,000")
peak <- lay$cells[which.max(lay$cells$value), ]
points(apc_to_xy(peak$age, peak$period), pch = 21, bg = "white", cex = 1.5)
peak[, c("age", "period", "cohort", "value")]

## ----lexis, fig.height = 5.5, fig.alt = "A Lexis diagram and a hexamap of the overdose data side by side."----
oldpar <- par(mfrow = c(1, 2))
lexis_map(overdose_white_men, colorbar_range = c(0, 40), legend = FALSE,
          title_text = "Lexis diagram")
hexamap(overdose_white_men, colorbar_range = c(0, 40), title_text = "Hexamap")
par(oldpar)

## ----ggplot, eval = requireNamespace("ggplot2", quietly = TRUE), fig.height = 6, fig.alt = "The overdose hexamap drawn with ggplot2, with a title added with labs()."----
library(ggplot2)
gg_hexamap(overdose_white_men, colorbar_range = c(0, 40),
           scale_units = "Deaths per\n100,000") +
  labs(title = "Drug overdose deaths, white men")

## ----eappendix, eval = FALSE--------------------------------------------------
# create_hexamap(data = data, first_age = 15, first_period = 1999, interval = 1,
#                first_age_isoline = 20, first_period_isoline = 2000,
#                isoline_interval = 10, color_scale = c(0, 40))

