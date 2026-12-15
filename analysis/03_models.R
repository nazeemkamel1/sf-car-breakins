# Models for the break-in rates. Fits negative binomial models (nb1, nb2, nb3),
# a Poisson comparison (pois1) and a linear model of the rate (lm_rate) for the
# neighborhood and zone panels.
# Run from the project root, after 02_clean_join.R.

library(tidyverse)
library(broom)

min_meters <- 100   # drop areas with fewer metered spaces than this
potrero_start <- as.Date("2019-04-01")   # Potrero Hill meters were still being installed before this

# ---- Read and prepare each panel ---------------------------------------------
prep_panel <- function(file, area_col, ref_area = NULL, drop_early_potrero = FALSE) {
  d <- read_csv(file, show_col_types = FALSE) |>
    rename(area = all_of(area_col))

  dropped <- d |> filter(metered_spaces < min_meters) |> distinct(area)
  cat("\n", file, "- areas dropped (metered_spaces <", min_meters, "):\n")
  print(dropped$area)

  d <- d |> filter(metered_spaces >= min_meters)

  if (drop_early_potrero) {
    early <- d$area == "Potrero Hill" & d$month < potrero_start
    cat("Potrero Hill rows removed (before", format(potrero_start), "):", sum(early), "\n")
    d <- d[!early, ]
  }

  # sessions = 0 would make log(sessions) infinite
  cat("Rows with zero sessions (removed):", sum(d$sessions <= 0), "\n")
  d <- d |> filter(sessions > 0)

  # reference area: given, or the one with the most sessions
  if (is.null(ref_area)) {
    ref_area <- d |> count(area, wt = sessions) |> slice_max(n, n = 1) |> pull(area)
  }
  cat("Reference area:", ref_area, "| rows used:", nrow(d), "| areas:",
      n_distinct(d$area), "\n")

  d |>
    mutate(
      area          = relevel(factor(area), ref = ref_area),
      month_of_year = factor(month_of_year),
      year          = factor(year),
      rate          = 1000 * breakins_near_meter / sessions
    )
}

hood <- prep_panel("data/neighborhood_month.csv", "neighborhood", drop_early_potrero = TRUE)
zone <- prep_panel("data/zone_month.csv", "zone", ref_area = "Other")

# ---- Model fitting -----------------------------------------------------------
fit_all <- function(d) {
  nb1 <- MASS::glm.nb(breakins_near_meter ~ area + month_of_year + year + offset(log(sessions)),
                      data = d)
  pois1 <- glm(breakins_near_meter ~ area + month_of_year + year + offset(log(sessions)),
               family = poisson, data = d)
  # all spaces full: offset is the number of spaces
  nb2 <- MASS::glm.nb(breakins ~ area + month_of_year + year + offset(log(census_spaces)),
                      data = d)
  # free spaces used like metered ones: scale sessions up to all spaces
  nb3 <- MASS::glm.nb(breakins ~ area + month_of_year + year +
                        offset(log(sessions * (metered_spaces + pmax(census_spaces - metered_spaces, 0)) /
                                     metered_spaces)),
                      data = d)
  lm_rate <- lm(rate ~ area + month_of_year + year, data = d)
  list(nb1 = nb1, pois1 = pois1, nb2 = nb2, nb3 = nb3, lm_rate = lm_rate)
}

hood_fits <- fit_all(hood)
zone_fits <- fit_all(zone)

# ---- Model comparison --------------------------------------------------------
# dispersion = Pearson chi-square / residual df; theta only for the NB fits
model_table <- function(fits) {
  tibble(model = c("pois1", "nb1", "nb2", "nb3")) |>
    mutate(AIC        = map_dbl(model, \(k) AIC(fits[[k]])),
           dispersion = map_dbl(model, \(k) sum(residuals(fits[[k]], type = "pearson")^2) /
                                  df.residual(fits[[k]])),
           theta      = map_dbl(model, \(k) if (k == "pois1") NA_real_ else fits[[k]]$theta),
           resid_dev  = map_dbl(model, \(k) deviance(fits[[k]])),
           df         = map_dbl(model, \(k) df.residual(fits[[k]])))
}
hood_models <- model_table(hood_fits)
zone_models <- model_table(zone_fits)
cat("\nModel comparison, neighborhood:\n")
print(hood_models)
cat("\nModel comparison, zone:\n")
print(zone_models)

# ---- Rate ratios (Wald 95% intervals) ----------------------------------------
rate_ratios <- function(m, prefix) {
  tidy(m) |>
    filter(str_starts(term, prefix)) |>
    transmute(term = str_remove(term, paste0("^", prefix)),
              rate_ratio = exp(estimate),
              conf_low   = exp(estimate - 1.96 * std.error),
              conf_high  = exp(estimate + 1.96 * std.error))
}

# ranked table for one model: the reference area has rate ratio 1 by definition
area_table <- function(m, d) {
  rate_ratios(m, "area") |>
    rename(area = term) |>
    add_row(area = levels(d$area)[1], rate_ratio = 1, conf_low = NA, conf_high = NA) |>
    arrange(desc(rate_ratio)) |>
    mutate(rank = row_number())
}

# ranks of each area under nb1, nb2, nb3
rank_compare <- function(fits, d) {
  tabs <- map(fits[c("nb1", "nb2", "nb3")], area_table, d = d)
  tabs$nb1 |> select(area, rr_nb1 = rate_ratio, rank_nb1 = rank) |>
    left_join(select(tabs$nb2, area, rr_nb2 = rate_ratio, rank_nb2 = rank), by = "area") |>
    left_join(select(tabs$nb3, area, rr_nb3 = rate_ratio, rank_nb3 = rank), by = "area") |>
    arrange(rank_nb1)
}

hood_rr    <- area_table(hood_fits$nb1, hood)
zone_rr    <- area_table(zone_fits$nb1, zone)
hood_ranks <- rank_compare(hood_fits, hood)
zone_ranks <- rank_compare(zone_fits, zone)
rank_cols  <- c("rank_nb1", "rank_nb2", "rank_nb3")
hood_spearman <- cor(hood_ranks[rank_cols], method = "spearman")
zone_spearman <- cor(zone_ranks[rank_cols], method = "spearman")

# year and month-of-year effects for nb1 (neighborhood)
hood_year_rr  <- rate_ratios(hood_fits$nb1, "year")
hood_month_rr <- rate_ratios(hood_fits$nb1, "month_of_year")

cat("\nNeighborhood rate ratios (nb1, ranked, Wald 95% CI):\n")
print(hood_rr, n = Inf)
cat("\nZone rate ratios vs Other (nb1, ranked):\n")
print(zone_rr, n = Inf)
cat("\nNeighborhood ranks under nb1, nb2, nb3:\n")
print(hood_ranks, n = Inf)
cat("\nSpearman correlation of neighborhood rankings:\n")
print(round(hood_spearman, 3))
cat("\nZone ranks under nb1, nb2, nb3:\n")
print(zone_ranks, n = Inf)
cat("\nSpearman correlation of zone rankings:\n")
print(round(zone_spearman, 3))
cat("\nnb1 year rate ratios (vs first year):\n")
print(hood_year_rr, n = Inf)
cat("\nnb1 month-of-year rate ratios (vs January):\n")
print(hood_month_rr, n = Inf)

# ---- lm_rate checks ----------------------------------------------------------
lm_check <- function(m) {
  tibble(r_squared = summary(m)$r.squared,
         resid_sd = sigma(m),
         cor_abs_resid_fitted = cor(abs(residuals(m)), fitted(m)),
         fitted_min = min(fitted(m)),
         fitted_max = max(fitted(m)),
         n_negative_fitted = sum(fitted(m) < 0))
}
lm_summary <- bind_rows(neighborhood = lm_check(hood_fits$lm_rate),
                        zone = lm_check(zone_fits$lm_rate), .id = "panel")
cat("\nlm_rate summary:\n")
print(lm_summary)

# ---- Diagnostics for nb1 (neighborhood) --------------------------------------
hood_diag <- hood |>
  mutate(fitted = fitted(hood_fits$nb1),
         pearson = residuals(hood_fits$nb1, type = "pearson"))

cat("\nTop 10 Pearson residuals (nb1, neighborhood):\n")
hood_diag |>
  slice_max(abs(pearson), n = 10) |>
  select(area, month, observed = breakins_near_meter, fitted, pearson) |>
  print()

pearson_by_year <- hood_diag |>
  group_by(year) |>
  summarise(mean_pearson = mean(pearson), .groups = "drop")
cat("\nMean Pearson residual by year:\n")
print(pearson_by_year)

covid_mean <- hood_diag |>
  filter(month >= as.Date("2020-03-01"), month <= as.Date("2020-06-01")) |>
  summarise(mean_pearson = mean(pearson), n = n())
cat("\nMean Pearson residual, 2020-03 to 2020-06:\n")
print(covid_mean)

cat("\nnb1 Pearson chi-square / df (neighborhood):",
    sum(hood_diag$pearson^2) / df.residual(hood_fits$nb1), "\n")
