# Figures and tables for the paper. Run from the project root.
# Sourcing this file defines the plot objects (fig_*) and table functions (tab_*);
# it does not write any files. paper/paper.qmd sources it and prints them.

suppressPackageStartupMessages(library(tidyverse))
library(knitr)

# Run the models quietly (03_models.R prints a lot)
invisible(capture.output(suppressMessages(source("analysis/03_models.R"))))

# ---- Shared style ------------------------------------------------------------
blue   <- "#0072B2"
orange <- "#D55E00"
green  <- "#009E73"

theme_paper <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        strip.text       = element_text(size = 11, hjust = 0),
        legend.position  = "bottom")

# ---- 1. Citywide trend (neighborhood panel) ----------------------------------
trend <- hood |>
  group_by(month) |>
  summarise(`Break-ins near meters per month`      = sum(breakins_near_meter),
            `Paid meter sessions per month (thousands)` = sum(sessions) / 1000,
            .groups = "drop") |>
  pivot_longer(-month, names_to = "series", values_to = "value")

fig_trend <- ggplot(trend, aes(month, value)) +
  geom_line(colour = blue, linewidth = 0.7) +
  facet_wrap(~ series, ncol = 1, scales = "free_y") +
  scale_y_continuous(labels = scales::comma, limits = c(0, NA)) +
  labs(x = "Month", y = NULL) +
  theme_paper

# ---- Rate ratio plot (used for neighborhoods and zones) ----------------------
rr_plot <- function(rr, colour, ref_label) {
  rr <- rr |>
    mutate(label = if_else(is.na(conf_low), paste0(area, " (reference)"), area),
           label = fct_reorder(label, rate_ratio))
  ggplot(rr, aes(rate_ratio, label)) +
    geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
    geom_linerange(aes(xmin = conf_low, xmax = conf_high), colour = colour, na.rm = TRUE) +
    geom_point(colour = colour, size = 1.8) +
    scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4, 8),
                  labels = c("0.1", "0.25", "0.5", "1", "2", "4", "8")) +
    labs(x = paste0("Rate ratio vs ", ref_label, " (log scale, 95% interval)"),
         y = NULL) +
    theme_paper +
    theme(panel.grid.major.y = element_blank())
}

fig_hood_rr <- rr_plot(hood_rr, blue,   "Mission")
fig_zone_rr <- rr_plot(zone_rr, orange, "the rest of the city")

# ---- 4. Ranks under the three exposure definitions ---------------------------
exposure_labels <- c(rank_nb1 = "Per paid session",
                     rank_nb2 = "Per parking space",
                     rank_nb3 = "Per scaled session")

ranks_long <- hood_ranks |>
  select(area, starts_with("rank_")) |>
  pivot_longer(-area, names_to = "exposure", values_to = "rank") |>
  mutate(exposure = factor(exposure_labels[exposure], levels = exposure_labels),
         area     = factor(area, levels = rev(hood_ranks$area)))   # rank 1 at the top

fig_exposure_ranks <- ggplot(ranks_long, aes(rank, area, colour = exposure, shape = exposure)) +
  geom_point(size = 2.2, alpha = 0.9) +
  scale_colour_manual(values = c(blue, orange, green)) +
  scale_shape_manual(values = c(16, 17, 15)) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20, 25, 31)) +
  labs(x = "Rank (1 = highest break-in rate)", y = NULL, colour = NULL, shape = NULL) +
  theme_paper

# ---- 5. Year rate ratios -----------------------------------------------------
year_rr <- hood_year_rr |>
  add_row(term = "2018", rate_ratio = 1, conf_low = NA, conf_high = NA) |>
  mutate(year = as.integer(term))

fig_year_rr <- ggplot(year_rr, aes(year, rate_ratio)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_line(colour = blue, alpha = 0.4) +
  geom_linerange(aes(ymin = conf_low, ymax = conf_high), colour = blue, na.rm = TRUE) +
  geom_point(colour = blue, size = 2) +
  scale_x_continuous(breaks = 2018:2026) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2), labels = c("0.25", "0.5", "1", "2")) +
  labs(x = "Year", y = "Rate ratio vs 2018 (log scale, 95% interval)") +
  theme_paper

# ---- 6. Residual plots -------------------------------------------------------
resid_data <- bind_rows(
  tibble(model  = "Poisson",
         fitted = fitted(hood_fits$pois1),
         resid  = residuals(hood_fits$pois1, type = "pearson")),
  tibble(model  = "Negative binomial",
         fitted = fitted(hood_fits$nb1),
         resid  = residuals(hood_fits$nb1, type = "pearson"))
) |>
  mutate(model = fct_inorder(model))

fig_resid <- ggplot(resid_data, aes(fitted, resid)) +
  geom_point(colour = blue, alpha = 0.3, size = 0.8) +
  geom_hline(yintercept = 0, colour = "grey40") +
  facet_wrap(~ model) +
  scale_x_log10() +
  labs(x = "Fitted break-ins near meters per area-month (log scale)",
       y = "Pearson residual") +
  theme_paper

fig_lm_resid <- tibble(fitted = fitted(hood_fits$lm_rate),
                       resid  = residuals(hood_fits$lm_rate)) |>
  ggplot(aes(fitted, resid)) +
  geom_point(colour = orange, alpha = 0.3, size = 0.8) +
  geom_hline(yintercept = 0, colour = "grey40") +
  labs(x = "Fitted break-ins per 1,000 paid sessions",
       y = "Residual (break-ins per 1,000 sessions)") +
  theme_paper

# ---- Tables ------------------------------------------------------------------
fmt_ci <- function(lo, hi) {
  if_else(is.na(lo), "reference", sprintf("%.2f to %.2f", lo, hi))
}

tab_summary <- function() {
  vars <- c("Break-ins near meters" = "breakins_near_meter",
            "All break-ins"         = "breakins",
            "Paid meter sessions"   = "sessions")
  tibble(Variable = names(vars),
         Min    = map_dbl(vars, \(v) min(hood[[v]])),
         Median = map_dbl(vars, \(v) median(hood[[v]])),
         Mean   = map_dbl(vars, \(v) mean(hood[[v]])),
         Max    = map_dbl(vars, \(v) max(hood[[v]]))) |>
    kable(format = "latex", booktabs = TRUE, digits = 1, format.args = list(big.mark = ","))
}

# Plain names for the models, used in the comparison table
model_labels <- c(pois1 = "Poisson, per paid session",
                  nb1   = "Negative binomial, per paid session",
                  nb2   = "Negative binomial, per parking space",
                  nb3   = "Negative binomial, per scaled session")

tab_models <- function() {
  bind_rows(Neighborhoods = hood_models, Zones = zone_models, .id = "Panel") |>
    transmute(Panel, Model = model_labels[model], AIC,
              Dispersion = dispersion,
              Theta = if_else(is.na(theta), "", sprintf("%.2f", theta))) |>
    kable(format = "latex", booktabs = TRUE, digits = c(0, 0, 0, 2, 0), align = "llrrr",
          format.args = list(big.mark = ","))
}

tab_zone_rr <- function() {
  zone_rr |>
    left_join(select(zone_ranks, area, rank_nb1, rank_nb2, rank_nb3), by = "area") |>
    arrange(rank_nb1) |>
    transmute(Zone = area,
              `Rate ratio` = sprintf("%.2f", rate_ratio),
              `95% interval` = fmt_ci(conf_low, conf_high),
              `Per session` = rank_nb1,
              `Per space` = rank_nb2,
              `Scaled` = rank_nb3) |>
    kable(format = "latex", booktabs = TRUE, align = "lrrrrr")
}

tab_top_hoods <- function() {
  top <- hood_rr |> select(area, rate_ratio, conf_low, conf_high) |>
    left_join(select(hood_ranks, area, rank_nb1, rank_nb2, rank_nb3), by = "area") |>
    arrange(rank_nb1)
  bind_rows(slice_head(top, n = 10), slice_tail(top, n = 5)) |>
    transmute(Neighborhood = area,
              `Rate ratio` = sprintf("%.2f", rate_ratio),
              `95% interval` = fmt_ci(conf_low, conf_high),
              `Per session` = rank_nb1,
              `Per space` = rank_nb2,
              `Scaled` = rank_nb3) |>
    kable(format = "latex", booktabs = TRUE, digits = 2, align = "lrrrrr")
}
