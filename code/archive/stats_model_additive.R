# =============================================================================
# Corrected additive Stan model: global malaria-attributable fraction
# =============================================================================
# Stan model: malaria_acm_additive.stan
#
# Key correction from earlier additive model: the ACM sub-model now uses only
# the malaria RATE RATIO (theta_mal), not the absolute malaria rate. This is
# correct because malaria incidence is measured differently across studies and
# absolute rates are not comparable, whereas rate ratios are.
#
# ACM structure:
#   rate_acm[n] = (p * RR_mal[n] + (1 - p)) * rate_acm_ctrl[study[n]]
#
# p is the global malaria-attributable fraction of ACM, constrained to (0, 1).
# With global p, the implied ACM RR is study-independent:
#   RR_acm[k] = p * RR_mal[k] + (1 - p)
# =============================================================================

library(tidyverse)
library(cmdstanr)

df_merge <- readRDS("df_merge.rds")


# -----------------------------------------------------------------------------
# 1. Prepare Stan data
# -----------------------------------------------------------------------------

df_stan <- df_merge |>
  mutate(
    study_id = as.integer(factor(Study)),
    is_intv  = as.integer(control_intv != "Control")
  ) |>
  arrange(study_id, is_intv)

df_stan$intv_idx <- 0L
intv_rows <- which(df_stan$is_intv == 1)
df_stan$intv_idx[intv_rows] <- seq_along(intv_rows)

S <- n_distinct(df_stan$study_id)
K <- sum(df_stan$is_intv)
N <- nrow(df_stan)

# Note: intv_study is no longer needed — with global p, RR_acm is
# study-independent and does not require knowing which study each arm belongs to.
stan_data <- list(
  N        = N,
  S        = S,
  K        = K,
  study    = df_stan$study_id,
  is_intv  = df_stan$is_intv,
  intv_idx = df_stan$intv_idx,
  num_mal  = as.integer(round(df_stan$Numerator_mal)),
  den_mal  = df_stan$Denominator_mal,
  num_acm  = as.integer(round(df_stan$Numerator)),
  den_acm  = df_stan$Denominator
)


# -----------------------------------------------------------------------------
# 2. Compile and fit
# -----------------------------------------------------------------------------

mod_add <- cmdstan_model("malaria_acm_additive.stan")

fit_add <- mod_add$sample(
  data            = stan_data,
  seed            = 4821,
  chains          = 4,
  parallel_chains = 4,
  iter_warmup     = 1000,
  iter_sampling   = 2000,
  refresh         = 500,
  adapt_delta     = 0.95
)


# -----------------------------------------------------------------------------
# 3. Diagnostics
# -----------------------------------------------------------------------------

fit_add$diagnostic_summary()

fit_add$summary() |>
  select(variable, rhat, ess_bulk, ess_tail) |>
  arrange(desc(rhat)) |>
  head(10)


# -----------------------------------------------------------------------------
# 4. Key parameter summary
# -----------------------------------------------------------------------------

# Global malaria-attributable fraction
fit_add$summary(variables = "p")

# Per-arm rate ratios
fit_add$summary(variables = c("RR_mal", "RR_acm"))


# -----------------------------------------------------------------------------
# 5. Plot: observed RRs + additive model prediction
# -----------------------------------------------------------------------------

# Intervention type categories (matching code 2's add_colours logic)
arm_info_add <- df_stan |>
  filter(is_intv == 1) |>
  mutate(
    arm = intv_idx,
    intervention_type = case_when(
      grepl("vaccine", Intervention, ignore.case = TRUE) & control_intv == "Vaccine + SMC" ~ "Vaccine + SMC",
      grepl("vaccine", Intervention, ignore.case = TRUE)                                   ~ "Vaccine",
      Intervention == "SMC"                                                                 ~ "SMC",
      grepl("IPTi", Intervention, ignore.case = TRUE)                                      ~ "IPTi",
      grepl("ITN|bednet|insecticide", Intervention, ignore.case = TRUE)                    ~ "ITN",
      TRUE                                                                                  ~ "Other"
    )
  ) |>
  select(arm, intervention_type)

raw_data_add <- df_stan |>
  filter(is_intv == 1) |>
  mutate(arm = intv_idx) |>
  left_join(arm_info_add, by = "arm") |>
  select(arm, intervention_type,
         RR_mal,    RR_mal_lo = RR_lower_mal, RR_mal_hi = RR_upper_mal,
         RR_acm = RR, RR_acm_lo = RR_lower,  RR_acm_hi = RR_upper)

# Posterior prediction band: RR_acm = p * RR_mal + (1 - p)
# With global p, this is study-independent — a single curve
draws_add  <- fit_add$draws(format = "df")
p_draws    <- draws_add$p

x_min_add  <- min(raw_data_add$RR_mal)
x_max_add  <- max(raw_data_add$RR_mal)
rr_mal_grid <- seq(x_min_add, x_max_add, length.out = 100)

pred_band <- map_dfr(rr_mal_grid, function(rr) {
  pred <- p_draws * rr + (1 - p_draws)
  tibble(RR_mal = rr,
         lo     = quantile(pred, 0.05),
         mid    = median(pred),
         hi     = quantile(pred, 0.95))
})

# Plot
x_breaks_add <- seq(0.2, 1.4, by = 0.4)
y_breaks_add <- seq(0.5, 5.5, by = 0.5)

p_add_final <- ggplot() +
  geom_ribbon(data = pred_band,
              aes(x = RR_mal, ymin = lo, ymax = hi),
              fill = "steelblue", alpha = 0.2) +
  geom_line(data = pred_band,
            aes(x = RR_mal, y = mid),
            colour = "steelblue", linewidth = 0.9) +
  geom_errorbar(data = raw_data_add,
                aes(x = RR_mal, ymin = RR_acm_lo, ymax = RR_acm_hi,
                    colour = intervention_type),
                width = 0, linewidth = 0.5, alpha = 0.7) +
  geom_errorbarh(data = raw_data_add,
                 aes(y = RR_acm, xmin = RR_mal_lo, xmax = RR_mal_hi,
                     colour = intervention_type),
                 height = 0, linewidth = 0.5, alpha = 0.7) +
  geom_point(data = raw_data_add,
             aes(x = RR_mal, y = RR_acm, colour = intervention_type),
             size = 2.5) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50", linewidth = 0.4) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50", linewidth = 0.4) +
  scale_x_continuous(breaks = x_breaks_add) +
  scale_y_continuous(breaks = y_breaks_add, labels = y_breaks_add) +
  scale_colour_brewer(palette = "Dark2", name = "Intervention",
                      limits = c("IPTi", "ITN", "SMC", "Vaccine", "Vaccine + SMC")) +
  labs(x = "Rate Ratio (malaria)", y = "Rate Ratio (all-cause mortality)") +
  theme_bw(base_size = 10) +
  theme(legend.position  = "bottom",
        panel.grid.minor = element_blank())

p_add_final

ggsave("malaria_acm_additive_regression.tiff", plot = p_add_final,
       width = 7, height = 6, units = "in", dpi = 300,
       compression = "lzw")
