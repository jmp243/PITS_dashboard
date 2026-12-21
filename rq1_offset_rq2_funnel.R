# =============================================================================
# RQ1: incidents relative to computer logins (branch x month offset model)
# RQ2: case-mix-adjusted branch suspension comparison (funnel plot)
#
# EDIT THE CONFIG BLOCK, then run top to bottom.
# Assumes these already exist in your session (from your earlier script):
#   PITS_deduplicated  one row per incident; uses Date2, Location_masked,
#                      susp_binary (0/1), infraction, `Incident ID`
#   MyPC_raw           computer logins; uses booking_date, new_login_id,
#                      Location_masked
#   mypc_start, mypc_end, visual_dir
# =============================================================================

library(tidyverse)
library(lubridate)
library(glmmTMB)
library(lme4)
library(performance)
library(broom.mixed)
library(ggrepel)
library(glue)

# ---- CONFIG -----------------------------------------------------------------
ref_infraction <- "Other Infractions"  # must match a value in PITS_deduplicated$infraction
                                       # (check with: table(PITS_deduplicated$infraction))
expected_inc_window  <- 2232
expected_logins      <- 362767
expected_inc_full    <- 2986
# -----------------------------------------------------------------------------

is_not_sunday <- function(d) wday(d) != 1   # lubridate default: Sunday = 1

# =============================================================================
# 1. BUILD THE BRANCH x MONTH PANEL
# =============================================================================

# booking_date is used as the login day. If it is not a Date/ISO string, or you
# prefer the timestamp, swap in: as.Date(`Login Time`)
logins_clean <- MyPC_raw |>
  mutate(login_date = as.Date(booking_date)) |>
  filter(login_date >= mypc_start, login_date <= mypc_end,
         is_not_sunday(login_date), !is.na(Location_masked)) |>
  distinct(new_login_id, Location_masked, login_date)   # login id x branch x day

stopifnot(nrow(logins_clean) == expected_logins)

login_bm <- logins_clean |>
  mutate(month = floor_date(login_date, "month")) |>
  count(Location_masked, month, name = "logins")

inc_win <- PITS_deduplicated |>
  mutate(d = as.Date(Date2)) |>
  filter(d >= mypc_start, d <= mypc_end, is_not_sunday(d),
         !is.na(Location_masked))

stopifnot(nrow(inc_win) == expected_inc_window)

inc_bm <- inc_win |>
  mutate(month = floor_date(d, "month")) |>
  count(Location_masked, month, name = "incidents")

# Start from login branch-months (exposure > 0), add incident counts (0 if none)
panel <- login_bm |>
  left_join(inc_bm, by = c("Location_masked", "month")) |>
  mutate(incidents = replace_na(incidents, 0L),
         t = interval(min(month), month) %/% months(1),   # months since Oct 2023
         t_c = as.numeric(scale(t)),
         log_logins = log(logins),
         Location_masked = factor(Location_masked))

# Incidents that happened in a branch-month with NO logins would be silently lost
lost <- anti_join(inc_bm, login_bm, by = c("Location_masked", "month"))
if (nrow(lost) > 0) {
  warning(glue("{sum(lost$n)} incidents fall in branch-months with zero logins; ",
               "they are excluded from the offset model."))
  print(lost)
}
cat("Panel rows:", nrow(panel), "| incidents:", sum(panel$incidents),
    "| logins:", sum(panel$logins), "\n")

# =============================================================================
# 2. RQ1 DESCRIPTIVES: INCIDENTS PER 1,000 LOGINS BY BRANCH (exact Poisson CIs)
# =============================================================================

rate_tbl <- panel |>
  group_by(Location_masked) |>
  summarise(incidents = sum(incidents), logins = sum(logins), .groups = "drop") |>
  mutate(
    rate_per_1000 = 1000 * incidents / logins,
    ci = map2(incidents, logins, ~ 1000 * poisson.test(.x, .y)$conf.int),
    ci_low  = map_dbl(ci, 1),
    ci_high = map_dbl(ci, 2)
  ) |>
  select(-ci) |>
  arrange(desc(rate_per_1000))

print(rate_tbl, n = Inf)
overall_rate <- 1000 * sum(rate_tbl$incidents) / sum(rate_tbl$logins)
cat(glue("System-wide: {round(overall_rate, 2)} incidents per 1,000 logins\n"))

# =============================================================================
# 3. RQ1 MODELS
# =============================================================================

# 3a. Overdispersion check with a plain Poisson offset model
m_pois <- glm(incidents ~ Location_masked + t_c + offset(log_logins),
              family = poisson, data = panel)
disp <- sum(residuals(m_pois, "pearson")^2) / df.residual(m_pois)
cat(glue("Poisson Pearson dispersion = {round(disp, 2)} (>1.5 suggests negative binomial)\n"))

# 3b. PRIMARY: negative binomial, branch random intercept, logins as exposure
#     Coefficients exponentiate to incident rate ratios (IRR) per login.
m_nb <- glmmTMB(incidents ~ t_c + (1 | Location_masked) + offset(log_logins),
                family = nbinom2, data = panel)
summary(m_nb)
tidy(m_nb, effects = "fixed", exponentiate = TRUE, conf.int = TRUE)

# Compare with Poisson-RE to justify NB
m_pois_re <- update(m_nb, family = poisson)
AIC(m_pois_re, m_nb)

# 3c. DIRECT TEST OF "do busier branches have more incidents?"
#     Offset assumes incidents scale 1:1 with logins. Here log(logins) is a
#     free covariate: slope = 1 -> proportional; > 1 -> disproportionately more
#     incidents when busier. Within-branch variation is separated from between.
panel <- panel |>
  group_by(Location_masked) |>
  mutate(log_logins_bar = mean(log_logins),
         log_logins_dev = log_logins - log_logins_bar) |>
  ungroup()

m_free <- glmmTMB(incidents ~ log_logins_bar + log_logins_dev + t_c +
                    (1 | Location_masked),
                  family = nbinom2, data = panel)
slopes <- tidy(m_free, effects = "fixed", conf.int = TRUE) |>
  filter(term %in% c("log_logins_bar", "log_logins_dev")) |>
  mutate(z_vs_1 = (estimate - 1) / std.error,
         p_vs_1 = 2 * pnorm(-abs(z_vs_1)))
print(slopes)  # compare estimates to 1, not 0

# 3d. Branch-level adjusted rates (random-intercept predictions, per 1,000 logins)
# re_rates <- ranef(m_nb)$cond$Location_masked |>
#   tibble::rownames_to_column("Location_masked") |>
#   rename(re = `(Intercept)`) |>
#   mutate(rate_ratio_vs_avg = exp(re))
# 
# print(re_rates)
# print(arrange(re_rates, desc(rate_ratio_vs_avg)), n = Inf)
re_rates <- ranef(m_nb)$cond$Location_masked |>
  tibble::rownames_to_column("Location_masked") |>
  rename(re = `(Intercept)`) |>
  mutate(
    rate_ratio_vs_avg = exp(re),
    adjusted_rate = 1000 * exp(fixef(m_nb)$cond["(Intercept)"] + re)
  ) |>
  dplyr::arrange(desc(adjusted_rate))

print(tibble::as_tibble(re_rates), n = Inf)
# =============================================================================
# 4. MONTHLY u-CHART (system-wide incident rate), with Laney u' adjustment
# =============================================================================

monthly <- panel |>
  group_by(month) |>
  summarise(incidents = sum(incidents), logins = sum(logins), .groups = "drop") |>
  mutate(u = 1000 * incidents / logins)

ubar <- 1000 * sum(monthly$incidents) / sum(monthly$logins)

monthly <- monthly |>
  mutate(
    se_i   = sqrt(ubar / (logins / 1000)),                # per-month SE, per 1,000
    z      = (u - ubar) / se_i,
    # standard u-chart limits
    ucl_std = ubar + 3 * se_i,
    lcl_std = pmax(0, ubar - 3 * se_i)
  )
sigma_z <- mean(abs(diff(monthly$z))) / 1.128             # Laney sigma_z
monthly <- monthly |>
  mutate(ucl = ubar + 3 * sigma_z * se_i,
         lcl = pmax(0, ubar - 3 * sigma_z * se_i),
         signal = u > ucl | u < lcl)
cat(glue("Laney sigma_z = {round(sigma_z, 2)} (>1 means standard limits are too tight)\n"))

p_u <- ggplot(monthly, aes(month, u)) +
  geom_hline(yintercept = ubar, colour = "grey40") +
  geom_step(aes(y = ucl), colour = "coral", direction = "mid") +
  geom_step(aes(y = lcl), colour = "coral", direction = "mid") +
  geom_line(colour = "#1F4E79") +
  geom_point(aes(colour = signal), size = 2) +
  scale_colour_manual(values = c(`FALSE` = "#1F4E79", `TRUE` = "firebrick"),
                      guide = "none") +
  scale_x_date(
    limits = as.Date(c(NA, "2025-12-31")),
    date_breaks = "3 months",
    date_labels = "%Y-%m"
  ) +
  labs(title = "System-wide incident rate by month (Laney u' chart)",
       subtitle = "Incidents per 1,000 computer logins; limits are 3 sigma, wider in partial months",
       x = NULL, y = "Incidents per 1,000 logins",
       caption = glue("Incidents n = {scales::comma(sum(monthly$incidents))}; ",
                      "logins N = {scales::comma(sum(monthly$logins))}; ",
                      "first and last months are partial")) +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0), plot.caption.position = "plot")
p_u
ggsave(file.path(visual_dir, "uchart_incident_rate.png"), p_u,
       width = 10, height = 5, dpi = 300, bg = "white")

# =============================================================================
# 5. RQ2: CASE-MIX-ADJUSTED BRANCH COMPARISON (funnel plot)
#    Uses the FULL period (matches Table 6, n = 2,986)
# =============================================================================

susp_df <- PITS_deduplicated |>
  mutate(d = as.Date(Date2)) |>
  filter(is_not_sunday(d), !is.na(Location_masked), !is.na(infraction)) |>
  mutate(infraction = factor(infraction))

print(table(susp_df$infraction, useNA = "ifany"))
if (!ref_infraction %in% levels(susp_df$infraction)) {
  stop("ref_infraction not found. Levels are: ",
       paste(levels(susp_df$infraction), collapse = " | "))
}
susp_df <- susp_df |> mutate(infraction = relevel(infraction, ref = ref_infraction))

stopifnot(nrow(susp_df) == expected_inc_full,
          n_distinct(susp_df$`Incident ID`) == nrow(susp_df))  # one row per incident

# Expected suspensions if each branch treated its incident mix like the system
m_case <- glm(susp_binary ~ infraction, family = binomial, data = susp_df)
susp_df$p_hat <- predict(m_case, type = "response")

branch_oe <- susp_df |>
  group_by(Location_masked) |>
  summarise(n = n(), O = sum(susp_binary), E = sum(p_hat), .groups = "drop") |>
  mutate(OE = O / E,
         obs_rate = O / n, exp_rate = E / n,
         hi95 = qpois(0.975, E) / E, lo95 = qpois(0.025, E) / E,
         hi998 = qpois(0.999, E) / E, lo998 = qpois(0.001, E) / E,
         status = case_when(OE > hi998 ~ "Above 99.8% limit",
                            OE < lo998 ~ "Below 99.8% limit",
                            OE > hi95  ~ "Above 95% limit",
                            OE < lo95  ~ "Below 95% limit",
                            TRUE       ~ "Within limits"))
print(arrange(branch_oe, desc(OE)), n = Inf)

# Overdispersion (Spiegelhalter): winsorised z-scores, phi > 1 means more
# between-branch variation than chance alone (expected when discretion differs)
z_raw <- (branch_oe$O - branch_oe$E) / sqrt(branch_oe$E)
qz <- quantile(z_raw, c(0.1, 0.9))
z_w <- pmin(pmax(z_raw, qz[1]), qz[2])
phi <- mean(z_w^2)
cat(glue("Overdispersion phi = {round(phi, 2)}\n"))

grid <- tibble(E = seq(min(branch_oe$E) * 0.8, max(branch_oe$E) * 1.05,
                       length.out = 400)) |>
  mutate(hi95 = qpois(0.975, E) / E, lo95 = qpois(0.025, E) / E,
         hi998 = qpois(0.999, E) / E, lo998 = qpois(0.001, E) / E,
         # overdispersion-adjusted 99.8% limits (normal approximation)
         hi_adj = 1 + qnorm(0.999) * sqrt(max(phi, 1) / E),
         lo_adj = pmax(0, 1 - qnorm(0.999) * sqrt(max(phi, 1) / E)))

p_funnel <- ggplot(branch_oe, aes(E, OE)) +
  geom_hline(yintercept = 1, colour = "grey40") +
  geom_step(data = grid, aes(y = hi95),  colour = "grey60", linetype = "dashed") +
  geom_step(data = grid, aes(y = lo95),  colour = "grey60", linetype = "dashed") +
  geom_step(data = grid, aes(y = hi998), colour = "coral") +
  geom_step(data = grid, aes(y = lo998), colour = "coral") +
  { if (phi > 1.2) list(
      geom_line(data = grid, aes(y = hi_adj), colour = "firebrick", linetype = "dotted"),
      geom_line(data = grid, aes(y = lo_adj), colour = "firebrick", linetype = "dotted")) } +
  geom_point(aes(size = n, colour = status), alpha = 0.9) +
  geom_text_repel(data = filter(branch_oe, status != "Within limits"),
                  aes(label = str_replace(Location_masked, "_", " ")),
                  size = 3.5, box.padding = 0.6, max.overlaps = Inf,
                  segment.color = "grey60") +
  scale_colour_manual(name = NULL, values = c(
    "Within limits" = "grey60", "Above 95% limit" = "#E69F00",
    "Below 95% limit" = "#56B4E9", "Above 99.8% limit" = "firebrick",
    "Below 99.8% limit" = "#1F4E79")) +
  scale_size_area(max_size = 9, name = "Incidents") +
  scale_x_log10() +
  labs(title = "Suspensions: observed vs. expected given infraction mix, by branch",
       subtitle = "Ratio > 1 = more suspensions than expected. Dashed = 95%, solid = 99.8% limits",
       x = "Expected suspensions (log scale; larger = more precise)",
       y = "Observed / expected suspensions",
       caption = glue("Incidents n = {scales::comma(sum(branch_oe$n))}; ",
                      "suspensions = {sum(branch_oe$O)}; {nrow(branch_oe)} branches; ",
                      "expected from a model with infraction category only")) +
  theme_minimal() +
  theme(plot.caption = element_text(hjust = 0), plot.caption.position = "plot")
p_funnel
ggsave(file.path(visual_dir, "funnel_suspension_OE.png"), p_funnel,
       width = 10, height = 6.5, dpi = 300, bg = "white")

# =============================================================================
# 6. RQ2 MIXED MODEL: branch random intercept + infraction fixed effect
# =============================================================================

m_glmer <- glmer(susp_binary ~ infraction + (1 | Location_masked),
                 family = binomial, data = susp_df,
                 control = glmerControl(optimizer = "bobyqa"))
summary(m_glmer)
icc(m_glmer)   # branch ICC AFTER adjusting for infraction mix: report this one

tidy(m_glmer, effects = "fixed", exponentiate = TRUE, conf.int = TRUE)

# Adjusted branch odds ratios vs. the average branch (caterpillar plot)
br_re <- tidy(m_glmer, effects = "ran_vals", conf.int = TRUE) |>
  mutate(across(c(estimate, conf.low, conf.high), exp),
         level = fct_reorder(level, estimate))

p_cat <- ggplot(br_re, aes(estimate, level)) +
  geom_vline(xintercept = 1, colour = "grey40") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), colour = "#1F4E79") +
  scale_x_log10() +
  labs(title = "Adjusted branch odds of suspension vs. average branch",
       subtitle = "Random-intercept model adjusted for infraction category; 95% intervals",
       x = "Odds ratio (log scale)", y = NULL) +
  theme_minimal()
p_cat
ggsave(file.path(visual_dir, "caterpillar_branch_OR.png"), p_cat,
       width = 8, height = 9, dpi = 300, bg = "white")

# Sensitivity: add hour of day (only valid if report time ~ incident time)
# m_glmer_h <- update(m_glmer, . ~ . + scale(hour_num))
