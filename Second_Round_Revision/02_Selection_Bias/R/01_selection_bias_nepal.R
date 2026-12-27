#=====================================================================
# NEPAL DHS 2022 — SELECTION BIAS ANALYSIS (R Studio)
# Figures: NOT auto-saved — use Plots pane → Export
#=====================================================================

library(haven)
library(survey)
library(cobalt)
library(WeightIt)
library(ggplot2)
library(dplyr)

#### Paths ----
in_dir  <- "E:/f drives/Machine learning based/LBW/Row Data and Codes"
out_dir <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs"

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
setwd(in_dir)

#### 1. Load data ----
df <- read_dta(file.path(in_dir, "Nepal_Descriptive_Clean.dta"))
cat("Loaded N =", nrow(df), "\n")

#### 2. Fix birthweight DHS codes ----
cat("\n=== Birthweight values >= 9000 (should be special codes) ===\n")
print(table(df$birthweight[df$birthweight >= 9000], useNA = "ifany"))

df <- df %>%
  mutate(
    birthweight = ifelse(birthweight >= 9000 & !is.na(birthweight), NA, birthweight),
    bw_included = case_when(
      bw_eligible == 1 & !is.na(birthweight) ~ 1L,
      bw_eligible == 1 & is.na(birthweight)   ~ 0L,
      TRUE ~ NA_integer_
    )
  )

cat("\n=== Sample after fix ===\n")
cat("Eligible (recent birth):", sum(df$bw_eligible == 1, na.rm = TRUE), "\n")
cat("Included (valid BW)    :", sum(df$bw_included == 1, na.rm = TRUE), "\n")
cat("Excluded (BW missing)  :", sum(df$bw_included == 0, na.rm = TRUE), "\n")

cat("\n=== Birthweight summary (grams) ===\n")
print(summary(df$birthweight))

#### 3. Restrict to eligible sample ----
df_elig <- df %>% filter(bw_eligible == 1)
cat("\nAnalysis sample N =", nrow(df_elig), "\n")

#### 4. Survey design ----
des <- svydesign(id = ~v021, strata = ~v022, weights = ~WGT,
                 data = df_elig, nest = TRUE)

#### 5. Survey-weighted comparison ----
cat("\n\n==================== SURVEY-WEIGHTED COMPARISON ====================\n")

cont_vars <- c("mat_age", "mat_age1st", "age_first_sex", "parity", "hh_size_group")
for (v in cont_vars) {
  f <- as.formula(paste("~", v))
  cat("\n---", v, "---\n")
  print(svyby(f, ~bw_included, des, svymean, na.rm = TRUE))
}

bin_vars <- c("mat_working","residence","hh_head_sex_bin","husb_edu",
              "hh_religion","ANC_visit","preg_pressure","media","internet_use",
              "deci_make","IPV","delivery_mode","sex_active","pnc")
for (v in bin_vars) {
  f <- as.formula(paste("~", v))
  cat("\n---", v, "---\n")
  print(svyby(f, ~bw_included, des, svymean, na.rm = TRUE))
}

cat("\n--- mat_edu ---\n");         print(svytable(~mat_edu + bw_included, des))
cat("\n--- wealth_cat_req ---\n");  print(svytable(~wealth_cat_req + bw_included, des))
cat("\n--- hh_division ---\n");     print(svytable(~hh_division + bw_included, des))

#### 6. SMD + Love plot (pre-IPW) ----
df_elig <- df_elig %>%
  mutate(across(c(mat_age, mat_age1st, age_first_sex, mat_edu, mat_working,
                  parity, residence, wealth_cat_req, hh_size_group,
                  hh_head_sex_bin, husb_edu, hh_religion, ANC_visit,
                  preg_pressure, media, internet_use, deci_make, IPV,
                  delivery_mode, sex_active, pnc), as.factor))

des <- svydesign(id = ~v021, strata = ~v022, weights = ~WGT,
                 data = df_elig, nest = TRUE)

covs_smd <- c("mat_age","mat_age1st","age_first_sex","mat_edu","mat_working",
              "parity","residence","wealth_cat_req","hh_size_group",
              "hh_head_sex_bin","husb_edu","hh_religion","ANC_visit",
              "preg_pressure","media","internet_use","deci_make","IPV",
              "delivery_mode","sex_active","pnc")

smd_formula <- as.formula(paste("bw_included ~", paste(covs_smd, collapse = " + ")))

# FIX: weights = "WGT" (character string, not ~WGT)
bal_pre <- bal.tab(smd_formula, data = df_elig, weights = "WGT",
                   method = "weighting", s.d.denom = "pooled",
                   un = TRUE, thresholds = c(m = 0.1))
cat("\n\n==================== SMD PRE-IPW ====================\n")
print(bal_pre)

# CSV → Outputs
write.csv(as.data.frame(bal_pre$Balance),
          file.path(out_dir, "nepal_smd_pre_ipw.csv"), row.names = TRUE)

#### Palette (bright, modern) ----
col_pre   <- "#E63946"   # bright red
col_post  <- "#2A9D8F"   # teal green
col_thr   <- "#F4A261"   # warm orange threshold
bg_col    <- "#FDFDFD"   # near-white background
grid_col  <- "#E8E8E8"   # soft gridlines

#### 6a. Love plot — Pre-IPW (polished) ----
lp_pre <- love.plot(bal_pre,
                    threshold = 0.1,
                    abs = TRUE,
                    colors = col_pre,
                    sample.names = c("Unadjusted"),
                    title = "Covariate Balance — Pre-IPW",
                    var.order = "unadjusted",
                    limits = c(0, 0.6),
                    stars = "std",
                    line = FALSE) +
  labs(subtitle = "Included vs Excluded births — Nepal (eligible sample, n = 2,829)",
       caption  = "Orange dashed line: |SMD| = 0.1 threshold") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(size = 15, face = "bold", color = "#1D3557",
                                    margin = margin(b = 6)),
    plot.subtitle    = element_text(size = 11, color = "#457B9D",
                                    margin = margin(b = 12)),
    plot.caption     = element_text(size = 9, color = "#6C757D",
                                    hjust = 0, margin = margin(t = 10)),
    plot.background  = element_rect(fill = bg_col, color = NA),
    panel.background = element_rect(fill = bg_col, color = NA),
    panel.grid.major = element_line(color = grid_col, linewidth = 0.4),
    panel.grid.minor = element_blank(),
    axis.title.x     = element_text(size = 11, face = "bold", color = "#1D3557",
                                    margin = margin(t = 8)),
    axis.text.x      = element_text(size = 10, color = "#343A40"),
    axis.text.y      = element_text(size = 10, color = "#343A40"),
    legend.position  = "none"
  ) +
  geom_vline(xintercept = 0.1, linetype = "dashed",
             color = col_thr, linewidth = 0.9) +
  geom_vline(xintercept = 0, linetype = "solid",
             color = "#ADB5BD", linewidth = 0.4)

print(lp_pre)

#### 7. IPW estimation ----
covs_ipw <- c("mat_age","mat_edu","wealth_cat_req","residence","parity",
              "ANC_visit","media","internet_use","hh_size_group","hh_head_sex_bin")

cat("\n=== Missing counts in IPW covariates ===\n")
print(sapply(df_elig[covs_ipw], function(x) sum(is.na(x))))

df_ipw <- df_elig %>% filter(complete.cases(select(., all_of(covs_ipw))))
cat("IPW complete-case N =", nrow(df_ipw), "\n")

ipw_formula <- as.formula(paste("bw_included ~", paste(covs_ipw, collapse = " + ")))

w_out <- weightit(ipw_formula, data = df_ipw,
                  method = "glm", estimand = "ATE")
print(summary(w_out))

bal_post <- bal.tab(w_out, un = TRUE, thresholds = c(m = 0.1))
cat("\n\n==================== SMD POST-IPW ====================\n")
print(bal_post)

# CSV → Outputs
write.csv(as.data.frame(bal_post$Balance),
          file.path(out_dir, "nepal_smd_post_ipw.csv"), row.names = TRUE)

#### 7a. Love plot — Pre vs Post IPW (main figure) ----
lp_post <- love.plot(w_out,
                     threshold = 0.1,
                     abs = TRUE,
                     colors = c(col_pre, col_post),
                     sample.names = c("Unadjusted", "IPW"),
                     title = "Covariate Balance — Pre vs Post IPW",
                     var.order = "unadjusted",
                     limits = c(0, 0.6),
                     stars = "std",
                     line = FALSE) +
  labs(subtitle = "Nepal — birthweight selection bias (n = 2,829 eligible)",
       caption  = "Orange dashed line: |SMD| = 0.1 threshold  •  Post-IPW SMDs should fall below the line") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(size = 15, face = "bold", color = "#1D3557",
                                    margin = margin(b = 6)),
    plot.subtitle    = element_text(size = 11, color = "#457B9D",
                                    margin = margin(b = 12)),
    plot.caption     = element_text(size = 9, color = "#6C757D",
                                    hjust = 0, margin = margin(t = 10)),
    plot.background  = element_rect(fill = bg_col, color = NA),
    panel.background = element_rect(fill = bg_col, color = NA),
    panel.grid.major = element_line(color = grid_col, linewidth = 0.4),
    panel.grid.minor = element_blank(),
    axis.title.x     = element_text(size = 11, face = "bold", color = "#1D3557",
                                    margin = margin(t = 8)),
    axis.text.x      = element_text(size = 10, color = "#343A40"),
    axis.text.y      = element_text(size = 10, color = "#343A40"),
    legend.position  = "top",
    legend.title     = element_blank(),
    legend.text      = element_text(size = 10, face = "bold"),
    legend.background = element_rect(fill = bg_col, color = NA),
    legend.key.size  = unit(0.6, "cm")
  ) +
  geom_vline(xintercept = 0.1, linetype = "dashed",
             color = col_thr, linewidth = 0.9) +
  geom_vline(xintercept = 0, linetype = "solid",
             color = "#ADB5BD", linewidth = 0.4)

print(lp_post)

#### 7b. Love plot — Pre-IPW with SMD stars (optional) ----
lp_pre_labels <- love.plot(bal_pre,
                           threshold = 0.1,
                           abs = TRUE,
                           colors = col_pre,
                           sample.names = c("Unadjusted"),
                           title = "Covariate Balance — Pre-IPW (Nepal)",
                           var.order = "unadjusted",
                           limits = c(0, 0.6),
                           stars = "std",
                           line = FALSE) +
  labs(subtitle = "Included vs Excluded births (n = 2,829 eligible)",
       caption  = "Orange dashed: |SMD| = 0.1  |  Standardized Mean Differences shown to the right") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title        = element_text(size = 15, face = "bold", color = "#1D3557"),
    plot.subtitle     = element_text(size = 11, color = "#457B9D"),
    plot.background   = element_rect(fill = bg_col, color = NA),
    panel.grid.major  = element_line(color = grid_col, linewidth = 0.4),
    panel.grid.minor  = element_blank(),
    legend.position   = "none"
  ) +
  geom_vline(xintercept = 0.1, linetype = "dashed",
             color = col_thr, linewidth = 0.9)

print(lp_pre_labels)

#### 8. IPW diagnostics ----
df_ipw$ipw <- w_out$weights

cat("\n\n==================== IPW WEIGHT DIAGNOSTICS ====================\n")
cat("\n=== IPW weight distribution ===\n")
print(summary(df_ipw$ipw))
print(round(quantile(df_ipw$ipw,
                     c(0,0.01,0.05,0.10,0.25,0.5,0.75,0.90,0.95,0.99,1)), 3))

#### 8a. IPW histogram (raw) ----
p_hist <- ggplot(df_ipw, aes(x = ipw)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean(df_ipw$ipw), linetype = "dashed", color = "red") +
  theme_minimal() +
  labs(title = "IPW weight distribution — Nepal",
       subtitle = paste0("N = ", nrow(df_ipw),
                         "  |  Mean = ", round(mean(df_ipw$ipw), 3),
                         "  |  Red dashed = mean"),
       x = "IPW weight", y = "Count")
print(p_hist)

#### 9. ESS ----
ess <- function(w) sum(w, na.rm = TRUE)^2 / sum(w^2, na.rm = TRUE)

ESS_ipw <- ess(df_ipw$ipw)
cat("\n=== ESS (IPW weights only) ===\n")
cat(sprintf("ESS      = %.1f\n", ESS_ipw))
cat(sprintf("N        = %d\n",   nrow(df_ipw)))
cat(sprintf("ESS / N  = %.3f\n", ESS_ipw / nrow(df_ipw)))

w_comb <- df_ipw$WGT * df_ipw$ipw
ESS_comb <- ess(w_comb)
cat("\n=== ESS (combined WGT x IPW) ===\n")
cat(sprintf("ESS      = %.1f\n", ESS_comb))
cat(sprintf("ESS / N  = %.3f\n", ESS_comb / nrow(df_ipw)))

#### 10. Truncation sensitivity ----
cat("\n\n==================== TRUNCATION SENSITIVITY ====================\n")

trunc_levels <- c(0, 0.01, 0.05, 0.10)
ess_table <- data.frame(
  Truncation = c("None", "1%", "5%", "10%"),
  ESS        = NA_real_,
  ESS_N      = NA_real_,
  Mean_w     = NA_real_,
  Max_w      = NA_real_
)

for (i in seq_along(trunc_levels)) {
  pct <- trunc_levels[i]
  if (pct == 0) {
    w_t <- df_ipw$ipw
  } else {
    lo  <- quantile(df_ipw$ipw, pct)
    hi  <- quantile(df_ipw$ipw, 1 - pct)
    w_t <- pmin(pmax(df_ipw$ipw, lo), hi)
  }
  ess_t <- ess(w_t)
  ess_table$ESS[i]    <- round(ess_t, 1)
  ess_table$ESS_N[i]  <- round(ess_t / nrow(df_ipw), 3)
  ess_table$Mean_w[i] <- round(mean(w_t), 3)
  ess_table$Max_w[i]  <- round(max(w_t), 3)
}
print(ess_table)

# CSV → Outputs
write.csv(ess_table,
          file.path(out_dir, "nepal_truncation_sensitivity.csv"), row.names = FALSE)

# Truncated weight columns
df_ipw$ipw_t1  <- pmin(pmax(df_ipw$ipw, quantile(df_ipw$ipw, 0.01)),
                       quantile(df_ipw$ipw, 0.99))
df_ipw$ipw_t5  <- pmin(pmax(df_ipw$ipw, quantile(df_ipw$ipw, 0.05)),
                       quantile(df_ipw$ipw, 0.95))
df_ipw$ipw_t10 <- pmin(pmax(df_ipw$ipw, quantile(df_ipw$ipw, 0.10)),
                       quantile(df_ipw$ipw, 0.90))

#### 10a. IPW histogram — 1% truncated ----
p_hist_t <- ggplot(df_ipw, aes(x = ipw_t1)) +
  geom_histogram(bins = 50, fill = "darkgreen", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean(df_ipw$ipw_t1), linetype = "dashed", color = "red") +
  theme_minimal() +
  labs(title = "IPW weights — 1% truncated",
       x = "IPW weight (1% trimmed)", y = "Count")
print(p_hist_t)

#### 11. Balance under each truncation ----
cat("\n=== Balance check under each truncation ===\n")
for (lbl in c("t1","t5","t10")) {
  df_tmp <- df_ipw
  df_tmp$WGT_tmp <- df_tmp$WGT * df_tmp[[paste0("ipw_", lbl)]]
  # FIX: character string, not formula
  bal_t <- bal.tab(smd_formula, data = df_tmp, weights = "WGT_tmp",
                   method = "weighting", s.d.denom = "pooled")
  n_over_01 <- sum(abs(bal_t$Balance$Diff.Adj) > 0.1, na.rm = TRUE)
  cat(sprintf("  %s: %d covariates with |SMD| > 0.1\n", lbl, n_over_01))
}

#### 12. Combined weights + save ----
df_ipw$WGT_ipw     <- df_ipw$WGT * df_ipw$ipw
df_ipw$WGT_ipw_t1  <- df_ipw$WGT * df_ipw$ipw_t1
df_ipw$WGT_ipw_t5  <- df_ipw$WGT * df_ipw$ipw_t5
df_ipw$WGT_ipw_t10 <- df_ipw$WGT * df_ipw$ipw_t10

write_dta(df_ipw, file.path(in_dir, "Nepal_with_IPW.dta"))

#### 13. Session info ----
cat("\n=== Session ===\n")
cat("R version:", R.version.string, "\n")
cat("Sample N:", nrow(df_ipw), "\n")
cat("N covariates:", length(covs_ipw), "\n")
cat("\nPlot objects available in RStudio (use Export button to save):\n")
cat("  lp_pre         — Love plot pre-IPW (polished)\n")
cat("  lp_post        — Love plot pre vs post IPW (main figure)\n")
cat("  lp_pre_labels  — Love plot pre-IPW with SMD stars (optional)\n")
cat("  p_hist         — IPW weight histogram\n")
cat("  p_hist_t       — IPW weight histogram (1% truncated)\n")
cat("\nRe-print any plot:   print(lp_pre)  /  print(lp_post)  /  etc.\n")
cat("CSVs saved to:", out_dir, "\n")
cat("Dataset saved to:", in_dir, "\n")