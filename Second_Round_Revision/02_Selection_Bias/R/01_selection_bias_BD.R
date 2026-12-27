#### BANGLADESH DHS 2017-18 — SELECTION BIAS ANALYSIS (R Studio) ####
# Parallel to Nepal pipeline
# Input : Bangladesh_Descriptive_Clean.dta
# Output: CSVs + styled DOCX tables → Outputs_BD
#         TIFF figures → Outputs_BD/Figures_BD


library(haven)
library(survey)
library(cobalt)
library(WeightIt)
library(ggplot2)
library(dplyr)
library(tidyr)
library(flextable)
library(officer)
library(gtsummary)

#### Paths ####
in_dir  <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/Bangladesh"
out_dir <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs_BD"
fig_dir <- "E:/f drives/Machine learning based/LBW/Row Data and Codes/R studio Codes/Outputs_BD/Figures_BD"

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
setwd(in_dir)

#### 1. Load data ####
df <- read_dta(file.path(in_dir, "Bangladesh_Descriptive_Clean.dta"))
cat("Loaded N =", nrow(df), "\n")

#### 2. Fix birthweight DHS codes ####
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

#### 3. Restrict to eligible sample ####
df_elig <- df %>% filter(bw_eligible == 1)
N_elig <- nrow(df_elig)
cat("\nAnalysis sample N =", N_elig, "\n")

#### 4. Survey design ####
des <- svydesign(id = ~v021, strata = ~v022, weights = ~WGT,
                 data = df_elig, nest = TRUE)

#### 5. Survey-weighted comparison ####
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
bin_vars <- bin_vars[sapply(bin_vars, function(v) !all(is.na(df_elig[[v]])))]
cat("\nBD binary vars retained:", paste(bin_vars, collapse=", "), "\n")

for (v in bin_vars) {
  f <- as.formula(paste("~", v))
  cat("\n---", v, "---\n")
  print(svyby(f, ~bw_included, des, svymean, na.rm = TRUE))
}

cat("\n--- mat_edu ---\n");         print(svytable(~mat_edu + bw_included, des))
cat("\n--- wealth_cat_req ---\n");  print(svytable(~wealth_cat_req + bw_included, des))
cat("\n--- hh_division ---\n");     print(svytable(~hh_division + bw_included, des))

#### 5b. Build S1 data frame ####
s1_cont <- do.call(rbind, lapply(cont_vars, function(v) {
  res <- svyby(as.formula(paste("~", v)), ~bw_included, des, svymean, na.rm = TRUE)
  inc_val <- res[res$bw_included == 1, v];  inc_se <- res[res$bw_included == 1, "se"]
  exc_val <- res[res$bw_included == 0, v];  exc_se <- res[res$bw_included == 0, "se"]
  data.frame(Characteristic = v,
             Included = sprintf("%.2f (%.2f)", inc_val, inc_se),
             Excluded = sprintf("%.2f (%.2f)", exc_val, exc_se),
             stringsAsFactors = FALSE)
}))

s1_bin <- do.call(rbind, lapply(bin_vars, function(v) {
  res <- svyby(as.formula(paste("~", v)), ~bw_included, des, svymean, na.rm = TRUE)
  inc_val <- res[res$bw_included == 1, v] * 100;  inc_se <- res[res$bw_included == 1, "se"] * 100
  exc_val <- res[res$bw_included == 0, v] * 100;  exc_se <- res[res$bw_included == 0, "se"] * 100
  data.frame(Characteristic = v,
             Included = sprintf("%.1f (%.1f)", inc_val, inc_se),
             Excluded = sprintf("%.1f (%.1f)", exc_val, exc_se),
             stringsAsFactors = FALSE)
}))

s1_cat <- do.call(rbind, lapply(c("mat_edu","wealth_cat_req","hh_division"), function(v) {
  tab <- svytable(as.formula(paste("~", v, "+ bw_included")), des)
  col_sums <- colSums(tab)
  prop_tab <- sweep(tab, 2, col_sums, "/") * 100
  do.call(rbind, lapply(rownames(prop_tab), function(lvl) {
    data.frame(Characteristic = paste0(v, "_", lvl),
               Included = sprintf("%.1f", prop_tab[lvl, "1"]),
               Excluded = sprintf("%.1f", prop_tab[lvl, "0"]),
               stringsAsFactors = FALSE)
  }))
}))

s1_df <- bind_rows(s1_cont, s1_bin, s1_cat)
write.csv(s1_df, file.path(out_dir, "bd_S1_surveyweighted_comparison.csv"), row.names = FALSE)

#### 6. SMD + Love plot (pre-IPW) ####
vars_to_factor <- intersect(
  c("mat_age", "mat_age1st", "age_first_sex", "mat_edu", "mat_working",
    "parity", "residence", "wealth_cat_req", "hh_size_group",
    "hh_head_sex_bin", "husb_edu", "hh_religion", "ANC_visit",
    "preg_pressure", "media", "internet_use", "deci_make", "IPV",
    "delivery_mode", "sex_active", "pnc"),
  names(df_elig)
)
df_elig <- df_elig %>% mutate(across(all_of(vars_to_factor), as.factor))

des <- svydesign(id = ~v021, strata = ~v022, weights = ~WGT,
                 data = df_elig, nest = TRUE)

covs_smd <- c("mat_age","mat_age1st","age_first_sex","mat_edu","mat_working",
              "parity","residence","wealth_cat_req","hh_size_group",
              "hh_head_sex_bin","husb_edu","hh_religion","ANC_visit",
              "preg_pressure","media","internet_use","deci_make","IPV",
              "delivery_mode","sex_active","pnc")
covs_smd <- covs_smd[sapply(covs_smd, function(v) !all(is.na(df_elig[[v]])))]
cat("\nSMD covariates retained:", paste(covs_smd, collapse=", "), "\n")

smd_formula <- as.formula(paste("bw_included ~", paste(covs_smd, collapse = " + ")))

bal_pre <- bal.tab(smd_formula, data = df_elig, weights = "WGT",
                   method = "weighting", s.d.denom = "pooled",
                   un = TRUE, thresholds = c(m = 0.1))
cat("\n\n==================== SMD PRE-IPW ====================\n")
print(bal_pre)

write.csv(as.data.frame(bal_pre$Balance),
          file.path(out_dir, "bd_smd_pre_ipw.csv"), row.names = TRUE)

#### Palette ####
col_pre   <- "#E63946"
col_post  <- "#2A9D8F"
col_thr   <- "#F4A261"
bg_col    <- "#FDFDFD"
grid_col  <- "#E8E8E8"

#### 6a. Love plot — Pre-IPW ####
lp_pre <- love.plot(bal_pre,
                    threshold = 0.1, abs = TRUE, colors = col_pre,
                    sample.names = c("Unadjusted"),
                    title = "Covariate Balance — Pre-IPW",
                    var.order = "unadjusted", limits = c(0, 0.6),
                    stars = "std", line = FALSE) +
  labs(subtitle = sprintf("Included vs Excluded births — Bangladesh (eligible sample, n = %s)",
                          format(N_elig, big.mark = ",")),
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
  geom_vline(xintercept = 0.1, linetype = "dashed", color = col_thr, linewidth = 0.9) +
  geom_vline(xintercept = 0, linetype = "solid", color = "#ADB5BD", linewidth = 0.4)

print(lp_pre)

#### 6a-TIFF. Save Figure S2 — Pre-IPW love plot ####
ggsave(
  filename    = file.path(fig_dir, "Figure_S2_LovePlot_Pre_IPW_Bangladesh.tiff"),
  plot        = lp_pre,
  width       = 12, height = 8, units = "in",
  dpi         = 300,
  device      = "tiff",
  compression = "lzw",
  bg          = "white"
)
cat("Saved: Figure_S2_LovePlot_Pre_IPW_Bangladesh.tiff\n")

#### 7. IPW estimation ####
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

write.csv(as.data.frame(bal_post$Balance),
          file.path(out_dir, "bd_smd_post_ipw.csv"), row.names = TRUE)

#### 7a. Love plot — Pre vs Post IPW ####
lp_post <- love.plot(w_out, threshold = 0.1, abs = TRUE,
                     colors = c(col_pre, col_post),
                     sample.names = c("Unadjusted", "IPW"),
                     title = "Covariate Balance — Pre vs Post IPW",
                     var.order = "unadjusted", limits = c(0, 0.6),
                     stars = "std", line = FALSE) +
  labs(subtitle = sprintf("Bangladesh — birthweight selection bias (n = %s eligible)",
                          format(N_elig, big.mark = ",")),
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
  geom_vline(xintercept = 0.1, linetype = "dashed", color = col_thr, linewidth = 0.9) +
  geom_vline(xintercept = 0, linetype = "solid", color = "#ADB5BD", linewidth = 0.4)

print(lp_post)

#### 7a-TIFF. Save Figure S1 — Pre vs Post IPW love plot ####
ggsave(
  filename    = file.path(fig_dir, "Figure_S1_LovePlot_PrePost_IPW_Bangladesh.tiff"),
  plot        = lp_post,
  width       = 12, height = 8, units = "in",
  dpi         = 300,
  device      = "tiff",
  compression = "lzw",
  bg          = "white"
)
cat("Saved: Figure_S1_LovePlot_PrePost_IPW_Bangladesh.tiff\n")

#### 7b. Love plot — Pre-IPW with SMD stars ####
lp_pre_labels <- love.plot(bal_pre,
                           threshold = 0.1, abs = TRUE, colors = col_pre,
                           sample.names = c("Unadjusted"),
                           title = "Covariate Balance — Pre-IPW (Bangladesh)",
                           var.order = "unadjusted", limits = c(0, 0.6),
                           stars = "std", line = FALSE) +
  labs(subtitle = sprintf("Included vs Excluded births (n = %s eligible)",
                          format(N_elig, big.mark = ",")),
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
  geom_vline(xintercept = 0.1, linetype = "dashed", color = col_thr, linewidth = 0.9)

print(lp_pre_labels)

#### 8. IPW diagnostics ####
df_ipw$ipw <- w_out$weights

cat("\n\n==================== IPW WEIGHT DIAGNOSTICS ====================\n")
cat("\n=== IPW weight distribution ===\n")
print(summary(df_ipw$ipw))
print(round(quantile(df_ipw$ipw,
                     c(0,0.01,0.05,0.10,0.25,0.5,0.75,0.90,0.95,0.99,1)), 3))

#### 8a. IPW histogram ####
p_hist <- ggplot(df_ipw, aes(x = ipw)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean(df_ipw$ipw), linetype = "dashed", color = "red") +
  theme_minimal() +
  labs(title = "IPW weight distribution — Bangladesh",
       subtitle = paste0("N = ", nrow(df_ipw),
                         "  |  Mean = ", round(mean(df_ipw$ipw), 3),
                         "  |  Red dashed = mean"),
       x = "IPW weight", y = "Count")
print(p_hist)

#### 8a-TIFF. Save Figure S3 — IPW distribution ####
ggsave(
  filename    = file.path(fig_dir, "Figure_S3_IPW_Distribution_Bangladesh.tiff"),
  plot        = p_hist,
  width       = 10, height = 7, units = "in",
  dpi         = 300,
  device      = "tiff",
  compression = "lzw",
  bg          = "white"
)
cat("Saved: Figure_S3_IPW_Distribution_Bangladesh.tiff\n")

#### 9. ESS ####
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

#### 10. Truncation sensitivity ####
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

write.csv(ess_table,
          file.path(out_dir, "bd_truncation_sensitivity.csv"), row.names = FALSE)

df_ipw$ipw_t1  <- pmin(pmax(df_ipw$ipw, quantile(df_ipw$ipw, 0.01)),
                       quantile(df_ipw$ipw, 0.99))
df_ipw$ipw_t5  <- pmin(pmax(df_ipw$ipw, quantile(df_ipw$ipw, 0.05)),
                       quantile(df_ipw$ipw, 0.95))
df_ipw$ipw_t10 <- pmin(pmax(df_ipw$ipw, quantile(df_ipw$ipw, 0.10)),
                       quantile(df_ipw$ipw, 0.90))

#### 10a. IPW histogram 1% truncated ####
p_hist_t <- ggplot(df_ipw, aes(x = ipw_t1)) +
  geom_histogram(bins = 50, fill = "darkgreen", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean(df_ipw$ipw_t1), linetype = "dashed", color = "red") +
  theme_minimal() +
  labs(title = "IPW weights — 1% truncated",
       x = "IPW weight (1% trimmed)", y = "Count")
print(p_hist_t)

#### 10a-TIFF. Save Figure S4 — IPW 1% truncated ####
ggsave(
  filename    = file.path(fig_dir, "Figure_S4_IPW_Truncated_1pct_Bangladesh.tiff"),
  plot        = p_hist_t,
  width       = 10, height = 7, units = "in",
  dpi         = 300,
  device      = "tiff",
  compression = "lzw",
  bg          = "white"
)
cat("Saved: Figure_S4_IPW_Truncated_1pct_Bangladesh.tiff\n")

#### 11. Balance under each truncation ####
cat("\n=== Balance check under each truncation ===\n")
for (lbl in c("t1","t5","t10")) {
  df_tmp <- df_ipw
  df_tmp$WGT_tmp <- df_tmp$WGT * df_tmp[[paste0("ipw_", lbl)]]
  bal_t <- bal.tab(smd_formula, data = df_tmp, weights = "WGT_tmp",
                   method = "weighting", s.d.denom = "pooled")
  n_over_01 <- sum(abs(bal_t$Balance$Diff.Adj) > 0.1, na.rm = TRUE)
  cat(sprintf("  %s: %d covariates with |SMD| > 0.1\n", lbl, n_over_01))
}

#### 12. Combined weights + save ####
df_ipw$WGT_ipw     <- df_ipw$WGT * df_ipw$ipw
df_ipw$WGT_ipw_t1  <- df_ipw$WGT * df_ipw$ipw_t1
df_ipw$WGT_ipw_t5  <- df_ipw$WGT * df_ipw$ipw_t5
df_ipw$WGT_ipw_t10 <- df_ipw$WGT * df_ipw$ipw_t10

write_dta(df_ipw, file.path(in_dir, "Bangladesh_with_IPW.dta"))

#### 13. STYLED DOCX TABLES (flextable + officer) ####

#### 13a. Table S1 — Survey-weighted included vs excluded ####
ft_s1 <- flextable::flextable(s1_df) %>%
  flextable::set_header_labels(Characteristic = "Characteristic",
                               Included = "Included (weighted % or mean, SE)",
                               Excluded = "Excluded (weighted % or mean, SE)") %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 9.5, part = "all") %>%
  flextable::bold(part = "header") %>%
  flextable::align(align = "left",   j = 1, part = "all") %>%
  flextable::align(align = "center", j = 2:3, part = "all") %>%
  flextable::border_remove() %>%
  flextable::hline_top(border = officer::fp_border(color = "black", width = 1),
                       part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 0.5),
                          part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 1),
                          part = "body") %>%
  flextable::autofit() %>%
  flextable::set_table_properties(layout = "autofit")

doc_s1 <- officer::read_docx() %>%
  officer::body_add_par(
    sprintf("Table S1. Survey-weighted characteristics of eligible births with valid birthweight (included) versus missing birthweight (excluded) — Bangladesh DHS 2017-18 (n = %s eligible)",
            format(N_elig, big.mark = ",")),
    style = "heading 2") %>%
  flextable::body_add_flextable(ft_s1) %>%
  officer::body_add_par(
    paste0("Note. Values are DHS survey-weighted percentages (linearized SE) for binary/categorical ",
           "or weighted means (SE) for continuous predictors, estimated via the DHS complex survey ",
           "design (PSU v021, strata v022, weight v005/1,000,000, Taylor linearization). ",
           "Binary variables are shown as weighted % (SE); continuous predictors as mean (SE). ",
           "Province/division rows are descriptive and not entered into the IPW propensity model."),
    style = "Normal")

print(doc_s1, target = file.path(out_dir, "Table_S1_SurveyWeighted_Included_vs_Excluded_Bangladesh.docx"))
cat("Saved Table S1 (DOCX)\n")

#### 13b. Table S2 — Pre-IPW SMD ####
bal_pre_df <- as.data.frame(bal_pre$Balance)
bal_pre_df$Variable <- rownames(bal_pre_df)
bal_pre_df <- bal_pre_df[, c("Variable", "Type", "Diff.Un", "M.Threshold")]
bal_pre_df$Diff.Un <- round(bal_pre_df$Diff.Un, 3)

ft_s2 <- flextable::flextable(bal_pre_df) %>%
  flextable::set_header_labels(Variable = "Covariate",
                               Type = "Type",
                               Diff.Un = "Unadjusted difference",
                               M.Threshold = "Balance threshold") %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 9.5, part = "all") %>%
  flextable::bold(part = "header") %>%
  flextable::align(align = "left",   j = 1, part = "all") %>%
  flextable::align(align = "center", j = 2:4, part = "all") %>%
  flextable::border_remove() %>%
  flextable::hline_top(border = officer::fp_border(color = "black", width = 1),
                       part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 0.5),
                          part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 1),
                          part = "body") %>%
  flextable::autofit() %>%
  flextable::set_table_properties(layout = "autofit")

doc_s2 <- officer::read_docx() %>%
  officer::body_add_par(
    sprintf("Table S2. Pre-IPW standardized mean differences (and binary proportion differences) for birthweight availability — Bangladesh DHS 2017-18 (n = %s eligible)",
            format(N_elig, big.mark = ",")),
    style = "heading 2") %>%
  flextable::body_add_flextable(ft_s2) %>%
  officer::body_add_par(
    paste0("Note. Values are cobalt bal.tab unadjusted differences between included vs excluded ",
           "eligible births using DHS survey weights (v005/1,000,000). |Diff| > 0.10 indicates ",
           "imbalance (Balanced = |Diff| < 0.10; Not Balanced = |Diff| >= 0.10). ",
           "Variables dummy-expanded for categorical predictors. ",
           "Categorical: mat_age, mat_edu, wealth_cat_req, hh_division."),
    style = "Normal")

print(doc_s2, target = file.path(out_dir, "Table_S2_SMD_Pre_IPW_Bangladesh.docx"))
cat("Saved Table S2 (DOCX)\n")

#### 13c. Table S3 — Post-IPW SMD ####
bal_post_df <- as.data.frame(bal_post$Balance)
bal_post_df$Variable <- rownames(bal_post_df)
bal_post_df$Diff.Un <- round(bal_post_df$Diff.Un, 3)
bal_post_df$Diff.Adj <- round(bal_post_df$Diff.Adj, 3)
bal_post_df <- bal_post_df[, c("Variable", "Type", "Diff.Un", "Diff.Adj", "M.Threshold")]

ft_s3 <- flextable::flextable(bal_post_df) %>%
  flextable::set_header_labels(Variable = "Covariate",
                               Type = "Type",
                               Diff.Un = "Unadjusted difference",
                               Diff.Adj = "Adjusted difference",
                               M.Threshold = "Balance threshold") %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 9.5, part = "all") %>%
  flextable::bold(part = "header") %>%
  flextable::align(align = "left",   j = 1, part = "all") %>%
  flextable::align(align = "center", j = 2:5, part = "all") %>%
  flextable::border_remove() %>%
  flextable::hline_top(border = officer::fp_border(color = "black", width = 1),
                       part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 0.5),
                          part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 1),
                          part = "body") %>%
  flextable::autofit() %>%
  flextable::set_table_properties(layout = "autofit")

doc_s3 <- officer::read_docx() %>%
  officer::body_add_par(
    sprintf("Table S3. Post-IPW standardized mean differences (and binary proportion differences) — Bangladesh (n = %s eligible)",
            format(N_elig, big.mark = ",")),
    style = "heading 2") %>%
  flextable::body_add_flextable(ft_s3) %>%
  officer::body_add_par(
    paste0("Note. Values are cobalt bal.tab adjusted differences after inverse probability weighting ",
           "(ATE estimand, glm propensity model) — post-IPW balance diagnostics. ",
           "prop.score row = propensity score difference. |Diff.Adj| < 0.10 indicates balance achieved. ",
           "Ten modeled covariates (dummy-expanded) + propensity score are shown."),
    style = "Normal")

print(doc_s3, target = file.path(out_dir, "Table_S3_SMD_Post_IPW_Bangladesh.docx"))
cat("Saved Table S3 (DOCX)\n")

#### 13d. Table S4 — Truncation sensitivity ####
ft_s4 <- flextable::flextable(ess_table) %>%
  flextable::set_header_labels(Truncation = "Truncation level",
                               ESS = "Effective sample size",
                               ESS_N = "ESS / N",
                               Mean_w = "Mean weight",
                               Max_w = "Max weight") %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 9.5, part = "all") %>%
  flextable::bold(part = "header") %>%
  flextable::align(align = "left",   j = 1, part = "all") %>%
  flextable::align(align = "center", j = 2:5, part = "all") %>%
  flextable::border_remove() %>%
  flextable::hline_top(border = officer::fp_border(color = "black", width = 1),
                       part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 0.5),
                          part = "header") %>%
  flextable::hline_bottom(border = officer::fp_border(color = "black", width = 1),
                          part = "body") %>%
  flextable::autofit() %>%
  flextable::set_table_properties(layout = "autofit")

doc_s4 <- officer::read_docx() %>%
  officer::body_add_par(
    sprintf("Table S4. IPW weight truncation sensitivity: effective sample size (ESS) — Bangladesh (n = %s eligible)",
            format(N_elig, big.mark = ",")),
    style = "heading 2") %>%
  flextable::body_add_flextable(ft_s4) %>%
  officer::body_add_par(
    paste0("Note. Truncation trims IPW weights at the given percentile (1%, 5%, 10% at each tail). ",
           "ESS = (sum w)^2 / sum(w^2) — effective sample size after weighting. ",
           "ESS / N = proportion of original sample represented. ",
           "Higher ESS/N indicates more stable weighting; truncation increases ESS at the cost of ",
           "retaining residual imbalance (see balance diagnostics)."),
    style = "Normal")

print(doc_s4, target = file.path(out_dir, "Table_S4_IPW_Truncation_Sensitivity_Bangladesh.docx"))
cat("Saved Table S4 (DOCX)\n")

#### 14. Session info ####
cat("\n=== Session ===\n")
cat("R version:", R.version.string, "\n")
cat("Sample N:", nrow(df_ipw), "\n")
cat("N covariates:", length(covs_ipw), "\n")

cat("\nCSV outputs saved to:", out_dir, "\n")
cat("  bd_S1_surveyweighted_comparison.csv\n")
cat("  bd_smd_pre_ipw.csv\n")
cat("  bd_smd_post_ipw.csv\n")
cat("  bd_truncation_sensitivity.csv\n")

cat("\nDOCX tables saved to:", out_dir, "\n")
cat("  Table_S1_SurveyWeighted_Included_vs_Excluded_Bangladesh.docx\n")
cat("  Table_S2_SMD_Pre_IPW_Bangladesh.docx\n")
cat("  Table_S3_SMD_Post_IPW_Bangladesh.docx\n")
cat("  Table_S4_IPW_Truncation_Sensitivity_Bangladesh.docx\n")

cat("\nTIFF figures saved to:", fig_dir, "\n")
cat("  Figure_S1_LovePlot_PrePost_IPW_Bangladesh.tiff\n")
cat("  Figure_S2_LovePlot_Pre_IPW_Bangladesh.tiff\n")
cat("  Figure_S3_IPW_Distribution_Bangladesh.tiff\n")
cat("  Figure_S4_IPW_Truncated_1pct_Bangladesh.tiff\n")

cat("\nDTA saved to:", in_dir, "\n")
cat("  Bangladesh_with_IPW.dta\n")


