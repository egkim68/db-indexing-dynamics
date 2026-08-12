# 03_statistical_tests.R
#
# Reproduces every statistical test reported in the paper's Results section
# (5.1-5.8), from the metric CSVs produced by 02_compute_metrics.py.
#
# Requires: readr, dplyr

library(readr)
library(dplyr)

YEARS <- 2008:2025

# ---- 5.1 Raw counts: Mann-Kendall trend tests ----
jsi <- read_csv("final_jsi_2025.csv", show_col_types = FALSE)
cat("=== 5.1 Raw count trends ===\n")
print(cor.test(jsi$year, jsi$kci_n, method = "kendall"))
print(cor.test(jsi$year, jsi$sjr_n, method = "kendall"))

# ---- 5.2 WJS lag-1 trends ----
wjs <- read_csv("final_wjs_both_2025.csv", show_col_types = FALSE)
cat("\n=== 5.2 WJS(t, t+1) trends ===\n")
print(cor.test(wjs$year, wjs$wjs_kci, method = "kendall"))
print(cor.test(wjs$year, wjs$wjs_sjr, method = "kendall"))
print(t.test(wjs$wjs_kci, wjs$wjs_sjr, paired = TRUE))

# ---- 5.3 Exponential decay fit ----
decay_data <- function(pw) {
  pw %>% filter(year1 < year2) %>% mutate(gap = year2 - year1) %>%
    group_by(gap) %>% summarise(jaccard = mean(jaccard))
}
pw_kci <- read_csv("final_pairwise_kci_2025.csv", show_col_types = FALSE)
pw_sjr <- read_csv("final_pairwise_sjr_2025.csv", show_col_types = FALSE)
g_kci <- decay_data(pw_kci)
g_sjr <- decay_data(pw_sjr)

fit_kci <- nls(jaccard ~ a * exp(-b * gap), data = g_kci, start = list(a = 1, b = 0.05))
fit_sjr <- nls(jaccard ~ a * exp(-b * gap), data = g_sjr, start = list(a = 1, b = 0.05))
lin_kci <- lm(jaccard ~ gap, data = g_kci)
lin_sjr <- lm(jaccard ~ gap, data = g_sjr)
pow_kci <- lm(log(jaccard) ~ log(gap), data = g_kci)
pow_sjr <- lm(log(jaccard) ~ log(gap), data = g_sjr)

cat("\n=== 5.3 Decay model comparison ===\n")
cat("Exponential R2  KCI/SJR:", 1 - sum(residuals(fit_kci)^2) / sum((g_kci$jaccard - mean(g_kci$jaccard))^2),
    1 - sum(residuals(fit_sjr)^2) / sum((g_sjr$jaccard - mean(g_sjr$jaccard))^2), "\n")
cat("Linear R2       KCI/SJR:", summary(lin_kci)$r.squared, summary(lin_sjr)$r.squared, "\n")
cat("Power-law R2    KCI/SJR:", summary(pow_kci)$r.squared, summary(pow_sjr)$r.squared, "\n")
cat("Half-life (years) KCI/SJR:", log(2) / coef(fit_kci)["b"], log(2) / coef(fit_sjr)["b"], "\n")

# ---- 5.4 Gap-controlled regression (2018/2019 and 2023/2024 boundaries) ----
add_straddle <- function(pw) {
  pw %>% filter(year1 < year2) %>% mutate(
    gap = year2 - year1,
    straddle1819 = (year1 <= 2018 & year2 >= 2019),
    straddle2324 = (year1 <= 2023 & year2 >= 2024)
  )
}
cat("\n=== 5.4 Gap-controlled regression ===\n")
m_kci <- lm(jaccard ~ gap + straddle1819 + straddle2324, data = add_straddle(pw_kci))
m_sjr <- lm(jaccard ~ gap + straddle1819 + straddle2324, data = add_straddle(pw_sjr))
print(summary(m_kci)$coefficients)
print(summary(m_sjr)$coefficients)

# ---- 5.4 Five-year rolling windows ----
block_mean <- function(pw, y1, y2) {
  sub <- pw %>% filter(year1 >= y1, year1 <= y2, year2 >= y1, year2 <= y2, year1 != year2)
  mean(sub$jaccard)
}
pw_shared <- read_csv("final_pairwise_shared_2025.csv", show_col_types = FALSE)
starts <- 2008:2021
cat("\n=== 5.4 Rolling 5-year windows (mean pairwise similarity) ===\n")
for (name in c("kci", "sjr", "shared")) {
  pw <- switch(name, kci = pw_kci, sjr = pw_sjr, shared = pw_shared)
  vals <- sapply(starts, function(s) if (s + 4 <= 2025) block_mean(pw, s, s + 4) else NA)
  vals <- vals[!is.na(vals)]
  for (i in seq_along(vals)) {
    other <- vals[-i]
    z <- (vals[i] - mean(other)) / sd(other)
    cat(sprintf("%s %d-%d: %.4f (z=%.2f)\n", name, starts[i], starts[i] + 4, vals[i], z))
  }
}

# ---- 5.5 JSI trend and variance decomposition ----
cat("\n=== 5.5 JSI trend ===\n")
print(summary(lm(jsi ~ year, data = jsi))$r.squared)

cj <- read_csv("final_cross_jsi_2025.csv", show_col_types = FALSE)
cj$gap <- cj$sjr_year - cj$kci_year
kci_means <- ave(cj$jsi, cj$kci_year)
sjr_means <- ave(cj$jsi, cj$sjr_year)
ss_tot <- sum((cj$jsi - mean(cj$jsi))^2)
cat("Variance explained by KCI year:", sum((kci_means - mean(cj$jsi))^2) / ss_tot * 100, "%\n")
cat("Variance explained by SJR year:", sum((sjr_means - mean(cj$jsi))^2) / ss_tot * 100, "%\n")

# ---- 5.7 Delisting and DDLI trend tests ----
cat("\n=== 5.7 Delisting and DDLI trends ===\n")
delk <- read_csv("final_del_kci_2025.csv", show_col_types = FALSE)
dels <- read_csv("final_del_sjr_2025.csv", show_col_types = FALSE)
delsh <- read_csv("final_del_shared_2025.csv", show_col_types = FALSE)
print(cor.test(delk$year, delk$del_kci, method = "kendall"))
print(cor.test(dels$year, dels$del_sjr, method = "kendall"))
print(cor.test(delsh$year, delsh$del_shared, method = "kendall"))
for (n in c(2, 3, 5)) {
  dd <- read_csv(sprintf("final_ddli_%d_2025.csv", n), show_col_types = FALSE)
  r <- cor.test(dd$year, dd[[2]], method = "kendall")
  cat(sprintf("DDLI %d: tau=%.3f p=%.4f n=%d\n", n, r$estimate, r$p.value, nrow(dd)))
}

# ---- 5.8 Joint standardized anomaly score ----
cat("\n=== 5.8 Joint standardized anomaly score ===\n")
ddicr <- read_csv("final_ddicr_2025.csv", show_col_types = FALSE)
anomaly_years <- 2009:2024
zfun <- function(df, col) {
  v <- df[[col]][match(anomaly_years, df$year)]
  (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
}
Z <- cbind(
  jsi = zfun(jsi, "jsi"), ddicr = zfun(ddicr, "ddicr_kci_to_sjr"),
  delk = zfun(delk, "del_kci"), dels = zfun(dels, "del_sjr"), delsh = zfun(delsh, "del_shared")
)
Z[is.na(Z)] <- 0
anomaly_score <- rowSums(abs(Z))
top_year <- anomaly_years[which.max(anomaly_score)]
z_top <- (max(anomaly_score) - mean(anomaly_score[anomaly_years != top_year])) /
  sd(anomaly_score[anomaly_years != top_year])
cat("Most anomalous year:", top_year, " score:", max(anomaly_score),
    " mean of others:", mean(anomaly_score[anomaly_years != top_year]), " z:", z_top, "\n")
