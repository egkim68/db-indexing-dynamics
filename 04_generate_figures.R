# 04_generate_figures.R
#
# Generates all 7 figures in the paper from the metric CSVs produced by
# 02_compute_metrics.py. Requires: readr, dplyr, ggplot2, gridExtra, tidyr

library(readr); library(dplyr); library(ggplot2); library(gridExtra); library(tidyr)

dir.create("figures", showWarnings = FALSE)

KCI_COL <- "#0072B2"; SJR_COL <- "#D55E00"; ACCENT <- "#0072B2"

med_theme <- theme_minimal(base_size = 14) + theme(
  axis.title = element_text(size = 20, color = "black"), axis.text = element_text(size = 17, color = "black"),
  legend.text = element_text(size = 16, color = "black"), legend.title = element_blank(),
  plot.title = element_text(size = 20, face = "bold", color = "black"), panel.grid = element_line(color = "grey85"))
small_med_theme <- theme_minimal(base_size = 14) + theme(
  axis.title = element_text(size = 19, color = "black"), axis.text = element_text(size = 16, color = "black"),
  plot.title = element_text(size = 20, face = "bold", color = "black"), panel.grid = element_line(color = "grey85"))
big_theme <- theme_minimal(base_size = 14) + theme(
  axis.title = element_text(size = 15, color = "black"), axis.text = element_text(size = 13, color = "black"),
  panel.grid = element_line(color = "grey85"))
huge_theme <- theme_minimal(base_size = 14) + theme(
  axis.title = element_text(size = 30, color = "black"), axis.text = element_text(size = 26, color = "black"),
  plot.title = element_text(size = 26, face = "bold", color = "black"), panel.grid = element_line(color = "grey85"))

jsi <- read_csv("final_jsi_2025.csv", show_col_types = FALSE)

# ---- Figure 1: raw counts ----
p_kci <- ggplot(jsi, aes(year, kci_n)) + geom_line(linewidth=0.9, color=KCI_COL) + geom_point(size=2.3, color=KCI_COL) + scale_y_log10() +
  labs(title = "(a) KCI journals (log scale)", x = "Year", y = "KCI journals") + med_theme
p_sjr <- ggplot(jsi, aes(year, sjr_n)) + geom_line(linewidth=0.9, color=SJR_COL) + geom_point(size=2.3, color=SJR_COL) + scale_y_log10() +
  labs(title = "(b) SJR journals (log scale)", x = "Year", y = "SJR journals") + med_theme
png("figures/figure1_counts.png", width = 1500, height = 1330, res = 170)
grid.arrange(p_kci, p_sjr, ncol = 1)
dev.off()

# ---- Figure 2: WJS lag-1 ----
wjs <- read_csv("final_wjs_both_2025.csv", show_col_types = FALSE)
wjs_long <- wjs %>% pivot_longer(c(wjs_kci, wjs_sjr), names_to="database", values_to="wjs") %>% mutate(database = ifelse(database=="wjs_kci","KCI","SJR"))
p_wjs <- ggplot(wjs_long, aes(year, wjs, color=database, shape=database)) + geom_line(linewidth=0.8) + geom_point(size=2.5) +
  scale_color_manual(values = c("KCI"=KCI_COL, "SJR"=SJR_COL)) + labs(x = "Year", y = "WJS(t, t+1)") + big_theme
ggsave("figures/figure2_wjs.png", p_wjs, width = 7.5, height = 5, dpi = 200)

# ---- Figure 3: decay curves ----
pw_kci <- read_csv("final_pairwise_kci_2025.csv", show_col_types = FALSE)
pw_sjr <- read_csv("final_pairwise_sjr_2025.csv", show_col_types = FALSE)
decay_data <- function(pw) { d <- pw %>% filter(year1 < year2) %>% mutate(gap = year2 - year1); d %>% group_by(gap) %>% summarise(jaccard = mean(jaccard)) }
g_kci <- decay_data(pw_kci) %>% mutate(database="KCI"); g_sjr <- decay_data(pw_sjr) %>% mutate(database="SJR")
fit_kci <- nls(jaccard ~ a*exp(-b*gap), data=g_kci, start=list(a=1,b=0.05))
fit_sjr <- nls(jaccard ~ a*exp(-b*gap), data=g_sjr, start=list(a=1,b=0.05))
pred_grid <- data.frame(gap=seq(1,17,0.1))
pred_all <- bind_rows(pred_grid %>% mutate(jaccard=predict(fit_kci,newdata=pred_grid), database="KCI"),
                       pred_grid %>% mutate(jaccard=predict(fit_sjr,newdata=pred_grid), database="SJR"))
p_decay <- ggplot() + geom_point(data=bind_rows(g_kci, g_sjr), aes(gap,jaccard,color=database), size=2.3) +
  geom_line(data=pred_all, aes(gap,jaccard,color=database), linewidth=0.9) +
  scale_color_manual(values = c("KCI"=KCI_COL, "SJR"=SJR_COL)) + labs(x="Year gap", y="Mean Jaccard similarity") + small_med_theme
ggsave("figures/figure3_decay.png", p_decay, width = 7, height = 4.7, dpi = 165)

# ---- Figure 4: triple heatmap (shared color scale) ----
pw_shared <- read_csv("final_pairwise_shared_2025.csv", show_col_types = FALSE)
shared_min <- min(pw_kci$jaccard, pw_sjr$jaccard, pw_shared$jaccard, na.rm = TRUE)
shared_max <- max(pw_kci$jaccard, pw_sjr$jaccard, pw_shared$jaccard, na.rm = TRUE)
mk_plot <- function(pw, title) {
  ggplot(pw, aes(factor(year1), factor(year2), fill=jaccard)) + geom_tile() +
    geom_vline(xintercept = which(2008:2025 == 2018)+0.5, color="white", linewidth=0.6) +
    geom_hline(yintercept = which(2008:2025 == 2018)+0.5, color="white", linewidth=0.6) +
    geom_vline(xintercept = which(2008:2025 == 2023)+0.5, color="white", linewidth=0.6, linetype="dashed") +
    geom_hline(yintercept = which(2008:2025 == 2023)+0.5, color="white", linewidth=0.6, linetype="dashed") +
    scale_fill_gradient(low="white", high="#08306B", name="Jaccard", limits=c(shared_min, shared_max)) +
    scale_x_discrete(breaks = as.character(seq(2008,2025,3))) + scale_y_discrete(breaks = as.character(seq(2008,2025,3))) +
    labs(title=title, x="Year", y="Year") + theme_minimal(base_size=13) +
    theme(axis.text.x=element_text(angle=90,vjust=0.5,size=17,color="black"), axis.text.y=element_text(size=17,color="black"),
          axis.title.x=element_text(size=22,color="black", margin=margin(t=10)), axis.title.y=element_text(size=22,color="black"),
          plot.title=element_text(size=22,face="bold",color="black"), plot.margin=margin(t=8,r=15,b=8,l=8))
}
png("figures/figure4_heatmaps.png", width = 2700, height = 1000, res = 150)
grid.arrange(mk_plot(pw_kci, "(a) KCI"), mk_plot(pw_sjr, "(b) SJR"), mk_plot(pw_shared, "(c) Co-indexed set"), ncol = 3)
dev.off()

# ---- Figure 5: JSI + DDYG ----
p_a <- ggplot(jsi, aes(year, jsi)) + geom_line(linewidth=1.0, color=ACCENT) + geom_point(size=2.8, color=ACCENT) +
  geom_smooth(method="lm", se=FALSE, linetype="dashed", color="black") + labs(title="(a) JSI, same-year", x="Year", y="JSI") + huge_theme
cj <- read_csv("final_cross_jsi_2025.csv", show_col_types = FALSE)
cj$gap <- cj$sjr_year - cj$kci_year
by_gap <- cj %>% group_by(gap) %>% summarise(mean_jsi=mean(jsi), n=n()) %>% filter(n>=3)
p_b <- ggplot(by_gap, aes(gap, mean_jsi)) + geom_line(linewidth=1.0, color=ACCENT) + geom_point(size=2.8, color=ACCENT) +
  geom_vline(xintercept=0, linetype="dashed", color="black") +
  labs(title="(b) Overlap by year gap (DDYG)", x="Year gap = SJR year \u2212 KCI year", y="Mean JSI") + huge_theme
png("figures/figure5_jsi_ddyg.png", width = 2700, height = 1080, res = 150)
grid.arrange(p_a, p_b, ncol = 2)
dev.off()

# ---- Figure 6: DDICR, both directions, shared scale ----
fwd <- read_csv("final_ddicr_2025.csv", show_col_types = FALSE)
rev <- read_csv("final_ddicr_reverse_2025.csv", show_col_types = FALSE)
y_max <- max(fwd$ddicr_kci_to_sjr, rev$ddicr_sjr_to_kci, na.rm = TRUE) * 1.05
p_fwd <- ggplot(fwd, aes(year, ddicr_kci_to_sjr)) + geom_line(linewidth=0.8, color=ACCENT) + geom_point(size=2.3, color=ACCENT) +
  geom_vline(xintercept=2019, linetype="dotted", color="black") + scale_x_continuous(breaks = seq(2008, 2024, 4)) +
  coord_cartesian(ylim = c(0, y_max)) + labs(title = "(a) KCI \u2192 SJR", x = "Year", y = "DDICR, 1-year") + small_med_theme
p_rev <- ggplot(rev, aes(year, ddicr_sjr_to_kci)) + geom_line(linewidth=0.8, color=ACCENT) + geom_point(size=2.3, color=ACCENT) +
  geom_vline(xintercept=2019, linetype="dotted", color="black") + scale_x_continuous(breaks = seq(2008, 2024, 4)) +
  coord_cartesian(ylim = c(0, y_max)) + labs(title = "(b) SJR \u2192 KCI", x = "Year", y = "DDICR, 1-year") + small_med_theme
png("figures/figure6_ddicr.png", width = 2200, height = 950, res = 165)
grid.arrange(p_fwd, p_rev, ncol = 2)
dev.off()

# ---- Figure 7: joint standardized anomaly score ----
ddicr <- fwd
delk <- read_csv("final_del_kci_2025.csv", show_col_types=FALSE)
dels <- read_csv("final_del_sjr_2025.csv", show_col_types=FALSE)
delsh <- read_csv("final_del_shared_2025.csv", show_col_types=FALSE)
anomaly_years <- 2009:2024
zfun <- function(df, col) { v <- df[[col]][match(anomaly_years, df$year)]; (v-mean(v,na.rm=T))/sd(v,na.rm=T) }
Z <- cbind(jsi=zfun(jsi,"jsi"), ddicr=zfun(ddicr,"ddicr_kci_to_sjr"), delk=zfun(delk,"del_kci"), dels=zfun(dels,"del_sjr"), delsh=zfun(delsh,"del_shared"))
Z[is.na(Z)] <- 0
anom_df <- data.frame(year=anomaly_years, anomaly_score=rowSums(abs(Z)))
p_anom <- ggplot(anom_df, aes(year, anomaly_score)) + geom_col(fill=ACCENT) +
  geom_hline(yintercept=mean(anom_df$anomaly_score), linetype="dashed", color="black") +
  scale_x_continuous(breaks = seq(2010, 2024, 5)) +
  labs(x="Year", y="Sum |z| across five metrics") + big_theme
ggsave("figures/figure7_anomaly.png", p_anom, width = 7.5, height = 5, dpi = 200)

cat("All 7 figures written to figures/\n")
