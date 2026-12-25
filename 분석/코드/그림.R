# 논문 그림(영문). 사용: Rscript 분석/코드/그림.R [1 2 3 중 그릴 것]. 결과: 원고/fig*.pdf
suppressPackageStartupMessages({library(ggplot2); library(data.table)}); a <- commandArgs(TRUE); if (!length(a)) a <- c("1", "2", "3")
r <- function(f) fread(file.path("분석/결과", f), encoding = "UTF-8"); windowsFonts(M = windowsFont("Arial")); C3 <- c("#257de0", "#f47230", "#00b894")
th <- theme_minimal(base_family = "M", base_size = 9) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = .3), strip.text = element_text(hjust = 0, colour = "#191919", size = 9), legend.position = "top", legend.margin = margin(0, 0, -6, 0), text = element_text(colour = "#191919"), axis.text = element_text(colour = "#666666"))
sv <- function(n, G, h) { ggsave(sprintf("원고/fig%s.pdf", n), G, width = 6.3, height = h, device = cairo_pdf); ggsave(sprintf("분석/시험/fig%s.png", n), G, width = 6.3, height = h, dpi = 130) }
ty <- c(전체 = "All areas", 동 = "Urban (dong)", 읍면 = "Rural (eup/myeon)")
if ("1" %in% a) {
  A <- r("지수_auc.csv")[method == "지수"]; A[, g := factor(ty[gg], ty)]; A[, p := factor(sprintf("%d-year fall of %d%% or more", h, round(100 * cut)), c("5-year fall of 10% or more", "5-year fall of 20% or more", "10-year fall of 20% or more", "10-year fall of 30% or more"))]
  G1 <- ggplot(A, aes(origin, auc, colour = g, shape = g)) + geom_hline(yintercept = .5, linewidth = .4, colour = "#666666", linetype = 2) + geom_linerange(aes(ymin = lo, ymax = hi), position = position_dodge(.6), linewidth = .45, alpha = .7) + geom_point(position = position_dodge(.6), size = 1.7) +
    facet_wrap(~p, ncol = 2, scales = "free_x") + scale_colour_manual(NULL, values = C3) + scale_shape_manual(NULL, values = c(16, 17, 15)) + scale_x_continuous(breaks = seq(2008, 2020, 2)) + scale_y_continuous(limits = c(0, 1)) + labs(x = "Forecast origin (end of year)", y = "AUC of the extinction index") + th
  sv(1, G1, 4.6) }
if ("2" %in% a) {
  B <- r("보정.csv"); print(names(B)); m <- c(지수 = "Index (smooth)", 축소확산 = "Shrunken diffusion", "제안:full" = "Proposed"); B <- B[method %in% names(m) & h == 5 & cut == .1, .(n = sum(n), p = sum(n * p) / sum(n), z = sum(z) / sum(n)), by = .(method, bin, o = ifelse(T0 >= 2018, "Origins 2018-2020", "Origins 2013-2017"))]; B[, g := factor(m[method], m)]
  G2 <- ggplot(B, aes(p, z)) + geom_abline(linetype = 2, colour = "#666666", linewidth = .4) + geom_line(colour = C3[1], linewidth = .6) + geom_point(aes(size = n), colour = C3[1]) + facet_grid(o ~ g) + scale_size_area("Areas x origins", max_size = 4.5) + coord_equal(xlim = c(0, 1), ylim = c(0, 1)) + labs(x = "Forecast probability", y = "Observed share") + th
  sv(2, G2, 4.4) }
if ("3" %in% a) {
  V <- r("전국비율.csv")[va %in% c("full", "noC") & ((h == 5 & cut == .1) | (h == 10 & cut == .2))]; setnames(V, c("2.5%", "97.5%", "50%"), c("lo", "hi", "md")); V[, g := factor(c(full = "With common shocks", noC = "Without common shocks")[va], c("With common shocks", "Without common shocks"))]; V[, p := factor(sprintf("%d-year, %d%% or more", h, round(100 * cut)), c("5-year, 10% or more", "10-year, 20% or more"))]
  G3 <- ggplot(V, aes(T0)) + geom_linerange(aes(ymin = lo, ymax = hi, colour = g), position = position_dodge(.5), linewidth = 1.4) + geom_point(aes(y = obs, shape = "Observed"), size = 2, colour = "#191919") + facet_grid(~p, scales = "free_x", space = "free_x") + scale_colour_manual(NULL, values = C3) + scale_shape_manual(NULL, values = 18) + scale_x_continuous(breaks = 2013:2020) + expand_limits(y = 0) + labs(x = "Forecast origin (end of year)", y = "National share of falling areas") + th
  sv(3, G3, 2.9) }
