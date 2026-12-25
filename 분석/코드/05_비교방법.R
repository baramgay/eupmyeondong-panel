# 비교 방법(확산 근사, 기준율, 지수, 코호트법, 일반화가법)과 기계학습 입력값. 결과: 비교_<연도>.csv, 특징.csv
source("분석/코드/02_공통.R"); suppressPackageStartupMessages(library(mgcv)); od <- Sys.getenv("OUT_DIR", "분석/결과"); set.seed(1)
feat <- function(t) { f <- covs(t); a <- A[, t, ]; f[, `:=`(idx = log(index(t)), nat = 100 * nat(a, max(y1, yrs[t] - 1)), mid = share(a, c(11:13, 32:34)), g = factor(g), sido = factor(info$sido), sgg = factor(sgg), t = t, i = 1:n)]
  if (t > 5) { m <- diff(L[(f$t[1] - 5):f$t[1], ]); hh <- proj(f$t[1])$lg5; f[, `:=`(tr = colMeans(m), tr1 = m[5, ], vol = log(.005 + apply(abs(m), 2, mean)), hp = hh, nb = as.numeric(rowsum(colMeans(m), sgg) / tabulate(sgg))[sgg])] }; f }
FT <- lapply(1:TY, feat); gr <- function(s, h) L[s + h, ] - L[s, ]
fwrite(rbindlist(lapply(6:TY, function(t) cbind(FT[[t]], T0 = yrs[t], g5 = if (t + 5 <= TY) gr(t, 5) else NA))), file.path(od, "특징.csv"))
for (T0 in 2013:2020) { t0 <- Y(T0); O <- data.table(uid = info$uid); r <- diff(L[1:t0, ]); m <- nrow(r); mu <- colMeans(r); s2 <- apply(r, 2, var); pm <- tapply(mu[row(t(r))], g[row(t(r))], mean); ps <- tapply(as.vector(t(r)), rep(g, m), var)
  for (h in c(5, 10)) if (T0 + h <= max(yrs)) { G <- gr(t0, h); se <- sqrt(s2 * (h + h^2 / m)); dq <- outer(se, qt((1:200 - .5) / 200, m - 1)) + h * mu; O[, paste0("crps_확산", h) := 100 * sapply(1:n, function(i) crps(dq[i, ], G[i]))]
    q <- function(u) h * mu + se * qt(u, m - 1); O[, paste0("cov80_확산", h) := as.integer(G > q(.1) & G < q(.9))]; O[, paste0("cov95_확산", h) := as.integer(G > q(.025) & G < q(.975))]
    ho <- if (t0 - h >= 1) 1:(t0 - h) else NULL; if (length(ho)) { e <- unlist(lapply(ho, function(s) gr(s, h))); eg <- rep(g, length(ho)); qq <- lapply(1:2, function(j) quantile(e[eg == j], (1:200 - .5) / 200)); O[, paste0("crps_기준율", h) := 100 * sapply(1:n, function(i) crps(qq[[g[i]]], G[i]))] }
    for (cu in c(.1, .2, .3)) { cc <- log(1 - cu); z <- G <= cc; w <- paste0(h, "_", 100 * cu); O[, paste0("z", w) := as.integer(z)]
      O[, paste0("확산", w) := pt((cc - h * mu) / se, m - 1)]; O[, paste0("무리확산", w) := pnorm((cc - h * pm[g]) / sqrt(h * ps[g]))]; O[, paste0("s지수", w) := -FT[[t0]]$idx]; O[, paste0("s추세", w) := -FT[[t0]]$tr]; if (h == 5) O[, paste0("s코호트", w) := -FT[[t0]]$hp]
      if (length(ho) && cu < .3) { TRN <- rbindlist(lapply(ho, function(s) cbind(FT[[s]][, .(idx, g)], z = gr(s, h) <= cc))); O[, paste0("기준율", w) := tapply(TRN$z, TRN$g, mean)[g]]
        O[, paste0("지수", w) := as.numeric(predict(gam(z ~ g + s(idx, by = g, k = 5), binomial, TRN, method = "REML"), FT[[t0]], type = "response"))] }
      if (h == 5 && t0 - 5 >= 6 && cu < .3) { TRN <- rbindlist(lapply(6:(t0 - 5), function(s) cbind(FT[[s]], z = gr(s, 5) <= cc)))
        O[, paste0("코호트", w) := as.numeric(predict(gam(z ~ g + s(hp, by = g, k = 5), binomial, TRN, method = "REML"), FT[[t0]], type = "response"))]
        O[, paste0("가법", w) := as.numeric(predict(bam(z ~ g + eup + s(idx) + s(old) + s(kid) + s(yng) + s(mid) + s(size) + s(tr) + s(tr1) + s(vol) + s(hp) + s(sgg, bs = "re"), binomial, TRN, discrete = TRUE), FT[[t0]], type = "response"))] } } }
  fwrite(O, file.path(od, sprintf("비교_%d.csv", T0)), bom = TRUE) }
