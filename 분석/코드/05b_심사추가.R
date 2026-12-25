# 원고를 검토한 뒤에 더한 비교 방법(2026-12-26): 추세(지난 5년 증감을 매끄러운 함수로), 연령(성·연령 비중 41개만, 능형), 축소확산(구역 평균을 집단 평균 쪽으로 줄임).
# 결과: 추가_<연도>.csv(확률, 축소확산의 구간·CRPS), 특징짧은.csv(06b의 입력, 지난 2년 추세)
source("분석/코드/02_공통.R"); suppressPackageStartupMessages(library(mgcv)); od <- "분석/결과"; Gr <- function(s, h) L[s + h, ] - L[s, ]
SH <- function(t) (t(A[, t, ]) / N[t, ])[, -1]; tr5 <- function(t) (L[t, ] - L[t - 5, ]) / 5
rid <- function(x, z, x1) { m <- colMeans(x); s <- pmax(apply(x, 2, sd), 1e-6); X <- scale(x, m, s); f <- gam(z ~ X, family = binomial, paraPen = list(X = list(diag(ncol(x)))), method = "REML"); as.numeric(predict(f, list(X = scale(x1, m, s)), type = "response")) }
for (T0 in 2013:2020) { t0 <- Y(T0); O <- data.table(uid = info$uid); r <- diff(L[1:t0, ]); m <- nrow(r); mu <- colMeans(r); th <- se1 <- s2 <- numeric(n)
  for (j in 1:2) { u <- g == j; v <- sum(sweep(r[, u], 2, mu[u])^2) / ((m - 1) * sum(u)); a <- max(var(mu[u]) - v / m, 0); b <- a / (a + v / m); th[u] <- mean(mu[u]) + b * (mu[u] - mean(mu[u])); se1[u] <- b * v / m; s2[u] <- v }   # 경험적 베이즈: 집단 안 공통 분산 v, 구역 평균의 분산 a
  for (h in c(5, 10)) if (T0 + h <= max(yrs)) { G <- Gr(t0, h); se <- sqrt(h * s2 + h^2 * se1); q <- function(p) h * th + se * qnorm(p); U <- sapply((1:200 - .5) / 200, q)
    O[, paste0("crps_축소확산", h) := 100 * sapply(1:n, function(i) crps(U[i, ], G[i]))]; O[, paste0("cov80_축소확산", h) := as.integer(G > q(.1) & G < q(.9))]; O[, paste0("cov95_축소확산", h) := as.integer(G > q(.025) & G < q(.975))]
    for (cu in CUT[[as.character(h)]]) { cc <- log(1 - cu); w <- paste0(h, "_", 100 * cu); O[, paste0("축소확산", w) := pnorm((cc - h * th) / se)]
      if (h == 5) { ho <- 1:(t0 - 5); e <- numeric(n); for (j in 1:2) { u <- g == j; e[u] <- rid(do.call(rbind, lapply(ho, function(s) SH(s)[u, ])), as.integer(unlist(lapply(ho, function(s) Gr(s, 5)[u] <= cc))), SH(t0)[u, ]) }; O[, paste0("연령", w) := e]
        if (t0 >= 11) { D <- rbindlist(lapply(6:(t0 - 5), function(s) data.table(z = Gr(s, 5) <= cc, tr = tr5(s), g = factor(g)))); O[, paste0("추세", w) := as.numeric(predict(gam(z ~ g + s(tr, by = g, k = 5), binomial, D, method = "REML"), data.table(tr = tr5(t0), g = factor(g)), type = "response"))] } } } }
  stopifnot(!anyNA(O)); fwrite(O, file.path(od, sprintf("추가_%d.csv", T0)), bom = TRUE); cat(T0, "") }
fwrite(rbindlist(lapply(3:TY, function(t) { m <- diff(L[(t - 2):t, ]); f <- covs(t); a <- A[, t, ]; cbind(f, idx = log(index(t)), nat = 100 * nat(a, max(y1, yrs[t] - 1)), mid = share(a, c(11:13, 32:34)), g = g, sgg = sgg, i = 1:n, tr = colMeans(m), tr1 = m[2, ], vol = log(.005 + colMeans(abs(m))), nb = as.numeric(rowsum(colMeans(m), sgg) / tabulate(sgg))[sgg], T0 = yrs[t], g5 = if (t + 5 <= TY) Gr(t, 5) else NA) })), file.path(od, "특징짧은.csv"))
