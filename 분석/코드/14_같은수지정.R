# 지수 0.5 미만과 같은 수의 구역을 다른 방법의 확률 순으로 지정했을 때 급감을 얼마나 담는가(계획에 없던 사후 비교). 결과: 같은수지정.csv
suppressPackageStartupMessages(library(data.table)); r <- function(f, T0) fread(sprintf("분석/결과/%s_%d.csv", f, T0), encoding = "UTF-8"); o <- list()
환경 <- new.env(); sys.source("분석/코드/02_공통.R", 환경); 지수값 <- function(T0) with(환경, index(Y(T0)))
for (T0 in 2013:2020) { C <- r("비교", T0); M <- r("모형_full", T0); K <- if (T0 >= 2018) r("기계학습", T0)
  for (w in c("5_10", "5_20", "10_20", "10_30")) { z <- C[[paste0("z", w)]]; if (is.null(z)) next; s <- C[[paste0("s지수", w)]]; ix <- 지수값(T0); stopifnot(cor(s, ix, method = "spearman") < -.999); m <- sum(ix < .5)
    p <- list(지수 = -ix, 제안 = M[[paste0("p", w)]], 확산 = C[[paste0("확산", w)]], 추세 = C[[paste0("s추세", w)]]); if (!is.null(K) && substr(w, 1, 2) == "5_") p$기계 <- K[[paste0("기계", w)]]
    for (k in names(p)) { t <- rank(-p[[k]], ties.method = "first") <= m; o[[length(o) + 1]] <- data.table(w, T0, k, 지정 = m, 적중 = mean(z[t]), 포착 = sum(z[t]) / sum(z), 전체 = mean(z)) } } }
o <- rbindlist(o); fwrite(o, "분석/결과/같은수지정.csv", bom = TRUE); f <- function(x) round(mean(x), 3)
print(o[, .(시점 = .N, 지정 = f(지정), 적중 = f(적중), 포착 = f(포착), 전체 = f(전체)), by = .(w, k)]); print(o[T0 >= 2018, .(적중 = f(적중), 포착 = f(포착)), by = .(w, k)])
