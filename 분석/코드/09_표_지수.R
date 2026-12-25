# 원고에 쓰는 지수 검증 숫자. 03·08 결과만 읽어 분석/결과/표_지수.txt 에 씀
suppressPackageStartupMessages(library(data.table)); options(width = 200); od <- Sys.getenv("OUT_DIR", "분석/결과"); r <- function(f) fread(file.path(od, f), encoding = "UTF-8"); sink(file.path(od, "표_지수.txt"))
a <- r("지수_auc.csv"); f <- function(x) sprintf("%.3f (%.3f-%.3f)", mean(x), min(x), max(x))
cat("AUC 시작 시점 평균(최소-최대)\n"); print(dcast(a[, .(s = f(auc)), by = .(h, cut, gg, method)], h + cut + gg ~ method, value.var = "s"))
cat("\n시작 시점마다 급감 구역 비율·개수\n"); print(a[method == "지수", .(시점 = .N, 비율 = f(prev)), by = .(h, cut, gg)])
cat("\n지수 AUC 신뢰구간이 .5를 넘는 시점 수 / 아래인 수\n"); print(a[method == "지수", .(넘음 = sum(lo > .5), 아래 = sum(hi < .5), 모두 = .N), by = .(h, cut, gg)])
cat("\n시작 시점별 지수 AUC(전체)\n"); print(a[method == "지수" & gg == "전체", .(h, cut, origin, prev = round(prev, 3), auc = round(auc, 3), lo = round(lo, 3), hi = round(hi, 3))])
d <- r("지수_분해.csv"); cat("\n분해\n"); print(d[, lapply(.SD, function(x) round(mean(x), 3)), by = .(h, gg), .SDcols = 4:12]); print(d[, .(자연몫 = f(v자연), 상관 = f(지수_자연)), by = .(h, gg)])
w <- r("지수_여성.csv"); cat("\n여성 30% 넘게 감소\n"); print(w[, .(prev = f(prev), auc = f(auc)), by = .(h, method)])
g <- r("지수_등급.csv"); cat("\n등급별 급감 비율: 모든 시점 합\n"); print(g[, .(n = sum(n), 급감 = sum(급감), 비율 = round(sum(급감) / sum(n), 4)), by = .(h, cut, 하한, 상한)])
# 기준선 이하를 위험으로 보면: 민감도, 정밀도
s <- function(lo0, x) x[하한 >= 0 & 상한 <= lo0]
q <- g[상한 %in% c(.2, .5, 1, 1.5, Inf) & !(하한 == 0 & 상한 != .2) & !(하한 == .2 & 상한 != .5) & !(하한 == 1 & is.infinite(상한))]
k <- g[하한 == .5 & 상한 == 1 | 하한 == .2 & 상한 == .5 | 하한 == 0 & 상한 == .2 | 하한 == 1 & 상한 == 1.5 | 하한 == 1.5]
cat("\n0.5 미만을 위험으로 볼 때\n"); print(k[, .(지정비율 = sum(n[상한 <= .5]) / sum(n), 민감도 = sum(급감[상한 <= .5]) / sum(급감), 정밀도 = sum(급감[상한 <= .5]) / sum(n[상한 <= .5]), 기준율 = sum(급감) / sum(n)), by = .(h, cut)])
b <- r("한계.csv"); cat("\n정규 코풀라 기준 AUC와 실제\n"); print(b[, lapply(.SD, function(x) round(mean(x), 3)), by = .(h, cut, gg, 지표), .SDcols = c("rho", "rho0", "비율", "정규식", "실제")]); sink()
