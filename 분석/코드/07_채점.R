# 채점: 모든 방법을 같은 시작 연도·같은 지역에서 견줌. "07_채점.R <연도>"를 연도마다 따로(동시에) 돌린 뒤 인수 없이 한 번 돌려 합침. 결과: 점수.csv, 점수차.csv, 보정.csv
source("분석/코드/02_공통.R"); set.seed(20261225); od <- Sys.getenv("OUT_DIR", "분석/결과"); B <- as.integer(Sys.getenv("B", "1000"))
W <- cbind(1, replicate(B, tabulate(sample.int(S, S, TRUE), S))); rd <- function(f) { f <- file.path(od, f); if (!file.exists(f)) return(NULL); x <- fread(f, encoding = "UTF-8", integer64 = "character"); if ("uid" %in% names(x)) stopifnot(identical(as.character(x$uid), info$uid)) else stopifnot(x$i == 1:n); x }
va <- unique(sub("모형_(.*)_\\d{4}\\.csv", "\\1", list.files(od, "^모형_.*csv$"))); fb <- P[, .(f = any(flag_boundary != 0 & !is.na(flag_boundary) & flag_boundary != "")), by = uid]$f
bs <- function(v, u) { a <- colSums(W * rowsum(v * u, sgg)[, 1]); a / colSums(W * rowsum(as.numeric(u), sgg)[, 1]) }   # 가중 평균, 첫 열 = 원자료
ep <- 1 / 2000; ls_ <- function(p, z) { p <- pmin(pmax(p, ep), 1 - ep); -(z * log(p) + (1 - z) * log(1 - p)) }           # 모의 표본 수로 0이 나온 확률은 1/2000로 막음
ci <- function(b) { q <- quantile(b[-1], c(.025, .975), na.rm = TRUE); list(est = b[1], lo = q[[1]], hi = q[[2]]) }
one1 <- fread("분석/자료/uid_구성.csv", encoding = "UTF-8", colClasses = "character")[!grepl("출장", 이름), .(m = uniqueN(원코드)), by = uid]; one1 <- one1[match(info$uid, uid), m] == 1; stopifnot(sum(one1) == 2504)   # 18년 내내 읍면동 하나인 구역(출장소와 "출장○○지소"는 세지 않음)
KEEP <- list(); cal <- list(); a1 <- commandArgs(TRUE)
if (length(a1)) {
T0 <- as.integer(a1[1]); { C <- rd(sprintf("비교_%d.csv", T0)); K <- rd(sprintf("기계학습_%d.csv", T0)); X <- rd(sprintf("추가_%d.csv", T0)); K2 <- rd(sprintf("기계학습짧은_%d.csv", T0)); M <- setNames(lapply(va, function(v) rd(sprintf("모형_%s_%d.csv", v, T0))), va); M <- M[!sapply(M, is.null)]
  sub <- list(전체 = rep(TRUE, n), 읍면 = g == 1, 동 = g == 2, 경계제외 = !fb, 안묶임 = one1, 천명이상 = N[Y(T0), ] >= 1000)
  for (h in c(5, 10)) if (T0 + h <= max(yrs)) { for (cu in CUT[[as.character(h)]]) { w <- paste0(h, "_", 100 * cu); z <- C[[paste0("z", w)]]
      pr <- list(); for (k in c("기준율", "지수", "무리확산", "확산", "코호트", "가법")) pr[[k]] <- C[[paste0(k, w)]]; for (k in c("축소확산", "연령", "추세")) pr[[k]] <- X[[paste0(k, w)]]; if (h == 5) { pr$기계 <- K[[paste0("기계5_", 100 * cu)]]; pr$기계짧은 <- K2[[paste0("기계짧은5_", 100 * cu)]] }; for (v in names(M)) pr[[paste0("제안:", v)]] <- M[[v]][[paste0("p", w)]]
      rk <- c(pr[setdiff(names(pr), c("기준율", "무리확산"))], list(지수순위 = C[[paste0("s지수", w)]], 추세순위 = C[[paste0("s추세", w)]], 코호트순위 = C[[paste0("s코호트", w)]])); rk <- rk[!sapply(rk, is.null)]
      for (u in names(sub)) { U <- sub[[u]]; if (sum(z[U]) < 5) next
        for (k in names(pr)) for (m in c("brier", "log")) { b <- bs(if (m == "brier") (pr[[k]] - z)^2 else ls_(pr[[k]], z), U); KEEP[[paste(h, cu, u, m, k, T0, sep = "|")]] <- b }
        for (k in names(rk)) KEEP[[paste(h, cu, u, "auc", k, T0, sep = "|")]] <- wauc(rk[[k]][U], z[U] == 1, sgg[U], W)
        KEEP[[paste(h, cu, u, "비율", "실제", T0, sep = "|")]] <- bs(z, U); for (k in names(pr)) KEEP[[paste(h, cu, u, "비율", k, T0, sep = "|")]] <- bs(pr[[k]], U) }
      for (k in names(pr)) cal[[length(cal) + 1]] <- data.table(h, cut = cu, T0, method = k, bin = cut(pr[[k]], c(-1, .01, .02, .05, .1, .2, .3, .5, .7, 1), labels = FALSE), p = pr[[k]], z)[, .(n = .N, p = mean(p), z = sum(z)), by = .(h, cut, T0, method, bin)]
      if ("full" %in% names(M)) { a <- M$full; za <- as.integer(apply(N[Y(T0) + 1:h, ], 2, min) <= (1 - cu) * N[Y(T0), ] + 1e-6); pa <- a[[paste0("any", w)]]; for (u in names(sub)[1:3]) { U <- sub[[u]]; KEEP[[paste(h, cu, u, "brier", "제안:기간중", T0, sep = "|")]] <- bs((pa - za)^2, U); KEEP[[paste(h, cu, u, "비율", "제안:기간중", T0, sep = "|")]] <- bs(pa, U); KEEP[[paste(h, cu, u, "비율", "실제:기간중", T0, sep = "|")]] <- bs(za, U) } } }
    cr <- list(기준율 = C[[paste0("crps_기준율", h)]], 확산 = C[[paste0("crps_확산", h)]], 축소확산 = X[[paste0("crps_축소확산", h)]]); cv <- list(확산 = list(C[[paste0("cov80_확산", h)]], C[[paste0("cov95_확산", h)]]), 축소확산 = list(X[[paste0("cov80_축소확산", h)]], X[[paste0("cov95_축소확산", h)]]))
    for (v in names(M)) { a <- M[[v]]; o <- a[[paste0("obs", h)]]; cr[[paste0("제안:", v)]] <- a[[paste0("crps", h)]]; cv[[paste0("제안:", v)]] <- list(o > a[[paste0("q10_", h)]] & o < a[[paste0("q90_", h)]], o > a[[paste0("q025_", h)]] & o < a[[paste0("q975_", h)]]) }
    for (u in names(sub)) { for (k in names(cr)) if (!is.null(cr[[k]])) KEEP[[paste(h, 0, u, "crps", k, T0, sep = "|")]] <- bs(cr[[k]], sub[[u]]); for (k in names(cv)) for (q in 1:2) KEEP[[paste(h, 0, u, c("cov80", "cov95")[q], k, T0, sep = "|")]] <- bs(as.numeric(cv[[k]][[q]]), sub[[u]]) } } }
saveRDS(list(KEEP, cal), file.path(od, sprintf("채점_%d.rds", T0))); cat(T0, length(KEEP), "항목\n"); quit(save = "no") }
for (T0 in 2013:2020) { q <- readRDS(file.path(od, sprintf("채점_%d.rds", T0))); KEEP <- c(KEEP, q[[1]]); cal <- c(cal, q[[2]]) }
ky <- as.data.table(tstrsplit(names(KEEP), "|", fixed = TRUE)); setnames(ky, c("h", "cut", "sub", "metric", "method", "T0")); ky[, id := .I]
one <- cbind(ky, rbindlist(lapply(KEEP, ci)))
# 시작 연도 평균: 견주는 방법이 모두 있는 연도끼리만(묶음 = 공통 연도)
av <- function(id) rowMeans(sapply(id, function(i) KEEP[[i]])); sets <- list(전기간 = 2013:2020, 학습방법기간 = 2018:2020, 십년 = 2013:2015)
mn <- list(); df <- list(); for (s in names(sets)) { q <- ky[as.integer(T0) %in% sets[[s]] & (h == "10") == (s == "십년")]; q[, k := .N, by = .(h, cut, sub, metric, method)]; q <- q[k == length(sets[[s]])]
  mm <- q[, .(ids = list(id)), by = .(h, cut, sub, metric, method)]; BB <- lapply(mm$ids, av); mn[[s]] <- cbind(set = s, mm[, -"ids"], rbindlist(lapply(BB, ci)))
  r <- mm[, .(i = .I, h, cut, sub, metric, method)]; r0 <- r[method == "제안:full", .(h, cut, sub, metric, j = i)]; r <- merge(r[method != "제안:full" & metric != "비율"], r0, by = c("h", "cut", "sub", "metric"))
  if (nrow(r)) df[[s]] <- cbind(set = s, r[, .(h, cut, sub, metric, method)], rbindlist(Map(function(i, j) ci(BB[[j]] - BB[[i]]), r$i, r$j))) }
fwrite(rbind(cbind(set = "연도별", one[, .(h, cut, sub, metric, method, T0, est, lo, hi)]), cbind(rbindlist(mn), T0 = "평균"), use.names = TRUE), file.path(od, "점수.csv"), bom = TRUE)
fwrite(rbindlist(df), file.path(od, "점수차.csv"), bom = TRUE); fwrite(rbindlist(cal), file.path(od, "보정.csv"), bom = TRUE)
stopifnot(all(sapply(KEEP, length) == B + 1)); cat("채점 끝:", length(KEEP), "항목\n")
