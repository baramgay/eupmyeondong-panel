# (1) 구조만 보는 지표의 AUC 한계(정규 코풀라)와 실제 값 (2) 확률 점수의 보정·판별 분해(등위회귀). 결과: 한계.csv, 분해.csv. 07 뒤에 실행
source("분석/코드/02_공통.R"); od <- Sys.getenv("OUT_DIR", "분석/결과")
# (Y, X) 상관 rho, 비율 p 인 Y > k 를 X 로 가릴 때의 AUC. X | Y 가 정규이므로 1차원 적분 두 번 대신 격자 적분
LA <- function(rho, p, m = 400) { k <- qnorm(1 - p); u <- (1:m - .5) / m; y1 <- qnorm(1 - p + p * u); y0 <- qnorm((1 - p) * u); if (rho >= 1) return(1)
  x <- seq(-8, 8, .02); s <- sqrt(1 - rho^2); F0 <- rowMeans(outer(x, y0, function(a, b) pnorm((a - rho * b) / s))); F1 <- rowMeans(outer(x, y1, function(a, b) pnorm((a - rho * b) / s))); sum((F0[-1] + F0[-length(F0)]) / 2 * diff(F1)) }
stopifnot(abs(LA(.4, .5, 1000) - (.5 + 2 / pi * asin(.4 / sqrt(2)))) < 1e-3, abs(LA(0, .1, 500) - .5) < 1e-4, LA(.2, .1, 500) < LA(.5, .1, 500))
na <- sapply(2:TY, function(t) 100 * nat(A[, t - 1, ], yrs[t])); o <- list()
ns <- function(x) qnorm((rank(x) - .5) / length(x))   # AUC는 단조변환에 불변이므로 정규점수의 상관을 씀. rho0 는 원래 단위의 상관
for (h in c(5, 10)) for (t in 1:(TY - h)) { G <- 100 * (L[t + h, ] - L[t, ]); nn <- rowSums(na[, t:(t + h - 1)]); ix <- index(t)
  for (gg in c("전체", "읍면", "동")) { u <- if (gg == "전체") rep(TRUE, n) else g == match(gg, c("읍면", "동"))
    sh <- t(A[, t, u] ) / N[t, u]; r2 <- c(summary(lm(ns(G[u]) ~ sh[, -1]))$adj.r.squared, summary(lm(G[u] ~ sh[, -1]))$adj.r.squared)                                     # 41개 성·연령 비중 전부로 설명되는 몫
    for (cu in CUT[[as.character(h)]]) { z <- G[u] <= 100 * log(1 - cu); p <- mean(z); r <- c(지수 = cor(ns(ix[u]), ns(G[u])), 사후자연증감 = cor(ns(nn[u]), ns(G[u])), 연령전체 = sqrt(max(r2[1], 0))); r0 <- c(cor(ix[u], G[u]), cor(nn[u], G[u]), sqrt(max(r2[2], 0)))
      o[[length(o) + 1]] <- data.table(h, cut = cu, origin = yrs[t], gg, 지표 = names(r), rho = r, rho0 = r0, 비율 = p, 정규식 = sapply(r, LA, p = p), 실제 = c(auc(-ix[u], z), auc(-nn[u], z), NA)) } } }
fwrite(rbindlist(o), file.path(od, "한계.csv"), bom = TRUE)
# Brier = 보정 손실 - 판별 이득 + 불확실성 (등위회귀로 다시 맞춘 확률 기준)
co <- function(p, z) { f <- isoreg(p, z); q <- numeric(length(z)); ord <- if (is.null(f$ord)) seq_along(z) else f$ord; q[ord] <- f$yf; q <- ave(q, p); b <- mean(z); c(brier = mean((p - z)^2), 보정손실 = mean((p - z)^2) - mean((q - z)^2), 판별이득 = mean((b - z)^2) - mean((q - z)^2), 불확실성 = b * (1 - b)) }
{ x <- c(.1, .1, .8, .9); e <- co(x, c(0, 1, 1, 1)); stopifnot(abs(e[1] - (e[2] - e[3] + e[4])) < 1e-12) }
o <- list(); rd <- function(f) { f <- file.path(od, f); if (file.exists(f)) fread(f, encoding = "UTF-8") }
for (T0 in 2013:2020) { C <- rd(sprintf("비교_%d.csv", T0)); K <- rd(sprintf("기계학습_%d.csv", T0)); X <- rd(sprintf("추가_%d.csv", T0)); K2 <- rd(sprintf("기계학습짧은_%d.csv", T0)); M <- rd(sprintf("모형_full_%d.csv", T0))
  for (h in c(5, 10)) for (cu in CUT[[as.character(h)]]) { w <- paste0(h, "_", 100 * cu); z <- C[[paste0("z", w)]]; if (is.null(z)) next
    pr <- lapply(setNames(nm = c("기준율", "지수", "무리확산", "확산", "코호트", "가법")), function(k) C[[paste0(k, w)]]); for (k in c("축소확산", "연령", "추세")) pr[[k]] <- X[[paste0(k, w)]]; if (h == 5) { pr$기계 <- K[[paste0("기계", w)]]; pr$기계짧은 <- K2[[paste0("기계짧은", w)]] }; pr$제안 <- M[[paste0("p", w)]]; pr <- pr[!sapply(pr, is.null)]
    for (k in names(pr)) o[[length(o) + 1]] <- data.table(h, cut = cu, T0, method = k, t(co(pr[[k]], z))) } }
fwrite(rbindlist(o), file.path(od, "분해.csv"), bom = TRUE); cat("끝\n")
