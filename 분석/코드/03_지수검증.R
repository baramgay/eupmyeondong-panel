# 지수 검증과 분해. 결과: 분석/결과/지수_auc.csv, 지수_분해.csv, 지수_등급.csv
source("분석/코드/02_공통.R"); set.seed(20261225); od <- Sys.getenv("OUT_DIR", "분석/결과"); B <- as.integer(Sys.getenv("B", "1000"))
W <- replicate(B, tabulate(sample.int(S, S, TRUE), S))                                     # 시군구 통째 다시 뽑기 = 가중치 (S x B)
mig <- sapply(2:TY, function(t) 100 * (L[t, ] - L[t - 1, ] - nat(A[, t - 1, ], yrs[t])))                       # 해마다 이동성 증감(%), 실제 율과 실제 구조
na <- sapply(2:TY, function(t) 100 * nat(A[, t - 1, ], yrs[t]))
au <- list(); de <- list(); gd <- list(); wo <- list()
for (h in c(5, 10)) for (t in 1:(TY - h)) { G <- 100 * (L[t + h, ] - L[t, ]); nn <- rowSums(na[, t:(t + h - 1)]); mm <- rowSums(mig[, t:(t + h - 1)]); ix <- index(t); r0 <- nat(A[, t, ], max(y1, yrs[t] - 1))
  pr <- list(지수 = -ix, 자연증감률 = -r0, 사후자연증감 = -nn, 사후이동 = -mm, 고령화율 = share(A[, t, ], c(14:21, 35:42))); if (t > 5) pr$지난5년추세 <- -(L[t, ] - L[t - 5, ])
  fw <- colSums(A[21 + 5:8, t + h, ]) / colSums(A[21 + 5:8, t, ]); zw <- fw <= .7; for (k in names(pr)) wo[[length(wo) + 1]] <- data.table(h, origin = yrs[t], method = k, prev = mean(zw), auc = auc(pr[[k]], zw))
  for (gg in c("전체", "읍면", "동")) { u <- if (gg == "전체") rep(TRUE, n) else g == match(gg, c("읍면", "동"))
    de[[length(de) + 1]] <- data.table(h, origin = yrs[t], gg, 지수_자연 = cor(ix[u], nn[u], method = "s"), 지수_이동 = cor(ix[u], mm[u], method = "s"), 지수_증감 = cor(ix[u], G[u], method = "s"), v자연 = var(nn[u]) / var(G[u]), v이동 = var(mm[u]) / var(G[u]), v공분산 = 2 * cov(nn[u], mm[u]) / var(G[u]), sd자연 = sd(nn[u]), sd이동 = sd(mm[u]), 중앙G = median(G[u]))
    for (cu in CUT[[as.character(h)]]) { z <- G <= 100 * log(1 - cu); for (k in names(pr)) { b <- wauc(pr[[k]][u], z[u], sgg[u], W); ci <- quantile(b, c(.025, .975), na.rm = TRUE); au[[length(au) + 1]] <- data.table(h, cut = cu, origin = yrs[t], gg, method = k, prev = mean(z[u]), auc = auc(pr[[k]][u], z[u]), lo = ci[1], hi = ci[2]) }
      if (gg == "전체") for (e in list(c(0, .2), c(.2, .5), c(.5, 1), c(1, 1.5), c(1.5, Inf), c(0, .1), c(.1, .2), c(.2, .4), c(.4, .6), c(.6, 1), c(1, Inf))) { q <- ix >= e[1] & ix < e[2]; gd[[length(gd) + 1]] <- data.table(h, cut = cu, origin = yrs[t], 하한 = e[1], 상한 = e[2], n = sum(q), 급감 = sum(z[q])) } } } }
stopifnot(max(abs(sapply(1:5, function(j) wauc(-index(j), L[j + 5, ] - L[j, ] < log(.9), sgg, matrix(1, S, 1)) - auc(-index(j), L[j + 5, ] - L[j, ] < log(.9))))) < 1e-10)
fwrite(rbindlist(au), file.path(od, "지수_auc.csv"), bom = TRUE); fwrite(rbindlist(de), file.path(od, "지수_분해.csv"), bom = TRUE); fwrite(rbindlist(wo), file.path(od, "지수_여성.csv"), bom = TRUE); fwrite(rbindlist(gd), file.path(od, "지수_등급.csv"), bom = TRUE)
