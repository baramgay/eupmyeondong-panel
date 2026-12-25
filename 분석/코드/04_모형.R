# 제안 모형 한 벌: Rscript 04_모형.R <시작 연도> <변형>. 결과: 모형_<변형>_<연도>.csv (지역별), 모형요약_....rds
a <- commandArgs(TRUE); T0 <- as.integer(a[1]); va <- a[2]; source("분석/코드/02_공통.R"); od <- Sys.getenv("OUT_DIR", "분석/결과"); it <- as.integer(Sys.getenv("IT", "2200")); burn <- as.integer(Sys.getenv("BURN", "700"))
fn <- file.path(od, sprintf("모형_%s_%d.csv", va, T0)); if (file.exists(fn)) quit(save = "no"); set.seed(T0 * 10 + nchar(va))
t0 <- Y(T0); hh <- if (T0 + 10 <= max(yrs)) 10 else 5; hh <- min(hh, 10); st <- if (va == "from2011") Y(2011) else 1
use <- c(c = 1, h = 1, v = 1, d = 1, jump = 1, sp = 1); if (va == "noC") use["c"] <- 0; if (va == "noSp") use["sp"] <- 0; if (va == "noJump") use["jump"] <- 0
prior <- list(om = .3 * switch(va, om2 = 2, om05 = .5, 1), nu = 5); dec <- va != "noNat"
TR <- st:(t0 - 1); ry <- function(yr) pmin(yr, T0 - 1)                                                          # 율은 T0-1년까지만 공표됨
yy <- sapply(TR, function(t) 100 * (L[t + 1, ] - L[t, ] - if (dec) nat(A[, t, ], ry(yrs[t] + 1)) else 0))
CV <- lapply(c(TR, t0), covs); mk <- function(cv, v) { x <- cv[[v]]; (x - ce[[v]][g]) / sc[[v]][g] }; ce <- sc <- list()
for (v in c("size", "old", "yng", "kid")) { al <- unlist(lapply(CV[-length(CV)], `[[`, v)); gr <- rep(g, length(TR)); ce[[v]] <- tapply(al, gr, mean); sc[[v]] <- tapply(al, gr, sd) }
xm <- function(cv) { o <- cbind(g == 1, g == 2, cv$eup); for (v in names(ce)) { x <- mk(cv, v); o <- cbind(o, x * (g == 1), x * (g == 2)) }; o }
XX <- lapply(CV, xm); p <- ncol(XX[[1]]); X <- array(0, c(n, length(TR), p)); for (j in seq_along(TR)) X[, j, ] <- XX[[j]]; Xf <- XX[[length(XX)]]
Nt <- N[t0, ]; k <- ifelse(g == 1, 1 + (Nt >= 2000) + (Nt >= 5000), 4 + (Nt >= 10000)); k <- as.integer(factor(k))
evf <- file.path(od, sprintf("고윳값_%d.rds", n)); ev <- if (use["sp"] == 1) { if (file.exists(evf)) readRDS(evf) else eigen(as.matrix(R), symmetric = TRUE, only.values = TRUE)$values }
nc <- if (va == "full") 2 else 1; th <- 3; tm <- system.time(ch <- lapply(1:nc, function(j) gibbs(yy, X, g, sgg, k, R, it, burn, th, use, prior, ev)))[3]
pj <- proj(t0); AA <- if (dec) sapply(1:hh, function(u) 100 * nat(pj$s[[u]], T0 - 1)) else matrix(0, n, hh); fe <- if (dec) sapply(1:hh, function(u) births(pj$s[[u]], T0 - 1))
sf <- sd(diff(log(colSums(FE[, as.character(y1:(T0 - 1))])))); dr <- do.call(c, ch); if (nc == 1) dr <- rep(dr, 2)
F <- fore(dr, AA, Xf, g, sgg, k, hh, use, fe, if (dec) sf else 0)
O <- data.table(uid = info$uid, g = g, sgg = sgg, N0 = Nt); nat_sum <- list(); hs <- c(5, 10)[c(TRUE, hh == 10)]
for (h in hs) { x <- F[, h, ]; ob <- 100 * (L[t0 + h, ] - L[t0, ]); O[, paste0("obs", h) := ob]; qs <- t(apply(x, 1, quantile, c(.025, .1, .5, .9, .975))); O[, paste0(c("q025_", "q10_", "q50_", "q90_", "q975_"), h) := as.data.table(qs)]
  O[, paste0("m", h) := rowMeans(x)]; O[, paste0("pit", h) := rowMeans(x < ob)]; O[, paste0("crps", h) := sapply(1:n, function(i) crps(x[i, ], ob[i]))]
  lo <- apply(F[, 1:h, , drop = FALSE], c(1, 3), min); lob <- 100 * apply(L[t0 + 1:h, ], 2, min) - 100 * L[t0, ]
  for (cu in c(.1, .2, .3)) { cc <- 100 * log(1 - cu); O[, paste0("p", h, "_", 100 * cu) := rowMeans(x <= cc)]; O[, paste0("any", h, "_", 100 * cu) := rowMeans(lo <= cc)]; O[, paste0("oany", h, "_", 100 * cu) := as.integer(lob <= cc)]
    pv <- colMeans(x <= cc); nat_sum[[paste(h, cu)]] <- c(h = h, cut = cu, obs = mean(ob <= cc), mean = mean(pv), quantile(pv, c(.025, .1, .5, .9, .975))) } }
fwrite(O, fn); w <- c("b", "rc", "kap2", "phi", "tau2", "sig2", "lam", "rl", "sv2", "Om", "PI", "cT"); M <- lapply(ch, function(d) sapply(d, function(q) unlist(lapply(w, function(z) setNames(as.vector(q[[z]]), paste0(z, seq_along(q[[z]])))))))
rh <- if (nc == 2) { m <- sapply(M, rowMeans); v <- sapply(M, function(x) apply(x, 1, var)); nn <- ncol(M[[1]]); sqrt((nn - 1) / nn + apply(m, 1, var) / rowMeans(v)) }
saveRDS(list(T0 = T0, va = va, time = tm, par = t(apply(do.call(cbind, M), 1, function(x) c(mean = mean(x), quantile(x, c(.025, .975))))), rhat = rh, nat = do.call(rbind, nat_sum), v = rowMeans(sapply(dr, `[[`, "v")), sf = sf), sub("모형_", "모형요약_", sub("csv$", "rds", fn))); cat(T0, va, round(tm), "초\n")
