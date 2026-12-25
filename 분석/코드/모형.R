# 읍면동 순이동성 증감률의 계층 시공간 모형: 깁스 표본추출과 h년 앞 모의. 단위 %.
# y_it = x_it'b + c_{g(i)t} + h_{s(i)t} + v_i + d_it + (급증 +J / 급감 -J, J ~ 지수분포(lam) / 보통 0) + e_it
#  c: 읍면·동 두 집단의 전국 공통 충격 AR(1), h: 시군구-연도 충격, v: Leroux 공간효과, d: 지역 AR(1)
suppressPackageStartupMessages(library(Matrix))
rig <- function(n, a, b) 1 / rgamma(n, a, b)
rtn0 <- function(m, s) { u <- pnorm(m / s, log.p = TRUE) + log(runif(length(m))); pmax(m - s * qnorm(u, log.p = TRUE), 1e-8) }   # N(m, s^2), 0보다 큰 쪽
lap <- function(adj, n) { W <- sparseMatrix(c(adj[, 1], adj[, 2]), c(adj[, 2], adj[, 1]), x = 1, dims = c(n, n)); W@x[] <- 1; Diagonal(x = rowSums(W)) - W }

gibbs <- function(y, X, g, s, k, R, it = 3000, burn = 1000, thin = 2, use = c(c = 1, h = 1, v = 1, d = 1, jump = 1, sp = 1), prior = list(om = .3, nu = 5), ev = NULL, verbose = FALSE) {
  # y n x T, X n x T x p, g 1/2, s 시군구 번호, k 변동 등급, R 그래프 라플라시안
  n <- nrow(y); TT <- ncol(y); p <- dim(X)[3]; S <- max(s); K <- max(k); G <- 2
  Xl <- lapply(1:TT, function(t) matrix(X[, t, ], n, p))
  if (is.null(ev)) ev <- if (use["sp"] == 1) eigen(as.matrix(R), symmetric = TRUE, only.values = TRUE)$values else rep(0, n)
  rgrid <- if (use["sp"] == 1) c(.01, seq(.05, .95, .05), .99) else 0; ldet <- sapply(rgrid, function(r) .5 * sum(log(r * pmax(ev, 0) + 1 - r)))
  I <- Diagonal(n); Q0 <- forceSymmetric(R + I); ch <- Cholesky(Q0, LDL = FALSE, perm = TRUE)
  # 초깃값
  b <- rep(0, p); C <- matrix(0, G, TT); H <- matrix(0, S, TT); v <- rep(0, n); d <- matrix(0, n, TT)
  sig2 <- rep(mad(y)^2, K); tau2 <- .5; phi <- .5; kap2 <- .2; sv2 <- .5; rl <- if (use["sp"] == 1) .5 else 0; Om <- diag(prior$om^2, G); rc <- .5
  lam <- c(.1, .1); PI <- matrix(c(.94, .03, .03), K, 3, byrow = TRUE); z <- matrix(0L, n, TT)
  if (use["jump"] != 1) PI[] <- rep(c(1, 0, 0), each = K)
  keep <- list(); nk <- 0; kk <- rep(k, TT); ss <- factor(s, levels = 1:S)
  XB <- function(b) sapply(1:TT, function(t) drop(Xl[[t]] %*% b))
  xb <- XB(b); D2 <- K + 2; TH <- matrix(0, burn, D2); PL <- diag(.03, D2)
  # d를 적분해 없앤 로그 사후밀도, w = (logit phi, log tau2, log sig2). x = 지역효과까지 뺀 잔차
  mll <- function(w, x) { f <- plogis(w[1]); if (f > .99) return(-Inf); t2 <- exp(w[2]); s2 <- exp(w[-(1:2)]); Vp <- rep(t2 / (1 - f^2), K); ap <- 0; o <- 0
    for (t in 1:TT) { F <- Vp + s2; e <- x[, t] - ap; o <- o - .5 * sum(nk0 * log(F)) - .5 * sum(e^2 / F[k]); Kg <- Vp / F; ap <- f * (ap + Kg[k] * e); Vp <- f^2 * Vp * (1 - Kg) + t2 }
    o + log(f) + log(1 - f) - 2 * w[2] - .5 / t2 - sum(2 * w[-(1:2)] + 1 / s2) }
  nk0 <- tabulate(k, K)
  for (m in 1:it) {
    mu <- xb + C[g, ] + H[s, ] + v + d; e <- y - mu
    if (use["jump"] == 1) {                                          # 1. 급변 표시와 그 분포
      sg <- sqrt(sig2[kk]); l0 <- log(PI[kk, 1]) + dnorm(e, 0, sg, TRUE)
      emg <- function(x, l) log(l) + l^2 * sg^2 / 2 - l * x + pnorm(x / sg - l * sg, log.p = TRUE)      # 정규 + 지수
      l1 <- log(PI[kk, 2]) + emg(e, lam[1]); l2 <- log(PI[kk, 3]) + emg(-e, lam[2])
      mx <- pmax(l0, l1, l2); p0 <- exp(l0 - mx); p1 <- exp(l1 - mx); p2 <- exp(l2 - mx); u <- runif(n * TT) * (p0 + p1 + p2)
      z[] <- (u > p0) + (u > p0 + p1)
      for (q in 1:K) { ct <- tabulate(z[k == q, ] + 1L, 3); ga <- rgamma(3, ct + c(47, 1.5, 1.5)); PI[q, ] <- ga / sum(ga) }
      J <- matrix(0, n, TT)
      for (j in 1:2) { w <- which(z == j); sgn <- c(1, -1)[j]
        if (length(w)) { sw <- sg[w]; a <- rtn0(sgn * e[w] - lam[j] * sw^2, sw); J[w] <- sgn * a } else a <- 0
        lam[j] <- rgamma(1, 2 + length(w), 20 + sum(a)) }
    } else J <- 0
    yt <- y - J
    r <- yt - mu; for (q in 1:K) { w <- k == q; sig2[q] <- rig(1, 2 + sum(w) * TT / 2, 1 + sum(r[w, ]^2) / 2) }
    iw <- 1 / sig2[k]
    # 2. 회귀계수와 공통 충격을 한꺼번에
    r <- yt - H[s, ] - v - d; q <- p + G * TT; P <- matrix(0, q, q); bb <- rep(0, q); ix <- function(t) p + (t - 1) * G + 1:G
    diag(P)[1:p] <- 1 / 25; Oi <- solve(Om)
    for (t in 1:TT) { Xt <- Xl[[t]]; P[1:p, 1:p] <- P[1:p, 1:p] + crossprod(Xt, Xt * iw); bb[1:p] <- bb[1:p] + crossprod(Xt, r[, t] * iw)
      if (use["c"] == 1) { D <- cbind(g == 1, g == 2) * iw; cr <- crossprod(Xt, D); P[1:p, ix(t)] <- cr; P[ix(t), 1:p] <- t(cr); diag(P)[ix(t)] <- colSums(D); bb[ix(t)] <- crossprod(D, r[, t]) } else diag(P)[ix(t)] <- 1 }
    if (use["c"] == 1) for (t in 1:TT) { i <- ix(t); P[i, i] <- P[i, i] + Oi * (if (t == 1) 1 - rc^2 else 1); if (t > 1) { j <- ix(t - 1); P[j, j] <- P[j, j] + rc^2 * Oi; P[i, j] <- P[i, j] - rc * Oi; P[j, i] <- P[j, i] - rc * Oi } }
    U <- chol(P); th <- backsolve(U, forwardsolve(t(U), bb) + rnorm(q)); b <- th[1:p]; if (use["c"] == 1) C[] <- th[-(1:p)]; xb <- XB(b)
    if (use["c"] == 1) { E <- C[, -1, drop = FALSE] - rc * C[, -TT, drop = FALSE]; SS <- tcrossprod(E) + tcrossprod(C[, 1]) * (1 - rc^2) + diag(prior$om^2 * (prior$nu - 3), G)
      Om <- solve(rWishart(1, prior$nu + TT, solve(SS))[, , 1]); Oi <- solve(Om)
      gr <- seq(0, .95, .05); lp <- sapply(gr, function(a) { E <- C[, -1, drop = FALSE] - a * C[, -TT, drop = FALSE]; -.5 * sum(Oi * tcrossprod(E)) - .5 * (1 - a^2) * sum(Oi * tcrossprod(C[, 1])) + log(1 - a^2) }); rc <- sample(gr, 1, prob = exp(lp - max(lp))) }
    if (use["h"] == 1) { r <- (yt - xb - C[g, ] - v - d) * iw; pr <- drop(rowsum(iw, s)) + 1 / kap2; H <- rowsum(r, s) / pr + matrix(rnorm(S * TT), S) / sqrt(pr); kap2 <- rig(1, 2 + S * TT / 2, .2 + sum(H^2) / 2) }
    # 3. 지역 수준 m = v + d (앞으로 거르고 뒤로 뽑기), 그다음 v
    r <- yt - xb - C[g, ] - H[s, ]
    if (use["d"] == 1) {
      w <- c(qlogis(max(phi, 1e-3)), log(tau2), log(sig2)); l0 <- mll(w, r - v)
      for (q in 1:3) { wn <- w + drop(PL %*% rnorm(D2)); ln <- mll(wn, r - v); if (log(runif(1)) < ln - l0) { w <- wn; l0 <- ln } }
      phi <- plogis(w[1]); tau2 <- exp(w[2]); sig2 <- exp(w[-(1:2)]); iw <- 1 / sig2[k]
      if (m <= burn) { TH[m, ] <- w; if (m >= 100 && m %% 50 == 0) PL <- t(chol(cov(TH[(m %/% 2):m, ]) * 2.38^2 / D2 + diag(1e-6, D2))) }   # 제안 분포 조정은 버리는 구간에서만
      a <- matrix(0, n, TT); V <- a; ap <- v; Vp <- rep(tau2 / (1 - phi^2), n)
      for (t in 1:TT) { if (t > 1) { ap <- v + phi * (a[, t - 1] - v); Vp <- phi^2 * V[, t - 1] + tau2 }; Kg <- Vp / (Vp + sig2[k]); a[, t] <- ap + Kg * (r[, t] - ap); V[, t] <- Vp * (1 - Kg) }
      M <- a; M[, TT] <- a[, TT] + sqrt(V[, TT]) * rnorm(n)
      for (t in (TT - 1):1) { B <- phi * V[, t] / (phi^2 * V[, t] + tau2); mm <- a[, t] + B * (M[, t + 1] - v - phi * (a[, t] - v)); M[, t] <- mm + sqrt(V[, t] * (1 - B * phi)) * rnorm(n) }
      pr <- rep(((1 - phi^2) + (TT - 1) * (1 - phi)^2) / tau2, n); bv <- ((1 - phi^2) * M[, 1] + (1 - phi) * rowSums(M[, -1, drop = FALSE] - phi * M[, -TT, drop = FALSE])) / tau2
    } else { pr <- TT * iw; bv <- rowSums(r) * iw }
    if (use["v"] == 1) {
      sv <- function(pr, bv) { if (use["sp"] == 1) { ch <<- update(ch, forceSymmetric((rl * R + Diagonal(n, 1 - rl)) / sv2 + Diagonal(x = pr))); drop(as.numeric(solve(ch, bv, system = "A")) + as.numeric(solve(ch, solve(ch, rnorm(n), system = "Lt"), system = "Pt"))) } else { P <- pr + 1 / sv2; bv / P + rnorm(n) / sqrt(P) } }
      v <- sv(pr, bv); if (use["d"] == 1) { d <- M - v; v <- sv(TT * iw, rowSums(r - d) * iw) }
      if (use["sp"] == 1) { q1 <- sum(v * as.numeric(R %*% v)); q2 <- sum(v^2); lp <- ldet - .5 * (rgrid * q1 + (1 - rgrid) * q2) / sv2; rl <- sample(rgrid, 1, prob = exp(lp - max(lp))); qf <- rl * q1 + (1 - rl) * q2 } else qf <- sum(v^2)
      sv2 <- rig(1, 2 + n / 2, .5 + qf / 2)
    } else if (use["d"] == 1) d <- M - v
    if (use["d"] == 1) { d0 <- d[, -TT]; d1 <- d[, -1]
      tau2 <- rig(1, 2 + n * TT / 2, .5 + (sum((d1 - phi * d0)^2) + (1 - phi^2) * sum(d[, 1]^2)) / 2)
      pn <- max(-.0, min(.99, rnorm(1, sum(d0 * d1) / sum(d0^2), sqrt(tau2 / sum(d0^2))))); la <- function(f) .5 * n * log(1 - f^2) - .5 * (1 - f^2) * sum(d[, 1]^2) / tau2; if (log(runif(1)) < la(pn) - la(phi)) phi <- pn }
    if (m > burn && (m - burn) %% thin == 0) { nk <- nk + 1; keep[[nk]] <- list(b = b, cT = C[, TT], Om = Om, rc = rc, kap2 = kap2, v = v, dT = d[, TT], phi = phi, tau2 = tau2, sig2 = sig2, PI = PI, lam = lam, rl = rl, sv2 = sv2) }
    if (verbose && m %% 500 == 0) message(m)
  }
  keep
}
# h년 앞 로그인구 변화(%) 모의. A: n x h 자연증감(%), Xf: n x p, fert: n x h 출산율 1% 오를 때 증감 변화, sf: 로그 합계출산율 한 해 변동의 표준편차
fore <- function(dr, A, Xf, g, s, k, h, use, fert = NULL, sf = 0) {
  n <- nrow(A); S <- max(s); out <- array(0, c(n, h, length(dr)))
  for (m in seq_along(dr)) { q <- dr[[m]]; cc <- q$cT; d <- q$dT; L <- t(chol(q$Om)); base <- drop(Xf %*% q$b) + q$v; cum <- rep(0, n); lf <- 0; sg <- sqrt(q$sig2[k])
    for (t in 1:h) { if (use["c"] == 1) cc <- q$rc * cc + drop(L %*% rnorm(2)); if (use["d"] == 1) d <- q$phi * d + rnorm(n) * sqrt(q$tau2)
      lf <- lf + rnorm(1) * sf; x <- A[, t] + base + cc[g] + d + rnorm(n) * sg; if (!is.null(fert)) x <- x + fert[, t] * 100 * (exp(lf) - 1)
      if (use["h"] == 1) x <- x + (rnorm(S) * sqrt(q$kap2))[s]
      if (use["jump"] == 1) { u <- runif(n); up <- u < q$PI[k, 2]; dn <- u > 1 - q$PI[k, 3]; x[up] <- x[up] + rexp(sum(up), q$lam[1]); x[dn] <- x[dn] - rexp(sum(dn), q$lam[2]) }
      cum <- cum + x; out[, t, m] <- cum } }
  out
}
