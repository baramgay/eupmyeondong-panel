# 공통: 패널 읽기, 자연증감, 연령구조 내다보기, 점수. 작업 폴더 = 프로젝트 폴더. PANEL_DIR 로 다른 패널을 줄 수 있음
suppressPackageStartupMessages(library(data.table)); source("분석/코드/모형.R")
pd <- Sys.getenv("PANEL_DIR", "분석/자료"); P <- fread(file.path(pd, "panel.csv"), encoding = "UTF-8", integer64 = "character"); P[, uid := as.character(uid)]; if ("type_2008" %in% names(P)) P[, type := type_2008]; setorder(P, uid, year)
yrs <- sort(unique(P$year)); TY <- length(yrs); info <- P[year == yrs[1], .(uid, sido, sigungu, name, type)]; n <- nrow(info); stopifnot(nrow(P) == n * TY)
ac <- seq(0, 100, 5); A <- array(t(as.matrix(P[, c(paste0("m", ac), paste0("f", ac)), with = FALSE])), c(42, TY, n))   # 1~21 남, 22~42 여
N <- colSums(A); stopifnot(all(N > 0)); L <- log(N); y1 <- yrs[1]; g <- ifelse(info$type == "동", 2L, 1L); sggn <- paste(info$sido, info$sigungu); sgg <- as.integer(factor(sggn))
ad <- fread(file.path(pd, "adj.csv"), colClasses = "character"); ad <- cbind(match(ad[[1]], info$uid), match(ad[[2]], info$uid)); stopifnot(!anyNA(ad)); R <- lap(ad, n)
# 전국 연령별 율(1인당). 0~4세는 0세 1, 1~4세 4의 비중
D <- fread("분석/자료/인구동태/asdr.csv")[sex != "total" & !(is.na(age_end) & age_start %in% c(65, 80, 90))]; D[, a := pmin(100, 5 * (age_start %/% 5))]
D <- D[, .(q = if (a[1] == 0) sum(rate_per_1000 * c(1, 4)) / 5 else rate_per_1000), by = .(year, sex, a)]; stopifnot(nrow(D) == 18 * 42)
MU <- as.matrix(dcast(D, factor(sex, c("male", "female")) + a ~ year, value.var = "q")[, -(1:2)]) / 1000
FE <- as.matrix(dcast(fread("분석/자료/인구동태/asfr.csv"), age_start ~ year, value.var = "rate_per_1000")[, -1]) / 1000; iF <- 21 + match(seq(15, 45, 5), ac)
# 한 해 자연증감률(1인당): 해 시작 인구 a(42 x n), 율은 yr년
nat <- function(a, yr) { yr <- as.character(yr); a <- matrix(a, 42); (colSums(a[iF, ] * FE[, yr]) - colSums(a * MU[, yr])) / colSums(a) }
births <- function(a, yr) { a <- matrix(a, 42); colSums(a[iF, ] * FE[, as.character(yr)]) / colSums(a) }
Y <- function(yr) yr - y1 + 1                                  # 연도 → 열 번호
index <- function(t) { a <- A[, t, ]; colSums(a[21 + 5:8, ]) / colSums(a[c(14:21, 35:42), ]) }
# 5년 코호트 변화율(시군구 값으로 축소, k명)로 5년 앞 연령구조. 최근 5년(t-5 → t)의 비율 사용
hp5 <- function(t, cur, k = 200) { P1 <- A[, t - 5, ]; P2 <- A[, t, ]; shr <- function(a, b) { Nn <- rowsum(t(a), sgg); Dd <- rowsum(t(b), sgg); (a + k * t(Nn / pmax(Dd, 1))[, sgg]) / (b + k) }
  o <- matrix(0, 42, n); for (b in c(0, 21)) { o[b + 2:20, ] <- cur[b + 1:19, ] * shr(P2[b + 2:20, ], P1[b + 1:19, ])
    o[b + 21, ] <- (cur[b + 20, ] + cur[b + 21, ]) * shr(P2[b + 21, , drop = FALSE], P1[b + 20, , drop = FALSE] + P1[b + 21, , drop = FALSE]) }
  w <- 21 + 4:9; cw <- shr(rbind(colSums(P2[c(1, 22), ])), rbind(colSums(P2[w, ]))); o[1, ] <- cw * colSums(o[w, ]) * .512; o[22, ] <- cw * colSums(o[w, ]) * .488; o }
proj <- function(t) { a0 <- A[, t, ]; a5 <- hp5(t, a0); a10 <- hp5(t, a5); sh <- function(a) t(t(a) / colSums(a)); list(lg5 = log(colSums(a5)) - L[t, ], lg10 = log(colSums(a10)) - L[t, ], s = lapply(0:9, function(u) if (u < 5) sh(a0) * (1 - u / 5) + sh(a5) * u / 5 else sh(a5) * (2 - u / 5) + sh(a10) * (u / 5 - 1))) }
# 설명변수: 해 시작 시점의 구조
share <- function(a, i) colSums(a[i, ]) / colSums(a)
covs <- function(t) { a <- A[, t, ]; data.table(size = L[t, ], old = share(a, c(14:21, 35:42)), yng = share(a, c(5:7, 26:28)), kid = share(a, c(1:2, 22:23)), eup = as.numeric(info$type == "읍")) }
auc <- function(p, z) { k <- rank(p); (sum(k[z]) - sum(z) * (sum(z) + 1) / 2) / (sum(z) * sum(!z)) }
crps <- function(x, y) { m <- length(x); x <- sort(x); mean(abs(x - y)) - sum((2 * seq_len(m) - m - 1) * x) / m^2 }   # x: 표본
CUT <- list(`5` = c(.1, .2), `10` = c(.2, .3))
S <- max(sgg)                                                  # 시군구 가중 AUC: 열마다 한 부트스트랩 표본
pair <- function(p, z, s) { o <- order(p); p <- p[o]; z <- z[o]; s <- s[o]; gr <- cumsum(c(TRUE, diff(p) != 0)); M0 <- matrix(0, max(gr), S); w <- which(!z); u <- table(factor(gr[w], 1:max(gr)), factor(s[w], 1:S)); M0[] <- u
  cm <- apply(M0, 2, cumsum) - M0 / 2; K <- matrix(0, S, S); rs <- rowsum(cm[gr[z], , drop = FALSE], s[z]); K[as.integer(rownames(rs)), ] <- rs; list(K = K, a = tabulate(s[z], S), b = tabulate(s[!z], S)) }
wauc <- function(p, z, s, W) { q <- pair(p, z, s); colSums(W * (q$K %*% W)) / (colSums(W * q$a) * colSums(W * q$b)) }          # 가중 AUC, 열마다 한 표본
