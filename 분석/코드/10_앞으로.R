# 2025년 말에서 내다본 10년 위험. 04_모형.R 의 적합·모의 부분을 글자 그대로 불러 써서 검증한 모형과 같게 함(정답이 필요한 뒷부분만 뺌). 결과: 전망_2025.csv, 전망요약_2025.rds
s <- readLines("분석/코드/04_모형.R", encoding = "UTF-8"); e <- grep("^F <- fore", s); stopifnot(length(e) == 1)
s <- s[seq_len(e)]; s <- sub("a <- commandArgs(TRUE); T0 <- as.integer(a[1]); va <- a[2];", "T0 <- 2025L; va <- 'full';", s, fixed = TRUE)
i <- grep("hh <- if (T0 + 10 <= max(yrs)) 10 else 5;", s, fixed = TRUE); stopifnot(length(i) == 1, !any(grepl("commandArgs", s))); s[i] <- sub("hh <- if (T0 + 10 <= max(yrs)) 10 else 5;", "hh <- 10;", s[i], fixed = TRUE); eval(parse(text = s))
O <- data.table(uid = info$uid, sido = info$sido, sigungu = info$sigungu, name = info$name, g = c("읍면", "동")[g], N0 = Nt, 지수 = index(t0)); q <- list()
for (h in c(5, 10)) for (cu in c(.1, .2, .3)) { x <- F[, h, ] <= 100 * log(1 - cu); O[, paste0("p", h, "_", 100 * cu) := rowMeans(x)]; v <- colMeans(x); q[[paste(h, cu)]] <- c(h = h, cut = cu, mean = mean(v), quantile(v, c(.025, .1, .5, .9, .975))) }
for (h in c(5, 10)) O[, paste0("m", h) := apply(F[, h, ], 1, median)]
m <- lapply(ch, function(d) sapply(d, function(z) c(z$b, z$phi, z$tau2, z$sig2, z$lam, z$kap2, z$sv2, z$rc))); a <- sapply(m, rowMeans); w <- rowMeans(sapply(m, function(z) apply(z, 1, var))); nn <- ncol(m[[1]])
rh <- sqrt((nn - 1) / nn + apply(a, 1, var) / w); saveRDS(list(nat = do.call(rbind, q), rhat = rh), file.path(od, "전망요약_2025.rds")); fwrite(O, file.path(od, "전망_2025.csv"), bom = TRUE); cat("최대 R̂", max(rh), "\n"); print(do.call(rbind, q))
