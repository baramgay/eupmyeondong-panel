# 공간 구조 행렬의 고윳값을 한 번만 계산해 모형들이 함께 씀
source("분석/코드/02_공통.R"); saveRDS(eigen(as.matrix(R), symmetric = TRUE, only.values = TRUE)$values, file.path(Sys.getenv("OUT_DIR", "분석/결과"), sprintf("고윳값_%d.rds", n)))
