# 프로젝트 루트에서 Rscript checks/test.R로 실행한다.
source("R/prepare.R", encoding = "UTF-8")
source("R/summary.R", encoding = "UTF-8")
raw <- as.data.frame(matrix("2", 5, length(items)))
names(raw) <- items
raw$DM3 <- c("학교급(기본)", "1", "2", "3", "3")
raw$Q8_N5[3] <- "1"
raw$Q22[3] <- "1"
raw$Q22_N2[4] <- "1"
raw$Q23_N3[5] <- "1"
s <- prepare_survey(raw)
stopifnot(nrow(s$x) == 3, ncol(s$x) == 8,
          all(s$use == c(1,1,0)), all(s$education == c(0,0,1)),
          all(s$x$gambling == c(1,0,0)))
raw$Q7[3] <- NA
stopifnot(inherits(try(prepare_survey(raw), silent = TRUE), "try-error"))
stopifnot(same_counts(reference_counts[4:1, ]))
changed <- reference_counts
changed$use[1] <- 0
stopifnot(!same_counts(changed))
message("전처리와 계층별 대조 확인 완료")
