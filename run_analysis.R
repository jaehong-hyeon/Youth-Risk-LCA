# RStudio에서는 프로젝트를 열고 Source를 누른다. 터미널에서는 원자료 경로를 인자로 넘긴다.
source("R/prepare.R", encoding = "UTF-8")
source("R/models.R", encoding = "UTF-8")
source("R/summary.R", encoding = "UTF-8")
run_analysis <- function(path) {
  for (p in c("readxl", "poLCA")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("패키지 설치가 필요합니다: ", p)
  }
  survey <- prepare_survey(read_survey(path))
  message("분석 표본 ", nrow(survey$x), "명")
  print(round(colMeans(survey$x) * 100, 2))
  print(round(cor(survey$x), 2))
  fit <- fit_models(survey$x)
  print(round(fit$metrics, 2))
  result <- summarise_classes(fit$model, survey)
  print(round(result$profiles, 3))
  print(round(result$estimated_share, 4))
  tests <- test_counts(result$counts)
  print(tests$rates, row.names = FALSE)
  print(tests$use_test)
  print(tests$education_test)
  if (same_counts(result$counts)) {
    message("4개 계층별 인원수와 두 교차표가 보고서와 일치합니다.")
  } else {
    warning("보고서와 인원수가 다릅니다. 문항 코딩과 모형 수렴을 점검하세요.")
  }
  dir.create("outputs", showWarnings = FALSE)
  write.csv(fit$metrics, "outputs/model_fit.csv", row.names = FALSE)
  write.csv(tests$rates, "outputs/group_summary.csv", row.names = FALSE)
  write.csv(result$profiles, "outputs/profiles.csv")
  writeLines(capture.output(sessionInfo()), "outputs/session.txt")
  png("outputs/profiles.png", width = 1650, height = 900, res = 145)
  on.exit(dev.off(), add = TRUE)
  par(mar = c(9,4,3,2))
  matplot(t(result$profiles), type = "b", ylim = c(0,1), xaxt = "n",
          xlab = "", ylab = "Conditional probability", lty = 1, pch = 1:4,
          col = c("#21678B","#B14B30","#198054","#744B99"))
  axis(1, at = 1:8, labels = colnames(result$profiles), las = 2)
  legend("topright", legend = paste("Class", 1:4), lty = 1, pch = 1:4,
         col = c("#21678B","#B14B30","#198054","#744B99"), bty = "n")
  invisible(tests$rates)
}
args <- commandArgs(trailingOnly = TRUE)
if (interactive()) {
  run_analysis(file.choose())
} else if (length(args) == 1L) {
  run_analysis(args[[1]])
} else {
  stop("Rscript run_analysis.R <원자료.xlsx 경로>")
}
