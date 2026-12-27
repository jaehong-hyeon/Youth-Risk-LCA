# 원자료나 추가 패키지 없이 최종보고서의 집계표와 검정 결과만 검산한다.
source("R/summary.R", encoding = "UTF-8")
checks <- test_counts(reference_counts)
print(checks$rates, row.names = FALSE)
print(checks$use_test)
print(checks$education_test)
stopifnot(sum(reference_counts$n) == 10695,
          sum(reference_counts$use) == 37,
          sum(reference_counts$education) == 7817,
          checks$use_test$p.value < 0.001,
          round(checks$education_test$p.value, 4) == 0.0628)
message("보고서의 인원수 합계와 두 검정 결과를 확인했습니다.")
