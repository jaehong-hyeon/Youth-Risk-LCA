fit_models <- function(x) {
  # poLCA 응답 코드는 1부터 시작한다. 1 = 경험 없음, 2 = 경험 있음.
  inputs <- x + 1L
  formula <- cbind(adult_content, gambling, alcohol, smoking, anonymous_app,
                   personal_request, personal_provide, random_chat) ~ 1
  fits <- lapply(2:4, function(k) {
    message(k, "계층 모형을 추정합니다.")
    set.seed(123)
    poLCA::poLCA(formula, data = inputs, nclass = k, nrep = 20,
                 maxiter = 3000, verbose = FALSE, calc.se = FALSE)
  })
  metrics <- data.frame(k = 2:4,
                        logLik = vapply(fits, function(m) m$llik, numeric(1)),
                        AIC = vapply(fits, function(m) m$aic, numeric(1)),
                        BIC = vapply(fits, function(m) m$bic, numeric(1)))
  if (any(vapply(fits, function(m) m$numiter >= 3000, logical(1)))) {
    warning("반복 한도에 도달한 모형의 수렴을 점검하세요.")
  }
  if (which.min(metrics$AIC) != 3L || which.min(metrics$BIC) != 3L) {
    warning("4계층 모형이 두 지표에서 모두 최소인지 확인하세요.")
  }
  # 대회 분석과 동일하게 4계층 해를 비교 대상으로 유지한다.
  list(metrics = metrics, model = fits[[3]])
}

summarise_classes <- function(model, survey) {
  group <- factor(model$predclass, levels = 1:4)
  stopifnot(length(group) == nrow(survey$x), !anyNA(group), all(table(group) > 0))
  totals <- function(values) as.integer(tapply(values, group, sum))
  # 계층 번호는 추정할 때마다 달라질 수 있어 이름을 미리 부여하지 않는다.
  counts <- data.frame(group = paste("계층", 1:4), n = as.integer(table(group)),
                       use = totals(survey$use), education = totals(survey$education))
  profiles <- vapply(model$probs, function(p) p[, 2], numeric(4))
  rownames(profiles) <- counts$group
  list(counts = counts, profiles = profiles, estimated_share = model$P)
}
