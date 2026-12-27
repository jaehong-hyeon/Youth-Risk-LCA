# 최종보고서 9~11쪽 집계표. 원자료에서 추정하는 모형에는 사용하지 않는다.
reference_counts <- data.frame(
  group = c("저위험형", "행동위험형", "온라인 위험형", "복합 고위험형"),
  n = c(8721, 945, 917, 112),
  use = c(12, 8, 4, 13),
  education = c(6358, 687, 698, 74)
)

test_counts <- function(counts) {
  stopifnot(all(counts$n > 0), all(counts$use >= 0), all(counts$education >= 0),
            all(counts$use <= counts$n), all(counts$education <= counts$n))
  contingency <- function(yes) {
    cells <- cbind(no = counts$n - yes, yes = yes)
    rownames(cells) <- counts$group
    cells
  }
  list(
    rates = transform(counts, use_pct = round(100 * use/n, 2),
                      education_pct = round(100 * education/n, 2)),
    use_test = fisher.test(contingency(counts$use), workspace = 2000000),
    education_test = chisq.test(contingency(counts$education))
  )
}

# 행 순서가 바뀌어도 같은 결과로 처리한다.
same_counts <- function(observed, expected = reference_counts) {
  sort_rows <- function(x) {
    unname(as.matrix(x[order(x$n, x$use, x$education), c("n", "use", "education")]))
  }
  nrow(observed) == nrow(expected) && all(sort_rows(observed) == sort_rows(expected))
}
