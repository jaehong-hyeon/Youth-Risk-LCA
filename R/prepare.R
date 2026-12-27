# 2024년 원자료. 학교급과 필요한 문항만 읽고 개별 응답을 출력하거나 저장하지 않는다.
gambling_items <- c("Q8", paste0("Q8_N", 2:5))
items <- c("DM3", "Q2", gambling_items, "Q18", "Q20", "Q4_N7", "Q7",
           "Q7_N2", "Q4_N3", "Q22", "Q22_N2", "Q23_N3")

read_survey <- function(path) {
  header <- names(readxl::read_excel(path, sheet = "데이터", n_max = 0))
  missing <- setdiff(items, header)
  if (length(missing)) stop("누락된 문항: ", paste(missing, collapse = ", "))
  types <- ifelse(header %in% items, "text", "skip")
  readxl::read_excel(path, sheet = "데이터", col_types = types)
}

prepare_survey <- function(raw) {
  stopifnot(all(items %in% names(raw)))
  # 원본 엑셀에서 문항 이름 아래에 한글 문항 설명이 한 행 들어 있다.
  grades <- trimws(as.character(raw$DM3))
  if (length(grades) && !is.na(grades[1]) && grepl("학교급", grades[1])) {
    raw <- raw[-1, , drop = FALSE]
    grades <- grades[-1]
  }
  if (!all(grades %in% c("1", "2", "3"))) stop("DM3 학교급 코드를 확인하세요.")
  selected <- raw[grades %in% c("2", "3"), setdiff(items, "DM3"), drop = FALSE]
  if (!nrow(selected)) stop("중·고등학생 표본이 없습니다.")
  # 1은 경험 있음, 2는 없음. 결측값과 다른 응답 코드는 무경험으로 바꾸지 않는다.
  yes <- lapply(names(selected), function(item) {
    v <- trimws(as.character(selected[[item]]))
    if (!all(v %in% c("1", "2"))) stop("결측 또는 미정의 코드 확인: ", item)
    as.integer(v == "1")
  })
  names(yes) <- names(selected)
  x <- data.frame(
    adult_content = yes$Q2,
    gambling = as.integer(rowSums(as.data.frame(yes[gambling_items])) > 0),
    alcohol = yes$Q18, smoking = yes$Q20, anonymous_app = yes$Q4_N7,
    personal_request = yes$Q7, personal_provide = yes$Q7_N2, random_chat = yes$Q4_N3
  )
  # 두 결과변수는 모형을 적합한 후에만 사용한다.
  list(x = x, use = as.integer(yes$Q22 == 1 | yes$Q22_N2 == 1),
       education = yes$Q23_N3)
}
