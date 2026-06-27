# clean.R
# gapminder.csv 데이터 품질 확인 스크립트
# 사용법: Rscript clean.R

# ---- 0. 데이터 불러오기 ----------------------------------------------------
path <- "data/gapminder.csv"
df <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")

cat("================ 데이터 품질 리포트 ================\n")
cat("파일:", path, "\n")
cat("행 수:", nrow(df), " 열 수:", ncol(df), "\n")
cat("열 이름:", paste(names(df), collapse = ", "), "\n\n")

# ---- 1. 구조 / 자료형 ------------------------------------------------------
cat("---- 1. 열별 자료형 ----\n")
print(sapply(df, class))
cat("\n")

# ---- 2. 결측치(NA) ---------------------------------------------------------
cat("---- 2. 열별 결측치(NA) 개수 ----\n")
na_counts <- sapply(df, function(x) sum(is.na(x)))
print(na_counts)
cat("총 결측치:", sum(na_counts), "\n\n")

# ---- 3. 빈 문자열 / 공백 ---------------------------------------------------
cat("---- 3. 문자형 열의 빈 문자열 개수 ----\n")
char_cols <- names(df)[sapply(df, is.character)]
for (col in char_cols) {
  empties <- sum(trimws(df[[col]]) == "", na.rm = TRUE)
  cat(sprintf("  %-12s : %d\n", col, empties))
}
cat("\n")

# ---- 4. 중복 행 ------------------------------------------------------------
cat("---- 4. 중복 행 ----\n")
dup_all <- sum(duplicated(df))
cat("완전 중복 행 수:", dup_all, "\n")
# 식별키(country + year) 중복 확인
if (all(c("country", "year") %in% names(df))) {
  key <- paste(df$country, df$year)
  cat("country+year 중복 수:", sum(duplicated(key)), "\n")
}
cat("\n")

# ---- 5. 수치형 요약 및 범위 이상치 ----------------------------------------
cat("---- 5. 수치형 열 요약 ----\n")
num_cols <- names(df)[sapply(df, is.numeric)]
for (col in num_cols) {
  print(summary(df[[col]]))
  cat("  (열:", col, ")\n")
}
cat("\n")

# ---- 6. 도메인 규칙 기반 이상치 --------------------------------------------
cat("---- 6. 도메인 규칙 위반 검사 ----\n")
check_rule <- function(name, cond) {
  n <- sum(cond, na.rm = TRUE)
  cat(sprintf("  %-30s : %d 건\n", name, n))
}
if ("lifeExp" %in% names(df))  check_rule("기대수명 <=0 또는 >120", df$lifeExp <= 0 | df$lifeExp > 120)
if ("pop" %in% names(df))      check_rule("인구 <=0",               df$pop <= 0)
if ("gdpPercap" %in% names(df))check_rule("1인당GDP <=0",           df$gdpPercap <= 0)
if ("year" %in% names(df))     check_rule("연도 범위 밖(1800~2030)", df$year < 1800 | df$year > 2030)
cat("\n")

# ---- 7. 범주형 값 점검 -----------------------------------------------------
if ("continent" %in% names(df)) {
  cat("---- 7. continent 값 분포 ----\n")
  print(table(df$continent, useNA = "ifany"))
  cat("\n")
}
if ("country" %in% names(df)) {
  cat("고유 country 수:", length(unique(df$country)), "\n")
  if ("year" %in% names(df)) {
    cat("연도 범위:", min(df$year), "~", max(df$year), "\n")
    # 국가별 관측 연도 수가 다른지(불균형 패널) 확인
    per_country <- table(df$country)
    cat("국가별 관측 수 분포:\n")
    print(table(per_country))
  }
}

cat("\n================ 리포트 끝 ================\n")
