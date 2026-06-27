# eda.R
# gapminder.csv 탐색적 데이터 분석(EDA) 스크립트
# base R graphics 사용. 그래프는 document/figures/ 에 PNG로 저장.
# 사용법: Rscript eda.R

# ---- 0. 준비 ---------------------------------------------------------------
path    <- "data/gapminder.csv"
fig_dir <- "document/figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

df <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")

save_png <- function(name) png(file.path(fig_dir, name), width = 1000, height = 700, res = 120)

cat("================ 탐색적 데이터 분석(EDA) ================\n")
cat("행:", nrow(df), " 열:", ncol(df), "\n\n")

# ---- 1. 변수별 기술통계 ----------------------------------------------------
cat("---- 1. 수치형 변수 기술통계 ----\n")
num_cols <- c("year", "lifeExp", "pop", "gdpPercap")
desc <- data.frame(
  변수   = num_cols,
  평균   = sapply(df[num_cols], mean),
  표준편차 = sapply(df[num_cols], sd),
  최소   = sapply(df[num_cols], min),
  중앙값 = sapply(df[num_cols], median),
  최대   = sapply(df[num_cols], max),
  row.names = NULL
)
print(desc)
cat("\n")

# ---- 2. 분포: 히스토그램 ---------------------------------------------------
save_png("01_hist_lifeExp.png")
hist(df$lifeExp, breaks = 30, col = "steelblue", border = "white",
     main = "기대수명(lifeExp) 분포", xlab = "기대수명(세)", ylab = "빈도")
dev.off()

save_png("02_hist_gdpPercap_log.png")
hist(log10(df$gdpPercap), breaks = 30, col = "darkorange", border = "white",
     main = "1인당 GDP 분포 (log10)", xlab = "log10(gdpPercap)", ylab = "빈도")
dev.off()

cat("---- 2. 분포 요약 ----\n")
cat("기대수명 왜도 방향: 평균", round(mean(df$lifeExp),1),
    "vs 중앙값", round(median(df$lifeExp),1), "\n")
cat("gdpPercap는 우측으로 크게 치우쳐 log 변환 권장 (최대/중앙 =",
    round(max(df$gdpPercap)/median(df$gdpPercap),1), "배)\n\n")

# ---- 3. 대륙별 기대수명 (최신연도) -----------------------------------------
latest <- max(df$year)
df_latest <- df[df$year == latest, ]
cat("---- 3. 최신연도(", latest, ") 대륙별 기대수명 ----\n", sep = "")
agg_le <- aggregate(lifeExp ~ continent, data = df_latest, FUN = mean)
agg_le <- agg_le[order(-agg_le$lifeExp), ]
print(agg_le, row.names = FALSE)
cat("\n")

save_png("03_box_lifeExp_by_continent.png")
par(mar = c(5, 6, 4, 2))
boxplot(lifeExp ~ continent, data = df_latest, horizontal = TRUE, las = 1,
        col = "lightgreen", main = paste0("대륙별 기대수명 분포 (", latest, ")"),
        xlab = "기대수명(세)", ylab = "")
dev.off()

# ---- 4. 시계열: 대륙별 평균 기대수명 추이 ----------------------------------
cat("---- 4. 대륙별 평균 기대수명 추이 (시작 vs 최신) ----\n")
trend <- aggregate(lifeExp ~ continent + year, data = df, FUN = mean)
first_yr <- min(df$year)
chg <- merge(
  trend[trend$year == first_yr, c("continent","lifeExp")],
  trend[trend$year == latest,   c("continent","lifeExp")],
  by = "continent", suffixes = c("_시작","_최신")
)
chg$증가폭 <- round(chg$lifeExp_최신 - chg$lifeExp_시작, 1)
print(chg[order(-chg$증가폭), ], row.names = FALSE)
cat("\n")

save_png("04_trend_lifeExp_by_continent.png")
conts <- sort(unique(trend$continent))
cols  <- rainbow(length(conts))
plot(NA, xlim = range(trend$year), ylim = range(trend$lifeExp),
     xlab = "연도", ylab = "평균 기대수명(세)",
     main = "대륙별 평균 기대수명 추이")
for (i in seq_along(conts)) {
  sub <- trend[trend$continent == conts[i], ]
  sub <- sub[order(sub$year), ]
  lines(sub$year, sub$lifeExp, col = cols[i], lwd = 2)
}
legend("bottomright", legend = conts, col = cols, lwd = 2, bty = "n")
dev.off()

# ---- 5. 상관관계: GDP vs 기대수명 ------------------------------------------
cat("---- 5. 변수 간 상관관계 (최신연도) ----\n")
r_raw <- cor(df_latest$gdpPercap, df_latest$lifeExp)
r_log <- cor(log10(df_latest$gdpPercap), df_latest$lifeExp)
cat("gdpPercap ~ lifeExp 상관계수      :", round(r_raw, 3), "\n")
cat("log10(gdpPercap) ~ lifeExp 상관계수:", round(r_log, 3), "\n\n")

save_png("05_scatter_gdp_lifeExp.png")
plot(df_latest$gdpPercap, df_latest$lifeExp, log = "x",
     pch = 19, col = rgb(0.2, 0.4, 0.8, 0.6),
     xlab = "1인당 GDP (log scale)", ylab = "기대수명(세)",
     main = paste0("1인당 GDP vs 기대수명 (", latest, ")"))
abline(lm(df_latest$lifeExp ~ log10(df_latest$gdpPercap)), col = "red", lwd = 2)
dev.off()

# ---- 6. 상하위 국가 --------------------------------------------------------
cat("---- 6. 최신연도 기대수명 상위/하위 5개국 ----\n")
ord <- df_latest[order(-df_latest$lifeExp), c("country","continent","lifeExp","gdpPercap")]
cat("[상위 5개국]\n"); print(head(ord, 5), row.names = FALSE)
cat("\n[하위 5개국]\n"); print(tail(ord, 5), row.names = FALSE)
cat("\n")

cat("생성된 그래프 파일:\n")
cat(paste0("  ", list.files(fig_dir, pattern = "\\.png$", full.names = TRUE)), sep = "\n")
cat("\n\n================ EDA 끝 ================\n")
