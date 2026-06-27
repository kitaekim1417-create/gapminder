# eda.R
# gapminder.csv 탐색적 데이터 분석(EDA) - 개정판
# -----------------------------------------------------------------------------
# 개정 이유(이전 버전의 결함 보완):
#  (1) 구성 편향: 이전 버전은 min(year)=1950(39개국)을 2007(183개국)과 비교 →
#      서로 다른 국가 집합을 비교한 잘못된 추이. 본 버전은 '균형 패널'에서만 추이 분석.
#  (2) 혼합 주기: 매년/5년/1회 관측이 섞여 연도별 집계가 왜곡 → 표준 5년주기로 제한.
#  (3) 인구 가중치 미적용 → 비가중 + 인구가중 평균을 함께 제시.
#  (4) 패널 구조 진단, 왜도 정량화, 시계열 이상치, 회귀 R², 인구 분석 추가.
# base R graphics 사용. 그래프는 document/figures/ 에 PNG로 저장.
# 사용법: Rscript eda.R
# -----------------------------------------------------------------------------

options(scipen = 100)  # 지수표기 억제

# ---- 0. 준비 및 균형 패널 구성 ---------------------------------------------
path    <- "data/gapminder.csv"
fig_dir <- "document/figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

df <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
save_png <- function(name) png(file.path(fig_dir, name), width = 1000, height = 700, res = 120)

# 표준 5년주기 시점(1952~2007, 12시점)을 모두 보유한 국가 = 균형 패널(고전 gapminder)
std_years     <- seq(1952, 2007, by = 5)
cnt_std       <- table(df$country[df$year %in% std_years])
bal_countries <- names(cnt_std)[cnt_std == length(std_years)]
bal <- df[df$country %in% bal_countries & df$year %in% std_years, ]
bal <- bal[order(bal$country, bal$year), ]

cat("================ 탐색적 데이터 분석(EDA) - 개정판 ================\n")
cat("전체 데이터: ", nrow(df), "행 / ", length(unique(df$country)), "개국 / ",
    min(df$year), "~", max(df$year), "\n", sep = "")
cat("균형 패널  : ", nrow(bal), "행 / ", length(bal_countries),
    "개국 (5년주기 12시점 모두 보유) → 추이/이상치 분석에 사용\n\n", sep = "")

# ---- 1. 패널 구조 진단 (이전 버전 최대 누락분) -----------------------------
cat("---- 1. 패널 구조 진단 ----\n")
cad <- tapply(df$year, df$country,
              function(y){ y <- sort(unique(y)); if (length(y) < 2) NA else median(diff(y)) })
cat("국가별 관측주기(중앙값) 분포: 매년(1년)", sum(cad == 1, na.rm = TRUE),
    "개국 / 5년주기", sum(cad == 5, na.rm = TRUE),
    "개국 / 단일관측", sum(is.na(cad)), "개국\n")
cpy <- table(df$year)
cat("연도별 국가 수: 1950년", cpy["1950"], "개국 →", "2007년", cpy["2007"], "개국",
    "(→ 단순 연도비교는 구성편향 발생, 균형패널 사용)\n\n")

save_png("01_panel_countries_per_year.png")
barplot(cpy, las = 2, col = "grey60", border = NA, cex.names = 0.6,
        main = "연도별 데이터 보유 국가 수 (패널 불균형 진단)",
        xlab = "연도", ylab = "국가 수")
abline(h = length(bal_countries), col = "red", lty = 2)
text(x = 5, y = length(bal_countries), labels = paste0("균형패널 ", length(bal_countries), "개국"),
     col = "red", pos = 3, cex = 0.8)
dev.off()

# ---- 2. 기술통계 + 왜도 정량화 ---------------------------------------------
cat("---- 2. 수치형 변수 기술통계 (전체 데이터) ----\n")
skewness <- function(x) { x <- x[!is.na(x)]; mean((x - mean(x))^3) / sd(x)^3 }
num_cols <- c("year", "lifeExp", "pop", "gdpPercap")
desc <- data.frame(
  변수   = num_cols,
  평균   = round(sapply(df[num_cols], mean), 2),
  표준편차 = round(sapply(df[num_cols], sd), 2),
  중앙값 = round(sapply(df[num_cols], median), 2),
  최소   = round(sapply(df[num_cols], min), 2),
  최대   = round(sapply(df[num_cols], max), 2),
  왜도   = round(sapply(df[num_cols], skewness), 2),
  row.names = NULL
)
print(desc)
cat("→ gdpPercap 왜도", round(skewness(df$gdpPercap),2),
    ", pop 왜도", round(skewness(df$pop),2), "로 강한 우편향 → log 변환 필요\n\n")

# ---- 3. 분포: 히스토그램 ---------------------------------------------------
save_png("02_hist_lifeExp.png")
hist(df$lifeExp, breaks = 30, col = "steelblue", border = "white",
     main = "기대수명(lifeExp) 분포", xlab = "기대수명(세)", ylab = "빈도")
abline(v = c(mean(df$lifeExp), median(df$lifeExp)), col = c("red","darkgreen"), lwd = 2, lty = 2)
legend("topleft", c("평균","중앙값"), col = c("red","darkgreen"), lwd = 2, lty = 2, bty = "n")
dev.off()

save_png("03_hist_gdpPercap_log.png")
hist(log10(df$gdpPercap), breaks = 30, col = "darkorange", border = "white",
     main = "1인당 GDP 분포 (log10)", xlab = "log10(gdpPercap)", ylab = "빈도")
dev.off()

# ---- 4. 대륙별 기대수명: 비가중 vs 인구가중 (2007 단면) --------------------
latest  <- 2007
df_l    <- df[df$year == latest, ]
cat("---- 4. 대륙별 기대수명 (", latest, ", 비가중 vs 인구가중) ----\n", sep = "")
unw <- aggregate(lifeExp ~ continent, df_l, mean)
wt  <- aggregate(cbind(lifeExp, pop) ~ continent, df_l,
                 FUN = function(x) x)  # placeholder, 아래서 직접 계산
wtm <- sapply(split(df_l, df_l$continent),
              function(d) weighted.mean(d$lifeExp, d$pop))
comp <- data.frame(continent = unw$continent,
                   비가중평균 = round(unw$lifeExp, 1),
                   인구가중평균 = round(wtm[unw$continent], 1))
comp$차이 <- round(comp$인구가중평균 - comp$비가중평균, 1)
comp <- comp[order(-comp$비가중평균), ]
print(comp, row.names = FALSE)
cat("→ 차이가 큰 대륙은 인구대국과 소국 간 수명 격차가 큼을 의미\n\n")

save_png("04_box_lifeExp_by_continent_2007.png")
par(mar = c(5, 6, 4, 2))
boxplot(lifeExp ~ continent, data = df_l, horizontal = TRUE, las = 1,
        col = "lightgreen", main = paste0("대륙별 기대수명 분포 (", latest, ", ",
        nrow(df_l), "개국)"), xlab = "기대수명(세)", ylab = "")
dev.off()

# ---- 5. 추이 분석: 균형 패널에서만 (구성편향 제거) -------------------------
cat("---- 5. 대륙별 평균 기대수명 추이 (균형패널 ", length(bal_countries),
    "개국, 1952→2007) ----\n", sep = "")
trend <- aggregate(lifeExp ~ continent + year, data = bal, FUN = mean)
chg <- merge(trend[trend$year == 1952, c("continent","lifeExp")],
             trend[trend$year == 2007, c("continent","lifeExp")],
             by = "continent", suffixes = c("_1952","_2007"))
chg$증가폭 <- round(chg$lifeExp_2007 - chg$lifeExp_1952, 1)
chg$lifeExp_1952 <- round(chg$lifeExp_1952, 1)
chg$lifeExp_2007 <- round(chg$lifeExp_2007, 1)
print(chg[order(-chg$증가폭), ], row.names = FALSE)
cat("(주의: 동일 국가집합 비교이므로 이전 버전 1950 vs 2007 수치와 다름이 정상)\n\n")

save_png("05_trend_lifeExp_balanced.png")
conts <- sort(unique(trend$continent))
pal   <- c("#1b9e77","#d95f02","#7570b3","#e7298a","#66a61e","#e6ab02")
cols  <- pal[seq_along(conts)]
plot(NA, xlim = range(trend$year), ylim = range(trend$lifeExp),
     xlab = "연도", ylab = "평균 기대수명(세)",
     main = paste0("대륙별 평균 기대수명 추이 (균형패널 ", length(bal_countries), "개국)"))
for (i in seq_along(conts)) {
  sub <- trend[trend$continent == conts[i], ]; sub <- sub[order(sub$year), ]
  lines(sub$year, sub$lifeExp, col = cols[i], lwd = 2.5)
  points(sub$year, sub$lifeExp, col = cols[i], pch = 19, cex = 0.6)
}
legend("bottomright", legend = conts, col = cols, lwd = 2.5, bty = "n")
dev.off()

# ---- 6. 시계열 이상치: 최대 기대수명 급락 (균형패널) ----------------------
cat("---- 6. 기대수명 급락 사건 탐지 (직전 시점 대비, 균형패널) ----\n")
bal$d_life <- ave(bal$lifeExp, bal$country, FUN = function(v) c(NA, diff(v)))
drops <- bal[!is.na(bal$d_life), ]
drops <- drops[order(drops$d_life), c("country","continent","year","lifeExp","d_life")]
drops$d_life <- round(drops$d_life, 1)
cat("기대수명이 가장 크게 감소한 상위 8개 사례:\n")
print(head(drops, 8), row.names = FALSE)
cat("→ 전쟁/학살(르완다 1994 등)·기근·HIV 등 충격 구간으로 추정\n\n")

# ---- 7. 상관/회귀: GDP ~ 기대수명 + 시간에 따른 상관 변화 -----------------
cat("---- 7. 1인당 GDP ~ 기대수명 관계 ----\n")
fit <- lm(lifeExp ~ log10(gdpPercap), data = df_l)
cat("회귀식(2007): lifeExp =", round(coef(fit)[1],1), "+",
    round(coef(fit)[2],1), "* log10(gdpPercap)\n")
cat("결정계수 R² =", round(summary(fit)$r.squared, 3),
    "(상관계수 r =", round(cor(log10(df_l$gdpPercap), df_l$lifeExp), 3), ")\n")
cat("원본 r =", round(cor(df_l$gdpPercap, df_l$lifeExp), 3),
    "→ log 변환 시 관계가 뚜렷해짐(로그-선형)\n")
cor_by_year <- sapply(std_years, function(y){
  d <- bal[bal$year == y, ]; cor(log10(d$gdpPercap), d$lifeExp) })
cat("연도별 상관계수(균형패널):", paste0(std_years, "=", round(cor_by_year,2),
    collapse = " "), "\n\n")

save_png("06_scatter_gdp_lifeExp.png")
plot(df_l$gdpPercap, df_l$lifeExp, log = "x", pch = 19, col = rgb(0.2,0.4,0.8,0.6),
     xlab = "1인당 GDP (log scale)", ylab = "기대수명(세)",
     main = paste0("1인당 GDP vs 기대수명 (", latest, ")"))
xseq <- 10^seq(log10(min(df_l$gdpPercap)), log10(max(df_l$gdpPercap)), length = 100)
lines(xseq, predict(fit, data.frame(gdpPercap = xseq)), col = "red", lwd = 2)
legend("bottomright", paste0("R² = ", round(summary(fit)$r.squared,2)), bty = "n")
dev.off()

save_png("07_corr_by_year.png")
plot(std_years, cor_by_year, type = "b", pch = 19, lwd = 2, col = "purple",
     ylim = c(0, 1), xlab = "연도", ylab = "상관계수 r",
     main = "GDP-기대수명 상관계수의 시간적 변화 (균형패널)")
dev.off()

# ---- 8. 상/하위 국가 (2007) ------------------------------------------------
cat("---- 8. 2007년 기대수명 상위/하위 5개국 ----\n")
ord <- df_l[order(-df_l$lifeExp), c("country","continent","lifeExp","gdpPercap")]
ord$gdpPercap <- round(ord$gdpPercap)
cat("[상위 5]\n"); print(head(ord,5), row.names = FALSE)
cat("[하위 5]\n"); print(tail(ord,5), row.names = FALSE)
cat("\n")

# ---- 9. 인구 분석 (이전 버전 미분석) ---------------------------------------
cat("---- 9. 인구(pop) 분석 (균형패널 기준) ----\n")
pop_tot <- aggregate(pop ~ year, bal, sum)
g <- round((pop_tot$pop[pop_tot$year==2007] / pop_tot$pop[pop_tot$year==1952] - 1) * 100)
cat("균형패널 총인구 1952→2007 증가율:", g, "%\n")
top_pop <- df_l[order(-df_l$pop), c("country","pop")][1:5, ]
top_pop$pop <- format(top_pop$pop, big.mark = ",")
cat("2007년 인구 상위 5개국:\n"); print(top_pop, row.names = FALSE)
cat("\n")

save_png("08_pop_growth.png")
plot(pop_tot$year, pop_tot$pop/1e9, type = "b", pch = 19, lwd = 2, col = "darkred",
     xlab = "연도", ylab = "총인구 (십억)",
     main = paste0("균형패널 ", length(bal_countries), "개국 총인구 추이"))
dev.off()

cat("생성된 그래프 파일:\n")
cat(paste0("  ", list.files(fig_dir, pattern = "\\.png$", full.names = TRUE)), sep = "\n")
cat("\n\n================ EDA 끝 ================\n")
