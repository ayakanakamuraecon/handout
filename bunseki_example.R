# seminar_bunseki.html で使う架空の都道府県データ（n = 47）と、掲載している数値を作るスクリプト
# 実在の統計ではない。サイトには公開しない。

set.seed(2026)
n <- 47
college <- round(rnorm(n, 45, 7), 1)                                  # 大卒割合（%）
manuf   <- round(rnorm(n, 18, 5), 1)                                  # 製造業就業者割合（%）
it      <- round(20 + 1.6 * college + rnorm(n, 0, 9), 1)              # 就業者1人あたりIT投資額（万円）
prod    <- round(250 + 1.2 * it + 4 * college + 3 * manuf + rnorm(n, 0, 32))  # 労働生産性（万円）
df <- data.frame(prod, it, college, manuf)

stats <- t(sapply(df, function(x) c(mean = mean(x), sd = sd(x), min = min(x), max = max(x), n = length(x))))
print(round(stats, 1))
print(round(cor(df), 2))

models <- list(lm(prod ~ it, df), lm(prod ~ it + college, df), lm(prod ~ it + college + manuf, df))
for (m in models) {
  print(round(summary(m)$coefficients, 4))
  cat("R2", round(summary(m)$r.squared, 3), "adjR2", round(summary(m)$adj.r.squared, 3), "N", nobs(m), "\n\n")
}

# 散布図の座標（SVG用）
x <- function(v) round(60 + (v - 60) / (130 - 60) * 340, 1)
y <- function(v) round(230 - (v - 450) / (750 - 450) * 210, 1)
cat(sprintf('<circle cx="%s" cy="%s" r="3.5"/>', x(df$it), y(df$prod)), sep = "\n")
cf <- coef(models[[1]])
cat("line", x(range(df$it)), y(cf[1] + cf[2] * range(df$it)), "\n")
cat("range", range(df$it), range(df$prod), "\n")
