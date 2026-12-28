# R/02_Phase1_Descriptive.R
# フェーズ1:執行日を使わない集計(SAP 第1.3版 第12節・第14節)
# 症例の流れは「全登録 → 受傷日あり → Era の期間内」。転院は除かない(件数は記録として示す)
# 入力:データフォルダの cases.rds(R/01_PrepareDataset.R の出力)
# 出力:集計値を標準出力に出す。照合用の主要件数を phase1_key_counts.rds に保存する(集計値のみ)
# 実行: Rscript R/02_Phase1_Descriptive.R

data_dir <- path.expand("~/Dropbox/Datahouse/AssaultAfterExecution")
cases <- readRDS(file.path(data_dir, "cases.rds"))
cat("入力 cases.rds 作成:", attr(cases, "meta")$created, " SAP:", attr(cases, "meta")$sap, "\n")
eras <- c("Era1", "Era2")
grp <- list("全外傷" = rep(TRUE, nrow(cases)), "第三者行為" = cases$assault, "不慮の事故" = cases$accident)
hd <- function(x) cat("\n\n==================== ", x, " ====================\n", sep = "")

# ---- 1. 症例の流れ ----
hd("1. 症例の流れ")
flow <- NULL
for (e in eras) for (g in names(grp)) {
  k <- cases$era == e & grp[[g]]
  s2 <- k & !is.na(cases$injury_date)
  s3 <- s2 & cases$in_period
  flow <- rbind(flow, data.frame(era = e, group = g, all = sum(k),
                                 date_missing = sum(k & is.na(cases$injury_date)),
                                 with_date = sum(s2), out_of_period = sum(s2 & !cases$in_period),
                                 in_period = sum(s3), transfer_in_period = sum(s3 & cases$transfer)))
}
print(flow, row.names = FALSE)
stopifnot(all(flow$in_period == sapply(seq_len(nrow(flow)), function(i)
  sum(cases$era == flow$era[i] & grp[[flow$group[i]]] & cases$eligible))))

# ---- 2. 受傷日が使えずに外れた第三者行為症例 ----
hd("2. 受傷日が使えずに外れた第三者行為症例")
a <- cases$assault
unusable <- data.frame(
  era = eras,
  all = sapply(eras, function(e) sum(a & cases$era == e)),
  date_missing = sapply(eras, function(e) sum(a & cases$era == e & is.na(cases$injury_date))),
  out_of_period = sapply(eras, function(e) sum(a & cases$era == e & !is.na(cases$injury_date) & !cases$in_period)))
unusable$unusable_total <- unusable$date_missing + unusable$out_of_period
print(unusable, row.names = FALSE)
oop <- a & !is.na(cases$injury_date) & !cases$in_period
cat("\n期間外の内訳(受傷年)\n")
print(table(era = cases$era[oop], year = format(cases$injury_date[oop], "%Y")))
cat("\n参考:Era2 の第三者行為(解析対象)のうち、推定フラグ・不明フラグあり\n")
k <- cases$era == "Era2" & cases$assault & cases$eligible
print(table(不明 = cases$date_unknown[k], 推定 = cases$date_approx[k]))

# 以降は解析対象のみ
el <- cases[cases$eligible, ]
el$year <- as.integer(format(el$injury_date, "%Y"))
el$month <- as.integer(format(el$injury_date, "%m"))
wl <- c("日", "月", "火", "水", "木", "金", "土")
el$wday <- factor(wl[as.POSIXlt(el$injury_date)$wday + 1], levels = wl)   # 曜日は受傷日から作る

# ---- 3. 年別・月別・曜日別 ----
hd("3. 第三者行為と不慮の事故:年別・月別・曜日別(解析対象)")
for (v in c("year", "month", "wday")) for (e in eras) {
  k <- el$era == e
  t <- cbind("全外傷" = table(el[[v]][k]),
             "第三者行為" = table(factor(el[[v]][k & el$assault], levels = names(table(el[[v]][k])))),
             "不慮の事故" = table(factor(el[[v]][k & el$accident], levels = names(table(el[[v]][k])))))
  t <- cbind(t, "第三者行為の割合(%)" = round(100 * t[, 2] / t[, 1], 2))
  cat("\n[", e, "] ", v, "\n", sep = ""); print(t)
}
assault_year <- as.data.frame(table(era = el$era[el$assault], year = el$year[el$assault]), stringsAsFactors = FALSE)
assault_year <- assault_year[assault_year$Freq > 0, ]

# ---- 4. 副次アウトカムの年別件数 ----
hd("4. 第三者行為の副次アウトカム:年別(解析対象)")
for (e in eras) {
  k <- el$era == e & el$assault
  yl <- sort(unique(el$year[k]))
  f <- function(x) as.vector(table(factor(el$year[k & x], levels = yl)))
  t <- data.frame(year = yl, assault = f(TRUE), iss16 = f(el$iss16), iss_missing = f(is.na(el$iss)),
                  died = f(el$died), outcome_missing = f(is.na(el$raw_outcome)),
                  stab = f(el$stab), gun = f(el$gun), stab_or_gun = f(el$stab_or_gun),
                  mechanism_missing = f(is.na(el$raw_stab)))
  cat("\n[", e, "]\n", sep = ""); print(t, row.names = FALSE)
  cat("合計\n"); print(colSums(t[, -1]))
}

# ---- 5. 日次件数の分布 ----
hd("5. 日次件数の分布(全施設の合計。Era1 は 2007-01-01 以降)")
rng <- list(Era1 = as.Date(c("2007-01-01", "2018-12-31")), Era2 = as.Date(c("2019-01-01", "2024-12-31")))
series <- list("第三者行為" = el$assault, "不慮の事故" = el$accident, "全外傷" = rep(TRUE, nrow(el)),
               "第三者行為・ISS16以上" = el$assault & el$iss16, "第三者行為・院内死亡" = el$assault & el$died,
               "第三者行為・刺創銃創" = el$assault & el$stab_or_gun)
daily_vec <- function(e, sel, from = rng[[e]][1], to = rng[[e]][2]) {
  days <- seq(from, to, by = "day")
  as.vector(table(factor(format(el$injury_date[el$era == e & sel]), levels = format(days))))
}
dist <- NULL
for (e in eras) for (sname in names(series)) {
  x <- daily_vec(e, series[[sname]])
  w <- colSums(matrix(x[seq_len(7 * (length(x) %/% 7))], nrow = 7))   # 重ならない7日ごとの合計
  dist <- rbind(dist, data.frame(era = e, series = sname, days = length(x), total = sum(x),
                                 mean = mean(x), var = var(x), var_mean_ratio = var(x) / mean(x),
                                 pct_zero_days = 100 * mean(x == 0), max = max(x),
                                 mean_7d = mean(w), var_mean_ratio_7d = var(w) / mean(w)))
}
print(cbind(dist[, 1:4], round(dist[, -(1:4)], 3)), row.names = FALSE)
cat("\n第三者行為の日次件数の度数分布\n")
for (e in eras) { cat("[", e, "]\n", sep = ""); print(table(daily_vec(e, el$assault))) }
cat("\n参考:第三者行為の年別の日次平均と、年内の分散÷平均\n")
for (e in eras) {
  ys <- as.integer(format(rng[[e]][1], "%Y")):as.integer(format(rng[[e]][2], "%Y"))
  t <- t(sapply(ys, function(y) { x <- daily_vec(e, el$assault, as.Date(paste0(y, "-01-01")), as.Date(paste0(y, "-12-31")))
    c(year = y, mean = round(mean(x), 3), per_7d = round(7 * mean(x), 2), var_mean_ratio = round(var(x) / mean(x), 3)) }))
  cat("[", e, "]\n", sep = ""); print(t)
}

# ---- 6. 施設 ----
hd("6. 年別の登録施設数と、施設ごとの登録期間(解析対象)")
for (e in eras) {
  k <- el$era == e
  cat("\n[", e, "] 施設数 =", length(unique(el$facility[k])), "\n")
  fy <- unique(el[k, c("facility", "year")])
  fa <- unique(el[k & el$assault, c("facility", "year")])
  yl <- sort(unique(fy$year))
  print(data.frame(year = yl, facilities = as.vector(table(factor(fy$year, levels = yl))),
                   facilities_with_assault = as.vector(table(factor(fa$year, levels = yl)))), row.names = FALSE)
  first <- tapply(el$injury_date[k], el$facility[k], min); last <- tapply(el$injury_date[k], el$facility[k], max)
  n <- tapply(k[k], el$facility[k], sum); nyr <- tapply(el$year[k], el$facility[k], function(z) length(unique(z)))
  q <- function(x) round(quantile(x, c(0, .1, .25, .5, .75, .9, 1)), 1)
  cat("最初の登録から最後の登録までの年数\n"); print(q((last - first + 1) / 365.25))
  cat("登録のあった暦年の数\n"); print(q(nyr))
  cat("施設あたりの症例数\n"); print(q(n))
  cat("最初の登録の年\n"); print(table(format(as.Date(first, origin = "1970-01-01"), "%Y")))
  cat("最後の登録の年\n"); print(table(format(as.Date(last, origin = "1970-01-01"), "%Y")))
}

# ---- 7. 精度の見込み ----
hd("7. 精度の見込み(施設の条件を適用する前の値)")
x1 <- daily_vec("Era1", el$assault); x2 <- daily_vec("Era2", el$assault); xb <- c(x1, x2)
base <- list("Era1(2007-2018)" = x1, "Era2(2019-2024)" = x2, "両Era(2007-2024)" = xb)
K <- c(10, 15, 20, 22, 25, 27)
prec <- NULL
for (b in names(base)) {
  x <- base[[b]]; m7 <- 7 * mean(x); phi <- var(x) / mean(x)
  for (k in K) {
    N <- m7 * k; se <- 2 / sqrt(N); se2 <- se * sqrt(phi)
    prec <- rbind(prec, data.frame(base = b, mean_7d = m7, var_mean_ratio = phi, stacks = k, N = N,
      se = se, ci_lo = exp(-1.96 * se), ci_hi = exp(1.96 * se), ni_point = 0.909 * exp(1.96 * se),
      se_od = se2, ci_lo_od = exp(-1.96 * se2), ci_hi_od = exp(1.96 * se2), ni_point_od = 0.909 * exp(1.96 * se2)))
  }
}
print(cbind(prec[, 1, drop = FALSE], round(prec[, -1], 3)), row.names = FALSE)
cat("\nse = 2/sqrt(N)。ci = 率比1のときの95%信頼区間。ni_point = 非劣性が示されるのに必要な点推定値。\n")
cat("_od は標準誤差に sqrt(日次の分散÷平均)を掛けた参考値。\n")

# ---- 照合用の主要件数(集計値のみ) ----
saveRDS(list(flow = flow, unusable = unusable, assault_year = assault_year,
             created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
        file.path(data_dir, "phase1_key_counts.rds"))
cat("\n照合用の主要件数を保存:", file.path(data_dir, "phase1_key_counts.rds"), "\n")
