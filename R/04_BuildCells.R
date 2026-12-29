# R/04_BuildCells.R
# フェーズ2後半:執行日の結合、施設の条件の適用、解析用のセルデータの作成(SAP 第1.4版 第3・5・8・10・11節)
# 入力:データフォルダの facility_day.rds、reference/stacks_provisional.csv、reference/holidays.csv
#       canonical は読まない
# 出力:データフォルダの cells_main.rds、cells_ext7.rds、cells_ext14.rds、cells_pretrend.rds、cells_summary.rds
# 注意(SAP 第15節):画面とログには、4セルを合わせた値と施設数だけを出す。
#       執行年・前年、前・後に分けた件数は、どこにも出さない。
# 実行: Rscript R/04_BuildCells.R   (base R のみ)

data_dir <- path.expand("~/Dropbox/Datahouse/AssaultAfterExecution")
fd <- readRDS(file.path(data_dir, "facility_day.rds"))
st <- read.csv("reference/stacks_provisional.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
st$exec_date <- as.Date(st$exec_date); st$control_date <- as.Date(st$control_date)
hol <- as.Date(read.csv("reference/holidays.csv", fileEncoding = "UTF-8", check.names = FALSE,
                        stringsAsFactors = FALSE)[["日付"]])
stopifnot(sum(st$base_ok) == 24, sum(st$ext7_ok) == 23, sum(st$ext14_ok) == 19, sum(st$pretrend_ok) == 22,
          !anyNA(hol), !anyDuplicated(hol))
cnt <- c("n_all", "n_assault", "n_accident", "n_assault_iss16", "n_assault_died", "n_assault_stabgun")
stopifnot(all(cnt %in% names(fd)))
fd$dn <- as.integer(fd$injury_date)

# 期間の定義(0日目からの日数)
periods <- list(
  main     = list(pre = -7:-1, post = 0:6),
  ext7     = list(pre = -7:-1, post7_13 = 7:13),
  ext14    = list(pre = -7:-1, post14_27 = 14:27),
  pretrend = list(wk_m4 = -28:-22, wk_m3 = -21:-15, wk_m2 = -14:-8, wk_m1 = -7:-1))
use <- list(main = st$base_ok, ext7 = st$ext7_ok, ext14 = st$ext14_ok, pretrend = st$pretrend_ok)

# 1つのスタック・1つの年(執行年または前年)について、0日目 d0 の前後 -28〜27 日の施設×日を取り出す
slice <- function(era, d0) {
  x <- fd[fd$era == era & fd$dn >= as.integer(d0) - 28L & fd$dn <= as.integer(d0) + 27L, ]
  x$off <- x$dn - as.integer(d0)
  x
}
# 施設の条件(SAP 第5節):-28〜-1 日目と 0〜27 日目の両方に全外傷の登録が1件以上
qualifies <- function(x) intersect(unique(x$facility[x$off < 0 & x$n_all > 0]),
                                   unique(x$facility[x$off >= 0 & x$n_all > 0]))

out <- list(main = NULL, ext7 = NULL, ext14 = NULL, pretrend = NULL)
nfac <- integer(nrow(st))
for (i in which(st$base_ok)) {
  arms <- list(exec = st$exec_date[i], control = st$control_date[i])
  sl <- lapply(arms, function(d0) slice(st$era[i], d0))
  fac <- sort(Reduce(intersect, lapply(sl, qualifies)))      # 執行年と前年の両方で条件を満たす施設
  nfac[i] <- length(fac)
  for (k in names(periods)) if (use[[k]][i]) for (a in names(arms)) for (p in names(periods[[k]])) {
    offs <- periods[[k]][[p]]
    x <- sl[[a]]; x <- x[x$off %in% offs & x$facility %in% fac, ]
    m <- matrix(0L, length(fac), length(cnt), dimnames = list(fac, cnt))   # 0件のセルも残す
    if (nrow(x)) { s <- rowsum(as.matrix(x[, cnt]), x$facility); m[rownames(s), ] <- s }
    out[[k]][[length(out[[k]]) + 1L]] <- data.frame(
      stack = st$stack[i], exec_date = st$exec_date[i], era = st$era[i], facility = fac,
      arm = a, period = p, year = as.integer(format(arms[[a]], "%Y")),          # 暦年は0日目の年
      days = length(offs), holidays = sum((arms[[a]] + offs) %in% hol),
      m, row.names = NULL, stringsAsFactors = FALSE)
  }
}
cells <- lapply(out, function(l) do.call(rbind, l))
for (k in names(cells)) {
  attr(cells[[k]], "meta") <- list(created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), sap = "第1.4版",
                                   periods = periods[[k]], input = attr(fd, "meta"))
  saveRDS(cells[[k]], file.path(data_dir, paste0("cells_", k, ".rds")))
}

# ---- ここから下は、4セル(全期間・両年)を合わせた値だけを出す ----
tot <- function(d, by) { s <- rowsum(as.matrix(d[, cnt]), d[[by]]); data.frame(key = rownames(s), s, row.names = NULL) }
m <- cells$main
per_stack <- merge(data.frame(stack = st$stack[st$base_ok], exec_date = format(st$exec_date[st$base_ok]),
                              era = st$era[st$base_ok], facilities = nfac[st$base_ok]),
                   transform(tot(m, "stack"), stack = as.integer(key), key = NULL), by = "stack")
stopifnot(all(table(m$stack)[as.character(per_stack$stack)] == per_stack$facilities * 4L))
cat("== 主解析:スタックごとの施設数と、4セルを合わせた件数 ==\n")
print(per_stack, row.names = FALSE)

prec <- function(label, d) {
  T <- sum(d$n_assault); se <- 4 / sqrt(T)
  data.frame(範囲 = label, スタック = length(unique(d$stack)), 施設延べ = nrow(d) / 4L,
             施設実数 = length(unique(d$facility)), t(colSums(d[, cnt])),
             se = round(se, 4), ci_lo = round(exp(-1.96 * se), 3), ci_hi = round(exp(1.96 * se), 3),
             ni_point = round(0.909 * exp(1.96 * se), 3), check.names = FALSE)
}
overall <- rbind(prec("全体", m), prec("Era1", m[m$era == "Era1", ]), prec("Era2", m[m$era == "Era2", ]))
cat("\n== 主解析:全体と Era 別の4セル合計と、達成できる精度の見込み(se = 4/sqrt(T)) ==\n")
print(overall, row.names = FALSE)
cat("\n== 主解析:セルの行数 =", nrow(m), " 第三者行為が0件のセルの割合 =", round(100 * mean(m$n_assault == 0), 1), "% ==\n")
cat("   祝日を1日以上含むセルを持つスタックの数 =", length(unique(m$stack[m$holidays > 0])), "\n")

other <- do.call(rbind, lapply(c("ext7", "ext14", "pretrend"), function(k) {
  d <- cells[[k]]
  data.frame(データ = k, スタック = length(unique(d$stack)), Era1 = length(unique(d$stack[d$era == "Era1"])),
             Era2 = length(unique(d$stack[d$era == "Era2"])), セルの行数 = nrow(d),
             期間の数 = length(periods[[k]]), 第三者行為_全セル合計 = sum(d$n_assault),
             全外傷_全セル合計 = sum(d$n_all), check.names = FALSE)
}))
cat("\n== 延長した窓と事前トレンド:スタック数と、全セルを合わせた件数 ==\n")
print(other, row.names = FALSE)

saveRDS(list(per_stack = per_stack, overall = overall, other = other,
             created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")), file.path(data_dir, "cells_summary.rds"))
cat("\n出力:", file.path(data_dir, paste0("cells_", c(names(cells), "summary"), ".rds")), sep = "\n  ")
cat("\n")
