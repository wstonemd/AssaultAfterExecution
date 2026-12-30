# R/04_BuildCells.R
# 執行日の結合、施設の条件の適用、解析用のセルデータの作成(SAP 第3・5・8・10・11節)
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
source("R/fn_StacksCells.R")
cnt <- CELL_COUNTS; periods <- CELL_PERIODS
stopifnot(all(cnt %in% names(fd)))
ok <- st$base_ok
use <- list(main = st$base_ok[ok], ext7 = st$ext7_ok[ok], ext14 = st$ext14_ok[ok], pretrend = st$pretrend_ok[ok])
bc <- build_cells(fd, st[ok, ], hol, use)          # セルの作成の本体は R/fn_StacksCells.R
cells <- bc$cells
nfac <- integer(nrow(st)); nfac[ok] <- bc$nfac
for (k in names(cells)) {
  attr(cells[[k]], "meta") <- list(created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), sap = "第2.4版",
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
             期間の数 = length(periods[[k]]),
             # 事前トレンドは、0〜6日目を加える前の合計を報告済みなので、差から前後別の件数が分かってしまう。表示しない
             第三者行為_全セル合計 = if (k == "pretrend") NA else sum(d$n_assault),
             全外傷_全セル合計 = if (k == "pretrend") NA else sum(d$n_all), check.names = FALSE)
}))
cat("\n== 延長した窓と事前トレンド:スタック数と、全セルを合わせた件数 ==\n")
print(other, row.names = FALSE)

saveRDS(list(per_stack = per_stack, overall = overall, other = other,
             created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")), file.path(data_dir, "cells_summary.rds"))
cat("\n出力:", file.path(data_dir, paste0("cells_", c(names(cells), "summary"), ".rds")), sep = "\n  ")
cat("\n")
