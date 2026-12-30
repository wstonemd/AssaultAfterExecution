# R/03_BuildStacks.R
# フェーズ2:スタックの判定(日付だけを使う。SAP 第3・4・10・11節)。判定の本体は R/fn_StacksCells.R
# - 読むのは reference/execution_dates.csv だけ。cases.rds、facility_day.rds、canonical は読まない
# - 施設の条件(SAP 第5節)は症例データが必要なので、ここでは適用しない
# 実行: Rscript --vanilla R/03_BuildStacks.R   (base R のみ)

ex <- read.csv("reference/execution_dates.csv", fileEncoding = "UTF-8", check.names = FALSE,
               stringsAsFactors = FALSE, colClasses = "character")
need <- c("執行日", "公表日", "曜日", "執行人数", "氏名公表", "用途", "出典の種類", "出典URL", "確認", "備考")
stopifnot(identical(names(ex), need))
ex$d <- as.Date(ex[["執行日"]])
stopifnot(!anyNA(ex$d), !anyDuplicated(ex$d), !is.unsorted(ex$d),
          all(ex$d >= as.Date("2006-10-01") & ex$d <= as.Date("2024-12-31")))
wl <- c("日", "月", "火", "水", "木", "金", "土")
stopifnot(all(ex[["曜日"]] == wl[as.POSIXlt(ex$d)$wday + 1]))
stopifnot(all(ex[["用途"]] %in% c("イベント", "重なりの判定のみ")),
          all((ex[["用途"]] == "イベント") == (ex$d >= as.Date("2007-12-01"))))
cat("執行日:", nrow(ex), "日 / うちイベント", sum(ex[["用途"]] == "イベント"),
    "/ 重なりの判定のみ", sum(ex[["用途"]] != "イベント"), "\n")
cat("出典で確認できていない行:", sum(ex[["確認"]] != "確認済"), "\n")

source("R/fn_StacksCells.R")
ev <- ex$d[ex[["用途"]] == "イベント"]
fmt <- function(x) if (length(x)) paste(format(x), collapse = " ") else ""
# イベントどうしと、氏名公表前の執行(重なりの判定のみ)を使って判定する
st <- judge_stacks(ev, block_other = ex$d[ex[["用途"]] != "イベント"])
st$exec_wday <- wl[as.POSIXlt(st$exec_date)$wday + 1]
st$control_wday <- ifelse(is.na(st$control_date), NA, wl[as.POSIXlt(st$control_date)$wday + 1])

options(width = 250)
cat("\n== 2月29日の執行 ==\n")
if (any(st$feb29)) print(st[st$feb29, c("stack", "exec_date")], row.names = FALSE) else cat("なし\n")
cat("\n== スタックの仮判定(基本の窓) ==\n")
print(st[, c("stack", "exec_date", "exec_wday", "control_date", "control_wday", "era", "base_ok", "reason")], row.names = FALSE)
cat("\n== 延長した窓と事前トレンド ==\n")
print(st[, c("stack", "exec_date", "base_ok", "ext7_ok", "ext7_reason", "ext14_ok", "ext14_reason", "pretrend_ok", "pretrend_reason")], row.names = FALSE)
cat("\n== 数 ==\n")
cat("イベント:", nrow(st), " 使える:", sum(st$base_ok, na.rm = TRUE), " 除外:", sum(!st$base_ok, na.rm = TRUE),
    " 未判定(2月29日):", sum(is.na(st$base_ok)), "\n")
cat("使えるスタックの Era 別\n"); print(table(st$era[which(st$base_ok)], useNA = "ifany"))
cat("除外の内訳(重複あり): Era の期間 =", sum(!st$era_ok, na.rm = TRUE),
    " 重なり =", sum(grepl("重なり", st$reason)), " 両方 =", sum(!st$era_ok & grepl("重なり", st$reason), na.rm = TRUE), "\n")
for (v in c("ext7_ok", "ext14_ok", "pretrend_ok")) {
  cat(v, ": 使える", sum(st[[v]], na.rm = TRUE), " Era別:"); print(table(st$era[which(st[[v]])]))
}
cat("\nEra2 で使えるスタックの執行日:", fmt(st$exec_date[which(st$base_ok & st$era == "Era2")]), "\n")

# 指定された値との照合(SAP 第1.4版の確定時の値)
stopifnot(sum(st$base_ok) == 24, sum(st$base_ok & st$era %in% "Era1") == 22, sum(st$base_ok & st$era %in% "Era2") == 2,
          sum(st$ext7_ok) == 23, sum(st$ext14_ok) == 19, sum(st$pretrend_ok) == 22)
cat("指定値(主解析 24、7-13日目 23、14-27日目 19、事前トレンド 22)と一致\n")
write.csv(st, "reference/stacks_provisional.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("出力: reference/stacks_provisional.csv(日付だけの判定結果。症例データは含まない)\n")
