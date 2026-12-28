# R/03_BuildStacks.R
# フェーズ2:スタックの判定(日付だけを使う。SAP 第1.4版 第3・4・10・11節)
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

all_d <- ex$d
ev <- ex$d[ex[["用途"]] == "イベント"]

# Era の期間(SAP 第2・4節)。Era1 に下限は置かない
era_of <- function(from, to) {
  if (to <= as.Date("2018-12-31")) "Era1"
  else if (from >= as.Date("2019-01-01") && to <= as.Date("2024-12-31")) "Era2"
  else NA_character_
}
# 窓 [a, b] に、執行日 e からその6日後までの期間が重なる「別の」執行日(self を除く)
hits <- function(a, b, self) { e <- all_d[all_d != self]; e[e <= b & e + 6 >= a] }
fmt <- function(x) if (length(x)) paste(format(x), collapse = " ") else ""

rows <- lapply(seq_along(ev), function(i) {
  d <- ev[i]
  md <- format(d, "%m-%d")
  feb29 <- md == "02-29"
  ctl <- if (feb29) as.Date(NA) else as.Date(paste0(as.integer(format(d, "%Y")) - 1L, "-", md))
  r <- list(stack = i, exec_date = d, control_date = ctl, feb29 = feb29)
  if (feb29) return(c(r, list(era = NA, era_ok = NA, base_ok = NA)))
  e_exec <- era_of(d - 28, d + 27); e_ctl <- era_of(ctl - 28, ctl + 27)
  era_ok <- !is.na(e_exec) && !is.na(e_ctl) && e_exec == e_ctl
  w <- list("執行年・前" = hits(d - 7, d - 1, d),   "執行年・後" = hits(d, d + 6, d),
            "前年・前"   = hits(ctl - 7, ctl - 1, d), "前年・後"   = hits(ctl, ctl + 6, d))
  x7  <- list("執行年・7-13日"  = hits(d + 7, d + 13, d),  "前年・7-13日"  = hits(ctl + 7, ctl + 13, d))
  x14 <- list("執行年・14-27日" = hits(d + 14, d + 27, d), "前年・14-27日" = hits(ctl + 14, ctl + 27, d))
  xpt <- list("執行年・-28〜-8日" = hits(d - 28, d - 8, d), "前年・-28〜-8日" = hits(ctl - 28, ctl - 8, d))
  why <- function(l) paste(unlist(lapply(names(l), function(n) if (length(l[[n]]))
    paste0(n, "の窓に重なり(相手 ", fmt(l[[n]]), ")"))), collapse = ";")
  era_reason <- if (era_ok) "" else paste0("Era の期間に収まらない(執行年 ",
    ifelse(is.na(e_exec), "境界を越える", e_exec), "、前年 ", ifelse(is.na(e_ctl), "境界を越える", e_ctl), ")")
  ov <- length(unlist(w)) > 0
  o7 <- length(unlist(x7)) > 0; o14 <- length(unlist(x14)) > 0; opt <- length(unlist(xpt)) > 0
  c(r, list(
    era = if (era_ok) e_exec else NA_character_, era_ok = era_ok, base_ok = era_ok && !ov,
    reason = paste(c(era_reason, why(w))[nzchar(c(era_reason, why(w)))], collapse = ";"),
    # 延長した窓と事前トレンド:主解析で用いるスタックに限り、その窓に重なりがないもの(SAP 第10・11節)
    ext7_ok = era_ok && !ov && !o7,   ext7_reason = why(x7),
    ext14_ok = era_ok && !ov && !o14, ext14_reason = why(x14),
    pretrend_ok = era_ok && !ov && !opt, pretrend_reason = why(xpt)))
})
st <- do.call(rbind, lapply(rows, function(r) {
  r <- r[c("stack", "exec_date", "control_date", "feb29", "era", "era_ok", "base_ok", "reason",
           "ext7_ok", "ext7_reason", "ext14_ok", "ext14_reason", "pretrend_ok", "pretrend_reason")]
  r <- lapply(r, function(v) if (is.null(v)) NA else v)
  data.frame(r, stringsAsFactors = FALSE)
}))
st$exec_date <- as.Date(st$exec_date, origin = "1970-01-01")
st$control_date <- as.Date(st$control_date, origin = "1970-01-01")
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
