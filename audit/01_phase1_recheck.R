# audit/01_phase1_recheck.R
# フェーズ1の独立の数え直し(base R のみ・読み取り専用。SAP 第1.3版:転院は除かない)
# - canonical から直接数える。R/01 のコードと出力(cases.rds, facility_day.rds)は使わない
# - R/02 が保存した集計値(phase1_key_counts.rds)とは、照合のためだけに突き合わせる
# - 一致しない場合は差を表示するだけで、数値を合わせにいかない
# 実行: Rscript --vanilla audit/01_phase1_recheck.R

f1 <- path.expand("~/Dropbox/Datahouse/JTDB/2021/JTDB2021_SuppFix20260719.RData")
f2 <- path.expand("~/Dropbox/Datahouse/JTDB/2025/JTDB2025_ReconcileFix20260922.RData")
kc_file <- path.expand("~/Dropbox/Datahouse/AssaultAfterExecution/phase1_key_counts.rds")
md5_0 <- unname(tools::md5sum(c(f1, f2))); cat("md5 (before):", md5_0, "\n")
load(f1); load(f2)

# 日付は文字列 "YYYY-MM-DD" にして比較する(R/01 とは別の方法)
dt1 <- format(JTDB2021$OnsetDate, "%Y-%m-%d", tz = "Asia/Tokyo")
dt2 <- format(JTDB2025$OnsetDate, "%Y-%m-%d", tz = "UTC")
tr1 <- !is.na(JTDB2021$Transfer) & JTDB2021$Transfer == "HtoH"
tr2 <- !is.na(JTDB2025$Transfer) & JTDB2025$Transfer == "Hospital"
in1 <- !is.na(dt1) & dt1 <= "2018-12-31"
in2 <- !is.na(dt2) & dt2 >= "2019-01-01" & dt2 <= "2024-12-31"
ca1 <- as.character(JTDB2021$Ctrauma); ca2 <- as.character(JTDB2025$CauseTrauma)

one <- function(era, g, sel, tr, dt, inp) {
  sel <- sel & !is.na(sel)
  data.frame(era = era, group = g, all = sum(sel), date_missing = sum(sel & is.na(dt)),
             with_date = sum(sel & !is.na(dt)),
             out_of_period = sum(sel & !is.na(dt) & !inp), in_period = sum(sel & inp),
             transfer_in_period = sum(sel & inp & tr))
}
flow <- rbind(
  one("Era1", "全外傷", rep(TRUE, length(ca1)), tr1, dt1, in1),
  one("Era1", "第三者行為", ca1 == "Criminal", tr1, dt1, in1),
  one("Era1", "不慮の事故", ca1 == "Accident", tr1, dt1, in1),
  one("Era2", "全外傷", rep(TRUE, length(ca2)), tr2, dt2, in2),
  one("Era2", "第三者行為", ca2 == "Assault", tr2, dt2, in2),
  one("Era2", "不慮の事故", ca2 == "Accident", tr2, dt2, in2))
cat("\n== 独立に数えた症例の流れ ==\n"); print(flow, row.names = FALSE)

k1 <- !is.na(ca1) & ca1 == "Criminal" & in1
k2 <- !is.na(ca2) & ca2 == "Assault" & in2
ay <- rbind(data.frame(era = "Era1", year = names(table(substr(dt1[k1], 1, 4))), Freq = as.vector(table(substr(dt1[k1], 1, 4)))),
            data.frame(era = "Era2", year = names(table(substr(dt2[k2], 1, 4))), Freq = as.vector(table(substr(dt2[k2], 1, 4)))))
cat("\n== 独立に数えた第三者行為の年別件数(解析対象) ==\n"); print(ay, row.names = FALSE)

res <- character(0)
chk <- function(label, ok) { res <<- c(res, sprintf("%-60s %s", label, if (isTRUE(ok)) "一致" else "不一致")) }

# 指定された値との照合
a <- flow[flow$group == "第三者行為", ]
chk("指定値:第三者行為の全登録 Era1 = 4,419", a$all[1] == 4419)
chk("指定値:第三者行為の全登録 Era2 = 2,838", a$all[2] == 2838)
chk("指定値:第三者行為の受傷日欠測 Era1 = 35", a$date_missing[1] == 35)
chk("指定値:第三者行為の受傷日欠測 Era2 = 125", a$date_missing[2] == 125)
chk("指定値:Era2 の解析対象 全外傷 = 218,721", flow$in_period[4] == 218721)
chk("指定値:Era2 の解析対象 第三者行為 = 2,712", a$in_period[2] == 2712)
chk("行数 Era1 = 338,744 / Era2 = 230,528", flow$all[1] == 338744 && flow$all[4] == 230528)

# R/02 の集計値との照合
if (file.exists(kc_file)) {
  kc <- readRDS(kc_file); cat("\nR/02 の集計値:", kc$created, "\n")
  cols <- c("all", "date_missing", "with_date", "out_of_period", "in_period", "transfer_in_period")
  mf <- merge(flow, kc$flow, by = c("era", "group"), suffixes = c(".audit", ".main"))
  for (cn in cols) chk(paste0("症例の流れ(手順D-1):", cn),
                       nrow(mf) == 6 && all(mf[[paste0(cn, ".audit")]] == mf[[paste0(cn, ".main")]]))
  if (any(sapply(cols, function(cn) any(mf[[paste0(cn, ".audit")]] != mf[[paste0(cn, ".main")]])))) {
    cat("\n差のある行\n"); print(mf)
  }
  u <- kc$unusable
  chk("受傷日が使えない第三者行為(手順D-2):欠測", all(u$date_missing == a$date_missing))
  chk("受傷日が使えない第三者行為(手順D-2):期間外", all(u$out_of_period == a$out_of_period))
  my <- merge(ay, kc$assault_year, by = c("era", "year"), all = TRUE, suffixes = c(".audit", ".main"))
  oky <- !anyNA(my) && all(my$Freq.audit == my$Freq.main)
  chk("第三者行為の年別件数(手順D-3)", oky)
  if (!oky) { cat("\n年別件数の差\n"); print(my[is.na(my$Freq.audit) | is.na(my$Freq.main) | my$Freq.audit != my$Freq.main, ]) }
} else {
  res <- c(res, "R/02 の集計値(phase1_key_counts.rds)が見つからないため、照合していない")
}

cat("\n== 照合結果 ==\n"); cat(res, sep = "\n")
md5_1 <- unname(tools::md5sum(c(f1, f2)))
cat("\nmd5 (after): ", md5_1, "\nmd5 不変:", identical(md5_0, md5_1), "\n")
cat("総合:", if (all(grepl("一致$", res) & !grepl("不一致$", res))) "すべて一致" else "不一致あり", "\n")
