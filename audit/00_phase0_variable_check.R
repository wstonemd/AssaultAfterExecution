# audit/00_phase0_variable_check.R
# フェーズ0:SAP に必要な変数の実データ確認(読み取り専用・base R のみ・集計値のみ出力)
# - canonical は load() するだけで、保存・変更は一切しない
# - 読み込み前後の md5 を出力する
# - 執行日は使わない。日次件数も出さない(年単位までの集計にとどめる)
# 実行: Rscript --vanilla audit/00_phase0_variable_check.R

f1 <- path.expand("~/Dropbox/Datahouse/JTDB/2021/JTDB2021_SuppFix20260719.RData")
f2 <- path.expand("~/Dropbox/Datahouse/JTDB/2025/JTDB2025_ReconcileFix20260922.RData")
stopifnot(file.exists(f1), file.exists(f2))

md5_before <- tools::md5sum(c(f1, f2))
cat("== md5 (before) ==\n"); print(unname(md5_before))

e1 <- new.env(); e2 <- new.env()
load(f1, envir = e1); load(f2, envir = e2)
cat("\nobjects Era1:", ls(e1), "\nobjects Era2:", ls(e2), "\n")
d1 <- e1$JTDB2021; d2 <- e2$JTDB2025
cat("dim Era1:", dim(d1), " build attr:", format(attr(d1, "build")), "\n")
cat("dim Era2:", dim(d2), " build attr:", format(attr(d2, "build")), "\n")

tab <- function(x) print(table(x, useNA = "always"))
desc <- function(d, v) {
  x <- d[[v]]
  cat("\n---", v, ": class =", paste(class(x), collapse = "/"),
      " NA =", sum(is.na(x)), "\n")
  if (is.factor(x) || is.logical(x)) tab(x)
  else if (inherits(x, "POSIXct")) {
    cat("   tzone =", format(attr(x, "tzone")), "\n")
    cat("   range =", format(range(x, na.rm = TRUE), "%Y-%m-%d %H:%M:%S", tz = "UTC"), "(UTC表示)\n")
    hms <- format(x, "%H:%M:%S", tz = "UTC")
    cat("   時刻成分が 00:00:00(UTC) でない行 =", sum(hms != "00:00:00", na.rm = TRUE), "\n")
    tzl <- attr(x, "tzone"); if (is.null(tzl) || !nzchar(tzl[1])) tzl <- ""
    cat("   as.Date(UTC) と as.Date(属性tz) が異なる行 =",
        sum(as.Date(x, tz = "UTC") != as.Date(x, tz = tzl), na.rm = TRUE), "\n")
  } else if (is.numeric(x)) print(summary(x))
  else cat("   unique =", length(unique(x)), "\n")
}
yr <- function(x) {
  y <- as.integer(format(x, "%Y", tz = "UTC"))
  cut(y, c(-Inf, 1909, 2003, 2004:2025, Inf),
      labels = c("<1910", "1910-2003", 2004:2025, ">2025"))
}

cat("\n\n################ Era1: JTDB2021 ################\n")
for (v in c("Ctrauma", "OnsetDate", "OnsetYear", "InstituteID", "Transfer",
            "Transporter", "Outcome", "DischargeTo", "ISS", "Ttrauma",
            "SI_PenetStab", "SI_PenetGun")) desc(d1, v)
cat("\n[Era1] 推定・不明フラグらしい列名:",
    paste(grep("Approx|Unknown|Estimat|Guess|Suppl", names(d1), value = TRUE), collapse = ", "), "(空なら該当なし)\n")
cat("\n[Era1] OnsetDate の年(UTC)× 全症例\n"); tab(yr(d1$OnsetDate))
cat("\n[Era1] OnsetYear と OnsetDate の年の関係\n")
print(table(OnsetDate_NA = is.na(d1$OnsetDate), OnsetYear_NA = is.na(d1$OnsetYear)))
cat("   両方あり・年が不一致 =",
    sum(d1$OnsetYear != as.integer(format(d1$OnsetDate, "%Y", tz = "UTC")), na.rm = TRUE), "\n")
cat("\n[Era1] 施設数 =", length(unique(d1$InstituteID)), "\n")
cat("\n[Era1] Ctrauma × Transfer\n"); print(table(d1$Ctrauma, d1$Transfer, useNA = "always"))
cat("\n[Era1] Transfer × Transporter\n"); print(table(d1$Transfer, d1$Transporter, useNA = "always"))
cat("\n[Era1] Outcome × DischargeTo\n"); print(table(d1$Outcome, d1$DischargeTo, useNA = "always"))
a1 <- d1$Ctrauma %in% "Criminal"
cat("\n[Era1] 傷害(Criminal) n =", sum(a1), "\n")
cat("  受傷日 NA =", sum(is.na(d1$OnsetDate[a1])), "\n")
cat("  年別\n"); tab(yr(d1$OnsetDate[a1]))
cat("  ISS: NA =", sum(is.na(d1$ISS[a1])), " >=16 =", sum(d1$ISS[a1] >= 16, na.rm = TRUE), "\n")
cat("  Outcome\n"); tab(d1$Outcome[a1])
cat("  SI_PenetStab × SI_PenetGun\n"); print(table(d1$SI_PenetStab[a1], d1$SI_PenetGun[a1], useNA = "always"))
cat("  Ttrauma\n"); tab(d1$Ttrauma[a1])

cat("\n\n################ Era2: JTDB2025 ################\n")
for (v in c("CauseTrauma", "OnsetDate", "InjuryDate", "OnsetDateTimeApprox",
            "OnsetDateTimeUnknown", "InstituteID", "UniqueID", "Transfer",
            "OutcomeHospital", "OutcomeER", "DischargeTo", "ISS2008", "ISS1998",
            "MechanismTrauma", "MT_ForceStab", "MT_GunshotGun", "MT_GunshotShotgun")) desc(d2, v)
cat("\n[Era2] identical(OnsetDate, InjuryDate) =", identical(d2$OnsetDate, d2$InjuryDate), "\n")
cat("\n[Era2] OnsetDate の年(UTC)× 全症例\n"); tab(yr(d2$OnsetDate))
cat("\n[Era2] 受傷日 NA × Unknown フラグ × Approx フラグ\n")
print(ftable(table(Date_NA = is.na(d2$OnsetDate), Unknown = d2$OnsetDateTimeUnknown,
                   Approx = d2$OnsetDateTimeApprox)))
cat("\n[Era2] 受傷時刻 NA × Unknown フラグ(受傷日ありの行)\n")
k <- !is.na(d2$OnsetDate)
print(table(Time_NA = is.na(d2$OnsetTime[k]), Unknown = d2$OnsetDateTimeUnknown[k]))
cat("\n[Era2] 施設数 =", length(unique(d2$InstituteID)), "\n")
cat("\n[Era2] CauseTrauma × Transfer\n"); print(table(d2$CauseTrauma, d2$Transfer, useNA = "always"))
tr <- grep("^TR_", names(d2), value = TRUE)
cat("\n[Era2] Transfer 別の TR_* Yes 件数\n")
print(sapply(tr, function(v) tapply(d2[[v]] %in% "Yes", addNA(d2$Transfer), sum)))
cat("\n[Era2] OutcomeHospital × DischargeTo\n"); print(table(d2$OutcomeHospital, d2$DischargeTo, useNA = "always"))
cat("\n[Era2] OutcomeHospital × OutcomeER\n"); print(table(d2$OutcomeHospital, d2$OutcomeER, useNA = "always"))
cat("\n[Era2] OutcomeHospital × 死亡日あり\n"); print(table(d2$OutcomeHospital, DeathDate = !is.na(d2$HospitalDeathDate), useNA = "always"))
cat("\n[Era2] OutcomeHospital × 退院日あり\n"); print(table(d2$OutcomeHospital, DischargeDate = !is.na(d2$DischargeHospitalDate), useNA = "always"))
a2 <- d2$CauseTrauma %in% "Assault"
cat("\n[Era2] 第三者行為(Assault) n =", sum(a2), "\n")
cat("  受傷日 NA =", sum(is.na(d2$OnsetDate[a2])), "\n")
cat("  年別\n"); tab(yr(d2$OnsetDate[a2]))
cat("  受傷日 NA × Unknown × Approx\n")
print(ftable(table(Date_NA = is.na(d2$OnsetDate[a2]), Unknown = d2$OnsetDateTimeUnknown[a2],
                   Approx = d2$OnsetDateTimeApprox[a2])))
cat("  ISS2008: NA =", sum(is.na(d2$ISS2008[a2])), " >=16 =", sum(d2$ISS2008[a2] >= 16, na.rm = TRUE), "\n")
r9 <- Reduce(`|`, lapply(grep("^MaxISS2008_Region", names(d2), value = TRUE), function(v) d2[[v]] %in% 9))
cat("  部位別AISに9を含みISS2008に値がある行: 全体 =", sum(r9 & !is.na(d2$ISS2008)),
    " 第三者行為 =", sum(r9 & !is.na(d2$ISS2008) & a2), "\n")
cat("  OutcomeHospital\n"); tab(d2$OutcomeHospital[a2])
cat("  MT_ForceStab × (MT_GunshotGun | MT_GunshotShotgun)\n")
print(table(Stab = d2$MT_ForceStab[a2],
            Gun = ifelse(is.na(d2$MT_GunshotGun[a2]), NA, d2$MT_GunshotGun[a2] %in% "Yes" | d2$MT_GunshotShotgun[a2] %in% "Yes"),
            useNA = "always"))
cat("  MechanismTrauma\n"); tab(d2$MechanismTrauma[a2])

md5_after <- tools::md5sum(c(f1, f2))
cat("\n== md5 (after) ==\n"); print(unname(md5_after))
cat("md5 不変:", identical(unname(md5_before), unname(md5_after)), "\n")

# ---- 追加確認: Era1 OnsetDate の時刻成分とタイムゾーン ----
cat("\n\n################ 追加: Era1 OnsetDate のタイムゾーン ################\n")
x <- d1$OnsetDate
cat("UTC 表示での時刻成分\n"); print(table(format(x, "%H:%M:%S", tz = "UTC"), useNA = "always"))
cat("Asia/Tokyo 表示での時刻成分\n"); print(table(format(x, "%H:%M:%S", tz = "Asia/Tokyo"), useNA = "always"))
yj <- as.integer(format(x, "%Y", tz = "Asia/Tokyo")); yu <- as.integer(format(x, "%Y", tz = "UTC"))
cat("OnsetYear と不一致: UTC の年 =", sum(d1$OnsetYear != yu, na.rm = TRUE),
    " / Asia/Tokyo の年 =", sum(d1$OnsetYear != yj, na.rm = TRUE), "\n")
cat("Asia/Tokyo での範囲 =", format(range(x, na.rm = TRUE), "%Y-%m-%d", tz = "Asia/Tokyo"), "\n")
cat("OnsetDate あり・OnsetYear NA の行の年(JST)\n"); print(table(yj[is.na(d1$OnsetYear) & !is.na(x)]))
cat("[Era1] HospitalArrivalDateTime tzone =", format(attr(d1$HospitalArrivalDateTime, "tzone")), "\n")
cat("md5 不変(追加確認後):", identical(unname(md5_before), unname(tools::md5sum(c(f1, f2)))), "\n")
