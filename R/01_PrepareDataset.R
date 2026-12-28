# R/01_PrepareDataset.R
# フェーズ1:解析用データの作成(SAP 第1.3版 第2・5・7・12節)
# - 来院経路による限定はしない。転院の列は記録として残すが、解析対象の判定には使わない
# - canonical は load() するだけで変更しない。読み込み前後の md5 を記録する
# - 執行日は使わない
# - 出力はデータフォルダのみ(症例単位のデータをリポジトリに置かない)
# 実行: Rscript R/01_PrepareDataset.R

f1 <- path.expand("~/Dropbox/Datahouse/JTDB/2021/JTDB2021_SuppFix20260719.RData")
f2 <- path.expand("~/Dropbox/Datahouse/JTDB/2025/JTDB2025_ReconcileFix20260922.RData")
data_dir <- path.expand("~/Dropbox/Datahouse/AssaultAfterExecution")
md5_expected <- c("a74ad2039c7ec8ecb851ddb0a9f8114f", "bfd8e520b71c9c0a7745932a8c8de8ab")
stopifnot(file.exists(f1), file.exists(f2), dir.exists(data_dir))

md5_before <- unname(tools::md5sum(c(f1, f2)))
cat("md5 (before):", md5_before, "\n")
stopifnot(identical(md5_before, md5_expected))

e1 <- new.env(); e2 <- new.env()
load(f1, envir = e1); load(f2, envir = e2)
d1 <- e1$JTDB2021; d2 <- e2$JTDB2025
stopifnot(identical(dim(d1), c(338744L, 382L)), identical(dim(d2), c(230528L, 444L)))
stopifnot(identical(attr(d2, "build"), "JTDB2025_ReconcileFix20260922"))
cat("Era2 build:", attr(d2, "build"), "\n")

# Era の期間(SAP 第2節・第4節)
era1_end   <- as.Date("2018-12-31")
era2_start <- as.Date("2019-01-01")
era2_end   <- as.Date("2024-12-31")

# ---- Era1 ----
c1 <- data.frame(
  era          = "Era1",
  case_id      = as.character(d1$sid),
  facility     = paste0("Era1_", d1$InstituteID),
  institute_id = as.numeric(d1$InstituteID),
  injury_date  = as.Date(d1$OnsetDate, tz = "Asia/Tokyo"),   # 日本時間で変換(SAP 第7節)
  date_approx  = NA,
  date_unknown = NA,
  raw_cause    = as.character(d1$Ctrauma),
  raw_transfer = as.character(d1$Transfer),
  raw_outcome  = as.character(d1$Outcome),
  iss          = as.numeric(d1$ISS),
  raw_stab     = as.character(d1$SI_PenetStab),
  raw_gun      = as.character(d1$SI_PenetGun),
  raw_shotgun  = NA_character_,
  stringsAsFactors = FALSE
)
c1$assault  <- c1$raw_cause %in% "Criminal"
c1$accident <- c1$raw_cause %in% "Accident"          # Labour は含めない
c1$transfer <- c1$raw_transfer %in% "HtoH"
c1$died     <- c1$raw_outcome %in% "Died"
c1$gun      <- c1$raw_gun %in% "Yes"
c1$in_period <- !is.na(c1$injury_date) & c1$injury_date <= era1_end

# ---- Era2 ----
c2 <- data.frame(
  era          = "Era2",
  case_id      = d2$UniqueID,
  facility     = paste0("Era2_", format(d2$InstituteID, scientific = FALSE, trim = TRUE)),
  institute_id = as.numeric(d2$InstituteID),
  injury_date  = as.Date(d2$OnsetDate, tz = "UTC"),           # 世界標準時で変換(SAP 第7節)
  date_approx  = d2$OnsetDateTimeApprox,
  date_unknown = d2$OnsetDateTimeUnknown,
  raw_cause    = as.character(d2$CauseTrauma),
  raw_transfer = as.character(d2$Transfer),
  raw_outcome  = as.character(d2$OutcomeHospital),
  iss          = as.numeric(d2$ISS2008),                      # 記録値のまま(SAP 第12節)
  raw_stab     = as.character(d2$MT_ForceStab),
  raw_gun      = as.character(d2$MT_GunshotGun),
  raw_shotgun  = as.character(d2$MT_GunshotShotgun),
  stringsAsFactors = FALSE
)
c2$assault  <- c2$raw_cause %in% "Assault"
c2$accident <- c2$raw_cause %in% "Accident"
c2$transfer <- c2$raw_transfer %in% "Hospital"
c2$died     <- c2$raw_outcome %in% "Died"
c2$gun      <- c2$raw_gun %in% "Yes" | c2$raw_shotgun %in% "Yes"
c2$in_period <- !is.na(c2$injury_date) & c2$injury_date >= era2_start & c2$injury_date <= era2_end

stopifnot(identical(names(c1), names(c2)))
cases <- rbind(c1, c2)
cases$iss16 <- !is.na(cases$iss) & cases$iss >= 16      # 欠測は重症例に数えない
cases$stab  <- cases$raw_stab %in% "Yes"
cases$stab_or_gun <- cases$stab | cases$gun

# 解析対象と、対象外の理由(受傷日欠測 → 期間外 の順に判定。転院は判定に使わない)
cases$exclusion <- ifelse(is.na(cases$injury_date), "受傷日欠測",
                   ifelse(!cases$in_period, "期間外", NA_character_))
cases$eligible <- is.na(cases$exclusion)

stopifnot(nrow(cases) == 338744L + 230528L, !anyDuplicated(paste(cases$era, cases$case_id)),
          !anyNA(cases$facility))
stopifnot(length(unique(c2$facility)) == length(unique(d2$InstituteID)))

# ---- 施設×日の件数(解析対象のみ。1件以上ある施設×日だけを持つ) ----
el <- cases[cases$eligible, ]
key <- paste(el$era, el$facility, format(el$injury_date), sep = "|")
m <- cbind(n_all = 1L,
           n_assault = el$assault, n_accident = el$accident,
           n_assault_iss16 = el$assault & el$iss16,
           n_assault_died = el$assault & el$died,
           n_assault_stabgun = el$assault & el$stab_or_gun)
s <- rowsum(m * 1L, key)
parts <- do.call(rbind, strsplit(rownames(s), "|", fixed = TRUE))
facility_day <- data.frame(era = parts[, 1], facility = parts[, 2],
                           injury_date = as.Date(parts[, 3]), s,
                           row.names = NULL, stringsAsFactors = FALSE)
facility_day <- facility_day[order(facility_day$era, facility_day$facility, facility_day$injury_date), ]
stopifnot(sum(facility_day$n_all) == nrow(el), sum(facility_day$n_assault) == sum(el$assault))

meta <- list(created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), sap = "第1.3版",
             canonical = c(Era1 = basename(f1), Era2 = basename(f2)), md5 = md5_before,
             era1_end = era1_end, era2_start = era2_start, era2_end = era2_end)
attr(cases, "meta") <- meta; attr(facility_day, "meta") <- meta
saveRDS(cases, file.path(data_dir, "cases.rds"))
saveRDS(facility_day, file.path(data_dir, "facility_day.rds"))

md5_after <- unname(tools::md5sum(c(f1, f2)))
cat("md5 (after): ", md5_after, "\n")
stopifnot(identical(md5_before, md5_after))
cat("md5 不変: TRUE\n")
cat("cases:", nrow(cases), "行 ×", ncol(cases), "列 / 解析対象", sum(cases$eligible), "\n")
print(table(cases$era, ifelse(cases$eligible, "解析対象", cases$exclusion)))
cat("facility_day:", nrow(facility_day), "行\n")
cat("出力:", file.path(data_dir, c("cases.rds", "facility_day.rds")), sep = "\n  ")
cat("\n")
