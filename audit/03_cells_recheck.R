# audit/03_cells_recheck.R
# セルデータの独立の数え直し(base R のみ)
# - cases.rds(症例単位)と reference/ の日付から、R/04_BuildCells.R とは別の書き方で数える
#   (症例ごとに0日目からの日数を出し、施設×年×期間の表を table() で作る)
# - R/04_BuildCells.R のコードと facility_day.rds は使わない
# - cells_*.rds とは、照合のためだけに突き合わせる
# - SAP 第15節:画面とログには「一致/不一致」と不一致の数だけを出す。4セル別の値は出さない
# 実行: Rscript --vanilla audit/03_cells_recheck.R

dd <- path.expand("~/Dropbox/Datahouse/AssaultAfterExecution")
ca <- readRDS(file.path(dd, "cases.rds"))
ca <- ca[ca$eligible, ]
ca$dn <- as.integer(ca$injury_date)
st <- read.csv("reference/stacks_provisional.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
hol <- as.integer(as.Date(read.csv("reference/holidays.csv", fileEncoding = "UTF-8", check.names = FALSE)[[1]]))

defs <- list(
  main     = list(flag = "base_ok",     br = c(-7, 0, 7),            lab = c("pre", "post")),
  ext7     = list(flag = "ext7_ok",     br = c(-7, 0, 7, 14),        lab = c("pre", NA, "post7_13")),
  ext14    = list(flag = "ext14_ok",    br = c(-7, 0, 14, 28),       lab = c("pre", NA, "post14_27")),
  pretrend = list(flag = "pretrend_ok", br = c(-28, -21, -14, -7, 0, 7), lab = c("wk_m4", "wk_m3", "wk_m2", "wk_m1", "post")))
vars <- list(n_all = function(x) rep(TRUE, nrow(x)), n_assault = function(x) x$assault,
             n_accident = function(x) x$accident, n_assault_iss16 = function(x) x$assault & x$iss16,
             n_assault_died = function(x) x$assault & x$died,
             n_assault_stabgun = function(x) x$assault & (x$stab | x$gun))

res <- character(0); nbad <- 0L
say <- function(label, bad) { nbad <<- nbad + bad
  res <<- c(res, sprintf("%-46s %s", label, if (bad == 0) "一致" else paste0("不一致(", bad, " 件)"))) }

for (k in names(defs)) {
  df <- defs[[k]]
  mine <- NULL; fac_n <- integer(0)
  for (i in which(st[[df$flag]])) {
    d0 <- c(exec = as.integer(as.Date(st$exec_date[i])), control = as.integer(as.Date(st$control_date[i])))
    era_rows <- ca[ca$era == st$era[i], ]
    per_arm <- lapply(d0, function(z) { x <- era_rows[era_rows$dn >= z - 28 & era_rows$dn <= z + 27, ]; x$off <- x$dn - z; x })
    ok <- lapply(per_arm, function(x) { tb <- table(x$facility, x$off >= 0); rownames(tb)[tb[, "FALSE"] > 0 & tb[, "TRUE"] > 0] })
    fac <- ok$exec[ok$exec %in% ok$control]
    fac_n[as.character(st$stack[i])] <- length(fac)
    for (a in names(d0)) {
      x <- per_arm[[a]]; x <- x[x$facility %in% fac, ]
      idx <- findInterval(x$off, df$br)                      # 区間の番号(範囲の外は 0 または区切りの数)
      idx[idx < 1 | idx >= length(df$br)] <- NA
      x$per <- df$lab[idx]
      labs <- df$lab[!is.na(df$lab)]
      g <- expand.grid(facility = fac, period = labs, stringsAsFactors = FALSE)
      for (v in names(vars)) {
        sel <- vars[[v]](x) & !is.na(x$per)
        tb <- table(factor(x$facility[sel], levels = fac), factor(x$per[sel], levels = labs))
        g[[v]] <- as.vector(tb)
      }
      rng <- lapply(labs, function(l) { j <- which(df$lab == l); d0[[a]] + (df$br[j]:(df$br[j + 1] - 1)) })
      g$days <- rep(sapply(rng, length), each = length(fac))
      g$holidays <- rep(sapply(rng, function(r) sum(r %in% hol)), each = length(fac))
      g$stack <- st$stack[i]; g$arm <- a
      g$year <- as.integer(format(as.Date(d0[[a]], origin = "1970-01-01"), "%Y"))
      mine <- rbind(mine, g)
    }
  }
  main <- readRDS(file.path(dd, paste0("cells_", k, ".rds")))
  keyf <- function(d) paste(d$stack, d$facility, d$arm, d$period, sep = "|")
  km <- keyf(mine); kc <- keyf(main)
  say(paste0(k, ":スタックの数"), as.integer(length(unique(mine$stack)) != length(unique(main$stack))))
  nf_main <- tapply(main$facility, main$stack, function(z) length(unique(z)))
  say(paste0(k, ":スタックごとの施設数"), sum(nf_main[names(fac_n)] != fac_n))
  nper <- length(df$lab[!is.na(df$lab)])
  say(paste0(k, ":施設数×", 2 * nper, " = セルの行数"), sum(table(main$stack)[names(fac_n)] != fac_n * 2L * nper))
  say(paste0(k, ":セルのキー(過不足・重複)"), length(setdiff(km, kc)) + length(setdiff(kc, km)) + sum(duplicated(kc)))
  j <- match(km, kc)
  for (v in c(names(vars), "days", "holidays", "year"))
    say(paste0(k, ":", v), sum(is.na(j)) + sum(mine[[v]][!is.na(j)] != main[[v]][j[!is.na(j)]]))
}
cat("== 照合結果(一致/不一致と、不一致の数だけを示す) ==\n"); cat(res, sep = "\n")
cat("\n総合:", if (nbad == 0) "すべて一致" else paste0("不一致あり(合計 ", nbad, " 件)"), "\n")
