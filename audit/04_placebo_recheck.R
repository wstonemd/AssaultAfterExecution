# audit/04_placebo_recheck.R
# 偽の執行日の組が SAP 第17節の規則をすべて満たすことを、別の書き方で確かめる(base R のみ)
# - 読むのは、偽の執行日の一覧(set, date の CSV)と reference/ の日付だけ。症例データは読まない
# - R/05_ModelFunctions.R の関数は使わない(日を整数にし、窓の日を1日ずつ並べて集合で比べる)
# 実行: Rscript --vanilla audit/04_placebo_recheck.R <placebo_sets.csv>

f <- commandArgs(TRUE)[1]
ps <- read.csv(f, stringsAsFactors = FALSE); ps$d <- as.integer(as.Date(ps$date))
real <- as.integer(as.Date(read.csv("reference/execution_dates.csv", fileEncoding = "UTF-8", check.names = FALSE)[[1]]))
hol <- as.integer(as.Date(read.csv("reference/holidays.csv", fileEncoding = "UTF-8", check.names = FALSE)[[1]]))
D <- function(s) as.integer(as.Date(s))
ctl_of <- function(d) { x <- as.Date(d, origin = "1970-01-01"); y <- as.integer(format(x, "%Y")) - 1L
  suppressWarnings(as.integer(as.Date(paste0(y, format(x, "-%m-%d"))))) }
ps$c <- ctl_of(ps$d)
dt <- as.Date(ps$d, origin = "1970-01-01"); md <- format(dt, "%m-%d")
e1 <- ps$d + 27L <= D("2018-12-31")
e2 <- ps$c - 28L >= D("2019-01-01") & ps$d + 27L <= D("2024-12-31")
win <- -7:6
shadow_real <- unique(as.vector(outer(real, 0:6, "+")))
hit_real <- vapply(seq_len(nrow(ps)), function(i) any(c(ps$d[i] + win, ps$c[i] + win) %in% shadow_real), NA)
hit_peer <- unlist(lapply(split(seq_len(nrow(ps)), ps$set), function(ix) vapply(ix, function(i) {
  o <- setdiff(ix, i); any(c(ps$d[i] + win, ps$c[i] + win) %in% as.vector(outer(ps$d[o], 0:6, "+"))) }, NA)))
per_set <- function(v) tapply(v, ps$set, sum)
chk <- c(
  "2月29日でない(前年の同じ月日がある)" = sum(is.na(ps$c)),
  "土日でない"                            = sum(format(dt, "%u") %in% c("6", "7")),
  "祝日の一覧にない"                      = sum(ps$d %in% hol),
  "12月29日〜1月3日でない"                = sum(md >= "12-29" | md <= "01-03"),
  "2007年12月以降"                        = sum(ps$d < D("2007-12-01")),
  "−28〜27日目が Era の期間に収まる"      = sum(!(e1 | e2)),
  "Era1 が1組に22日"                      = sum(per_set(e1) != 22),
  "Era2 が1組に2日"                       = sum(per_set(e2 & !e1) != 2),
  "同じ組の中で日付が重複しない"          = sum(tapply(ps$d, ps$set, function(v) anyDuplicated(v) > 0)),
  "4つの窓に実際の執行日からの7日間が重ならない" = sum(hit_real),
  "4つの窓に同じ組の別の日からの7日間が重ならない" = sum(hit_peer))
cat("組の数:", length(unique(ps$set)), " 日付の数:", nrow(ps), " 互いに異なる組の数:", length(unique(tapply(ps$d, ps$set, paste, collapse = " "))), "\n")
cat(sprintf("%s: %s\n", names(chk), ifelse(chk == 0, "満たす", paste0("満たさない(", chk, " 件)"))), sep = "")
cat("総合:", if (all(chk == 0)) "すべての規則を満たす" else "満たさない規則がある", "\n")
