# audit/02_stack_recheck.R
# スタックの仮判定の照合(base R のみ。R/03_BuildStacks.R とは別の書き方で計算する)
# - 日付を整数(1970-01-01 からの日数)にし、窓と「執行日〜6日後」を日の集合として展開して交わりを見る
# - 前年の同じ月日は POSIXlt の年を1つ減らして求める
# - 読むのは reference/execution_dates.csv と、照合相手の reference/stacks_provisional.csv だけ
# 実行: Rscript --vanilla audit/02_stack_recheck.R

ex <- read.csv("reference/execution_dates.csv", fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
n_all <- as.integer(as.Date(ex[[1]]))
is_ev <- ex[[6]] == "イベント"
E1_END <- as.integer(as.Date("2018-12-31")); E2_BEG <- E1_END + 1L; E2_END <- as.integer(as.Date("2024-12-31"))

prev_year_same_md <- function(n) {
  lt <- as.POSIXlt(as.Date(n, origin = "1970-01-01"))
  if (lt$mon == 1 && lt$mday == 29) return(NA_integer_)
  lt$year <- lt$year - 1L
  as.integer(as.Date(format(lt, "%Y-%m-%d")))
}
era_set <- function(days) if (all(days <= E1_END)) 1L else if (all(days >= E2_BEG & days <= E2_END)) 2L else 0L

res <- do.call(rbind, lapply(n_all[is_ev], function(d) {
  ctl <- prev_year_same_md(d)
  if (is.na(ctl)) return(data.frame(exec = d, ctl = NA, era = NA, base = NA, e7 = NA, e14 = NA, pt = NA))
  others <- setdiff(n_all, d)
  shadow <- unique(as.vector(outer(others, 0:6, "+")))          # 別の執行日とその6日後までの日
  days <- function(off) c(d + off, ctl + off)
  clean <- function(off) !any(days(off) %in% shadow)
  ea <- era_set(d + (-28:27)); eb <- era_set(ctl + (-28:27))
  era_ok <- ea > 0L && ea == eb
  pre <- clean(-7:-1); post <- clean(0:6); x7 <- clean(7:13); x14 <- clean(14:27); xpt <- clean(-28:-8)
  data.frame(exec = d, ctl = ctl, era = if (era_ok) ea else NA, base = era_ok && pre && post,
             e7 = era_ok && pre && post && x7, e14 = era_ok && pre && post && x14,
             pt = era_ok && pre && post && xpt)
}))

st <- read.csv("reference/stacks_provisional.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
same <- function(a, b) identical(is.na(a), is.na(b)) && all(a == b, na.rm = TRUE)
chk <- c(
  "スタックの数"            = nrow(res) == nrow(st),
  "執行日"                  = same(res$exec, as.integer(as.Date(st$exec_date))),
  "対照の0日目"             = same(res$ctl, as.integer(as.Date(st$control_date))),
  "Era"                     = same(res$era, as.integer(sub("Era", "", st$era))),
  "基本の窓:使える/除外"   = same(res$base, st$base_ok),
  "7-13日目"                = same(res$e7, st$ext7_ok),
  "14-27日目"               = same(res$e14, st$ext14_ok),
  "事前トレンド"            = same(res$pt, st$pretrend_ok),
  "指定値 24/23/19/22"      = identical(c(sum(res$base), sum(res$e7), sum(res$e14), sum(res$pt)), c(24L, 23L, 19L, 22L)))
cat("== 照合結果 ==\n")
cat(sprintf("%-28s %s\n", names(chk), ifelse(chk, "一致", "不一致")), sep = "")
cat("独立に数えた数: イベント", nrow(res), " 使える", sum(res$base, na.rm = TRUE),
    "(Era1", sum(res$base & res$era == 1, na.rm = TRUE), "/ Era2", sum(res$base & res$era == 2, na.rm = TRUE), ")\n")
if (!all(chk)) {
  cat("\n差のある行\n")
  bad <- which(!(mapply(identical, res$base, st$base_ok)))
  print(cbind(exec = format(as.Date(res$exec[bad], origin = "1970-01-01")), audit = res$base[bad], main = st$base_ok[bad]))
}
cat("総合:", if (all(chk)) "すべて一致" else "不一致あり", "\n")
