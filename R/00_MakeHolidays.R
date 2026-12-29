# R/00_MakeHolidays.R
# 祝日の一覧を作る(SAP 第1.4版 第8節:国民の祝日、振替休日、国民の休日、12月29日〜1月3日。土日と重なる日も数える)
# 入力:内閣府「国民の祝日」CSV の写し(reference/source_syukujitsu_cao_20261228.csv、Shift_JIS、取得したままの内容)
# 出力:reference/holidays.csv(2006-01-01〜2024-12-31、1日1行)
# 実行: Rscript --vanilla R/00_MakeHolidays.R   (base R のみ)

src_file <- "reference/source_syukujitsu_cao_20261228.csv"
src_url  <- "https://www8.cao.go.jp/chosei/shukujitsu/syukujitsu.csv"
fetched  <- "2026-12-28"
stopifnot(unname(tools::md5sum(src_file)) == "733fabb6b488794a0cd3d94df4b1f24a")

raw <- read.csv(src_file, fileEncoding = "CP932", header = TRUE, stringsAsFactors = FALSE, col.names = c("date", "name"))
raw$date <- as.Date(raw$date, format = "%Y/%m/%d")
stopifnot(!anyNA(raw$date), !anyDuplicated(raw$date))
from <- as.Date("2006-01-01"); to <- as.Date("2024-12-31")
cao <- raw[raw$date >= from & raw$date <= to, ]

all_days <- seq(from, to, by = "day")
md <- format(all_days, "%m-%d")
ny <- all_days[md %in% c("12-29", "12-30", "12-31", "01-01", "01-02", "01-03")]

d <- sort(unique(c(cao$date, ny)))
is_cao <- d %in% cao$date; is_ny <- d %in% ny
wl <- c("日", "月", "火", "水", "木", "金", "土")
out <- data.frame(
  "日付" = format(d), "曜日" = wl[as.POSIXlt(d)$wday + 1],
  "名称" = ifelse(is_cao, cao$name[match(d, cao$date)], "年末年始"),
  "区分" = ifelse(is_cao & is_ny, "国民の祝日・休日;年末年始", ifelse(is_cao, "国民の祝日・休日", "年末年始")),
  "出典" = ifelse(is_cao, src_url, "SAP 第8節(12月29日〜1月3日)"),
  "取得日" = ifelse(is_cao, fetched, ""),
  check.names = FALSE, stringsAsFactors = FALSE)
write.csv(out, "reference/holidays.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("内閣府の CSV:", nrow(raw), "行(", format(min(raw$date)), "〜", format(max(raw$date)), ")\n")
cat("2006〜2024年の国民の祝日・休日:", nrow(cao), "日 / 年末年始:", length(ny), "日 / 合わせて(重複を除く):", nrow(out), "日\n")
cat("年別の日数\n"); print(table(substr(out[["日付"]], 1, 4)))
cat("区分\n"); print(table(out[["区分"]]))
