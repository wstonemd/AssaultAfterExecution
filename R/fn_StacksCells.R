# R/fn_StacksCells.R
# スタックの判定(SAP 第3・4・10・11節)と、セルの作成(SAP 第5節)の関数。base R のみ。
# R/03_BuildStacks.R、R/04_BuildCells.R、R/05_ModelFunctions.R(偽の執行日による比較)から読み込む。

ERA1_END <- as.Date("2018-12-31"); ERA2_BEG <- as.Date("2019-01-01"); ERA2_END <- as.Date("2024-12-31")

# Era の期間(SAP 第2・4節)。Era1 に下限は置かない
era_of <- function(from, to) {
  if (to <= ERA1_END) "Era1"
  else if (from >= ERA2_BEG && to <= ERA2_END) "Era2"
  else NA_character_
}

# スタックの判定
#   ev          : イベントとする日(執行日、または偽の執行日)。昇順
#   block_other : イベントではないが、重なりの判定に使う日(その日から6日後までの期間が窓に重なれば除外)
#   イベントどうしも互いに重なりを判定する(自分自身は除く)
judge_stacks <- function(ev, block_other = as.Date(character(0))) {
  fmt <- function(x) if (length(x)) paste(format(x), collapse = " ") else ""
  rows <- lapply(seq_along(ev), function(i) {
    d <- ev[i]
    blk <- c(ev[-i], block_other)
    # 窓 [a, b] に、日 e からその6日後までの期間が重なる日
    hits <- function(a, b) sort(blk[blk <= b & blk + 6 >= a])
    md <- format(d, "%m-%d")
    feb29 <- md == "02-29"
    ctl <- if (feb29) as.Date(NA) else as.Date(paste0(as.integer(format(d, "%Y")) - 1L, "-", md))
    r <- list(stack = i, exec_date = d, control_date = ctl, feb29 = feb29)
    if (feb29) return(c(r, list(era = NA, era_ok = NA, base_ok = NA)))
    e_exec <- era_of(d - 28, d + 27); e_ctl <- era_of(ctl - 28, ctl + 27)
    era_ok <- !is.na(e_exec) && !is.na(e_ctl) && e_exec == e_ctl
    w <- list("執行年・前" = hits(d - 7, d - 1),   "執行年・後" = hits(d, d + 6),
              "前年・前"   = hits(ctl - 7, ctl - 1), "前年・後"   = hits(ctl, ctl + 6))
    x7  <- list("執行年・7-13日"  = hits(d + 7, d + 13),  "前年・7-13日"  = hits(ctl + 7, ctl + 13))
    x14 <- list("執行年・14-27日" = hits(d + 14, d + 27), "前年・14-27日" = hits(ctl + 14, ctl + 27))
    xpt <- list("執行年・-28〜-8日" = hits(d - 28, d - 8), "前年・-28〜-8日" = hits(ctl - 28, ctl - 8))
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
  st
}

# 期間の定義(0日目からの日数)
CELL_PERIODS <- list(
  main     = list(pre = -7:-1, post = 0:6),
  ext7     = list(pre = -7:-1, post7_13 = 7:13),
  ext14    = list(pre = -7:-1, post14_27 = 14:27),
  pretrend = list(wk_m4 = -28:-22, wk_m3 = -21:-15, wk_m2 = -14:-8, wk_m1 = -7:-1, post = 0:6))
CELL_COUNTS <- c("n_all", "n_assault", "n_accident", "n_assault_iss16", "n_assault_died", "n_assault_stabgun")

# セルの作成
#   fd  : 施設×日のデータ(era, facility, injury_date, 件数の列)
#   st  : スタックの一覧(stack, exec_date, control_date, era)。行はすべて使う
#   hol : 祝日の日付
#   use : 期間の種類ごとに、st の各行を使うかどうか(名前つきの論理ベクトルのリスト)。既定は main だけ
# 戻り値:list(cells = 期間の種類ごとのデータ, nfac = スタックごとの施設数)
build_cells <- function(fd, st, hol, use = list(main = rep(TRUE, nrow(st))), cnt = CELL_COUNTS) {
  if (is.data.frame(fd)) { fd$dn <- as.integer(fd$injury_date); fd <- split(fd, fd$era) }
  # 1つのスタック・1つの年(執行年または前年)について、0日目 d0 の前後 -28〜27 日の施設×日を取り出す
  slice <- function(era, d0) {
    x <- fd[[era]]; x <- x[x$dn >= as.integer(d0) - 28L & x$dn <= as.integer(d0) + 27L, ]
    x$off <- x$dn - as.integer(d0)
    x
  }
  # 施設の条件(SAP 第5節):-28〜-1 日目と 0〜27 日目の両方に全外傷の登録が1件以上
  qualifies <- function(x) intersect(unique(x$facility[x$off < 0 & x$n_all > 0]),
                                     unique(x$facility[x$off >= 0 & x$n_all > 0]))
  out <- setNames(vector("list", length(use)), names(use))
  nfac <- setNames(integer(nrow(st)), st$stack)
  for (i in seq_len(nrow(st))) {
    arms <- list(exec = st$exec_date[i], control = st$control_date[i])
    sl <- lapply(arms, function(d0) slice(st$era[i], d0))
    fac <- sort(Reduce(intersect, lapply(sl, qualifies)))      # 執行年と前年の両方で条件を満たす施設
    nfac[i] <- length(fac)
    if (!length(fac)) next
    for (k in names(use)) if (use[[k]][i]) for (a in names(arms)) for (p in names(CELL_PERIODS[[k]])) {
      offs <- CELL_PERIODS[[k]][[p]]
      x <- sl[[a]]; x <- x[x$off %in% offs & x$facility %in% fac, ]
      m <- matrix(0L, length(fac), length(cnt), dimnames = list(fac, cnt))   # 0件のセルも残す
      if (nrow(x)) { s <- rowsum(as.matrix(x[, cnt]), x$facility); m[rownames(s), ] <- s }
      out[[k]][[length(out[[k]]) + 1L]] <- data.frame(
        stack = st$stack[i], exec_date = st$exec_date[i], era = st$era[i], facility = fac,
        arm = a, period = p, year = as.integer(format(arms[[a]], "%Y")),          # 暦年は0日目の年
        days = length(offs), holidays = sum((arms[[a]] + offs) %in% hol),
        m, row.names = NULL, stringsAsFactors = FALSE)
    }
  }
  list(cells = lapply(out, function(l) do.call(rbind, l)), nfac = nfac)
}
