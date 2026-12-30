# R/06_RunAnalysis.R
# 解析の実行(SAP 第2.6版 第8〜11節、第17節)。階層ベイズ差分の差分法
#
# 使い方:
#   Rscript R/06_RunAnalysis.R                     人工データで全部の解析を動かす(既定)
#   Rscript R/06_RunAnalysis.R --data=real         実データ。git に未コミットの変更がないときだけ動く
#   そのほかの引数:
#     --steps=prior,main,secondary,ext,sens,pretrend,era1,loo,freq,yearly,placebo,sim   実行する解析(既定は sim 以外すべて)
#     --workers=3        同時に当てはめるモデルの数(1つのモデルは4本の連鎖で4コアを使う)
#     --placebo-n=1000   偽の執行日の組の数(既定:実データ 1000、人工データ 50)
#     --sim-n=50         人工データの組の数(真の率比ごと。--steps=sim のとき)
#     --tag=名前         出力フォルダの名前に付ける文字(同じ設定で2回実行して比べるときなど)
#
# 途中で止まっても、同じ命令をもう一度実行すれば、済んだ解析は保存した結果を読んで飛ばす。
# p 値、有意性の記号、区切りによる分類は出力しない(SAP 第9節)。率比とオッズ比は「執行あり÷執行なし」。

source("R/05_ModelFunctions.R")
suppressPackageStartupMessages(library(parallel))

arg <- function(name, default) {
  a <- grep(paste0("^--", name, "="), commandArgs(TRUE), value = TRUE)
  if (length(a)) sub(paste0("^--", name, "="), "", a[1]) else default
}
MODE <- arg("data", "synthetic"); stopifnot(MODE %in% c("synthetic", "real"))
ALL_STEPS <- c("prior", "main", "secondary", "ext", "sens", "pretrend", "era1", "loo", "freq", "yearly", "placebo")
STEPS <- strsplit(arg("steps", paste(ALL_STEPS, collapse = ",")), ",")[[1]]
stopifnot(all(STEPS %in% c(ALL_STEPS, "sim")), !("sim" %in% STEPS && MODE == "real"))
WORKERS <- as.integer(arg("workers", "3"))
PLACEBO_SETS <- as.integer(arg("placebo-n", if (MODE == "real") "1000" else "50"))
SIM_N <- as.integer(arg("sim-n", "50"))
TAG <- arg("tag", "")
note <- if (MODE == "synthetic") "(人工データ)" else ""   # 図の題に付ける

data_dir <- path.expand("~/Dropbox/Datahouse/AssaultAfterExecution")
git_hash <- system("git rev-parse HEAD", intern = TRUE)
if (MODE == "real") {
  dirty <- system("git status --porcelain", intern = TRUE)
  if (length(dirty)) stop("実データでは、git に未コミットの変更がないときだけ実行できます。未コミットの変更: ", length(dirty), " 件")
}
out_dir <- file.path(data_dir, paste0(if (MODE == "real") paste0("results_", substr(git_hash, 1, 7)) else "synthetic_v26", TAG))
for (s in c("jobs", "fig", "tab", "placebo", "sim")) dir.create(file.path(out_dir, s), recursive = TRUE, showWarnings = FALSE)
# コンパイルしたモデルを使い回す(Stan のコードが同じなら、コンパイルは1回で済む)
options(cmdstanr_write_stan_file_dir = file.path(data_dir, "stan_cache"), width = 200)
dir.create(getOption("cmdstanr_write_stan_file_dir"), showWarnings = FALSE)

cat("== 実行の記録 ==\n")
cat("データ:", if (MODE == "real") "実データ" else "人工データ(実際の件数は使っていない)", "\n")
cat("コミット:", git_hash, "\n日時:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
cat("R", as.character(getRversion()), " brms", as.character(packageVersion("brms")), " cmdstanr", as.character(packageVersion("cmdstanr")),
    " CmdStan", cmdstanr::cmdstan_version(), " glmmTMB", as.character(packageVersion("glmmTMB")), "\n")
cat("負の二項分布の形状の上限:", SHAPE_UB, "(SAP 第8節)\n")
cat("乱数の種:", SEED, " 出力先:", out_dir, "\n\n")

# ---------------------------------------------------------------------------------------------
# データの読み込み
# ---------------------------------------------------------------------------------------------
STRUCT <- c("stack", "exec_date", "era", "facility", "arm", "period", "year", "days", "holidays")
stacks <- read.csv("reference/stacks_provisional.csv", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
stacks$exec_date <- as.Date(stacks$exec_date); stacks$control_date <- as.Date(stacks$control_date)
exd <- read.csv("reference/execution_dates.csv", fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
real_dates <- as.Date(exd[["執行日"]])
hol <- as.Date(read.csv("reference/holidays.csv", fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)[["日付"]])

read_cells <- function(k) {
  f <- file.path(data_dir, paste0("cells_", k, ".rds"))
  if (MODE == "real") return(readRDS(f))
  # 人工データ:構造の列だけを読み、件数の列は読み込んだ直後に捨てる。件数は人工的に作る(真の率比 0.8)
  make_synth_cells(readRDS(f)[, STRUCT], rr = 0.8, tau = 0.1, seed = SEED + match(k, names(CELL_PERIODS)),
                   ref = if (k == "pretrend") "wk_m1" else "pre")
}
read_fd <- function() {
  f <- file.path(data_dir, "facility_day.rds")
  if (MODE == "real") return(readRDS(f))
  make_synth_fd(readRDS(f)[, c("era", "facility", "injury_date")], seed = SEED)     # 件数の列は捨てる
}
cells <- lapply(setNames(names(CELL_PERIODS), names(CELL_PERIODS)), read_cells)

# ---------------------------------------------------------------------------------------------
# 解析の定義(1つの解析 = 1つの関数。結果の要約だけを保存する)
# ---------------------------------------------------------------------------------------------
bayes_job <- function(data, y, trials = NULL, offset = FALSE, add_year = FALSE, beta_sd = PRIOR_SD$beta, tau_sd = PRIOR_SD$tau,
                      keep_draws = FALSE, pretrend = FALSE, prior_only = FALSE, subset = NULL) {
  force(data); force(y); force(subset)
  function(compile_only = FALSE) {
    d0 <- if (is.null(subset)) data else data[subset(data), ]
    if (pretrend) {
      d <- prep_cells(d0, y, ref = "wk_m1")
      X <- build_design(d, did_periods = c("wk_m4", "wk_m3", "wk_m2", "post"), ref = "wk_m1")
      re <- c("facility", "exec_stack")                           # 執行ごとの効果の違いは入れない(SAP 第11節)
    } else {
      d <- prep_cells(d0, y, trials = trials)
      X <- build_design(d, add_year = add_year)
      re <- c("facility", "exec_stack", "did_stack")
    }
    if (compile_only) return(fit_bayes(d, X, binomial = !is.null(trials), offset = offset, re = re, beta_sd = beta_sd, tau_sd = tau_sd,
                                       chains = 0, compile_only = TRUE))
    res <- fit_bayes(d, X, binomial = !is.null(trials), offset = offset, re = re, beta_sd = beta_sd, tau_sd = tau_sd, prior_only = prior_only)
    collect_fit(res, did = if (pretrend) "b_did_post" else "b_did", beta_sd = beta_sd, ppc = !prior_only, keep_draws = keep_draws)
  }
}
M <- cells$main
jobs <- list()
if ("prior" %in% STEPS) jobs$prior_only <- bayes_job(M, "n_assault", prior_only = TRUE, keep_draws = TRUE)
if ("main" %in% STEPS) jobs$main <- bayes_job(M, "n_assault", keep_draws = TRUE)
if ("secondary" %in% STEPS) {
  jobs$prop_assault <- bayes_job(M, "n_assault", trials = "n_all")
  jobs$prop_iss16   <- bayes_job(M, "n_assault_iss16", trials = "n_all")
  jobs$prop_died    <- bayes_job(M, "n_assault_died", trials = "n_all")
  jobs$count_iss16   <- bayes_job(M, "n_assault_iss16")
  jobs$count_died    <- bayes_job(M, "n_assault_died")
  jobs$count_stabgun <- bayes_job(M, "n_assault_stabgun")
  jobs$negctl_accident <- bayes_job(M, "n_accident")
}
if ("ext" %in% STEPS) {
  jobs$ext7  <- bayes_job(cells$ext7, "n_assault", offset = TRUE)
  jobs$ext14 <- bayes_job(cells$ext14, "n_assault", offset = TRUE)
}
if ("sens" %in% STEPS) {
  jobs$sens_beta_0.1 <- bayes_job(M, "n_assault", beta_sd = 0.1)
  jobs$sens_beta_1   <- bayes_job(M, "n_assault", beta_sd = 1)
  jobs$sens_tau_0.5  <- bayes_job(M, "n_assault", tau_sd = 0.5)
  jobs$sens_year     <- bayes_job(M, "n_assault", add_year = TRUE)
}
if ("pretrend" %in% STEPS) jobs$pretrend <- bayes_job(cells$pretrend, "n_assault", pretrend = TRUE)
if ("era1" %in% STEPS) jobs$era1 <- bayes_job(M, "n_assault", subset = function(d) d$era == "Era1")
if ("loo" %in% STEPS) for (s in sort(unique(M$stack))) local({
  s0 <- s; jobs[[sprintf("loo_%02d", s0)]] <<- bayes_job(M, "n_assault", subset = function(d) d$stack != s0)
})

# ---------------------------------------------------------------------------------------------
# 実行(済んだ解析は飛ばす。経過は jobs/ に保存する)
# ---------------------------------------------------------------------------------------------
job_file <- function(n) file.path(out_dir, "jobs", paste0(n, ".rds"))
todo <- names(jobs)[!file.exists(job_file(names(jobs)))]
cat("ベイズのモデル:", length(jobs), "個(うち未実行", length(todo), "個)\n")
if (length(todo)) {
  # 並列で同じモデルを同時にコンパイルしないよう、先に1つずつコンパイルだけを行う
  for (n in todo) invisible(jobs[[n]](compile_only = TRUE))
  r <- mclapply(todo, function(n) {
    x <- tryCatch(jobs[[n]](), error = function(e) structure(conditionMessage(e), class = "job_error"))
    if (!inherits(x, "job_error")) saveRDS(x, job_file(n))
    if (inherits(x, "job_error")) x else "ok"
  }, mc.cores = WORKERS, mc.preschedule = FALSE)
  bad <- todo[vapply(r, function(x) !identical(x, "ok"), NA)]
  if (length(bad)) { cat("エラーになった解析:\n"); for (n in bad) cat(" ", n, ":", as.character(r[[match(n, todo)]]), "\n"); stop("解析が途中で止まりました") }
}
res <- lapply(setNames(names(jobs), names(jobs)), function(n) readRDS(job_file(n)))

# ---------------------------------------------------------------------------------------------
# 出力(表は tab/、図は fig/)
# ---------------------------------------------------------------------------------------------
r3 <- function(x) { i <- vapply(x, is.numeric, NA); x[i] <- lapply(x[i], function(v) round(v, 3)); x }
show <- function(title, df, file = NULL) {
  cat("\n==", title, "==\n"); print(r3(df), row.names = FALSE)
  if (!is.null(file)) write.csv(df, file.path(out_dir, "tab", file), row.names = FALSE, fileEncoding = "UTF-8")
}
est_row <- function(n, label) if (!is.null(res[[n]])) cbind(解析 = label, res[[n]]$est[res[[n]]$est$term == "did", -1],
                                                              段階 = res[[n]]$stage, 計算の成否 = if (res[[n]]$success) "条件を満たす" else "条件を満たさない")
labels <- c(main = "主要:第三者行為の件数(率比)",
            prop_assault = "副次:全外傷に占める第三者行為の割合(オッズ比)", prop_iss16 = "副次:全外傷に占める ISS 16以上の第三者行為の割合(オッズ比)",
            prop_died = "副次:全外傷に占める院内死亡の第三者行為の割合(オッズ比)", count_iss16 = "副次:第三者行為の ISS 16以上の件数(率比)",
            count_died = "副次:第三者行為の院内死亡の件数(率比)", count_stabgun = "副次:第三者行為の刺創・銃創の件数(率比)",
            negctl_accident = "陰性対照:不慮の事故の件数(率比)", ext7 = "窓の延長:7〜13日目(率比)", ext14 = "窓の延長:14〜27日目(率比)",
            sens_beta_0.1 = "感度分析:β の事前分布 正規(0, 0.1)", sens_beta_1 = "感度分析:β の事前分布 正規(0, 1)",
            sens_tau_0.5 = "感度分析:τ の事前分布 半正規(0, 0.5)", sens_year = "感度分析:暦年の項を加えたモデル", era1 = "感度分析:Era1 だけ")

# 事前分布の照合(prior_summary)と、計算の成否
chk <- do.call(rbind, lapply(names(res), function(n) { x <- res[[n]]; g <- x$diag[nrow(x$diag), ]
  data.frame(解析 = n, 事前分布の照合 = if (x$prior_ok) "一致" else "不一致", 段階 = x$stage, 計算の成否 = if (x$success) "条件を満たす" else "条件を満たさない",
             Rhat最大 = g$rhat_max, ESS_βτ最小 = g$ess_key_min, ESS_ほか最小 = g$ess_other_min, 発散 = g$divergent,
             βとτは条件を満たす = if (isTRUE(g$key_ok)) "満たす" else "満たさない", 除いた列 = length(x$dropped), 行数 = x$n_obs, 分 = x$minutes,
             形状の上限 = { u <- x$prior_table$ub[x$prior_table$class == "shape"]; if (length(u)) as.character(u) else "(二項分布)" },
             階層にした項 = x$random_terms) }))
if (!is.null(chk)) show("計算の成否と事前分布の照合(全モデル。段階0:adapt_delta 0.95。段階1:adapt_delta 0.99、採用回数2倍。段階2:adapt_delta 0.99、採用回数4倍)", chk, "00_diagnostics.csv")
# 段階ごとの経過(次の段階に進んだモデルだけ、複数の行になる)
stg <- do.call(rbind, lapply(names(res), function(n) { g <- res[[n]]$diag
  data.frame(解析 = n, 段階 = g$stage, 条件 = ifelse(g$success, "満たす", "満たさない"), Rhat最大 = g$rhat_max, ESS_βτ最小 = g$ess_key_min, ESS_ほか最小 = g$ess_other_min,
             発散 = g$divergent, 満たさない母数の数 = g$n_unmet, 分 = g$minutes) }))
if (!is.null(stg)) show("段階ごとの経過(全モデル)", stg, "00_stages.csv")
# 最後の段階でも条件を満たさなかったモデル:満たさなかった母数の名前と値、発散の数、β と τ が条件を満たすか(SAP 第17節)
um <- do.call(rbind, lapply(names(res), function(n) unmet_report(n, res[[n]])))
if (!is.null(um)) show("計算の条件を満たさなかったモデル:満たさなかった母数とその値", um, "00_unmet_parameters.csv") else if (length(res)) cat("\n計算の条件を満たさなかったモデル:なし\n")
if (!is.null(res$main)) show("主要アウトカムのモデルに渡った事前分布(prior_summary() から。係数は種類ごとに1行)", {
  pt <- res$main$prior_table; pt$coef <- sub("^(S_|SP_).*", "\\1*", pt$coef); unique(pt) }, "00_prior_summary_main.csv")

if (!is.null(res$prior_only)) {
  p <- rbind(cbind(由来 = "事前分布だけからの抽出", res$prior_only$est[, -1]), cbind(由来 = "正規分布から直接計算", prior_rr()))
  show("事前分布だけから決まる確率(β は 正規(0, 0.35))", p, "01_prior_only.csv")
}
if (!is.null(res$main)) {
  x <- res$main
  show("主要アウトカム:率比(執行あり÷執行なし)、95%信用区間、事後確率と事前確率",
       rbind(cbind(由来 = "事後分布", x$est[, -1]), cbind(由来 = "事前分布", x$prior)), "02_main.csv")
  show("主要アウトカム:執行ごとの効果の違い τ と、ほかの標準偏差・形状", x$scale_pars, "02_main_scale.csv")
  show("主要アウトカム:事後予測による確認", x$ppc, "02_main_ppc.csv")
  cat("切片の事前分布の中央(中心化した後の切片にかかる):", round(x$icpt_center, 3), "\n")
  sr <- merge(x$stack_rr, stacks[, c("stack", "exec_date", "era")], by = "stack")
  sr$persons <- as.integer(exd[["執行人数"]][match(sr$exec_date, real_dates)])
  sr <- sr[order(-sr$persons, sr$exec_date), ]                    # 執行人数の多い順
  sr$label <- sprintf("%s(%d人)", format(sr$exec_date), sr$persons)
  show("主要アウトカム:執行ごとの率比(全体の平均に引き寄せられた値。執行人数の多い順)", sr[, c("label", "era", "rr", "lo", "hi")], "02_main_by_execution.csv")
  save_fig(fig_posterior(x$draws$b, PRIOR_SD$beta, paste0("率比の事後分布", note)), file.path(out_dir, "fig", "main_posterior.pdf"))
  save_fig(fig_curve(x$curve, x$prior_curve, paste0("x%以上減る確率", note)), file.path(out_dir, "fig", "main_reduction_curve.pdf"))
  save_fig(fig_forest(sr, paste0("執行ごとの率比(執行人数の多い順)", note)), file.path(out_dir, "fig", "main_by_execution.pdf"), h = 7)
  save_fig(fig_tau(x$draws$tau, PRIOR_SD$tau, paste0("執行ごとの効果の違い τ の事後分布", note)), file.path(out_dir, "fig", "main_tau.pdf"))
  write.csv(data.frame(tau = x$draws$tau), file.path(out_dir, "tab", "02_main_tau_draws.csv"), row.names = FALSE)
}
tab <- do.call(rbind, lapply(intersect(names(labels), names(res)), function(n) est_row(n, labels[[n]])))
if (!is.null(tab)) show("すべてのベイズのモデルの推定値(率比またはオッズ比。執行あり÷執行なし)", tab, "03_all_estimates.csv")
pp <- do.call(rbind, lapply(setdiff(names(res), "prior_only"), function(n) if (!is.null(res[[n]]$ppc)) cbind(解析 = n, res[[n]]$ppc)))
if (!is.null(pp)) write.csv(pp, file.path(out_dir, "tab", "03_all_ppc.csv"), row.names = FALSE, fileEncoding = "UTF-8")

if (!is.null(res$pretrend)) {
  e <- res$pretrend$est; wk <- c(did_wk_m4 = "−28〜−22日目", did_wk_m3 = "−21〜−15日目", did_wk_m2 = "−14〜−8日目", did_post = "0〜6日目")
  e$label <- wk[e$term]
  e <- rbind(e[1:3, c("label", "rr", "lo", "hi")], data.frame(label = "−7〜−1日目(基準)", rr = 1, lo = 1, hi = 1), e[4, c("label", "rr", "lo", "hi")])
  show("事前トレンド:週ごとの率比(−7〜−1日目を基準)", e, "04_pretrend.csv")
  save_fig(fig_forest(e, paste0("事前トレンド:週ごとの率比", note), "率比(−7〜−1日目を基準。執行年÷前年)"), file.path(out_dir, "fig", "pretrend.pdf"), h = 3.5)
}
loo <- grep("^loo_", names(res), value = TRUE)
if (length(loo)) {
  l <- do.call(rbind, lapply(loo, function(n) cbind(stack = as.integer(sub("loo_", "", n)), res[[n]]$est[, c("rr", "lo", "hi", "p_lt_0.9", "p_gt_1.11")],
                                                    段階 = res[[n]]$stage)))
  l$label <- paste0(format(stacks$exec_date[match(l$stack, stacks$stack)]), " を除く")
  show("執行イベントを1つずつ除いた推定", l[, c("label", "rr", "lo", "hi", "p_lt_0.9", "p_gt_1.11", "段階")], "05_leave_one_out.csv")
  save_fig(fig_forest(l, paste0("執行イベントを1つずつ除いた推定", note)), file.path(out_dir, "fig", "leave_one_out.pdf"), h = 7)
}

# 頻度論モデル(1回)
if ("freq" %in% STEPS) {
  f <- file.path(out_dir, "jobs", "freq.rds")
  if (!file.exists(f)) saveRDS(fit_freq(M), f)
  fr <- readRDS(f)
  show("頻度論モデル(負の二項混合効果モデル、暦年の項あり):率比と95%信頼区間(Wald法。推定の幅として示す)",
       data.frame(rr = fr$rr, lo = fr$lo, hi = fr$hi, 収束 = if (fr$converged) "収束した" else "収束しなかった",
                  除いたスタックx期間 = fr$n_zero_stack_period, 除いた列 = fr$n_dropped_cols, 行数 = fr$n_obs), "06_frequentist.csv")
}

# 年次推移の記述(執行日とは結び付けない。窓に限らない全症例。Era を分ける)
fd <- NULL
if (any(c("yearly", "placebo") %in% STEPS)) fd <- read_fd()
if ("yearly" %in% STEPS) {
  y <- as.integer(format(fd$injury_date, "%Y")); k <- y >= 2006 & y <= 2024
  g <- interaction(fd$era[k], y[k], drop = TRUE, sep = "|")
  s <- rowsum(as.matrix(fd[k, c("n_all", "n_assault", "n_accident")]), g)
  yr <- data.frame(era = sub("\\|.*", "", rownames(s)), year = as.integer(sub(".*\\|", "", rownames(s))), s,
                   facilities = as.vector(tapply(fd$facility[k], g, function(v) length(unique(v)))[rownames(s)]), row.names = NULL)
  yr$pct_assault <- 100 * yr$n_assault / yr$n_all
  show("年次推移(年ごと、Era 別)", yr, "07_yearly.csv")
  nm <- c(n_assault = "第三者行為(件)", n_accident = "不慮の事故(件)", n_all = "全外傷(件)", facilities = "登録施設数", pct_assault = "全外傷に占める第三者行為(%)")
  long <- do.call(rbind, lapply(names(nm), function(v) data.frame(era = yr$era, year = yr$year, measure = nm[[v]], value = yr[[v]])))
  long$measure <- factor(long$measure, levels = nm)
  save_fig(fig_yearly(long, paste0("年次推移", note)), file.path(out_dir, "fig", "yearly.pdf"), h = 7)
}

# 偽の執行日による比較(頻度論モデル。p 値は計算しない)
if ("placebo" %in% STEPS) {
  cand <- placebo_candidates(real_dates, hol)
  set.seed(SEED)
  sets <- list(); fail <- 0L
  while (length(sets) < PLACEBO_SETS) { s <- draw_placebo_set(cand); if (is.null(s)) fail <- fail + 1L else sets[[length(sets) + 1L]] <- s }
  sets_df <- data.frame(set = rep(seq_along(sets), lengths(sets)), date = do.call(c, sets))
  write.csv(sets_df, file.path(out_dir, "placebo", "placebo_sets.csv"), row.names = FALSE)
  cat("\n== 偽の執行日による比較 ==\n候補の日: Era1", sum(cand$era == "Era1"), " Era2", sum(cand$era == "Era2"),
      " / 作った組:", length(sets), " 作れなかった試行:", fail, "\n")
  fds <- fd; fds$dn <- as.integer(fds$injury_date); fds <- split(fds, fds$era)
  chunk <- split(seq_along(sets), ceiling(seq_along(sets) / 10))
  cf <- function(i) file.path(out_dir, "placebo", sprintf("chunk_%04d.rds", i))
  invisible(mclapply(which(!file.exists(cf(seq_along(chunk)))), function(i) {
    saveRDS(do.call(rbind, lapply(chunk[[i]], function(j) cbind(set = j, placebo_fit(sets[[j]], real_dates, fds, hol)))), cf(i))
  }, mc.cores = WORKERS * 4L, mc.preschedule = FALSE))
  pl <- do.call(rbind, lapply(cf(seq_along(chunk)), readRDS))
  # 実際の執行日による推定値(人工データでは、人工の施設×日から同じ手順でセルを作る)
  real_cells <- if (MODE == "real") M else build_cells(fds, stacks[stacks$base_ok, ], hol)$cells$main
  real_est <- fit_freq(real_cells)
  write.csv(pl, file.path(out_dir, "placebo", "placebo_estimates.csv"), row.names = FALSE)
  # 収束しなかった組:推定値は得られたが、収束の条件を満たさなかった組。推定値が得られなかった組:率比が計算できなかった組
  show("偽の執行日による比較:組の数と、実際の執行日による推定",
       data.frame(組の数 = nrow(pl), 推定値が得られなかった組 = sum(!pl$estimated), 収束しなかった組 = sum(pl$estimated & !pl$converged),
                  実際の執行日による推定値 = real_est$rr,
                  実際の執行日の推定 = if (!real_est$estimated) "推定値が得られなかった" else if (real_est$converged) "収束した" else "収束しなかった"),
       "08_placebo_counts.csv")
  qrow <- function(label, v) { q <- quantile(v, c(0.5, 0.025, 0.25, 0.75, 0.975))
    data.frame(分布 = label, 組の数 = length(v), 中央値 = q[[1]], p2.5 = q[[2]], p25 = q[[3]], p75 = q[[4]], p97.5 = q[[5]]) }
  show("偽の執行日による推定値(率比)の分布",
       rbind(qrow("推定値が得られたすべての組", pl$rr[pl$estimated]), qrow("収束しなかった組を除く", pl$rr[pl$converged])), "08_placebo.csv")
  save_fig(fig_placebo(pl$rr[pl$estimated], pl$converged[pl$estimated], real_est$rr, paste0("偽の執行日による比較", note)),
           file.path(out_dir, "fig", "placebo.pdf"), h = 6)
}

# ---------------------------------------------------------------------------------------------
# 人工データによる動作確認(--steps=sim。真の率比 1.0、0.8、0.7 の人工データに主解析のモデルを当てはめる)
# ---------------------------------------------------------------------------------------------
if ("sim" %in% STEPS) {
  struct <- readRDS(file.path(data_dir, "cells_main.rds"))[, STRUCT]       # 件数の列は読み込んだ直後に捨てる
  grid <- expand.grid(i = seq_len(SIM_N), rr = c(1, 0.8, 0.7))
  sf <- function(k) file.path(out_dir, "sim", sprintf("rr%.1f_%03d.rds", grid$rr[k], grid$i[k]))
  one <- function(k) {
    syn <- make_synth_cells(struct, rr = grid$rr[k], tau = 0.1, seed = SEED + 1000L * round(10 * grid$rr[k]) + grid$i[k])
    d <- prep_cells(syn, "n_assault"); X <- build_design(d)
    r <- fit_bayes(d, X)
    x <- collect_fit(r, ppc = FALSE)
    saveRDS(cbind(true_rr = grid$rr[k], i = grid$i[k], x$est[, -1], tau = x$tau$median, stage = r$stage, success = r$success,
                  key_ok = r$diag$key_ok[nrow(r$diag)], n_unmet = r$diag$n_unmet[nrow(r$diag)], divergent = r$diag$divergent[nrow(r$diag)],
                  minutes = r$minutes, total = sum(syn$n_assault)), sf(k))
  }
  left <- which(!file.exists(sf(seq_len(nrow(grid)))))
  cat("\n人工データの当てはめ:", nrow(grid), "回(うち未実行", length(left), "回)\n")
  if (length(left)) { one(left[1]); invisible(mclapply(left[-1], function(k) tryCatch(one(k), error = function(e) NULL), mc.cores = WORKERS, mc.preschedule = FALSE)) }
  sim <- do.call(rbind, lapply(sf(seq_len(nrow(grid)))[file.exists(sf(seq_len(nrow(grid))))], readRDS))
  write.csv(sim, file.path(out_dir, "tab", "09_sim_all.csv"), row.names = FALSE)
  qs <- function(v) paste(sprintf("%.2f", quantile(v, c(0.5, 0.025, 0.25, 0.75, 0.975))), collapse = " / ")
  ss <- do.call(rbind, lapply(split(sim, sim$true_rr), function(s) data.frame(
    真の率比 = s$true_rr[1], 組 = nrow(s), 事後中央値の平均 = exp(mean(log(s$rr))), 対数のずれの平均 = mean(log(s$rr) - log(s$true_rr)),
    事後中央値が1未満の組 = sum(s$rr < 1), 区間が真の値を含む組 = sum(s$lo <= s$true_rr & s$hi >= s$true_rr),
    区間の幅_上限割る下限の中央値 = median(s$hi / s$lo),
    段階0で条件を満たす = sum(s$stage == 0 & s$success), 段階1で条件を満たす = sum(s$stage == 1 & s$success),
    段階2で条件を満たす = sum(s$stage == 2 & s$success), 段階2でも条件を満たさない = sum(!s$success), 平均の分 = mean(s$minutes))))
  show("人工データ:率比の向き、ずれ、区間が真の値を含む割合、段階", ss[order(-ss$真の率比), ], "09_sim_summary.csv")
  pq <- do.call(rbind, lapply(split(sim, sim$true_rr), function(s) data.frame(真の率比 = s$true_rr[1],
    t(vapply(c("p_lt_0.9", "p_lt_0.8", "p_lt_0.7", "p_gt_1.11", "p_gt_1.25", "p_gt_1.43"), function(v) qs(s[[v]]), "")), check.names = FALSE)))
  show("人工データ:事後確率の分布(中央値 / 2.5%点 / 25%点 / 75%点 / 97.5%点)", pq[order(-pq$真の率比), ], "09_sim_probabilities.csv")
}
cat("\n終了:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
