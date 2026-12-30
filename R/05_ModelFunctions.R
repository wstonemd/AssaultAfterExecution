# R/05_ModelFunctions.R
# 解析の関数(SAP 第2.6版 第8〜11節、第17節)。階層ベイズ差分の差分法。R/06_RunAnalysis.R から読み込む。
# - 率比とオッズ比は、すべて「執行あり÷執行なし」の向き
# - p 値、有意性の記号、区切りによる分類は、計算も出力もしない(SAP 第9節)

suppressPackageStartupMessages({ library(brms); library(posterior) })
source("R/fn_StacksCells.R")

SEED <- 20261228L
RR_CUTS <- c(0.9, 0.8, 0.7)                 # 減る側の目盛り。増える側は逆数
PRIOR_SD <- list(beta = 0.35, tau = 0.2, exec_year = 0.5, other = 0.5, stack = 1, year = 1,
                 sd_facility = 1, sd_exec_stack = 0.5)
SHAPE_UB <- 1000                            # 負の二項分布の形状の上限(SAP 第8節。負の二項分布を用いるベイズのモデルすべてに共通)

# ---------------------------------------------------------------------------------------------
# 1. データの準備と計画行列
# ---------------------------------------------------------------------------------------------

# セルデータに、モデルで使う列を加える
#   y      : アウトカムの列名
#   trials : 割合のアウトカムの分母の列名(全外傷が0件のセルは除く。SAP 第17節)
#   ref    : 基準とする期間(主解析と窓の延長は "pre"、事前トレンドは "wk_m1")
prep_cells <- function(d, y, trials = NULL, ref = "pre") {
  d$n <- as.integer(d[[y]])
  if (!is.null(trials)) { d$trials <- as.integer(d[[trials]]); d <- d[d$trials > 0, ] }
  d$exec_year <- as.integer(d$arm == "exec")
  d$post <- as.integer(d$period != ref)
  d$did <- d$exec_year * d$post
  d$stack <- factor(d$stack)
  d$holidays7 <- d$holidays / d$days * 7          # 7日あたりの祝日日数(SAP 第17節)
  rownames(d) <- NULL
  d
}

# 暦年の項(SAP 第11節):Era1 は自由度3の自然スプライン、Era2 は線形。
# 切片、スタック、執行年の項に吸収される成分を除き、標準偏差1にそろえる。
year_terms <- function(d) {
  e1 <- d$era == "Era1"
  Z <- matrix(0, nrow(d), 0)
  if (length(unique(d$year[e1])) >= 4) {
    B <- matrix(0, nrow(d), 3); B[e1, ] <- splines::ns(d$year[e1], df = 3)
    colnames(B) <- paste0("yr_e1_", 1:3); Z <- cbind(Z, B)
  }
  if (any(!e1)) Z <- cbind(Z, yr_e2 = ifelse(e1, 0, d$year - mean(d$year[!e1])))
  if (!ncol(Z)) return(Z)
  A <- cbind(1, model.matrix(~ 0 + stack, d), d$exec_year)
  R <- qr.resid(qr(A), Z); colnames(R) <- colnames(Z)
  s <- apply(R, 2, sd)
  R <- R[, s > 1e-8 * max(1, apply(Z, 2, sd)), drop = FALSE]
  if (ncol(R)) R <- sweep(R, 2, apply(R, 2, sd), "/")
  R
}

# 計画行列を作り、階数を調べて、推定できない列を除く(SAP 第17節)。
# 執行年×期間の列(did で始まる列)は必ず残す。
#   did_periods : 執行年×期間の列を作る期間。主解析は NULL(列 did を1つ)。事前トレンドは基準以外の期間
build_design <- function(d, did_periods = NULL, add_year = FALSE, ref = "pre") {
  X <- cbind(exec_year = d$exec_year)
  if (is.null(did_periods)) X <- cbind(X, did = d$did)
  else for (p in did_periods) { X <- cbind(X, d$exec_year * (d$period == p)); colnames(X)[ncol(X)] <- paste0("did_", p) }
  X <- cbind(X, holidays7 = d$holidays7)
  S <- model.matrix(~ 0 + stack, d); colnames(S) <- paste0("S_", levels(d$stack))
  S <- S[, -1, drop = FALSE]                                     # スタック(1つ目を基準)
  per <- setdiff(unique(d$period), ref)
  SP <- do.call(cbind, lapply(per, function(p) {                 # スタック×期間(基準の期間を除く)
    M <- model.matrix(~ 0 + stack, d) * (d$period == p); colnames(M) <- paste0("SP_", levels(d$stack), "_", p); M }))
  X <- cbind(X, S, SP)
  if (add_year) X <- cbind(X, year_terms(d))
  # 階数の確認:did の列を先頭に置いて QR 分解し、後ろの列から落とす
  first <- grep("^did", colnames(X)); ord <- c(first, setdiff(seq_len(ncol(X)), first))
  q <- qr(cbind(1, X[, ord, drop = FALSE]), tol = 1e-9)
  keep <- q$pivot[seq_len(q$rank)]; keep <- setdiff(keep, 1L) - 1L
  kept <- colnames(X)[ord][sort(keep)]
  dropped <- setdiff(colnames(X), kept)
  stopifnot(all(colnames(X)[first] %in% kept))
  X <- X[, colnames(X) %in% kept, drop = FALSE]
  attr(X, "dropped") <- dropped                                  # 除いた列の名前
  X
}

# ---------------------------------------------------------------------------------------------
# 2. 事前分布(SAP 第8節の表)
# ---------------------------------------------------------------------------------------------

# 係数の名前から、SAP の表にある事前分布の標準偏差を返す
prior_sd_of <- function(xn, beta_sd = PRIOR_SD$beta) {
  ifelse(grepl("^did", xn), beta_sd,
  ifelse(xn == "exec_year", PRIOR_SD$exec_year,
  ifelse(grepl("^S_", xn), PRIOR_SD$stack,
  ifelse(grepl("^yr_", xn), PRIOR_SD$year, PRIOR_SD$other))))          # SP_(スタック×期間)と holidays7
}
fmt_sd <- function(x) formatC(x, format = "fg", digits = 6)

# 期待する事前分布の表(prior_summary() との照合にも使う)
expected_priors <- function(xn, negbin, re, beta_sd = PRIOR_SD$beta, tau_sd = PRIOR_SD$tau) {
  e <- data.frame(class = "b", coef = xn, group = "", prior = paste0("normal(0, ", fmt_sd(prior_sd_of(xn, beta_sd)), ")"), ub = "")
  e <- rbind(e, data.frame(class = "Intercept", coef = "", group = "", prior = "student_t(3, icpt_center, 2.5)", ub = ""))
  add <- function(coef, group, sd) data.frame(class = "sd", coef = coef, group = group, prior = paste0("normal(0, ", fmt_sd(sd), ")"), ub = "")
  if ("facility" %in% re)   e <- rbind(e, add("Intercept", "facility", PRIOR_SD$sd_facility))
  if ("exec_stack" %in% re) e <- rbind(e, add("exec_year", "stack", PRIOR_SD$sd_exec_stack))
  if ("did_stack" %in% re)  e <- rbind(e, add("did", "stack", tau_sd))
  if (negbin) e <- rbind(e, data.frame(class = "shape", coef = "", group = "", prior = "inv_gamma(0.4, 0.3)", ub = as.character(SHAPE_UB)))
  e
}
# 形状には上限(列 ub)を付ける
make_priors <- function(e) do.call(c, lapply(seq_len(nrow(e)), function(i) {
  a <- list(prior = e$prior[i], class = e$class[i])
  if (nzchar(e$ub[i])) a$ub <- as.numeric(e$ub[i])
  if (nzchar(e$coef[i])) a$coef <- e$coef[i]
  if (nzchar(e$group[i])) a$group <- e$group[i]
  do.call(set_prior, a)
}))
# brms に渡った事前分布が期待どおりかを確かめる(半正規は、下限0つきの normal として現れる)。
# 形状の上限も照合する。表にない係数や標準偏差(施設×年の項など)が入っていないことも確かめる。
check_priors <- function(fit, e) {
  ps <- as.data.frame(prior_summary(fit))
  key <- function(x) paste(x$class, x$coef, x$group, sep = "|")
  j <- match(key(e), key(ps))
  ub <- ifelse(is.na(ps$ub[j]), "", as.character(ps$ub[j]))
  ok <- !is.na(j) & gsub(" ", "", ps$prior[j]) == gsub(" ", "", e$prior) & ub == e$ub
  # 表にない係数や標準偏差がないこと
  rest <- ps[!(key(ps) %in% key(e)) & nzchar(ps$coef) & ps$class %in% c("b", "sd"), ]
  list(ok = all(ok) && nrow(rest) == 0, n_checked = nrow(e), n_bad = sum(!ok) + nrow(rest),
       table = unique(ps[j, c("prior", "class", "coef", "group", "lb", "ub")]))
}

# ---------------------------------------------------------------------------------------------
# 3. ベイズのモデルの当てはめ
# ---------------------------------------------------------------------------------------------

model_formula <- function(xn, binomial, re, offset) {
  rhs <- c(xn, if (offset) "offset(log(days))",
           if ("facility" %in% re) "(1 | facility)",
           if ("exec_stack" %in% re) "(0 + exec_year | stack)", if ("did_stack" %in% re) "(0 + did | stack)")
  as.formula(paste(if (binomial) "n | trials(trials)" else "n", "~", paste(rhs, collapse = " + ")))
}

# 切片の事前分布の中央:平均件数(オフセットがあれば1日あたり)または平均割合を、リンク関数で変換した値。
# brms は説明変数を中心化して当てはめるので、この事前分布は「中心化した後の切片」
# (すべての説明変数が平均の値をとるときの線形予測子)にかかる。
icpt_center_of <- function(d, binomial, offset) {
  tot <- max(sum(d$n), 0.5)                                   # 合計が0件でも計算できるようにする
  if (binomial) qlogis(tot / sum(d$trials)) else if (offset) log(tot / sum(d$days)) else log(tot / nrow(d))
}

# 計算の成否(SAP 第17節):すべての母数で R-hat < 1.01、β と τ の有効サンプルサイズ(中央部と裾)が
# 1,000 以上、ほかの母数で 400 以上、発散が0回。lp__ と lprior は母数ではないので対象にしない。
# judge_diag:母数ごとの表 s(variable、rhat、ess_bulk、ess_tail)と発散の数から、成否を判定する。
#   戻り値は1行の表。属性 "unmet" に、条件を満たさなかった母数の名前と値を付ける。
#   key_ok は、β と τ が R-hat と有効サンプルサイズの条件を満たすか。
is_key_par <- function(v) grepl("^b_did", v) | v == "sd_stack__did"
judge_diag <- function(s, div) {
  s <- as.data.frame(s); key <- is_key_par(s$variable)
  ess <- pmin(s$ess_bulk, s$ess_tail)
  bad <- is.na(s$rhat) | s$rhat >= 1.01 | is.na(ess) | ess < ifelse(key, 1000, 400)
  ess_min <- function(i) if (any(i)) min(ess[i], na.rm = TRUE) else NA_real_
  out <- data.frame(rhat_max = max(s$rhat, na.rm = TRUE), ess_key_min = ess_min(key), ess_other_min = ess_min(!key),
                    divergent = div, n_par = nrow(s), n_unmet = sum(bad), key_ok = !any(bad & key))
  out$success <- !any(bad) && div == 0
  attr(out, "unmet") <- data.frame(variable = s$variable[bad], kind = ifelse(key[bad], "β または τ", "ほかの母数"),
                                   rhat = s$rhat[bad], ess_bulk = s$ess_bulk[bad], ess_tail = s$ess_tail[bad])
  out
}
diag_fit <- function(fit) {
  dr <- as_draws_array(fit)
  v <- setdiff(variables(dr), c("lp__", "lprior"))
  s <- summarise_draws(subset_draws(dr, variable = v), rhat = rhat, ess_bulk = ess_bulk, ess_tail = ess_tail)
  judge_diag(s, sum(subset(nuts_params(fit), Parameter == "divergent__")$Value))
}
# 条件を満たさなかった解析について、出力と結果の表に残す内容をまとめる(SAP 第17節)。
#   x は、保存した要約(stage、success、diag、unmet)。条件を満たしていれば NULL を返す。
unmet_report <- function(name, x) {
  if (isTRUE(x$success)) return(NULL)
  g <- x$diag[nrow(x$diag), ]; u <- x$unmet
  if (is.null(u) || !nrow(u)) u <- data.frame(variable = "(満たさない母数はない。発散だけ)", kind = "", rhat = NA_real_, ess_bulk = NA_real_, ess_tail = NA_real_)
  data.frame(解析 = name, 段階 = x$stage, 満たさなかった母数 = u$variable, 種類 = u$kind, Rhat = u$rhat, ESS_中央部 = u$ess_bulk, ESS_裾 = u$ess_tail,
             発散 = g$divergent, βとτは条件を満たす = if (isTRUE(g$key_ok)) "満たす" else "満たさない", row.names = NULL)
}

# 段階をふんで当てはめる(SAP 第17節)
#   段階0:adapt_delta 0.95、採用 2,000 回
#   段階1:adapt_delta 0.99、採用回数を2倍(4,000 回)
#   段階2:adapt_delta 0.99、採用回数を4倍(8,000 回)
# 条件を満たした段階で止まる。段階2でも満たさなければ、success = FALSE のまま段階2の結果を返し、
# 満たさなかった母数とその値を残す(出力に明記する)。モデルの項と条件は、どの段階でも変えない。
# 戻り値:fit(最後に当てはめたもの)、stage、diag(各段階)、prior_check
fit_bayes <- function(d, X, binomial = FALSE, offset = FALSE,
                      re = c("facility", "exec_stack", "did_stack"),
                      beta_sd = PRIOR_SD$beta, tau_sd = PRIOR_SD$tau,
                      prior_only = FALSE, seed = SEED, cores = 4, chains = 4, warmup = 2000, sampling = 2000,
                      max_stage = 2, quiet = TRUE, init = 0.2, compile_only = FALSE) {   # init:初期値の範囲(±0.2 の一様乱数)
  dd <- cbind(d[, c("n", if (binomial) "trials", "days", "facility", "stack", "exec_year", "did")],
              X[, setdiff(colnames(X), c("exec_year", "did")), drop = FALSE])
  sv <- stanvar(icpt_center_of(d, binomial, offset), name = "icpt_center")
  diags <- list(); t0 <- Sys.time()
  mult <- c(1, 2, 4); adelta <- c(0.95, 0.99, 0.99)                # 段階0、1、2(SAP 第17節の表)
  e <- expected_priors(colnames(X), !binomial, re, beta_sd, tau_sd)
  fml <- model_formula(colnames(X), binomial, re, offset)
  for (stage in 0:max_stage) {
    t1 <- Sys.time()
    fit <- brm(fml, data = dd,
               family = if (binomial) binomial() else negbinomial(),
               prior = make_priors(e), stanvars = sv, backend = "cmdstanr",
               chains = chains, cores = cores, warmup = warmup, iter = warmup + sampling * mult[stage + 1],
               control = list(adapt_delta = adelta[stage + 1]),
               sample_prior = if (prior_only) "only" else "no", seed = seed, init = init,
               refresh = 0, silent = if (quiet) 2 else 1)
    if (compile_only) return(invisible(NULL))                     # chains = 0 で呼ばれたとき:コンパイルだけ
    dg0 <- diag_fit(fit); unmet <- attr(dg0, "unmet")
    dg <- cbind(stage = stage, dg0, minutes = as.numeric(difftime(Sys.time(), t1, units = "mins"))); diags[[length(diags) + 1]] <- dg
    if (dg$success || prior_only) break
  }
  list(fit = fit, stage = stage, success = dg$success, diag = do.call(rbind, diags), unmet = unmet, prior_check = check_priors(fit, e),
       dropped = attr(X, "dropped"), minutes = as.numeric(difftime(Sys.time(), t0, units = "mins")),
       n_obs = nrow(dd), icpt_center = icpt_center_of(d, binomial, offset),
       random_terms = paste(grep("\\|", attr(terms(fml), "term.labels"), value = TRUE), collapse = " + "))
}

# ---------------------------------------------------------------------------------------------
# 4. 事後分布の要約(分類はしない。値だけを返す)
# ---------------------------------------------------------------------------------------------

# 対数率比の抽出 b から、率比の中央値、95%信用区間、減る側と増える側の確率を計算する
summarise_rr <- function(b) {
  q <- unname(quantile(b, c(0.5, 0.025, 0.975)))
  data.frame(rr = exp(q[1]), lo = exp(q[2]), hi = exp(q[3]),
             p_lt_0.9 = mean(b < log(0.9)), p_lt_0.8 = mean(b < log(0.8)), p_lt_0.7 = mean(b < log(0.7)),
             p_gt_1.11 = mean(b > -log(0.9)), p_gt_1.25 = mean(b > -log(0.8)), p_gt_1.43 = mean(b > -log(0.7)),
             p_lt_1 = mean(b < 0))
}
# 事前分布だけから決まる値(正規分布から直接計算)
prior_rr <- function(beta_sd = PRIOR_SD$beta) {
  p <- pnorm(log(RR_CUTS), 0, beta_sd)
  data.frame(rr = 1, lo = exp(qnorm(0.025, 0, beta_sd)), hi = exp(qnorm(0.975, 0, beta_sd)),
             p_lt_0.9 = p[1], p_lt_0.8 = p[2], p_lt_0.7 = p[3], p_gt_1.11 = p[1], p_gt_1.25 = p[2], p_gt_1.43 = p[3], p_lt_1 = 0.5)
}
# 「x%以上減る確率」の曲線(x は 0〜50%)
reduction_curve <- function(b, x = seq(0, 0.5, by = 0.005)) data.frame(x = x, p = vapply(x, function(z) mean(b < log(1 - z)), 0))
prior_curve <- function(beta_sd = PRIOR_SD$beta, x = seq(0, 0.5, by = 0.005)) data.frame(x = x, p = pnorm(log(1 - x), 0, beta_sd))

draws_of <- function(fit, v) as.numeric(as_draws_matrix(fit, variable = v))

# 執行ごとの率比(全体の平均に引き寄せられた値):exp(β + スタックごとのずれ)
stack_rr <- function(fit) {
  b <- draws_of(fit, "b_did")
  m <- as_draws_matrix(fit, variable = "^r_stack\\[.*,did\\]$", regex = TRUE)
  st <- sub("^r_stack\\[(.*),did\\]$", "\\1", colnames(m))
  q <- t(apply(m, 2, function(r) quantile(b + r, c(0.5, 0.025, 0.975))))
  data.frame(stack = as.integer(st), rr = exp(q[, 1]), lo = exp(q[, 2]), hi = exp(q[, 3]), row.names = NULL)
}
summarise_sd <- function(x) { q <- unname(quantile(x, c(0.5, 0.025, 0.975))); data.frame(median = q[1], lo = q[2], hi = q[3]) }

# 事後予測による確認(SAP 第17節):合計件数、0件のセルの割合、件数の分散
ppc_stats <- function(fit, ndraws = 1000) {
  y <- fit$data$n
  set.seed(SEED)                                   # 事後予測の抽出も再現できるよう、種を固定する
  yrep <- posterior_predict(fit, ndraws = ndraws)
  f <- list("合計件数" = sum, "0件のセルの割合" = function(v) mean(v == 0), "件数の分散" = var)
  do.call(rbind, lapply(names(f), function(k) {
    r <- apply(yrep, 1, f[[k]]); q <- unname(quantile(r, c(0.5, 0.025, 0.975)))
    data.frame(stat = k, observed = f[[k]](y), pred_median = q[1], pred_lo = q[2], pred_hi = q[3])
  }))
}

# 1つの当てはめから、保存する要約をまとめる(当てはめの本体は大きいので保存しない)
collect_fit <- function(res, did = "b_did", beta_sd = PRIOR_SD$beta, ppc = TRUE, keep_draws = FALSE) {
  fit <- res$fit
  vs <- grep("^b_did", variables(fit), value = TRUE)
  est <- do.call(rbind, lapply(vs, function(v) cbind(term = sub("^b_", "", v), summarise_rr(draws_of(fit, v)))))
  out <- list(est = est, prior = prior_rr(beta_sd), stage = res$stage, success = res$success, diag = res$diag, unmet = res$unmet,
              prior_ok = res$prior_check$ok, prior_table = res$prior_check$table, dropped = res$dropped,
              minutes = res$minutes, n_obs = res$n_obs, icpt_center = res$icpt_center, random_terms = res$random_terms)
  if ("sd_stack__did" %in% variables(fit)) {
    out$tau <- summarise_sd(draws_of(fit, "sd_stack__did")); out$stack_rr <- stack_rr(fit)
  }
  sdv <- grep("^sd_|^shape$", variables(fit), value = TRUE)
  out$scale_pars <- do.call(rbind, lapply(sdv, function(v) cbind(par = v, summarise_sd(draws_of(fit, v)))))
  if (ppc) out$ppc <- ppc_stats(fit)
  if (keep_draws) {
    out$draws <- list(b = draws_of(fit, did))
    if ("sd_stack__did" %in% variables(fit)) out$draws$tau <- draws_of(fit, "sd_stack__did")
    out$curve <- reduction_curve(out$draws$b); out$prior_curve <- prior_curve(beta_sd)
  }
  out
}

# ---------------------------------------------------------------------------------------------
# 5. 頻度論モデル(SAP 第11節、第17節。感度分析と、偽の執行日による比較に使う)
# ---------------------------------------------------------------------------------------------
# 負の二項混合効果モデル(glmmTMB)。項は、執行年、執行年×後、スタック、スタック×後、祝日日数、暦年の項、施設の切片。
# 執行ごとの効果の違いと、執行ごとの執行年と前年の違いは入れない。施設×年の項も入れない。
# 執行年と前年を合わせた件数が0件のスタック×期間を除く。
# 収束しなくても、推定値が得られればそのまま返し、converged = FALSE とする(SAP 第17節)。
# 率比と95%信頼区間(Wald法)だけを返す。検定統計量と p 値は取り出さない。
#   converged : 最適化が収束し、ヘッセ行列が正定値
#   estimated : 率比が計算できた(当てはめがエラーにならず、係数が有限)
fit_freq <- function(cells, y = "n_assault") {
  d <- prep_cells(cells, y)
  tot <- tapply(d$n, list(d$stack, d$period), sum)
  key <- paste(d$stack, d$period); zero <- outer(rownames(tot), colnames(tot), paste)[which(tot == 0)]
  d <- droplevels(d[!(key %in% zero), ])
  X <- build_design(d, add_year = TRUE)
  dd <- cbind(d[, c("n", "facility")], X)
  f <- as.formula(paste("n ~", paste(colnames(X), collapse = " + "), "+ (1 | facility)"))
  m <- tryCatch(suppressWarnings(glmmTMB::glmmTMB(f, data = dd, family = glmmTMB::nbinom2())), error = function(e) NULL)
  r <- data.frame(rr = NA_real_, lo = NA_real_, hi = NA_real_, log_rr = NA_real_, se = NA_real_); conv <- FALSE
  if (!is.null(m)) {
    conv <- isTRUE(m$fit$convergence == 0) && isTRUE(m$sdr$pdHess)
    b <- glmmTMB::fixef(m)$cond[["did"]]
    se <- tryCatch(suppressWarnings(sqrt(diag(vcov(m)$cond))[["did"]]), error = function(e) NA_real_)
    if (is.finite(b)) {
      r$rr <- exp(b); r$log_rr <- b
      if (is.finite(se)) { r$se <- se; r$lo <- exp(b - qnorm(0.975) * se); r$hi <- exp(b + qnorm(0.975) * se) }
    }
  }
  est <- is.finite(r$rr)
  cbind(r, estimated = est, converged = est && conv, n_zero_stack_period = length(zero),
        n_dropped_cols = length(attr(X, "dropped")), n_obs = nrow(d))
}

# ---------------------------------------------------------------------------------------------
# 6. 偽の執行日の選択(SAP 第17節)
# ---------------------------------------------------------------------------------------------
PLACEBO_N <- c(Era1 = 22L, Era2 = 2L)

prev_year_date <- function(d) {           # 前年の同じ月日(2月29日は NA)
  lt <- as.POSIXlt(d); feb29 <- lt$mon == 1 & lt$mday == 29
  lt$year <- lt$year - 1L
  out <- as.Date(format(lt, "%Y-%m-%d")); out[feb29] <- NA; out
}
# 候補の日:土日、祝日、12月29日〜1月3日を除く。Era1 では2007年12月以降。
# 執行年と前年の −28〜27 日目が同じ Era の期間に収まり、4つの窓に実際の執行日からその6日後までの期間が重ならない日。
placebo_candidates <- function(real_dates, hol) {
  d <- seq(as.Date("2007-12-01"), ERA2_END, by = "day")
  d <- d[!(as.POSIXlt(d)$wday %in% c(0, 6)) & !(d %in% hol)]
  ctl <- prev_year_date(d); d <- d[!is.na(ctl)]; ctl <- ctl[!is.na(ctl)]
  era <- ifelse(d + 27 <= ERA1_END, "Era1", ifelse(ctl - 28 >= ERA2_BEG & d + 27 <= ERA2_END, "Era2", NA))
  blocked <- vapply(seq_along(d), function(i) any((real_dates >= d[i] - 13 & real_dates <= d[i] + 6) |
                                                  (real_dates >= ctl[i] - 13 & real_dates <= ctl[i] + 6)), NA)
  ok <- !is.na(era) & !blocked
  data.frame(date = d[ok], control = ctl[ok], era = era[ok])
}
# 1組を選ぶ:Era ごとに候補を無作為な順に並べ、すでに選んだ日と互いに重ならない日を、先頭から順に採る
draw_placebo_set <- function(cand, n = PLACEBO_N) {
  pick <- lapply(names(n), function(e) {
    cc <- cand[cand$era == e, ]; cc <- cc[sample.int(nrow(cc)), ]
    d <- as.integer(cc$date); k <- as.integer(cc$control); sel <- integer(0)
    for (i in seq_along(d)) {
      if (length(sel) == n[[e]]) break
      a <- d[sel]; ka <- k[sel]
      clash <- any((a >= d[i] - 13 & a <= d[i] + 6) | (a >= k[i] - 13 & a <= k[i] + 6) |      # 既存の日が、候補の窓に重なる
                   (d[i] >= a - 13 & d[i] <= a + 6) | (d[i] >= ka - 13 & d[i] <= ka + 6))      # 候補の日が、既存の窓に重なる
      if (!clash) sel <- c(sel, i)
    }
    if (length(sel) < n[[e]]) return(NULL)
    cc$date[sel]
  })
  if (any(vapply(pick, is.null, NA))) return(NULL)
  sort(do.call(c, pick))
}
# 偽の執行日の1組について、スタックの判定(本解析と同じ関数)とセルの作成を行い、頻度論モデルを当てはめる
placebo_fit <- function(dates, real_dates, fd_split, hol) {
  st <- judge_stacks(dates, block_other = real_dates)
  stopifnot(all(st$base_ok), identical(as.vector(table(st$era)[names(PLACEBO_N)]), as.vector(PLACEBO_N)))
  bc <- build_cells(fd_split, st, hol)
  cbind(fit_freq(bc$cells$main), n_facility_stack = sum(bc$nfac), n_stack_no_facility = sum(bc$nfac == 0))
}

# ---------------------------------------------------------------------------------------------
# 7. 人工データ(動作確認用。実際の件数は使わない)
# ---------------------------------------------------------------------------------------------
# 報告済みの合計(主解析の4セルを合わせた値)。人工データの全体の平均をこれに合わせる
SYN_TOTALS <- c(n_all = 44526, n_assault = 582, n_accident = 37388, n_assault_iss16 = 199,
                n_assault_died = 46, n_assault_stabgun = 173, cell_days = 8880 * 7)

# セルの構造(施設、スタック、年、期間、祝日日数)だけから、人工の件数を作る
#   rr  : 真の率比(執行あり÷執行なし)の平均。tau : 執行ごとの効果の違い(対数の標準偏差)
make_synth_cells <- function(struct, rr = 1, tau = 0.1, seed = SEED, ref = "pre") {
  set.seed(seed)
  d <- struct; d$exec <- as.integer(d$arm == "exec"); d$post <- as.integer(d$period == "post" | grepl("^post", d$period))
  re <- function(g, sd) { u <- unique(g); setNames(rnorm(length(u), 0, sd), u)[as.character(g)] }
  u_f <- re(d$facility, 1); sp <- paste(d$stack, d$period)
  eta_a <- u_f + re(paste(d$facility, d$year), 0.3) + re(d$stack, 0.3) + ifelse(d$period == ref, 0, re(sp, 0.2)) +
           d$exec * re(d$stack, 0.2) + d$exec * d$post * re(d$stack, tau) + d$exec * d$post * log(rr) +
           log(d$days) - 0.1 * d$holidays / d$days * 7
  eta_o <- 0.8 * u_f + re(d$facility, 0.6) + re(paste(d$facility, d$year), 0.2) + re(sp, 0.1) + log(d$days)
  rate <- function(k) SYN_TOTALS[[k]] / SYN_TOTALS[["cell_days"]]
  mu_a <- exp(eta_a) / sum(exp(eta_a)) * rate("n_assault") * sum(d$days)
  mu_o <- exp(eta_o) / sum(exp(eta_o)) * (rate("n_all") - rate("n_assault")) * sum(d$days)
  a <- rnbinom(nrow(d), mu = mu_a, size = 2); o <- rnbinom(nrow(d), mu = mu_o, size = 5)
  frac <- function(k) SYN_TOTALS[[k]] / SYN_TOTALS[["n_assault"]]
  struct$n_all <- a + o; struct$n_assault <- a
  struct$n_accident <- rbinom(nrow(d), o, SYN_TOTALS[["n_accident"]] / (SYN_TOTALS[["n_all"]] - SYN_TOTALS[["n_assault"]]))
  struct$n_assault_iss16 <- rbinom(nrow(d), a, frac("n_assault_iss16"))
  struct$n_assault_died <- rbinom(nrow(d), a, frac("n_assault_died"))
  struct$n_assault_stabgun <- rbinom(nrow(d), a, frac("n_assault_stabgun"))
  struct
}
# 施設×日の構造(Era、施設、日)だけから、人工の施設×日のデータを作る(偽の執行日による比較の動作確認用)
make_synth_fd <- function(struct, seed = SEED) {
  set.seed(seed)
  n <- nrow(struct)
  struct$n_all <- 1L + rpois(n, 0.5)
  struct$n_assault <- rbinom(n, struct$n_all, 0.013)
  struct$n_accident <- rbinom(n, struct$n_all - struct$n_assault, 0.85)
  for (k in c("n_assault_iss16", "n_assault_died", "n_assault_stabgun")) struct[[k]] <- rbinom(n, struct$n_assault, 0.2)
  struct
}

# ---------------------------------------------------------------------------------------------
# 8. 図(判定の線や記号は描かない。率比1の線は目盛りとして薄く引く)
# ---------------------------------------------------------------------------------------------
INK <- "#1f4e79"; GREY <- "#8a8a8a"
theme_fig <- function() ggplot2::theme_minimal(base_size = 11, base_family = "HiraginoSans-W3") +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major = ggplot2::element_line(colour = "#e6e6e6", linewidth = 0.3),
                 plot.title.position = "plot", legend.position = "top")
save_fig <- function(p, file, w = 7, h = 4.5) ggplot2::ggsave(file, p, width = w, height = h, device = grDevices::cairo_pdf)

# 率比の事後分布と事前分布
fig_posterior <- function(b, beta_sd, title) {
  library(ggplot2)
  dn <- density(exp(b), from = 0.4, to = 2.5, n = 512)
  pr <- data.frame(x = dn$x, y = dlnorm(dn$x, 0, beta_sd))
  ggplot() + geom_area(aes(dn$x, dn$y), fill = INK, alpha = 0.25) + geom_line(aes(dn$x, dn$y, linetype = "事後分布"), colour = INK, linewidth = 0.7) +
    geom_line(aes(x, y, linetype = "事前分布"), data = pr, colour = GREY, linewidth = 0.6) +
    geom_vline(xintercept = 1, colour = GREY, linewidth = 0.3) +
    scale_x_log10(breaks = c(0.5, 0.7, 0.8, 0.9, 1, 1.11, 1.25, 1.43, 2)) +
    scale_linetype_manual(NULL, values = c("事後分布" = "solid", "事前分布" = "dashed")) +
    labs(x = "率比(執行あり÷執行なし)", y = "密度", title = title) + theme_fig()
}
# 「x%以上減る確率」の曲線
fig_curve <- function(curve, pcurve, title) {
  library(ggplot2)
  ggplot() + geom_line(aes(100 * x, p, linetype = "事後確率"), data = curve, colour = INK, linewidth = 0.7) +
    geom_line(aes(100 * x, p, linetype = "事前確率"), data = pcurve, colour = GREY, linewidth = 0.6) +
    scale_linetype_manual(NULL, values = c("事後確率" = "solid", "事前確率" = "dashed")) +
    scale_x_continuous(breaks = seq(0, 50, 10)) + scale_y_continuous(limits = c(0, 1)) +
    labs(x = "減少の大きさ x(%)", y = "x%以上減る確率", title = title) + theme_fig()
}
# 区間つきの点の図(執行ごとの率比、1つずつ除いた推定、事前トレンドなど)。行は与えた順に上から並べる
fig_forest <- function(df, title, xlab = "率比(執行あり÷執行なし)") {
  library(ggplot2)
  df$label <- factor(df$label, levels = rev(df$label))
  ggplot(df, aes(rr, label)) + geom_vline(xintercept = 1, colour = GREY, linewidth = 0.3) +
    geom_linerange(aes(xmin = lo, xmax = hi), colour = INK, linewidth = 0.5) + geom_point(colour = INK, size = 2) +
    scale_x_log10() + labs(x = xlab, y = NULL, title = title) + theme_fig()
}
# 年次推移(Era を分けて描く。Era の境目では線をつながない)
fig_yearly <- function(yr, title) {
  library(ggplot2)
  ggplot(yr, aes(year, value, group = era)) + geom_line(colour = INK, linewidth = 0.7) + geom_point(aes(shape = era), colour = INK, size = 2) +
    facet_wrap(~ measure, scales = "free_y", ncol = 2) + scale_shape_manual(NULL, values = c(Era1 = 16, Era2 = 1)) +
    labs(x = "年", y = NULL, title = title) + theme_fig()
}
# 偽の執行日による推定値の分布と、実際の推定値。
# 推定値が得られたすべての組と、収束しなかった組を除いた組を、同じ形式で上下に並べる(SAP 第17節)
fig_placebo <- function(fake_rr, converged, real_rr, title) {
  library(ggplot2)
  lv <- c(sprintf("推定値が得られたすべての組(%d組)", length(fake_rr)), sprintf("収束しなかった組を除く(%d組)", sum(converged)))
  df <- rbind(data.frame(rr = fake_rr, g = lv[1]), data.frame(rr = fake_rr[converged], g = lv[2]))
  df$g <- factor(df$g, levels = lv)
  ggplot(df) + geom_histogram(aes(rr), bins = 40, fill = INK, alpha = 0.35, colour = "white", linewidth = 0.2) +
    geom_vline(aes(xintercept = real_rr, linetype = "実際の執行日による推定値"), colour = INK, linewidth = 0.8) +
    facet_wrap(~ g, ncol = 1) +
    scale_linetype_manual(NULL, values = "solid") + scale_x_log10() +
    labs(x = "率比(執行あり÷執行なし)。偽の執行日による推定値の分布", y = "組の数", title = title) + theme_fig()
}
# 執行ごとの効果の違い τ の事後分布と事前分布(半正規)
fig_tau <- function(tau, tau_sd, title) {
  library(ggplot2)
  to <- max(quantile(tau, 0.999), 3 * tau_sd)
  # 0 で折り返して密度を推定する(τ は 0 以上)
  dn <- density(c(tau, -tau), from = 0, to = to, n = 512); dn$y <- 2 * dn$y
  pr <- data.frame(x = dn$x, y = 2 * dnorm(dn$x, 0, tau_sd))
  ggplot() + geom_area(aes(dn$x, dn$y), fill = INK, alpha = 0.25) + geom_line(aes(dn$x, dn$y, linetype = "事後分布"), colour = INK, linewidth = 0.7) +
    geom_line(aes(x, y, linetype = "事前分布"), data = pr, colour = GREY, linewidth = 0.6) +
    scale_linetype_manual(NULL, values = c("事後分布" = "solid", "事前分布" = "dashed")) +
    labs(x = "執行ごとの効果の違い τ(対数率比の標準偏差)", y = "密度", title = title) + theme_fig()
}
