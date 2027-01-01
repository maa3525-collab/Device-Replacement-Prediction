# 選配分析 • 每月取樣的 XGBoost 與降權規則。主分析仍以 M07 排序。
# 訓練結果要在校準日已知，校準結果要在測試日已知，故兩段間各留足觀察期。

xgb_columns <- c(m07_terms,"age_at_score_m","generation_gap","score_launch",
                 "score_sin","score_cos","recent_count","recent_short")

xgb_sample <- function(z, max_negative = 80000L) {
  z <- z[!is.na(y)]
  pos <- which(z$y == 1L)
  neg <- which(z$y == 0L)
  keep <- min(length(neg), max_negative, max(5000L, 20L * length(pos)))
  selected <- if (keep < length(neg)) neg[sample.int(length(neg), keep)] else neg
  cols <- c(xgb_columns, "family", "y")
  out <- z[c(pos, selected), ..cols]
  out[, w := 1.0]
  if (keep > 0L) out[y == 0L, w := length(neg) / keep]
  out
}

# 不把近期剛換機者的原始機率直接解讀成行銷排序分數。
cooldown_score <- function(p, a) {
  ifelse(a$age_at_score_m < 6L & a$recent_short == 0L, p*.25, p)
}

estimate_calibration <- function(score, truth) {
  ok <- is.finite(score) & !is.na(truth)
  if (!any(ok)) stop("沒有可供校準的紀錄。")
  b <- unique(as.numeric(quantile(score[ok], seq(.1,.9,.1), names = FALSE)))
  g <- findInterval(score[ok],b) + 1L
  # 固定在校準組估計的分界。空組退回校準組的整體平均。
  rates <- rep(mean(truth[ok]), length(b)+1L)
  tab <- tapply(truth[ok],g,mean)
  rates[as.integer(names(tab))] <- as.numeric(tab)
  list(breaks = b, rates = rates)
}

apply_calibration <- function(score, calibration) {
  calibration$rates[findInterval(score, calibration$breaks)+1L]
}

xgb_comparison <- function(d, cfg, holdout, active) {
  check_packages("xgboost")
  validation <- cfg$test_snapshot - 12L
  last_train <- validation - cfg$horizon - cfg$confirm_lag
  stopifnot(validation + cfg$horizon + cfg$confirm_lag <= cfg$test_snapshot)
  panel <- rbindlist(lapply(seq.int(cfg$train_from, last_train), function(s) {
    a <- snapshot(d,s,cfg)
    if (!nrow(a)) return(NULL)
    xgb_sample(label_snapshot(a,d,validation,cfg))
  }))
  if (uniqueN(panel$y) != 2L) stop("訓練樣本必須同時有正例及負例。")
  val <- label_snapshot(snapshot(d,validation,cfg),d,cfg$test_snapshot,cfg)[!is.na(y)]
  spec <- fit_transformer(panel,xgb_columns)
  cats <- category_schema(panel,"family")
  matrix_for <- function(a) as.matrix(features_for(a,spec,cats))
  tr <- xgboost::xgb.DMatrix(matrix_for(panel),label = panel$y,weight = panel$w,nthread = 2L)
  va <- xgboost::xgb.DMatrix(matrix_for(val),label = val$y,nthread = 2L)
  pars <- list(objective = "binary:logistic",eval_metric = "logloss",max_depth = 5L,
               eta = .04, subsample = .85, colsample_bytree = .85, min_child_weight = 20,
               lambda = 2, alpha = .5, tree_method = "hist", nthread = 2L)
  opts <- list(params = pars, data = tr, nrounds = if (cfg$demo) 120L else 2500L,
               early_stopping_rounds = if (cfg$demo) 12L else 80L,
               maximize = FALSE,verbose = 0L)
  # 相容 evals 與較舊的 watchlist 介面。
  eval_arg <- if ("evals" %in% names(formals(xgboost::xgb.train))) "evals" else "watchlist"
  opts[[eval_arg]] <- list(validation = va)
  model <- do.call(xgboost::xgb.train,opts)
  raw <- function(a) as.numeric(predict(model,matrix_for(a)))
  cal <- estimate_calibration(cooldown_score(raw(val),val),val$y)
  # 兩模型的比較使用相同受測者。測試結果僅供評估，永遠不進入校準表。
  z <- copy(holdout[is.finite(pred_risk_6m)])
  z[, raw_p := raw(z)]
  z[, adjusted := cooldown_score(raw_p,z)]
  z[, calibrated := apply_calibration(adjusted,cal)]
  raw_result <- risk_diagnostics(z,"raw_p","XGBoost")
  adjusted_result <- risk_diagnostics(z,"adjusted","XGBoost_cooldown")
  calibrated_result <- risk_diagnostics(z,"calibrated","XGBoost_calibrated")
  fresh <- cooldown_score(raw(active),active)
  list(comparison = rbind(raw_result$summary, calibrated_result$summary),
       top_k = rbind(raw_result$top_k[model == "XGBoost"],
                     adjusted_result$top_k[model == "XGBoost_cooldown"]),
       deciles = calibrated_result$deciles,
       upcoming = data.table(eligible = nrow(active),
                             mean_calibrated = mean(apply_calibration(fresh,cal))),
       periods = data.table(training_to = ym(last_train), validation = ym(validation),
                            test = ym(cfg$test_snapshot), scoring = ym(cfg$score)))
}
