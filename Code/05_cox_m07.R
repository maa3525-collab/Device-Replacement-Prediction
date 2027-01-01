# Step 2 • M07 逐年回測。使用首月可知資訊、Efron 同時事件處理及 ID 群聚穩健標準誤。
# 本版以新機啟用月作換機時間，讓存活分析與下一台機型的定義一致。

explore_events <- function(d, cfg) {
  a <- survival_rows(d, cfg$as_of, cfg$train_from, cfg$as_of, cfg)
  kmfit <- survival::survfit(survival::Surv(time_m,event) ~ 1, data = a)
  km <- data.table(month = kmfit$time, at_risk = kmfit$n.risk,
                   events = kmfit$n.event, censored = kmfit$n.censor,
                   hazard = kmfit$n.event / kmfit$n.risk, survival = kmfit$surv)
  trend <- a[event == 1L, .(events = .N, users = uniqueN(ID)), by = .(month = ym(event_month))]
  rules <- c("event_replace_gap3","event_replace_gap6","event_replace_gap12",
             "event_replace_gap6_next_use3_raw","event_replace_gap6_next_use3",
             "event_replace_gap6_next_use6","event_upgrade_newer_known")
  # 敏感度分析統一保留 12 個月銜接期及 6 個月後續觀察資料。
  mature <- d[eligible & start >= cfg$train_from & finish + 18L <= cfg$as_of]
  sensitivity <- data.table(rule = rules, spells = nrow(mature),
                            events = vapply(rules, function(v) sum(mature[[v]]), numeric(1)))
  list(km = km, monthly_events = trend[order(month)], rules = sensitivity,
       short_use = d[, .N, by = short_type], censoring = d[, .N, by = .(LC,RC)])
}

m07_terms <- c("device_age_y","price_log","generation","log_model_seen_before",
               "start_sin","start_cos","start_launch")

fit_m07 <- function(train, cfg) {
  if (sum(train$event) < 10L) stop("可用換機事件不足，請檢查觀察區間和事件定義。")
  if (uniqueN(train$ID) > cfg$max_cox_ids) {
    ids <- sample(unique(train$ID), cfg$max_cox_ids)
    train <- train[ID %chin% ids]
  }
  train <- copy(train)
  train[, device_age_y := pmin(8,pmax(0,device_age_y))]
  spec <- fit_transformer(train, m07_terms)
  cats <- category_schema(train,"family")
  x <- features_for(train, spec, cats)
  keep <- names(x)[vapply(x, function(z) uniqueN(z) > 1L, logical(1))]
  if (!length(keep)) stop("訓練樣本沒有可估計的特徵。")
  frame <- cbind(train[, .(time_m,event,ID)], x[, ..keep])
  model_formula <- reformulate(keep, response = "survival::Surv(time_m, event)")
  fit <- survival::coxph(model_formula, data = frame, cluster = ID, ties = "efron",
                         singular.ok = TRUE, x = TRUE, y = TRUE,
                         control = survival::coxph.control(iter.max = 50L))
  # 基準累積風險與線性預測值共用 fit$means，避免混用兩種中心化基準。
  bh <- survival::basehaz(fit, centered = TRUE)
  b <- coef(fit)
  se <- sqrt(diag(vcov(fit)))
  hr <- data.table(term = names(b), HR = exp(b), lower = exp(b - 1.96*se),
                   upper = exp(b + 1.96*se), estimable = is.finite(b))
  b <- b[is.finite(b)]
  if (!length(b) || any(!is.finite(bh$hazard)) || any(diff(bh$hazard) < -1e-8))
    stop("Cox 模型估計失敗，請檢查訓練樣本與共線性。")
  # 只傳回預測與摘要必需的統計量，不保留訓練矩陣及識別碼。
  list(spec = spec, cats = cats, beta = b, center = sum(fit$means[names(b)] * b),
       times = bh$time, cum_hazard = bh$hazard, hr = hr,
       n = nrow(train), events = sum(train$event))
}

cox_lp <- function(model, a) {
  x0 <- a[, ..m07_terms]
  x0[, device_age_y := pmin(8,pmax(0,device_age_y))]
  x0[, family := a$family]
  x <- features_for(x0, model$spec, model$cats)
  b <- model$beta
  as.numeric(as.matrix(x[, names(b), with = FALSE]) %*% b) - model$center
}

six_month_risk <- function(model, lp, age, horizon = 6L) {
  # P(T <= a+h | T > a, X) = 1 - exp(-[H0(a+h) - H0(a)] * exp(lp))
  H <- function(t) c(0,model$cum_hazard)[findInterval(t,model$times)+1L]
  delta <- pmax(H(age+horizon) - H(age),0)
  out <- -expm1(-delta * exp(lp))
  # 超出可估計時長時不把風險硬設成零，另報可評分覆蓋率。
  out[age < 0 | age + horizon > max(model$times)] <- NA_real_
  out
}

c_index <- function(time, event, lp) {
  good <- is.finite(time) & !is.na(event) & is.finite(lp)
  if (sum(event[good]) == 0L || sum(good) < 2L) return(NA_real_)
  z <- survival::concordance(survival::Surv(time[good],event[good]) ~ lp[good], reverse = TRUE)
  if (is.finite(z$concordance)) unname(z$concordance) else NA_real_
}

rolling_m07 <- function(d, cfg) {
  rows <- vector("list", length(cfg$cutoffs))
  for (j in seq_along(cfg$cutoffs)) {
    cut <- cfg$cutoffs[j]
    tr <- survival_rows(d, cut, cfg$train_from, cut, cfg)
    end <- min(cut + 12L, cfg$test_snapshot + cfg$horizon)
    # 全期追蹤長短不同，另計行政設限後的 C-index，與完整半年指標分欄。
    full <- survival_rows(d, cfg$as_of, cut+1L, end, cfg)
    # 每一筆測試區間都要能觀察滿六個月並留足確認期。
    end <- min(end, cfg$as_of - cfg$horizon - cfg$confirm_lag)
    te <- survival_rows(d, cfg$as_of, cut + 1L, end, cfg, horizon = cfg$horizon)
    if (!nrow(te)) stop("某折沒有下一年度的新啟用樣本，請調整 cutoffs。")
    stopifnot(!any(tr$spell %in% te$spell), all(tr$stop_at <= cut - cfg$confirm_lag))
    fit <- fit_m07(tr, cfg)
    lp <- cox_lp(fit, te)
    rows[[j]] <- data.table(cutoff = ym(cut), labels_through = ym(cut - cfg$confirm_lag),
                           train = fit$n, train_events = fit$events, test_from = ym(cut+1L),
                           cohort_to = ym(max(full$start)), cohort_n = nrow(full),
                           c_index_observed = c_index(full$time_m,full$event,cox_lp(fit,full)),
                           complete_to = ym(end), complete_n = nrow(te), events_6m = sum(te$event),
                           c_index_6m = c_index(te$time_m, te$event, lp))
  }
  list(model = fit, folds = rbindlist(rows))
}

score_m07 <- function(fit, a, cfg) {
  b <- copy(a)
  b[, pred_risk_6m := six_month_risk(fit, cox_lp(fit,a), age_at_score_m, cfg$horizon)]
  if (!any(is.finite(b$pred_risk_6m))) stop("此月份無可估計六個月風險的樣本。")
  stopifnot(all(is.na(b$pred_risk_6m) | between(b$pred_risk_6m,0,1)))
  b
}
