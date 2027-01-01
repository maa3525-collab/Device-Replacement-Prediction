# Step 3 • 已換機條件下，預測購買時的新舊款 × 高中低階，另估計三類產品線。
# 同一人可多次換機，但不允許同一事件出現在訓練及回測兩側。

position_levels <- c("New_High","New_Mid","New_Low","Old_High","Old_Mid","Old_Low")
line_levels <- c("ValueStandard","Pro","ProMax")

transition_train <- function(d, cfg) {
  # 每六個月建立一次歷史名單，後續換機觀察窗互不重疊。
  s <- seq.int(cfg$test_snapshot - cfg$horizon, cfg$train_from, by = -cfg$horizon)
  s <- s[s + cfg$horizon + cfg$confirm_lag <= cfg$test_snapshot]
  hist <- rbindlist(lapply(rev(s), function(m) {
    a <- snapshot(d,m,cfg)
    if (!nrow(a)) return(NULL)
    keep <- c("spell","score_month","target_month","target_position","target_line",
              "age_at_score_m","price_log","generation","log_model_seen_before","start_launch",
              "score_launch","score_sin","score_cos","device_age_y","generation_gap",
              "family","line","position","newness","grade")
    label_snapshot(a,d,cfg$test_snapshot,cfg)[y == 1L,..keep]
  }))
  if (!nrow(hist)) stop("歷史快照中沒有已確認的換機樣本。")
  stopifnot(!anyDuplicated(hist$spell),
            all(hist$target_month + cfg$confirm_lag <= cfg$test_snapshot),
            all(hist$target_month > hist$score_month))
  hist
}

fit_device <- function(h, cfg, target = c("target_position","target_line")) {
  target <- match.arg(target)
  classes <- if (target == "target_position") position_levels else line_levels
  # 僅用訓練資料決定有效類別，測試集內未見類別仍保留在評估分母。
  counts <- table(factor(h[[target]], levels = classes))
  valid <- classes[counts >= cfg$min_class]
  if (length(valid) < 2L) stop("可估計的產品類別不足兩類，請檢查訓練樣本。")
  a <- copy(h[get(target) %in% valid])
  a[, outcome := factor(get(target), levels = valid)]
  if (nrow(a) > cfg$max_multinom) {
    # 分層抽樣，保留所有可用類別。
    f <- cfg$max_multinom / nrow(a)
    a <- a[, .SD[sample.int(.N, max(1L, floor(.N*f)))], by = outcome]
  }
  numeric_features <- c("age_at_score_m","price_log","generation","log_model_seen_before",
                        "start_launch","score_launch","score_sin","score_cos")
  categories <- c("family","line")
  if (target == "target_position") {
    numeric_features <- c(numeric_features,"device_age_y","generation_gap")
    categories <- c("family","position","newness","grade")
  }
  spec <- fit_transformer(a,numeric_features,winsor = TRUE)
  cats <- category_schema(a,categories)
  x <- features_for(a,spec,cats)
  # 機型家族、產品線、階級之間有確定關係，僅保留線性獨立欄位。
  q <- qr(cbind(1, as.matrix(x)), tol = 1e-7)
  keep <- colnames(q$qr)[setdiff(q$pivot[seq_len(q$rank)], 1L)]
  if (!length(keep)) stop("產品模型沒有可估計的自變數。")
  frame <- cbind(a[, .(outcome)], x[, ..keep])
  fit <- nnet::multinom(outcome ~ ., data = as.data.frame(frame), maxit = 500L,
                        MaxNWts = 80000L, decay = 0.01, trace = FALSE)
  if (fit$convergence != 0L) stop("多類別模型尚未收斂，請檢查特徵和樣本分布。")
  list(model = fit, spec = spec, cats = cats, keep = keep, classes = valid,
       target = target, training_counts = data.table(class = classes, n = as.integer(counts),
                                                     included = classes %in% valid))
}

device_probs <- function(fit, d) {
  if (!nrow(d)) stop("預測資料為空。")
  x <- features_for(d,fit$spec,fit$cats)
  p <- predict(fit$model, newdata = as.data.frame(x[,fit$keep,with = FALSE]), type = "probs")
  # 二元模型回傳向量。多類模型只有一筆資料時也可能降成向量。
  if (length(fit$classes) == 2L && is.null(dim(p)) && length(p) == nrow(d)) {
    p <- cbind(1-p,p)
    colnames(p) <- fit$classes
  } else if (is.null(dim(p)) && nrow(d) == 1L) {
    p <- matrix(p, nrow = 1L, dimnames = list(NULL,fit$classes))
  }
  stopifnot(nrow(p) == nrow(d), ncol(p) == length(fit$classes), all(is.finite(p)),
            all(abs(rowSums(p)-1) < 1e-6), all(p >= 0), all(p <= 1))
  p[, fit$classes, drop = FALSE]
}

top_two <- function(p) {
  stopifnot(is.matrix(p), ncol(p) >= 2L, !is.null(colnames(p)))
  i <- seq_len(nrow(p))
  first <- max.col(p, ties.method = "first")
  p1 <- p[cbind(i,first)]
  p[cbind(i,first)] <- -Inf
  second <- max.col(p, ties.method = "first")
  data.table(top1 = colnames(p)[first], prob1 = p1,
             top2 = colnames(p)[second], prob2 = p[cbind(i,second)])
}

validate_device <- function(fit, holdout, segment = "all_replacements") {
  test <- holdout[y == 1L]
  if (!nrow(test)) stop("驗證期沒有已觀察到的換機事件。")
  truth <- test[[fit$target]]
  pred <- top_two(device_probs(fit,test))
  known <- !is.na(truth)
  supported <- truth %in% fit$classes
  ok1 <- known & truth == pred$top1
  ok2 <- ok1 | (known & truth == pred$top2)
  # 無法獲知真實定位者另列。訓練未涵蓋、但真實定位已知者計為未命中。
  summary <- data.table(target = fit$target, segment = segment, replacements = length(truth),
                        labeled = sum(known), supported = sum(supported),
                        coverage = mean(supported),
                        top1 = if (any(known)) mean(ok1[known]) else NA_real_,
                        top2 = if (any(known)) mean(ok2[known]) else NA_real_)
  confusion <- data.table(actual = truth, predicted = pred$top1)[, .N, by = .(actual,predicted)]
  list(metrics = summary, confusion = confusion)
}

recommend <- function(active, position_fit, line_fit, cfg) {
  z <- rank_contacts(active,cfg)
  pos <- top_two(device_probs(position_fit,z))
  lines <- top_two(device_probs(line_fit,z))
  offer <- c(New_High = "新款高階搭配舊機折抵", New_Mid = "新款標準機升級",
             New_Low = "新款入門機低月租方案", Old_High = "前代高階機折扣",
             Old_Mid = "前代標準機搭約", Old_Low = "舊款入門機優惠")
  z[, `:=`(primary = pos$top1, secondary = pos$top2, prob1 = pos$prob1, prob2 = pos$prob2,
           line_top1 = lines$top1, line_top2 = lines$top2,
           offer_a = unname(offer[pos$top1]), offer_b = unname(offer[pos$top2]))]
  # 方案為待實驗的建議，未觀察到實際轉換或增量效益。
  z[, contact_note := fcase(recent_short > 0L, "先確認是否為過渡機",
                            age_at_score_m >= 48L, "提供舊機估價",
                            grade == "Low", "先了解月租預算", default = "依需求介紹兩種方案")]
  z[, .(ID, risk_rank, priority, risk_decile, pred_risk_6m, primary, prob1, secondary, prob2,
        line_top1, line_top2, offer_a, offer_b, contact_note)]
}
