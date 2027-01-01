# 在專案根目錄執行 Rscript Code/run_all.R --check。只測合成案例，失敗立即停止。
test_pipeline <- function(cfg, d, hist, holdout, rolling, active, pos, line, contacts, out) {
  stopifnot(cfg$demo)
  must_fail <- function(expr) inherits(try(force(expr),silent = TRUE), "try-error")
  same_table <- function(a,b) isTRUE(all.equal(as.data.frame(a),as.data.frame(b),
                                               check.attributes = FALSE,tolerance = 1e-9))
  cat("1/6  月份、機型和合併規則\n")
  stopifnot(identical(month_id("2024-12")+1L,month_id("202501")),
            all(is.na(month_id(c(NA,"bad","2024-13")))))
  se <- phone_catalog(c("iPhone SE 2016","iPhone SE (2016)","iPhone SE 2","iPhone SE 2022"))
  stopifnot(all(se$generation == c(6,6,11,13)), ym(se$debut[1]) == "2016-03",
            phone_catalog("iPhone 12 ProMax")$family == "ProMax")
  test_join_keys()

  cat("2/6  跨年換機、短期過渡、左設限與觀察邊界\n")
  probe <- data.table(
    ID = c("A","A","B","B","C","C","C","D","E","E","F","F"),
    first_mn = c("2022-08","2025-01","2022-05","2024-12","2021-01","2023-11",
                 "2023-12","2020-01","2023-01","2025-07","2023-01","2025-06"),
    last_mn = c("2024-12","2025-12","2024-11","2025-12","2023-10","2023-11",
                "2025-12","2025-12","2024-12","2025-12","2024-12","2025-12"),
    MDL_NBR = paste("iPhone",c(11,16,11,15,11,12,13,10,11,16,11,16)),
    origin_group = "Other", ID_TYPE = "postpay")
  probe[, `:=`(RC = last_mn == "2025-12", LC = ID == "D")]
  pe <- define_events(clean_spells(probe,cfg)$data,cfg)
  tm <- cfg$test_snapshot
  early <- survival_rows(pe,tm,cfg$train_from,tm,cfg)
  ps <- snapshot(pe,tm,cfg)
  v <- label_snapshot(ps,pe,cfg$as_of,cfg)
  stopifnot(!any(early$event == 1L), v[ID == "A",y] == 1L,
            !("D" %in% ps$ID), v[ID == "B",y] == 0L,
            pe[ID == "B" & model == "iphone 11",confirmed_at] > tm,
            pe[ID == "C" & model == "iphone 12",short_type] == "transition",
            pe[ID == "C" & model == "iphone 12",months_for_model] == .5,
            !any(pe[ID == "C",event_replace_gap6_next_use3]),
            !any(pe[ID == "E",event_replace_gap6_next_use3]),
            any(pe[ID == "F",event_replace_gap6_next_use3]),
            must_fail(label_snapshot(ps,pe,tm + cfg$horizon + cfg$confirm_lag - 1L,cfg)),
            must_fail(rank_contacts(v,cfg)))

  cat("3/6  刪除評分日以後的紀錄，重算特徵、風險、訓練事件\n")
  raw <- simulate_spells(cfg)
  for (s in c(cfg$test_snapshot,cfg$score)) {
    prior <- cfg
    prior$as_of <- s
    truncated <- raw[month_id(first_mn) <= s]
    truncated[month_id(last_mn) >= s, `:=`(last_mn = ym(s), RC = TRUE)]
    then <- define_events(clean_spells(truncated,prior)$data,prior)
    x <- snapshot(then,s,prior)
    y <- snapshot(d,s,cfg)
    cols <- setdiff(names(x),"spell")
    stopifnot(same_table(x[,..cols],y[,..cols]),
              isTRUE(all.equal(cox_lp(rolling$model,x),cox_lp(rolling$model,y))),
              isTRUE(all.equal(device_probs(pos,x),device_probs(pos,y))))
    a <- survival_rows(then,s,cfg$train_from,s,prior)
    b <- survival_rows(d,s,cfg$train_from,s,cfg)
    keys <- c("ID","start","time_m","event",m07_terms)
    stopifnot(same_table(a[,..keys],b[,..keys]))
  }

  cat("4/6  無重疊、測試分母及分數範圍\n")
  stopifnot(!any(hist$spell %in% holdout[y == 1L,spell]),
            all(hist$target_month + cfg$confirm_lag <= tm),
            all(holdout[y == 1L,target_month] > tm),
            all(holdout[y == 1L,target_month] <= tm + cfg$horizon),
            all(diff(out$km$survival) <= 1e-10), all(diff(rolling$model$cum_hazard) >= -1e-10),
            nrow(out$rolling_cox) == length(cfg$cutoffs),
            all(out$next_device$top2 >= out$next_device$top1),
            all(is.na(active$pred_risk_6m) | between(active$pred_risk_6m,0,1)))
  # 累積風險的階梯函數與參考值一致，超出觀察支撐範圍不硬補零。
  fake <- list(times = c(1L,3L,8L), cum_hazard = c(.1,.4,.6))
  stopifnot(abs(six_month_risk(fake,0,1L) - (1-exp(-.3))) < 1e-9,
            is.na(six_month_risk(fake,0,5L)))

  cat("5/6  單筆機率、二類退化情境、未涵蓋的測試類別\n")
  stopifnot(ncol(device_probs(pos,active[1L])) == 6L,
            ncol(device_probs(line,active[1L])) == 3L)
  binary <- fit_device(hist[target_line %in% c("Pro","ProMax")],cfg,"target_line")
  stopifnot(all(dim(device_probs(binary,active[1L])) == c(1L,2L)))
  unknown <- copy(holdout[y == 1L][1L])
  unknown[, target_line := "ValueStandard"]
  check <- validate_device(binary,unknown)$metrics
  stopifnot(check$labeled == 1L, check$supported == 0L,check$top2 == 0)
  p <- matrix(c(.6,.3,.1,.1,.3,.6),nrow = 2L,byrow = TRUE,
              dimnames = list(NULL,c("A","B","C")))
  ranks <- top_two(p)
  stopifnot(identical(ranks$top1,c("A","C")),all(ranks$top2 == "B"))

  cat("6/6  名單排序、隱私欄位與彙總一致性\n")
  stopifnot(!anyDuplicated(contacts$ID), all(diff(contacts$pred_risk_6m) <= 0),
            nrow(contacts) == min(cfg$top_n,sum(is.finite(active$pred_risk_6m))),
            sum(contacts$priority == "P1") == min(nrow(contacts),cfg$p1_n),
            sum(out$campaign_mix$users) == nrow(contacts),
            all(contacts$prob1 >= contacts$prob2), all(contacts$primary != contacts$secondary),
            !any(vapply(out,function(z) "ID" %in% names(z),logical(1L))))
  if (cfg$use_xgb) stopifnot(all(between(out$xgb_metrics$auc,0,1)),
                            all(out$xgb_metrics$evaluated == out$risk_metrics$evaluated))
  message("全部測試通過。")
  invisible(TRUE)
}
