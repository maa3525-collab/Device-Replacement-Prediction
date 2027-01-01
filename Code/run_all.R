# 手機換機預測 | 在 RStudio 開啟本檔按 Source，或在專案根目錄執行 Rscript Code/run_all.R
# 主流程安裝一次即可：install.packages(c("data.table","survival","nnet"))
# 預設完全使用模擬資料。--check 加跑測試；--xgb 選配 XGBoost。使用自己的資料請看 README。
# 不需 setwd()，不下載資料，不寫出任何逐戶名單。

find_code_dir <- function() {
  paths <- vapply(sys.frames(), function(f) {
    if (is.character(f$ofile) && length(f$ofile) == 1L) f$ofile else ""
  }, character(1L))
  args <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  candidates <- c(rev(paths[nzchar(paths)]),sub("^--file=", "",args),
                  "Code/run_all.R","run_all.R")
  ok <- candidates[file.exists(candidates) & basename(candidates) == "run_all.R"]
  if (!length(ok)) stop("請從專案根目錄或 Code 資料夾執行 run_all.R。")
  dirname(normalizePath(ok[1L], winslash = "/", mustWork = TRUE))
}

code_dir <- find_code_dir()
module_names <- c("00_config.R","01_device_catalog.R","02_simulate.R","03_clean_spells.R",
                  "04_events_and_snapshots.R","05_cox_m07.R","06_validate_risk.R",
                  "07_next_device.R","08_xgboost.R","09_results.R")
for (module in module_names) source(file.path(code_dir,module),local = TRUE,encoding = "UTF-8")

parse_options <- function(args) {
  allowed <- grepl("^--(xgb|check|demo)$|^--(input|as-of|tac)=.+$", args)
  if (!all(allowed)) stop("無法辨識參數。支援 --demo、--check、--xgb、--input=、--tac=、--as-of=。")
  one <- function(key) {
    prefix <- paste0("--",key,"=")
    z <- args[startsWith(args,prefix)]
    if (length(z) > 1) stop("參數重複 ",key)
    if (length(z)) substring(z,nchar(prefix)+1L) else NULL
  }
  file <- one("input")
  demo <- is.null(file)
  asof <- one("as-of")
  tac <- one("tac")
  if (demo && (!is.null(asof) || !is.null(tac))) stop("請同時提供 --input。")
  if (!demo && (is.null(asof) || "--demo" %in% args || "--check" %in% args))
    stop("本機分析須提供 --input 和 --as-of。--demo 及 --check 保留給模擬資料。")
  list(cfg = project_config(demo, if (demo) "2025-12" else asof, "--xgb" %in% args),
       file = file, tac = tac, check = "--check" %in% args)
}

run_project <- function(opts, root = code_dir) {
  cfg <- opts$cfg
  check_packages(if (cfg$use_xgb) "xgboost")
  suppressPackageStartupMessages(library(data.table))
  old_threads <- getDTthreads()
  on.exit(setDTthreads(old_threads),add = TRUE)
  setDTthreads(min(4L,old_threads))
  set.seed(cfg$seed)
  message(if (cfg$demo) "模擬資料示範，數值不代表企業成效。" else "本機分析，請勿公開輸出。")
  src <- if (cfg$demo) simulate_spells(cfg) else read_local_table(opts$file)
  if (!is.null(opts$tac)) src <- attach_tac(src,read_local_table(opts$tac))
  if (!cfg$demo) message("本版本會依完整使用區間重建事件，請確認沒有先刪除過渡紀錄。")
  cleaned <- clean_spells(src,cfg)
  d <- define_events(cleaned$data,cfg)
  qa <- cleaned$qa
  rm(cleaned,src)
  if (!cfg$demo) invisible(gc())
  out <- c(list(cleaning = qa), explore_events(d,cfg))
  message("估計 M07 與逐年回測。")
  rolling <- rolling_m07(d,cfg)
  out$rolling_cox <- rolling$folds
  out$hazard_ratios <- rolling$model$hr
  frozen <- score_m07(rolling$model,snapshot(d,cfg$test_snapshot,cfg),cfg)
  active <- score_m07(rolling$model,snapshot(d,cfg$score,cfg),cfg)
  holdout <- label_snapshot(frozen,d,cfg$as_of,cfg)
  val <- risk_diagnostics(holdout)
  out$risk_metrics <- val$summary
  out$deciles <- val$deciles
  out$top_k <- val$top_k
  message("估計六類產品定位與三類產品線。")
  hist <- transition_train(d,cfg)
  stopifnot(!any(hist$spell %in% holdout[y == 1L,spell]),
            max(hist$target_month) < min(holdout[y == 1L,target_month]))
  pos <- fit_device(hist,cfg,"target_position")
  line <- fit_device(hist,cfg,"target_line")
  val6 <- validate_device(pos,holdout)
  val3 <- validate_device(line,holdout)
  out$next_device <- rbind(val6$metrics,val3$metrics)
  top <- rank_contacts(frozen,cfg)
  subset_test <- holdout[ID %chin% top$ID]
  if (any(subset_test$y == 1L,na.rm = TRUE)) {
    out$next_device <- rbind(out$next_device,
      validate_device(pos,subset_test,"top_risk_replacements")$metrics,
      validate_device(line,subset_test,"top_risk_replacements")$metrics)
  }
  out$position_counts <- pos$training_counts
  out$line_counts <- line$training_counts
  out$position_confusion <- val6$confusion
  out$line_confusion <- val3$confusion
  contacts <- recommend(active,pos,line,cfg)
  out$campaign_mix <- contacts[, .(users = .N, mean_risk = mean(pred_risk_6m),
                                    mean_prob1 = mean(prob1)), by = .(priority,primary)]
  out$campaign_coverage <- data.table(month = ym(cfg$score), eligible = nrow(active),
                                       scorable = sum(is.finite(active$pred_risk_6m)),
                                       selected = nrow(contacts))
  if (cfg$use_xgb) {
    message("執行選配的月度 XGBoost 比較。")
    extra <- xgb_comparison(d,cfg,holdout,active)
    out$xgb_periods <- extra$periods
    out$xgb_metrics <- extra$comparison
    out$xgb_top_k <- extra$top_k
    out$xgb_deciles <- extra$deciles
    out$xgb_campaign <- extra$upcoming
  }
  if (opts$check) {
    source(file.path(root,"test_join_keys.R"),local = TRUE,encoding = "UTF-8")
    source(file.path(root,"test_pipeline.R"),local = TRUE,encoding = "UTF-8")
    test_pipeline(cfg,d,hist,holdout,rolling,active,pos,line,contacts,out)
  }
  path <- file.path(root,"outputs",if (cfg$demo) "demo" else "private",
                    if (cfg$use_xgb) "with_xgb" else "main")
  export_aggregate(out,cfg,path)
  print(out$rolling_cox)
  print(out$risk_metrics)
  print(out$next_device)
  if (cfg$use_xgb) print(out$xgb_metrics)
  message("彙總表和圖表已存到 ",path)
  invisible(list(tables = out, contacts = contacts, output_dir = path))
}

# source() 時預設示範模式，命令列才解析指定的本機資料。
cli <- if (sys.nframe() == 0L) commandArgs(trailingOnly = TRUE) else character()
result <- run_project(parse_options(cli))
