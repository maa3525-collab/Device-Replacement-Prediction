# 手機換機預測 | 時間以整月計，分析日在該月月底。
# 範例請執行 run_all.R。套件不自動安裝，程式不向外部傳送資料。

month_id <- function(x) {
  # 接受 Date、YYYYMM、YYYY-MM、YYYY-MM-DD 和 YYYY/MM/DD。
  if (inherits(x, c("Date", "POSIXt"))) x <- format(x, "%Y-%m")
  z <- trimws(as.character(x))
  z <- gsub("/", "-", z, fixed = TRUE)
  ok <- grepl("^[0-9]{4}(-?[0-9]{2})(-[0-9]{2})?$", z)
  z <- gsub("-", "", z, fixed = TRUE)
  y <- suppressWarnings(as.integer(substr(z, 1L, 4L)))
  m <- suppressWarnings(as.integer(substr(z, 5L, 6L)))
  ans <- 12L * y + m - 1L
  ans[!ok | is.na(m) | m < 1L | m > 12L] <- NA_integer_
  ans
}

ym <- function(t) {
  ifelse(is.na(t), NA_character_, sprintf("%04d-%02d", t %/% 12L, t %% 12L + 1L))
}

check_packages <- function(extra = character()) {
  pkgs <- unique(c("data.table", "survival", "nnet", extra))
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1L), quietly = TRUE)]
  if (length(miss)) stop('請先執行 install.packages(c("',
                         paste(miss, collapse = '", "'), '"))', call. = FALSE)
}

project_config <- function(demo = TRUE, as_of = "2025-12", xgb = FALSE) {
  cfg <- list(
    demo = demo, seed = 3525L, n_demo = 4400L,
    train_from = month_id("2019-01"),
    cutoffs = month_id(paste0(2020:2024, "-12")),
    test_snapshot = month_id("2024-12"),   # 下一期為 2025 年 1 至 6 月
    score = month_id("2025-06"),           # 推薦名單，完全不使用該月後的資訊
    as_of = month_id(as_of), horizon = 6L,
    # 新機連續出現三個日曆月，另留一個月判斷是否屬於短期過渡。
    confirm_lag = 3L,
    min_class = if (demo) 5L else 50L,
    max_cox_ids = 800000L, max_multinom = 500000L,
    top_n = if (demo) 400L else 100000L, p1_n = if (demo) 200L else 50000L,
    use_xgb = xgb, max_devices = 12L, prior_long = 12L
  )
  if (is.na(cfg$as_of) || cfg$as_of < cfg$test_snapshot + cfg$horizon + cfg$confirm_lag)
    stop("完整回測需至少觀察至 2025-09。若要更改研究期，請同步調整設定檔。")
  stopifnot(cfg$score <= cfg$as_of, max(cfg$cutoffs) == cfg$test_snapshot)
  cfg
}

# 輸入檔採用白名單欄位。CSV 保留識別碼前導零，Parquet 僅在需要時載入 arrow。
input_fields <- c("ID","id","TAC","first_date","first_mn","first_month",
                  "last_date","last_mn","last_month","LC","RC","model_clean",
                  "model_name_use","model","MDL_NBR","MDL_NBR_mode","price_value",
                  "price_value_num","price","release_date2","release_date","release_month",
                  "BRAND_clean","BRAND","BRAND_mode","DVC_TYPE","DVC_TYPE_mode",
                  "ID_TYPE_clean","ID_TYPE","origin_group","is_tstar_id")

read_local_table <- function(path) {
  if (length(path) != 1L || !file.exists(path) || dir.exists(path))
    stop("請提供存在的本機檔案。")
  ext <- tolower(tools::file_ext(path))
  if (ext == "parquet") {
    check_packages(c("arrow","tidyselect"))
    return(as.data.table(arrow::read_parquet(path, col_select = tidyselect::any_of(input_fields))))
  }
  if (ext != "csv") stop("輸入須為 CSV 或 Parquet。")
  fields <- names(fread(file = path, nrows = 0L, showProgress = FALSE))
  fields <- intersect(fields, input_fields)
  if (!length(fields)) stop("找不到任何支援的欄位，請核對欄名。")
  keep <- intersect(c("ID", "TAC", "id"), fields)
  fread(file = path, select = fields, colClasses = if (length(keep)) list(character = keep) else NULL,
        showProgress = FALSE, na.strings = c("", "NA"))
}

# 每種模型各自估計補值、極端值上限與標準化係數，再套用到驗證或預測資料。
fit_transformer <- function(d, cols, winsor = FALSE) {
  out <- lapply(cols, function(v) {
    x <- as.numeric(d[[v]])
    x[!is.finite(x)] <- NA_real_
    b <- if (winsor && any(!is.na(x))) {
      as.numeric(quantile(x, c(.01, .99), na.rm = TRUE))
    } else c(-Inf, Inf)
    fill <- if (any(!is.na(x))) median(x, na.rm = TRUE) else 0
    x[is.na(x)] <- fill
    x <- pmin(pmax(x, b[1]), b[2])
    s <- sd(x)
    c(lo = b[1], hi = b[2], fill = fill, mu = mean(x),
      sigma = if (is.finite(s) && s > 0) s else 1)
  })
  setNames(out, cols)
}

transform_numeric <- function(d, spec) {
  out <- lapply(names(spec), function(v) {
    p <- spec[[v]]
    x <- as.numeric(d[[v]])
    x[!is.finite(x)] <- p["fill"]
    (pmin(pmax(x, p["lo"]), p["hi"]) - p["mu"]) / p["sigma"]
  })
  as.data.table(setNames(out, paste0(names(spec), "_z")))
}

# z 分數與固定的類別指示欄位共用於訓練、測試及投放，避免出現新水準錯誤。
features_for <- function(d, spec, categories) {
  x <- transform_numeric(d, spec)
  for (v in names(categories)) {
    lev <- categories[[v]]
    for (k in lev[-1L]) x[, (paste(v, k, sep = "_")) := as.integer(d[[v]] %in% k)]
  }
  x
}

category_schema <- function(d, cols) {
  setNames(lapply(cols, function(v) names(sort(table(d[[v]]), decreasing = TRUE))), cols)
}
