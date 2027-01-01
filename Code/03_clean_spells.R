# 讀取已合併的使用區間；也可先以 TAC 對照表補上機型與規格。
pick_field <- function(x, candidates, required = FALSE, default = NA_character_) {
  match_names <- candidates[candidates %in% names(x)]
  if (length(match_names)) return(x[[match_names[[1]]]])
  if (required) stop("必要欄位缺失，支援名稱為 ", paste(candidates, collapse = " / "))
  rep(default, nrow(x))
}

bool_field <- function(z) {
  v <- tolower(trimws(as.character(z)))
  fcase(v %in% c("true","t","1","yes","是"), TRUE,
        v %in% c("false","f","0","no","否"), FALSE, default = NA)
}

normal_tac <- function(z) {
  v <- trimws(as.character(z))
  v[!grepl("^[0-9]{1,8}$",v) | grepl("^0+$",v)] <- NA_character_
  ifelse(is.na(v), NA_character_, sprintf("%08d",as.integer(v)))
}

attach_tac <- function(x, ref) {
  if (!"TAC" %in% names(x) || !"TAC" %in% names(ref)) stop("兩張表都須有 TAC。")
  ref <- copy(ref)
  ref[, TAC := normal_tac(TAC)]
  ref <- unique(ref[!is.na(TAC)])
  if (anyDuplicated(ref$TAC)) stop("TAC 規格表同碼有多筆，請先確認唯一對照。")
  d <- copy(x)
  m <- match(normal_tac(d$TAC), ref$TAC)
  for (v in intersect(c("BRAND","DVC_TYPE","MDL_NBR","release_date","price_value"), names(ref))) {
    if (!v %in% names(d)) set(d, j = v, value = ref[[v]][m])
  }
  d
}

# 門檻依清理程式的 10 台、同月 3 台、單月比例 80%、重疊 70% 及上限 12 台。
# 只從識別出異常的當月起排除。短期比例在啟用後兩個月才可判斷。
anomaly_dates <- function(x, cfg) {
  a <- x[, .(ID,start,finish)]
  setorder(a, ID,start)
  a[, burst := .N, by = .(ID,start)]
  a[, `:=`(k = seq_len(.N), prev_finish = shift(finish)), by = ID]
  a[, `:=`(brief = as.integer(finish - start <= 1L),
           overlap = as.integer(!is.na(prev_finish) & start <= prev_finish))]
  a[, `:=`(pct_short = cumsum(brief) / k, pct_overlap = cumsum(overlap) / pmax(1L,k-1L),
           peak = cummax(burst)), by = ID]
  a[, flagged_at := pmin(fifelse(k > cfg$max_devices | (k > 20L & pct_overlap >= .7),
                                 start, Inf),
                          fifelse((k >= 10L | peak >= 3L) & pct_short >= .8, start + 2L, Inf))]
  if (!any(is.finite(a$flagged_at))) return(data.table(ID = character(), bad_from = numeric()))
  a[is.finite(flagged_at), .(bad_from = min(flagged_at)), by = ID]
}

clean_spells <- function(x, cfg) {
  # 只保留建模要用的欄位，不帶入既有 event、next_* 或逐戶預測結果。
  grab <- function(keys, required = FALSE, default = NA_character_) {
    pick_field(x, keys, required, default)
  }
  if (!any(c("origin_group","is_tstar_id") %in% names(x)))
    message("沒有來源欄位，假設輸入已完成來源篩選。")
  if (!any(c("ID_TYPE","ID_TYPE_clean") %in% names(x)))
    message("沒有用戶類型欄位，假設輸入已限定月租型。")
  raw_model <- grab(c("model_clean","model_name_use","model","MDL_NBR","MDL_NBR_mode"), TRUE)
  p <- gsub("[,[:space:]]", "", as.character(grab(c("price_value","price_value_num","price"))))
  d <- data.table(
    ID = trimws(as.character(grab(c("ID","id"), TRUE))),
    start = month_id(grab(c("first_date","first_mn","first_month"), TRUE)),
    finish = month_id(grab(c("last_date","last_mn","last_month"), TRUE)),
    LC = bool_field(grab("LC", TRUE)), RC = bool_field(grab("RC", TRUE)),
    model = as.character(raw_model), price = suppressWarnings(as.numeric(p)),
    released = month_id(grab(c("release_date2","release_date","release_month"))),
    brand = tolower(trimws(grab(c("BRAND_clean","BRAND","BRAND_mode"),default = "Apple"))),
    type = tolower(trimws(grab(c("DVC_TYPE","DVC_TYPE_mode"),default = "Smartphone"))),
    plan = tolower(trimws(grab(c("ID_TYPE_clean","ID_TYPE"),default = "postpay"))),
    origin = tolower(trimws(grab("origin_group",default = "other"))),
    star = bool_field(grab("is_tstar_id",default = FALSE)),
    tac_code = if ("TAC" %in% names(x)) normal_tac(x[["TAC"]]) else "merged")
  d <- d[!is.na(ID) & nzchar(ID) & !is.na(LC) & !is.na(RC) & !is.na(tac_code) &
           !is.na(start) & !is.na(finish) & start <= finish & start <= cfg$as_of &
           type %chin% c("smartphone","mobile phone/feature phone") & plan == "postpay" &
           origin %chin% c("taiwan mobile / other","taiwan mobile/other","taiwan mobile","other") &
           star == FALSE]
  if (!nrow(d)) stop("找不到符合條件的裝置區間，請檢查日期、設限、來源及裝置欄位。")
  if (max(d$finish) < cfg$as_of)
    stop("指定的觀察截止月晚於輸入資料最後月份，請核對 --as-of。")
  d[finish >= cfg$as_of, `:=`(finish = cfg$as_of, RC = TRUE)]
  d[price <= 0 | !is.finite(price), price := NA_real_]
  d <- unique(d)
  n_core <- nrow(d)
  flags <- anomaly_dates(unique(d[, .(ID,start,model,finish)]), cfg)
  d <- d[brand == "apple" & grepl("^(apple[ -]*)?iphone", trimws(model), ignore.case = TRUE)]
  if (!nrow(d)) stop("篩選後沒有 iPhone 使用區間，請檢查機型、日期、來源及設限欄位。")
  add_device_features(d)
  # 同一人同月多筆，以啟用當下的機型頻次選代表機。平手時用名稱決定。
  # 同機型同月的重複觀測合併終點，不使用未來使用時長來選機。
  d[, freq := .N, by = .(ID,start,model)]
  if (any(d$freq > 1L)) {
    d[freq > 1L, `:=`(RC = any(RC[finish == max(finish)]), finish = max(finish),
                       LC = any(LC)), by = .(ID,start,model)]
  }
  setorder(d, ID,start,-freq,model,price, na.last = TRUE)
  d <- unique(d, by = c("ID","start"))
  d[, bad_from := Inf]
  if (nrow(flags)) d[flags, on = "ID", bad_from := i.bad_from]
  d[, eligible := !LC & start < bad_from]
  d[, c("type","brand","plan","origin","star","tac_code","freq") := NULL]
  d[, spell := .I]
  pop <- d[eligible == TRUE, .N, by = .(model,start)]
  setorder(pop, model,start)
  pop[, seen := shift(cumsum(N), fill = 0L), by = model]
  d[pop, on = .(model,start), log_model_seen_before := log1p(i.seen)]
  d[, `:=`(start_sin = sin(2*pi*(start %% 12L + 1L)/12),
           start_cos = cos(2*pi*(start %% 12L + 1L)/12),
           start_launch = as.integer((start %% 12L + 1L) %in% 9:11))]
  if (!any(d$eligible)) stop("沒有可用的非左設限資料。")
  qa <- data.table(stage = c("input","valid_mobile","iphone_spells","eligible_at_start"),
                   rows = c(nrow(x), n_core, nrow(d), sum(d$eligible)))
  list(data = d, qa = qa)
}
