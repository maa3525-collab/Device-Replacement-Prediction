# Step 1 • 分清楚三個時點：新機啟用、標籤可確認、模型評分。
# 日期全採月精度。使用月數含啟用月，存活時間採月差，同月以 0.5 計。

define_events <- function(spells, cfg) {
  d <- copy(spells)
  setorder(d, ID, start)
  d[, `:=`(months_used = finish - start + 1L, months_for_model = pmax(.5,finish-start))]
  prev <- c("start","finish")
  nxt <- c("start","finish","model","position","line","released","months_used")
  d[, (paste0("prev_", prev)) := shift(.SD), by = ID, .SDcols = prev]
  d[, (paste0("next_", nxt)) := shift(.SD, type = "lead"), by = ID, .SDcols = nxt]
  d[, gap := next_start - finish]
  d[, brief := !RC & months_used <= 3L]
  d[, backup := brief & ((!is.na(prev_finish) & prev_finish >= start) |
                           (!is.na(next_start) & next_start <= finish))]
  # 前機至少已用 12 月，短期機後一個月內又改用別的手機。
  d[, bridge := brief & !is.na(prev_start) &
      pmin(prev_finish, start) - prev_start + 1L >= cfg$prior_long &
      !is.na(gap) & gap >= -1L & gap <= 1L & model != next_model]
  d[, short_type := fcase(backup, "backup", bridge, "transition", brief, "other_short",
                          RC & months_used <= 3L, "pending", default = "regular")]
  d[, next_noise := shift(backup | bridge, type = "lead", fill = FALSE), by = ID]
  d[, valid_change := !RC & !is.na(next_start) & !is.na(next_model) &
      model != next_model & gap >= -1L]
  for (m in c(3L,6L,12L)) {
    d[, (paste0("event_replace_gap",m)) := valid_change & gap <= m]
  }
  d[, event_replace_gap6_next_use3_raw := event_replace_gap6 & next_months_used >= 3L]
  d[, event_replace_gap6_next_use3 := event_replace_gap6_next_use3_raw &
      !backup & !bridge & !next_noise]
  d[, event_replace_gap6_next_use6 := event_replace_gap6_next_use3 & next_months_used >= 6L]
  d[, event_upgrade_newer_known := event_replace_gap6_next_use3 & !is.na(released) &
      !is.na(next_released) & next_released > released]
  d[, `:=`(event_month = fifelse(event_replace_gap6_next_use3, next_start, NA_integer_),
           confirmed_at = fifelse(event_replace_gap6_next_use3,
                                  next_start + cfg$confirm_lag, NA_integer_))]
  # 未換機時，追蹤至首個候選新機或舊機停止後第 6 月，以先到者為準。
  # RC 表示觀察中止，不能自行延長追蹤。行政設限由 survival_rows 再套用。
  d[, follow_until := pmin(fifelse(RC,finish,finish + 6L),
                            fcoalesce(next_start, finish + 6L))]
  d
}

# 截止前留出統一的標籤確認期。限制正負例都在同一個可完整觀察的時間範圍。
survival_rows <- function(d, as_of, from, to, cfg, horizon = Inf) {
  bound <- as_of - cfg$confirm_lag
  cols <- c("ID","spell","start","follow_until","event_month","confirmed_at","family",m07_terms)
  a <- d[eligible & start >= from & start <= to & start <= bound, ..cols]
  a[, stop_at := pmin(follow_until, bound, start + horizon)]
  a[, `:=`(event = as.integer(!is.na(event_month) & event_month <= stop_at &
                               confirmed_at <= as_of),
           time_m = pmax(.5, stop_at - start))]
  stopifnot(all(a$time_m > 0), !any(a$event == 1L & a$confirmed_at > as_of))
  a
}

# 評分時的可見欄位白名單。預測特徵不得取用最終使用月數、結束月份、未來機型。
score_fields <- c("ID","spell","start","model","price","price_log","family","position",
                  "line","newness","grade","generation","generation_gap","device_age_y",
                  "log_model_seen_before","start_launch","start_sin","start_cos")

snapshot <- function(d, s, cfg) {
  if (s > cfg$as_of) stop("評分月超過資料觀察範圍。")
  # 同時使用多支時，依當下已知的最近一次啟用來選代表機。
  a <- d[start <= s & finish >= s & bad_from > s, c(score_fields,"eligible"), with = FALSE]
  setorder(a, ID, -start, model)
  a <- a[!duplicated(ID)][eligible == TRUE]
  a[, eligible := NULL]
  a[, `:=`(score_month = s, age_at_score_m = s - start,
           score_launch = as.integer((s %% 12L + 1L) %in% 9:11),
           score_sin = sin(2*pi*(s %% 12L + 1L)/12),
           score_cos = cos(2*pi*(s %% 12L + 1L)/12))]
  # 僅使用評分月之前已結束的歷史區間。未來才知道的短期機分類不會被帶入。
  hist <- d[finish < s & finish >= s - 12L & !RC,
            .(recent_count = .N, recent_short = sum(months_used <= 3L)), by = ID]
  a[, `:=`(recent_count = 0L, recent_short = 0L)]
  if (nrow(hist)) a[hist, on = "ID", `:=`(recent_count = i.recent_count, recent_short = i.recent_short)]
  stopifnot(!anyDuplicated(a$ID), all(a$age_at_score_m >= 0L))
  a
}

# 回測專用。先凍結名單，才另外配對未來結果，區間為 (s, s + 6]。
label_snapshot <- function(a, d, as_of, cfg) {
  if (!nrow(a)) stop("此月份沒有符合條件的樣本。")
  s <- unique(a$score_month)
  if (length(s) != 1L || s + cfg$horizon + cfg$confirm_lag > as_of)
    stop("六個月結果或三個月確認期尚未觀察完畢，不能當作完整回測。")
  j <- match(a$spell, d$spell)
  if (anyNA(j)) stop("找不到對應的裝置使用區間。")
  t <- d$event_month[j]
  hit <- !is.na(t) & t > s & t <= s + cfg$horizon & d$confirmed_at[j] <= as_of
  # RC 且觀察提早中止的樣本不作負例。一般已停用且沒有正式換機則為觀察窗內未發生。
  known <- hit | !d$RC[j] | d$finish[j] >= s + cfg$horizon
  z <- copy(a)
  z[, `:=`(y = fifelse(known,as.integer(hit),NA_integer_),
           target_month = fifelse(hit,t,NA_integer_),
           target_position = fifelse(hit,d$next_position[j],NA_character_),
           target_line = fifelse(hit,d$next_line[j],NA_character_))]
  z
}
