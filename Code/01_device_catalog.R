# 機型以啟用月份判定當時的新舊款。月份對照是本專案採用的系列級假設。
# 未收錄新系列時應先更新這張表。輸入的產品規格須為當時已知資料。
series_calendar <- function() {
  data.table(generation = c(6L,7L,8L,10:17),
             debut = month_id(c("2014-09","2016-09","2017-09",
                                "2017-11","2019-09","2020-10","2021-09",
                                "2022-09","2023-09","2024-09","2025-09")))
}

normal_model <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s <- sub("^apple[ -]*", "", s)
  s <- sub("^iphone[ -]*", "iphone ", s)
  s <- gsub("[()]", "", s)
  s <- gsub("[[:space:]]+", " ", s)
  s <- sub("pro *max", "pro max", s)
  s <- sub("([0-9])(pro|mini|plus)", "\\1 \\2", s)
  s <- sub("^iphone se *(1|2016)$", "iphone se 2016", s)
  s <- sub("^iphone se *(2|2020)$", "iphone se 2020", s)
  sub("^iphone se *(3|2022)$", "iphone se 2022", s)
}

phone_catalog <- function(models) {
  # 只需對相異機型解析一次。SE 年份整串比對，避免 SE 2016 被 SE 2 覆蓋。
  names0 <- unique(as.character(models))
  s <- normal_model(names0)
  cal <- series_calendar()
  gen <- suppressWarnings(as.integer(sub("^iphone ([0-9]{1,2}).*$", "\\1", s)))
  gen[grepl("^iphone (x|xs|xr)( |$)", s)] <- 10L
  gen[grepl("^iphone air", s)] <- 17L
  se <- grepl("^iphone se( |$)", s)
  se_map <- match(s, paste("iphone se", c(2016, 2020, 2022)))
  gen[se] <- c(6L,11L,13L)[se_map[se]]
  debut <- cal$debut[match(gen, cal$generation)]
  debut[se] <- month_id(c("2016-03","2020-04","2022-03"))[se_map[se]]
  debut[grepl("^iphone xs", s)] <- month_id("2018-09")
  debut[grepl("^iphone xr", s)] <- month_id("2018-10")
  debut[grepl("^iphone 16e", s)] <- month_id("2025-02")
  family <- fcase(
    se, "SE", grepl("pro max", s), "ProMax", grepl("pro", s), "Pro",
    grepl("max", s), "Max", grepl("mini", s), "Mini", grepl("plus", s), "Plus",
    grepl("^iphone ", s), "Base", default = "Unknown")
  grade <- fcase(family %chin% c("Pro","ProMax","Max"), "High", family == "SE", "Low",
                 family == "Unknown", "Unknown", default = "Mid")
  line <- fcase(family %chin% c("ProMax","Max"), "ProMax", family == "Pro", "Pro",
                family == "Unknown", "Unknown", default = "ValueStandard")
  data.table(original = names0, model = s, generation = gen, family, grade, line, debut)
}

add_device_features <- function(d, at = "start") {
  meta <- phone_catalog(d$model)
  idx <- match(d$model, meta$original)
  d[, model := meta$model[idx]]
  for (v in c("generation","family","grade","line")) set(d, j = v, value = meta[[v]][idx])
  fallback <- meta$debut[idx]
  # SE 的原始日期偶有不同世代共用同一筆的情形。
  take <- which(is.na(d$released) | (d$family == "SE" & !is.na(fallback)))
  if (length(take)) set(d,i = take,j = "released",value = fallback[take])
  when <- d[[at]]
  cal <- series_calendar()
  market <- c(NA_integer_, cal$generation)[findInterval(when, cal$debut) + 1L]
  gap <- market - d$generation
  months_on_market <- when - d$released
  invalid <- (!is.na(months_on_market) & months_on_market < 0L) | (!is.na(gap) & gap < 0)
  gap[invalid] <- NA_real_
  months_on_market[invalid] <- NA_real_
  state <- fcase(gap == 0, "New", gap > 0, "Old",
                 months_on_market >= 0 & months_on_market <= 12, "New",
                 months_on_market > 12, "Old", default = "Unknown")
  state[invalid] <- "Unknown"
  d[, `:=`(newness = state, generation_gap = gap, device_age_y = months_on_market / 12,
           price_log = log1p(price))]
  d[, position := fifelse(newness == "Unknown" | grade == "Unknown", NA_character_,
                          paste(newness, grade, sep = "_"))]
  invisible(d)
}
