# 完全合成的裝置區間，一列代表一次連續使用紀錄。
# 分布、價格、偏好與換機時間僅用於測試程式，不代表任何企業的結果。
simulate_spells <- function(cfg) {
  set.seed(cfg$seed)
  n <- cfg$n_demo
  ids <- sprintf("DEMO-%06d", seq_len(n))
  taste <- sample(c("Mid", "High", "Low"), n, replace = TRUE, prob = c(.5, .34, .16))
  seg <- sample(c("Other", "Taiwan Star ID"), n, TRUE, c(.95,.05))
  plan <- sample(c("postpay","prepaid"), n, TRUE, c(.97,.03))
  first <- month_id("2018-01") + sample.int(52L, n, TRUE) - 1L
  last_phone <- rep("", n)
  cal <- series_calendar()
  chunks <- list()
  while (any(first <= cfg$as_of)) {
    i <- which(first <= cfg$as_of)
    m <- length(i)
    start <- first[i]
    latest <- cal$generation[findInterval(start, cal$debut)]
    gen <- pmax(7L, latest - sample(0:2, m, TRUE, c(.53,.32,.15)))
    gen[gen == 9L] <- 8L
    grade <- ifelse(runif(m) < .62, taste[i], sample(c("High","Mid","Low"), m, TRUE))
    high <- ifelse(runif(m) < .5, " Pro Max", " Pro")
    phone <- paste0("iPhone ", gen, ifelse(grade == "High" & gen >= 11, high, ""))
    low <- grade == "Low"
    phone[low] <- paste("iPhone SE", ifelse(start[low] >= month_id("2022-03"), 2022,
                                            ifelse(start[low] >= month_id("2020-04"), 2020, 2016)))
    same <- phone == last_phone[i]
    phone[same] <- ifelse(grepl("SE", phone[same]), paste("iPhone", latest[same]),
                          "iPhone SE 2016")
    phone[phone == "iPhone 10"] <- "iPhone X"
    last_phone[i] <- phone
    price <- ifelse(grepl("Pro", phone), 36000, ifelse(grepl("SE", phone), 14000, 24500))
    price <- round(price * runif(m, .90, 1.10))
    # 較舊機型與價格只是模擬訊號，沒有使用企業係數。
    scale <- pmax(10, 28 - (latest - gen) * 3 + (price - 23000) / 3500)
    lifetime <- pmax(4L, as.integer(ceiling(rweibull(m, 2.2, scale))))
    short <- runif(m) < .07
    lifetime[short] <- sample.int(3L, sum(short), TRUE)
    end <- start + lifetime - 1L
    chunks[[length(chunks) + 1L]] <- data.table(
      ID = ids[i], ID_TYPE = plan[i], BRAND = "Apple", DVC_TYPE = "Smartphone",
      first_mn = ym(start), last_mn = ym(pmin(end, cfg$as_of)),
      LC = start == month_id("2018-01"), RC = end >= cfg$as_of,
      origin_group = seg[i], MDL_NBR = phone, price_value = price
    )
    gap <- sample(c(-1L,0L,1L,2L,7L), m, TRUE, c(.025,.05,.81,.095,.02))
    first[i] <- pmax(start + 1L, end + gap)
    first[i[runif(m) < .06]] <- cfg$as_of + 1L
  }
  x <- rbindlist(chunks)
  x[sample.int(nrow(x), as.integer(nrow(x) * .02)), price_value := NA_real_]
  rbind(x, x[1:4])  # 檢查重複列處理
}
