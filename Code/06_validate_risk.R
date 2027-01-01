# 固定同一批可評估用戶，分別比較按機齡和依模型排序的名單。
# 這裡估計可觀察的換機，不代表聯絡後的增量轉換。

binary_auc <- function(y, p) {
  n1 <- sum(y == 1L)
  n0 <- sum(y == 0L)
  if (!n1 || !n0) return(NA_real_)
  (sum(rank(p, ties.method = "average")[y == 1L]) - n1*(n1+1)/2) / (n1*n0)
}

risk_diagnostics <- function(z, score = "pred_risk_6m", name = "M07") {
  a <- z[!is.na(y) & is.finite(get(score)), .(ID, age_at_score_m, y, p = get(score))]
  if (!nrow(a)) stop("沒有同時具備風險分數與已確認結果的樣本。")
  n <- nrow(a)
  stopifnot(all(between(a$p,0,1)), all(a$y %in% 0:1))
  # 分數相同時用固定識別碼次序，兩種排序採相同平手處理。
  setorder(a, -p, ID)
  a[, risk_decile := 10L - floor(10L*(seq_len(.N)-1L)/.N)]
  groups <- a[, .(n = .N, mean_pred_risk_6m = mean(p), observed_event_rate_6m = mean(y)),
              by = risk_decile][order(risk_decile)]
  base <- mean(a$y)
  ranking <- function(rank_score, label) {
    ord <- order(-rank_score, a$ID)
    k <- pmax(1L, ceiling(n*c(.1,.2,.3)))
    hits <- cumsum(a$y[ord])[k]
    data.table(model = label, top_pct = c(10,20,30), selected = k, hits = hits,
               precision = hits/k, recall = if (base > 0) hits/sum(a$y) else NA_real_,
               lift = if (base > 0) (hits/k)/base else NA_real_)
  }
  list(summary = data.table(model = name, eligible = nrow(z), evaluated = n,
                            coverage = n/nrow(z), events = sum(a$y), event_rate = base,
                            auc = binary_auc(a$y,a$p), brier = mean((a$p-a$y)^2)),
       deciles = groups, top_k = rbind(ranking(a$age_at_score_m, "age_only"),ranking(a$p,name)))
}

# 只傳入評分當下可見欄位，不能把測試期的實際換機率放入行銷名單。
rank_contacts <- function(a, cfg) {
  if (any(c("y","target_month","target_position","target_line") %in% names(a)))
    stop("名單含有結果欄位，請重新使用未配對標籤的評分資料。")
  z <- copy(a[is.finite(pred_risk_6m)])
  stopifnot(!anyDuplicated(z$ID), all(between(z$pred_risk_6m,0,1)))
  setorder(z,-pred_risk_6m,ID)
  z[, `:=`(risk_rank = seq_len(.N), risk_decile = 10L - floor(10L*(seq_len(.N)-1L)/.N))]
  z <- head(z,cfg$top_n)
  z[, priority := fifelse(risk_rank <= cfg$p1_n, "P1", "P2")]
  z
}
