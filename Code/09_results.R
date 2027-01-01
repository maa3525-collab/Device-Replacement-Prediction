# 僅寫出彙總結果，不寫出逐戶名單或原始模型。圖表採英文以跨平台顯示。
plot_overview <- function(tables, file, cfg) {
  grDevices::pdf(file, width = 11, height = 8.2, useDingbats = FALSE)
  on.exit(grDevices::dev.off(), add = TRUE)
  par(mfrow = c(2,2), mar = c(4.2,4.3,3.2,1.4), oma = c(1,0,3,0),
      las = 1, bty = "l", col.axis = "#42586B", col.lab = "#143451", col.main = "#143451", fg = "#8696A3")
  blue <- "#1B5482"
  teal <- "#00867B"
  orange <- "#CD5A32"
  a <- tables$km
  plot(c(0,a$month),c(1,a$survival), type = "s", lwd = 2.5, ylim = c(0,1),
       xlab = "Months since activation", ylab = "Survival probability",
       main = "01   Time to replacement", col = blue)
  abline(h = .5, col = "#92A2AD", lty = 3)
  b <- tables$rolling_cox
  i <- seq_len(nrow(b))
  plot(i,b$c_index_6m, type = "b", lwd = 2, pch = 19, ylim = c(0,1), xaxt = "n",
       col = teal, xlab = "Training cutoff", ylab = "C-index",
       main = "02   New activation cohorts | 6 months")
  axis(1,i,substr(b$cutoff,1,4))
  abline(h = .5, lty = 3, col = "#92A2AD")
  r <- tables$deciles
  plot(r$risk_decile,r$observed_event_rate_6m, type = "b", lwd = 2, col = blue, pch = 19,
       main = "03   Active cohort | observed vs. estimated", xlab = "Risk decile (10 = highest)",
       ylim = c(0,max(.1,r$mean_pred_risk_6m,r$observed_event_rate_6m)*1.18), ylab = "6-month rate")
  lines(r$risk_decile,r$mean_pred_risk_6m,type = "b", lwd = 2,col = orange,pch = 17)
  legend("topleft",c("Observed","Cox"),lwd = 2,col = c(blue,orange),bty = "n",text.col = "#143451",cex = .86)
  q <- tables$next_device[segment == "all_replacements"]
  barplot(rbind(q$top1,q$top2),beside = TRUE, col = c(blue,teal),border = NA,
          names.arg = c("Position (6)","Product line (3)"), ylim = c(0,1.18),
          main = "04   Next device | confirmed replacements", ylab = "Accuracy")
  legend("topleft",c("Top 1","Top 2"),fill = c(blue,teal),bty = "n",horiz = TRUE,text.col = "#143451",cex = .86)
  title <- if (cfg$demo) "SYNTHETIC DATA" else "PRIVATE ANALYSIS"
  mtext(paste(title," | Device replacement     /     Snapshot",ym(cfg$test_snapshot)),
        outer = TRUE, side = 3, line = .6, font = 2, cex = 1.35, col = "#143451")
}

export_aggregate <- function(tables, cfg, path) {
  if (!dir.exists(path) && !dir.create(path, recursive = TRUE))
    stop("無法建立輸出資料夾。")
  forbidden <- c("id","spell","tac","first_mn","last_mn","contact_note","risk_rank")
  for (n in names(tables)) {
    v <- tables[[n]]
    if (!is.data.frame(v) || any(tolower(names(v)) %in% forbidden))
      stop("拒絕寫入非彙總資料。")
    fwrite(v, file.path(path,paste0(n,".csv")), bom = TRUE)
  }
  plot_overview(tables,file.path(path,"overview.pdf"),cfg)
  writeLines(c(if (cfg$demo) "Synthetic data only" else "Private results. Keep local.",
               capture.output(sessionInfo())),file.path(path,"session-info.txt"))
  invisible(path)
}
