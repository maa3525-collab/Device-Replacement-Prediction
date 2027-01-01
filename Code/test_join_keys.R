# 此測試只使用合成鍵與列號，與產品資料分開測試。
test_join_keys <- function() {
  # 用合成序號檢查合併鍵。相同列可去重，同一鍵對應不同列則應停止。
  key_only <- data.table(TAC = 1L)
  ref <- data.table(TAC = rep(1L, 2L), test_row = 1:2)
  stopifnot(identical(attach_tac(key_only, ref[c(1L, 1L)]), key_only))
  conflict <- tryCatch({
    attach_tac(key_only, ref)
    ""
  }, error = function(e) conditionMessage(e))
  stopifnot(grepl("TAC 規格表同碼有多筆", conflict, fixed = TRUE))
  invisible(TRUE)
}
