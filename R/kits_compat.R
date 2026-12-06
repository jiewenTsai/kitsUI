# kits 1.0 拿掉的幾個函式（kits_item_table() 等）在 kitsUI 裡的寫法，集中在這裡。

#' 題目表：as.data.frame(item, what = "table", ...)（以前的 kits_item_table()）
#' @noRd
kitsui_item_table_kits <- function(item, ...) {
  as.data.frame(item, what = "table", ...)
}

#' 原始分換算表：as.data.frame(x, what = "raw_table", ...)（以前的 kits_subj_table()）
#' @param x kits_subj（或 kits_item）
#' @noRd
kitsui_subj_table_kits <- function(x, ...) {
  as.data.frame(x, what = "raw_table", ...)
}

#' 垂直量尺的統計：summary(scores, by = c("cohort", "wave_m"))$vertical（以前的 kits_vertical()）
#'
#' summary() 要 kits 的表（kits_table）；rbind()、bind_rows() 或 data.frame() 做出來的表先加上這個 class，
#' 其他屬性（量尺、換算的紀錄）照留。沒有 cohort 欄時 by = "wave_m"。
#' @param s 有 theta、wave_m 欄的表（kits_subj、rbind() 的結果或 data.frame）
#' @noRd
kitsui_vertical_kits <- function(s) {
  if (!inherits(s, "kits_table")) {
    keep <- attributes(s)[setdiff(names(attributes(s)), c("names", "row.names", "class"))]
    s <- as.data.frame(s)
    for (a in names(keep)) attr(s, a) <- keep[[a]]
    class(s) <- c("kits_table", "data.frame")
  }
  by <- if ("cohort" %in% names(s)) c("cohort", "wave_m") else "wave_m"
  summary(s, by = by)$vertical
}

#' 一次計算的紀錄（呼叫、設定、資料的指紋）：x$info（校準）或 attr(x, "info")（分數等表），
#' 以前的 kits_info(x)
#' @noRd
kitsui_info_kits <- function(x) {
  if (is.data.frame(x)) attr(x, "info") else x$info
}
