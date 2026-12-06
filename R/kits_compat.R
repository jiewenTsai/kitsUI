# kits 1.0 拿掉的幾個函式：kitsUI 用這裡的包裝，kits 1.0 以後走新的寫法，之前的 kits 照舊。
# 兩邊的數字相同（kits 1.0 的新寫法內部呼叫同一個計算）。
# 舊函式用 getExportedValue() 取：kits 1.0 沒有匯出它們，直接寫 kits::kits_vertical 會讓 R CMD check 抱怨。

#' 題目表：kits 1.0 是 as.data.frame(item, what = "table", ...)，之前是 kits_item_table()
#' @noRd
kitsui_item_table_kits <- function(item, ...) {
  if (kitsui_has_container()) return(as.data.frame(item, what = "table", ...))
  getExportedValue("kits", "kits_item_table")(item, ...)
}

#' 原始分換算表：kits 1.0 是 as.data.frame(x, what = "raw_table", ...)，之前是 kits_subj_table()
#' @param x kits_subj（或 kits_item）
#' @noRd
kitsui_subj_table_kits <- function(x, ...) {
  if (kitsui_has_container()) return(as.data.frame(x, what = "raw_table", ...))
  getExportedValue("kits", "kits_subj_table")(x, ...)
}

#' 垂直量尺的統計：kits 1.0 是 summary(scores, by = c("cohort", "wave_m"))$vertical，之前是 kits_vertical()
#'
#' summary() 要 kits 的表（kits_table）；rbind()、bind_rows() 或 data.frame() 做出來的表先加上這個 class，
#' 其他屬性（量尺、換算的紀錄）照留。沒有 cohort 欄時 by = "wave_m"。
#' @param s 有 theta、wave_m 欄的表（kits_subj、rbind() 的結果或 data.frame）
#' @noRd
kitsui_vertical_kits <- function(s) {
  if (!kitsui_has_container()) return(getExportedValue("kits", "kits_vertical")(s))
  if (!inherits(s, "kits_table")) {
    keep <- attributes(s)[setdiff(names(attributes(s)), c("names", "row.names", "class"))]
    s <- as.data.frame(s)
    for (a in names(keep)) attr(s, a) <- keep[[a]]
    class(s) <- c("kits_table", "data.frame")
  }
  by <- if ("cohort" %in% names(s)) c("cohort", "wave_m") else "wave_m"
  summary(s, by = by)$vertical
}

#' 一次計算的紀錄（呼叫、設定、資料的指紋）：kits 1.0 是 x$info（校準）或 attr(x, "info")（分數等表），
#' 之前是 kits_info(x)
#' @noRd
kitsui_info_kits <- function(x) {
  if (kitsui_has_container()) return(if (is.data.frame(x)) attr(x, "info") else x$info)
  getExportedValue("kits", "kits_info")(x)
}
