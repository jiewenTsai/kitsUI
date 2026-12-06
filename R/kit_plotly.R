# 要用滑鼠看每一點是哪一題的圖（偏移把關圖、連結圖）：ggplot 用 plotly::ggplotly() 轉成 plotly。
# 其他的圖都是靜態圖（kit_static.R）。
# - 滑鼠提示只有點的 text 美學（kitsUI 自己寫，例如題號、步驟、兩個門檻）；線與帶子沒有提示。
# - 圖例：ggplotly 把顏色和形狀合成 "(Drift,Drift)" 這種名字，改回圖例的字；同一個名字只留一個圖例。
# 字型與樣子之後照舊交給 kitDesign::kit_plotly_style()。

#' ggplot 轉成整理好的 plotly（已經 plotly_build()）
#' @param g ggplot；要有提示的點用 text 美學
#' @noRd
kitsui_plotly <- function(g) {
  p <- plotly::plotly_build(plotly::ggplotly(g, tooltip = "text"))
  p <- kitsui_plotly_legend(p, kitsui_scale_labels(g))
  p$x$data <- lapply(p$x$data, \(tr) {
    txt <- tr$text
    if (!is.character(txt) || !any(nzchar(txt) & !is.na(txt))) {
      tr$hoverinfo <- "skip"
      tr$text <- NULL
    }
    tr
  })
  p
}

#' 圖裡的離散尺度：資料的值對到圖例文字（例如 earlier -> "Earlier rounds"）
#' @noRd
kitsui_scale_labels <- function(g) {
  out <- character()
  for (s in g$scales$scales) {
    if (!inherits(s, "ScaleDiscrete")) next
    lab <- s$labels
    if (is.null(lab) || inherits(lab, "waiver") || is.function(lab) || !is.atomic(lab)) next
    if (!is.null(names(lab))) {
      out[names(lab)] <- as.character(lab)
    } else if (is.atomic(s$breaks) && length(s$breaks) == length(lab)) {
      out[as.character(s$breaks)] <- as.character(lab)
    }
  }
  out
}

#' 一個 ggplotly 的圖例名字整理成圖例的字："(M03,earlier)" -> "M03 · Earlier rounds"；
#' "(boy,1)" -> "boy"（只是分組編號的數字拿掉）
#' @noRd
kitsui_legend_name <- function(name, labels = character()) {
  if (length(name) != 1 || is.na(name) || !grepl("^\\(.*\\)$", name)) return(name)
  parts <- trimws(strsplit(substr(name, 2, nchar(name) - 1), ",", fixed = TRUE)[[1]])
  # 沒對到的分組是 NA（例如沒有 shape 的線），不放進圖例
  parts <- parts[nzchar(parts) & parts != "NA"]
  if (length(parts) == 0) return(name)
  known <- parts %in% names(labels)
  parts[known] <- unname(labels[parts[known]])
  number <- grepl("^[0-9]+$", parts) & !known
  if (any(!number)) parts <- parts[!number]
  paste(unique(parts), collapse = " \u00b7 ")
}

#' 圖例：名字整理好；同名的 trace 同一組（legendgroup），圖例只留一個
#'
#' 留哪一個：同名裡原本就在圖例上的、不是誤差線的第一個（誤差線在圖例上沒有圖示）；
#' 都是誤差線時留第一個。
#' @noRd
kitsui_plotly_legend <- function(p, labels = character()) {
  d <- p$x$data
  name <- vapply(d, \(tr) {
    nm <- tr$name
    if (!is.character(nm) || length(nm) != 1 || !nzchar(nm)) NA_character_ else kitsui_legend_name(nm, labels)
  }, "")
  shown <- vapply(d, \(tr) isTRUE(tr$showlegend), NA)
  bar <- vapply(d, \(tr) !is.null(tr$error_y) || !is.null(tr$error_x), NA)
  for (nm in unique(name[!is.na(name)])) {
    at <- which(name %in% nm)
    pick <- if (any(shown[at])) at[!bar[at]][1] else NA_integer_
    if (any(shown[at]) && is.na(pick)) pick <- at[shown[at]][1]
    for (i in at) {
      d[[i]]$name <- nm
      d[[i]]$legendgroup <- nm
      d[[i]]$showlegend <- identical(i, pick)
    }
  }
  p$x$data <- d
  title <- p$x$layout$legend$title$text
  if (is.character(title) && length(title) == 1) {
    title <- gsub("`", "", title, fixed = TRUE)
    p$x$layout$legend$title$text <- gsub("<br />", " / ", title, fixed = TRUE)
  }
  p
}
