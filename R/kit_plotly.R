# kits 1.0 的圖是 ggplot（autoplot()）；kitsUI 用 plotly::ggplotly() 轉成 plotly，不自己重畫。
# 轉完整理三件事：
# - 圖例：ggplotly 把顏色和形狀合成 "(M03,1)"、"(boy,2)" 這種名字，改回 kits 的圖例文字；
#   同一個名字只留一個圖例，點一下圖例，同名的線、點、誤差線一起開關。
# - 滑鼠提示：去掉重複的行和參考線（截距、斜率），數字取到兩位（小於 1 時三位），x、y 改成軸的標題。
# - patchwork（Wright map）：ggplotly 只轉最後一張，所以拆開各自轉，再用 plotly::subplot() 並排。
# 顏色和字型之後照舊交給 kit_chart_categorical() 和 kitDesign::kit_plotly_style()。

#' kits 的 ggplot 轉成整理好的 plotly（已經 plotly_build()）
#' @param g autoplot() 的結果（ggplot 或 patchwork）
#' @noRd
kitsui_plotly <- function(g) {
  if (inherits(g, "patchwork")) return(kitsui_plotly_patchwork(g))
  p <- plotly::plotly_build(plotly::ggplotly(g))
  p <- kitsui_plotly_legend(p, kitsui_scale_labels(g))
  kitsui_plotly_hover(p, g)
}

#' patchwork 拆開各自轉，照 patchwork 的寬度並排，共用 y 軸；總標題照 plot_annotation()
#' @noRd
kitsui_plotly_patchwork <- function(g) {
  last <- g
  last$patches <- NULL
  class(last) <- setdiff(class(last), "patchwork")
  plots <- c(g$patches$plots, list(last))
  parts <- lapply(plots, kitsui_plotly)
  w <- suppressWarnings(as.numeric(g$patches$layout$widths))
  if (length(w) != length(parts) || anyNA(w) || any(w <= 0)) w <- rep(1, length(parts))
  p <- plotly::subplot(parts, widths = w / sum(w), shareY = TRUE, titleX = TRUE, titleY = TRUE, margin = 0.01)
  title <- g$patches$annotation$title
  if (is.character(title) && length(title) == 1 && nzchar(title)) {
    p <- plotly::layout(p, title = list(text = title))
  }
  plotly::plotly_build(p)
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

#' 一個 ggplotly 的圖例名字整理成 kits 的文字："(M03,earlier)" -> "M03 · Earlier rounds"；
#' "(boy,1)" -> "boy"（只是分組編號的數字拿掉）
#' @noRd
kitsui_legend_name <- function(name, labels = character()) {
  if (length(name) != 1 || is.na(name) || !grepl("^\\(.*\\)$", name)) return(name)
  parts <- trimws(strsplit(substr(name, 2, nchar(name) - 1), ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) return(name)
  known <- parts %in% names(labels)
  parts[known] <- unname(labels[parts[known]])
  number <- grepl("^[0-9]+$", parts) & !known
  if (any(!number)) parts <- parts[!number]
  paste(unique(parts), collapse = " · ")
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

# 滑鼠提示裡不要的行：參考線（截距、斜率、水平線、垂直線）、分組編號、
# 和圖例重複的欄（kits 畫圖用的 legend、name）、固定的顏色（colour: All）
KITSUI_HOVER_DROP <- c("intercept", "slope", "xintercept", "yintercept", "group", "PANEL",
                       "legend", "name", "colour", "fill")

#' 滑鼠提示：每個 trace 的 text 一起整理（同一個 trace 每一點的行都一樣，用矩陣一次做完）
#' @noRd
kitsui_plotly_hover <- function(p, g) {
  rename <- kitsui_hover_names(g)
  for (i in seq_along(p$x$data)) {
    tr <- p$x$data[[i]]
    if (!is.character(tr$text) || identical(tr$hoverinfo, "skip")) next
    txt <- kitsui_hover_text(tr$text, rename)
    if (is.null(txt)) {
      tr$hoverinfo <- "skip"
      tr$text <- NULL
    } else {
      tr$text <- txt
    }
    p$x$data[[i]] <- tr
  }
  p
}

#' x、y 的欄位名字對到軸的標題（只在軸有標題時）；誤差線的兩端是算式時（例如 x - 1.96 * x_se）
#' 叫 lower、upper
#' @noRd
kitsui_hover_names <- function(g) {
  out <- character()
  maps <- c(list(g$mapping), lapply(g$layers, \(l) l$mapping))
  ends <- c(xmin = "lower", ymin = "lower", xmax = "upper", ymax = "upper")
  for (a in names(ends)) {
    for (m in maps) {
      if (is.null(m[[a]])) next
      # ggplotly 的提示裡沒有 .data$（.data$y - 1 寫成 y - 1）
      lab <- gsub(".data$", "", rlang::as_label(m[[a]]), fixed = TRUE)
      if (grepl("[^A-Za-z0-9_.]", lab)) out[lab] <- ends[[a]]
    }
  }
  for (a in c("x", "y")) {
    lab <- g$labels[[a]]
    if (!is.character(lab) || length(lab) != 1 || !nzchar(lab)) next
    out[a] <- lab
    for (m in maps) {
      if (!is.null(m[[a]])) out[gsub(".data$", "", rlang::as_label(m[[a]]), fixed = TRUE)] <- lab
    }
  }
  out
}

#' 一個 trace 的滑鼠提示："key: value<br />..."，每一點一個字串
#' @return 整理後的字串；沒有留下任何一行時 NULL
#' @noRd
kitsui_hover_text <- function(txt, rename = character()) {
  # 熱圖（geom_tile）的 text 是矩陣，沒有格子的地方是 NA：只整理有字的格子，矩陣的形狀不變
  have <- !is.na(txt) & nzchar(txt)
  if (!all(have)) {
    if (!any(have)) return(txt)
    out <- kitsui_hover_text(txt[have], rename)
    if (is.null(out)) return(NULL)
    txt[have] <- out
    return(txt)
  }
  if (is.matrix(txt)) {
    out <- kitsui_hover_text(as.vector(txt), rename)
    if (is.null(out)) return(NULL)
    return(matrix(out, nrow(txt), ncol(txt)))
  }
  parts <- strsplit(txt, "<br />", fixed = TRUE)
  n <- lengths(parts)
  if (length(n) == 0 || any(n != n[1]) || n[1] == 0) return(txt)
  m <- matrix(unlist(parts, use.names = FALSE), nrow = n[1])
  key <- sub(":.*$", "", m[, 1])
  has_key <- grepl(":", m[, 1], fixed = TRUE)
  keep <- has_key & !key %in% KITSUI_HOVER_DROP & !duplicated(key)
  if (!any(keep)) return(NULL)
  rows <- which(keep)
  lines <- lapply(rows, \(r) {
    val <- trimws(sub("^[^:]*:", "", m[r, ]))
    k <- if (key[r] %in% names(rename)) rename[[key[r]]] else key[r]
    paste0(k, ": ", kitsui_hover_number(val))
  })
  do.call(paste, c(lines, sep = "<br />"))
}

#' 數字取到兩位（絕對值小於 1 時三位），整數不加小數；不是數字的照原樣
#' @noRd
kitsui_hover_number <- function(val) {
  v <- suppressWarnings(as.numeric(val))
  num <- !is.na(v) & nzchar(val)
  if (!any(num)) return(val)
  out <- val
  w <- v[num]
  small <- sub("\\.$", "", sub("0+$", "", sprintf("%.3f", w)))
  out[num] <- ifelse(w == round(w) & abs(w) < 1e6, sprintf("%.0f", w),
                     ifelse(abs(w) < 1, small, sprintf("%.2f", w)))
  out
}

#' 存一張 plotly 圖成一個 HTML 檔（自足，要 pandoc）；kits 1.0 拿掉了 kits_save_plot()
#' @noRd
kitsui_save_html <- function(p, file) {
  dir <- tempfile("kitsui_plot")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  tmp <- file.path(dir, "plot.html")
  htmlwidgets::saveWidget(p, tmp, selfcontained = TRUE, libdir = "lib")
  ok <- file.copy(tmp, file, overwrite = TRUE)
  if (!ok) stop("Could not write ", file, call. = FALSE)
  invisible(file)
}
