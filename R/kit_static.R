# 靜態圖（1.0）：kits 的 autoplot() 畫的 ggplot 直接畫成 PNG（shiny::renderPlot()，ragg）。
# 只有偏移把關圖和連結圖要用滑鼠看每一點是哪一題，留在 plotly（kitsui_plotly()）；
# 下載一律是 PNG（同一張 ggplot），不再要 pandoc。
# 字型：KIT 的 Chiron GoRound TC。Google Fonts 給瀏覽器的是切成很多片的 woff2，畫 PNG 要整個 TTF：
# 第一次畫圖時下載一次（一般、粗體兩個檔，約 55 MB），存在使用者的快取資料夾，用 systemfonts 註冊。
# 下載不了時用系統的字型（macOS、Windows 有中文字型；Ubuntu 要裝 fonts-noto-cjk）。
# 之後搬到 kitDesign（和 kit_plotly_style() 放在一起）。

# 註冊給 systemfonts 的字型名稱
KITSUI_FONT_FAMILY <- "KIT GoRound"
KITSUI_FONT_CSS <- "https://fonts.googleapis.com/css2?family=Chiron+GoRound+TC:wght@400;700"
# 快取資料夾的名稱（換字型或字重時改這個）
KITSUI_FONT_SET <- "chiron-ttf-400-700-v1"
# 舊的瀏覽器標記：Google Fonts 才給整個 TTF（新的瀏覽器標記拿到 woff2 的分片）
KITSUI_FONT_AGENT <- "Wget/1.12"
# 圖上的字與線的顏色（和 kitDesign 的 plotly 圖一樣）
KITSUI_GG_INK <- "#141414"
KITSUI_GG_GRID <- "#E5E5E5"

kitsui_font_env <- new.env(parent = emptyenv())

#' 要不要下載 KIT 的字型：測試與 R CMD check 時不下載（用系統的字型）
#' @noRd
kitsui_font_local <- function() {
  getOption("kitsUI.font_local",
            !(identical(Sys.getenv("TESTTHAT"), "true") || nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_"))))
}

#' KIT 字型的兩個 TTF（一般、粗體）；沒有時下載一次
#' @param root 快取的根資料夾；download 下載的函式（測試時可以換）
#' @return 兩個檔案的路徑
#' @noRd
kitsui_font_files <- function(root = tools::R_user_dir("kitsUI", "cache"), download = kitsui_font_download) {
  dir <- file.path(root, "fonts", KITSUI_FONT_SET)
  files <- file.path(dir, c("regular.ttf", "bold.ttf"))
  if (all(file.exists(files))) return(files)
  tmp <- paste0(dir, "-part-", Sys.getpid())
  unlink(tmp, recursive = TRUE)
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  css <- file.path(tmp, "font.css")
  download(KITSUI_FONT_CSS, css)
  txt <- paste(readLines(css, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  unlink(css)
  urls <- kitsui_font_urls(txt)
  message("kitsUI: downloading the plot font once (2 files, about 55 MB) to ", dir)
  download(urls, file.path(tmp, basename(files)))
  unlink(dir, recursive = TRUE)
  if (!file.rename(tmp, dir)) stop("could not move the font into ", dir, call. = FALSE)
  files
}

#' 樣式表裡一般（400）與粗體（700）的 TTF 網址
#' @noRd
kitsui_font_urls <- function(css) {
  blocks <- regmatches(css, gregexpr("@font-face\\s*\\{[^}]*\\}", css))[[1]]
  url_of <- \(w) {
    b <- blocks[grepl(paste0("font-weight:\\s*", w, "\\b"), blocks)]
    u <- unlist(regmatches(b, gregexpr("https://fonts\\.gstatic\\.com/[^)\"' ]+\\.ttf", b)))
    if (length(u) == 0) NA_character_ else u[1]
  }
  urls <- c(url_of(400), url_of(700))
  if (anyNA(urls)) stop("no TTF font in the Google Fonts style sheet", call. = FALSE)
  urls
}

#' 下載（一個或好幾個檔）；用舊的瀏覽器標記
#' @noRd
kitsui_font_download <- function(urls, files) {
  old <- options(HTTPUserAgent = KITSUI_FONT_AGENT)
  on.exit(options(old), add = TRUE)
  status <- suppressWarnings(utils::download.file(urls, files, method = "libcurl", quiet = TRUE, mode = "wb"))
  ok <- file.exists(files) & file.size(files) > 0
  if (any(status != 0) || !all(ok)) stop("download failed", call. = FALSE)
  invisible(files)
}

#' 靜態圖的字型名稱：KIT 的字型（註冊好了）；拿不到時 ""（系統的字型）。一個 R 只做一次
#' @noRd
kitsui_plot_font <- function(local = kitsui_font_local()) {
  if (!is.null(kitsui_font_env$family)) return(kitsui_font_env$family)
  family <- ""
  if (isTRUE(local)) {
    family <- tryCatch({
      if (!KITSUI_FONT_FAMILY %in% systemfonts::registry_fonts()$family) {
        f <- kitsui_font_files()
        systemfonts::register_font(KITSUI_FONT_FAMILY, plain = f[1], bold = f[2])
      }
      KITSUI_FONT_FAMILY
    }, error = \(e) {
      message("kitsUI: the plot font is not available (", conditionMessage(e), "); plots use the system font.")
      ""
    })
  }
  kitsui_font_env$family <- family
  family
}

#' KIT 樣子的 ggplot 主題：白底、淡格線、粗體標題靠左、圖例在下面
#' @noRd
kitsui_gg_theme <- function(family = kitsui_plot_font(), size = 13) {
  ggplot2::theme_minimal(base_size = size, base_family = family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = KITSUI_GG_INK),
      axis.text = ggplot2::element_text(colour = KITSUI_GG_INK),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.1), hjust = 0,
                                         margin = ggplot2::margin(b = 8)),
      plot.title.position = "plot",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = KITSUI_GG_GRID, linewidth = 0.4),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      legend.position = "bottom",
      plot.background = ggplot2::element_rect(fill = "#FFFFFF", colour = NA),
      plot.margin = ggplot2::margin(10, 12, 10, 12)
    )
}

#' 一張 kits 的圖套上 KIT 的樣子（patchwork 的每一張與總標題都套）
#'
#' 完整的主題會蓋掉圖自己的設定（例如 Wright map 轉 90 度的題號），所以圖自己的設定再加回去。
#' @noRd
kitsui_static <- function(g) {
  th <- kitsui_gg_theme()
  keep <- \(p) {
    own <- p$theme
    p <- p + th
    if (length(own) > 0) p <- p + own
    p
  }
  if (inherits(g, "patchwork")) {
    g$patches$plots <- lapply(g$patches$plots, keep)
    return(keep(g) + patchwork::plot_annotation(theme = th))
  }
  keep(g)
}

#' 先畫一次圖的資料（ggplot_build()）：kits 的錯誤在這裡就出來，畫面可以說原因
#'
#' ggplot 要到印出來才算圖；renderPlot() 裡才出錯時畫面只有 R 的錯誤。排版（最花時間的一步）不在這裡做。
#' @return g（不變）
#' @noRd
kitsui_gg_check <- function(g) {
  for (p in kitsui_gg_parts(g)) ggplot2::ggplot_build(p)
  g
}

#' patchwork 的每一張圖（不是 patchwork 時就是它自己）
#' @noRd
kitsui_gg_parts <- function(g) {
  if (!inherits(g, "patchwork")) return(list(g))
  last <- g
  last$patches <- NULL
  class(last) <- setdiff(class(last), "patchwork")
  c(g$patches$plots, list(last))
}

#' 作答設計圖（熱圖）：題號轉 90 度；圖例在下面時色條拉長（預設太短，刻度的數字擠在一起）
#' @noRd
kitsui_design_look <- function(g) {
  g +
    ggplot2::guides(fill = ggplot2::guide_colourbar(theme = ggplot2::theme(legend.key.width = grid::unit(12, "lines")))) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5))
}

#' Wright map：圖例的步驟照圖上的高低排（Step 4 在上、Step 1 在下）
#' @noRd
kitsui_wright_static <- function(g) {
  g & ggplot2::guides(shape = ggplot2::guide_legend(reverse = TRUE))
}

#' 一張圖存成 PNG（ragg；字型同畫面）
#' @param g ggplot 或 patchwork
#' @noRd
kitsui_save_png <- function(g, file, width = 1600, height = 1000, res = 160) {
  kitsui_plot_font()
  ragg::agg_png(file, width = width, height = height, res = res, background = "#FFFFFF")
  dev <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(dev), add = TRUE)
  print(g)
  invisible(file)
}

#' 畫面上的靜態圖（shiny::renderPlot()）：shiny 有 ragg 時用 ragg 畫，認得註冊的字型
#' @param plot_fun 傳回 ggplot 的函式（或 reactive）
#' @noRd
kitsui_render_plot <- function(plot_fun) {
  shiny::renderPlot({
    kitsui_plot_font()
    plot_fun()
  }, res = 96)
}
