# 靜態圖：kits 的 autoplot() → kitsui_static()（KIT 的樣子）→ renderPlot() 或 PNG；字型；偏移把關圖的顏色

test_that("偏移把關圖的顏色", {
  expect_equal(KITSUI_DRIFT_LOOKS$moved$col, kit_chart_role("moved"))
  expect_equal(kit_chart_role("moved"), "#D55E00")
  expect_equal(kit_chart_role("unjudged"), kitDesign::kit_chart_neutral())
  expect_true(KITSUI_DRIFT_LOOKS$fixed$col %in% kitDesign::kit_chart_colors())
})

test_that("KIT 的樣子：白底、粗體標題；圖自己的設定（轉 90 度的題號）留著；patchwork 每一張都套", {
  g <- ggplot2::ggplot(data.frame(x = c("a", "b"), y = 1:2), ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "T") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90))
  s <- kitsui_static(g)
  expect_equal(s$theme$axis.text.x$angle, 90)
  expect_equal(s$theme$plot.title$face, "bold")
  expect_equal(s$theme$legend.position, "bottom")
  skip_if_not(utils::packageVersion("kits") >= "0.99", "kits 1.0 (autoplot) needed")
  X <- kits::kits_sim(seq(-2, 2, length.out = 200), list(a1 = c(-1, 0), a2 = 0.5, a3 = c(0, 1)), seed = 1)
  item <- suppressMessages(kits::kits_item(X, scale = "lan M03"))
  w <- kitsui_static(kitsui_wright_static(ggplot2::autoplot(item, type = "wright", scores = kits::kits_subj(X, item))))
  expect_s3_class(w, "patchwork")
  parts <- kitsui_gg_parts(w)
  expect_length(parts, 2)
  expect_true(all(vapply(parts, \(p) identical(p$theme$plot.title$face, "bold"), NA)))
  # Wright map 右邊的題號照 kits 轉 90 度
  expect_equal(parts[[2]]$theme$axis.text.x$angle, 90)
  expect_silent(kitsui_gg_check(w))
})

test_that("資料裡的中文名字（題號）在圖上照原樣；圖的字照 kits 的英文", {
  df <- kitsui_demo("M03", c(3, 6), "lan")
  df$domain <- "語言"
  df$cohort <- "三月"
  df$item_id <- paste0("語", df$item_id)
  r <- suppressMessages(kitsui_round(df, kitsui_fixed_empty("三月"), "1"))
  expect_named(r$items, "語言 三月")
  ids <- utils::head(unique(df$item_id), 2)
  g <- kitsui_static(ggplot2::autoplot(r$items[[1]], type = "category", items = ids))
  b <- ggplot2::ggplot_build(g)
  expect_true(all(ids %in% as.character(b$layout$layout$item_id)))
  expect_equal(g$labels$title, "Category probability curves of each item")
})

test_that("圖存成 PNG", {
  g <- kitsui_static(ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(.data$x, .data$y)) +
                       ggplot2::geom_point() + ggplot2::labs(title = "語言"))
  file <- withr::local_tempfile(fileext = ".png")
  plot_save(g, file)
  expect_true(is_png(file))
  # 圖還沒有內容：說原因（kit_abort）
  expect_error(plot_save(\() shiny::req(NULL), file), "還沒有內容", class = "kit_user_error")
})

test_that("字型：測試時不下載（系統的字型）；樣式表裡的一般與粗體 TTF；下載一次就留著", {
  withr::local_options(kitsUI.font_local = FALSE)
  env <- kitsui_font_env
  old <- env$family
  env$family <- NULL
  withr::defer(env$family <- old)
  expect_equal(kitsui_plot_font(), "")
  css <- paste(
    "@font-face { font-family: 'Chiron GoRound TC'; font-weight: 400;",
    "src: url(https://fonts.gstatic.com/s/x/v5/regular.ttf) format('truetype'); }",
    "@font-face { font-family: 'Chiron GoRound TC'; font-weight: 700;",
    "src: url(https://fonts.gstatic.com/s/x/v5/bold.ttf) format('truetype'); }"
  )
  expect_equal(kitsui_font_urls(css), c("https://fonts.gstatic.com/s/x/v5/regular.ttf",
                                        "https://fonts.gstatic.com/s/x/v5/bold.ttf"))
  expect_error(kitsui_font_urls("@font-face { font-weight: 400; src: url(a.woff2) }"), "no TTF")
  root <- withr::local_tempdir()
  calls <- 0
  fake <- \(urls, files) {
    calls <<- calls + 1
    if (length(urls) == 1 && grepl("googleapis", urls)) writeLines(css, files) else for (f in files) writeLines("ttf", f)
    invisible(files)
  }
  f <- suppressMessages(kitsui_font_files(root, download = fake))
  expect_true(all(file.exists(f)))
  expect_equal(basename(f), c("regular.ttf", "bold.ttf"))
  expect_equal(calls, 2)
  # 第二次不再下載
  expect_equal(kitsui_font_files(root, download = fake), f)
  expect_equal(calls, 2)
})
