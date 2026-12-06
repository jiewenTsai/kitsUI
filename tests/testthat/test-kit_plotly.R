# 要用滑鼠看每一點的圖（偏移把關圖、連結圖）：ggplot 轉成 plotly，圖例整理好，提示只有點的 text

test_that("圖例的名字：合起來的 (a,b) 改回圖例的字，分組編號拿掉", {
  labels <- c(earlier = "Earlier rounds", this = "This data (newdata)")
  expect_equal(kitsui_legend_name("(M03,1)"), "M03")
  expect_equal(kitsui_legend_name("(boy,2)"), "boy")
  expect_equal(kitsui_legend_name("(M03,earlier)", labels), "M03 · Earlier rounds")
  expect_equal(kitsui_legend_name("(M03,M03)"), "M03")
  expect_equal(kitsui_legend_name("(ok,infit)"), "ok · infit")
  # 不是 ggplotly 合起來的名字照原樣
  expect_equal(kitsui_legend_name("Score 1"), "Score 1")
  expect_equal(kitsui_legend_name("Final line (kept points): 0.20 + 1.21 x"), "Final line (kept points): 0.20 + 1.21 x")
  # 沒有分組的線（偏移把關圖的最後那條線）：NA 拿掉
  expect_equal(kitsui_legend_name("(Final line (kept points): 2.43 + 0.98 x,NA)"),
               "Final line (kept points): 2.43 + 0.98 x")
  # 只有數字時留著（沒有別的可以當名字）
  expect_equal(kitsui_legend_name("(1)"), "1")
})

test_that("ggplot 轉成 plotly：圖例只留一份、同名的一起開關；提示只有點的 text，線與誤差線沒有提示", {
  d <- data.frame(x = rep(1:3, 4), y = c(1:3, 2:4, 3:5, 4:6), cohort = rep(c("M03", "M36"), each = 6),
                  source = rep(rep(c("this", "earlier"), each = 3), 2))
  d$tip <- paste0("point ", seq_len(nrow(d)))
  g <- ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y, colour = .data$cohort, shape = .data$source)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$y - 1, ymax = .data$y + 1), width = 0) +
    ggplot2::geom_line(ggplot2::aes(group = .data$cohort)) +
    suppressWarnings(ggplot2::geom_point(ggplot2::aes(text = .data$tip))) +
    ggplot2::scale_shape_manual(values = c(this = 16, earlier = 21),
                                labels = c(this = "This data", earlier = "Earlier rounds")) +
    ggplot2::labs(x = "Age (months)", y = "Median")
  p <- kitsui_plotly(g)
  data <- p$x$data
  name <- vapply(data, \(tr) tr$name %||% "", "")
  shown <- vapply(data, \(tr) isTRUE(tr$showlegend), NA)
  parts <- \(x) vapply(strsplit(x, " · ", fixed = TRUE), \(s) paste(sort(s), collapse = "|"), "")
  expect_true(all(c("M03|This data", "Earlier rounds|M03", "M36|This data", "Earlier rounds|M36") %in%
                    parts(name[shown])))
  expect_false(anyDuplicated(name[shown]) > 0)
  # 圖例上的不是誤差線（誤差線在圖例上沒有圖示）
  expect_true(all(vapply(data[shown], \(tr) is.null(tr$error_y), NA)))
  expect_true(all(vapply(data, \(tr) identical(tr$legendgroup, tr$name), NA)))
  # 有提示的只有點，提示就是 text
  tips <- purrr::keep(data, \(tr) !identical(tr$hoverinfo, "skip"))
  expect_true(length(tips) > 0)
  expect_true(all(vapply(tips, \(tr) grepl("markers", tr$mode %||% ""), NA)))
  expect_setequal(unlist(lapply(tips, \(tr) tr$text)), d$tip)
})
