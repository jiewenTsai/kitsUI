# kits 的 ggplot（autoplot()）轉成 plotly：圖例、滑鼠提示、patchwork（Wright map）、存 HTML

test_that("圖例的名字：合起來的 (a,b) 改回 kits 的文字，分組編號拿掉", {
  labels <- c(earlier = "Earlier rounds", this = "This data (newdata)")
  expect_equal(kitsui_legend_name("(M03,1)"), "M03")
  expect_equal(kitsui_legend_name("(boy,2)"), "boy")
  expect_equal(kitsui_legend_name("(M03,earlier)", labels), "M03 · Earlier rounds")
  expect_equal(kitsui_legend_name("(M03,M03)"), "M03")
  expect_equal(kitsui_legend_name("(ok,infit)"), "ok · infit")
  # 不是 ggplotly 合起來的名字照原樣
  expect_equal(kitsui_legend_name("Score 1"), "Score 1")
  expect_equal(kitsui_legend_name("Final line (kept points): 0.20 + 1.21 x"), "Final line (kept points): 0.20 + 1.21 x")
  # 只有數字時留著（沒有別的可以當名字）
  expect_equal(kitsui_legend_name("(1)"), "1")
})

test_that("滑鼠提示的數字：兩位，小於 1 時最多三位，整數不加小數，文字照原樣", {
  expect_equal(kitsui_hover_number(c("-5.15186060", "0.0110967", "0.5", "12", "M03", "", "63.02765")),
               c("-5.15", "0.011", "0.5", "12", "M03", "", "63.03"))
})

test_that("滑鼠提示：去掉重複的行、參考線、圖例的欄；x、y 換成軸的標題", {
  txt <- c("x: 3.02<br />median: -5.15186<br />cohort: M03<br />cohort: M03<br />legend: Left out",
           "x: 6.10<br />median: -4.2<br />cohort: M03<br />cohort: M03<br />legend: Left out")
  out <- kitsui_hover_text(txt, c(x = "Age (months)"))
  expect_equal(out, c("Age (months): 3.02<br />median: -5.15<br />cohort: M03",
                      "Age (months): 6.10<br />median: -4.20<br />cohort: M03"))
  # 只有參考線的行：沒有提示（NULL，trace 改成不顯示提示）
  expect_null(kitsui_hover_text(c("yintercept: 0", "yintercept: 0")))
  # 熱圖的 text 是矩陣，沒有格子的地方是 NA：形狀和 NA 都不變
  m <- matrix(c("item_id: a1<br />pass: 0.123456", NA, "item_id: a2<br />pass: 1", "item_id: a3<br />pass: 0.5"), 2)
  out <- kitsui_hover_text(m)
  expect_equal(dim(out), c(2L, 2L))
  expect_equal(out[1, 1], "item_id: a1<br />pass: 0.123")
  expect_true(is.na(out[2, 1]))
  expect_equal(out[1, 2], "item_id: a2<br />pass: 1")
})

test_that("ggplot 轉成 plotly：顏色和形狀合起來的圖例只留一份，同名的一起開關", {
  d <- data.frame(x = rep(1:3, 4), y = c(1:3, 2:4, 3:5, 4:6), cohort = rep(c("M03", "M36"), each = 6),
                  source = rep(rep(c("this", "earlier"), each = 3), 2))
  g <- ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y, colour = .data$cohort, shape = .data$source)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$y - 1, ymax = .data$y + 1), width = 0) +
    ggplot2::geom_point() +
    ggplot2::scale_shape_manual(values = c(this = 16, earlier = 21),
                                labels = c(this = "This data", earlier = "Earlier rounds")) +
    ggplot2::labs(x = "Age (months)", y = "Median")
  p <- kitsui_plotly(g)
  data <- p$x$data
  name <- vapply(data, \(tr) tr$name %||% "", "")
  shown <- vapply(data, \(tr) isTRUE(tr$showlegend), NA)
  # 兩個圖例的字（世代、形狀的標籤）都在；先後照 ggplotly
  parts <- \(x) vapply(strsplit(x, " · ", fixed = TRUE), \(s) paste(sort(s), collapse = "|"), "")
  expect_setequal(parts(name[shown]), c("M03|This data", "Earlier rounds|M03", "M36|This data", "Earlier rounds|M36"))
  expect_false(anyDuplicated(name[shown]) > 0)
  # 圖例上的是點，不是誤差線（誤差線在圖例上沒有圖示）
  expect_true(all(vapply(data[shown], \(tr) is.null(tr$error_y), NA)))
  # 同名的 trace 同一組
  expect_true(all(vapply(data, \(tr) identical(tr$legendgroup, tr$name), NA)))
  hover <- unlist(lapply(data, \(tr) tr$text))
  expect_true(all(grepl("^Age \\(months\\): ", hover)))
  expect_false(any(grepl("ymin|ymax|y - 1|y \\+ 1", hover)))
})

test_that("Wright map（patchwork）：兩半都轉出來，並排、共用 y 軸，標題照 kits", {
  skip_if_not(utils::packageVersion("kits") >= "0.99", "kits 1.0 (autoplot) needed")
  X <- kits::kits_sim(seq(-2, 2, length.out = 200), list(a1 = c(-1, 0), a2 = 0.5, a3 = c(0, 1)), seed = 1)
  item <- suppressMessages(kits::kits_item(X, scale = "lan M03"))
  g <- ggplot2::autoplot(item, type = "wright", scores = kits::kits_subj(X, item))
  expect_s3_class(g, "patchwork")
  p <- kitsui_plotly(g)
  axes <- vapply(p$x$data, \(tr) paste(tr$xaxis %||% "x", tr$yaxis %||% "y"), "")
  # 左邊的人數（x）和右邊的門檻（x2）都在，共用一條 y 軸
  expect_setequal(unique(sub(" .*$", "", axes)), c("x", "x2"))
  expect_equal(unique(sub("^.* ", "", axes)), "y")
  steps <- vapply(p$x$data, \(tr) tr$name %||% "", "")
  expect_true(all(c("Step 1", "Step 2") %in% steps))
  expect_match(p$x$layout$title$text, "Wright map")
  # 左邊佔四分之一（patchwork 的 widths = c(1, 3)）
  expect_lt(abs(diff(p$x$layout$xaxis$domain) - 0.25), 0.03)
})

test_that("存成一個自足的 HTML 檔", {
  skip_if_not(kit_pandoc_ok(), "pandoc needed")
  g <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(.data$x, .data$y)) + ggplot2::geom_point()
  file <- withr::local_tempfile(fileext = ".html")
  kitsui_save_html(kitsui_plotly(g), file)
  expect_true(file.exists(file))
  html <- readLines(file, warn = FALSE)
  # 自足：plotly.js 寫在檔案裡，沒有另外的 lib 資料夾
  expect_true(any(grepl("plotly", html)))
  expect_false(dir.exists(file.path(dirname(file), "lib")))
})
