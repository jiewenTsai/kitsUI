# 簡易模式的畫面：示範資料算一次，結果、處理注意的題、下載、程式都出得來

test_that("示範資料：選好欄位、按開始計算，結果與下載都出得來", {
  shiny::testServer(mod_simple_server, {
    session$setInputs(source = "demo")
    expect_match(output$cols_ui$html, "emo6")
    session$setInputs(id = "id", wave = "wave", items = paste0("emo", 1:6))
    expect_match(output$order_ui$html, "G1")
    session$elapse(600)
    check <- output$check$html
    expect_match(check, "可以計算：6 題、1,600 列")
    expect_match(check, "還沒有計算")
    expect_false(grepl("【完成】", check))
    expect_null(output$results)
    session$setInputs(run = 1)
    r <- session$getReturned()()
    expect_true("emo3" %in% r$stability$flagged)
    expect_equal(r$reliability$wave, paste0("G", 1:4))
    expect_match(output$check$html, "已經計算，結果在下面")
    expect_match(output$status$html, "emo3")
    html <- output$results$html
    for (s in c("名詞小辭典", "1 題目", "題目參數（difficulty", "共同題跨波穩定性",
                "2 每個人的能力值", "分數對照表（手算總分時查表）", "接下來：成長模式（lavaan／Mplus）",
                "判斷依據與文獻", "怎麼看", "-wright\"", "-growth\"",
                "自動逐步純化：", "選備：手動逐步純化", "計分時排除", "跑完看 summary()")) {
      expect_match(html, s, fixed = TRUE)
    }
    expect_match(output$coef, "difficulty")
    expect_match(html, "見「測驗資訊」分頁", fixed = TRUE)
    expect_match(html, "G4", fixed = TRUE)
    # 靜態圖（PNG）：畫得出來；標題與波次看 ggplot 物件
    for (x in c("design_plot", "wright", "growth")) expect_match(output[[x]]$src, "^data:image/png")
    expect_match(simple_design_plot(prep())$labels$title, "Design")
    g <- simple_growth_plot(scored())
    expect_match(g$labels$title, "median")
    expect_true("G4" %in% ggplot2::layer_scales(g)$x$get_labels())
    expect_match(output$stability, "注意")
    expect_match(output$waves, "ability_mean")
    expect_match(output$basis$html, "Zwick")
    expect_match(output$glossary$html, "logit")
    # 成長模式的語法跟著計分；G4 寫在註解與一句提醒（原因只寫在提醒）
    expect_match(output$growth_code$html, "growth(model", fixed = TRUE)
    expect_match(output$growth_code$html, "（原因見「測驗資訊」分頁）：ability_t4", fixed = TRUE)
    expect_match(output$growth_code$html, "但 G4 不建議放進縱貫模式", fixed = TRUE)
    expect_match(output$growth_code$html, "不建議放進縱貫模式", fixed = TRUE)
    expect_match(output$method$html, "Masters, 1982")
    expect_match(code_of(output$code), "kits_dif\\(X, group = waves")
    scores <- kit_test_dl_csv(output, session, "dl_scores")
    expect_equal(nrow(scores), 400)
    expect_named(scores, c("id", paste0("ability_t", 1:4), paste0("ability_se_t", 1:4)))
    long <- kit_test_dl_csv(output, session, "dl_scores_long")
    expect_equal(nrow(long), 1600)
    expect_true(all(c("id", "wave", "time", "ability", "ability_se") %in% names(long)))
    zipfile <- kit_test_dl_file(output, session, "dl_all")
    expect_setequal(zip::zip_list(zipfile)$filename,
                    c("items.csv", "fit.csv", "stability.csv", "stability_steps.csv",
                      "waves.csv", "test_info.csv", "scores.csv", "scores_long.csv", "patterns.csv", "table.csv", "method.txt",
                      "code.R", "growth.R", "growth_mplus.R", "si.R", "si_mplus.R", "emo_demo.csv", "README.txt"))
    # 下載的 si.R 和畫面上的一樣，有不建議的波次
    zdir <- tempfile()
    zip::unzip(zipfile, exdir = zdir)
    expect_true(any(grepl("ability_t4", grep("^#", readLines(file.path(zdir, "si.R"), encoding = "UTF-8"), value = TRUE))))
    expect_true(any(grepl("ability_t4 ~~ ability_t4$", readLines(file.path(zdir, "si.R"), encoding = "UTF-8"))))
    expect_true(any(grepl("T4;", readLines(file.path(zdir, "si_mplus.R"), encoding = "UTF-8"), fixed = TRUE)))
    expect_match(paste(readLines(file.path(zdir, "method.txt"), encoding = "UTF-8"), collapse = "\n"),
                 "G4 滿分 20.2%，這一波不做校正", fixed = TRUE)
    # 計分時排除 emo3：能力值換了，題目參數不變
    before <- kit_test_dl_csv(output, session, "dl_scores")$ability_t4
    session$setInputs(score_mode = "exclude", exclude = "emo3")
    after <- kit_test_dl_csv(output, session, "dl_scores")$ability_t4
    expect_false(isTRUE(all.equal(before, after)))
    expect_match(output$status$html, "不用 emo3")
    expect_match(output$method$html, "不使用 emo3")
    expect_match(code_of(output$code), "X_score")
    # 排除後整波沒有題（G4 只有 emo1、emo2、emo3、emo6）：說是哪一波，語法不放它，舊的提醒說不適用
    session$setInputs(exclude = c("emo1", "emo2", "emo3", "emo6"))
    expect_match(output$status$html, "G4 拿掉這些題之後沒有題目可以算", fixed = TRUE)
    expect_false(grepl("ability_t4", output$growth_code$html, fixed = TRUE))
    expect_match(output$growth_code$html, "ability_t3", fixed = TRUE)
    expect_match(output$reliability_note$html, "排除後 G4 沒有能力值", fixed = TRUE)
    session$setInputs(exclude = paste0("emo", 1:6))
    expect_error(output$scores, "至少要留一題")
    session$setInputs(score_mode = "all")
    # 分開估計 emo3（全放寬：各波獨立估計），重新計算：之後沒有題標注意
    session$setInputs(split_items = "emo3", split_run = 1)
    r <- session$getReturned()()
    expect_length(r$stability$flagged, 0)
    expect_true(all(paste0("emo3_G", 1:4) %in% r$prep$items))
    expect_false("emo3" %in% r$prep$items)
    expect_match(output$results$html, "已經分開估計")
    expect_match(output$method$html, "emo3_G4")
    expect_match(output$results$html, "取消分開估計")
    # 取消分開估計：回到原來的結果，emo3 又標注意；主按鍵為自動逐步純化，手動逐步純化收合於選備
    session$setInputs(split_reset = 1)
    r <- session$getReturned()()
    expect_length(r$prep$split, 0)
    expect_true("emo3" %in% r$stability$flagged)
    expect_match(output$results$html, "自動逐步純化", fixed = TRUE)
    expect_match(output$results$html, "選備：手動逐步純化", fixed = TRUE)
    expect_match(output$results$html, "kitsui-manual-split", fixed = TRUE)
    # 一鍵自動逐步純化（auto）：自動放寬 emo3 至收斂並顯示敏感性檢驗相關與純化軌跡
    session$setInputs(split_auto = 1)
    r <- session$getReturned()()
    expect_equal(r$auto_split$stop_reason, "converged")
    expect_length(r$stability$flagged, 0)
    expect_match(output$results$html, "自動逐步純化")
    expect_match(output$results$html, "敏感性檢驗")
    expect_match(output$results$html, "純化軌跡")
    # 換欄位：舊的結果拿掉
    session$setInputs(items = paste0("emo", 1:5))
    session$elapse(600)
    expect_null(session$getReturned()())
  })
})

test_that("上傳的資料有問題：紅色列出問題，不能計算；遺漏碼填了就可以", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "bad.csv")
  readr::write_csv(tibble::tibble(id = c("a", "a"), wave = 1, x = c(0, 1), y = c(1, 0)), path)
  shiny::testServer(mod_simple_server, {
    session$setInputs(source = "upload", file = data.frame(name = "bad.csv", datapath = path))
    expect_match(output$upload_info$html, "讀進 2 列")
    session$setInputs(id = "id", wave = "wave", items = c("x", "y"))
    session$elapse(600)
    expect_match(output$check$html, "同一個 id 在同一個波次")
    session$setInputs(run = 1)
    expect_null(session$getReturned()())
  })
  set.seed(1)
  path2 <- file.path(dir, "nine.csv")
  d <- tibble::tibble(學號 = 1:200, a = sample(1:4, 200, TRUE), b = sample(1:4, 200, TRUE),
                      c = sample(1:4, 200, TRUE))
  d$a[1:3] <- 9
  readr::write_csv(d, path2)
  shiny::testServer(mod_simple_server, {
    session$setInputs(source = "upload", file = data.frame(name = "nine.csv", datapath = path2))
    session$setInputs(id = "學號", wave = "", items = c("a", "b", "c"))
    session$elapse(600)
    expect_match(output$check$html, "可能是代表遺漏的代碼")
    session$setInputs(missing = "9")
    session$elapse(600)
    expect_match(output$check$html, "可以計算")
    session$setInputs(run = 1)
    expect_false(is.null(session$getReturned()()))
  })
})

test_that("簡易模式在 app 裡是一個分頁（不是流程的一步）", {
  html <- as.character(kit_ui(NULL))
  expect_match(html, "簡易模式")
  expect_match(html, "simple-run")
})

test_that("測驗資訊分頁：還沒算時是說明；算好後有表、提醒、SI 語法與下載", {
  res <- shiny::reactiveVal(NULL)
  shiny::testServer(mod_testinfo_server, args = list(simple = res), {
    expect_match(output$body$html, "還沒有結果")
    res(kitsui_simple_run(kitsui_simple_prepare(kitsui_simple_demo(), "id", "wave", paste0("emo", 1:6))))
    session$flushReact()
    html <- output$body$html
    for (s in c("測驗資訊", "地板或天花板超過 15%", "G4 滿分 20.2%", "單指標信度校正（SI）",
                "ability_t4 ~~ ability_t4", "f4 ~ r*f3", "SI 的方法段落範本",
                "ability_t1 是 G1、ability_t2 是 G2", "照你要做的分析選語法檔", "y ~ trait", "自我迴歸潛在軌跡模式（ALT; Bollen",
                "G4 不做 SI，原因見 si.R", "G4 滿分 20.2%，這一波不做校正",
                "縱貫分析：", "G1、G2、G3 可以放進成長模式；G4 不建議（原因見下面的【要處理】）", "【要處理】", "名詞小辭典",
                "用原始總分時：文獻上常報 alpha（例如 Benckwitz et al., 2023）", "報 ability_rel，也就是估計能力值的信度（Bechger et al., 2003）",
                "一個分數配一個信度", "Schumacher et al. (2025)", "Lewandowsky, S., Gignac", "類別的 ω（Green", "這不代表測驗壞掉")) {
      expect_match(html, s, fixed = TRUE)
    }
    # 建構效度按了才算
    expect_match(output$validity_block$html, "計算建構效度", fixed = TRUE)
    expect_false(grepl("TLI 大於 1 是正常的", output$validity_block$html, fixed = TRUE))
    session$setInputs(run_validity = 1)
    expect_match(output$validity_block$html, "TLI 大於 1 是正常的", fixed = TRUE)
    expect_equal(kit_test_dl_csv(output, session, "dl_validity")$wave, c("G1", "G2", "G3", "G4"))
    expect_false(grepl("橘色", html, fixed = TRUE))
    # ability_rel 在 alpha 前面
    expect_lt(regexpr("ability_rel", output$table), regexpr("alpha", output$table))
    for (s in c("n_items", "floor", "ceiling", "alpha", "omega", "separation", "ability_rel", "error_var", "20.2%")) {
      expect_match(output$table, s, fixed = TRUE)
    }
    d <- kit_test_dl_csv(output, session, "dl_testinfo")
    expect_equal(nrow(d), 4)
    expect_true(all(c("ability_rel", "error_var", "var_wle", "latent_sd") %in% names(d)))
    # 結果換了，舊的建構效度不再顯示
    res(kitsui_simple_run(kitsui_simple_prepare(kitsui_simple_demo(), "id", "wave", paste0("emo", 1:5))))
    session$flushReact()
    expect_match(output$validity_block$html, "計算建構效度", fixed = TRUE)
  })
})

test_that("結果頁不再計分一次；排除題目時信度等到要看才算，沒有變的波次用算過的", {
  n <- count_calls(c("kitsui_simple_score", "kitsui_simple_score_quick", "kitsui_simple_score_slow"))
  n <- count_calls("kits_marginal_rel", env = asNamespace("kits"), counter = n)
  shiny::testServer(mod_simple_server, {
    session$setInputs(source = "demo")
    session$setInputs(id = "id", wave = "wave", items = paste0("emo", 1:6))
    session$elapse(600)
    session$setInputs(run = 1)
    # 開始計算：計分一次，四個波次的信度各一次
    expect_equal(c(n$kitsui_simple_score, n$kitsui_simple_score_slow, n$kits_marginal_rel), c(1, 1, 4))
    # 沒有排除題：結果頁的表、圖、方法、程式、下載和測驗資訊都用計算時的結果
    for (x in c("status", "scores", "waves", "patterns", "table", "wright", "growth", "method")) output[[x]]
    code_of(output$code)
    r <- session$getReturned()()
    kit_test_dl_csv(output, session, "dl_table")
    expect_equal(c(n$kitsui_simple_score, n$kitsui_simple_score_quick, n$kitsui_simple_score_slow,
                   n$kits_marginal_rel), c(1, 1, 1, 4))
    expect_identical(full(), res())
    expect_null(output$reliability_note)
    # 排除 emo6（只有 G4 有）：畫面上馬上要的（能力值、狀態、圖）只重算能力值，不帶信度
    session$setInputs(score_mode = "exclude", exclude = "emo6")
    expect_null(scored()$reliability)
    expect_null(scored()$table)
    expect_equal(scored()$exclude, "emo6")
    expect_match(output$reliability_note$html, "排除 emo6 之後的信度在「測驗資訊」分頁")
    # 分數對照表、方法與測驗資訊才要信度（瀏覽器裡是打開時才算；testServer 每次都算全部的 output）。
    # G1–G3 沒有變，用計算時的；只算 G4
    output$table
    expect_equal(c(n$kitsui_simple_score_quick, n$kitsui_simple_score_slow, n$kits_marginal_rel), c(2, 2, 5))
    ex <- full()
    direct <- kitsui_simple_score(res()$prep, res(), "emo6")
    for (k in c("scores", "table", "patterns", "waves", "reliability", "exclude", "n_unscored")) {
      expect_equal(ex[[k]], direct[[k]], info = k)
    }
    # 換回全部的題：用計算時的結果，不再算
    session$setInputs(score_mode = "all")
    output$table
    expect_identical(full(), res())
    # 3 = 上面直接呼叫的那一次 kitsui_simple_score()
    expect_equal(c(n$kitsui_simple_score_quick, n$kitsui_simple_score_slow), c(3, 3))
  })
})

test_that("名詞小辭典每個名詞只在一頁；簡易模式有 Mplus 語法；ability_rel、error_var 到小數第四位", {
  g <- kitsui_simple_glossary()
  expect_setequal(unique(g$page), c("simple", "testinfo"))
  expect_false(any(duplicated(g$term)))
  expect_false(any(grepl("^誤差變異數（error_var）$", g$term)))
  expect_true(all(grepl("reliability of the WLE|single-indicator|latent growth", g$term[g$page == "testinfo"]) |
                    g$page[g$page == "testinfo"] == "testinfo"))
  s <- as.character(simple_glossary_ui("simple"))
  ti <- as.character(simple_glossary_ui("testinfo"))
  expect_match(s, "partial credit model")
  expect_no_match(s, "reliability of the WLE")
  expect_match(ti, "reliability of the WLE")
  expect_no_match(ti, "partial credit model")
  # 判斷依據只留跨波穩定性的規則與限制
  b <- as.character(simple_basis_ui())
  expect_match(b, "限制")
  expect_no_match(b, "信度、地板與天花板")
  m <- kitsui_simple_growth_mplus(1:4)
  expect_match(m, "i s | T1@0 T2@1 T3@2 T4@3;", fixed = TRUE)
  expect_no_match(m, "D1")
  expect_match(m, 'modelout = "growth.inp"', fixed = TRUE)
  m4 <- kitsui_simple_growth_mplus(1:4, c(ability_t4 = "G4 滿分 20.2%"))
  expect_match(m4, "例如排除 T4（ability_t4）：刪掉 MODEL 裡的 T4@3", fixed = TRUE)
  expect_match(m4, 'usevariables 裡的 "T4"', fixed = TRUE)
  expect_true(all(nchar(strsplit(m4, "\n")[[1]], type = "width") <= 70))
  expect_match(m, "和 growth.R 相同", fixed = TRUE)
  expect_match(m, "scores[[\"ability_t4\"]]", fixed = TRUE)
  d <- testinfo_display(data.frame(wave = "G1", n_items = 5, n = 4, floor = 0, ceiling = .1, ability_rel = .61953,
                                   error_var = NA_real_, var_wle = 1.30213, alpha = .6, omega = .6, separation = .5, time = 1))
  expect_equal(d$ability_rel, structure("0.6195", kit_right = TRUE))
  expect_true(is.na(d$error_var))
  expect_equal(kit_table_align(d), "lrrllrrrrrr")
})

test_that("Mplus 的說明寫 T1，和語法一樣", {
  expect_match(as.character(mplus_detail_ui("x", "growth.R", "growth_mplus.R", short = "T1")), "換成 T1 這樣的短名", fixed = TRUE)
})

test_that("si.R 是只留截距的 ALT 加 SI：不建議的波次不做 SI；波數少時照舊；Mplus 版相同的模式", {
  set.seed(2)
  n <- 400
  trait <- rnorm(n, 0, sqrt(.3))
  f <- matrix(0, n, 4)
  f[, 1] <- .5 * trait + rnorm(n)
  for (t in 2:4) f[, t] <- .4 * f[, t - 1] + trait + rnorm(n, 0, sqrt(.5))
  scores <- as.data.frame(f + matrix(rnorm(n * 4, 0, sqrt(.45)), n))
  names(scores) <- paste0("ability_t", 1:4)
  rl <- data.frame(time = 1:4, wave = paste0("G", 1:4), ability_rel = .7, var_wle = 1.5, error_var = rep(.45, 4),
                   n_items = 5, floor = 0, ceiling = c(.02, .03, .05, .25))
  avoid <- kitsui_simple_growth_avoid(rl)
  code <- kitsui_simple_si_code(rl, TRUE, avoid)
  for (s in c("ability_t2 ~~ 0.4500*ability_t2", "f4 ~~ 0*f4", "trait =~ 1*f2 + 1*f3 + 1*f4", "f4 ~ r*f3",
              "trait ~~ f1", "Bollen & Curran, 2004", "這裡不做 SI：誤差變異數由模式估計（ability_t4 ~~ ability_t4）", "論文裡要說明這一波沒有做信度校正")) {
    expect_match(code, s, fixed = TRUE)
  }
  expect_match(code, "ability_t4 ~~ ability_t4\n", fixed = TRUE)
  expect_no_match(code, "例如排除")
  expect_true(all(nchar(strsplit(code, "\n")[[1]], type = "width") <= 70))
  run <- function(text) {
    env <- new.env()
    env$scores <- scores
    w <- character()
    withCallingHandlers(
      capture.output(eval(parse(text = sub("scores <- readr::read_csv(\"scores.csv\")", "", text, fixed = TRUE)), env)),
      warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
    list(fit = env$fit_si, warnings = w)
  }
  out <- run(code)
  expect_true(lavaan::lavInspect(out$fit, "converged"))
  expect_length(out$warnings, 0)
  pe <- lavaan::parameterEstimates(out$fit)
  # 自我迴歸接近模擬的 .4；第 4 波的殘差和測量誤差合在一起估計，接近 .45 + .5
  expect_lt(abs(pe$est[pe$label == "r"][1] - .4), .15)
  expect_lt(abs(pe$est[pe$op == "~~" & pe$lhs == "ability_t4" & pe$rhs == "ability_t4"] - .95), .2)
  expect_equal(lavaan::fitMeasures(out$fit, "df")[[1]], 5)
  # 沒有不建議的波次：每一波都做 SI
  all_si <- kitsui_simple_si_code(rl)
  expect_match(all_si, "ability_t4 ~~ 0.4500*ability_t4", fixed = TRUE)
  expect_no_match(all_si, "\n  f4 ~~ 0*f4", fixed = TRUE)
  expect_true(lavaan::lavInspect(run(all_si)$fit, "converged"))
  # 三波、不建議的是中間那一波：另外估計會用掉唯一的 df（無法辨識）；
  # 刪掉含 f2 的行會連 trait 一起刪掉，所以不寫刪行的做法，改說要用兩波的模式
  three <- kitsui_simple_si_code(rl[1:3, ], TRUE, c(ability_t2 = "G2 滿分 20%"))
  expect_match(three, "f2 ~ f1，沒有 trait", fixed = TRUE)
  expect_no_match(three, "例如排除", fixed = TRUE)
  expect_match(three, "只有三波時，只有最後一波可以這樣改", fixed = TRUE)
  expect_no_match(kitsui_simple_si_mplus(rl[1:3, ], c(ability_t2 = "x")), "例如排除", fixed = TRUE)
  # 三波、最後一波已經自由估計：不能再改別的波次
  three_last <- kitsui_simple_si_code(rl[1:3, ], TRUE, c(ability_t3 = "x"))
  expect_match(three_last, "不能再把別的波次改成自由估計", fixed = TRUE)
  expect_no_match(three_last, "是最後一波時", fixed = TRUE)
  # 不校正的比較模式：第一波沒來的人也留著
  expect_match(three, "fixed.x = FALSE", fixed = TRUE)
  expect_match(three, "ability_t2 ~~ 0.4500*ability_t2", fixed = TRUE)
  expect_equal(nrow(kitsui_si_free_rows(transform(rl[1:3, ], ceiling = c(0, .2, 0)))), 0)
  # 兩波：前一波預測後一波，沒有 trait
  two <- kitsui_simple_si_code(rl[1:2, ])
  expect_match(two, "f2 ~ f1", fixed = TRUE)
  expect_no_match(two, "trait")
  m <- kitsui_simple_si_mplus(rl, avoid)
  for (s in c("trait BY f2@1 f3@1 f4@1;", "f2 ON f1 (r);", "    T4;", "f4@0;", "T3@0.4500;", "[trait];",
              "trait WITH f1;", "T4 不做 SI（只寫 T4; 和 f4@0;），原因見 si.R")) {
    expect_match(m, s, fixed = TRUE)
  }
  expect_true(all(nchar(strsplit(m, "\n")[[1]], type = "width") <= 70))
  expect_match(kitsui_simple_si_mplus(rl[1:2, ]), "f2 ON f1;", fixed = TRUE)
  expect_null(kitsui_simple_si_mplus(rl[1, ]))
  html <- as.character(si_model_ui(rl))
  expect_match(html, "G4 不做 SI，原因見 si.R", fixed = TRUE)
  expect_match(html, "si_mplus.R", fixed = TRUE)
  expect_match(html, "和 si.R 相同的模式", fixed = TRUE)
  expect_match(as.character(si_model_ui(rl[1:2, ])), "si.R 是潛在自我迴歸模式", fixed = TRUE)
  meth <- kitsui_simple_si_method(rl)
  expect_match(meth$zh, "G4 滿分 25%，這一波不做校正，測量誤差變異數由模式估計（最後一波的殘差和測量誤差分不開，合在一起估計）。", fixed = TRUE)
  expect_match(meth$en, "For G4 (25% at the maximum score), the correction was not applied", fixed = TRUE)
  expect_no_match(kitsui_simple_si_method()$zh, "不做校正")
  expect_true(any(grepl("^Bollen, K. A., & Curran, P. J. \\(2004\\)", meth$refs)))
})

test_that("第四輪：si.R 有不建議的波次、CSV 到小數第四位、信度和 .70 比、SI 選檔表", {
  rl <- data.frame(time = 1:4, wave = paste0("G", 1:4), ability_rel = c(.53, .6, .62, .66), var_wle = 1.3,
                   error_var = c(.6, .5, .5, .45), n_items = 5, floor = 0, ceiling = c(.02, .03, .05, .25))
  si <- kitsui_simple_si_code(rl, TRUE, kitsui_simple_growth_avoid(rl))
  expect_match(si, "（原因見「測驗資訊」分頁）：ability_t4", fixed = TRUE)
  expect_match(si, "這裡不做 SI：誤差變異數由模式估計（ability_t4 ~~ ability_t4）", fixed = TRUE)
  expect_no_match(si, "排除中間的波次")
  expect_match(si, "some estimated lv variances are negative", fixed = TRUE)
  expect_no_match(si, "是最後一波時，再加一行")
  expect_match(si, "r 和適配都和固定時相同", fixed = TRUE)
  expect_match(si, "接近 0 但不是負的，不用改", fixed = TRUE)
  expect_match(si, "適配看 CFI、RMSEA", fixed = TRUE)
  expect_match(kitsui_simple_si_code(rl), "是最後一波時，再加一行 f4 ~~ 0*f4", fixed = TRUE)
  expect_match(simple_basis_ui_text <- paste(kitsui_simple_basis()$rule, collapse = " "), "時在測驗資訊分頁提醒", fixed = TRUE)
  expect_true(all(nchar(strsplit(si, "\n")[[1]], type = "width") <= 70))
  expect_equal(testinfo_csv(data.frame(ceiling = 0.027512345, n = 4L))$ceiling, 0.0275)
  html <- as.character(simple_reliability_ui(list(reliability = rl)))
  expect_match(html, "估計能力值的信度 .53 到 .66，都低於常用的 .70", fixed = TRUE)
  expect_match(as.character(si_choice_ui()), "si_mplus.R", fixed = TRUE)
  expect_match(paste(kitsui_simple_si_method()$zh), "以能力值當預測變項時", fixed = TRUE)
  expect_no_match(paste(kitsui_simple_si_method()$zh, kitsui_simple_si_method()$en), "題庫|item bank")
  expect_true(any(grepl("Nunnally & Bernstein, 1994", kitsui_simple_glossary()$meaning, fixed = TRUE)))
})

test_that("欄很多的檔：題目不先勾；「勾開頭是這個的欄」一次勾好，「全部取消」清掉", {
  set.seed(1)
  d <- data.frame(id = sprintf("c%03d", 1:50), wave = rep(c("t1", "t2"), 25))
  for (i in 1:40) d[[paste0("emo", i)]] <- sample(0:3, 50, TRUE)
  for (i in 1:30) d[[paste0("dep", i)]] <- sample(0:3, 50, TRUE)
  path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(d, path)
  shiny::testServer(mod_simple_server, {
    session$setInputs(source = "upload", file = data.frame(name = "wide.csv", datapath = path))
    html <- output$cols_ui$html
    expect_match(html, "勾開頭是這個的欄", fixed = TRUE)
    expect_false(grepl("SPSS", html, fixed = TRUE))
    session$setInputs(id = "id", wave = "wave", items = character(), prefix = "dep")
    session$setInputs(pick_prefix = 1)
    session$setInputs(items = paste0("dep", 1:30))   # updateCheckboxGroupInput 不會自己改 testServer 的 input
    expect_length(input$items, 30)
    session$setInputs(pick_none = 1)
  })
  # 選的欄：開頭相同、像分數
  expect_equal(simple_prefix_cols(d, "dep", c("id", "wave")), paste0("dep", 1:30))
})

test_that("測驗資訊的說明不寫「模擬研究支持」，文獻清單每一筆在說明裡都有引用", {
  html <- as.character(testinfo_report_ui())
  expect_false(grepl("模擬研究", html, fixed = TRUE))
  expect_false(grepl("我們建議", html, fixed = TRUE))
  first <- sub(",.*", "", KITSUI_TESTINFO_REFS)
  for (a in first) expect_match(html, paste0(a, " et al."), fixed = TRUE)
  expect_equal(sum(gregexpr("<li>", html, fixed = TRUE)[[1]] > 0), 2 + length(KITSUI_TESTINFO_REFS) + 2)
})

test_that("換資料時清掉上一個檔的遺漏值代碼；SPSS 標成遺漏的代碼直接填進去", {
  skip_if_not_installed("haven")
  rec <- new.env(); rec$sent <- character(0)
  local_mocked_bindings(updateTextInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
    if (identical(inputId, "missing")) rec$sent <- c(rec$sent, value)
  }, .package = "shiny")
  set.seed(1)
  d <- data.frame(id = 1:40, emo1 = sample(0:3, 40, TRUE), emo2 = sample(0:3, 40, TRUE))
  d$emo1[1:2] <- 99
  d$emo1 <- haven::labelled(d$emo1, c("沒有" = 0, "拒答" = 99))
  sav_path <- tempfile(fileext = ".sav")
  haven::write_sav(d, sav_path)
  csv_path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(id = 1:40, emo1 = 0:1, emo2 = 1:0), csv_path, row.names = FALSE)
  shiny::testServer(mod_simple_server, {
    session$setInputs(source = "upload", file = data.frame(name = "a.sav", datapath = sav_path))
    expect_equal(utils::tail(rec$sent, 1), "99")
    expect_match(output$upload_info$html, "已經填進下面的「遺漏值代碼」", fixed = TRUE)
    session$setInputs(file = data.frame(name = "b.csv", datapath = csv_path))
    expect_equal(utils::tail(rec$sent, 1), "")
    session$setInputs(source = "demo")
    expect_equal(utils::tail(rec$sent, 1), "")
  })
})
