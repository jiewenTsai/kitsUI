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
    expect_equal(r$stability$flagged, "emo3")
    expect_equal(r$reliability$wave, paste0("G", 1:4))
    expect_match(output$check$html, "已經計算，結果在下面")
    expect_match(output$status$html, "emo3")
    html <- output$results$html
    for (s in c("名詞小辭典", "1 題目", "題目參數（difficulty", "共同題跨波穩定性",
                "2 每個人的能力值", "分數對照表（手算總分時查表）", "接下來：成長模式（lavaan／Mplus）",
                "判斷依據與文獻", "怎麼看", "-wright\"", "-growth\"",
                "分開估計（建議）", "計分時排除", "跑完看 summary()")) {
      expect_match(html, s, fixed = TRUE)
    }
    expect_match(output$coef, "difficulty")
    expect_match(html, "見「測驗資訊」分頁", fixed = TRUE)
    expect_match(html, "G4", fixed = TRUE)
    expect_s3_class(output$design_plot, "json")
    expect_match(output$design_plot, "Design")
    expect_match(output$wright, "Wright map")
    expect_match(output$growth, "median")
    expect_match(output$growth, "G4")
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
                      "code.R", "growth.R", "growth_mplus.R", "si.R", "si_starts.R", "si_starts_mplus.R", "emo_demo.csv", "README.txt"))
    # 下載的 si.R 和畫面上的一樣，有不建議的波次
    zdir <- tempfile()
    zip::unzip(zipfile, exdir = zdir)
    expect_true(any(grepl("ability_t4", grep("^#", readLines(file.path(zdir, "si.R"), encoding = "UTF-8"), value = TRUE))))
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
    # 分開估計 emo3（建議的波次 G4），重新計算：之後沒有題標注意
    session$setInputs(split_items = "emo3", split_w_1 = "G4", split_run = 1)
    r <- session$getReturned()()
    expect_length(r$stability$flagged, 0)
    expect_true("emo3_G4" %in% r$prep$items)
    expect_match(output$results$html, "已經分開估計")
    expect_match(output$method$html, "emo3_G4")
    expect_match(output$results$html, "取消分開估計")
    # 取消分開估計：回到原來的結果，emo3 又標注意
    session$setInputs(split_reset = 1)
    r <- session$getReturned()()
    expect_length(r$prep$split, 0)
    expect_equal(r$stability$flagged, "emo3")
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
    for (s in c("測驗資訊", "地板或天花板超過 15%", "G4 滿分 25%", "單指標信度校正（SI）",
                "ability_t4 ~~", "f4 ~ f3", "SI 的方法段落範本",
                "ability_t1 是 G1、ability_t2 是 G2", "照你要做的分析選語法檔", "y ~ trait", "STARTS",
                "縱貫分析：", "G1、G2、G3 可以放進成長模式；G4 不建議（原因見下面的【要處理】）", "【要處理】", "名詞小辭典",
                "論文要報的信度", "這不代表測驗壞掉", "TLI 大於 1 是正常的")) {
      expect_match(html, s, fixed = TRUE)
    }
    expect_false(grepl("橘色", html, fixed = TRUE))
    # bechger 在 alpha 前面
    expect_lt(regexpr("bechger", output$table), regexpr("alpha", output$table))
    for (s in c("n_items", "floor", "ceiling", "alpha", "omega", "separation", "bechger", "error_var", "25%")) {
      expect_match(output$table, s, fixed = TRUE)
    }
    d <- kit_test_dl_csv(output, session, "dl_testinfo")
    expect_equal(nrow(d), 4)
    expect_true(all(c("bechger", "error_var", "var_wle", "latent_sd") %in% names(d)))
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
    expect_equal(dplyr::select(ex$validity, -"n_parallel"), dplyr::select(direct$validity, -"n_parallel"))
    # 換回全部的題：用計算時的結果，不再算
    session$setInputs(score_mode = "all")
    output$table
    expect_identical(full(), res())
    # 3 = 上面直接呼叫的那一次 kitsui_simple_score()
    expect_equal(c(n$kitsui_simple_score_quick, n$kitsui_simple_score_slow), c(3, 3))
  })
})

test_that("名詞小辭典每個名詞只在一頁；簡易模式有 Mplus 語法；bechger、error_var 到小數第四位", {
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
  m4 <- kitsui_simple_growth_mplus(1:4, c(ability_t4 = "G4 滿分 25%"))
  expect_match(m4, "例如排除 T4（ability_t4）：刪掉 MODEL 裡的 T4@3", fixed = TRUE)
  expect_match(m4, 'usevariables 裡的 "T4"', fixed = TRUE)
  expect_true(all(nchar(strsplit(m4, "\n")[[1]], type = "width") <= 70))
  expect_match(m, "和 growth.R 相同", fixed = TRUE)
  expect_match(m, "scores[[\"ability_t4\"]]", fixed = TRUE)
  d <- testinfo_display(data.frame(wave = "G1", n_items = 5, n = 4, floor = 0, ceiling = .1, bechger = .61953,
                                   error_var = NA_real_, var_wle = 1.30213, alpha = .6, omega = .6, separation = .5, time = 1))
  expect_equal(d$bechger, structure("0.6195", kit_right = TRUE))
  expect_true(is.na(d$error_var))
  expect_equal(kit_table_align(d), "lrrllrrrrrr")
})

test_that("Mplus 的說明寫 T1，和語法一樣", {
  expect_match(as.character(mplus_detail_ui("x", "growth.R", "growth_mplus.R", short = "T1")), "換成 T1 這樣的短名", fixed = TRUE)
})

test_that("SI 放進 STARTS：自我迴歸不被測量誤差低估；照註解排除一波還跑得動；Mplus 版相同的模式", {
  set.seed(2)
  n <- 400
  trait <- rnorm(n)
  w <- matrix(0, n, 4)
  w[, 1] <- rnorm(n)
  for (t in 2:4) w[, t] <- .4 * w[, t - 1] + rnorm(n, 0, .8)
  scores <- as.data.frame(trait + w + matrix(rnorm(n * 4, 0, sqrt(.45)), n))
  names(scores) <- paste0("ability_t", 1:4)
  rl <- data.frame(time = 1:4, wave = paste0("G", 1:4), error_var = rep(.45, 4), n_items = 5, floor = 0,
                   ceiling = c(.02, .03, .05, .25))
  code <- kitsui_simple_si_starts_code(rl, kitsui_simple_growth_avoid(rl))
  expect_match(code, "ar2 ~ ar1", fixed = TRUE)
  expect_match(code, "ability_t2 ~~ 0.4500*ability_t2", fixed = TRUE)
  expect_match(code, "trait ~~ 0*ar1", fixed = TRUE)
  expect_match(code, "Kenny & Zautra, 2001", fixed = TRUE)
  expect_match(code, "例如排除 ability_t4：刪掉以 ar4 或 ability_t4 開頭的行", fixed = TRUE)
  expect_true(all(nchar(strsplit(code, "\n")[[1]], type = "width") <= 70))
  run <- function(text) {
    env <- new.env()
    env$scores <- scores
    eval(parse(text = sub("scores <- readr::read_csv(\"scores.csv\")", "", text, fixed = TRUE)), env)
    env$fit_starts
  }
  ar_est <- \(f) { p <- lavaan::parameterEstimates(f); p$est[p$op == "~"] }
  fit <- run(code)
  expect_true(lavaan::lavInspect(fit, "converged"))
  raw_fit <- lavaan::sem(paste(sub("(?s).*model_starts <- \"(.*?)\".*", "\\1", code, perl = TRUE) |>
                                 gsub(pattern = "\n  ability_t[0-9] ~~ [0-9.]+\\*ability_t[0-9]", replacement = "") |>
                                 paste("\n ability_t1 ~~ 0*ability_t1; ability_t2 ~~ 0*ability_t2",
                                       "\n ability_t3 ~~ 0*ability_t3; ability_t4 ~~ 0*ability_t4")),
                         data = scores, missing = "fiml")
  # SI 的自我迴歸比不校正的大，也比較接近模擬的 .4
  expect_true(all(ar_est(fit) > ar_est(raw_fit)))
  expect_lt(abs(mean(ar_est(fit)) - .4), abs(mean(ar_est(raw_fit)) - .4))
  # 照註解排除第 4 波：刪掉以 ar4 或 ability_t4 開頭的行，再刪掉 trait =~ 裡的 1*ability_t4
  lines <- strsplit(code, "\n")[[1]]
  drop <- grepl("^\\s*(ar4|ability_t4)\\b", lines)
  expect_equal(sum(drop), 3)
  cut <- gsub(" \\+ 1\\*ability_t4", "", lines[!drop])
  fit4 <- run(paste(cut, collapse = "\n"))
  expect_true(lavaan::lavInspect(fit4, "converged"))
  expect_false("ability_t4" %in% lavaan::lavNames(fit4))
  m <- kitsui_simple_si_starts_mplus(rl, kitsui_simple_growth_avoid(rl))
  expect_match(m, "trait BY T1@1 T2@1 T3@1 T4@1;", fixed = TRUE)
  expect_match(m, "ar2 BY T2@1;", fixed = TRUE)
  expect_match(m, "T3@0.4500;", fixed = TRUE)
  expect_match(m, "ar3 ON ar2;", fixed = TRUE)
  expect_match(m, "trait WITH ar1@0;", fixed = TRUE)
  expect_match(m, "trait BY 裡的 T4@1", fixed = TRUE)
  expect_true(all(nchar(strsplit(m, "\n")[[1]], type = "width") <= 70))
  expect_null(kitsui_simple_si_starts_code(rl[1:2, ]))
  html <- as.character(si_starts_ui(rl))
  expect_match(html, "si_starts.R", fixed = TRUE)
  expect_match(html, "si_starts_mplus.R", fixed = TRUE)
  expect_match(html, "和 si_starts.R 相同的模式。Mplus 怎麼執行，見簡易模式的 growth_mplus.R", fixed = TRUE)
  expect_no_match(html, "Intercepts")
})

test_that("第四輪：si.R 有不建議的波次、CSV 到小數第四位、信度和 .70 比、SI 選檔表", {
  rl <- data.frame(time = 1:4, wave = paste0("G", 1:4), bechger = c(.53, .6, .62, .66), var_wle = 1.3,
                   error_var = c(.6, .5, .5, .45), n_items = 5, floor = 0, ceiling = c(.02, .03, .05, .25))
  si <- kitsui_simple_si_code(rl, TRUE, kitsui_simple_growth_avoid(rl))
  expect_match(si, "（原因見「測驗資訊」分頁）：ability_t4", fixed = TRUE)
  expect_match(si, "例如排除 ability_t4：刪掉含 ability_t4 或 f4 的每一行。", fixed = TRUE)
  expect_no_match(si, "排除中間的波次")
  expect_match(si, "some estimated lv variances are negative", fixed = TRUE)
  expect_match(simple_basis_ui_text <- paste(kitsui_simple_basis()$rule, collapse = " "), "時在測驗資訊分頁提醒", fixed = TRUE)
  expect_true(all(nchar(strsplit(si, "\n")[[1]], type = "width") <= 70))
  expect_equal(testinfo_csv(data.frame(ceiling = 0.027512345, n = 4L))$ceiling, 0.0275)
  html <- as.character(simple_reliability_ui(list(reliability = rl)))
  expect_match(html, "Bechger 信度 .53 到 .66，都低於常用的 .70", fixed = TRUE)
  expect_match(as.character(si_choice_ui()), "si_starts.R", fixed = TRUE)
  expect_match(paste(kitsui_simple_si_method()$zh), "以能力值當預測變項時", fixed = TRUE)
  expect_no_match(paste(kitsui_simple_si_method()$zh, kitsui_simple_si_method()$en), "題庫|item bank")
  expect_true(any(grepl("Nunnally & Bernstein, 1994", kitsui_simple_glossary()$meaning, fixed = TRUE)))
})
