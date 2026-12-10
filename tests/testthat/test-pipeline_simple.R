# 簡易模式的計算：寬格式 -> 一次校準、適配、跨波穩定性、能力值、分數對照表

demo_prep <- function(...) {
  kitsui_simple_prepare(kitsui_simple_demo(), "id", "wave", paste0("emo", 1:6), ...)
}

test_that("示範資料：猜對欄位，四個波次一次校準，emo3 在 G4 標注意", {
  d <- kitsui_simple_demo()
  expect_identical(kitsui_simple_demo(), d)
  g <- kitsui_simple_guess(d)
  expect_equal(g$id, "id")
  expect_equal(g$wave, "wave")
  expect_equal(g$items, paste0("emo", 1:6))
  prep <- kitsui_simple_prepare(d, g$id, g$wave, g$items)
  expect_length(prep$problems, 0)
  expect_equal(dim(prep$X), c(1600L, 6L))
  expect_equal(prep$common, paste0("emo", 1:3))
  expect_length(prep$warnings, 0)
  design <- kitsui_simple_design(prep)
  expect_equal(design$wave, paste0("G", 1:4))
  expect_equal(design$emo6, c(0, 0, 0, 400))
  res <- kitsui_simple_run(prep)
  expect_equal(nrow(res$coef), 12)
  expect_true("emo3" %in% res$stability$flagged)
  expect_setequal(res$stability$items$item_id, paste0("emo", 1:5))
  expect_equal(nrow(res$scores), 1600)
  expect_equal(res$scores$time, match(res$scores$wave, paste0("G", 1:4)))
  expect_equal(res$waves$wave, paste0("G", 1:4))
  expect_equal(res$patterns$n_items, c(5, 4))
  expect_match(kitsui_simple_stability_text(res$stability), "^注意：.*emo3")
  expect_equal(kitsui_simple_split_suggest(res$stability, "emo3"), paste0("G", 1:4))
  # 全放寬模式：只要任一對標「注意」，建議分開該題有出現的所有波次
  st <- list(waves = paste0("G", 1:4),
             steps = data.frame(item_id = "x", group_1 = c("G1", "G2", "G1"), group_2 = c("G2", "G3", "G3"),
                                flag = c(FALSE, TRUE, FALSE)))
  expect_equal(kitsui_simple_split_suggest(st, "x"), paste0("G", 1:3))
  # 即使兩對沒有共同波次，全放寬仍回傳該題所有波次
  st$steps$flag <- c(TRUE, FALSE, FALSE)
  st$steps <- rbind(st$steps, data.frame(item_id = "x", group_1 = "G3", group_2 = "G4", flag = TRUE))
  expect_equal(kitsui_simple_split_suggest(st, "x"), paste0("G", 1:4))
  # 沒有任何一對標「注意」時不建議
  st$steps$flag <- FALSE
  expect_equal(kitsui_simple_split_suggest(st, "x"), character())
  expect_equal(kitsui_simple_status(res)$state, "warning")
})

test_that("純化標準：0.64 logit 而且 |z| >= 1.96；差異大但不顯著時註明資料不足", {
  expect_equal(kitsui_simple_flag(c(0.64, 0.63, 0.9, -0.7), c(1.96, 3, 1.95, -2)),
               c(TRUE, FALSE, FALSE, TRUE))
  res <- kitsui_simple_run(demo_prep())
  items <- res$stability$items
  # 差異大但不顯著：「無法判斷」，不是「通過」
  expect_false(any(items$status == "通過" & items$max_abs_diff >= 0.64))
  weak <- dplyr::filter(items, status == "無法判斷")
  if (nrow(weak) > 0) {
    expect_true(all(weak$max_abs_diff >= 0.64))
    expect_true(all(grepl("資料不足以判斷", weak$note)))
    expect_match(kitsui_simple_stability_text(res$stability), "標「無法判斷」")
  }
  expect_false("無法判斷" %in% res$stability$flagged)
  expect_true("se_at_max" %in% names(items))
  expect_true(all(is.finite(items$se_at_max) & items$se_at_max > 0))
  # 題目層級 SE 採標準獨立誤差傳遞：sqrt(sum(se^2)) / n_steps
  ip1 <- res$stability$item_pairs[1L, ]
  st1 <- dplyr::filter(res$stability$steps, item_id == ip1$item_id, group_1 == ip1$group_1, group_2 == ip1$group_2)
  expect_equal(ip1$se, sqrt(sum(st1$se^2)) / nrow(st1), tolerance = 1e-12)
  p <- simple_stability_plot(res$stability)
  expect_s3_class(p, "ggplot")
  layer_classes <- vapply(p$layers, function(l) class(l$geom)[1L], character(1))
  expect_true("GeomErrorbar" %in% layer_classes)
  expect_match(p$labels$x, "1\\.96 SE")
})

test_that("分開估計（全放寬）：emo3 各波獨立估計，之後沒有題標注意；方法描述與程式跟著換", {
  prep <- demo_prep()
  res <- kitsui_simple_run(prep, split = "emo3")
  expect_true(all(paste0("emo3_G", 1:4) %in% colnames(res$prep$X)))
  expect_false("emo3" %in% colnames(res$prep$X))
  expect_equal(res$prep$common, c("emo1", "emo2"))
  expect_length(res$stability$flagged, 0)
  expect_match(kitsui_simple_split_text(res$prep), "emo3 在各波次（G1、G2、G3、G4）獨立估計")
  m <- kitsui_simple_method(res)
  zh <- paste(m$zh, collapse = "\n")
  en <- paste(m$en, collapse = "\n")
  expect_match(zh, "emo3 跨波不穩定，因此在各波次（G1、G2、G3、G4）獨立估計")
  expect_match(zh, "同時校準 9 題")
  expect_match(zh, "分開估計後，所有共同題都穩定。")
  expect_match(en, "estimated separately in each wave \\(emo3_G1, emo3_G2, emo3_G3, and emo3_G4\\)")
  expect_true(any(grepl("共同題.*只有 2 題", res$prep$warnings)))
  # 排除 emo3 時，分出來的各波題目都一起排除
  ex <- kitsui_simple_score(res$prep, res, "emo3")
  expect_setequal(ex$exclude, paste0("emo3_G", 1:4))
  code <- kitsui_simple_code(res, NULL, "id", "wave")
  expect_true(all(nchar(strsplit(code, "\n")[[1]], type = "width") <= 70))
  dir <- withr::local_tempdir()
  readr::write_csv(kitsui_simple_demo(), file.path(dir, "emo_demo.csv"))
  env <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(eval(parse(text = code), envir = env)))
  expect_equal(coef(env$item)$beta, res$coef$beta)
  expect_equal(env$scores$theta, res$scores$theta)
  # 某波次沒有人得 0 分時，全放寬自動重歸 0 起點，CML 仍順利估計且程式可重現
  d2 <- kitsui_simple_demo()
  d2$emo3[d2$wave == "G4" & d2$emo3 == 0] <- 1L
  prep2 <- kitsui_simple_prepare(d2, "id", "wave", paste0("emo", 1:6))
  res2 <- kitsui_simple_run(prep2, split = "emo3")
  expect_equal(res2$prep$split_meta$emo3$shifted_waves, "G4")
  expect_match(kitsui_simple_split_text(res2$prep), "G4 無 0 分已自動重歸 0")
  code2 <- kitsui_simple_code(res2, "d2.csv", "id", "wave")
  expect_true(all(nchar(strsplit(code2, "\n")[[1]], type = "width") <= 70))
  readr::write_csv(d2, file.path(dir, "d2.csv"))
  env2 <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(eval(parse(text = code2), envir = env2)))
  expect_equal(coef(env2$item)$beta, res2$coef$beta)
  expect_equal(env2$scores$theta, res2$scores$theta)
  # 相容性：仍支援指定單一波次分開估計
  res_sub <- kitsui_simple_run(prep, split = list(emo3 = "G4"))
  expect_true("emo3_G4" %in% colnames(res_sub$prep$X))
  expect_equal(sum(!is.na(res_sub$prep$X[res_sub$prep$persons$wave == "G4", "emo3"])), 0)
  expect_length(res_sub$stability$flagged, 0)

  # 自動逐步純化（auto）：1 輪自動收斂並回報前後 WLE 相關敏感性檢驗，且即時進度回呼依序觸發
  events <- character()
  res_auto <- kitsui_simple_auto_split(prep, on_progress = \(info) {
    events <<- c(events, info$stage)
  })
  expect_equal(res_auto$auto_split$stop_reason, "converged")
  expect_equal(res_auto$auto_split$rounds, 1L)
  expect_equal(res_auto$auto_split$history$item_id, "emo3")
  expect_length(res_auto$stability$flagged, 0)
  expect_true(res_auto$auto_split$min_r > 0.99)
  expect_equal(events, c("start", "fitting", "round_done", "sensitivity", "done"))
  # 僅剩 2 題共同題（emo1, emo3）且有明顯漂移時：再放寬會少於 2 題共同題，自動偵測錨題底線並停止
  d_lim <- kitsui_simple_demo()
  d_lim$emo3[d_lim$wave == "G4"] <- pmax(0L, d_lim$emo3[d_lim$wave == "G4"] - 1L)
  prep_min <- kitsui_simple_prepare(d_lim, "id", "wave", c("emo1", "emo3", "emo4", "emo5", "emo6"))
  res_lim <- kitsui_simple_auto_split(prep_min)
  expect_equal(res_lim$auto_split$stop_reason, "anchor_limit")
  expect_equal(res_lim$auto_split$rounds, 0L)
})

test_that("1-4 分量表、遺漏碼 9、總分欄：猜欄位、找出遺漏碼、說明用原始分數", {
  set.seed(3)
  n <- 300
  d <- tibble::tibble(學號 = sprintf("s%03d", 1:n), 年級 = rep(c("一年級", "二年級", "三年級"), 100),
                      性別 = sample(c("男", "女"), n, TRUE),
                      情緒1 = sample(1:4, n, TRUE), 情緒2 = sample(1:4, n, TRUE),
                      情緒3 = sample(2:4, n, TRUE), 總分 = 0)
  d$情緒1[1:5] <- 9
  d$總分 <- d$情緒1 + d$情緒2 + d$情緒3
  g <- kitsui_simple_guess(d)
  expect_equal(g$id, "學號")
  expect_equal(g$wave, "年級")
  expect_equal(g$items, c("情緒1", "情緒2", "情緒3"))
  p <- kitsui_simple_prepare(d, g$id, g$wave, g$items)
  expect_match(p$problems, "「情緒1」有 5 格是 9.*1–4 分.*遺漏值代碼")
  p <- kitsui_simple_prepare(d, g$id, g$wave, g$items, missing = "9")
  expect_length(p$problems, 0)
  expect_equal(p$n_coded, 5)
  expect_equal(p$shift, 1)
  expect_match(p$notes[1], "遺漏值代碼 9：共 5 格")
  expect_match(p$notes[2], "減 1")
  expect_equal(p$items, c("情緒1", "情緒2"))
  expect_match(p$warnings[1], "情緒3 沒有人得最低分 1 分（出現的分數：2、3、4）")
  # 中文的波次照一、二、三排
  expect_equal(p$waves, c("一年級", "二年級", "三年級"))
  # Shiny 傳來的欄名沒有標 UTF-8 時也能算（kits 只收 UTF-8）
  items <- g$items
  Encoding(items) <- "unknown"
  p2 <- kitsui_simple_prepare(d, g$id, g$wave, items, missing = "9")
  expect_no_error(kitsui_simple_run(p2))
  code <- kitsui_simple_code(kitsui_simple_run(p), "my.csv", "學號", "年級", "BIG5")
  expect_match(code, "paste(學號, 年級", fixed = TRUE)
  expect_match(code, 'encoding = "CP950"')
  expect_match(code, "X\\[X %in% 9\\] <- NA")
})

test_that("波次的順序：數字、G1…、一年級…；可以自己給", {
  expect_equal(kitsui_simple_wave_order(c("G10", "G2", "G1")), c("G1", "G2", "G10"))
  expect_equal(kitsui_simple_wave_order(c("四年級", "一年級", "十年級")),
               c("一年級", "四年級", "十年級"))
  expect_equal(kitsui_simple_wave_order(c("b", "a")), c("a", "b"))
  p <- demo_prep(wave_order = paste0("G", 4:1))
  expect_equal(p$waves, paste0("G", 4:1))
  expect_equal(p$persons$time[p$persons$wave == "G4"][1], 1)
})

test_that("停下來的問題與提醒：重複、文字、小數、負數、選錯欄、題目少", {
  d <- tibble::tibble(id = c("a", "a", "b"), wave = c(1, 1, 1), x = c(0, 1, 2), y = c(0, 0.5, 1),
                      z = c("x", "1", "2"), w = c(-9, 1, 0))
  p <- kitsui_simple_prepare(d, "id", "wave", c("x", "y", "z", "w"))
  expect_true(any(grepl("同一個 id 在同一個波次有兩列以上：1 個", p$problems)))
  expect_true(any(grepl("「y」有小數", p$problems)))
  expect_true(any(grepl("「z」有不是數字的值（例如「x」）", p$problems)))
  expect_true(any(grepl("「w」有負數（-9）.*遺漏值代碼」填 -9", p$problems)))
  expect_match(kitsui_simple_prepare(d, "id", "", "x")$problems, "至少勾 2 題")
  expect_match(kitsui_simple_prepare(d, "id", "id", c("x", "y"))$problems, "同一欄")
  expect_match(kitsui_simple_prepare(d, "id", "", c("x", "y"), missing = "九")$problems,
               "只能填數字")
  # id 和波次選反：波次比人還多
  demo <- kitsui_simple_demo()
  p <- kitsui_simple_prepare(demo, "wave", "id", paste0("emo", 1:6))
  expect_match(p$problems, "不像波次")
  # 只有兩題：能力值不準
  p <- kitsui_simple_prepare(demo, "id", "wave", c("emo1", "emo2"))
  expect_true(any(grepl("只作答了 2 題", p$warnings)))
  expect_true(any(grepl("共同題.*只有 2 題", p$warnings)))
})

test_that("產生的 R 程式能跑，結果和 app 相同；每行不超過 70 欄", {
  prep <- demo_prep()
  res <- kitsui_simple_run(prep)
  code <- kitsui_simple_code(res, NULL, "id", "wave")
  lines <- strsplit(code, "\n")[[1]]
  expect_true(all(nchar(lines, type = "width") <= 70))
  dir <- withr::local_tempdir()
  readr::write_csv(kitsui_simple_demo(), file.path(dir, "emo_demo.csv"))
  env <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(eval(parse(text = code), envir = env)))
  expect_equal(coef(env$item)$beta, res$coef$beta)
  expect_equal(env$scores$theta, res$scores$theta)
  # 分數對照表：程式一次算所有組合，用 pattern_id、原始分數對回 app 的表
  expect_false(grepl("library(purrr)", code, fixed = TRUE))
  expect_equal(sum(grepl('as.data.frame(what = "raw_table", design = design)', lines, fixed = TRUE)), 1)
  # 使用者裝的 kits 1.0 只有匯出的函數；圖用 autoplot()
  calls <- unique(unlist(regmatches(lines, gregexpr("kits_[a-z_]+(?=\\()", lines, perl = TRUE))))
  expect_true(all(calls %in% getNamespaceExports("kits")),
              info = paste(setdiff(calls, getNamespaceExports("kits")), collapse = ", "))
  expect_false(any(grepl("^plot\\(|\\|> plot\\(", lines)))
  key <- c("pattern_id", "raw")
  got <- as.data.frame(env$score_table)[c(key, "theta", "se")] |> dplyr::arrange(.data$pattern_id, .data$raw)
  want <- res$table[c(key, "theta", "se")] |> dplyr::arrange(.data$pattern_id, .data$raw)
  expect_equal(got, as.data.frame(want), tolerance = 1e-10, ignore_attr = TRUE)
  wide <- kitsui_simple_wide(res$scores)
  expect_equal(nrow(wide), 400)
  expect_named(wide, c("id", paste0("ability_t", 1:4), paste0("ability_se_t", 1:4)))
  code_wide <- env$scores_wide[match(wide$id, env$scores_wide$id), ]
  expect_equal(code_wide$ability_t4, wide$ability_t4)
  expect_equal(code_wide$ability_se_t1, wide$ability_se_t1)
  flagged <- env$dif$steps |>
    dplyr::summarise(diff = mean(diff), se = mean(se), z = diff / se, .by = c(item_id, group_1, group_2)) |>
    dplyr::filter(abs(diff) >= 0.64, abs(z) >= 1.96)
  expect_setequal(unique(flagged$item_id), res$stability$flagged)
})

test_that("方法描述有設計、數字、版本與文獻；文獻清單都有 DOI 或出處", {
  res <- kitsui_simple_run(demo_prep())
  m <- kitsui_simple_method(res)
  # 一段一個重點：模式與設計、估計、適配、跨波穩定性
  expect_length(m$zh, 4)
  expect_length(m$en, 4)
  zh <- paste(m$zh, collapse = "\n")
  en <- paste(m$en, collapse = "\n")
  expect_match(zh, "同時校準 6 題在四個波次")
  expect_match(zh, "各題的得分是 0 到 2 分。")
  expect_match(zh, "各波次能力值的信度（reliability of the WLE; Bechger et al., 2003）在 .50 到 .67 之間")
  expect_match(zh, "G4 有 20.2% 的人滿分，超過 15%，能力值在那一端被壓扁，信度無法校正這個偏誤，結果應保守解讀。")
  expect_match(en, "20.2% of the persons in G4 had a perfect score, more than 15%")
  expect_match(zh, "本研究保留這一題")
  # 信度由模式算出，不是重測信度
  expect_match(zh, "不需要重測資料")
  expect_match(en, "no retest data needed")
  expect_false(grepl("重測信度", zh))
  expect_false(grepl("retest reliability", en))
  # 成長模式的方法段落範本：引用的文獻都在它的清單裡
  gm <- kitsui_simple_growth_method(4)
  expect_length(gm$zh, 1)
  for (a in c("Bollen", "Enders", "Rosseel")) {
    expect_match(gm$zh, a)
    expect_true(any(grepl(a, gm$refs)))
  }
  si <- kitsui_simple_si_method()
  for (a in c("Cole", "Savalei", "Bechger")) {
    expect_match(si$zh, a)
    expect_true(any(grepl(a, si$refs)))
  }
  expect_match(zh, "G1、G2、G3 作答 emo1、emo2、emo3、emo4、emo5 五題")
  expect_match(zh, "差異至少 0.64 logit 且達 .05 顯著")
  # 跨波穩定性的段落要短（推導在名詞小辭典）
  expect_lt(nchar(m$zh[4]), 450)
  for (x in c("partial credit model, PCM", "conditional maximum likelihood, CML", "weighted likelihood estimator, WLE",
              "outfit and infit mean square", "Educational Testing Service, ETS",
              "likelihood-ratio test, LR", "differential item functioning, DIF")) {
    expect_match(zh, x, fixed = TRUE)
  }
  expect_match(zh, "emo3 不穩定（G[1-4] 和 G[1-4] 之間差 [0-9.]+ logit），本研究保留這一題")
  expect_match(zh, "infit 在 [0-9.]+ 到 [0-9.]+，outfit")
  expect_match(en, "Zwick, 2012")
  expect_match(en, "Holland & Thayer, 1986")
  # 寫作準則：中文不用分號；英文句子不以小寫的題號開頭
  expect_false(grepl("；", zh))
  expect_false(grepl("\\. [a-z]", en))
  expect_true(all(grepl("Zwick|Masters|Warm|Kolen|Wright|Andersen|Holland|Rubin|Bechger", m$refs)))
  expect_true(all(grepl("doi.org|Transactions|Press|Winston|Associates|McGraw-Hill", KITSUI_SIMPLE_REFS)))
  # 名詞小辭典：公式是 LaTeX，引用的文獻都在清單裡
  g <- kitsui_simple_glossary()
  expect_true(all(c("部分計分模式（partial credit model, PCM; Masters, 1982）", "單指標信度校正（single-indicator reliability correction, SI; Savalei, 2019）") %in% g$term))
  expect_match(g$formula[1], "\\\\theta_j - \\\\beta_\\{ik\\}", fixed = FALSE)
  cited <- c("Masters, 1982", "Andersen, 1970", "Warm, 1989", "Cole & Preacher, 2014", "Savalei, 2019",
             "Bechger et al., 2003",
             "Wright & Masters, 1982", "Zwick, 2012", "Holland & Thayer, 1986")
  expect_true(all(purrr::map_lgl(cited, \(x) any(grepl(x, paste(g$term, g$meaning), fixed = TRUE)))))
  keys <- unlist(strsplit(kitsui_simple_basis()$refs, ","))
  expect_true(all(keys %in% names(KITSUI_SIMPLE_REFS)))
  expect_true(nrow(kitsui_simple_glossary()) >= 10)
})

test_that("計分時排除某些題：參數不變，能力值、分數對照表、程式、方法描述跟著換", {
  prep <- demo_prep()
  res <- kitsui_simple_run(prep)
  ex <- kitsui_simple_run(prep, exclude = "emo3")
  expect_equal(ex$coef, res$coef)
  expect_equal(ex$exclude, "emo3")
  expect_false(any(grepl("emo3", ex$patterns$items)))
  expect_equal(ex$patterns$n_items, c(4, 3))
  expect_false(isTRUE(all.equal(ex$scores$theta, res$scores$theta)))
  # 沒有排除時，自己做的分數對照表和 kits 的 raw_table 相同
  ref <- as.data.frame(res$item, what = "raw_table")
  expect_equal(res$table$theta, ref$theta)
  # 表裡的能力值和每一列的能力值對得上（同一個作答組合、同一個原始分數）
  key <- \(x) paste(x$pattern_id, x$raw)
  expect_equal(ex$scores$theta, ex$table$theta[match(key(ex$scores), key(ex$table))])
  expect_match(kitsui_simple_status(ex)$notes[1], "不用 emo3")
  m <- kitsui_simple_method(ex)
  expect_match(paste(m$zh, collapse = ""), "計算能力值時不使用 emo3")
  expect_match(paste(m$en, collapse = ""), "emo3 and emo3_G4 were not used|emo3 was not used")
  code <- kitsui_simple_code(ex, NULL, "id", "wave")
  expect_true(all(nchar(strsplit(code, "\n")[[1]], type = "width") <= 70))
  dir <- withr::local_tempdir()
  readr::write_csv(kitsui_simple_demo(), file.path(dir, "emo_demo.csv"))
  env <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(eval(parse(text = code), envir = env)))
  expect_equal(env$scores$theta, ex$scores$theta)
  # 只剩一題也可以；一列拿掉後沒有題時沒有能力值
  one <- kitsui_simple_score(prep, res, setdiff(prep$items, "emo6"))
  expect_equal(one$n_unscored, 1200)
  expect_equal(nrow(one$scores), 400)
})

test_that("唯一的共同題不能分開估計；各波次接不起來時停下來，kits 的錯誤有中文說明", {
  prep <- kitsui_simple_prepare(kitsui_simple_demo(), "id", "wave", c("emo3", "emo4", "emo5", "emo6"))
  expect_equal(prep$common, "emo3")
  expect_false(kitsui_simple_split_ok(prep, "emo3", "G4"))
  expect_error(kitsui_simple_split(prep, list(emo3 = "G4")), "接不到同一把尺上")
  expect_true(kitsui_simple_split_ok(demo_prep(), "emo3", "G4"))
  # 沒有共同題、各波次接不起來：資料檢查就停下來
  d <- tibble::tibble(id = rep(1:50, 2), wave = rep(c("A", "B"), each = 50),
                      x = c(sample(0:2, 50, TRUE), rep(NA, 50)),
                      y = c(sample(0:2, 50, TRUE), rep(NA, 50)),
                      z = c(rep(NA, 50), sample(0:2, 50, TRUE)))
  expect_match(kitsui_simple_prepare(d, "id", "wave", c("x", "y", "z"))$problems, "接不到同一把尺上")
  e <- simpleError("these form 2 separate groups that share no item")
  expect_match(kitsui_simple_error(e), "^各波次之間沒有共同的題")
  expect_match(kitsui_simple_error(simpleError("Hessian is not positive")), "沒有收斂")
})

test_that("作答組合的波次照波次的順序；成長模式的程式照波次數", {
  res <- kitsui_simple_run(demo_prep(wave_order = paste0("G", 4:1)))
  expect_equal(res$patterns$waves[res$patterns$n_items == 5], "G3、G2、G1")
  g <- kitsui_simple_growth_code(4)
  expect_match(g, "s =~\n    0*ability_t1 + 1*ability_t2 + 2*ability_t3 + 3*ability_t4", fixed = TRUE)
  expect_match(g, 'growth(model, data = scores, missing = "fiml")', fixed = TRUE)
  # 沒有波次時：每人一列只有 ability、ability_se
  one <- kitsui_simple_wide(head(res$scores, 3), has_wave = FALSE)
  expect_named(one, c("id", "ability", "ability_se"))
  expect_true(all(nchar(strsplit(g, "\n")[[1]], type = "width") <= 70))
  # 有能力值的波次才放；時間係數照原來的波次（t4 沒有時 0、1、2）
  g3 <- kitsui_simple_growth_code(times = 1:3)
  expect_match(g3, "s =~\n    0*ability_t1 + 1*ability_t2 + 2*ability_t3\n", fixed = TRUE)
  expect_false(grepl("ability_t4", g3))
  expect_match(kitsui_simple_growth_method(times = 1:3)$zh, "0、1、2")
  # 不建議放進縱貫模式的波次寫在註解（和測驗資訊的提醒一樣：超過 15%、少於 3 題）
  rl <- data.frame(wave = paste0("G", 1:4), time = 1:4, n_items = c(5, 2, 5, 5),
                   floor = 0, ceiling = c(0, 0, 0.06, 0.25))
  avoid <- kitsui_simple_growth_avoid(rl)
  expect_equal(unname(avoid), c("G2 2 題", "G4 滿分 25%"))
  expect_equal(names(avoid), c("ability_t2", "ability_t4"))
  ga <- kitsui_simple_growth_code(times = 1:4, avoid = avoid)
  expect_match(ga, "（原因見「測驗資訊」分頁）：ability_t2、ability_t4", fixed = TRUE)
  expect_match(ga, "例如排除 ability_t2：刪掉 i、s 兩行裡含 ability_t2 的那一項", fixed = TRUE)
  expect_match(ga, "3*ability_t4", fixed = TRUE)
  expect_true(all(nchar(strsplit(ga, "\n")[[1]], type = "width") <= 70))
})

test_that("成長模式的程式能跑（lavaan）", {
  skip_if_not_installed("lavaan")
  res <- kitsui_simple_run(demo_prep())
  dir <- withr::local_tempdir()
  readr::write_csv(kitsui_simple_wide(res$scores), file.path(dir, "scores.csv"))
  env <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(suppressWarnings(
    capture.output(eval(parse(text = kitsui_simple_growth_code(4)), envir = env))
  )))
  slope <- lavaan::parameterEstimates(env$fit)
  slope <- slope$est[slope$op == "~1" & slope$lhs == "s"]
  expect_gt(slope, 0.3)
  # SI 的語法也能跑：誤差變異數固定成 error_var
  withr::with_dir(dir, suppressMessages(suppressWarnings(
    capture.output(eval(parse(text = kitsui_simple_si_code(res$reliability)), envir = env))
  )))
  expect_true(lavaan::lavInspect(env$fit_si, "converged"))
  # 模式裡固定的誤差變異數 = 測驗資訊表的 error_var（4 位小數）
  pe <- lavaan::parameterEstimates(env$fit_si)
  ev <- pe$est[pe$op == "~~" & pe$lhs == "ability_t1" & pe$rhs == "ability_t1"]
  expect_equal(ev, round(res$reliability$error_var[1], 4))
  # 沒有波次欄：scores.csv 的欄是 ability
  one <- kitsui_simple_run(kitsui_simple_prepare(dplyr::filter(kitsui_simple_demo(), wave == "G1"), "id", "", paste0("emo", 1:5)))
  readr::write_csv(kitsui_simple_wide(one$scores, FALSE), file.path(dir, "scores.csv"))
  env1 <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(suppressWarnings(
    capture.output(eval(parse(text = kitsui_simple_si_code(one$reliability, FALSE)), envir = env1))
  )))
  expect_true(lavaan::lavInspect(env1$fit_si, "converged"))
})

test_that("Wright map 的圖例照圖上的高低：Person-waves 最上面，Step 2 在 Step 1 上面", {
  res <- kitsui_simple_run(demo_prep())
  w <- simple_wright_plot(res)
  expect_s3_class(w, "patchwork")
  # 步驟的圖例倒過來排（Step 2 在 Step 1 上面，和圖上的高低一樣）
  rev <- vapply(kitsui_gg_parts(w), \(p) isTRUE(p$guides$guides$shape$params$reverse), NA)
  expect_true(any(rev))
  expect_silent(kitsui_gg_check(kitsui_static(w)))
})

test_that("測驗資訊：題數、人數、地板、天花板、α、ω、分離信度、估計能力值的信度，每一波一列", {
  res <- kitsui_simple_run(demo_prep())
  rl <- res$reliability
  expect_equal(rl$wave, c("G1", "G2", "G3", "G4"))
  expect_named(rl, c("time", "wave", "n_items", "n", "floor", "ceiling", "alpha", "omega", "separation",
                     "ability_rel", "n_complete", "latent_mean", "latent_sd", "var_wle", "error_var"))
  expect_equal(rl$n_items, c(5, 5, 5, 4))
  expect_equal(rl$ceiling[4], 0.2025)
  # α 和手算的一樣（G1、全部作答的人）
  X <- res$prep$X[res$prep$persons$wave == "G1", ]
  X <- X[, colSums(!is.na(X)) > 0]
  X <- X[stats::complete.cases(X), ]
  k <- ncol(X)
  expect_equal(rl$alpha[1], k / (k - 1) * (1 - sum(apply(X, 2, var)) / var(rowSums(X))))
  expect_true(all(rl$omega > 0 & rl$omega < 1))
  # 估計能力值的信度和 kits 的 bechger 一樣；天花板多的 G4，分離信度被大誤差拉低，估計能力值的信度不會
  XG4 <- res$prep$X[res$prep$persons$wave == "G4", ]
  ref <- summary(res$item, data = XG4[, colSums(!is.na(XG4)) > 0], type = "reliability")$reliability
  expect_equal(rl$ability_rel[4], ref$bechger)
  expect_equal(rl$error_var, (1 - rl$ability_rel) * rl$var_wle)
  expect_gt(rl$ability_rel[4] - rl$separation[4], 0.3)
  # 計分時排除題：信度跟著換
  ex <- kitsui_simple_score(res$prep, res, "emo3")
  expect_false(isTRUE(all.equal(ex$reliability$alpha, rl$alpha)))
  expect_false(isTRUE(all.equal(ex$reliability$ability_rel, rl$ability_rel)))
  m <- kitsui_simple_method(res)
  expect_match(m$zh[2], "reliability of the WLE; Bechger et al., 2003")
  expect_false(grepl("Cronbach|McDonald|分離信度", m$zh[2]))
  expect_true(any(grepl("^Bechger", m$refs)))
  # SI 的語法：誤差變異數是 error_var
  si <- kitsui_simple_si_code(rl)
  expect_match(si, sprintf("ability_t4 ~~ %.4f*ability_t4", rl$error_var[4]), fixed = TRUE)
  expect_match(si, sprintf("ability_t4：(1 - %.4f) × %.4f = %.4f", rl$ability_rel[4], rl$var_wle[4], rl$error_var[4]),
               fixed = TRUE)
  expect_match(si, "f4 ~ r*f3", fixed = TRUE)
  expect_true(all(nchar(strsplit(si, "\n")[[1]], type = "width") <= 70))
  expect_false(any(grepl("Tsai", m$refs)))
})

test_that("百分比：整數不帶小數，14.75% 寫 14.8%（不會看起來到了 15%）", {
  expect_equal(kitsui_pct(c(0.25, 0.1475, NA)), c("25%", "14.8%", NA))
  rl <- kitsui_simple_run(demo_prep())$reliability
  expect_equal(kitsui_testinfo_issues(rl)$extreme, "G4 滿分 20.2%（超過 15%）")
  expect_length(kitsui_testinfo_issues(rl)$low, 1)
})

test_that("提醒的分級：超過 15% 是 extreme，超過 5% 到 15% 是 mild，題數少於 3 是 few，估計能力值的信度低於 .5 是 low", {
  rl <- tibble::tibble(wave = c("G1", "G2", "G3", "G4", "G5"), n_items = c(5L, 5L, 2L, 4L, NA),
                       floor = c(0, 0.06, 0, 0, 0), ceiling = c(0.05, 0.148, 0.02, 0.25, 0),
                       ability_rel = c(0.7, 0.6, 0.45, 0.6, NA))
  iss <- kitsui_testinfo_issues(rl)
  expect_equal(iss$extreme, "G4 滿分 25%（超過 15%）")
  expect_equal(iss$mild, c("G2 滿分 14.8%", "G2 0 分 6%"))
  expect_equal(iss$few, "G3 2 題")
  expect_equal(iss$low, "G3 估計能力值的信度 .45（低於 .5）")
  html <- as.character(testinfo_warning_ui(rl))
  expect_match(html, "滿分或 0 分超過 5%：</strong>\\s*G2 滿分 14.8%、G2 0 分 6%")
  expect_match(html, "斜率平均受影響較小", fixed = TRUE)
  # 「不建議放進縱貫模式」只寫在最上面「縱貫分析：」那一行，框裡不再重複
  expect_no_match(html, "不建議放進縱貫模式", fixed = TRUE)
  expect_match(html, "題數少於 3 題：</strong>\\s*G3 2 題")
  expect_match(html, "個人的分數要小心解釋", fixed = TRUE)
  expect_false(grepl("SI 的結果也可能不可靠", html, fixed = TRUE))
  # 5% 一級不是橘色；15%、題數、估計能力值的信度是橘色
  expect_equal(lengths(regmatches(html, gregexpr("kit-callout-warn", html))), 3)
})

test_that("建構效度：每一波一個單因素 CFA（WLSMV）與多分格特徵值、平行分析", {
  res <- kitsui_simple_run(demo_prep())
  # 計算時不做（題目多時很慢、很佔記憶體），按了才算
  expect_null(res$validity)
  v <- kitsui_simple_validity_of(res)
  expect_equal(v$wave, c("G1", "G2", "G3", "G4"))
  expect_true(all(c("cfi", "tli", "rmsea", "rmsea_lo", "rmsea_hi", "srmr", "eigen_ratio", "first_share",
                    "n_parallel") %in% names(v)))
  # 和直接用 lavaan 跑的一樣
  X <- res$prep$X[res$prep$persons$wave[match(rownames(res$prep$X), res$prep$persons$visit_id)] == "G1", ]
  X <- X[, colSums(!is.na(X)) > 0]
  d <- as.data.frame(X)
  names(d) <- paste0("x", seq_len(ncol(d)))
  fit <- lavaan::cfa(paste("f =~", paste(names(d), collapse = " + ")), data = d, ordered = names(d),
                     estimator = "WLSMV", missing = "pairwise", std.lv = TRUE)
  expect_equal(v$cfi[1], unname(lavaan::fitMeasures(fit, "cfi.scaled")))
  expect_true(all(v$n_parallel == 1))
  # 3 題：剛好識別，沒有適配度
  three <- kitsui_cfa_one(X[, 1:3])
  expect_equal(three$df, 0)
  expect_true(is.na(three$cfi))
  m <- kitsui_simple_validity_method(v)
  expect_match(m$zh, "WLSMV; Flora & Curran, 2004")
  expect_match(m$zh, "平行分析（Horn, 1965）建議保留 1 個成分")
  expect_false(grepl("；", m$zh))
  expect_true(any(grepl("^Revelle, W\\. \\(", m$refs)))
  expect_length(kitsui_validity_issues(v), 0)
  bad <- dplyr::mutate(v, rmsea = c(0.09, rmsea[-1]), n_parallel = c(2L, n_parallel[-1]))
  expect_equal(kitsui_validity_issues(bad), c("G1 RMSEA .09", "G1 平行分析建議 2 個成分"))
})

test_that("建構效度：一波超過 60 題時不跑 CFA（太佔記憶體），只做特徵值與平行分析", {
  set.seed(1)
  k <- KITSUI_CFA_MAX_ITEMS + 1
  X <- matrix(sample(0:2, 200 * k, replace = TRUE), 200, k)
  called <- FALSE
  testthat::local_mocked_bindings(cfa = function(...) { called <<- TRUE; stop("no") }, .package = "lavaan")
  one <- kitsui_cfa_one(X)
  expect_false(called)
  expect_true(is.na(one$cfi))
  expect_match(one$cfa_note, "more than 60 items")
  v <- data.frame(wave = c("G1", "G2"), n = 200, n_items = k, df = NA_real_, cfi = NA_real_, tli = NA_real_,
                  rmsea = NA_real_, rmsea_lo = NA_real_, rmsea_hi = NA_real_, srmr = NA_real_,
                  cfa_note = one$cfa_note, eigen_ratio = c(4.2, 5.1), first_share = 0.3, n_parallel = 1L)
  m <- kitsui_simple_validity_method(v)
  expect_match(m$zh, "^建構效度以 R 套件 psych")
  expect_match(m$zh, "在 4.20 到 5.10 之間", fixed = TRUE)
  expect_false(grepl("CFA|WLSMV|Hu & Bentler", m$zh))
  expect_match(m$en, "^Unidimensionality was examined")
  expect_false(grepl("CFA|WLSMV|Hu & Bentler", m$en))
  expect_false(any(grepl("Rosseel|Flora|Hu, L", m$refs)))
  expect_length(kitsui_validity_issues(v), 0)
})

test_that("計分：快取的結果和重算的一樣；沒有變的波次與作答組合不重算", {
  prep <- demo_prep()
  cache <- new.env()
  res <- kitsui_simple_run(prep, cache = cache)
  parts <- c("scores", "table", "patterns", "waves", "reliability", "exclude", "n_unscored")
  # 計算時的計分就是沒有排除題時的計分
  again <- kitsui_simple_score(res$prep, res)
  expect_equal(res[parts], again[parts])
  n <- count_calls("kits_marginal_rel", env = asNamespace("kits"))
  m <- count_calls("kits_subj_table", env = asNamespace("kits"))
  for (ex in list("emo6", "emo3", c("emo4", "emo5"))) {
    a <- kitsui_simple_score(res$prep, res, ex, cache)
    b <- kitsui_simple_score(res$prep, res, ex)
    expect_equal(a[parts], b[parts], info = paste(ex, collapse = ","))
    expect_equal(dplyr::select(kitsui_simple_validity_of(c(a, list(prep = res$prep)), cache), -"n_parallel"),
                 dplyr::select(kitsui_simple_validity_of(c(b, list(prep = res$prep))), -"n_parallel"))
    # 快兩半合起來就是 kitsui_simple_score()
    q <- kitsui_simple_score_quick(res$prep, res, ex)
    expect_equal(c(q, kitsui_simple_score_slow(res$prep, res, q, cache))[names(a)], a)
  }
  # emo6 只有 G4 有：快取時只算 G4；emo3 四個波次都有：四波都算；emo4、emo5 在 G1–G3
  # 不用快取的那幾次每次都是四波
  expect_equal(n$kits_marginal_rel, (1 + 4) + (4 + 4) + (3 + 4) + 0)
  # 作答組合：每次計分最多呼叫一次 kits_subj_table()（新的組合一起算），
  # 快取時算過的組合不再算：三種排除各一次（有新組合），不用快取的三次各一次
  expect_lte(m$kits_subj_table, 3 + 3)
})

test_that("分數對照表：所有作答組合一次算，和每個組合各算一次一樣", {
  prep <- demo_prep()
  res <- kitsui_simple_run(prep)
  pars <- dplyr::select(res$coef, "item_id", "item_score", "beta")
  for (ex in list(character(), "emo6", c("emo4", "emo5"))) {
    s <- kitsui_simple_score(res$prep, res, ex)
    # 舊的做法：每個作答組合各呼叫一次 kits_subj_table()（kits 1.0 不匯出，用 :::）
    old <- purrr::pmap(s$patterns, \(pattern_id, items, n_items, ...) {
      ids <- strsplit(items, ", ", fixed = TRUE)[[1]]
      as.data.frame(kits:::kits_subj_table(dplyr::filter(pars, .data$item_id %in% ids))) |>
        dplyr::mutate(pattern_id = .env$pattern_id, items = .env$items, n_items = .env$n_items)
    }) |>
      purrr::list_rbind() |>
      dplyr::mutate(raw_original = .data$raw + res$prep$shift * .data$n_items) |>
      dplyr::select("pattern_id", "items", "n_items", "raw", "raw_original", "theta", "se")
    expect_equal(s$table, old, tolerance = 1e-10, info = paste(ex, collapse = ","))
    expect_identical(s$table[c("pattern_id", "items", "n_items", "raw", "raw_original")],
                     old[c("pattern_id", "items", "n_items", "raw", "raw_original")])
  }
})

test_that("真實資料的檢查：多數波次超過 15%、像遺漏碼的 95、某一波量尺不同、SPSS 標成遺漏的代碼、欄很多、兩波", {
  rl <- data.frame(wave = paste0("W", 1:5), time = 1:5, n_items = 5, floor = c(.17, .21, .24, .29, .23),
                   ceiling = 0, ability_rel = .85, var_wle = 1, error_var = .4)
  # 多數波次超過 15%：是量表的特性，沒有不建議的波次，si.R 每一波都做 SI
  expect_true(kitsui_extreme_scale_wide(rl))
  expect_length(kitsui_simple_growth_avoid(rl), 0)
  expect_no_match(kitsui_simple_si_code(rl, TRUE, kitsui_simple_growth_avoid(rl)), "ability_t1 ~~ ability_t1", fixed = TRUE)
  # 少數波次超過時照舊列為不建議
  rl1 <- transform(rl, floor = c(0, 0, 0, 0, .2))
  expect_false(kitsui_extreme_scale_wide(rl1))
  expect_named(kitsui_simple_growth_avoid(rl1), "ability_t5")
  # 一半以上的波次不建議時不改成自由估計（整個檔就沒有校正了）
  expect_length(kitsui_si_free(5, 1:3), 0)
  expect_equal(kitsui_si_free(5, 5), 5)
  # 1–7 分的題出現 95：可能是遺漏碼
  expect_equal(kitsui_simple_suspect(c(1:7, 95))$code, 95)
  expect_null(kitsui_simple_suspect(c(0:4, 6)))
  # 某一波的最高分比其他波次高 2 分以上
  X <- matrix(c(0:4, 0:4, 0:6), ncol = 1, dimnames = list(NULL, "q1"))
  w <- rep(c("W1", "W2", "W3"), c(5, 5, 7))
  expect_match(kitsui_simple_range_warnings(X, w, 1), "W3 的最高分是 7，其他波次最高 5", fixed = TRUE)
  expect_length(kitsui_simple_range_warnings(X[1:10, , drop = FALSE], w[1:10], 1), 0)
  # SPSS 標成遺漏的代碼：只算 90 以上或負的
  df <- data.frame(id = 1:3, q1 = haven::labelled(c(1, 2, 99), c("有" = 1, "不知道" = 2, "遺漏值" = 99)))
  expect_equal(kitsui_sav_missing_codes(df), 99)
  # 欄很多時不先勾
  wide <- as.data.frame(matrix(sample(1:4, 3 * 70, TRUE), 3, 70))
  expect_true(kitsui_simple_guess(cbind(id = 1:3, wide))$many)
  expect_length(kitsui_simple_guess(cbind(id = 1:3, wide))$items, 0)
  # 月、日這類分數種類很多的欄不先勾
  expect_false("day" %in% kitsui_simple_guess(data.frame(id = 1:31, day = 1:31, q1 = rep(0:2, length.out = 31)))$items)
  # 兩波：配對 t 檢定，不是成長模式；SI 方法段落不寫 ALT
  expect_match(kitsui_simple_growth_code(times = 1:2), "t.test(scores$ability_t2, scores$ability_t1, paired = TRUE)", fixed = TRUE)
  expect_match(kitsui_simple_growth_method(times = 1:2)$zh, "配對 t 檢定", fixed = TRUE)
  expect_no_match(kitsui_simple_si_method(rl[1:2, ])$zh, "Bollen", fixed = TRUE)
})

test_that("建構效度的提醒：四捨五入後等於界線時寫三位小數", {
  v <- data.frame(wave = c("W1", "W2"), cfi = c(.96, .97), tli = c(.96, .97), rmsea = c(.061, .09), srmr = .03, n_parallel = 1)
  iss <- kitsui_validity_issues(v)
  expect_true("W1 RMSEA .061" %in% iss)
  expect_true("W2 RMSEA .09" %in% iss)
})

test_that("開始計算之前先估計要算多久：久的提醒，算不完的停下來", {
  X <- matrix(c(0, 1, NA, 2, 0, 1, 1, NA, 2, 0, 1, 2), 4, 3)
  cost <- kitsui_simple_cost(X)
  expect_equal(cost[c("n_items", "n_patterns", "n_steps")], list(n_items = 3L, n_patterns = 3L, n_steps = 5))
  expect_length(kitsui_simple_cost_problem(cost), 0)
  expect_length(kitsui_simple_cost_warning(cost), 0)
  # 一份隨機缺答的資料：每個人缺的題不一樣
  sim <- function(n, k) {
    set.seed(1)
    d <- as.data.frame(matrix(sample(0:4, n * k, replace = TRUE), n, k, dimnames = list(NULL, paste0("q", 1:k))))
    d[matrix(stats::runif(n * k) < 0.1, n, k)] <- NA
    cbind(id = seq_len(n), wave = rep(c("t1", "t2"), length.out = n), d)
  }
  d <- sim(200, 60)
  p <- kitsui_simple_prepare(d, "id", "wave", paste0("q", 1:60))
  expect_length(p$problems, 0)
  expect_match(p$warnings, "這份資料要算比較久（估計約 2 分鐘，電腦比較慢時更久）：60 題、200 種作答組合", fixed = TRUE, all = FALSE)
  d <- sim(500, 120)
  p <- kitsui_simple_prepare(d, "id", "wave", paste0("q", 1:120))
  expect_match(p$problems, "^這份資料一次算不完：120 題、500 種作答組合")
  expect_match(p$problems, "請把題目分成幾個量尺")
  expect_false(any(grepl("比較久", p$warnings)))
  # 每個人一個題本（年齡題本）：作答組合多，但每一種的題少，很快（93 題、2% 散落的缺答，校準約 5 秒）
  set.seed(1)
  form <- sample(1:10, 3000, TRUE)
  X <- matrix(sample(0:2, 3000 * 93, TRUE), 3000, 93)
  for (i in 1:3000) X[i, -(((form[i] - 1) * 7 + 1):((form[i] - 1) * 7 + 30))] <- NA
  X[matrix(stats::runif(3000 * 93) < 0.02, 3000, 93)] <- NA
  cost <- kitsui_simple_cost(X)
  expect_gt(cost$n_patterns, 500)
  expect_lt(cost$seconds, KITSUI_COST$warn)
  expect_equal(kitsui_duration(30), "約 1 分鐘")
  expect_equal(kitsui_duration(3 * 3600), "約 3 小時")
})

test_that("能計算的題目少於 2 題：紅框直接說原因；8888、9999 這類大值說是遺漏值代碼", {
  d <- data.frame(id = 1:6, a = c(1, 2, 3, 8888, 9999, 1), b = c(2, 3, 1, 9999, 2, 8888))
  p <- kitsui_simple_prepare(d, "id", "", c("a", "b"))
  expect_match(p$problems, "題目裡有 8888、9999", fixed = TRUE)
  expect_match(p$problems, "請在「遺漏值代碼」填 8888, 9999", fixed = TRUE)
  # 只因為題目拿掉才變成空白的列，不說「一題都沒有作答」
  expect_false(any(grepl("一題都沒有作答", p$notes, fixed = TRUE)))
  # 填了代碼就能算
  expect_length(kitsui_simple_prepare(d, "id", "", c("a", "b"), "8888, 9999")$problems, 0)
  # 沒有大值時列出每一題的原因
  p2 <- kitsui_simple_prepare(data.frame(id = 1:6, a = c(0, 1, 2, 0, 1, 2), b = 0), "id", "", c("a", "b"))
  expect_equal(p2$problems, "能計算的題目少於 2 題：b 每個人都得 0 分。")
  expect_equal(kitsui_simple_big_values(c(1:5, 8888, 9999, NA)), c(8888, 9999))
  expect_length(kitsui_simple_big_values(c(0:4, 9)), 0)
})

test_that("欄名像人的資料（sex、age_m…）勾成題目：中文提醒，設計圖照樣畫得出來", {
  d <- kitsui_simple_demo()
  d$sex <- rep(1:2, length.out = nrow(d))
  p <- kitsui_simple_prepare(d, "id", "wave", c("sex", paste0("emo", 1:6)))
  expect_match(p$warnings[1], "「sex」的欄名像是人的資料", fixed = TRUE)
  expect_s3_class(simple_design_plot(p), "ggplot")
  expect_false(any(grepl("像是人的資料", kitsui_simple_prepare(d, "id", "wave", paste0("emo", 1:6))$warnings)))
})

test_that("勾開頭相同的欄：只勾像分數的欄，不含 id、波次", {
  d <- data.frame(id = 1:3, emo_id = c("a", "b", "c"), emo1 = 0:2, emo2 = 1:3, x1 = 0:2)
  expect_equal(simple_prefix_cols(d, "emo"), c("emo1", "emo2"))
  expect_equal(simple_prefix_cols(d, " emo ", "emo2"), "emo1")
  expect_length(simple_prefix_cols(d, ""), 0)
  # CSV 沒有變項標籤：不說括號裡是 SPSS 的變項標籤
  expect_false(grepl("SPSS", as.character(simple_many_ui(shiny::NS("s"), d)), fixed = TRUE))
  d$emo1 <- structure(d$emo1, label = "情緒一")
  expect_match(as.character(simple_many_ui(shiny::NS("s"), d)), "SPSS 的變項標籤", fixed = TRUE)
})
