test_that("kitm03 lan 3-48 個月一波一回合：版本、併分數、舊 beta 不動（同 chain_v.R）", {
  chain <- lan_chain()
  last <- chain[["48"]]
  expect_equal(last$fixed$version$rounds, names(chain))
  expect_equal(
    dplyr::arrange(last$fixed$versions, current_id)$current_id,
    c("lana04_r18", "lana05_r24", "lana06_r18", "lanc03_r48", "lanc09_r48")
  )
  expect_equal(nrow(last$fixed$bank), 87)
  expect_true(all(lengths(purrr::map(chain, "stopped")) == 0))
  # 併分數（capped）在 test-pipeline_categories.R 用模擬資料測
  # 舊的 beta 一回合一回合都沒動
  for (i in seq_along(chain)[-1]) {
    old <- chain[[i - 1]]$fixed$bank
    new <- chain[[i]]$fixed$bank
    expect_identical(new[seq_len(nrow(old)), ], old)
  }
  # 題庫新加的步驟就是這一回合校準的 beta
  item <- last$items[["lan M03"]]
  added <- dplyr::filter(last$fixed$bank, round == "48")
  co <- coef(item)[match(paste(added$item_id, added$item_score),
                         paste(coef(item)$item_id, coef(item)$item_score)), ]
  expect_equal(added$beta, co$beta)
  expect_true("lanc03_r48" %in% colnames(last$data[["lan M03"]]))
})

test_that("多個量尺的一回合：沒有題庫的量尺自由校準", {
  r <- round8()$round
  expect_setequal(names(r$items), c("lan M36", "motor M03"))
  expect_true(r$ok)
  expect_equal(r$log$detail, c("自由校準", "自由校準"))
  expect_setequal(r$fixed$version$scales, c("lan M03", "lan M36", "motor M03"))
})

test_that("強烈偏移時量尺被標記（flag），照常校準，產生新的固定檔", {
  betas <- purrr::set_names(as.list(seq(-2, 2, length.out = 12)), paste0("a", 1:12))
  X1 <- kits::kits_sim(seq(-3, 3, length.out = 1000), betas, seed = 1)
  r1 <- suppressMessages(kitsui_round(sim_long(X1), kitsui_fixed_empty(), "1"))
  # a2、a11 偏移 3 logit 以上（被抓到）；12 題的 10% 是 1.2 題，偏移 2 題就標記
  drifted <- utils::modifyList(betas, list(a2 = 2, a5 = -2, a8 = 2.5, a11 = -2))
  X2 <- kits::kits_sim(seq(-3, 3, length.out = 1000), drifted, prefix = "q", seed = 2)
  r2 <- suppressMessages(kitsui_round(sim_long(X2, 2), r1$fixed, "2", flag_share = 0.1))
  expect_true(r2$ok)
  expect_length(r2$stopped, 0)
  expect_named(r2$items, "sim M03")
  flag <- dplyr::filter(r2$log, check == "flag")
  expect_match(flag$detail, "偏移題太多")
  expect_equal(dplyr::filter(r2$fixed$checks, check == "flag")$round, "2")
  # checks.csv 是英文
  expect_match(dplyr::filter(r2$fixed$checks, check == "flag")$detail, paste0(
    "^[0-9]+ drifting items \\([0-9]+ judged\\); [0-9]+ items can be fixed ",
    "\\(too many drifting items\\); calibrated as usual$"
  ))
  expect_false("stop" %in% r2$log$check)
  # 新版本、題庫照常更新；舊的 beta 不動；固定檔寫得出來
  moved <- dplyr::filter(r2$log, check == "drift")$item_id
  expect_true(length(moved) >= 2)
  expect_setequal(r2$fixed$versions$item_id, moved)
  expect_identical(r2$fixed$bank[seq_len(nrow(r1$fixed$bank)), ], r1$fixed$bank)
  expect_true(nrow(r2$fixed$bank) > nrow(r1$fixed$bank))
  zip_path <- withr::local_tempfile(fileext = ".zip")
  expect_no_error(kitsui_write_fixed(r2$fixed, zip_path))
  # 沒有偏移、但可固定的題少於 flag_fixed：也是標記
  X3 <- kits::kits_sim(seq(-3, 3, length.out = 1000), betas, prefix = "s", seed = 3)
  r3 <- suppressMessages(kitsui_round(sim_long(X3, 3), r1$fixed, "3", flag_fixed = 20))
  expect_true(r3$ok)
  expect_match(dplyr::filter(r3$log, check == "flag")$detail, "可固定的題少於 20 題")
})

test_that("回合的名稱不合用或重複時以中文說明", {
  fixed <- lan_chain()[["3"]]$fixed
  df <- kitsui_demo("M03", 6, "lan")
  expect_error(kitsui_round(df, fixed, "3"), "重複", class = "kit_user_error")
  expect_error(kitsui_round(df, fixed, "w 6"), "英文字母", class = "kit_user_error")
})

test_that("自由校準：分數類別有問題的題這一回合不放進來，量尺照做", {
  # lan M03 只有 36、48 個月時 lanc01 沒有人得 0 分
  df <- dplyr::bind_rows(kitsui_demo("M03", c(36, 48), "lan"), kitsui_demo("M03", 3, "motor"))
  r <- suppressMessages(kitsui_round(df, kitsui_fixed_empty(), "1"))
  expect_true(r$ok)
  expect_setequal(names(r$items), c("lan M03", "motor M03"))
  out <- dplyr::filter(r$log, check == "category problem, left out", scale == "lan M03")
  expect_true("lanc01" %in% out$item_id)
  expect_match(out$detail[out$item_id == "lanc01"], "^lanc01 沒有人得 0 分（分數 ")
  expect_match(out$detail[out$item_id == "lanc01"], "不在題庫裡，這一回合不放進來$")
  expect_false("lanc01" %in% coef(r$items[["lan M03"]])$item_id)
  expect_false("lanc01" %in% colnames(r$data[["lan M03"]]))
  expect_false("lanc01" %in% r$fixed$bank$item_id)
  expect_true("category problem, left out" %in% r$fixed$checks$check)
  zip_path <- withr::local_tempfile(fileext = ".zip")
  expect_no_error(kitsui_write_fixed(r$fixed, zip_path))
})

test_that("kits 出錯的量尺停下來並記下原因（中文），其他量尺照做", {
  sb <- sim_bank()
  df <- dplyr::bind_rows(sim_long(one_item_each(), 2), kitsui_demo("M03", 3, "motor"))
  r <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2"))
  expect_equal(r$stopped, "sim M03")
  expect_false(r$ok)
  expect_equal(names(r$items), "motor M03")
  err <- dplyr::filter(r$log, check == "error")
  expect_equal(err$scale, "sim M03")
  # 每個列次只剩一題：資訊不足，直接這樣說，請使用者按「這一回合不做」
  expect_match(err$detail, paste0("^sim M03 這一回合資訊不足，無法估計（每個列次只剩一題可以估計）。",
                                  "按「這一回合不做」跳過這個量尺；題庫與連結不會改變。",
                                  "kits 的訊息：Every person-wave answered"))
  en <- dplyr::filter(r$fixed$checks, check == "error")
  expect_equal(en$scale, "sim M03")
  # checks.csv 是英文：kits 的訊息原文
  msg <- sub("^.*kits 的訊息：", "", err$detail)
  expect_equal(en$detail, paste0("insufficient information to estimate (every person-wave has only one ",
                                 "item left to estimate), scale stopped: ", msg))
  zip_path <- withr::local_tempfile(fileext = ".zip")
  expect_error(kitsui_write_fixed(r$fixed, zip_path), "sim M03", class = "kit_user_error")
})

test_that("拿掉分數類別有問題的題以後沒有題可以估計：量尺停下來", {
  X <- kits::kits_sim(seq(-3, 3, length.out = 300), list(a1 = 0, a2 = 0.5, a3 = -0.5), seed = 8)
  X[, "a1"] <- 1L
  X[X[, "a2"] == 0, "a2"] <- 1L
  r <- suppressMessages(kitsui_round(sim_long(X), kitsui_fixed_empty(), "1"))
  expect_false(r$ok)
  expect_equal(r$stopped, "sim M03")
  stop_row <- dplyr::filter(r$log, check == "stop")
  expect_match(stop_row$detail, "只剩 1 題，沒有題可以估計")
  expect_equal(dplyr::filter(r$fixed$checks, check == "stop")$detail,
               "only 1 items left after leaving out score category problems; nothing to estimate")
  expect_setequal(dplyr::filter(r$log, check == "category problem, left out")$item_id,
                  c("a1", "a2"))
})

test_that("progress：kits 1.0 的研究物件一次做完，開始時呼叫一次（i = 0）；舊的 kits 每個量尺一次", {
  seen <- list()
  df <- dplyr::bind_rows(kitsui_demo("M03", 3, "lan"), kitsui_demo("M03", 3, "motor"))
  note <- function(i, n, scale) seen[[length(seen) + 1]] <<- list(i = i, n = n, scale = scale)
  r <- suppressMessages(kitsui_round(df, kitsui_fixed_empty(), "3", progress = note))
  expect_true(r$ok)
  if (kitsui_has_container()) {
    expect_equal(purrr::map_int(seen, "i"), 0L)
    expect_equal(purrr::map_dbl(seen, "n"), 2)
    expect_equal(purrr::map_chr(seen, "scale"), "lan M03, motor M03")
  } else {
    expect_equal(purrr::map_int(seen, "i"), 1:2)
    expect_equal(purrr::map_dbl(seen, "n"), c(2, 2))
    expect_equal(purrr::map_chr(seen, "scale"), c("lan M03", "motor M03"))
  }
})

test_that("可固定的題少於 5 題時標記（flag），照常校準", {
  sb <- sim_bank()
  # 題庫的題只有 a1-a4，另外 8 題是新的題
  new <- purrr::set_names(as.list(seq(-1.5, 1.5, length.out = 8)), paste0("b", 1:8))
  X2 <- kits::kits_sim(seq(-3, 3, length.out = 1000), c(sb$betas[1:4], new), prefix = "f",
                       seed = 4)
  r2 <- suppressMessages(kitsui_round(sim_long(X2, 2), sb$r1$fixed, "2"))
  expect_true(r2$ok)
  flag <- dplyr::filter(r2$log, check == "flag")
  expect_equal(nrow(flag), 1)
  expect_match(flag$detail, "可固定 4 題（可固定的題少於 5 題）")
  expect_equal(dplyr::filter(r2$fixed$checks, check == "flag")$detail, flag$detail_en)
  expect_match(flag$detail_en, paste0(
    "^[0-9]+ drifting items \\([0-9]+ judged\\); 4 items can be fixed ",
    "\\(fewer than 5 items can be fixed\\); calibrated as usual$"
  ))
  expect_true(all(paste0("b", 1:8) %in% r2$fixed$bank$item_id))
  # 預設 NA：依題數，12 題的量尺是 5
  expect_true(is.na(formals(kitsui_round)$flag_fixed))
  expect_equal(r2$flag_fixed[["sim M03"]], 5)
  # flag_fixed = 3 時不標記
  r3 <- suppressMessages(kitsui_round(sim_long(X2, 2), sb$r1$fixed, "2", flag_fixed = 3))
  expect_false("flag" %in% r3$log$check)
})

test_that("這一回合估不出來的題不換新版本，固定在題庫的值；kitsui_round() 不出錯", {
  sb <- sim_bank()
  X2 <- kits::kits_sim(seq(-3, 3, length.out = 1000), sb$betas, prefix = "c", seed = 2)
  # a10 很難，但這一回合有作答的人（其他題不是全錯）都通過：CML 估不出來
  rest <- rowSums(X2[, colnames(X2) != "a10"])
  X2[, "a10"] <- ifelse(rest == 0, 0L, 1L)
  ref <- structure(sb$r1$fixed$bank[c("item_id", "item_score", "beta")], scale = "sim M03")
  expect_error(kits::kits_drift(X2, ref), "no finite CML estimate")
  r2 <- suppressMessages(kitsui_round(sim_long(X2, 2), sb$r1$fixed, "2"))
  expect_true(r2$ok)
  kept <- dplyr::filter(r2$log, check == "no CML estimate, kept fixed")
  expect_equal(kept$item_id, "a10")
  expect_false("a10" %in% r2$fixed$versions$item_id)
  co <- coef(r2$items[["sim M03"]])
  old <- sb$r1$fixed$bank
  expect_equal(co$beta[co$item_id == "a10"], old$beta[old$item_id == "a10"])
  expect_identical(r2$fixed$bank, old)
  expect_true("no CML estimate, kept fixed" %in% r2$fixed$checks$check)
})

test_that("自己的題庫沒有涵蓋這個波次、另一個世代的有：借另一個世代的題庫", {
  bc <- borrow_chain()
  r2 <- bc$r2
  expect_equal(r2$plan$scale, "motor M36")
  expect_true(r2$plan$borrowed)
  detail <- "M03 60 months on motor M36 bank (it covers 36-96 months); rule default"
  expect_equal(r2$plan$detail, detail)
  expect_true(r2$ok)
  expect_named(r2$items, "motor M36")
  expect_true(all(startsWith(rownames(r2$data[["motor M36"]]), "M03_")))
  log <- dplyr::filter(r2$fixed$checks, check == "borrowed bank")
  expect_equal(log$scale, "motor M36")
  expect_equal(log$detail, detail)
  calib <- dplyr::filter(r2$log, check == "calibration")
  expect_match(calib$detail, "M03 的資料借用另一世代題庫")
  expect_match(calib$detail_en,
               "^fixed calibration: [0-9]+ items fixed \\(M03 data use another cohort's bank\\)$")
  # 舊的 beta 不動；新的步驟加進 motor M36 的題庫；motor M36 的波次多了 60
  old <- bc$fixed$bank
  expect_identical(r2$fixed$bank[seq_len(nrow(old)), ], old)
  added <- dplyr::filter(r2$fixed$bank, round == "2")
  expect_true(nrow(added) > 0)
  expect_equal(unique(added$scale), "motor M36")
  w <- dplyr::filter(r2$fixed$waves, round == "2")
  expect_equal(w$scale, "motor M36")
  expect_equal(w$wave_m, 60)
  # 分數走 motor M36 -> motor M03 -> D；人的 cohort 不變
  sc <- kitsui_score(r2, bc$df2, r2$fixed)
  routes <- kitsui_score_routes(r2$fixed, sc$subj)
  expect_equal(routes$route, "motor M36 → motor M03 → D")
  expect_equal(unique(sc$scores$cohort), "M03")
  expect_equal(unique(sc$scores$scale), "D")
  # 題目表的通過年齡用 M03 的人
  expect_equal(kitsui_round_cohorts(r2, "motor M36"), "M03")
  ages <- kitsui_item_ages(r2$data[["motor M36"]], bc$df2, "M03")
  expect_false(anyNA(ages$age_m))
  expect_s3_class(kitsui_item_table(r2, bc$df2, r2$fixed, "motor M36"), "kits_item_table")
})

test_that("不借題庫：自己的題庫有涵蓋、內部連結還沒凍結、題庫的波次不知道", {
  bc <- borrow_chain()
  covered <- kitsui_round_plan(kitsui_demo("M03", 36, "motor"), bc$fixed)
  expect_false(covered$borrowed)
  expect_equal(covered$scale, "motor M03")
  # 第 1 回合的固定檔還沒有內部連結
  no_link <- kitsui_round_plan(bc$df2, bc$r1$fixed)
  expect_false(no_link$borrowed)
  r <- suppressMessages(kitsui_round(bc$df2, bc$r1$fixed, "2"))
  expect_named(r$items, "motor M03")
  expect_false("borrowed bank" %in% r$log$check)
  # 舊的固定檔沒有 waves.csv：讀進來時波次是 NA，不借
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_fixed(bc$fixed, zip_path)
  dir <- withr::local_tempdir()
  utils::unzip(zip_path, exdir = dir)
  old_version_file(dir)
  file.remove(file.path(dir, "waves.csv"))
  old_zip <- file.path(dir, "old.zip")
  zip::zip(old_zip, list.files(dir, full.names = TRUE), mode = "cherry-pick")
  old <- kitsui_read_fixed(old_zip)
  expect_true(all(is.na(old$waves$wave_m)))
  expect_setequal(old$waves$scale, c("motor M03", "motor M36"))
  expect_false(kitsui_round_plan(bc$df2, old)$borrowed)
  # 自己的題庫是空的：自由校準，不借
  empty <- kitsui_round_plan(kitsui_demo("M03", 60, "lan"), bc$fixed)
  expect_equal(empty$scale, "lan M03")
})

test_that("兩個世代的資料都放到同一個題庫時，接成一個矩陣", {
  bc <- borrow_chain()
  df <- dplyr::bind_rows(bc$df2, kitsui_demo("M36", 60, "motor"))
  plan <- kitsui_round_plan(df, bc$fixed)
  expect_equal(plan$scale, c("motor M36", "motor M36"))
  expect_equal(plan$borrowed, c(TRUE, FALSE))
  r <- suppressMessages(kitsui_round(df, bc$fixed, "3"))
  expect_true(r$ok)
  expect_named(r$items, "motor M36")
  expect_equal(nrow(r$data[["motor M36"]]), dplyr::n_distinct(df$visit_id))
  expect_equal(sum(r$log$check == "borrowed bank"), 1)
  # 兩個世代的 visit_id 重複時以中文說明
  dup <- df
  dup$visit_id[dup$cohort == "M36"] <- dup$visit_id[dup$cohort == "M03"][1]
  expect_error(kitsui_matrix(dup, plan$data_scale), "相同的 visit_id", class = "kit_user_error")
})

test_that("新版本記在做它的資料的世代名下：M03 借 M36 題庫做的版本，M36 的資料不用", {
  bc <- borrow_chain()
  vers <- bc$r2$fixed$versions
  expect_true(nrow(vers) > 0)
  expect_equal(unique(vers$scale), "motor M36")
  expect_equal(unique(vers$cohort), "M03")
  expect_true(all(vers$current_id == paste0(vers$item_id, "_r2")))
  it <- vers$item_id[1]
  # 之後 M03 的資料用新版本；M36 的資料還是原來的題號
  m03 <- kitsui_current_ids(kitsui_demo("M03", 60, "motor"), bc$r2$fixed, "motor M36")
  expect_true(paste0(it, "_r2") %in% m03$item_id)
  expect_false(it %in% m03$item_id)
  m36_df <- kitsui_demo("M36", 84, "motor")
  m36 <- kitsui_current_ids(m36_df, bc$r2$fixed, "motor M36")
  expect_identical(m36$item_id, m36_df$item_id)
  r3 <- suppressMessages(kitsui_round(m36_df, bc$r2$fixed, "3"))
  expect_true(r3$ok)
  X <- r3$data[["motor M36"]]
  if (it %in% m36_df$item_id) expect_true(it %in% colnames(X))
  expect_false(any(grepl("_r2$", colnames(X))))
})

test_that("再偏移一次時，新版本從原來的題號做（a2_r3，不是 a2_r2_r3）", {
  sb <- sim_bank()
  theta <- seq(-3, 3, length.out = 1000)
  b2 <- utils::modifyList(sb$betas, list(a2 = 1.5))
  X2 <- kits::kits_sim(theta, b2, prefix = "d", seed = 5)
  r2 <- suppressMessages(kitsui_round(sim_long(X2, 2), sb$r1$fixed, "2"))
  expect_equal(r2$fixed$versions$current_id, "a2_r2")
  b3 <- utils::modifyList(sb$betas, list(a2 = -1.5))
  X3 <- kits::kits_sim(theta, b3, prefix = "e", seed = 6)
  r3 <- suppressMessages(kitsui_round(sim_long(X3, 3), r2$fixed, "3"))
  expect_true(r3$ok)
  expect_equal(r3$fixed$versions$item_id, "a2")
  expect_equal(r3$fixed$versions$current_id, "a2_r3")
  expect_equal(r3$fixed$versions$cohort, "M03")
  expect_true("a2_r3" %in% colnames(r3$data[["sim M03"]]))
})

# checks.csv 只寫英文 ----

# 紀錄（畫面）的 detail 有中文、detail_en 與 fixed$checks 的 detail 都是 ASCII
expect_ascii <- \(x) expect_false(any(grepl("[^ -~]", x)))

test_that("固定檔的 checks.csv 都是英文；畫面的紀錄還是中文", {
  chain <- lan_chain()
  for (r in chain) {
    expect_ascii(r$fixed$checks$detail)
    expect_ascii(r$log$detail_en)
  }
  expect_ascii(round8()$round$fixed$checks$detail)
  expect_ascii(linked()$fixed$checks$detail)
  # 畫面的紀錄：中文
  expect_equal(round8()$round$log$detail, c("自由校準", "自由校準"))
  expect_equal(round8()$round$log$detail_en, c("free calibration", "free calibration"))
  r <- chain[["48"]]
  calib <- dplyr::filter(r$log, check == "calibration")
  expect_match(calib$detail, "^固定校準：固定 [0-9]+ 題$")
  expect_match(calib$detail_en, "^fixed calibration: [0-9]+ items fixed$")
  expect_equal(sub("\\D+([0-9]+).*", "\\1", calib$detail_en),
               sub("\\D+([0-9]+).*", "\\1", calib$detail))
})

test_that("checks.csv 一列對一列：偏移、併分數、新版本；之前回合的列不動", {
  chain <- lan_chain()
  r <- chain[["48"]]
  # 偏移：同一題、同一個距離
  drift <- dplyr::filter(r$log, check == "drift")
  expect_true(nrow(drift) > 0)
  en <- dplyr::filter(r$fixed$checks, check == "drift", round == "48")
  expect_equal(en$item_id, drift$item_id)
  expect_equal(en$detail, drift$detail_en)
  # 中文與英文寫同樣的步驟、距離與界線
  num <- \(x) regmatches(x, gregexpr("[0-9]+(\\.[0-9]+)?", x))
  expect_equal(num(en$detail), num(drift$detail))
  expect_match(en$detail, "^steps? [0-9, ]+ (is|are) [0-9., ]+ logit from the judging line, beyond the limit")
  expect_match(drift$detail, "^第 [0-9、]+ 步離判斷用的線 [0-9.、]+ logit，超過界線 [0-9.]+ logit（2 個殘差標準差，[0-9]+ 個判斷的步驟算的）$")
  # 新版本：本來就是 ASCII
  nv <- dplyr::filter(r$log, check == "new version")
  expect_equal(nv$detail_en, nv$detail)
  # 併分數的中文與英文：test-pipeline_categories.R
  # 之前回合的列（舊固定檔可能是中文）照原樣留著
  old <- chain[["3"]]$fixed
  old$checks <- tibble::tibble(round = "3", scale = "lan M03", item_id = NA_character_,
                               check = "flag", detail = "舊的中文說明")
  r6 <- suppressMessages(kitsui_round(kitsui_demo("M03", 6, "lan"), old, "6"))
  expect_equal(r6$fixed$checks[1, ], old$checks)
  expect_ascii(r6$fixed$checks$detail[-1])
})

test_that("寫出固定檔：checks.csv 是 ASCII，沒有 BOM；讀回來一樣", {
  fixed <- lan_chain()[["48"]]$fixed
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_fixed(fixed, zip_path)
  dir <- withr::local_tempdir()
  utils::unzip(zip_path, exdir = dir, junkpaths = TRUE)
  file <- file.path(dir, "checks.csv")
  bytes <- readBin(file, "raw", file.size(file))
  expect_false(identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf))))
  expect_true(all(bytes < as.raw(0x80)))
  back <- kitsui_read_fixed(zip_path)
  expect_equal(back$checks$detail, fixed$checks$detail)
})

test_that("停下來的原因的英文：kits 的訊息原文；kitsui 自己的訊息用 en", {
  e <- simpleError("Fewer than 2 items")
  expect_equal(kitsui_error_detail_en(e), "kits error, scale stopped: Fewer than 2 items")
  # 兩個世代的 visit_id 重複：中文的錯誤帶英文的 en
  bc <- borrow_chain()
  df <- dplyr::bind_rows(bc$df2, kitsui_demo("M36", 60, "motor"))
  df$visit_id[df$cohort == "M36"] <- df$visit_id[df$cohort == "M03"][1]
  e <- tryCatch(kitsui_round_matrix(df, c("motor M03", "motor M36")), error = \(e) e)
  expect_s3_class(e, "kit_user_error")
  expect_match(kitsui_error_detail(e), "相同的 visit_id")
  expect_equal(kitsui_error_detail_en(e),
               "two cohorts share a visit_id; they cannot go into one response matrix")
  r <- suppressMessages(kitsui_round(df, bc$fixed, "3"))
  ck <- dplyr::filter(r$fixed$checks, check == "error")$detail
  # kits 1.0 的研究物件自己檢查 visit_id：英文是 kits 的訊息
  if (kitsui_has_container()) expect_match(ck, "share a visit_id") else expect_equal(ck, kitsui_error_detail_en(e))
  # 沒有 en 的 kitsui 訊息：一句通用的英文
  plain <- tryCatch(kitDesign::kit_abort("中文"), error = \(e) e)
  expect_ascii(kitsui_error_detail_en(plain))
})

test_that("可固定的題少於幾題：預設依題數 min(5, 題數的一半)，有設定時用設定", {
  expect_equal(kitsui_flag_fixed(NA, 44), 5)
  expect_equal(kitsui_flag_fixed(NA, 10), 5)
  expect_equal(kitsui_flag_fixed(NA, 9), 5)
  expect_equal(kitsui_flag_fixed(NA, 5), 3)
  expect_equal(kitsui_flag_fixed(NA, 4), 2)
  expect_equal(kitsui_flag_fixed(NA, 1), 1)
  expect_equal(kitsui_flag_fixed(5, 4), 5)
  expect_true(is.na(items_flag_fixed(NA)))
  expect_true(is.na(items_flag_fixed(NULL)))
  expect_equal(items_flag_fixed(3), 3)
  # 4 題的量尺，偏移 1 題、可固定 3 題：以前（5）會 flag，現在（2）不會
  betas <- list(a1 = -1, a2 = 0, a3 = 0.5, a4 = 1)
  X1 <- kits::kits_sim(seq(-3, 3, length.out = 1500), betas, seed = 11)
  r1 <- suppressMessages(kitsui_round(sim_long(X1), kitsui_fixed_empty(), "1"))
  X2 <- kits::kits_sim(seq(-3, 3, length.out = 1500), utils::modifyList(betas, list(a4 = 3)),
                       seed = 12)
  r2 <- suppressMessages(kitsui_round(sim_long(X2, 2), r1$fixed, "2"))
  expect_equal(r2$flag_fixed[["sim M03"]], 2)
  expect_false(any(grepl("可固定的題少於", r2$log$detail)))
  r3 <- suppressMessages(kitsui_round(sim_long(X2, 2), r1$fixed, "2", flag_fixed = 5))
  expect_true(any(grepl("可固定的題少於 5 題", r3$log$detail)))
})

test_that("不能判斷偏移（人太少、或能自由校準的題不到 2 題）：題庫的題固定在題庫的值，flag，照常校準", {
  sb <- sim_bank()
  # 只有 20 人：每一步上下都不到 30 人，kits_drift() 判斷不了偏移
  X2 <- kits::kits_sim(seq(-3, 3, length.out = 20), sb$betas, prefix = "k", seed = 7)
  r <- suppressMessages(kitsui_round(sim_long(X2, 2), sb$r1$fixed, "2"))
  expect_true(r$ok)
  expect_null(r$drift[["sim M03"]])
  kept <- dplyr::filter(r$log, check == "drift not judged, kept fixed")
  expect_setequal(kept$item_id, colnames(X2))
  expect_match(kept$detail[1], "上下各有 30 人的步驟只有 [0-9] 個.*不能判斷偏移：固定在題庫的值")
  expect_match(dplyr::filter(r$log, check == "flag")$detail, "不能判斷偏移")
  # 固定的步驟和題庫相同；沒有新版本
  bank <- dplyr::filter(sb$r1$fixed$bank, scale == "sim M03")
  st <- kitsui_item_status(r$items[["sim M03"]], NULL, r$log, bank)
  expect_true(all(st$kind == "kept"))
  expect_true(kitsui_fixed_check(r$items[["sim M03"]], st, bank)$max_diff < 1e-8)
  expect_false("new version" %in% r$log$check)
  expect_true("drift not judged, kept fixed" %in% r$fixed$checks$check)
  # 偏移表、圖的說明
  x <- list(drift = NULL, log = r$log, stopped = FALSE)
  expect_match(items_drift_rows(x)$note, "^沒有偏移表：")

  # 能自由校準的題不到 2 題（kits："Fewer than 2 items of the new data have a 0 score…"）
  X3 <- kits::kits_sim(seq(-3, 3, length.out = 1000), sb$betas, prefix = "m", seed = 9)
  ref <- structure(sb$r1$fixed$bank[c("item_id", "item_score", "beta")], scale = "sim M03")
  expect_error(kits::kits_drift(X3[, "a1", drop = FALSE], ref), "Fewer than 2 items")
  dr <- kitsui_drift_safe(X3[, c("a1", "a2")], ref, kept = "a2")
  expect_null(dr$drift)
  expect_equal(dr$kept, c("a2", "a1"))
  expect_equal(dr$events$check, "drift not judged, kept fixed")
  expect_match(dr$events$detail, "能自由校準的題不到 2 題")
  expect_match(dr$events$detail_en, "^fewer than 2 items")
  # 其他 kits 錯誤不是「不能判斷偏移」
  expect_null(kitsui_drift_unjudged(simpleError("No item of the new data is in `ref`.")))
})

test_that("這一回合不做的量尺：不校準、題庫不動、checks.csv 記 excluded，可以寫出固定檔", {
  sb <- sim_bank()
  df <- dplyr::bind_rows(sim_long(one_item_each(), 2), kitsui_demo("M03", 3, "motor"))
  r <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2", exclude = "sim M03"))
  expect_true(r$ok)
  expect_equal(r$excluded, "sim M03")
  expect_equal(names(r$items), "motor M03")
  ex <- dplyr::filter(r$fixed$checks, check == "excluded")
  expect_equal(ex$scale, "sim M03")
  expect_match(ex$detail, "^left out of this round by the user")
  expect_identical(dplyr::filter(r$fixed$bank, scale == "sim M03"),
                   dplyr::filter(sb$r1$fixed$bank, scale == "sim M03"))
  expect_false(any(r$fixed$waves$scale == "sim M03" & r$fixed$waves$round == "2"))
  # 資料檔照樣記下（這一回合用了它）
  expect_equal(nrow(r$fixed$sources), nrow(sb$r1$fixed$sources) + 1)
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_fixed(r$fixed, zip_path)
  back <- kitsui_read_fixed(zip_path)
  expect_roundtrip(back$checks, r$fixed$checks)
  expect_equal(items_overview(r)$calibration[items_overview(r)$scale == "sim M03"], "這一回合不做")
  expect_equal(items_log_table(r$log)$status[r$log$check == "excluded"], "warn")
  expect_error(kitsui_round(df, sb$r1$fixed, "2", exclude = "lan M03"), "沒有 lan M03",
               class = "kit_user_error")
  expect_error(kitsui_round(df, sb$r1$fixed, "2", exclude = c("sim M03", "motor M03")),
               "沒有量尺可以校準", class = "kit_user_error")
  # 停下來時：說可以改成「這一回合不做」，按鈕不做停下來的資料量尺
  stopped <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2"))
  expect_equal(items_stopped_data(stopped), "sim M03")
  html <- as.character(items_status(stopped, "skip"))
  expect_match(html, "這一回合不做 sim M03，再校準一次")
  expect_error(kitsui_write_fixed(stopped$fixed, zip_path), "這一回合不做",
               class = "kit_user_error")
})

test_that("kits 的英文錯誤：常見的翻成白話中文，原文收在 details 裡", {
  expect_match(kitsui_kits_zh("Every person-wave answered only one item, so CML has no information"),
               "這一回合不做")
  expect_match(kitsui_kits_zh("Column(s) item_score2 of `data` change within a person-wave; x"),
               "同一個列次")
  expect_match(kitsui_kits_zh("No item of the new data is in `ref`."), "沒有共同的題")
  expect_null(kitsui_kits_zh("something else"))
  e <- simpleError("Every person-wave answered only one item, so CML has no information.")
  d <- kitsui_error_detail(e)
  expect_match(d, "^這一回合資訊不足，無法估計（每個列次只剩一題可以估計）。.*kits 的訊息：Every person-wave")
  # checks.csv 仍是 kits 的原文（英文）
  expect_equal(kitsui_error_detail_en(e),
               paste0("insufficient information to estimate (every person-wave has only one item left ",
                      "to estimate), scale stopped: Every person-wave answered only one item, so CML has ",
                      "no information."))
  # 不是資訊不足的錯誤：照舊
  e2 <- simpleError("Column(s) item_score2 of `data` change within a person-wave")
  expect_match(kitsui_error_detail(e2, "sim M03"), "^kits 出錯，這個量尺停下來。同一個列次")
  expect_match(kitsui_error_detail_en(e2), "^kits error, scale stopped: Column")
  html <- as.character(kitsui_error_ui(kitsui_error_detail(e2)))
  expect_match(html, "<code>Column")
  html <- as.character(kitsui_error_ui(d))
  expect_match(html, "<details")
  expect_match(html, "<summary>kits 的原文</summary>")
  expect_match(html, "<code>Every person-wave answered only one item")
  expect_equal(kitsui_error_ui("沒有可固定的題"), "沒有可固定的題")
})

test_that("① 先說：題庫裡沒有這一回合的任何一題", {
  fixed <- lan_chain()[["3"]]$fixed
  d <- kitsui_demo("M03", 6, "lan")
  expect_length(kitsui_note_no_common(d, kitsui_round_plan(d, fixed), fixed), 0)
  d$item_id <- paste0("new_", d$item_id)
  note <- kitsui_note_no_common(d, kitsui_round_plan(d, fixed), fixed)
  expect_match(note, "^lan M03：lan M03 的題庫裡沒有這一回合的任何一題")
})

test_that("資訊不足的 kits 錯誤：哪些算，簡短的原因", {
  no_info <- \(m) kitsui_kits_no_info(m)$zh
  expect_equal(no_info("Every person-wave answered only one item, so CML has no information"),
               "每個列次只剩一題可以估計")
  expect_equal(no_info("At least 2 item steps are needed to calibrate; there are 1."),
               "可以估計的步驟不到 2 個")
  expect_equal(no_info(paste("Fewer than 2 items of the new data have a 0 score and at least two",
                             "scores, so the new data cannot be calibrated.")),
               "能自由校準的題不到 2 題")
  expect_equal(no_info("Only 2 item step(s) have at least `min_n` = 30 persons below and above"),
               "上下各有 30 人的步驟不到 3 個")
  expect_equal(no_info("The Hessian of the calibration is singular"), "人或題太少，算不出標準誤")
  # 資料有問題（要人看）的錯誤不算
  expect_null(kitsui_kits_no_info("Column(s) wave_m of `data` change within a person-wave"))
  expect_null(kitsui_kits_no_info("No item of the new data is in `ref`."))
  expect_null(kitsui_kits_no_info("something else"))
})

test_that("資訊不足停下來：不強迫估計；使用者選「這一回合不做」後 checks.csv 寫原因", {
  sb <- sim_bank()
  df <- dplyr::bind_rows(sim_long(one_item_each(), 2), kitsui_demo("M03", 3, "motor"))
  stopped <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2"))
  # 停下來，沒有自動跳過、沒有改用題庫的值
  expect_equal(stopped$stopped, "sim M03")
  expect_length(stopped$excluded, 0)
  expect_null(stopped$items[["sim M03"]])
  info <- kitsui_no_info_stopped(stopped)
  expect_equal(names(info), "sim M03")
  expect_match(info, "^Every person-wave answered only one item")
  html <- as.character(items_status(stopped, "skip"))
  expect_match(html, "<strong>sim M03</strong>\\s*這一回合資訊不足，無法估計（每個列次只剩一題可以估計）")
  expect_match(html, "按「這一回合不做」跳過這個量尺；題庫與連結不會改變。")
  expect_match(html, "<summary>kits 的原文</summary>")
  expect_match(html, "這一回合不做 sim M03，再校準一次")
  # 使用者選「這一回合不做」：checks.csv 記 excluded，原因是資訊不足
  r <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2", exclude = "sim M03", exclude_info = info))
  expect_true(r$ok)
  ex <- dplyr::filter(r$log, check == "excluded")
  expect_match(ex$detail, "^資訊不足，無法估計：每個列次只剩一題可以估計。這一回合不做（在 ② 選的）")
  expect_match(ex$detail, "kits 的原文：Every person-wave answered only one item")
  ex_en <- dplyr::filter(r$fixed$checks, check == "excluded")
  expect_match(ex_en$detail, paste0("^insufficient information to estimate: every person-wave has only ",
                                    "one item left to estimate; left out of this round by the user"))
  expect_false(any(grepl("[^ -~]", ex_en$detail)))
  expect_identical(dplyr::filter(r$fixed$bank, scale == "sim M03"),
                   dplyr::filter(sb$r1$fixed$bank, scale == "sim M03"))
  # 摘要、量尺一覽、④ 的固定檔說明都寫出原因
  expect_equal(kitsui_excluded_reasons(r$log),
               c("sim M03" = "資訊不足，無法估計：每個列次只剩一題可以估計"))
  note <- as.character(items_excluded_note(r$excluded, r$log))
  expect_match(note, "sim M03 這一回合資訊不足，無法估計（每個列次只剩一題可以估計），已跳過；題庫與連結沒有改變。")
  ov <- items_overview(r)
  expect_equal(ov$calibration[ov$scale == "sim M03"],
               "這一回合不做（資訊不足，無法估計：每個列次只剩一題可以估計）")
  expect_match(as.character(score_fixed_ui(r, "dl")), "sim M03：資訊不足，無法估計")
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_fixed(r$fixed, zip_path)
  back <- kitsui_read_fixed(zip_path)
  expect_match(back$checks$detail[back$checks$check == "excluded"], "^insufficient information")
  # 沒有原因（一般的「這一回合不做」）時照舊
  plain <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2", exclude = "sim M03"))
  expect_match(plain$log$detail[plain$log$check == "excluded"], "^這一回合不做這個量尺")
  expect_equal(unname(kitsui_excluded_reasons(plain$log)), "")
  expect_equal(items_overview(plain)$calibration[items_overview(plain)$scale == "sim M03"], "這一回合不做")
  # 其他原因停下來的量尺不算資訊不足
  expect_length(kitsui_no_info_stopped(list(log = tibble::tibble(
    scale = "a B1", check = "error", detail = "kits 出錯，這個量尺停下來。kits 的訊息：Column(s) x change"
  ), stopped = "a B1", plan = NULL)), 0)
})

test_that("TDCYP：tsupport B82 第二回合（24）資訊不足停下來，選「這一回合不做」後產生固定檔", {
  path <- "/Users/jiewentsai/Documents/ClaudePlayMac/lab20261030_kitsui/lab1031/work/kits_input/tdcyp_jsq_kits.csv.gz"
  skip_if_not(file.exists(path))
  all <- kitsui_read_uploads(data.frame(name = basename(path), datapath = path))$data
  ids <- withr::with_seed(1, all |>
    dplyr::filter(cohort %in% c("B82", "B85")) |>
    dplyr::distinct(cohort, subj_id) |>
    dplyr::group_by(cohort) |>
    dplyr::slice_sample(n = 250) |>
    dplyr::ungroup())
  d <- dplyr::semi_join(all, ids, by = c("cohort", "subj_id"))
  r1 <- suppressMessages(kitsui_round(dplyr::filter(d, wave_m %in% c(0, 12)), kitsui_fixed_empty(), "R1"))
  expect_true(r1$ok)
  d2 <- dplyr::filter(d, wave_m == 24)
  r2 <- suppressMessages(kitsui_round(d2, r1$fixed, "R2"))
  expect_equal(r2$stopped, "tsupport B82")
  err <- dplyr::filter(r2$log, check == "error")
  expect_match(err$detail, "^tsupport B82 這一回合資訊不足，無法估計（")
  info <- kitsui_no_info_stopped(r2)
  expect_equal(names(info), "tsupport B82")
  r2b <- suppressMessages(kitsui_round(d2, r1$fixed, "R2", exclude = names(info), exclude_info = info))
  expect_true(r2b$ok)
  expect_match(r2b$fixed$checks$detail[r2b$fixed$checks$check == "excluded"],
               "^insufficient information to estimate: ")
  expect_identical(dplyr::filter(r2b$fixed$bank, scale == "tsupport B82"),
                   dplyr::filter(r1$fixed$bank, scale == "tsupport B82"))
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_fixed(r2b$fixed, zip_path)
  expect_true(file.exists(zip_path))
})

test_that("flag 的規則：剛好在門檻上不標記；比例的分母是已判斷的題數（突變 U03、U04、U05）", {
  # 偏移 1 題、已判斷 5 題：max(1, 0.2 * 5) = 1，剛好等於，不標記
  expect_false(kitsui_flag_rule(1, 5, 10, 0.2, 5)[["many"]])
  expect_true(kitsui_flag_rule(2, 5, 10, 0.2, 5)[["many"]])
  # 分母是已判斷的題數：偏移 2 題、已判斷 10 題、可固定 8 題 -> 2 不大於 2，不標記
  expect_false(kitsui_flag_rule(2, 10, 8, 0.2, 5)[["many"]])
  # 可固定的題剛好等於 flag_fixed：不標記；少 1 題才標記
  expect_false(kitsui_flag_rule(0, 10, 5, 0.2, 5)[["few"]])
  expect_true(kitsui_flag_rule(0, 10, 4, 0.2, 5)[["few"]])
})

test_that("kits 的估計診斷是 warn 時，紀錄和 checks.csv 有 estimate warning，狀態是 warn", {
  # M03 lan 只有 3、36、48 個月：兩群題本只靠 lanc01 連在一起，分數又不重疊，SE 上千
  df <- kitsui_demo("M03", c(3, 36, 48), "lan")
  r <- suppressMessages(kitsui_round(df, kitsui_fixed_empty(), "1"))
  ew <- dplyr::filter(r$log, check == "estimate warning")
  expect_identical(unique(ew$scale), "lan M03")
  expect_match(ew$detail_en, "^kits estimation diagnostic: extreme estimates: largest SE")
  expect_true("estimate warning" %in% r$fixed$checks$check)
  expect_identical(items_log_table(ew)$status, rep("warn", nrow(ew)))
  expect_match(items_attention_points(r)[1], "lan M03")
  # 連得好的資料沒有這一列
  ok <- suppressMessages(kitsui_round(kitsui_demo("M03", c(3, 6, 12), "lan"), kitsui_fixed_empty(), "1"))
  expect_false("estimate warning" %in% ok$log$check)
})

test_that("沒有可固定的題而停下來的量尺：偏移照樣看得到（和 0.9.9 相同），題目參數沒有", {
  skip_if_not(kitsui_has_container())
  sb <- sim_bank()
  X2 <- kits::kits_sim(seq(-3, 3, length.out = 1000), sb$betas, prefix = "g", seed = 21)
  df <- sim_long(X2, 2)
  # kits 的偏移判斷改成每一題都偏移：沒有題可以固定
  real <- get("study_drift_safe", envir = asNamespace("kits"))
  testthat::local_mocked_bindings(study_drift_safe = function(X, ref, kept, settings) {
    d <- real(X, ref, kept, settings)
    if (!is.null(d$drift)) {
      d$drift$items$drift <- TRUE
      d$drift$fix <- d$drift$fix[0, , drop = FALSE]
    }
    d
  }, .package = "kits")
  r <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2"))
  expect_false(r$ok)
  expect_equal(r$stopped, "sim M03")
  expect_s3_class(r$drift[["sim M03"]], "kits_drift")
  expect_null(r$items[["sim M03"]])
  expect_null(r$data[["sim M03"]])
  expect_match(r$log$detail[r$log$check == "stop"], "沒有可固定的題")
  # 偏移題的說明是 kitsUI 的中文（寫拿掉的步驟）
  expect_true(all(r$log$detail[r$log$check == "drift"] != ""))
  expect_equal(sum(r$log$check == "drift"), 12)
})
