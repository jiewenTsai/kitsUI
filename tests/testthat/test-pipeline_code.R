# 在暫存資料夾跑一段產生的程式碼，回傳它的環境
run_code <- function(code, dir) {
  withr::local_dir(dir)
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = code), envir = env))
  env
}

# 固定檔寫出時連研究物件（study.rds）一起存（④ 下載的樣子）
write_study_zip <- function(fixed, path) {
  kitsui_write_fixed(fixed, path, study = kitsui_fixed_to_kits(fixed))
  path
}

test_that("一回合的程式碼：第一回合（新的研究）與之後的回合（讀 study.rds）都能跑，結果和 app 相同", {
  chain <- lan_chain()
  dir <- withr::local_tempdir()
  readr::write_csv(kitsui_demo("M03", 3, "lan"), file.path(dir, "w3.csv"))
  code <- kitsui_code_round("lan M03", "3", data_file = "w3.csv")
  expect_match(code, 'st <- kits(reference = "M03")', fixed = TRUE)
  expect_false(grepl("drift", code))
  env <- run_code(code, dir)
  expect_equal(coef(env$item), coef(chain[["3"]]$items[["lan M03"]]), ignore_attr = TRUE)

  f6 <- chain[["6"]]$fixed
  zip6 <- write_study_zip(f6, file.path(dir, "fixed_6.zip"))
  readr::write_csv(kitsui_demo("M03", 12, "lan"), file.path(dir, "w12.csv"))
  code <- kitsui_code_round("lan M03", "12", f6, "fixed_6.zip", data_file = "w12.csv",
                            study_entry = kitsui_zip_study_entry(zip6))
  expect_match(code, 'readRDS(gzcon(unz("fixed_6.zip", "study.rds")))', fixed = TRUE)
  env <- run_code(code, dir)
  want <- chain[["12"]]$items[["lan M03"]]
  expect_equal(coef(env$item), coef(want), ignore_attr = TRUE)
  expect_equal(env$drift$items$drift, chain[["12"]]$drift[["lan M03"]]$items$drift)
  # 舊的固定檔（沒有 study.rds）：用 kitsUI 從 csv 組回來，結果一樣
  kitsui_write_fixed(f6, file.path(dir, "old_6.zip"))
  expect_null(kitsui_zip_study_entry(file.path(dir, "old_6.zip")))
  code <- kitsui_code_round("lan M03", "12", f6, "old_6.zip", data_file = "w12.csv",
                            study_entry = NULL)
  expect_match(code, 'kitsui_read_study("old_6.zip")', fixed = TRUE)
  env <- run_code(code, dir)
  expect_equal(coef(env$item), coef(want), ignore_attr = TRUE)
})

test_that("連結與評分的程式碼接在一回合之後能跑：連結、分數、題目表、對照表都和 app 相同", {
  r8 <- round8()
  lk <- linked()
  dir <- withr::local_tempdir()
  f48 <- lan_chain()[["48"]]$fixed
  write_study_zip(f48, file.path(dir, "fixed_48.zip"))
  readr::write_csv(r8$df, file.path(dir, "r8.csv"))
  links_code <- kitsui_code_links(lk$fixed)
  expect_match(links_code, 'st <- update(st, anchors = FALSE, link = "lan M36")', fixed = TRUE)
  expect_match(links_code, 'filter(key == "gsed2406")', fixed = TRUE)
  expect_match(links_code, 'coef(links[["D"]])', fixed = TRUE)
  code <- c(
    kitsui_code_round("lan M36", "r8", f48, "fixed_48.zip", data_file = "r8.csv"),
    links_code,
    kitsui_code_score("lan M36")
  )
  env <- run_code(paste(code, collapse = "\n"), dir)
  expect_equal(coef(env$item), coef(r8$round$items[["lan M36"]]), ignore_attr = TRUE)
  expect_equal(coef(env$links$D), coef(lk$D))
  expect_equal(coef(env$links[["lan M36"]]), coef(lk$internal))
  sc <- kitsui_score(r8$round, r8$df, lk$fixed)
  m36 <- sc$scores[sc$scores$cohort == "M36", ]
  at <- match(m36$visit_id, env$scores$visit_id)
  expect_equal(env$scores$score[at], m36$d_score)
  expect_equal(env$scores$theta[at], m36$ability)
  tab <- kitsui_item_table(r8$round, r8$df, lk$fixed, "lan M36")
  it <- env$item_table[match(tab$item_id, env$item_table$item_id), ]
  expect_equal(it$threshold, tab$D)
  expect_equal(it$age50, tab$age50)
  # 分數對照表：和 app 的對照表逐列相同
  links <- kitsui_links(lk$fixed)
  raw <- kitsui_raw_table(sc$own[["lan M36"]],
                          kitsui_path_links(lk$fixed, links, "lan M36"),
                          kitsui_path_links(lk$fixed, links, "lan M36", stage = "internal"))
  expect_equal(env$raw_table$score, raw$d_score)
  expect_equal(env$raw_table$se_total, raw$se_total)
  expect_equal(env$raw_table$theta_ref, raw$ability_linked)
  # 之前回合做的連結已經在研究裡：只寫 kits_linking()，不再做
  again <- kitsui_code_links(lk$fixed, earlier = c("lan M36", "D"))
  expect_false(grepl("update(st, anchors", again, fixed = TRUE))
  expect_match(again, "links <- kits_linking(st)", fixed = TRUE)
})

test_that("研究的 study.rds 在 zip 裡的路徑：根目錄或唯一的一層資料夾；沒有時 NULL", {
  dir <- withr::local_tempdir()
  f <- lan_chain()[["3"]]$fixed
  expect_equal(kitsui_zip_study_entry(write_study_zip(f, file.path(dir, "a.zip"))), "study.rds")
  kitsui_write_fixed(f, file.path(dir, "b.zip"))
  expect_null(kitsui_zip_study_entry(file.path(dir, "b.zip")))
  expect_null(kitsui_zip_study_entry(file.path(dir, "no.zip")))
})

test_that("兩個世代垂直連結三個版本的程式碼能跑，和 app 的點相同", {
  wide <- two_cohorts_linked()
  r <- wide$round
  code <- kitsui_code_vertical("lan")
  expect_match(code, 'as.data.frame(what = "vertical", newdata = responses)', fixed = TRUE)
  env <- new.env(parent = globalenv())
  env$st <- kitsui_fixed_to_kits(wide$fixed)
  env$responses <- wide$df
  out <- eval(parse(text = paste("library(kits)", "library(dplyr)", "library(ggplot2)", code,
                                 sep = "\n")), envir = env)
  expect_s3_class(out, "ggplot")
  v <- kitsui_verticals(r, wide$df, wide$fixed, "lan")
  for (stage in names(KITSUI_VERTICAL_STAGES)) {
    app <- v[[stage]]$table
    got <- env$v[env$v$stage == stage, ]
    key <- \(x) paste(x$cohort, x$wave_m, x$source)
    at <- match(key(app), key(got))
    expect_false(anyNA(at))
    expect_equal(got$median[at], app$median, tolerance = 1e-10)
    expect_equal(got$P25[at], app$P25, tolerance = 1e-10)
    expect_equal(got$P75[at], app$P75, tolerance = 1e-10)
  }
  only <- kitsui_code_vertical("lan", "none")
  expect_match(only, 'stage %in% "none"', fixed = TRUE)
})

test_that("① 的程式碼能跑：示範資料選波次、一個量尺的作答設計與檢查", {
  code <- kitsui_code_data("lan M03", waves = c("3", "6"))
  expect_match(code, "filter\\(wave_m %in% c\\(3, 6\\)\\)")
  env <- run_code(code, withr::local_tempdir())
  expect_s3_class(env$resp, "kits_resp")
  expect_setequal(unique(env$responses$wave_m), c(3, 6))
  up <- kitsui_code_data("lan M03", "my data.csv", "12")
  expect_match(up, 'read_csv\\("my data.csv"\\) \\|>\n  filter\\(wave_m %in% 12\\)')
})

test_that("① 的程式碼帶通過步驟：作答設計圖的通過比例和 app 相同；都是 1 時不變", {
  steps <- c(lana01 = 2L, lana02 = 1L, lana05 = 2L)
  code <- kitsui_code_data("lan M03", waves = c("3", "6"), steps = steps)
  expect_match(code, "steps <- c\\(\n  lana01 = 2, lana05 = 2\n\\)")
  expect_match(code, "autoplot(resp_pass)\nkits_check(resp = resp)", fixed = TRUE)
  expect_true(all(nchar(strsplit(code, "\n")[[1]]) <= 100))
  env <- run_code(code, withr::local_tempdir())
  app <- kitsui_resp_pass(env$resp, steps)
  expect_equal(env$resp_pass, app, ignore_attr = TRUE)
  z <- \(r) {
    d <- ggplot2::autoplot(r)$data
    d$pass[d$item_id == "lana01"]
  }
  expect_equal(z(env$resp_pass), z(app))
  expect_false(identical(z(env$resp_pass), z(env$resp)))
  # 都是 1（或沒有通過步驟）時和原來的程式一樣
  plain <- kitsui_code_data("lan M03", waves = c("3", "6"))
  expect_identical(kitsui_code_data("lan M03", waves = c("3", "6"), steps = c(lana01 = 1L)),
                   plain)
  expect_identical(kitsui_code_data("lan M03", waves = c("3", "6"),
                                    steps = kitsui_steps_vec(NULL)), plain)
})

test_that("① 的程式碼：好幾個檔案一起讀（readr 接起來），和 app 讀的相同", {
  dir <- withr::local_tempdir()
  a <- kitsui_demo("M03", 3, "lan")
  b <- kitsui_demo("M36", 36, "lan")
  readr::write_csv(a, file.path(dir, "m03.csv"))
  readr::write_csv(b, file.path(dir, "m36.csv.gz"))
  code <- kitsui_code_data("lan M36", c("m03.csv", "m36.csv.gz"), c("3", "36"))
  expect_match(code, 'read_csv\\(c\\(\n  "m03.csv",\n  "m36.csv.gz"\n\\)\\)')
  env <- run_code(code, dir)
  expect_s3_class(env$resp, "kits_resp")
  files <- data.frame(name = c("m03.csv", "m36.csv.gz"),
                      datapath = file.path(dir, c("m03.csv", "m36.csv.gz")))
  up <- kitsui_read_uploads(files)
  expect_equal(nrow(env$responses), nrow(up$data))
  expect_equal(env$responses$item_score, up$data$item_score)
})

test_that("借用另一世代題庫的一回合的程式碼能跑，結果和 app 相同", {
  bc <- borrow_chain()
  dir <- withr::local_tempdir()
  write_study_zip(bc$fixed, file.path(dir, "fixed_1.zip"))
  readr::write_csv(bc$df2, file.path(dir, "m60.csv"))
  r2 <- bc$r2
  code <- kitsui_code_round("motor M36", "2", bc$fixed, "fixed_1.zip", data_file = "m60.csv")
  expect_match(code, 'scales[["motor M36"]]', fixed = TRUE)
  env <- run_code(code, dir)
  expect_equal(coef(env$item), coef(r2$items[["motor M36"]]), ignore_attr = TRUE)
  # 手動選題庫、這一回合不做、flag 的條件：寫成 tibble 與 settings 交給 update()
  code <- kitsui_code_round("motor M36", "2", bc$fixed, "fixed_1.zip", data_file = "m60.csv",
                            bank_choice = c("motor M03" = "motor M36"), exclude = "lan M03",
                            flag_share = 0.3)
  expect_match(code, 'bank <- tibble(\n  domain = "motor",\n  cohort = "M03",\n  bank_cohort = "M36"\n)',
               fixed = TRUE)
  expect_match(code, "exclude = exclude", fixed = TRUE)
  expect_match(code, "flag_share = 0.3, flag_fixed = NA", fixed = TRUE)
  expect_no_error(parse(text = code))
})

test_that("程式照勾到的世代 × 波次選資料（只勾 M03 36 時不帶進 M36 36），和 app 相同", {
  # 示範資料的程式讀 kitm03、kitm36 的全部作答，所以 app 這邊也用全部
  data <- dplyr::bind_rows(kits::kitm03$responses, kits::kitm36$responses)
  sel <- kitsui_data_select(data, c("M03 3", "M03 36"))
  expect_setequal(unique(sel$df$cohort), "M03")
  code <- kitsui_code_data("lan M03", picks = sel$picks)
  expect_match(code, 'picks <- tibble\\(\n  cohort = c\\("M03", "M03"\\)')
  expect_match(code, "semi_join\\(picks, by")
  expect_false(grepl("filter\\(wave_m", code))
  env <- run_code(code, withr::local_tempdir())
  expect_equal(nrow(env$responses), nrow(sel$df))
  expect_setequal(unique(env$responses$cohort), "M03")
  # 一回合的程式：同樣的選法（全部領域交給 kits），lan M03 的結果和 app 相同
  r <- suppressMessages(kitsui_round(sel$df, kitsui_fixed_empty(), "1"))
  code <- kitsui_code_round("lan M03", "1", picks = sel$picks)
  if (isTRUE(r$ok)) {
    env <- run_code(code, withr::local_tempdir())
    expect_equal(coef(env$item)$beta, coef(r$items[["lan M03"]])$beta)
  } else {
    # 有量尺停下來時 kits 整輪停下，程式也一樣停下（app 請使用者先不做它）
    expect_error(run_code(code, withr::local_tempdir()), class = "kits_error_round")
  }
  # 沒有 picks 時照舊照波次選
  expect_match(kitsui_code_data("lan M03", waves = 3), "filter\\(wave_m %in% 3\\)")
})

test_that("題目表的程式帶這一回合改的通過步驟（update(st, steps = )），和 app 的題目表相同", {
  r8 <- round8()
  lk <- linked()
  dir <- withr::local_tempdir()
  f48 <- lan_chain()[["48"]]$fixed
  write_study_zip(f48, file.path(dir, "fixed_48.zip"))
  readr::write_csv(r8$df, file.path(dir, "r8.csv"))
  steps <- c(lanb08 = 2L, lanb09 = 3L, lanc01 = 2L)
  changed <- kitsui_code_step_changes(lk$fixed, steps)
  expect_equal(changed, steps)
  score <- kitsui_code_score("lan M36", changed)
  expect_match(score, "steps <- c(\n  lanb08 = 2, lanb09 = 3, lanc01 = 2\n)", fixed = TRUE)
  expect_match(score, "st <- update(st, steps = steps)", fixed = TRUE)
  code <- c(kitsui_code_round("lan M36", "r8", f48, "fixed_48.zip", data_file = "r8.csv"),
            kitsui_code_links(lk$fixed), score)
  env <- run_code(paste(code, collapse = "\n"), dir)
  tab <- kitsui_item_table(r8$round, r8$df, lk$fixed, "lan M36", steps = steps)
  it <- env$item_table[match(tab$item_id, env$item_table$item_id), ]
  expect_equal(it$threshold, tab$D)
  expect_equal(it$age50, tab$age50)
  expect_equal(it$step, as.integer(tab$step))
  # 沒有改：不寫；改回 1 也算改
  done <- kitsui_fixed_pass_steps(lk$fixed, steps, "r8")
  expect_null(kitsui_code_step_changes(done, steps))
  expect_equal(kitsui_code_step_changes(done, c(lanb08 = 1L)),
               c(lanb08 = 1L, lanb09 = 1L, lanc01 = 1L))
  # 很多題：一行放幾題，每行不超過 100 字
  many <- stats::setNames(rep(3L, 30), sprintf("cogD%02d_r12", 1:30))
  lines <- strsplit(kitsui_code_score("lan M36", many), "\n")[[1]]
  expect_true(all(nchar(lines) <= 100))
  expect_no_error(parse(text = kitsui_code_steps(many)))
  expect_null(kitsui_code_steps(1))
})

test_that("分數類別有問題的題：kits 在 update() 裡處理，程式的結果和 app 相同", {
  # a1 併分數照常判斷偏移；a2 沒有 0 分固定在題庫的值；新題 n1 沒有 0 分拿掉
  sb <- sim_bank()
  betas <- c(sb$betas, list(n1 = c(-1, 0, 1)))
  X2 <- kits::kits_sim(seq(-3, 3, length.out = 1000), betas, prefix = "g", seed = 15)
  X2[X2[, "a1"] == 1, "a1"] <- 2L
  X2[, "a2"] <- X2[, "a2"] + 1L
  X2[X2[, "n1"] == 0, "n1"] <- 1L
  df <- sim_long(X2, 2)
  r2 <- suppressMessages(kitsui_round(df, sb$r1$fixed, "2"))
  expect_true(r2$ok)
  dir <- withr::local_tempdir()
  readr::write_csv(df, file.path(dir, "sim.csv"))
  write_study_zip(sb$r1$fixed, file.path(dir, "fixed_1.zip"))
  code <- kitsui_code_round("sim M03", "2", sb$r1$fixed, "fixed_1.zip", data_file = "sim.csv")
  env <- run_code(code, dir)
  expect_equal(coef(env$item), coef(r2$items[["sim M03"]]), ignore_attr = TRUE)
  dr <- r2$drift[["sim M03"]]$items
  expect_equal(env$drift$items$drift, dr$drift)
})

test_that("產生的程式每行不超過 70 欄（app 不用自動斷行）；只用 kits 匯出的函數", {
  lk <- linked()
  code <- c(
    kitsui_code_data("lan M03", waves = c("3", "6"), steps = c(lana01 = 2L)),
    kitsui_code_drift_plot(kitsui_code_round("lan M03", "12", lan_chain()[["6"]]$fixed,
                                             waves = 12, bank_choice = c("motor M03" = "motor M36"),
                                             exclude = "lan M36", flag_share = 0.3)),
    kitsui_code_links(lk$fixed),
    kitsui_code_score("lan M36", c(lanb08 = 2L, lanb09 = 3L)),
    kitsui_code_vertical("lan")
  )
  lines <- strsplit(paste(code, collapse = "\n"), "\n")[[1]]
  expect_true(all(nchar(lines, type = "width") <= 70), info = lines[nchar(lines, "width") > 70])
  # 使用者裝的 kits 1.0 只有匯出的函數
  calls <- unique(unlist(regmatches(lines, gregexpr("kits_[a-z_]+(?=\\()", lines, perl = TRUE))))
  expect_true(all(calls %in% getNamespaceExports("kits")),
              info = paste(setdiff(calls, getNamespaceExports("kits")), collapse = ", "))
  expect_false(any(grepl("^plot\\(", lines)))
})
