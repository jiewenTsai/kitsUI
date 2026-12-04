# 分數檔（每人一列，構面_波次_wle、構面_波次_se）：信度、Var(WLE)、SI 的誤差變異數、LGM 語法

sim_scorefile <- function(n = 400) {
  set.seed(21)
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = c(-0.5, 0.5), a6 = c(-1.5, 0.3))
  i <- stats::rnorm(n, 0, 0.9)
  s <- stats::rnorm(n, 0.5, 0.25)
  out <- list(id = sprintf("c%03d", seq_len(n)))
  rel <- numeric(0)
  for (t in 0:2) {
    th <- i + s * t + stats::rnorm(n, 0, 0.3)
    X <- kits::kits_sim(th, betas, seed = 10 + t)
    item <- kits::kits_item(X)
    sj <- kits::kits_subj(X, item)
    out[[sprintf("lan_t%d_wle", t + 1)]] <- sj$theta
    out[[sprintf("lan_t%d_se", t + 1)]] <- sj$se
    rel <- c(rel, kits::kits_marginal_rel(X, item)$bechger)
  }
  list(df = tibble::as_tibble(out), rel = rel)
}

test_that("猜欄位：構面、波次、分數、SE；沒有 SE 時 NA；構面_eap 是一波；遺漏值代碼與 id", {
  df <- tibble::tibble(id = 1:3, lan_t1_wle = 1:3 / 2, lan_t1_se = 0.5, lan_t2_wle = 1:3, lan_t2_se = 0.4,
                       mot_t1_wle = 0, mot_t1_se = 0.6)
  m <- kitsui_scorefile_map(df)
  expect_equal(m$map$domain, c("lan", "lan", "mot"))
  expect_equal(m$map$wave, c("t1", "t2", "t1"))
  expect_equal(m$waves, c("t1", "t2"))
  expect_equal(m$id, "id")
  expect_length(m$problems, 0)
  expect_true(is.na(kitsui_scorefile_map(dplyr::select(df, -lan_t2_se))$map$se[2]))
  expect_match(kitsui_scorefile_check(df, dplyr::mutate(m$map, score = c("lan_t1_wle", "lan_t1_wle", "x"))),
               "選了兩次", all = FALSE)
  expect_match(kitsui_scorefile_check(dplyr::mutate(df, lan_t1_se = "a"), m$map), "lan_t1_se 不是數字",
               all = FALSE)
  expect_match(kitsui_scorefile_map(tibble::tibble(id = 1, x = 2))$problems, "還沒有選")
  # KIT 的 IRT 檔：構面_eap、release_id、9999 是遺漏
  kit <- data.frame(release_id = c("a", "b", "c"), cog_eap = c(1, 9999, 2), lan_eap = c(0.5, 1, 9999))
  g <- kitsui_scorefile_guess(kit)
  expect_equal(g$map$score, c("cog_eap", "lan_eap"))
  expect_equal(unique(g$map$wave), "t1")
  expect_equal(g$id, "release_id")
  expect_equal(g$kind, "eap")
  expect_equal(g$codes, 9999)
  # 幾個波次合在一起：構面_eap_波次
  merged <- data.frame(release_id = "a", cog_eap_w03 = 1, cog_eap_w06 = 2, cog_se_w06 = 0.3)
  gm <- kitsui_scorefile_guess(merged)
  expect_equal(gm$map$wave, c("w03", "w06"))
  expect_equal(gm$map$se, c(NA, "cog_se_w06"))
  expect_equal(kitsui_scorefile_times(c("w03", "w06", "w12")), c(3, 6, 12))
  expect_equal(kitsui_scorefile_times(c("t1", "t2")), c(0, 1))
  expect_equal(kitsui_scorefile_times(c("pre", "post")), c(0, 1))
  clean <- kitsui_scorefile_recode(kit, g$map, kitsui_parse_codes("9999, -9"))
  expect_equal(clean$cog_eap, c(1, NA, 2))
  info <- kitsui_scorefile_info(clean, g$map, c(0.8, NA))
  expect_equal(info$source, c("input", "none"))
  expect_true(is.na(info$error_var[2]))
})

test_that("信度：只用填的，沒填的不代入分離信度（分離信度只當參考）；誤差變異數 = (1 - 信度) × Var(WLE)", {
  d <- sim_scorefile()
  m <- kitsui_scorefile_map(d$df)
  info <- kitsui_scorefile_info(d$df, m$map, c(d$rel[1], NA, d$rel[3]))
  x <- d$df$lan_t2_wle
  expect_equal(info$var_score[2], var(x))
  expect_equal(info$separation[2], 1 - mean(d$df$lan_t2_se^2) / var(x))
  expect_equal(info$source, c("input", "none", "input"))
  expect_equal(info$reliability, c(d$rel[1], NA, d$rel[3]))
  expect_equal(info$error_var, (1 - info$reliability) * info$var_score)
  expect_true(is.na(info$error_var[2]))
  # 填的不在 0 到 1 之間時不用，source 寫 invalid（不是 none：使用者填過）
  bad <- kitsui_scorefile_info(d$df, m$map, c(1.5, NA, -1))
  expect_equal(bad$source, c("invalid", "none", "invalid"))
  expect_true(all(is.na(bad$reliability)))
})

test_that("時間：空著的補預設值並說出來；重複或沒有由早到晚時不能用", {
  ok <- kitsui_scorefile_time_check(c(0, NA, 2, 3), paste0("t", 1:4))
  expect_equal(ok$times, c(0, 1, 2, 3))
  expect_equal(ok$notes, "t2 沒有填時間，暫時用 1。")
  expect_length(ok$problems, 0)
  bad <- kitsui_scorefile_time_check(c(0, NA, 0, 3), paste0("t", 1:4))
  expect_match(bad$problems, "由早到晚、不能重複")
  expect_match(bad$problems, "0、1、0、3")
  expect_length(kitsui_scorefile_time_check(c(3, 1), c("a", "b"))$problems, 1)
})

test_that("lavaan 的 LGM：每一波的分數直接當觀察變項（不做 SI），不需要信度也能跑", {
  skip_if_not_installed("lavaan")
  d <- sim_scorefile()
  m <- kitsui_scorefile_map(d$df)
  code <- kitsui_scorefile_lavaan(m$map, c(0, 1, 2))
  expect_match(code, "i =~ 1*lan_t1_wle + 1*lan_t2_wle + 1*lan_t3_wle", fixed = TRUE)
  expect_match(code, "s =~ 0*lan_t1_wle + 1*lan_t2_wle + 2*lan_t3_wle", fixed = TRUE)
  expect_false(grepl("~~", code, fixed = TRUE))
  expect_match(code, "不做信度校正", fixed = TRUE)
  expect_true(all(nchar(strsplit(code, "\n")[[1]], type = "width") <= 70))
  dir <- withr::local_tempdir()
  readr::write_csv(d$df, file.path(dir, "scores.csv"))
  env <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(suppressWarnings(capture.output(eval(parse(text = code), envir = env)))))
  expect_true(lavaan::lavInspect(env$fit_lan, "converged"))
  pe <- lavaan::parameterEstimates(env$fit_lan)
  expect_gt(pe$est[pe$lhs == "s" & pe$op == "~1"], 0.3)
  # 殘差變異數自由估計：每一波都是正的（測量誤差在這裡）
  resid <- pe$est[pe$op == "~~" & pe$lhs == pe$rhs & grepl("_wle$", pe$lhs)]
  expect_length(resid, 3)
  expect_true(all(resid > 0))
  # 時間不等距
  expect_match(kitsui_scorefile_lavaan(m$map, c(36, 48, 72)), "s =~ 36*lan_t1_wle + 48*lan_t2_wle + 72*lan_t3_wle",
               fixed = TRUE)
  # 遺漏值代碼：腳本裡分數欄的代碼換成 NA
  coded <- kitsui_scorefile_lavaan(m$map, c(0, 1, 2), codes = c(-9, 99))
  expect_match(coded, 'cols <- c("lan_t1_wle", "lan_t2_wle", "lan_t3_wle")', fixed = TRUE)
  expect_match(coded, "x %in% c(-9, 99)", fixed = TRUE)
  expect_match(kitsui_scorefile_lavaan(m$map, c(0, 1, 2), "s.sav"), 'haven::read_sav("s.sav")', fixed = TRUE)
})

test_that("Mplus：MplusAutomation 的腳本，短欄名 D1T1，和 lgm.R 相同的模式；少於 3 波的構面沒有模式", {
  d <- sim_scorefile(200)
  df <- d$df
  df$mot_t1_wle <- df$lan_t1_wle
  df$mot_t1_se <- df$lan_t1_se
  df$lan_t3_wle[1:5] <- -9
  m <- kitsui_scorefile_map(df)
  code <- kitsui_scorefile_mplus(m$map, c(0, 1, 2), codes = -9)
  expect_match(code, "library(MplusAutomation)", fixed = TRUE)
  expect_match(code, 'D1T2 = as.numeric(scores[["lan_t2_wle"]]),', fixed = TRUE)
  expect_match(code, 'D2T1 = as.numeric(scores[["mot_t1_wle"]])', fixed = TRUE)
  expect_match(code, 'MODEL = "i s | D1T1@0 D1T2@1 D1T3@2;"', fixed = TRUE)
  expect_match(code, 'modelout = "lgm_D1.inp"', fixed = TRUE)
  # mot 只有 1 波：沒有成長模式
  expect_false(grepl("lgm_D2", code, fixed = TRUE))
  expect_match(kitsui_scorefile_lavaan(m$map, c(0, 1, 2)), "# mot：只有 1 波，線性成長模式至少要 3 波", fixed = TRUE)
  # 不跑 Mplus（run = 0L）：寫出的輸入檔與資料檔
  skip_if_not_installed("MplusAutomation")
  dir <- withr::local_tempdir()
  readr::write_csv(df, file.path(dir, "scores.csv"))
  env <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(suppressWarnings(capture.output(
    eval(parse(text = sub("run = 1L", "run = 0L", code, fixed = TRUE)), envir = env)))))
  expect_true(all(is.na(env$mplus_data$D1T3[1:5])))
  inp <- readLines(file.path(dir, "lgm_D1.inp"))
  expect_true(any(grepl("i s | D1T1@0 D1T2@1 D1T3@2;", inp, fixed = TRUE)))
  expect_true(any(grepl("MISSING", inp, fixed = TRUE)))
  expect_true(all(!grepl("[^\x01-\x7e]", inp)))
})

test_that("分數檔的方法段落：LGM、不做信度校正、FIML、lavaan", {
  meth <- kitsui_scorefile_method(c(0, 1, 2))
  expect_match(meth$zh, "時間係數是 0、1、2。", fixed = TRUE)
  expect_match(meth$zh, "因此不做信度校正", fixed = TRUE)
  expect_match(meth$en, "no reliability correction was applied", fixed = TRUE)
  expect_false(grepl("Wright & Masters|Savalei", paste(c(meth$zh, meth$en, meth$refs), collapse = " ")))
  expect_false(grepl("；", meth$zh))
})

test_that("測驗資訊分頁：上傳分數檔，填信度與時間，表、語法、zip 都出得來", {
  d <- sim_scorefile(120)
  path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(d$df, path)
  shiny::testServer(mod_testinfo_server, args = list(simple = shiny::reactiveVal(NULL)), {
    session$setInputs(source = "file", file = data.frame(name = "scores.csv", datapath = path))
    expect_match(output$file_inputs$html, "先猜了 3 個分數欄", fixed = TRUE)
    expect_match(output$file_inputs$html, "lan_t3_wle", fixed = TRUE)
    session$setInputs(map_dom_1 = "lan", map_wave_1 = "t1", map_score_1 = "lan_t1_wle", map_se_1 = "lan_t1_se",
                      map_dom_2 = "lan", map_wave_2 = "t2", map_score_2 = "lan_t2_wle", map_se_2 = "lan_t2_se",
                      map_dom_3 = "lan", map_wave_3 = "t3", map_score_3 = "lan_t3_wle", map_se_3 = "lan_t3_se",
                      id_col = "id", codes = "", kind = "wle")
    expect_match(output$rel_inputs$html, "所以這裡不會自動代入", fixed = TRUE)
    k <- \(...) scorefile_key(...)
    do.call(session$setInputs, stats::setNames(list(0.6, NA, 0.55, 0, 1, 3),
                                               c(k("rel", "lan", "t1"), k("rel", "lan", "t2"), k("rel", "lan", "t3"),
                                                 k("time", "t1"), k("time", "t2"), k("time", "t3"))))
    html <- output$body$html
    for (s in c("沒有信度的格子", "lan t2", "lgm.R", "lgm_mplus.R", "s =~ 0*lan_t1_wle + 1*lan_t2_wle + 3*lan_t3_wle",
                "所以不需要校正（Bollen &amp; Curran, 2006）", "方法段落範本")) {
      expect_match(html, s, fixed = TRUE)
    }
    expect_false(grepl("用分離信度的格子", html, fixed = TRUE))
    expect_match(output$sf_table, "separation")
    z <- kit_test_dl_file(output, session, "dl_sf")
    expect_setequal(zip::zip_list(z)$filename, c("test_info.csv", "lgm.R", "lgm_mplus.R"))
    # 分數檔看不出 0 分與滿分：提醒另外確認；Mplus 要授權；名詞小辭典也在這一頁
    for (s in c("先確認 0 分與滿分的比例", "要授權的付費軟體", "跑完看 summary()", "名詞小辭典")) {
      expect_match(html, s, fixed = TRUE)
    }
    expect_match(output$rel_inputs$html, 'placeholder="例如 0.62"', fixed = TRUE)
    expect_match(output$rel_inputs$html, "lan 的信度", fixed = TRUE)
    expect_false(grepl("kit-callout-warn\">\\s*<strong>【參考】", html))
    # 信度填 1.5：說出來，source 是 invalid
    do.call(session$setInputs, stats::setNames(list(1.5), k("rel", "lan", "t1")))
    expect_match(output$rel_msg$html, "信度要在 0 到 1 之間", fixed = TRUE)
    expect_match(output$rel_msg$html, "lan t1 填了 1.5", fixed = TRUE)
    expect_match(output$sf_table, "invalid")
    # 時間清空：補預設值並說出來
    do.call(session$setInputs, stats::setNames(list(NA), k("time", "t2")))
    expect_match(output$rel_msg$html, "t2 沒有填時間，暫時用 1", fixed = TRUE)
    # 時間重複：擋下，不產生語法與方法段落，zip 只有表
    do.call(session$setInputs, stats::setNames(list(0), k("time", "t3")))
    expect_match(output$rel_msg$html, "由早到晚、不能重複", fixed = TRUE)
    html <- output$body$html
    expect_match(html, "時間還不能用", fixed = TRUE)
    expect_false(grepl("lgm.R", html, fixed = TRUE) && grepl("growth(model_", html, fixed = TRUE))
    expect_false(grepl("方法段落範本", html, fixed = TRUE))
    z <- kit_test_dl_file(output, session, "dl_sf")
    expect_equal(zip::zip_list(z)$filename, "test_info.csv")
  })
})
