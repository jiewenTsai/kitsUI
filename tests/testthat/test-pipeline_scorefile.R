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

test_that("配對欄位：構面、波次、WLE、SE；缺 SE 或不是數字時列出問題", {
  df <- tibble::tibble(id = 1:3, lan_t1_wle = 1:3 / 2, lan_t1_se = 0.5, lan_t2_wle = 1:3, lan_t2_se = 0.4,
                       mot_t1_wle = 0, mot_t1_se = 0.6)
  m <- kitsui_scorefile_map(df)
  expect_equal(m$map$domain, c("lan", "lan", "mot"))
  expect_equal(m$map$wave, c("t1", "t2", "t1"))
  expect_equal(m$waves, c("t1", "t2"))
  expect_equal(m$id, "id")
  expect_length(m$problems, 0)
  expect_match(kitsui_scorefile_map(dplyr::select(df, -lan_t2_se))$problems, "lan_t2_wle 沒有對應的 SE 欄")
  expect_match(kitsui_scorefile_map(dplyr::mutate(df, lan_t1_se = "a"))$problems, "lan_t1_se 不是數字")
  expect_match(kitsui_scorefile_map(tibble::tibble(id = 1, x = 2))$problems, "找不到")
})

test_that("信度：填的用填的，沒填的用分離信度；誤差變異數 = (1 - 信度) × Var(WLE)", {
  d <- sim_scorefile()
  m <- kitsui_scorefile_map(d$df)
  info <- kitsui_scorefile_info(d$df, m$map, c(d$rel[1], NA, d$rel[3]))
  x <- d$df$lan_t2_wle
  expect_equal(info$var_wle[2], var(x))
  expect_equal(info$separation[2], 1 - mean(d$df$lan_t2_se^2) / var(x))
  expect_equal(info$source, c("input", "separation", "input"))
  expect_equal(info$reliability, c(d$rel[1], info$separation[2], d$rel[3]))
  expect_equal(info$error_var, (1 - info$reliability) * info$var_wle)
  # 填的不在 0 到 1 之間時當沒填
  expect_equal(kitsui_scorefile_info(d$df, m$map, c(1.5, NA, -1))$source, rep("separation", 3))
})

test_that("lavaan 的 LGM 語法能跑；用 Bechger 信度時每一波的殘差變異數接近真值 0.09", {
  skip_if_not_installed("lavaan")
  d <- sim_scorefile()
  m <- kitsui_scorefile_map(d$df)
  info <- kitsui_scorefile_info(d$df, m$map, d$rel)
  code <- kitsui_scorefile_lavaan(info, m$map, c(0, 1, 2))
  expect_match(code, sprintf("lan_t2_wle ~~ %.4f*lan_t2_wle", info$error_var[2]), fixed = TRUE)
  expect_match(code, "s =~ 0*f1 + 1*f2 + 2*f3", fixed = TRUE)
  expect_true(all(nchar(strsplit(code, "\n")[[1]], type = "width") <= 70))
  dir <- withr::local_tempdir()
  readr::write_csv(d$df, file.path(dir, "scores.csv"))
  env <- new.env(parent = globalenv())
  withr::with_dir(dir, suppressMessages(suppressWarnings(capture.output(eval(parse(text = code), envir = env)))))
  expect_true(lavaan::lavInspect(env$fit_lan, "converged"))
  pe <- lavaan::parameterEstimates(env$fit_lan)
  expect_gt(pe$est[pe$lhs == "s" & pe$op == "~1"], 0.3)
  resid <- pe$est[pe$op == "~~" & pe$lhs %in% c("f1", "f2") & pe$lhs == pe$rhs]
  expect_true(all(resid > 0 & resid < 0.2))
  # 時間不等距
  expect_match(kitsui_scorefile_lavaan(info, m$map, c(36, 48, 72)), "s =~ 36*f1 + 48*f2 + 72*f3", fixed = TRUE)
})

test_that("Mplus：每個構面一個 .inp（只有 ASCII、欄名 8 字以內），資料檔用短欄名與 -999", {
  d <- sim_scorefile(200)
  df <- d$df
  df$mot_t1_wle <- df$lan_t1_wle
  df$mot_t1_se <- df$lan_t1_se
  df$lan_t3_wle[1:5] <- NA
  m <- kitsui_scorefile_map(df)
  info <- kitsui_scorefile_info(df, m$map)
  inp <- kitsui_scorefile_mplus(info, m$map, c(0, 1, 2))
  # mot 只有 1 波：沒有成長模式
  expect_named(inp, "lgm_lan.inp")
  expect_match(kitsui_scorefile_lavaan(info, m$map, c(0, 1, 2)), "# mot：只有 1 波，線性成長模式至少要 3 波", fixed = TRUE)
  expect_true(all(!grepl("[^\x01-\x7e\n]", inp)))
  expect_match(inp[[1]], "NAMES = ROW D1T1 D1T2 D1T3 D2T1;", fixed = TRUE)
  expect_match(inp[[1]], sprintf("D1T2@%.4f;", info$error_var[2]), fixed = TRUE)
  expect_match(inp[[1]], "i s | F1@0 F2@1 F3@2;", fixed = TRUE)
  expect_true(all(nchar(strsplit(inp[[1]], "\n")[[1]]) <= 90))
  dat <- kitsui_scorefile_mplus_data(df, m$map)
  expect_named(dat, c("ROW", "D1T1", "D1T2", "D1T3", "D2T1"))
  expect_true(is.na(dat$D1T3[1]))
  meth <- kitsui_scorefile_method(info, c(0, 1, 2))
  expect_match(meth$zh, "分離信度（person separation reliability; Wright & Masters, 1982）")
  expect_false(grepl("；", meth$zh))
})

test_that("測驗資訊分頁：上傳分數檔，填信度與時間，表、語法、zip 都出得來", {
  d <- sim_scorefile(120)
  path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(d$df, path)
  shiny::testServer(mod_testinfo_server, args = list(simple = shiny::reactiveVal(NULL)), {
    session$setInputs(source = "file", file = data.frame(name = "scores.csv", datapath = path))
    expect_match(output$file_inputs$html, "1 個構面（lan），3 個波次（t1、t2、t3）")
    session$setInputs(rel_1 = 0.6, rel_2 = NA, rel_3 = 0.55, time_1 = 0, time_2 = 1, time_3 = 3)
    html <- output$body$html
    for (s in c("用分離信度的格子", "lan t2", "lgm_si.R", "lgm_lan.inp", "s =~ 0*f1 + 1*f2 + 3*f3",
                "方法段落範本")) {
      expect_match(html, s, fixed = TRUE)
    }
    expect_match(output$sf_table, "separation")
    z <- kit_test_dl_file(output, session, "dl_sf")
    expect_setequal(zip::zip_list(z)$filename,
                    c("test_info.csv", "lgm_si.R", "lgm_lan.inp", "scores_mplus.dat", "id_map.csv"))
  })
})
