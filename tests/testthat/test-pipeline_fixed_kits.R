# 固定檔（zip）<-> kits 的研究物件（kits 1.0 的容器 kits()）
# fixtures/fixed_after_round1..4.zip 是 kitsUI 0.9.9 + kits 0.35.0 用 kits 的示範資料（kitm03、kitm36）
# 跑 4 回合寫出的固定檔（沒有 study.rds、links.csv 沒有 key）。
# 要 kits 1.0 的測試在 kits 0.3x 時跳過。

skip_without_container <- function() {
  skip_if_not(kitsui_has_container(), "needs kits 1.0 (the study container kits())")
}

fixture_zip <- function(r) test_path("fixtures", sprintf("fixed_after_round%d.zip", r))

unzip_to <- function(zip_path) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  utils::unzip(zip_path, exdir = dir)
  dir
}

bytes <- function(file) readBin(file, "raw", file.size(file))

# 照 0.9.9 的寫法（%.17g）轉成文字再讀回來的表，和讀進來的表比
same_table <- function(a, b) {
  a <- as.data.frame(a, stringsAsFactors = FALSE)
  b <- as.data.frame(b, stringsAsFactors = FALSE)
  rownames(a) <- rownames(b) <- NULL
  expect_identical(a, b)
}

# 一個小研究：第一輪 motor（M03、M36），做內部連結和 D 連結（key = gsed2406）；
# 第二輪加進 lan M03，D 連結延伸過去（d_extended）
small_study <- function() {
  if (is.null(pipeline_cache$small_study)) {
    d3 <- as.data.frame(kits::kitm03$responses)
    d6 <- as.data.frame(kits::kitm36$responses)[names(d3)]
    one <- rbind(d3[d3$domain == "motor" & d3$wave_m %in% c(3, 6, 12), ],
                 d6[d6$domain == "motor" & d6$wave_m %in% c(36, 48), ])
    two <- d3[d3$domain == "lan" & d3$wave_m %in% c(3, 6, 12), ]
    st <- suppressMessages(update(kits::kits("M03"), data = one, label = "1"))
    anchors <- kits::gsed_anchors[kits::gsed_anchors$key == "gsed2406", ]
    st <- suppressMessages(update(st, anchors = anchors))
    st <- suppressMessages(update(st, data = two, label = "2"))
    pipeline_cache$small_study <- st
  }
  pipeline_cache$small_study
}

test_that("kits 0.3x 時：轉成研究物件以中文說要 kits 1.0", {
  skip_if(kitsui_has_container())
  expect_error(kitsui_fixed_to_kits(kitsui_fixed_empty()), "要 kits 1.0 以上", class = "kit_user_error")
})

test_that("kitsui_parse_exact()：讀回寫出時的 double，再寫出逐字相同", {
  x <- c(-3.0545409088128235, 0.1, 1 / 3, 5.9850000000000003, 1e-300, -2.5e10, 3, 0)
  s <- c(sprintf("%.17g", x), NA, "Inf", "-Inf", "NaN")
  y <- kitsui_parse_exact(s)
  expect_identical(y[1:8], x)
  expect_identical(sprintf("%.17g", y[1:8]), s[1:8])
  expect_identical(y[9:12], c(NA, Inf, -Inf, NaN))
  expect_identical(kitsui_parse_exact(c("3", "4")), c(3, 4))
  expect_identical(kitsui_parse_exact(character()), numeric())
})

test_that("links.csv 有 key 欄；之前的版本做的 links（沒有 key）寫出時補空白，舊的 zip 讀進來是 NA", {
  fixed <- kitsui_read_fixed(fixture_zip(1))
  expect_true("key" %in% names(fixed$links))
  expect_true(all(is.na(fixed$links$key)))
  fixed$links$key <- NULL
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_fixed(fixed, zip_path)
  dir <- unzip_to(zip_path)
  expect_identical(names(utils::read.csv(file.path(dir, "links.csv")))[15], "key")
  expect_true(all(is.na(kitsui_read_fixed(zip_path)$links$key)))
})

test_that("zip 裡的 study.rds：在子資料夾裡也有一份時擋下來；不算「沒有讀的檔案」", {
  dir <- unzip_to(fixture_zip(1))
  saveRDS(list(), file.path(dir, "study.rds"))
  dir.create(file.path(dir, "old"))
  file.copy(file.path(dir, "study.rds"), file.path(dir, "old", "study.rds"))
  zip_path <- withr::local_tempfile(fileext = ".zip")
  zip::zip(zip_path, c(list.files(dir), "old/study.rds"), root = dir)
  expect_error(kitsui_read_fixed(zip_path), "同名的檔案", class = "kit_user_error")
  unlink(file.path(dir, "old"), recursive = TRUE)
  zip_path <- withr::local_tempfile(fileext = ".zip")
  zip::zip(zip_path, list.files(dir), root = dir)
  open <- kitsui_open_fixed(zip_path)
  expect_identical(open$integrity$status, "ok")
  expect_length(open$integrity$ignored, 0)
  expect_true(file.exists(open$study))
})

test_that("舊的 zip（0.9.9）-> 研究物件 -> 寫出：csv 逐字相同（links.csv 多一欄 key）", {
  skip_without_container()
  for (r in 1:4) {
    zip_path <- fixture_zip(r)
    fixed <- kitsui_read_fixed(zip_path, exact = TRUE)
    st <- kitsui_fixed_to_kits(fixed)
    expect_s3_class(st, "kits")
    expect_identical(kitsui_study_differs(st, fixed, exact = TRUE), character())
    out <- withr::local_tempfile(fileext = ".zip")
    kitsui_write_fixed(kitsui_kits_to_fixed(st), out)
    old <- unzip_to(zip_path)
    new <- unzip_to(out)
    for (f in setdiff(paste0(names(KITSUI_FIXED_COLS), ".csv"), "links.csv")) {
      expect_identical(bytes(file.path(new, f)), bytes(file.path(old, f)), label = sprintf("round %d %s", r, f))
    }
    # README：只有 VERSION 的 md5 那一句改了（Sources 有資料的 md5 和上傳檔案的 md5 兩種），其他逐字相同
    rd_old <- readLines(file.path(old, "README.txt"))
    rd_new <- readLines(file.path(new, "README.txt"))
    changed <- setdiff(rd_new, rd_old)
    expect_length(changed, 1)
    expect_match(changed, "file \"data\" is the md5 of the data itself", fixed = TRUE)
    expect_identical(rd_new[rd_new != changed], rd_old[!startsWith(rd_old, "VERSION: ")])
    links <- readLines(file.path(old, "links.csv"))
    expect_identical(readLines(file.path(new, "links.csv")),
                     paste0(links, c(",key", rep(",", length(links) - 1))))
    # VERSION：多一行 WaveUnit；Checksums 裡 VERSION 和 links.csv 的雜湊值跟著變，其他都一樣
    v_old <- readLines(file.path(old, "VERSION"))
    v_new <- readLines(file.path(new, "VERSION"))
    expect_identical(setdiff(v_new, v_old)[1], "WaveUnit: months")
    expect_true(all(grepl(" (VERSION|links\\.csv|README\\.txt)$", setdiff(v_new, v_old)[-1])))
    expect_true(all(grepl(" (VERSION|links\\.csv|README\\.txt)$", setdiff(v_old, v_new))))
  }
})

test_that("舊的 zip 照 0.9.9 的讀法（as.numeric）-> 研究物件 -> 固定檔：每張表的值都相同", {
  skip_without_container()
  for (r in 1:4) {
    fixed <- kitsui_read_fixed(fixture_zip(r), exact = FALSE)
    st <- kitsui_fixed_to_kits(fixed)
    back <- kitsui_kits_to_fixed(st)
    for (name in names(KITSUI_FIXED_COLS)) same_table(back[[name]], fixed[[name]])
    expect_identical(back$sources, fixed$sources)
    expect_identical(back$version[c("kits", "kitsUI", "created", "rounds", "reference", "scales")],
                     fixed$version[c("kits", "kitsUI", "created", "rounds", "reference", "scales")])
    # 容器的列：同一輪裡按領域、世代
    b <- st$bank
    expect_identical(order(match(b$round, st$rounds$round), b$domain, b$cohort, method = "radix"), seq_len(nrow(b)))
    expect_identical(unique(st$link_info$key), NA_character_)
  }
})

test_that("新的 zip 有 study.rds：讀回來和研究物件 identical；舊版的讀法照樣讀得進來", {
  skip_without_container()
  st <- small_study()
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_study(st, zip_path)
  expect_true("study.rds" %in% utils::unzip(zip_path, list = TRUE)$Name)
  expect_identical(kitsui_read_study(zip_path), st)
  expect_identical(kitsui_read_study(zip_path, exact = FALSE), st)
  # Checksums 不列 study.rds（舊版核對時才不會說被改過）
  fixed <- kitsui_read_fixed(zip_path)
  expect_identical(kitsui_fixed_integrity(zip_path)$status, "ok")
  expect_false(grepl("study.rds", readLines(file.path(unzip_to(zip_path), "VERSION")) |> paste(collapse = "")))
  # links.csv 的 key
  expect_identical(unique(fixed$links$key[fixed$links$kind == "D"]), "gsed2406")
  # 沒有 study.rds 時從 csv 組：表和研究物件只差在 csv 的位數；紀錄只有 checks.csv 有的那些
  dir <- unzip_to(zip_path)
  unlink(file.path(dir, "study.rds"))
  csv_zip <- withr::local_tempfile(fileext = ".zip")
  zip::zip(csv_zip, list.files(dir), root = dir)
  from_csv <- kitsui_read_study(csv_zip, exact = TRUE)
  for (t in c("bank", "versions", "link_points", "waves", "wave_summary", "pass_steps", "sources")) {
    same_table(as.data.frame(from_csv, what = t), as.data.frame(st, what = t))
  }
  expect_identical(from_csv$link_info$key, st$link_info$key)
  expect_identical(from_csv$link_from$round, st$link_from$round)
  expect_true("d_extended" %in% from_csv$log$id)
  expect_identical(kitsui_study_differs(st, kitsui_read_fixed(csv_zip, exact = TRUE), exact = TRUE), character())
})

test_that("csv 被改過、study.rds 沒有：用 study.rds，並出提醒", {
  skip_without_container()
  st <- small_study()
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_study(st, zip_path)
  dir <- unzip_to(zip_path)
  bank <- utils::read.csv(file.path(dir, "bank.csv"), colClasses = "character")
  bank$beta[1] <- "9.5"
  utils::write.csv(bank, file.path(dir, "bank.csv"), row.names = FALSE, quote = FALSE)
  bad <- withr::local_tempfile(fileext = ".zip")
  zip::zip(bad, list.files(dir), root = dir)
  # Checksums 照舊先擋下來
  expect_error(kitsui_read_study(bad), class = "kit_fixed_modified")
  expect_message(back <- kitsui_read_study(bad, allow_modified = TRUE), "study.rds 和 csv 不一致（bank.csv）")
  expect_identical(back, st)
})

test_that("study.rds 不是研究物件：不用它，從 csv 讀，並出提醒", {
  skip_without_container()
  st <- small_study()
  zip_path <- withr::local_tempfile(fileext = ".zip")
  kitsui_write_study(st, zip_path)
  dir <- unzip_to(zip_path)
  saveRDS(list(a = 1), file.path(dir, "study.rds"))
  bad <- withr::local_tempfile(fileext = ".zip")
  zip::zip(bad, list.files(dir), root = dir)
  expect_message(back <- kitsui_read_study(bad, exact = TRUE), "不是 kits 的研究物件")
  expect_s3_class(back, "kits")
  same_table(back$bank, st$bank)
})

# 舊的 zip 讀進來接著跑一輪，和 kitsUI 0.9.9 讀同一個 zip 再跑的結果一個數字不差（第 5 階段 C 的比法）。
# 要兩份外面的資料（太大，不放進套件）：
#   KITSUI_REFERENCE：參照資料的資料夾，裡面有 input/round2..4_responses.csv
#   KITSUI_V099_NEXT：kitsUI 0.9.9 + kits 0.35.0 讀 fixed_after_roundN.zip 跑第 N+1 輪的結果
#     （fixedN_roundM.rds：list(fixed, scores)；照 make-reference.R 的步驟，第 2 輪後設通過步）
test_that("舊的 zip -> 研究物件 -> 下一輪（update()）：和 kitsUI 0.9.9 讀同一個 zip 的下一輪相同", {
  skip_without_container()
  ref <- Sys.getenv("KITSUI_REFERENCE")
  ans <- Sys.getenv("KITSUI_V099_NEXT")
  skip_if(!nzchar(ref) || !nzchar(ans), "set KITSUI_REFERENCE and KITSUI_V099_NEXT")
  o <- \(x) {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    x <- x[do.call(order, c(unname(as.list(x)), method = "radix")), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  for (r in 1:3) {
    d <- readr::read_csv(file.path(ref, "input", sprintf("round%d_responses.csv", r + 1)),
                         col_types = readr::cols(visit_id = "c", subj_id = "c", cohort = "c", sex = "c",
                                                 wave_m = "d", age_m = "d", item_id = "c", item_score = "d",
                                                 domain = "c"), progress = FALSE)
    d <- as.data.frame(d)
    k <- readRDS(file.path(ans, sprintf("fixed%d_round%d.rds", r, r + 1)))
    st <- kitsui_fixed_to_kits(kitsui_read_fixed(fixture_zip(r), exact = FALSE))
    st <- suppressMessages(update(st, data = d, label = as.character(r + 1)))
    if (r + 1 == 2) st <- update(st, steps = data.frame(item_id = c("lanc02", "bodyaf15"), step = 2))
    mine <- kitsui_kits_to_fixed(st)
    kf <- k$fixed
    kf$pass_steps$step <- as.integer(kf$pass_steps$step)
    kf$bank$item_score <- as.integer(kf$bank$item_score)
    for (t in c("bank", "versions", "waves", "wave_summary", "pass_steps")) {
      cols <- names(KITSUI_FIXED_COLS[[t]])
      expect_identical(o(mine[[t]][cols]), o(kf[[t]][cols]), label = sprintf("fixed %d + round %d: %s", r, r + 1, t))
    }
    ms <- predict(st, d)
    mm <- data.frame(visit_id = ms$visit_id, domain = ms$domain, bank = paste(ms$domain, ms$bank_cohort),
                     scale = ms$scale, raw = ms$raw, ability = ms$theta, ability_se = ms$se, d_score = ms$score,
                     d_score_se = ms$score_se, se_link = ms$se_link, se_total = ms$se_total)
    expect_identical(o(mm), o(k$scores[names(mm)]), label = sprintf("fixed %d + round %d: scores", r, r + 1))
  }
})

# exact = TRUE（數字讀成寫出時的 double，預設）：舊的 zip 接著跑一輪，和 kitsUI 0.9.9 一路在記憶體裡跑的
# 下一輪（參照答案：fixed_after_round{N+1}.zip、scores/round{N+1}_scores_all.csv）一個數字不差
test_that("exact = TRUE：舊的 zip -> 下一輪，和 kitsUI 0.9.9 沒有存檔、一路跑下來的下一輪相同", {
  skip_without_container()
  ref <- Sys.getenv("KITSUI_REFERENCE")
  skip_if(!nzchar(ref), "set KITSUI_REFERENCE")
  o <- \(x) {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    x <- x[do.call(order, c(unname(as.list(x)), method = "radix")), , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  num <- c("ability", "ability_se", "d_score", "d_score_se", "se_link", "se_total")
  for (r in 1:3) {
    d <- readr::read_csv(file.path(ref, "input", sprintf("round%d_responses.csv", r + 1)),
                         col_types = readr::cols(visit_id = "c", subj_id = "c", cohort = "c", sex = "c",
                                                 wave_m = "d", age_m = "d", item_id = "c", item_score = "d",
                                                 domain = "c"), progress = FALSE)
    d <- as.data.frame(d)
    st <- kitsui_fixed_to_kits(kitsui_read_fixed(fixture_zip(r), exact = TRUE))
    st <- suppressMessages(update(st, data = d, label = as.character(r + 1)))
    if (r + 1 == 2) st <- update(st, steps = data.frame(item_id = c("lanc02", "bodyaf15"), step = 2))
    mine <- kitsui_kits_to_fixed(st)
    kf <- kitsui_read_fixed(fixture_zip(r + 1), exact = TRUE)
    for (t in c("bank", "versions", "waves", "wave_summary", "pass_steps")) {
      expect_identical(o(mine[[t]]), o(kf[[t]]), label = sprintf("fixed %d + round %d: %s", r, r + 1, t))
    }
    ks <- readr::read_csv(file.path(ref, "scores", sprintf("round%d_scores_all.csv", r + 1)),
                          col_types = readr::cols(.default = "c"), na = "", progress = FALSE)
    kk <- data.frame(visit_id = ks$visit_id, domain = ks$domain)
    for (v in num) kk[[v]] <- kitsui_parse_exact(ks[[v]])
    ms <- predict(st, d)
    mm <- data.frame(visit_id = ms$visit_id, domain = ms$domain, ability = ms$theta, ability_se = ms$se,
                     d_score = ms$score, d_score_se = ms$score_se, se_link = ms$se_link, se_total = ms$se_total)
    expect_identical(o(mm), o(kk), label = sprintf("fixed %d + round %d: scores", r, r + 1))
  }
})
