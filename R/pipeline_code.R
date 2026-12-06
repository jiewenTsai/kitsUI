# 重現每一步的 R 程式碼（kits 1.0 的研究物件，用使用者的設定與檔名）
# 每個 kitsui_code_*() 回傳一段字串；依序貼上就能跑：② 一回合（st <- update(st, data = )）
# -> ③ 連結（update(st, anchors = )）-> ④ 評分與表（predict()、as.data.frame(st, what = )）。
# 只用 kits 匯出的函數；圖用 ggplot2::autoplot()
# 寫法照 tidyverse：資料在前、|> 一步一行；每行最多 70 欄（kitDesign::kit_code() 的寬度，
# 超過時 app 會自動斷行，斷得不好看），註解自己一行

#' 字串轉成 R 的寫法："a" 或 c("a", "b")
#' @noRd
kitsui_r <- function(x) {
  # 量尺名稱裡的不斷行空白（世代名稱有空白時）寫成  ，複製貼上也不會變
  q <- if (is.character(x)) paste0('"', gsub(KITSUI_NBSP, "\\u00a0", x, fixed = TRUE), '"') else {
    format(x, trim = TRUE)
  }
  if (length(q) == 1) q else paste0("c(", paste(q, collapse = ", "), ")")
}

# 連結在程式裡的物件名稱："lan M36" -> link_lan_M36
kitsui_link_var <- function(name) paste0("link_", gsub("[^A-Za-z0-9]", "_", name))

# 一列一個元素，最後一個不加逗號（tibble(...)、c(...) 拆成好幾行時用）
kitsui_code_args <- function(x, indent = "  ") {
  paste0(indent, x, c(rep(",", length(x) - 1), ""))
}

# 讀資料的程式：上傳的檔案（一個或好幾個，readr 會接起來）或示範資料（kitm03、kitm36），
# 再選這一回合：picks（勾到的世代 × 波次，cohort、wave_m）有給時照組合選（semi_join），
# 沒有時照波次選（waves）
kitsui_code_read <- function(data_file = NULL, waves = NULL, picks = NULL) {
  read <- if (is.null(data_file)) {
    "responses <- bind_rows(kitm03$responses, kitm36$responses)"
  } else if (length(data_file) == 1) {
    sprintf("responses <- readr::read_csv(%s)", kitsui_r(data_file))
  } else {
    paste(c("responses <- readr::read_csv(c(", kitsui_code_args(paste0('"', data_file, '"')),
            "))"), collapse = "\n")
  }
  if (NROW(picks) > 0) {
    pick <- ' |>\n  semi_join(picks, by = c("cohort", "wave_m"))'
    return(paste(c(kitsui_code_picks(picks), paste0(read, pick)), collapse = "\n"))
  }
  pick <- if (length(waves) > 0) sprintf(" |>\n  filter(wave_m %%in%% %s)", kitsui_r(waves))
  paste0(read, pick)
}

# 勾到的世代 × 波次寫成一張表，讀資料時 semi_join（只勾 M03 36 時不會帶進 M36 36）
kitsui_code_picks <- function(picks) {
  picks <- dplyr::distinct(as.data.frame(picks)[c("cohort", "wave_m")])
  c(
    # 原文：# 這一回合勾的世代 × 波次
    "# \u9019\u4e00\u56de\u5408\u52fe\u7684\u4e16\u4ee3 \u00d7 \u6ce2\u6b21",
    "picks <- tibble(",
    kitsui_code_args(c(sprintf("cohort = %s", kitsui_r(as.character(picks$cohort))),
                       sprintf("wave_m = %s", kitsui_r(as.numeric(picks$wave_m))))),
    ")"
  ) |>
    paste(collapse = "\n")
}

# 一個量尺的作答：照領域與世代選，再 kits_resp()
kitsui_code_resp <- function(scale) {
  c("resp <- responses |>",
    sprintf("  filter(domain == %s, cohort == %s) |>", kitsui_r(scale_domain(scale)),
            kitsui_r(scale_cohort(scale))),
    "  kits_resp()")
}

#' ① 的程式碼：讀資料、選波次、一個量尺的作答設計與檢查
#' @param data_file 上傳的檔名；NULL 時用示範資料
#' @param picks NULL 或勾到的世代 × 波次（cohort、wave_m 的表）；有給時照組合選
#' @param steps NULL 或題號 -> step（固定檔的通過步驟，kitsui_steps_vec()）：有不是 1 的題時，
#'   作答設計圖先把這些題換成通過（1）或沒通過（0），和 kitsui_resp_pass() 相同
#' @noRd
kitsui_code_data <- function(scale, data_file = NULL, waves = NULL, picks = NULL, steps = NULL) {
  waves <- as.numeric(waves)
  steps <- steps[steps != 1]
  plot <- "autoplot(resp)"
  if (length(steps) > 0) {
    plot <- c(kitsui_code_steps(steps),
              # 原文：# 作答設計圖畫通過比例：這些題換成通過（1）或沒通過（0）
              "# \u4f5c\u7b54\u8a2d\u8a08\u5716\u756b\u901a\u904e\u6bd4\u4f8b\uff1a\u9019\u4e9b\u984c\u63db\u6210\u901a\u904e\uff081\uff09\u6216\u6c92\u901a\u904e\uff080\uff09",
              # 原文：# 檢查仍用原來的分數
              "# \u6aa2\u67e5\u4ecd\u7528\u539f\u4f86\u7684\u5206\u6578",
              "resp_pass <- resp |>",
              "  mutate(across(",
              "    any_of(names(steps)),",
              "    \\(x) as.integer(x >= steps[[cur_column()]])",
              "  ))",
              "autoplot(resp_pass)")
  }
  paste(c(
    "library(kits)", "library(dplyr)", "library(ggplot2)",
    kitsui_code_read(data_file, waves, picks),
    "count(responses, domain, cohort)",
    kitsui_code_resp(scale),
    plot, "kits_check(resp = resp)"
  ), collapse = "\n")
}

#' 研究物件從哪裡來：第一個回合是新的研究；之後讀上一回合的固定檔
#'
#' kitsUI 1.0 起，④ 下載的固定檔裡有研究物件（study.rds），程式直接讀它（readRDS(gzcon(unz()))；和 app 的數字完全相同）。
#' 舊的固定檔沒有 study.rds：用 kitsUI 從 csv 組回來（app 也是這樣讀的）。
#' @param study_entry zip 裡 study.rds 的路徑；NULL 時是舊的固定檔
#' @noRd
kitsui_code_study <- function(fixed = NULL, fixed_file = "fixed_set.zip",
                              study_entry = "study.rds") {
  if (is.null(fixed) || length(fixed$version$rounds) == 0) {
    ref <- fixed$version$reference %||% "M03"
    unit <- kitsui_wave_unit(fixed)
    args <- c(sprintf("reference = %s", kitsui_r(ref)),
              if (!identical(unit, "months")) sprintf("wave_unit = %s", kitsui_r(unit)))
    # 原文：# 第一個回合：新的研究
    return(c("# \u7b2c\u4e00\u500b\u56de\u5408\uff1a\u65b0\u7684\u7814\u7a76", sprintf("st <- kits(%s)", paste(args, collapse = ", "))))
  }
  if (is.null(study_entry)) {
    # 原文：# 這個固定檔是 kitsUI 1.0 以前存的，沒有研究物件（study.rds）：
    return(c("# \u9019\u500b\u56fa\u5b9a\u6a94\u662f kitsUI 1.0 \u4ee5\u524d\u5b58\u7684\uff0c\u6c92\u6709\u7814\u7a76\u7269\u4ef6\uff08study.rds\uff09\uff1a",
             # 原文：# 用 kitsUI 從 csv 組回來（和 app 讀的相同）
             "# \u7528 kitsUI \u5f9e csv \u7d44\u56de\u4f86\uff08\u548c app \u8b80\u7684\u76f8\u540c\uff09",
             sprintf("st <- kitsUI:::kitsui_read_study(%s)", kitsui_r(fixed_file))))
  }
  # 原文：# 上一回合的固定檔：zip 裡的研究物件（study.rds）
  c("# \u4e0a\u4e00\u56de\u5408\u7684\u56fa\u5b9a\u6a94\uff1azip \u88e1\u7684\u7814\u7a76\u7269\u4ef6\uff08study.rds\uff09",
    sprintf("st <- readRDS(gzcon(unz(%s, %s)))", kitsui_r(fixed_file), kitsui_r(study_entry)))
}

# 量尺 -> tibble(domain, cohort, ...) 的程式（多個量尺時一欄一個 c()）
kitsui_code_scales <- function(var, scales, more = NULL) {
  c(sprintf("%s <- tibble(", var),
    kitsui_code_args(c(sprintf("domain = %s", kitsui_r(scale_domain(scales))),
                       sprintf("cohort = %s", kitsui_r(scale_cohort(scales))), more)),
    ")")
}

# 研究裡量尺的名稱（"domain cohort"；世代有空白時和 scale_key() 不同）
kitsui_study_key <- function(scale) paste(scale_domain(scale), scale_cohort(scale))

#' 一回合的程式碼：讀資料、研究物件、update(st, data = ) 一次校準資料裡所有的量尺
#'
#' 和 app 一樣把整份資料交給 kits（kitsui_round_kits()）：題號換成目前的版本、新步驟、偏移把關、
#' 新版本、固定校準都在 kits 裡做。最後拿出這個量尺的結果（details）。
#' @param fixed 這一回合開始時的固定檔；fixed_file 是它的 zip 檔名；study_entry 見
#'   kitsui_code_study()
#' @param data_file 資料檔名（一個或好幾個）；NULL 時用示範資料 kitm03、kitm36；
#'   waves 是這一回合的波次；picks（cohort、wave_m 的表）有給時照勾到的世代 × 波次選
#' @param flag_share,flag_fixed flag 的條件（app 的設定；和 kits 的預設不同時才寫）
#' @param bank_choice 手動選的題庫（c("motor M03" = "motor M36")）；exclude 是這一回合不做的量尺
#' @noRd
kitsui_code_round <- function(scale, round_label, fixed = NULL, fixed_file = "fixed_set.zip",
                              data_file = NULL, waves = NULL, flag_share = 0.2, flag_fixed = NA,
                              bank_choice = NULL, exclude = NULL, picks = NULL,
                              study_entry = "study.rds") {
  flag_share <- as.numeric(flag_share %||% 0.2)
  flag_fixed <- as.numeric(flag_fixed %||% NA)
  settings <- if (!isTRUE(all.equal(flag_share, 0.2)) || !is.na(flag_fixed)) {
    # 原文：# flag 的條件（app 的設定）
    c("# flag \u7684\u689d\u4ef6\uff08app \u7684\u8a2d\u5b9a\uff09",
      "st <- update(st, settings = list(round = list(",
      sprintf("  flag_share = %s, flag_fixed = %s", format(flag_share), format(flag_fixed)),
      ")))")
  }
  bank <- if (length(bank_choice) > 0) {
    # 原文：# 手動選的題庫：資料的量尺用哪一個世代的題庫
    c("# \u624b\u52d5\u9078\u7684\u984c\u5eab\uff1a\u8cc7\u6599\u7684\u91cf\u5c3a\u7528\u54ea\u4e00\u500b\u4e16\u4ee3\u7684\u984c\u5eab",
      kitsui_code_scales("bank", names(bank_choice),
                         sprintf("bank_cohort = %s", kitsui_r(scale_cohort(unname(bank_choice))))))
  }
  skip <- if (length(exclude) > 0) {
    # 原文：# 這一回合不做的量尺
    c("# \u9019\u4e00\u56de\u5408\u4e0d\u505a\u7684\u91cf\u5c3a", kitsui_code_scales("exclude", exclude))
  }
  opts <- c("st, data = responses", sprintf("label = %s", kitsui_r(round_label)),
            if (length(bank_choice) > 0) "bank = bank",
            if (length(exclude) > 0) "exclude = exclude", "details = TRUE")
  drift <- if (!is.null(fixed) && scale %in% fixed$bank$scale) {
    # 原文：# 偏移把關：這一回合的門檻對題庫的門檻
    c("# \u504f\u79fb\u628a\u95dc\uff1a\u9019\u4e00\u56de\u5408\u7684\u9580\u6abb\u5c0d\u984c\u5eab\u7684\u9580\u6abb", "drift <- one$drift", "drift")
  }
  paste(c(
    "library(kits)", "library(dplyr)", "library(ggplot2)",
    kitsui_code_read(data_file, waves, picks),
    kitsui_code_study(fixed, fixed_file, study_entry),
    settings, bank, skip,
    # 原文：# 這一回合：資料裡的量尺一起校準（題號換成目前的版本、
    "# \u9019\u4e00\u56de\u5408\uff1a\u8cc7\u6599\u88e1\u7684\u91cf\u5c3a\u4e00\u8d77\u6821\u6e96\uff08\u984c\u865f\u63db\u6210\u76ee\u524d\u7684\u7248\u672c\u3001",
    # 原文：# 偏移把關、新版本、固定校準都在 kits 裡做）
    "# \u504f\u79fb\u628a\u95dc\u3001\u65b0\u7248\u672c\u3001\u56fa\u5b9a\u6821\u6e96\u90fd\u5728 kits \u88e1\u505a\uff09",
    # 原文：# details = TRUE 留下每個量尺的結果
    "# details = TRUE \u7559\u4e0b\u6bcf\u500b\u91cf\u5c3a\u7684\u7d50\u679c",
    "st <- update(", kitsui_code_args(opts), ")",
    sprintf('one <- attr(st, "details")$scales[[%s]]', kitsui_r(kitsui_study_key(scale))),
    "item <- one$item",
    "coef(item)",
    drift
  ), collapse = "\n")
}

#' 一條連結的標題（程式的註解）
#' @noRd
kitsui_code_link_title <- function(fixed, name) {
  r <- fixed$links[kitsui_link_key(fixed$links) == name, ][1, ]
  # 原文：# 外部連結：參照世代的各領域 -> D（錨題）
  if (r$kind == "D") return("# \u5916\u90e8\u9023\u7d50\uff1a\u53c3\u7167\u4e16\u4ee3\u7684\u5404\u9818\u57df -> D\uff08\u9328\u984c\uff09")
  # 原文：# 內部連結：%s -> %s
  sprintf("# \u5167\u90e8\u9023\u7d50\uff1a%s -> %s", name, r$to_scale)
}

#' ③ 的程式碼：這一回合做的連結（update(st, anchors = )），再取出研究裡所有的連結
#'
#' 接在 ② 的程式後面（st）。之前回合做的連結已經在研究裡（凍結），不用再做。
#' @param earlier 這一回合開始時固定檔裡的連結名稱（kitsui_link_names()）
#' @noRd
kitsui_code_links <- function(fixed, earlier = character()) {
  nm <- kitsui_link_names(fixed)
  # 原文：# 還沒有連結。做好連結後，這裡會出現做它的 R 程式。
  if (length(nm) == 0) return("# \u9084\u6c92\u6709\u9023\u7d50\u3002\u505a\u597d\u9023\u7d50\u5f8c\uff0c\u9019\u88e1\u6703\u51fa\u73fe\u505a\u5b83\u7684 R \u7a0b\u5f0f\u3002")
  rows <- fixed$links[!duplicated(kitsui_link_key(fixed$links)), ]
  boot <- c(2000L, 1L)
  make <- unlist(lapply(setdiff(nm, earlier), \(n) {
    r <- rows[kitsui_link_key(rows) == n, ]
    now <- c(as.integer(r$n_boot), as.integer(r$seed))
    set <- if (!identical(now, boot)) {
      boot <<- now
      # 原文：# 連結的重抽次數與種子（app 的設定）
      c("# \u9023\u7d50\u7684\u91cd\u62bd\u6b21\u6578\u8207\u7a2e\u5b50\uff08app \u7684\u8a2d\u5b9a\uff09",
        sprintf("st <- update(st, settings = list(link = list(n_boot = %dL, seed = %dL)))",
                now[1], now[2]))
    }
    if (r$kind == "D") {
      key <- if (is.null(r$key) || is.na(r$key)) "gsed2406" else r$key
      return(c("", kitsui_code_link_title(fixed, n), set,
               "anchors <- gsed_anchors |>", sprintf("  filter(key == %s)", kitsui_r(key)),
               'st <- update(st, anchors = anchors, link = "D")'))
    }
    c("", kitsui_code_link_title(fixed, n), set,
      sprintf("st <- update(st, anchors = FALSE, link = %s)", kitsui_r(kitsui_study_key(n))))
  }))
  keys <- ifelse(nm == "D", "D", kitsui_study_key(nm))
  paste(c(
    # 原文：# 接在 ② 的程式後面（st 是這一回合之後的研究）
    "# \u63a5\u5728 \u2461 \u7684\u7a0b\u5f0f\u5f8c\u9762\uff08st \u662f\u9019\u4e00\u56de\u5408\u4e4b\u5f8c\u7684\u7814\u7a76\uff09",
    # 原文：# 之前回合做的連結已經在研究裡，不用再做
    if (length(intersect(nm, earlier)) > 0) "# \u4e4b\u524d\u56de\u5408\u505a\u7684\u9023\u7d50\u5df2\u7d93\u5728\u7814\u7a76\u88e1\uff0c\u4e0d\u7528\u518d\u505a",
    make,
    "",
    # 原文：# 研究裡所有的連結（從存的點重建，和第一次做的係數相同）
    "# \u7814\u7a76\u88e1\u6240\u6709\u7684\u9023\u7d50\uff08\u5f9e\u5b58\u7684\u9ede\u91cd\u5efa\uff0c\u548c\u7b2c\u4e00\u6b21\u505a\u7684\u4fc2\u6578\u76f8\u540c\uff09",
    "links <- kits_linking(st)",
    vapply(keys, \(k) sprintf("coef(links[[%s]])", kitsui_r(k)), "", USE.NAMES = FALSE)
  ), collapse = "\n")
}

#' ④ 的程式碼：分數、題目表、分數對照表（接在 ③ 的程式後面）
#'
#' 分數用題庫估計，再照研究的連結換算（predict()）；表是研究的查詢（as.data.frame(st, what = )）。
#' @param steps 這一回合改的通過步驟（原來的題號 -> step；和研究裡的不同的題）
#' @noRd
kitsui_code_score <- function(scale, steps = NULL) {
  dom <- kitsui_r(scale_domain(scale))
  coh <- kitsui_r(scale_cohort(scale))
  step <- if (length(steps) > 0) {
    c(kitsui_code_steps(steps), "st <- update(st, steps = steps)")
  }
  paste(c(
    # 原文：# 接在 ③ 的程式後面（st）
    "# \u63a5\u5728 \u2462 \u7684\u7a0b\u5f0f\u5f8c\u9762\uff08st\uff09",
    step,
    # 原文：# 分數：用題庫估計（theta），再照研究的連結換算（score：
    "# \u5206\u6578\uff1a\u7528\u984c\u5eab\u4f30\u8a08\uff08theta\uff09\uff0c\u518d\u7167\u7814\u7a76\u7684\u9023\u7d50\u63db\u7b97\uff08score\uff1a",
    # 原文：# 有外部連結時在 D 上，沒有時在參照世代的量尺上）
    "# \u6709\u5916\u90e8\u9023\u7d50\u6642\u5728 D \u4e0a\uff0c\u6c92\u6709\u6642\u5728\u53c3\u7167\u4e16\u4ee3\u7684\u91cf\u5c3a\u4e0a\uff09",
    "scores <- predict(st, responses) |>",
    sprintf("  filter(domain == %s, bank_cohort == %s)", dom, coh),
    "scores",
    # 原文：# 題目表：門檻在題庫的量尺（threshold）、參照世代的量尺
    "# \u984c\u76ee\u8868\uff1a\u9580\u6abb\u5728\u984c\u5eab\u7684\u91cf\u5c3a\uff08threshold\uff09\u3001\u53c3\u7167\u4e16\u4ee3\u7684\u91cf\u5c3a",
    # 原文：# （threshold_ref）、D（threshold_d）；通過年齡用這一回合的作答
    "# \uff08threshold_ref\uff09\u3001D\uff08threshold_d\uff09\uff1b\u901a\u904e\u5e74\u9f61\u7528\u9019\u4e00\u56de\u5408\u7684\u4f5c\u7b54",
    "item_table <- st |>",
    '  as.data.frame(what = "items", newdata = responses) |>',
    sprintf("  filter(domain == %s, cohort == %s)", dom, coh),
    "item_table",
    # 原文：# 分數對照表：標準題本的每一個原始分數
    "# \u5206\u6578\u5c0d\u7167\u8868\uff1a\u6a19\u6e96\u984c\u672c\u7684\u6bcf\u4e00\u500b\u539f\u59cb\u5206\u6578",
    "raw_table <- st |>",
    '  as.data.frame(what = "raw_table", newdata = responses) |>',
    sprintf("  filter(domain == %s, cohort == %s)", dom, coh),
    "raw_table"
  ), collapse = "\n")
}

# 通過步驟不是 1 的題寫成 steps <- c(...)，一行放幾題（每行不超過 70 欄）；都是 1 時不寫
kitsui_code_steps <- function(step) {
  if (is.null(names(step))) return(NULL)
  ids <- names(step)
  ids <- ifelse(make.names(ids) == ids, ids, paste0("`", ids, "`"))
  parts <- paste0(ids, " = ", step, c(rep(",", length(step) - 1), ""))
  lines <- character()
  now <- " "
  for (p in parts) {
    if (nchar(now) + 1 + nchar(p) > 70) {
      lines <- c(lines, now)
      now <- " "
    }
    now <- paste(now, p)
  }
  # 原文：# 通過步驟：得分至少 step 算通過（沒列的題用 1）
  c("# \u901a\u904e\u6b65\u9a5f\uff1a\u5f97\u5206\u81f3\u5c11 step \u7b97\u901a\u904e\uff08\u6c92\u5217\u7684\u984c\u7528 1\uff09", "steps <- c(", c(lines, now), ")")
}

#' 這一回合改的通過步驟：和研究裡（這一回合開始時的固定檔）的不同的題
#' @param steps ④ 的通過步驟（原來的題號 -> step）；fixed 是 ③ 之後的固定檔
#' @noRd
kitsui_code_step_changes <- function(fixed, steps) {
  old <- kitsui_steps_vec(fixed$pass_steps)
  ids <- union(names(old), names(steps))
  now <- dplyr::coalesce(unname(steps[ids]), 1L)
  was <- dplyr::coalesce(unname(old[ids]), 1L)
  changed <- ids[now != was]
  if (length(changed) == 0) return(NULL)
  stats::setNames(now[match(changed, ids)], changed)
}

#' 垂直連結的程式碼：研究的查詢（as.data.frame(st, what = "vertical")），畫出畫得出來的版本
#'
#' 之前回合的點（固定檔的摘要，source = "earlier"）已經在查詢的結果裡，照現在的連結換算好了。
#' @param domain 領域；stages 是畫得出來的版本（KITSUI_VERTICAL_STAGES 的名稱）
#' @noRd
kitsui_code_vertical <- function(domain, stages = names(KITSUI_VERTICAL_STAGES)) {
  paste(c(
    # 原文：# 垂直連結：各世代各波次的中位數、P25、P75，三個版本
    "# \u5782\u76f4\u9023\u7d50\uff1a\u5404\u4e16\u4ee3\u5404\u6ce2\u6b21\u7684\u4e2d\u4f4d\u6578\u3001P25\u3001P75\uff0c\u4e09\u500b\u7248\u672c",
    # 原文：# （none 未連結、internal 內部連結後、external 外部連結後）；
    "# \uff08none \u672a\u9023\u7d50\u3001internal \u5167\u90e8\u9023\u7d50\u5f8c\u3001external \u5916\u90e8\u9023\u7d50\u5f8c\uff09\uff1b",
    # 原文：# 之前回合的點是 source = "earlier"
    '# \u4e4b\u524d\u56de\u5408\u7684\u9ede\u662f source = "earlier"',
    "v <- st |>",
    '  as.data.frame(what = "vertical", newdata = responses) |>',
    sprintf("  filter(domain == %s) |>", kitsui_r(domain)),
    sprintf("  filter(stage %%in%% %s)", kitsui_r(stages)),
    # 原文：# 橫軸是實際月齡的中位數；有一回合沒有時整張用名義月齡
    "# \u6a6b\u8ef8\u662f\u5be6\u969b\u6708\u9f61\u7684\u4e2d\u4f4d\u6578\uff1b\u6709\u4e00\u56de\u5408\u6c92\u6709\u6642\u6574\u5f35\u7528\u540d\u7fa9\u6708\u9f61",
    "v |>",
    "  mutate(",
    "    age = if (anyNA(age_med)) wave_m else age_med,",
    "    .by = stage",
    "  ) |>",
    "  ggplot(aes(age, median, colour = cohort, shape = source)) +",
    "  geom_pointrange(aes(ymin = P25, ymax = P75)) +",
    "  facet_wrap(vars(stage), scales = \"free_y\")"
  ), collapse = "\n")
}

#' ② 的程式碼加上偏移把關圖：drift <- one$drift 那一行後面加 autoplot(drift)（自由校準時不變）
#' @param code kitsui_code_round() 的字串
#' @noRd
kitsui_code_drift_plot <- function(code) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  at <- grep("^drift <- ", lines)
  if (length(at) == 0) return(code)
  # 原文：# 偏移把關圖：這一回合的門檻對題庫的門檻，與判斷用的線
  plot_lines <- c("# \u504f\u79fb\u628a\u95dc\u5716\uff1a\u9019\u4e00\u56de\u5408\u7684\u9580\u6abb\u5c0d\u984c\u5eab\u7684\u9580\u6abb\uff0c\u8207\u5224\u65b7\u7528\u7684\u7dda", "autoplot(drift)")
  paste(append(lines, plot_lines, after = at[1]), collapse = "\n")
}
