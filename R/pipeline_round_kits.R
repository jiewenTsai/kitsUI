# 一回合用 kits 的研究物件（kits 1.0 的容器）跑：update(st, data = , details = TRUE)
# 結果的樣子和 kitsui_round() 一樣（items、drift、data、fixed、stopped、ok、log、plan、memo、excluded、
# flag_fixed），再加 study（這一回合之後的研究物件；有量尺停下來時是 NULL）。
# 容器的紀錄只有代碼（id）和英文；畫面的中文在這裡依代碼和數字翻（kitsui_log_zh()）。
# 偏移題和不做的量尺的英文用 kitsUI 的說法（比較詳細），寫回研究物件的紀錄，checks.csv 和以前相同。

#' kitsui_round() 的容器版
#' @param study NULL（從 fixed 轉，kitsui_fixed_to_kits()）或這一回合開始時的研究物件
#' @noRd
kitsui_round_kits <- function(df, fixed, round_label, flag_share = 0.2, flag_fixed = NA, files = NULL,
                              progress = NULL, bank_choice = NULL, exclude = NULL,
                              exclude_info = NULL, study = NULL) {
  kitsui_check_data(df)
  problem <- kitsui_label_problem(round_label, fixed$version$rounds)
  if (length(problem) > 0) kitDesign::kit_abort(problem)
  # 不做的量尺：kitsUI 先檢查、寫好說明（容器的說明換成這裡的）
  ex <- kitsui_round_exclude(df, exclude, round_label, exclude_info)
  bank_choice <- bank_choice[!names(bank_choice) %in% ex$excluded]
  plan <- kitsui_round_plan(ex$df, fixed, bank_choice)
  scales <- unique(plan$scale)
  # 進度：kits 在每個量尺開始前呼叫 options(kits.progress = ) 的函數（i、n、量尺名稱）
  if (!is.null(progress)) {
    old_opt <- options(kits.progress = progress)
    on.exit(options(old_opt), add = TRUE)
  }
  st0 <- kitsui_study_settings(study %||% kitsui_fixed_to_kits(fixed), flag_share, flag_fixed)
  st1 <- tryCatch(
    stats::update(st0, data = df, label = round_label, bank = kitsui_bank_df(bank_choice),
                  exclude = kitsui_scales_df(ex$excluded), details = TRUE),
    kits_error_round = \(e) e
  )
  stopped_round <- inherits(st1, "kits_error_round")
  if (stopped_round) {
    log0 <- st1$log
    det <- st1$details
    stopped <- scale_key(st1$stopped$domain, st1$stopped$cohort)
  } else {
    log0 <- st1$log[st1$log$round == round_label, , drop = FALSE]
    det <- attr(st1, "details")
    attr(st1, "details") <- NULL
    stopped <- character()
  }
  # 容器的量尺名稱是 "domain cohort"；kitsUI 的 scale_key() 在世代有空白時不同，照 plan 的量尺對回來
  sc <- stats::setNames(det$scales[paste(scale_domain(scales), scale_cohort(scales))], scales)
  sc <- purrr::compact(sc)
  drift <- purrr::compact(purrr::map(sc, "drift"))
  log0 <- kitsui_log_patch(kitsui_log_order(log0, ex$excluded, scales), drift, ex$log)
  if (!stopped_round) {
    st1$log <- rbind(st1$log[st1$log$round != round_label, , drop = FALSE], log0)
    rownames(st1$log) <- NULL
    # sources：容器記資料本身的 md5（file "data"，predict() 用它認出這一回合的資料）；有上傳的檔案時
    # 再記每個檔案的 md5（① 資料頁用它提醒「這個檔案之前的回合用過」）
    if (length(files) > 0) {
      st1$sources <- rbind(st1$sources, as.data.frame(kitsui_sources(round_label, NULL, files)))
    }
  }
  log <- kitsui_log_from_kits(log0)
  # 偏移題、不做的量尺的中文用 kitsUI 自己算的
  for (k in names(drift)) {
    at <- which(log$check == "drift" & log$scale == k)
    if (length(at) > 0) log$detail[at] <- kitsui_drift_detail(drift[[k]], log$item_id[at])$zh
  }
  at <- which(log$check == "excluded")
  hit <- match(log$scale[at], ex$log$scale)
  log$detail[at[!is.na(hit)]] <- ex$log$detail[hit[!is.na(hit)]]
  # 分數（kitsui_own_scores()）：kits 算波次摘要時已經算過（details 的 scores，和 kits_subj(X, item,
  # persons = ) 相同），直接放進 memo，④ 評分不用再算一次（和 0.9.9 在校準時算好放進 memo 一樣）
  memo <- new.env(parent = emptyenv())
  for (k in names(sc)) {
    if (!is.null(sc[[k]]$scores)) assign(paste0("own_scores:", k), sc[[k]]$scores, envir = memo)
  }
  if (stopped_round) {
    # 題庫、版本不動（容器整輪不算）；這一回合的紀錄照樣加進 checks（英文），畫面看得到停下來的原因。
    # 帶 attr(, "stopped")，不能寫出
    ck <- log[log$check %in% KITSUI_CHECKS, ]
    ck$detail <- ck$detail_en
    fixed$checks <- dplyr::bind_rows(fixed$checks, ck[names(KITSUI_FIXED_COLS$checks)])
    attr(fixed, "stopped") <- stopped
  } else {
    unit <- fixed$version$wave_unit
    fixed <- kitsui_kits_to_fixed(st1)
    # 固定檔本來沒寫波次的單位（月）時照舊不寫（VERSION 和以前相同）
    if (is.null(unit) && identical(fixed$version$wave_unit, "months")) fixed$version$wave_unit <- NULL
  }
  ff <- purrr::map_dbl(sc, "flag_fixed")
  list(
    # 停下來的量尺（沒有可固定的題）在 details 裡只有 drift：items、data 不放（和 0.9.9 相同）
    items = purrr::compact(purrr::map(sc, "item")), drift = drift, data = purrr::compact(purrr::map(sc, "X")), fixed = fixed,
    stopped = stopped, ok = !stopped_round, log = log, plan = plan, memo = memo,
    excluded = ex$excluded, flag_fixed = if (any(!is.na(ff))) ff[!is.na(ff)],
    study = if (!stopped_round) st1, label = round_label
  )
}

#' 研究的 flag 設定（settings$round）：和這一次的不同時改
#' @noRd
kitsui_study_settings <- function(st, flag_share, flag_fixed) {
  s <- st$settings$round
  same <- identical(as.numeric(s$flag_share), as.numeric(flag_share)) &&
    identical(as.numeric(s$flag_fixed), as.numeric(flag_fixed))
  if (same) return(st)
  stats::update(st, settings = list(round = list(flag_share = as.numeric(flag_share),
                                                 flag_fixed = as.numeric(flag_fixed))))
}

#' 量尺（"domain cohort"）-> data.frame(domain, cohort)；沒有時 NULL
#' @noRd
kitsui_scales_df <- function(scales) {
  if (length(scales) == 0) return(NULL)
  data.frame(domain = scale_domain(scales), cohort = scale_cohort(scales), stringsAsFactors = FALSE)
}

#' bank_choice（c("motor M03" = "motor M36")）-> update(bank = ) 的 data.frame
#' @noRd
kitsui_bank_df <- function(bank_choice) {
  if (length(bank_choice) == 0) return(NULL)
  out <- kitsui_scales_df(names(bank_choice))
  out$bank_cohort <- scale_cohort(unname(bank_choice))
  out
}

#' 這一回合紀錄的順序照 kitsUI：不做的量尺（照 exclude 的順序）、各量尺（照 plan 的順序）、外部連結延伸
#' @noRd
kitsui_log_order <- function(log, excluded, scales) {
  if (nrow(log) == 0) return(log)
  s <- scale_key(log$domain, log$cohort)
  grp <- ifelse(log$id == "excluded", 0L, ifelse(log$id == "d_extended", 2L, 1L))
  within <- ifelse(grp == 0L, match(s, excluded), ifelse(grp == 1L, match(s, scales), 0L))
  log[order(grp, within, method = "radix"), , drop = FALSE]
}

#' 偏移題、不做的量尺、外部連結延伸的英文換成 kitsUI 的說法
#' @param drift 量尺 -> kits_drift；ex_log kitsui_round_exclude() 的紀錄
#' @noRd
kitsui_log_patch <- function(log, drift, ex_log) {
  s <- scale_key(log$domain, log$cohort)
  for (k in names(drift)) {
    at <- which(log$id == "drift" & s == k)
    if (length(at) > 0) log$detail[at] <- kitsui_drift_detail(drift[[k]], log$item_id[at])$en
  }
  at <- which(log$id == "excluded")
  hit <- match(s[at], ex_log$scale)
  log$detail[at[!is.na(hit)]] <- ex_log$detail_en[hit[!is.na(hit)]]
  # 外部連結延伸：checks.csv 照 kitsUI 的說法
  at <- which(log$id == "d_extended")
  log$detail[at] <- paste0("external link extended to ", s[at],
                           ": same line (intercept, slope and points unchanged), not re-estimated")
  log
}

#' 容器的紀錄 -> kitsUI 的紀錄（round、scale、item_id、check、detail 中文、detail_en 英文）
#' @noRd
kitsui_log_from_kits <- function(log) {
  check <- names(KITSUI_CHECK_IDS)[match(log$id, KITSUI_CHECK_IDS)]
  check[log$id %in% c("calibration_free", "calibration_fixed")] <- "calibration"
  check <- dplyr::coalesce(check, log$id)
  scale <- kitsui_scale_or(log$domain, log$cohort)
  zh <- purrr::pmap_chr(list(log$id, log$detail, log$item_id, scale), kitsui_log_zh)
  en <- log$detail
  err <- log$id == "error"
  en[err] <- purrr::map_chr(kitsui_kits_error_msg(log$detail[err]), \(m) kitsui_error_detail_en(simpleError(m)))
  tibble::tibble(round = log$round, scale = scale, item_id = log$item_id, check = check,
                 detail = zh, detail_en = en)
}

# 容器 error 列的英文前面的字
KITSUI_KITS_ERROR_EN <- "kits error, scale stopped: "

kitsui_kits_error_msg <- function(detail) {
  ifelse(startsWith(detail, KITSUI_KITS_ERROR_EN), substring(detail, nchar(KITSUI_KITS_ERROR_EN) + 1), detail)
}

#' 一列紀錄的中文：依代碼與英文裡的數字翻；認不得的句子照用英文
#' @noRd
kitsui_log_zh <- function(id, en, item_id, scale) {
  m <- \(pattern) regmatches(en, regexec(pattern, en))[[1]]
  switch(id,
    calibration_free = "\u81ea\u7531\u6821\u6e96",
    calibration_fixed = {
      h <- m("^fixed calibration: ([0-9]+) items fixed(?: \\((.*) data use another cohort's bank\\))?$")
      if (length(h) == 0) return(en)
      # 原文：固定校準：固定 %s 題
      out <- sprintf("\u56fa\u5b9a\u6821\u6e96\uff1a\u56fa\u5b9a %s \u984c", h[2])
      # 原文：（ | 、 |  的資料借用另一世代題庫）
      if (nzchar(h[3])) out <- paste0(out, "\uff08", gsub(", ", "\u3001", h[3]), " \u7684\u8cc7\u6599\u501f\u7528\u53e6\u4e00\u4e16\u4ee3\u984c\u5eab\uff09")
      out
    },
    capped = {
      h <- m("^([0-9]+) visits above score ([0-9]+), merged into ([0-9]+)( \\(score category problem, no new steps\\))?$")
      if (length(h) == 0) return(en)
      # 原文：%s 列次超過 %s 分，併為 %s 分 |（分數類別有問題，不加新的步驟）
      paste0(sprintf("%s \u5217\u6b21\u8d85\u904e %s \u5206\uff0c\u4f75\u70ba %s \u5206", h[2], h[3], h[4]),
             if (nzchar(h[5])) "\uff08\u5206\u6578\u985e\u5225\u6709\u554f\u984c\uff0c\u4e0d\u52a0\u65b0\u7684\u6b65\u9a5f\uff09")
    },
    category_kept = , category_left_out = , no_cml_kept = kitsui_category_zh(en, item_id),
    drift_not_judged = {
      why <- sub(", so drift cannot be judged; kept at the bank values$", "", en)
      if (identical(why, en)) return(en)
      # 原文：，不能判斷偏移：固定在題庫的值
      paste0(kitsui_unjudged_zh(why), "\uff0c\u4e0d\u80fd\u5224\u65b7\u504f\u79fb\uff1a\u56fa\u5b9a\u5728\u984c\u5eab\u7684\u503c")
    },
    drift = en,
    flag = {
      h <- m("^([0-9]+) drifting items \\(([0-9]+) judged\\); ([0-9]+) items can be fixed \\((.*)\\); calibrated as usual$")
      if (length(h) == 0) return(en)
      why <- strsplit(h[5], ", ", fixed = TRUE)[[1]]
      why <- purrr::map_chr(why, \(w) {
        few <- regmatches(w, regexec("^fewer than (.+) items can be fixed$", w))[[1]]
        # 原文：偏移題太多 | 可固定的題少於 %s 題 | 不能判斷偏移，題庫的題都固定在題庫的值
        if (w == "too many drifting items") "\u504f\u79fb\u984c\u592a\u591a"
        else if (length(few) == 2) sprintf("\u53ef\u56fa\u5b9a\u7684\u984c\u5c11\u65bc %s \u984c", few[2])
        else if (w == "drift could not be judged; bank items kept at the bank values") "\u4e0d\u80fd\u5224\u65b7\u504f\u79fb\uff0c\u984c\u5eab\u7684\u984c\u90fd\u56fa\u5b9a\u5728\u984c\u5eab\u7684\u503c"
        else w
      })
      # 原文：偏移 %s 題（已判斷 %s 題）；可固定 %s 題（ | 、 | ），照常校準
      paste0(kitsui_counts_zh(h), "\uff08", paste(why, collapse = "\u3001"), "\uff09\uff0c\u7167\u5e38\u6821\u6e96")
    },
    stop = {
      h <- m("^([0-9]+) drifting items \\(([0-9]+) judged\\); ([0-9]+) items can be fixed: no item can be fixed$")
      # 原文：：沒有可固定的題
      if (length(h) > 0) return(paste0(kitsui_counts_zh(h), "\uff1a\u6c92\u6709\u53ef\u56fa\u5b9a\u7684\u984c"))
      h <- m("^only ([0-9]+) items left after leaving out score category problems; nothing to estimate$")
      # 原文：拿掉分數類別有問題的題以後只剩 %s 題，沒有題可以估計
      if (length(h) > 0) return(sprintf("\u62ff\u6389\u5206\u6578\u985e\u5225\u6709\u554f\u984c\u7684\u984c\u4ee5\u5f8c\u53ea\u5269 %s \u984c\uff0c\u6c92\u6709\u984c\u53ef\u4ee5\u4f30\u8a08", h[2]))
      en
    },
    error = kitsui_error_detail(simpleError(kitsui_kits_error_msg(en)), scale),
    estimate_warning = {
      h <- m("^kits estimation diagnostic: ([^:]+): (.*); the values written to the bank may not be usable$")
      if (length(h) == 0) return(en)
      # 原文：kits 的估計診斷：|：|；寫進題庫的值可能不能用
      paste0("kits \u7684\u4f30\u8a08\u8a3a\u65b7\uff1a", h[2], "\uff1a", h[3], "\uff1b\u5beb\u9032\u984c\u5eab\u7684\u503c\u53ef\u80fd\u4e0d\u80fd\u7528")
    },
    # 原文：外部連結延伸到  | ：同一條線（截距、斜率、點都不變），沒有重新估計
    d_extended = paste0("\u5916\u90e8\u9023\u7d50\u5ef6\u4f38\u5230 ", scale, "\uff1a\u540c\u4e00\u689d\u7dda\uff08\u622a\u8ddd\u3001\u659c\u7387\u3001\u9ede\u90fd\u4e0d\u8b8a\uff09\uff0c\u6c92\u6709\u91cd\u65b0\u4f30\u8a08"),
    en
  )
}

# 原文：偏移 %s 題（已判斷 %s 題）；可固定 %s 題
kitsui_counts_zh <- function(h) sprintf("\u504f\u79fb %s \u984c\uff08\u5df2\u5224\u65b7 %s \u984c\uff09\uff1b\u53ef\u56fa\u5b9a %s \u984c", h[2], h[3], h[4])

#' 不能判斷偏移的原因（kitsui_drift_unjudged() 的英文 -> 中文）
#' @noRd
kitsui_unjudged_zh <- function(why) {
  if (why == "fewer than 2 items of this round can be calibrated freely") {
    # 原文：這一回合能自由校準的題不到 2 題（有 0 分、至少兩種分數）
    return("\u9019\u4e00\u56de\u5408\u80fd\u81ea\u7531\u6821\u6e96\u7684\u984c\u4e0d\u5230 2 \u984c\uff08\u6709 0 \u5206\u3001\u81f3\u5c11\u5169\u7a2e\u5206\u6578\uff09")
  }
  h <- regmatches(why, regexec("^only ([0-9]+) item steps of this round have ([0-9]+) persons below and above \\(3 needed\\)$", why))[[1]]
  # 原文：這一回合上下各有 %s 人的步驟只有 %s 個（要 3 個才畫得出連結線）
  if (length(h) == 3) return(sprintf("\u9019\u4e00\u56de\u5408\u4e0a\u4e0b\u5404\u6709 %s \u4eba\u7684\u6b65\u9a5f\u53ea\u6709 %s \u500b\uff08\u8981 3 \u500b\u624d\u756b\u5f97\u51fa\u9023\u7d50\u7dda\uff09", h[3], h[2]))
  why
}

#' 分數類別有問題的題（固定在題庫的值、這一回合不放進來、沒有 CML 估計值）的中文
#' @noRd
kitsui_category_zh <- function(en, item_id) {
  ends <- c(KITSUI_LEFT_OUT_EN, KITSUI_KEPT_FIXED_EN, "; no new version, kept at the bank values")
  # 原文：，不換新版本，固定在題庫的值
  ends_zh <- c(KITSUI_LEFT_OUT, KITSUI_KEPT_FIXED, "\uff0c\u4e0d\u63db\u65b0\u7248\u672c\uff0c\u56fa\u5b9a\u5728\u984c\u5eab\u7684\u503c")
  hit <- which(endsWith(en, ends))
  if (length(hit) == 0) return(en)
  why <- substring(en, 1, nchar(en) - nchar(ends[hit[1]]))
  kits_says <- "kits reports a score category problem (kits message: "
  zh <- if (why == KITSUI_NO_CML_EN) {
    KITSUI_NO_CML
  } else if (startsWith(why, kits_says) && endsWith(why, ")")) {
    msg <- substring(why, nchar(kits_says) + 1, nchar(why) - 1)
    # 原文：kits 說分數類別有問題（kits 的訊息： | ）
    paste0("kits \u8aaa\u5206\u6578\u985e\u5225\u6709\u554f\u984c\uff08kits \u7684\u8a0a\u606f\uff1a", msg, "\uff09")
  } else {
    sc <- regmatches(why, regexec("\\(scores ([-0-9., ]+)\\)$", why))[[1]]
    if (length(sc) == 0) sc <- regmatches(why, regexec("^one score only: everyone has ([-0-9.]+)$", why))[[1]]
    p <- if (length(sc) == 2) kitsui_score_problem(item_id, as.numeric(strsplit(sc[2], ", ", fixed = TRUE)[[1]]))
    if (is.null(p) || is.na(p$detail) || !identical(p$detail_en, why)) return(en)
    p$detail
  }
  paste0(zh, ends_zh[hit[1]])
}
