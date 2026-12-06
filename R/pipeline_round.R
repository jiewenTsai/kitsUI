# 一回合（一波或多波新資料）：每個量尺
#   沒有題庫 -> 自由校準；有題庫 -> 改成目前版本、併掉缺口、偏移把關、新版本、固定校準
#   用哪一個題庫（自己的或借另一個世代的）見 pipeline_bank.R
# 舊的 beta 永遠不動；新的步驟才加進題庫
# 分數類別有問題的題（pipeline_categories.R）不改分數：題庫裡的題固定在題庫的值，
#   不在題庫的題這一回合不放進來

# 寫進 checks.csv 的檢查
# 紀錄每一列有 detail（中文，畫面用）與 detail_en（英文，寫進固定檔的 checks.csv）
KITSUI_CHECKS <- c("drift", "new version", "capped", "flag", "stop", "error", "D extended",
                   "borrowed bank", "bank choice", "no CML estimate, kept fixed",
                   "category problem, kept fixed", "category problem, left out",
                   "drift not judged, kept fixed", "excluded", "estimate warning")

#' 跑一回合
#'
#' 已有外部連結時，這一回合新進題庫的參照世代量尺沿用同一條外部連結（kitsui_link_D_extend()）。
#' @param df 這一回合的長格式資料（可含多個量尺）
#' @param fixed 上一回合的固定檔（第一回合用 kitsui_fixed_empty()）
#' @param round_label 這一回合的名稱（只能有英文字母與數字，例如 "12"）；新版本題號加上 "_r" 與它
#' @param flag_share,flag_fixed flag（不停下來）：偏移題多於 max(1, flag_share × 已判斷題)，
#'   或可固定的題少於 flag_fixed 時，記下 "flag"（status warn），照常換新版本、固定校準、
#'   更新題庫與產生固定檔。只有技術上做不了時才停下來：kits 出錯，沒有可固定的題
#'   （量尺放不上題庫的尺），或拿掉分數類別有問題的題以後沒有題可以估計。
#'   flag_fixed 是 NA（預設）時每個量尺依題數決定（kitsui_flag_fixed()）
#' @param files 這一回合資料檔的路徑（記下 md5）；NULL 時記資料本身的 md5
#' @param bank_choice NULL（照規則）或具名字元向量：資料量尺 -> 用哪一個量尺的題庫，
#'   例如 c("motor M03" = "motor M36")（見 kitsui_round_plan()）
#' @param progress NULL 或 function(i, n, scale)：每個量尺開始前呼叫一次（第 i 個，共 n 個），
#'   例如在 app 裡更新進度條
#' @param exclude NULL 或這一回合不做的資料量尺（領域 × 世代，例如 "tsupport B82"）：
#'   這些量尺的作答不放進來，題庫、版本、連結都不動，checks.csv 記一列 "excluded"
#' @param exclude_info NULL 或具名字元向量：不做的資料量尺 -> 上一次校準時 kits 說資訊不足的
#'   原文（kitsui_no_info_stopped()）。checks.csv 的 excluded 那一列寫「資訊不足，無法估計」
#' @return list(items, drift, data, fixed, stopped, ok, log, plan, memo, excluded, flag_fixed, label)：
#'   label 是這一回合的標籤（停下來時固定檔沒有這一回合，垂直連結圖用它）；excluded 是不做的資料量尺；flag_fixed 是各量尺用的「可固定的題少於幾題」；log 有 detail（中文）
#'   與 detail_en（英文，寫進 checks.csv）；items、data（改名、
#'   併過的矩陣）只有沒停下來的量尺；kits 出錯的量尺也算停下來（check = "error"）。fixed 是
#'   更新後的固定檔（還沒寫出）；有量尺停下來時 ok = FALSE，fixed 帶 attr(, "stopped")，
#'   不能寫出。各量尺以校準的量尺命名（借題庫時是另一個世代的量尺）；plan 是
#'   kitsui_round_plan()；memo 是存算過的東西的 environment（kitsui_own_scores()）。
#'   kits 1.0 以上時用研究物件跑（kitsui_round_kits()），多一個 study：這一回合之後的研究物件
#'   （有量尺停下來時是 NULL，fixed 是沒改過的固定檔）
#' @param study NULL 或這一回合開始時的研究物件（kits 1.0）；NULL 時從 fixed 轉
#' @noRd
kitsui_round <- function(df, fixed, round_label, flag_share = 0.2, flag_fixed = NA, files = NULL,
                         progress = NULL, bank_choice = NULL, exclude = NULL,
                         exclude_info = NULL, study = NULL) {
  if (kitsui_has_container()) {
    return(kitsui_round_kits(df, fixed, round_label, flag_share, flag_fixed, files, progress,
                             bank_choice, exclude, exclude_info, study))
  }
  kitsui_check_data(df)
  problem <- kitsui_label_problem(round_label, fixed$version$rounds)
  if (length(problem) > 0) kitDesign::kit_abort(problem)
  # 不做的量尺：作答拿掉（記下來；檔案的 md5 照樣記，因為這一回合用了這個檔案）
  all_df <- df
  out <- kitsui_round_exclude(df, exclude, round_label, exclude_info)
  df <- out$df
  bank_choice <- bank_choice[!names(bank_choice) %in% out$excluded]
  plan <- kitsui_round_plan(df, fixed, bank_choice)
  # 資料只切一次（領域 × 世代 × 波次），每個量尺拿它要的幾塊
  pieces <- vctrs::vec_split(df, df[c("domain", "cohort", "wave_m")])
  scales <- unique(plan$scale)
  n <- length(scales)
  res <- purrr::map(seq_len(n), \(i) {
    if (!is.null(progress)) progress(i, n, scales[i])
    part <- plan[plan$scale == scales[i], ]
    kitsui_round_try(kitsui_round_rows(pieces, part), part, fixed, round_label, flag_share,
                     flag_fixed)
  }) |>
    purrr::set_names(scales)
  ok <- purrr::discard(res, "stopped")
  log <- dplyr::bind_rows(out$log, purrr::list_rbind(purrr::map(res, "log")))
  stopped <- names(res)[purrr::map_lgl(res, "stopped")]
  # 各波次的能力值摘要（垂直圖用）；分數存在 memo，之後各分頁不重算
  memo <- new.env(parent = emptyenv())
  summary <- kitsui_round_summary(ok, kitsui_persons(df), round_label, memo)
  fixed <- kitsui_fixed_update(fixed, ok, log, kitsui_sources(round_label, all_df, files), summary)
  # 新的參照世代量尺：已凍結的外部連結延伸過去（同一條線）
  ext <- kitsui_link_D_extend(fixed, round_label)
  fixed <- ext$fixed
  log <- dplyr::bind_rows(log, ext$log)
  # 有量尺停下來時，這一回合不產生新的固定檔
  if (length(stopped) > 0) attr(fixed, "stopped") <- stopped
  list(
    items = purrr::map(ok, "item"), drift = purrr::compact(purrr::map(res, "drift")),
    data = purrr::map(ok, "X"), fixed = fixed, stopped = stopped,
    ok = length(stopped) == 0, log = log, plan = plan, memo = memo, excluded = out$excluded,
    flag_fixed = unlist(purrr::compact(purrr::map(res, "flag_fixed"))), label = round_label
  )
}

#' 這一回合不做的量尺：資料拿掉，紀錄每個量尺一列 "excluded"；因為資訊不足而不做的
#' （info 有它）寫出原因
#' @param info NULL 或具名字元向量：資料量尺 -> kits 說資訊不足的原文
#' @return list(df, excluded, log)
#' @noRd
kitsui_round_exclude <- function(df, exclude, round_label, info = NULL) {
  exclude <- unique(exclude[!is.na(exclude) & nzchar(exclude)])
  if (length(exclude) == 0) return(list(df = df, excluded = character(), log = NULL))
  have <- scale_key(df$domain, df$cohort)
  extra <- setdiff(exclude, have)
  if (length(extra) > 0) {
    # 原文：這一回合的資料沒有  | 、 | ，不能選它「這一回合不做」。
    kitDesign::kit_abort("\u9019\u4e00\u56de\u5408\u7684\u8cc7\u6599\u6c92\u6709 ", paste(extra, collapse = "\u3001"), "\uff0c\u4e0d\u80fd\u9078\u5b83\u300c\u9019\u4e00\u56de\u5408\u4e0d\u505a\u300d\u3002")
  }
  keep <- !have %in% exclude
  # 原文：每個量尺都選了「這一回合不做」，沒有量尺可以校準。
  if (!any(keep)) kitDesign::kit_abort("\u6bcf\u500b\u91cf\u5c3a\u90fd\u9078\u4e86\u300c\u9019\u4e00\u56de\u5408\u4e0d\u505a\u300d\uff0c\u6c92\u6709\u91cf\u5c3a\u53ef\u4ee5\u6821\u6e96\u3002")
  log <- tibble::tibble(
    round = round_label, scale = exclude, item_id = NA_character_, check = "excluded",
    # 原文：這一回合不做這個量尺（在 ② 選的）：作答沒有校準，題庫、版本、連結都不動
    detail = "\u9019\u4e00\u56de\u5408\u4e0d\u505a\u9019\u500b\u91cf\u5c3a\uff08\u5728 \u2461 \u9078\u7684\uff09\uff1a\u4f5c\u7b54\u6c92\u6709\u6821\u6e96\uff0c\u984c\u5eab\u3001\u7248\u672c\u3001\u9023\u7d50\u90fd\u4e0d\u52d5",
    detail_en = "left out of this round by the user: not calibrated; bank, versions and links unchanged"
  )
  # 因為資訊不足而不做：寫出原因與 kits 的原文
  msg <- unname(info[exclude])
  why <- purrr::map(msg, \(m) if (!is.na(m %||% NA)) kitsui_kits_no_info(m))
  at <- which(!purrr::map_lgl(why, is.null))
  log$detail[at] <- sprintf(
    # 原文：%s：%s。這一回合不做（在 ② 選的），作答沒有校準，題庫、版本、連結都不動（kits 的原文：%s）
    "%s\uff1a%s\u3002\u9019\u4e00\u56de\u5408\u4e0d\u505a\uff08\u5728 \u2461 \u9078\u7684\uff09\uff0c\u4f5c\u7b54\u6c92\u6709\u6821\u6e96\uff0c\u984c\u5eab\u3001\u7248\u672c\u3001\u9023\u7d50\u90fd\u4e0d\u52d5\uff08kits \u7684\u539f\u6587\uff1a%s\uff09",
    KITSUI_NO_INFO_ZH, purrr::map_chr(why[at], "zh"), msg[at]
  )
  log$detail_en[at] <- sprintf(
    "%s: %s; left out of this round by the user: not calibrated; bank, versions and links unchanged (kits: %s)",
    KITSUI_NO_INFO_EN, purrr::map_chr(why[at], "en"), msg[at]
  )
  list(df = df[keep, ], excluded = exclude, log = log)
}

#' 不做的量尺的原因：資訊不足時「資訊不足，無法估計：…」，其他是 ""
#' @param log kitsui_round() 的紀錄（或固定檔的 checks，只看 detail 是中文的那一欄）
#' @return 具名字元向量：資料量尺 -> 原因
#' @noRd
kitsui_excluded_reasons <- function(log) {
  ex <- log[log$check %in% "excluded", ]
  if (is.null(ex) || nrow(ex) == 0) return(character())
  no_info <- startsWith(ex$detail, KITSUI_NO_INFO_ZH)
  # 原文：。.*$
  stats::setNames(ifelse(no_info, sub("\u3002.*$", "", ex$detail), ""), ex$scale)
}

#' 停下來、因為資訊不足的量尺：資料量尺 -> kits 的原文（給 kitsui_round(exclude_info = )）
#'
#' 借題庫時一個校準的量尺有好幾個資料量尺，每個都對到同一句。
#' @param res kitsui_round() 的結果
#' @return 具名字元向量（沒有時長度 0）
#' @noRd
kitsui_no_info_stopped <- function(res) {
  err <- res$log[res$log$check == "error" & res$log$scale %in% res$stopped, ]
  at <- regexpr(KITSUI_KITS_SAYS, err$detail, fixed = TRUE)
  msg <- ifelse(at > 0, substring(err$detail, at + nchar(KITSUI_KITS_SAYS)), NA_character_)
  hit <- !is.na(msg) & purrr::map_lgl(msg, \(m) !is.na(m) && !is.null(kitsui_kits_no_info(m)))
  err <- err[hit, ]
  msg <- msg[hit]
  plan <- res$plan
  out <- purrr::map2(err$scale, msg, \(s, m) {
    data <- if (is.null(plan)) s else unique(plan$data_scale[plan$scale == s])
    stats::setNames(rep(m, length(data)), data)
  })
  unlist(out) %||% character()
}

#' 「可固定的題少於幾題」算 flag：有設定時用設定；NA 時依量尺的題數，min(5, 題數的一半)
#'
#' 5 是照 KIT 一個量尺幾十題的情況設的；4、5 題的短量表只要有 1 題偏移或不能判斷就會少於 5，
#' 每一回合都被 flag。改成題數的一半（無條件進位）：10 題以上和以前一樣是 5；4 題的量尺
#' 可固定的題少於 2 題、5 題的量尺少於 3 題，也就是能固定的題不到一半時才 flag。
#' @param n_items 這一回合這個量尺的題數（作答矩陣的欄數）
#' @noRd
kitsui_flag_fixed <- function(flag_fixed, n_items) {
  if (length(flag_fixed) == 1 && !is.na(flag_fixed)) return(flag_fixed)
  min(5, max(1, ceiling(n_items / 2)))
}

#' 一個量尺要的列：plan 裡這個量尺的資料量尺與波次（vctrs::vec_split() 切好的塊）
#' @param pieces vctrs::vec_split() 依 domain、cohort、wave_m 切好的塊
#' @noRd
kitsui_round_rows <- function(pieces, part) {
  keys <- data.frame(domain = scale_domain(part$data_scale),
                     cohort = scale_cohort(part$data_scale), wave_m = part$wave_m)
  hit <- vctrs::vec_match(keys, vctrs::vec_cast(pieces$key, keys))
  vctrs::vec_rbind(!!!pieces$val[hit[!is.na(hit)]])
}

# 一個量尺的一回合；kits 的錯誤只停這個量尺，其他量尺繼續
# rows 是這個量尺的作答；part 是 kitsui_round_plan() 裡校準到這個量尺的列
# （借題庫時可能有兩個世代的資料）
kitsui_round_try <- function(rows, part, fixed, round_label, flag_share, flag_fixed) {
  scale <- part$scale[1]
  # 借題庫、手動選題庫：記進 checks.csv（說明本來就是英文）
  noted <- part[!is.na(part$detail), ]
  borrow <- tibble::tibble(round = round_label, scale = scale, item_id = NA_character_,
                           check = dplyr::if_else(noted$borrowed, "borrowed bank", "bank choice"),
                           detail = noted$detail, detail_en = noted$detail)
  out <- tryCatch({
    rows <- kitsui_current_ids(rows, fixed, scale)
    X <- kitsui_round_matrix(rows, unique(part$data_scale))
    row_cohorts <- rows$cohort[match(rownames(X), rows$visit_id)]
    borrowed <- unique(scale_cohort(part$data_scale[part$borrowed]))
    kitsui_round_scale(X, scale, fixed, round_label, flag_share, flag_fixed, row_cohorts, borrowed)
  }, error = \(e) list(stopped = TRUE, log = tibble::tibble(
    round = round_label, scale = scale, item_id = NA_character_, check = "error",
    detail = kitsui_error_detail(e, scale), detail_en = kitsui_error_detail_en(e)
  )))
  out$log <- dplyr::bind_rows(borrow, out$log)
  out$waves <- tibble::tibble(scale = scale, wave_m = sort(unique(part$wave_m)),
                              round = round_label)
  out
}

#' 停下來的原因（中文）：kitsui 自己的訊息原文；kits 的訊息前面加一句中文，常見的錯誤再加
#' 白話的說明（kitsui_kits_zh()）。kits 的原文接在「kits 的訊息：」後面（畫面收在 details 裡）。
#' 資訊不足、無法估計的錯誤（kitsui_kits_no_info()）直接這樣說，請使用者按「這一回合不做」
#' @param scale 停下來的量尺（資訊不足的說明用）
#' @noRd
kitsui_error_detail <- function(e, scale = NULL) {
  if (inherits(e, "kit_user_error")) return(conditionMessage(e))
  msg <- conditionMessage(e)
  no_info <- kitsui_kits_no_info(msg)
  if (!is.null(no_info)) {
    # 原文：這一回合 | （
    return(paste0(if (!is.null(scale)) paste0(scale_label(scale), " "), "\u9019\u4e00\u56de\u5408", KITSUI_NO_INFO_ZH, "\uff08", no_info$zh,
                  # 原文：）。按「這一回合不做」跳過這個量尺；題庫與連結不會改變。
                  "\uff09\u3002\u6309\u300c\u9019\u4e00\u56de\u5408\u4e0d\u505a\u300d\u8df3\u904e\u9019\u500b\u91cf\u5c3a\uff1b\u984c\u5eab\u8207\u9023\u7d50\u4e0d\u6703\u6539\u8b8a\u3002",
                  KITSUI_KITS_SAYS, msg))
  }
  # 原文：kits 出錯，這個量尺停下來。
  paste0("kits \u51fa\u932f\uff0c\u9019\u500b\u91cf\u5c3a\u505c\u4e0b\u4f86\u3002", kitsui_kits_zh(msg), KITSUI_KITS_SAYS, msg)
}
# 資訊不足的說法（紅字、紀錄、checks.csv 都用同一句）
# 原文：資訊不足，無法估計
KITSUI_NO_INFO_ZH <- "\u8cc7\u8a0a\u4e0d\u8db3\uff0c\u7121\u6cd5\u4f30\u8a08"
KITSUI_NO_INFO_EN <- "insufficient information to estimate"
# 紀錄裡 kits 原文前面的字（kitsui_error_ui() 照它切開）
# 原文：kits 的訊息：
KITSUI_KITS_SAYS <- "kits \u7684\u8a0a\u606f\uff1a"

#' 停下來的原因（英文，寫進 checks.csv）：kits 的訊息原文（英文）；kitsui 自己的訊息是中文，
#' 用它帶的 en，沒有時一句通用的英文
#' @noRd
kitsui_error_detail_en <- function(e) {
  if (!inherits(e, "kit_user_error")) {
    no_info <- kitsui_kits_no_info(conditionMessage(e))
    if (!is.null(no_info)) {
      return(paste0(KITSUI_NO_INFO_EN, " (", no_info$en, "), scale stopped: ", conditionMessage(e)))
    }
    return(paste0("kits error, scale stopped: ", conditionMessage(e)))
  }
  e$en %||% "kitsUI stopped this scale (the reason is in the round log of the app)"
}

#' 一個量尺的作答矩陣（rows 已經只有這個量尺的列；兩個世代時 visit_id 不能重複）
#' @noRd
kitsui_round_matrix <- function(rows, data_scales) {
  if (length(data_scales) > 1) {
    # visit_id 重複的錯誤加上英文（checks.csv 用）
    tryCatch(kitsui_check_ids(rows), kit_user_error = \(e) {
      e$en <- "two cohorts share a visit_id; they cannot go into one response matrix"
      stop(e)
    })
  }
  resp <- kits::kits_resp(rows)
  X <- as.matrix(resp[attr(resp, "items")])
  rownames(X) <- resp$visit_id
  X
}

#' 題號改成目前的版本：只用同一個世代的資料做的版本（versions.csv 的 cohort）
#'
#' 例如 M03 的資料借 motor M36 的題庫時做的新版本（bodybf09 -> bodybf09_r60），只給之後 M03 的
#' 資料用；M36 的資料還是用 bodybf09（除非 M36 的資料自己做了新版本）。
#' @param df 長格式資料；scale 是校準的量尺
#' @noRd
kitsui_current_ids <- function(df, fixed, scale) {
  vers <- fixed$versions |>
    dplyr::filter(.data$scale == !!scale) |>
    dplyr::select("cohort", "item_id", "current_id")
  if (nrow(vers) == 0) return(df)
  df |>
    dplyr::left_join(vers, by = c("cohort", "item_id")) |>
    dplyr::mutate(item_id = dplyr::coalesce(.data$current_id, .data$item_id)) |>
    dplyr::select(-"current_id")
}

# 一個量尺的一回合（X 的題號已經是目前的版本）；row_cohorts 是 X 每一列的世代（新版本記在
# 有作答的世代名下），borrowed 是借這個題庫的世代（沒有借時長度 0）
kitsui_round_scale <- function(X, scale, fixed, round_label, flag_share, flag_fixed,
                               row_cohorts = rep(scale_cohort(scale), nrow(X)),
                               borrowed = character()) {
  # 紀錄的列：detail 是中文（畫面），detail_en 是英文（checks.csv）
  row <- \(item_id, check, detail, detail_en) tibble::tibble(
    round = round_label, scale = scale, item_id = item_id, check = check, detail = detail,
    detail_en = detail_en
  )
  ev_row <- \(ev) row(ev$item_id, ev$check, ev$detail, ev$detail_en)
  bank <- dplyr::filter(fixed$bank, .data$scale == !!scale)
  if (nrow(bank) == 0) return(kitsui_round_free(X, scale, bank, row, ev_row))
  flag_fixed <- kitsui_flag_fixed(flag_fixed, ncol(X))
  vers <- dplyr::filter(fixed$versions, .data$scale == !!scale)
  # 併掉新步驟的缺口；分數類別有問題的題：題庫裡的固定，不在題庫的拿掉
  cat <- kitsui_cap_categories(X, bank, scale)
  X <- cat$X
  capped <- cat$capped
  log <- dplyr::bind_rows(row(capped$item_id, "capped", capped$detail, capped$detail_en),
                          ev_row(cat$events))

  # 偏移把關：題庫的 beta 當參照（kits_drift() 從 beta 算門檻）。
  # 這一回合估不出來的題、分數類別有問題的題（kept）不判斷偏移，固定在題庫的值
  ref <- structure(bank[c("item_id", "item_score", "beta")], scale = scale)
  dr <- kitsui_drift_safe(X, ref, cat$kept)
  X <- X[, !colnames(X) %in% dr$out, drop = FALSE]
  log <- dplyr::bind_rows(log, ev_row(dr$events))
  drift <- dr$drift
  moved <- drift$items$item_id[drift$items$drift %in% TRUE]
  judged <- sum(!is.na(drift$items$drift))
  n_fixed <- dplyr::n_distinct(drift$fix$item_id)
  # 不能判斷偏移（drift 是 NULL）：題庫的題都固定在題庫的值
  unjudged <- is.null(drift)
  if (unjudged) n_fixed <- length(unique(dr$kept))
  # 說明用判斷時的線（拿掉偏移的步驟之前）與被拿掉的步驟；kits 的 max_abs_resid 是對最後那條線、
  # 包括沒有判斷的步驟算的，不是判斷用的數字（kitsui_drift_detail()）
  why_moved <- kitsui_drift_detail(drift, moved)
  log <- dplyr::bind_rows(log, row(moved, "drift", why_moved$zh, why_moved$en))
  # 原文：偏移 %d 題（已判斷 %d 題）；可固定 %d 題
  counts <- sprintf("\u504f\u79fb %d \u984c\uff08\u5df2\u5224\u65b7 %d \u984c\uff09\uff1b\u53ef\u56fa\u5b9a %d \u984c", length(moved), judged, n_fixed)
  counts_en <- sprintf("%d drifting items (%d judged); %d items can be fixed",
                       length(moved), judged, n_fixed)
  # 沒有可固定的題：量尺放不上題庫的尺，停下來
  if (n_fixed < 1) {
    # 原文：：沒有可固定的題
    log <- dplyr::bind_rows(log, row(NA_character_, "stop", paste0(counts, "\uff1a\u6c92\u6709\u53ef\u56fa\u5b9a\u7684\u984c"),
                                     paste0(counts_en, ": no item can be fixed")))
    return(list(stopped = TRUE, drift = drift, log = log))
  }
  # 偏移題太多、可固定的題太少，或不能判斷偏移：flag，照常校準
  flag <- kitsui_flag_rule(length(moved), judged, n_fixed, flag_share, flag_fixed)
  many <- flag[["many"]]
  few <- flag[["few"]]
  if (many || few || unjudged) {
    # 原文：偏移題太多 | 可固定的題少於 %s 題
    why <- c(if (many) "\u504f\u79fb\u984c\u592a\u591a", if (few) sprintf("\u53ef\u56fa\u5b9a\u7684\u984c\u5c11\u65bc %s \u984c", flag_fixed),
             # 原文：不能判斷偏移，題庫的題都固定在題庫的值
             if (unjudged) "\u4e0d\u80fd\u5224\u65b7\u504f\u79fb\uff0c\u984c\u5eab\u7684\u984c\u90fd\u56fa\u5b9a\u5728\u984c\u5eab\u7684\u503c")
    why_en <- c(if (many) "too many drifting items",
                if (few) sprintf("fewer than %s items can be fixed", flag_fixed),
                if (unjudged) "drift could not be judged; bank items kept at the bank values")
    log <- dplyr::bind_rows(log, row(
      NA_character_, "flag",
      # 原文：（ | 、 | ），照常校準
      paste0(counts, "\uff08", paste(why, collapse = "\u3001"), "\uff09\uff0c\u7167\u5e38\u6821\u6e96"),
      paste0(counts_en, " (", paste(why_en, collapse = ", "), "); calibrated as usual")
    ))
  }

  fit <- kitsui_fit_fixed(X, scale, round_label, drift, ref, moved, dr$kept, vers, row_cohorts)
  new <- fit$versions
  new_ids <- dplyr::distinct(new, .data$item_id, .data$current_id)
  nv <- paste(fit$moved, "->", new_ids$current_id)
  log <- dplyr::bind_rows(log, ev_row(fit$events), row(new_ids$item_id, "new version", nv, nv))
  # 原文：固定校準：固定 %d 題
  detail <- sprintf("\u56fa\u5b9a\u6821\u6e96\uff1a\u56fa\u5b9a %d \u984c", n_fixed)
  detail_en <- sprintf("fixed calibration: %d items fixed", n_fixed)
  if (length(borrowed) > 0) {
    # 原文：（ | 、 |  的資料借用另一世代題庫）
    detail <- paste0(detail, "\uff08", paste(borrowed, collapse = "\u3001"), " \u7684\u8cc7\u6599\u501f\u7528\u53e6\u4e00\u4e16\u4ee3\u984c\u5eab\uff09")
    detail_en <- paste0(detail_en, " (", paste(borrowed, collapse = ", "),
                        " data use another cohort's bank)")
  }
  log <- dplyr::bind_rows(log, row(NA_character_, "calibration", detail, detail_en))
  out <- kitsui_scale_done(fit$X, fit$item, drift, bank, new, log)
  out$flag_fixed <- flag_fixed
  out
}

#' flag 的規則：偏移題比 max(1, flag_share × 已判斷題數) 多（many），或可固定的題比 flag_fixed 少（few）
#' @return c(many = , few = )
#' @noRd
kitsui_flag_rule <- function(n_moved, judged, n_fixed, flag_share, flag_fixed) {
  c(many = n_moved > max(1, flag_share * judged), few = n_fixed < flag_fixed)
}

#' kits_drift() 的 cut（殘差大於幾個標準差算偏移；kitsui_round() 用 kits 的預設）
#' @noRd
kitsui_drift_cut <- function() eval(formals(kits::kits_drift)$cut)

#' 沒有題庫：自由校準。分數類別有問題的題這一回合不放進來；拿掉以後不到 2 題時停下來
#' @noRd
kitsui_round_free <- function(X, scale, bank, row, ev_row) {
  probs <- kitsui_matrix_problems(X, scale)
  log <- row(probs$item_id, "category problem, left out",
             paste0(probs$detail_zh, KITSUI_LEFT_OUT), paste0(probs$detail_en, KITSUI_LEFT_OUT_EN))
  free <- kitsui_item_free(X[, !colnames(X) %in% probs$item_id, drop = FALSE], scale)
  log <- dplyr::bind_rows(log, ev_row(free$events))
  if (is.null(free$item)) {
    left <- ncol(free$X)
    stop_row <- row(
      NA_character_, "stop",
      # 原文：拿掉分數類別有問題的題以後只剩 %d 題，沒有題可以估計
      sprintf("\u62ff\u6389\u5206\u6578\u985e\u5225\u6709\u554f\u984c\u7684\u984c\u4ee5\u5f8c\u53ea\u5269 %d \u984c\uff0c\u6c92\u6709\u984c\u53ef\u4ee5\u4f30\u8a08", left),
      sprintf("only %d items left after leaving out score category problems; nothing to estimate",
              left)
    )
    return(list(stopped = TRUE, log = dplyr::bind_rows(log, stop_row)))
  }
  # 原文：自由校準
  log <- dplyr::bind_rows(log, row(NA_character_, "calibration", "\u81ea\u7531\u6821\u6e96", "free calibration"))
  kitsui_scale_done(free$X, free$item, NULL, bank, NULL, log)
}

# 寫進紀錄的說明（接在分數類別的問題後面）；_EN 是寫進 checks.csv 的英文
# 原文：：不在題庫裡，這一回合不放進來
KITSUI_LEFT_OUT <- "\uff1a\u4e0d\u5728\u984c\u5eab\u88e1\uff0c\u9019\u4e00\u56de\u5408\u4e0d\u653e\u9032\u4f86"
# 原文：：不判斷偏移，固定在題庫的值
KITSUI_KEPT_FIXED <- "\uff1a\u4e0d\u5224\u65b7\u504f\u79fb\uff0c\u56fa\u5b9a\u5728\u984c\u5eab\u7684\u503c"
# 原文：這一回合的資料估不出有限的 CML 估計值（有資訊的人都通過或都沒通過）
KITSUI_NO_CML <- "\u9019\u4e00\u56de\u5408\u7684\u8cc7\u6599\u4f30\u4e0d\u51fa\u6709\u9650\u7684 CML \u4f30\u8a08\u503c\uff08\u6709\u8cc7\u8a0a\u7684\u4eba\u90fd\u901a\u904e\u6216\u90fd\u6c92\u901a\u904e\uff09"
KITSUI_LEFT_OUT_EN <- "; not in the bank, left out this round"
KITSUI_KEPT_FIXED_EN <- "; not judged for drift, kept at the bank values"
KITSUI_NO_CML_EN <- paste("no finite CML estimate in this round's data",
                          "(everyone with information passed, or everyone failed)")

#' 自由校準；kits 說某些題估不出來（分數類別的問題、沒有 CML 估計值）時，拿掉它們再估
#' @return list(item, X, events)：item 是 NULL 時表示剩不到 2 題
#' @noRd
kitsui_item_free <- function(X, scale) {
  events <- kitsui_events()
  repeat {
    if (ncol(X) < 2) return(list(item = NULL, X = X, events = events))
    item <- tryCatch(kits::kits_item(X, scale = scale), error = \(e) e)
    if (!inherits(item, "error")) return(list(item = item, X = X, events = events))
    bad <- kitsui_error_items(item, colnames(X))
    if (length(bad) == 0) stop(item)
    events <- dplyr::bind_rows(events, kitsui_error_events(item, bad, rep(FALSE, length(bad))))
    X <- X[, !colnames(X) %in% bad, drop = FALSE]
  }
}

#' 併分數與分數類別的檢查（兩個規則一致）
#'
#' 1. kitsui_cap()：題庫裡的題，超過題庫最高步、又不能當新步驟的分數併為能用的最高分；
#' 2. 併過以後還有分數類別問題的題（沒有 0 分、不連續、只有一種分數）：在題庫裡的不判斷
#'    偏移，固定在題庫的值，也不加新的步驟（超過題庫最高步的分數併為最高步）；
#'    不在題庫裡的這一回合不放進來（從 X 拿掉）。分數本身不改。
#' @return list(X, capped, kept, out, events)：capped 是 kitsui_cap() 的紀錄；kept 是固定的題，
#'   out 是拿掉的題，events 是要寫進紀錄的列（item_id、check、detail、detail_en）
#' @noRd
kitsui_cap_categories <- function(X, bank, scale) {
  first <- kitsui_cap(X, bank)
  probs <- kitsui_matrix_problems(first$X, scale)
  in_bank <- probs$item_id %in% bank$item_id
  kept <- probs$item_id[in_bank]
  out <- probs$item_id[!in_bank]
  capped <- if (length(kept) > 0) kitsui_cap(X, bank, no_new = kept) else first
  events <- kitsui_events(
    probs$item_id,
    dplyr::if_else(in_bank, "category problem, kept fixed", "category problem, left out"),
    paste0(probs$detail_zh, dplyr::if_else(in_bank, KITSUI_KEPT_FIXED, KITSUI_LEFT_OUT)),
    paste0(probs$detail_en, dplyr::if_else(in_bank, KITSUI_KEPT_FIXED_EN, KITSUI_LEFT_OUT_EN))
  )
  list(X = capped$X[, !colnames(capped$X) %in% out, drop = FALSE], capped = capped$log,
       kept = kept, out = out, events = events)
}

#' 紀錄的列（item_id、check、detail 中文、detail_en 英文），還沒有時 0 列
#' @noRd
kitsui_events <- function(item_id = character(), check = character(), detail = character(),
                          detail_en = character()) {
  tibble::tibble(item_id = item_id, check = check, detail = detail, detail_en = detail_en)
}

#' kits 說「某些題估不出來」的錯誤裡的題號（不是這種錯誤時長度 0）
#'
#' 這種錯誤：沒有有限的 CML 估計值（"no finite CML estimate"）、沒有 0 分（"no 0 score"）、
#' 分數不連續（"missing"、"consecutive"）。
#' @param ids 可能的題號（X 的欄名）
#' @noRd
kitsui_error_items <- function(e, ids) {
  msg <- conditionMessage(e)
  if (length(kitsui_no_cml_items(e)) > 0) return(intersect(kitsui_no_cml_items(e), ids))
  if (!grepl("no 0 score|missing|consecutive", msg)) return(character())
  # 題號要整個字出現（a1 不會比對到 a12）
  esc <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", ids)
  after <- "($|[^A-Za-z0-9_.]|[.]($|[^A-Za-z0-9_]))"
  ids[purrr::map_lgl(esc, \(id) grepl(paste0("(^|[^A-Za-z0-9_.])", id, after), msg))]
}

#' 這種錯誤寫進紀錄的列：in_bank 的題固定在題庫的值，其他題這一回合不放進來
#' @noRd
kitsui_error_events <- function(e, bad, in_bank) {
  no_cml <- length(kitsui_no_cml_items(e)) > 0
  why <- if (no_cml) KITSUI_NO_CML else {
    # 原文：kits 說分數類別有問題（kits 的訊息： | ）
    paste0("kits \u8aaa\u5206\u6578\u985e\u5225\u6709\u554f\u984c\uff08kits \u7684\u8a0a\u606f\uff1a", conditionMessage(e), "\uff09")
  }
  why_en <- if (no_cml) KITSUI_NO_CML_EN else {
    paste0("kits reports a score category problem (kits message: ", conditionMessage(e), ")")
  }
  kept_check <- if (no_cml) "no CML estimate, kept fixed" else "category problem, kept fixed"
  # 原文：，不換新版本，固定在題庫的值
  kept_how <- if (no_cml) "\uff0c\u4e0d\u63db\u65b0\u7248\u672c\uff0c\u56fa\u5b9a\u5728\u984c\u5eab\u7684\u503c" else KITSUI_KEPT_FIXED
  kept_how_en <- if (no_cml) "; no new version, kept at the bank values" else KITSUI_KEPT_FIXED_EN
  kitsui_events(
    bad, dplyr::if_else(in_bank, kept_check, "category problem, left out"),
    paste0(why, dplyr::if_else(in_bank, kept_how, KITSUI_LEFT_OUT)),
    paste0(why_en, dplyr::if_else(in_bank, kept_how_en, KITSUI_LEFT_OUT_EN))
  )
}

#' kits 說「沒有有限的 CML 估計值」的題號（不是這個錯誤時長度 0）
#' @noRd
kitsui_no_cml_items <- function(e) {
  msg <- conditionMessage(e)
  if (!grepl("no finite CML estimate", msg, fixed = TRUE)) return(character())
  hits <- regmatches(msg, gregexpr("[^ ,:]+:[0-9]+ \\((reached|missed) by none\\)", msg))[[1]]
  unique(sub(":.*$", "", hits))
}

#' 偏移把關；kits 說某些題估不出來時：題庫裡的題拿掉再判斷一次（之後固定在題庫的值），
#' 不在題庫的題這一回合不放進來。
#' kits 說新資料能自由校準的題不到 2 題（kitsui_drift_unjudged()）時，不能判斷偏移：
#' 題庫裡的題都固定在題庫的值（drift 是 NULL），新題照常估
#' @param kept 一開始就不判斷的題（分數類別有問題的題庫題）
#' @return list(drift, kept, out, events)：kept 是固定在題庫的值的題（含一開始的），
#'   out 是拿掉的題，events 是這裡新加的紀錄；drift 是 NULL 時表示不能判斷偏移
#' @noRd
kitsui_drift_safe <- function(X, ref, kept = character()) {
  out <- character()
  events <- kitsui_events()
  repeat {
    drift <- tryCatch(kits::kits_drift(X[, !colnames(X) %in% c(kept, out), drop = FALSE], ref),
                      error = \(e) e)
    if (!inherits(drift, "error")) {
      return(list(drift = drift, kept = kept, out = out, events = events))
    }
    why <- kitsui_drift_unjudged(drift)
    if (!is.null(why)) {
      rest <- setdiff(intersect(colnames(X), ref$item_id), c(kept, out))
      events <- dplyr::bind_rows(events, kitsui_events(
        rest, rep("drift not judged, kept fixed", length(rest)),
        # 原文：，不能判斷偏移：固定在題庫的值
        rep(paste0(why$zh, "\uff0c\u4e0d\u80fd\u5224\u65b7\u504f\u79fb\uff1a\u56fa\u5b9a\u5728\u984c\u5eab\u7684\u503c"), length(rest)),
        rep(paste0(why$en, ", so drift cannot be judged; kept at the bank values"), length(rest))
      ))
      return(list(drift = NULL, kept = c(kept, rest), out = out, events = events))
    }
    bad <- setdiff(kitsui_error_items(drift, colnames(X)), c(kept, out))
    if (length(bad) == 0) stop(drift)
    in_bank <- bad %in% ref$item_id
    events <- dplyr::bind_rows(events, kitsui_error_events(drift, bad, in_bank))
    kept <- c(kept, bad[in_bank])
    out <- c(out, bad[!in_bank])
  }
}

#' kits_drift() 說這一回合的資料不能判斷偏移：能自由校準的題不到 2 題（有 0 分、至少兩種
#' 分數、分數沒有缺），或上下各有 min_n 人的步驟不到 3 個（畫不出連結線）。
#' 這時題庫的題還是可以固定在題庫的值（kits_drift() 對資訊不夠的題也是建議固定）
#' @return NULL（不是這種錯誤），或 list(zh, en)：原因
#' @noRd
kitsui_drift_unjudged <- function(e) {
  msg <- conditionMessage(e)
  if (grepl("Fewer than 2 items of the new data have a 0 score", msg, fixed = TRUE)) {
    # 原文：這一回合能自由校準的題不到 2 題（有 0 分、至少兩種分數）
    return(list(zh = "\u9019\u4e00\u56de\u5408\u80fd\u81ea\u7531\u6821\u6e96\u7684\u984c\u4e0d\u5230 2 \u984c\uff08\u6709 0 \u5206\u3001\u81f3\u5c11\u5169\u7a2e\u5206\u6578\uff09",
                en = "fewer than 2 items of this round can be calibrated freely"))
  }
  hit <- regmatches(msg, regexec("^Only ([0-9]+) item step\\(s\\) have at least `min_n` = ([0-9]+)", msg))[[1]]
  if (length(hit) == 3) {
    # 原文：這一回合上下各有 %s 人的步驟只有 %s 個（要 3 個才畫得出連結線）
    return(list(zh = sprintf("\u9019\u4e00\u56de\u5408\u4e0a\u4e0b\u5404\u6709 %s \u4eba\u7684\u6b65\u9a5f\u53ea\u6709 %s \u500b\uff08\u8981 3 \u500b\u624d\u756b\u5f97\u51fa\u9023\u7d50\u7dda\uff09", hit[3], hit[2]),
                en = sprintf("only %s item steps of this round have %s persons below and above (3 needed)",
                             hit[2], hit[3])))
  }
  NULL
}

#' 固定校準：偏移的題換成新版本（原來的題號 + "_r" + 回合；再偏移時也從原來的題號做，
#' 例如 socb13_r72，不會是 socb13_r60_r72）；kits 說新版本或題庫的題估不出來時，
#' 不換新版本，固定在題庫的值；不在題庫的題估不出來時，這一回合不放進來；再校準一次
#' @param vers 這個量尺的 versions（各世代）；row_cohorts 是 X 每一列的世代
#' @return list(X, item, versions, moved, kept, events)：versions 是新版本（scale、item_id、
#'   current_id、cohort；這一題有作答的每個世代一列），moved 是換了新版本的題（換之前的
#'   題號），kept 是固定在題庫的值的題，events 是這裡新加的紀錄
#' @noRd
kitsui_fit_fixed <- function(X, scale, round_label, drift, ref, moved, kept, vers, row_cohorts) {
  events <- kitsui_events()
  repeat {
    base <- dplyr::coalesce(vers$item_id[match(moved, vers$current_id)], moved)
    new_id <- paste0(base, "_r", round_label)
    Xn <- X
    colnames(Xn)[match(moved, colnames(Xn))] <- new_id
    fix <- dplyr::bind_rows(as.data.frame(drift$fix), as.data.frame(ref[ref$item_id %in% kept, ]))
    item <- tryCatch(kits::kits_item(Xn, fixed_params = fix, scale = scale), error = \(e) e)
    if (!inherits(item, "error")) break
    bad <- kitsui_error_items(item, colnames(Xn))
    back <- setdiff(c(moved[new_id %in% bad], intersect(bad, ref$item_id)), kept)
    gone <- setdiff(bad, c(new_id, ref$item_id))
    if (length(back) == 0 && length(gone) == 0) stop(item)
    events <- dplyr::bind_rows(
      events, kitsui_error_events(item, c(back, gone), rep(c(TRUE, FALSE), c(length(back),
                                                                             length(gone))))
    )
    kept <- c(kept, back)
    moved <- setdiff(moved, back)
    X <- X[, !colnames(X) %in% gone, drop = FALSE]
  }
  # 新版本記在這一題有作答的世代名下
  versions <- purrr::pmap(list(moved, base, new_id), \(m, b, n) {
    co <- sort(unique(row_cohorts[!is.na(X[, m])]))
    tibble::tibble(scale = scale, item_id = b, current_id = n, cohort = co)
  }) |>
    purrr::list_rbind()
  if (length(moved) == 0) versions <- dplyr::slice(vers, 0)
  list(X = Xn, item = item, versions = versions, moved = moved, kept = kept, events = events)
}

# 一個量尺完成：題庫只加新的步驟（題號與分數都沒有的）
kitsui_scale_done <- function(X, item, drift, bank, new_vers, log) {
  log <- dplyr::bind_rows(log, kitsui_estimate_warnings(item, log$round[1], item$scale))
  added <- tibble::as_tibble(stats::coef(item)) |>
    dplyr::anti_join(bank, by = c("item_id", "item_score")) |>
    dplyr::transmute(scale = item$scale, .data$item_id, item_score = as.integer(.data$item_score),
                     .data$beta, .data$beta_se, round = log$round[1])
  list(stopped = FALSE, X = X, item = item, drift = drift, added = added, versions = new_vers,
       log = log)
}

#' kits 的估計診斷是 warn 的列（例如步驟的 SE 上千、估不出來）：記成 "estimate warning"
#'
#' kits_item() 在 item$diagnostics 標出這些問題，但照樣給估計值；不記下來的話，這一回合看起來是
#' ok，題庫卻存了估不出來的值。例如示範資料只勾 M03 的 3、36、48 個月：兩群題本只靠一題連在
#' 一起，那一題在兩群的分數又不重疊，兩群的相對位置估不出來。
#' @return 紀錄的列（round、scale、item_id、check、detail、detail_en），沒有時 0 列
#' @noRd
kitsui_estimate_warnings <- function(item, round_label, scale) {
  d <- item$diagnostics
  if (is.null(d)) return(NULL)
  d <- d[d$status %in% "warn", ]
  if (nrow(d) == 0) return(NULL)
  tibble::tibble(
    round = round_label, scale = scale, item_id = NA_character_, check = "estimate warning",
    # 原文：kits 的估計診斷：|；寫進題庫的值可能不能用
    detail = paste0("kits \u7684\u4f30\u8a08\u8a3a\u65b7\uff1a", d$check, "\uff1a", d$message,
                    "\uff1b\u5beb\u9032\u984c\u5eab\u7684\u503c\u53ef\u80fd\u4e0d\u80fd\u7528"),
    detail_en = paste0("kits estimation diagnostic: ", d$check, ": ", d$message,
                       "; the values written to the bank may not be usable")
  )
}

#' 新步驟的缺口：分數要從題庫最高步往上連續；超過連續最高分的併為那個分數
#'
#' 連續是指每一個分數都有人得到：題庫最高步是 1 分、資料有 0、2 分（沒有人得 1 分）時，
#' 2 分不能當新步驟，併為 1 分。
#' @param no_new 不加新步驟的題（分數類別有問題、固定在題庫的值）：超過題庫最高步的分數
#'   都併為最高步
#' @return list(X, log)：log 每題一列（item_id、detail、detail_en）
#' @noRd
kitsui_cap <- function(X, bank, no_new = character()) {
  top <- tapply(bank$item_score, bank$item_id, max)
  items <- intersect(colnames(X), names(top))
  n <- k <- purrr::set_names(integer(length(items)), items)
  for (it in items) {
    seen <- unique(stats::na.omit(X[, it]))
    k[it] <- top[[it]]
    grow <- !it %in% no_new
    while (grow && (k[it] + 1) %in% seen && k[it] %in% seen) k[it] <- k[it] + 1
    over <- which(X[, it] > k[it])
    n[it] <- length(over)
    X[over, it] <- k[it]
  }
  hit <- n > 0
  # 原文：%d 列次超過 %d 分，併為 %d 分
  detail <- sprintf("%d \u5217\u6b21\u8d85\u904e %d \u5206\uff0c\u4f75\u70ba %d \u5206", n[hit], k[hit], k[hit])
  detail_en <- sprintf("%d visits above score %d, merged into %d", n[hit], k[hit], k[hit])
  stuck <- items[hit] %in% no_new
  # 原文：（分數類別有問題，不加新的步驟）
  why <- dplyr::if_else(stuck, "\uff08\u5206\u6578\u985e\u5225\u6709\u554f\u984c\uff0c\u4e0d\u52a0\u65b0\u7684\u6b65\u9a5f\uff09", "")
  why_en <- dplyr::if_else(stuck, " (score category problem, no new steps)", "")
  list(X = X, log = tibble::tibble(item_id = items[hit], detail = paste0(detail, why),
                                   detail_en = paste0(detail_en, why_en)))
}

# 把這一回合沒停下來的量尺寫進固定檔
# summary 是這一回合各量尺 × 世代 × 波次的摘要（kitsui_round_summary()）
kitsui_fixed_update <- function(fixed, ok, log, sources, summary = NULL) {
  stack <- \(x, name) dplyr::bind_rows(x, purrr::list_rbind(purrr::map(ok, name)))
  # 同一題、同一個世代有新版本時，只留最新的一列
  fixed$versions <- stack(fixed$versions, "versions") |>
    dplyr::slice_tail(n = 1, by = c("scale", "item_id", "cohort"))
  fixed$bank <- stack(fixed$bank, "added")
  # 各題庫校準過的波次（借題庫時記在借出的題庫）：只加還沒有的
  waves <- purrr::list_rbind(purrr::map(ok, "waves"))
  if (NROW(waves) > 0) {
    waves <- dplyr::anti_join(waves, fixed$waves, by = c("scale", "wave_m"))
    fixed$waves <- dplyr::bind_rows(fixed$waves, waves)
  }
  # 摘要：之前的列都留著；同一個波次再校準時兩列都留（round 不同），畫圖用最新的
  fixed$wave_summary <- dplyr::bind_rows(fixed$wave_summary, summary)
  # checks.csv 寫英文（detail_en）；之前回合的列不動
  checks <- log |>
    dplyr::filter(.data$check %in% KITSUI_CHECKS) |>
    dplyr::mutate(detail = .data$detail_en)
  fixed$checks <- dplyr::bind_rows(fixed$checks, checks[names(KITSUI_FIXED_COLS$checks)])
  fixed$sources <- dplyr::bind_rows(fixed$sources, sources)
  fixed$version <- utils::modifyList(fixed$version, list(
    kits = as.character(utils::packageVersion("kits")), kitsUI = kitsui_version(),
    created = kitsui_today(), rounds = c(fixed$version$rounds, sources$round[1]),
    scales = union(fixed$version$scales, names(ok))
  ))
  fixed
}
