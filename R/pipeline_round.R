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
#' 已有外部連結時，這一回合新進題庫的參照世代量尺沿用同一條外部連結（kits 做）。
#' @param df 這一回合的長格式資料（可含多個量尺）
#' @param fixed 上一回合的固定檔（第一回合用 kitsui_fixed_empty()）
#' @param round_label 這一回合的名稱（只能有英文字母與數字，例如 "12"）；新版本題號加上 "_r" 與它
#' @param flag_share,flag_fixed flag（不停下來）：偏移題多於 max(1, flag_share × 已判斷題)，
#'   或可固定的題少於 flag_fixed 時，記下 "flag"（status warn），照常換新版本、固定校準、
#'   更新題庫與產生固定檔。只有技術上做不了時才停下來：kits 出錯，沒有可固定的題
#'   （量尺放不上題庫的尺），或拿掉分數類別有問題的題以後沒有題可以估計。
#'   flag_fixed 是 NA（預設）時每個量尺依題數決定（kits 決定：min(5, 題數的一半)）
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
#'   用 kits 的研究物件跑（kitsui_round_kits()），多一個 study：這一回合之後的研究物件
#'   （有量尺停下來時是 NULL，fixed 是沒改過的固定檔）
#' @param study NULL 或這一回合開始時的研究物件（kits 1.0）；NULL 時從 fixed 轉
#' @noRd
kitsui_round <- function(df, fixed, round_label, flag_share = 0.2, flag_fixed = NA, files = NULL,
                         progress = NULL, bank_choice = NULL, exclude = NULL,
                         exclude_info = NULL, study = NULL) {
  kitsui_round_kits(df, fixed, round_label, flag_share, flag_fixed, files, progress,
                    bank_choice, exclude, exclude_info, study)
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

#' kits_drift() 的 cut（殘差大於幾個標準差算偏移；kitsui_round() 用 kits 的預設）
#' @noRd
kitsui_drift_cut <- function() eval(formals(kits::kits_drift)$cut)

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

