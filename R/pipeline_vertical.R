# 垂直連結（③ 的第 3 段）：各世代、各波次的中位數與 P25、P75，連結前後三個版本
# 這一回合的點：這一回合的分數（kits_vertical()）
# 之前回合的點：固定檔的 wave_summary（每一回合校準時存下的摘要，校準的量尺上），照現在的連結換算
# 連結是斜率為正的直線，所以 P25、中位數、P75 換算後仍然是 P25、中位數、P75

# 垂直連結的三個版本（③ 的分頁標籤）
# 原文：未連結 | 內部連結後 | 外部連結後
KITSUI_VERTICAL_STAGES <- c(none = "\u672a\u9023\u7d50", internal = "\u5167\u90e8\u9023\u7d50\u5f8c", external = "\u5916\u90e8\u9023\u7d50\u5f8c")

# 摘要從這一版開始存進固定檔（舊的固定檔沒有時的說明用）
KITSUI_SUMMARY_SINCE <- "0.3.8"

# 摘要 ----

#' 一個量尺的各世代、各波次的能力值摘要（wave_summary 的列）
#'
#' 和 kits_vertical() 同一個算法：拿掉 theta 不是有限值與沒有波次的列，
#' P25、P75 是 quantile() 的預設（type 7），中位數是 median()；age_med 是實際月齡的中位數
#' （沒有 age_m 時 NA）。只有摘要，沒有個人資料。
#' @param own 校準的量尺上的 kits_subj（還沒換算）；scale 是校準的量尺
#' @return tibble：scale、cohort、wave_m、n、p25、p50、p75、age_med、round
#' @noRd
kitsui_wave_summary <- function(own, scale, round_label = NA_character_) {
  d <- tibble::as_tibble(own)
  if (!"wave_m" %in% names(d)) return(kitsui_fixed_empty()$wave_summary)
  if (!"cohort" %in% names(d)) d$cohort <- scale_cohort(scale)
  if (!"age_m" %in% names(d)) d$age_m <- NA_real_
  q <- \(x, p) stats::quantile(x, p, names = FALSE)
  d |>
    dplyr::filter(is.finite(.data$theta), !is.na(.data$wave_m)) |>
    dplyr::mutate(cohort = as.character(.data$cohort)) |>
    dplyr::summarise(n = dplyr::n(), p25 = q(.data$theta, 0.25), p50 = stats::median(.data$theta),
                     p75 = q(.data$theta, 0.75), age_med = stats::median(.data$age_m, na.rm = TRUE),
                     .by = c("cohort", "wave_m")) |>
    dplyr::mutate(scale = scale, round = round_label) |>
    dplyr::arrange(.data$cohort, .data$wave_m) |>
    dplyr::select(dplyr::all_of(names(KITSUI_FIXED_COLS$wave_summary)))
}

#' 這一回合各量尺的摘要（kitsui_round() 用）
#'
#' 分數用 kitsui_own_scores() 算，存在 memo：之後 ②、③、④ 直接拿，不重算。
#' 一個量尺算不出分數時，那個量尺沒有摘要（不影響這一回合）。
#' @param ok 沒停下來的量尺（kitsui_round_try() 的結果，有 item 與 X）
#' @noRd
kitsui_round_summary <- function(ok, persons, round_label, memo) {
  round <- list(items = purrr::map(ok, "item"), data = purrr::map(ok, "X"), memo = memo)
  purrr::map(names(ok), \(s) {
    own <- tryCatch(kitsui_own_scores(round, s, persons), error = \(e) NULL)
    if (!is.null(own)) kitsui_wave_summary(own, s, round_label)
  }) |>
    purrr::list_rbind()
}

#' 之前回合的摘要：這個領域、不是這一回合的列；同一個量尺 × 世代 × 波次只留最新的回合
#' @param label 這一回合的名稱
#' @noRd
kitsui_vertical_earlier <- function(fixed, domain, label) {
  ws <- fixed$wave_summary
  if (NROW(ws) == 0) return(kitsui_fixed_empty()$wave_summary)
  order <- match(ws$round, fixed$version$rounds)
  ws[order(dplyr::coalesce(order, 0L)), ] |>
    dplyr::filter(scale_domain(.data$scale) == domain, !.data$round %in% label) |>
    dplyr::slice_tail(n = 1, by = c("scale", "cohort", "wave_m"))
}

#' 摘要的 P25、中位數、P75 照現在的連結換算（和 kits_convert() 同一個計算）
#' @param ws kitsui_vertical_earlier() 的列
#' @return ws 換算後；attr(, "ends") 是各列換到的量尺
#' @noRd
kitsui_summary_convert <- function(ws, fixed, links, stage = "external") {
  if (nrow(ws) == 0) return(structure(ws, ends = character()))
  parts <- purrr::map(split(ws, ws$scale), \(p) {
    s <- p$scale[1]
    x <- structure(c(p$p25, p$p50, p$p75), scale = s)
    y <- kitsui_convert_path(x, kitsui_path_links(fixed, links, s, stage))
    q <- matrix(as.vector(y), ncol = 3)
    # 斜率為正時順序不變；保險起見 P25、P75 取小的與大的
    p$p25 <- pmin(q[, 1], q[, 3])
    p$p50 <- q[, 2]
    p$p75 <- pmax(q[, 1], q[, 3])
    p$end <- attr(y, "scale") %||% s
    p
  })
  out <- dplyr::bind_rows(unname(parts))
  structure(dplyr::select(out, -"end"), ends = out$end)
}

# 領域 ----

#' 這一回合可以畫垂直連結的領域：這一回合校準好的每一個領域
#'
#' 只有一個世代、也沒有之前回合的點的領域，連結不了，但照樣畫未連結的圖
#' （各波次的中位數與 P25、P75），所以也列出來（kitsui_verticals()）。
#' @param fixed 這一回合的固定檔（預設是 round$fixed）
#' @noRd
kitsui_vertical_domains <- function(round, fixed = round$fixed) {
  sort(unique(scale_domain(names(round$items))))
}

#' 這個領域只有一個世代、也沒有之前回合的點時的一句說明（下面只畫未連結的圖）
#'
#' 第一個回合、舊的固定檔（沒有摘要）、固定檔裡沒有這個領域的摘要，各說一句。
#' @noRd
kitsui_vertical_alone <- function(fixed) {
  label <- utils::tail(fixed$version$rounds, 1)
  ws <- fixed$wave_summary
  # 原文：這一回合這個領域只有一個世代。下面是未連結的圖（這個世代各波次的中位數與 P25、P75）。
  head <- "\u9019\u4e00\u56de\u5408\u9019\u500b\u9818\u57df\u53ea\u6709\u4e00\u500b\u4e16\u4ee3\u3002\u4e0b\u9762\u662f\u672a\u9023\u7d50\u7684\u5716\uff08\u9019\u500b\u4e16\u4ee3\u5404\u6ce2\u6b21\u7684\u4e2d\u4f4d\u6578\u8207 P25\u3001P75\uff09\u3002"
  if (length(setdiff(fixed$version$rounds, label)) == 0) {
    # 原文：這是第一個回合，固定檔裡還沒有之前回合的點。
    return(paste0(head, "\u9019\u662f\u7b2c\u4e00\u500b\u56de\u5408\uff0c\u56fa\u5b9a\u6a94\u88e1\u9084\u6c92\u6709\u4e4b\u524d\u56de\u5408\u7684\u9ede\u3002",
                  # 原文：要看內部連結後、外部連結後的圖，要有另一個世代，或之前回合的點。
                  "\u8981\u770b\u5167\u90e8\u9023\u7d50\u5f8c\u3001\u5916\u90e8\u9023\u7d50\u5f8c\u7684\u5716\uff0c\u8981\u6709\u53e6\u4e00\u500b\u4e16\u4ee3\uff0c\u6216\u4e4b\u524d\u56de\u5408\u7684\u9ede\u3002"))
  }
  if (NROW(ws) == 0 || all(ws$round %in% label)) {
    return(paste0(
      # 原文：上傳的固定檔裡沒有之前回合的各波次摘要（wave_summary.csv），所以畫不出之前回合的點，
      head, "\u4e0a\u50b3\u7684\u56fa\u5b9a\u6a94\u88e1\u6c92\u6709\u4e4b\u524d\u56de\u5408\u7684\u5404\u6ce2\u6b21\u6458\u8981\uff08wave_summary.csv\uff09\uff0c\u6240\u4ee5\u756b\u4e0d\u51fa\u4e4b\u524d\u56de\u5408\u7684\u9ede\uff0c",
      # 原文：也沒有內部連結後、外部連結後的圖。
      "\u4e5f\u6c92\u6709\u5167\u90e8\u9023\u7d50\u5f8c\u3001\u5916\u90e8\u9023\u7d50\u5f8c\u7684\u5716\u3002",
      # 原文：各波次摘要從 kitsUI  |  開始存進固定檔。
      "\u5404\u6ce2\u6b21\u6458\u8981\u5f9e kitsUI ", KITSUI_SUMMARY_SINCE, " \u958b\u59cb\u5b58\u9032\u56fa\u5b9a\u6a94\u3002",
      # 原文：用新版本重跑之前的回合，產生新的固定檔，這裡就會畫出之前回合的點。
      "\u7528\u65b0\u7248\u672c\u91cd\u8dd1\u4e4b\u524d\u7684\u56de\u5408\uff0c\u7522\u751f\u65b0\u7684\u56fa\u5b9a\u6a94\uff0c\u9019\u88e1\u5c31\u6703\u756b\u51fa\u4e4b\u524d\u56de\u5408\u7684\u9ede\u3002"
    ))
  }
  # 原文：固定檔裡也沒有這個領域之前回合的點，所以沒有內部連結後、外部連結後的圖。
  paste0(head, "\u56fa\u5b9a\u6a94\u88e1\u4e5f\u6c92\u6709\u9019\u500b\u9818\u57df\u4e4b\u524d\u56de\u5408\u7684\u9ede\uff0c\u6240\u4ee5\u6c92\u6709\u5167\u90e8\u9023\u7d50\u5f8c\u3001\u5916\u90e8\u9023\u7d50\u5f8c\u7684\u5716\u3002")
}

# 三個版本 ----

#' 一個領域各量尺校準量尺上的分數（只跟這一回合與領域有關，和連結無關）
#' @param progress NULL 或 function(i, n, scale)：每個量尺開始前呼叫一次
#' @return 具名 list（量尺）：kits_subj；這一回合沒有這個領域時是 NULL
#' @noRd
kitsui_vertical_scores <- function(round, domain, persons, progress = NULL) {
  scales <- names(round$items)[scale_domain(names(round$items)) == domain]
  if (length(scales) == 0) return(NULL)
  kitsui_score_own(round, persons, progress, scales)
}

#' 一個領域：連結前後三個版本的垂直連結
#'
#' 這一回合的分數只算一次（kitsui_vertical_scores()），再依版本換算：
#' - none（未連結）：各世代留在自己校準的量尺上。kits 的 rbind() 不讓不同量尺的分數合在一起，
#'   所以去掉量尺的標記，當成沒有量尺的分數交給 kits_vertical()（y 軸不標量尺）。
#' - internal（內部連結後）：參照世代以外的世代用內部連結換到參照世代的量尺，各世代 rbind()。
#' - external（外部連結後）：再用外部連結換到 D（和 kitsui_score() 的換算相同）；外部連結不適用
#'   （參照世代沒有錨題）時畫不了，na = TRUE（不是錯誤）。
#' 之前回合的點（固定檔的摘要）照同樣的連結換算，和這一回合的點畫在一起。
#' @param links NULL 或 kitsui_links(fixed)；persons NULL 或 kitsui_persons(df)
#' @param raw NULL 或 kitsui_vertical_scores() 的結果（已經算好時傳進來，連結變了不用重算）
#' @return 具名 list（none、internal、external），各是
#'   list(vertical, table, scale, from, scales, why, note)：vertical 是這一回合的 kits_vertical()；
#'   table 是畫圖的列（這一回合與之前回合，source 是 "this" 或 "earlier"，round 是回合）；
#'   scale 是畫出來的量尺（未連結時是 NA）；from 是這一回合這個領域的量尺，scales 再加上之前回合
#'   的量尺；畫不了時 vertical 是 NULL，why 是一句原因；note 是世代之間沒有共同波次時的一句說明；
#'   wave_unit 是固定檔的波次單位（kitsui_wave_unit()）；只有一個世代、也沒有之前回合的點時，
#'   只畫未連結，none 的 alone 是一句說明（kitsui_vertical_alone()），內部、外部連結後畫不了
#' @noRd
kitsui_verticals <- function(round, df, fixed, domain, links = NULL, persons = NULL,
                             raw = NULL) {
  scales <- names(round$items)[scale_domain(names(round$items)) == domain]
  label <- utils::tail(fixed$version$rounds, 1)
  earlier <- kitsui_vertical_earlier(fixed, domain, label)
  if (length(scales) == 0) {
    why <- kitsui_vertical_alone(fixed)
    return(purrr::map(KITSUI_VERTICAL_STAGES, \(x) kitsui_vertical_none(scales, why)))
  }
  raw <- raw %||% kitsui_vertical_scores(round, domain, persons %||% kitsui_persons(df))
  if (length(scales) < 2 && nrow(earlier) == 0) {
    # 只有一個世代、沒有之前回合的點：連結不了，但未連結的圖照樣有用
    why <- kitsui_vertical_alone(fixed)
    none <- kitsui_vertical_raw(raw, earlier, label)
    none <- utils::modifyList(none, list(from = scales, scales = scales, alone = why,
                                         wave_unit = kitsui_wave_unit(fixed)))
    out <- purrr::map(KITSUI_VERTICAL_STAGES, \(x) kitsui_vertical_none(scales, why))
    out$none <- none
    return(out)
  }
  links <- links %||% kitsui_links(fixed)
  # 這一回合也校準的量尺 × 世代 × 波次：用這一回合的點
  now <- purrr::imap(raw, \(x, s) kitsui_wave_summary(x, s)) |>
    purrr::list_rbind()
  earlier <- dplyr::anti_join(earlier, now, by = c("scale", "cohort", "wave_m"))
  out <- list(
    none = kitsui_vertical_raw(raw, earlier, label),
    internal = kitsui_vertical_linked(raw, earlier, fixed, links, "internal", label),
    external = kitsui_vertical_linked(raw, earlier, fixed, links, "external", label)
  )
  unit <- kitsui_wave_unit(fixed)
  note <- kitsui_vertical_no_common(raw, unit)
  every <- union(scales, earlier$scale)
  purrr::map(out, \(x) utils::modifyList(x, list(from = scales, scales = every, note = note,
                                                  wave_unit = unit)))
}

#' kits_vertical()，加上 kits 0.25 的一個缺值問題的退路
#'
#' kits_vertical() 的診斷（世代之間同一個波次的比較）算 z = 平均差 / 標準誤，再 `if (abs(z) > 2)`。
#' 同一個波次有一個世代只有 1 人時，標準差是 NA，z 也是 NA，整個 kits_vertical() 就停下來
#' （"missing value where TRUE/FALSE needed"），連圖都畫不出來（TDCYP 有 B95 這種 1 人的世代）。
#' 先照原樣算；只有遇到這個錯誤時，才拿掉「只有 1 人（或沒有有限值）」的世代 × 波次再算一次，
#' 拿掉的格記在 attr(, "dropped")（cohort、wave_m、n），畫面上說明。其他的格、其他情況的結果和
#' kits_vertical() 完全相同。
#' @param s kits_subj（或 rbind() 的結果）
#' @noRd
kitsui_kits_vertical <- function(s) {
  tryCatch(kits::kits_vertical(s), error = \(e) kitsui_vertical_retry(s, e))
}

#' kits_vertical() 出錯以後：是 kits 的缺值錯誤時，拿掉只有 1 人的世代 × 波次再算一次；
#' 其他錯誤照樣停下來（kitsui_kits_vertical()）
#' @param v kits_vertical() 的錯誤
#' @noRd
kitsui_vertical_retry <- function(s, v) {
  if (!grepl("missing value where TRUE/FALSE needed", conditionMessage(v), fixed = TRUE)) stop(v)
  d <- tibble::as_tibble(s)
  ok <- is.finite(d$theta) & !is.na(d$wave_m)
  cohort <- if ("cohort" %in% names(d)) as.character(d$cohort) else rep(NA_character_, nrow(d))
  key <- paste(cohort, d$wave_m)
  n <- tapply(ok, key, sum)
  few <- names(n)[n < 2]
  if (length(few) == 0) stop(v)
  keep <- !key %in% few
  part <- s[keep, , drop = FALSE]
  for (a in setdiff(names(attributes(s)), c("names", "row.names", "class"))) {
    attr(part, a) <- attr(s, a)
  }
  out <- kits::kits_vertical(part)
  at <- match(few, key)
  dropped <- tibble::tibble(cohort = cohort[at], wave_m = d$wave_m[at], n = as.integer(n[few]))
  # 沒有有限值的格 kits 本來就不算，不用說明
  attr(out, "dropped") <- dropped[dropped$n > 0, ]
  out
}

#' 拿掉的世代 × 波次（kitsui_kits_vertical() 的 attr "dropped"）：一句說明；沒有時 NULL
#' @param unit 波次的單位
#' @noRd
kitsui_vertical_dropped_note <- function(v, unit = "months") {
  dr <- attr(v, "dropped")
  if (NROW(dr) == 0) return(NULL)
  dr <- dr[order(dr$cohort, dr$wave_m), ]
  # 原文： 的  | （
  cells <- paste0(dr$cohort, " \u7684 ", kitsui_wave_text(dr$wave_m, unit), "\uff08",
                  # 原文： 人）
                  kitDesign::kit_num(dr$n), " \u4eba\uff09")
  # 原文：有  |  個世代 × 波次只有 1 人，算不出分布，圖上不畫：
  paste0("\u6709 ", kitDesign::kit_num(nrow(dr)), " \u500b\u4e16\u4ee3 \u00d7 \u6ce2\u6b21\u53ea\u6709 1 \u4eba\uff0c\u7b97\u4e0d\u51fa\u5206\u5e03\uff0c\u5716\u4e0a\u4e0d\u756b\uff1a",
         # 原文：。其他的點不受影響。
         kitsui_first(cells, 6), "\u3002\u5176\u4ed6\u7684\u9ede\u4e0d\u53d7\u5f71\u97ff\u3002")
}

# 畫不了的版本
kitsui_vertical_none <- function(scales, why) {
  list(vertical = NULL, table = NULL, scale = NULL, from = scales, scales = scales, why = why)
}

# 未連結：去掉量尺的標記（各世代的量尺不同），kits_vertical() 照樣算各波次的中位數；
# 之前回合的點也留在各自校準的量尺上
kitsui_vertical_raw <- function(raw, earlier, label) {
  # 借用另一世代題庫的波次在別的量尺上：另成一條線，不和自己量尺的波次連在一起
  s <- purrr::imap(raw, \(x, sc) {
    tibble::as_tibble(x) |>
      dplyr::mutate(cohort = kitsui_vertical_series(.data$cohort, sc))
  }) |>
    unname() |>
    dplyr::bind_rows()
  attr(s, "scale") <- NULL
  # 呼叫的寫法照舊（kits 把呼叫記在 info 裡）；只有 kits 的缺值錯誤時才走退路
  v <- tryCatch(kits::kits_vertical(s), error = \(e) kitsui_vertical_retry(s, e))
  earlier$cohort <- kitsui_vertical_series(earlier$cohort, earlier$scale)
  list(vertical = v, table = kitsui_vertical_table(v, earlier, label), scale = NA_character_,
       why = NULL)
}

#' 未連結圖的一條線：世代；用另一世代的題庫校準的波次寫成「M03 (motor M36 bank)」
#' （圖例照 kits 的英文；世代與量尺的名字照資料裡的寫法）
#' @noRd
kitsui_vertical_series <- function(cohort, scale) {
  if (length(cohort) == 0) return(as.character(cohort))
  own <- scale_cohort(scale) == cohort
  ifelse(own, cohort, paste0(cohort, " (", scale, " bank)"))
}

# 這條線是借用另一世代題庫的波次嗎（kitsui_vertical_series() 寫的名字）
kitsui_vertical_borrowed <- function(series) grepl(" bank)", series, fixed = TRUE)

# 內部連結後（到參照世代的量尺）或外部連結後（到 D）：換算後用 kits 的 rbind() 合起來
kitsui_vertical_linked <- function(raw, earlier, fixed, links, stage, label) {
  scales <- union(names(raw), earlier$scale)
  ref <- scale_key(scale_domain(scales[1]), fixed$version$reference)
  target <- if (stage == "internal") ref else "D"
  converted <- purrr::imap(raw, \(x, s) {
    kitsui_convert_path(x, kitsui_path_links(fixed, links, s, stage))
  })
  before <- kitsui_summary_convert(earlier, fixed, links, stage)
  ends <- c(purrr::map_chr(converted, \(x) attr(x, "scale")), attr(before, "ends"))
  if (any(ends != target)) {
    why <- kitsui_vertical_why(fixed, scales, links, stage)
    na <- stage == "external" && !kitsui_d_applicable(fixed)
    return(c(kitsui_vertical_none(names(raw), why), list(na = na)))
  }
  v <- tryCatch(kits::kits_vertical(do.call(rbind, unname(converted))),
                error = \(e) kitsui_vertical_retry(do.call(rbind, unname(converted)), e))
  list(vertical = v, table = kitsui_vertical_table(v, before, label), scale = target, why = NULL)
}

# 畫不了的原因：缺內部連結，或（外部連結後）還沒有外部連結、外部連結不適用
kitsui_vertical_why <- function(fixed, scales, links, stage) {
  ref <- fixed$version$reference
  if (stage == "external" && !kitsui_d_applicable(fixed)) {
    # 原文：外部連結不適用：參照世代（ | ）沒有 D 分數的錨題，所以沒有換到 D 的圖。
    return(paste0("\u5916\u90e8\u9023\u7d50\u4e0d\u9069\u7528\uff1a\u53c3\u7167\u4e16\u4ee3\uff08", ref, "\uff09\u6c92\u6709 D \u5206\u6578\u7684\u9328\u984c\uff0c\u6240\u4ee5\u6c92\u6709\u63db\u5230 D \u7684\u5716\u3002",
                  # 原文：「內部連結後」那一頁就是最後的量尺（ |  的量尺）。
                  "\u300c\u5167\u90e8\u9023\u7d50\u5f8c\u300d\u90a3\u4e00\u9801\u5c31\u662f\u6700\u5f8c\u7684\u91cf\u5c3a\uff08", ref, " \u7684\u91cf\u5c3a\uff09\u3002"))
  }
  off <- setdiff(scales[scale_cohort(scales) != ref], names(links))
  if (length(off) > 0) {
    # 原文：各世代不在同一把尺上。 | 所以換不到 D。
    rest <- if (stage == "internal") "\u5404\u4e16\u4ee3\u4e0d\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\u3002" else "\u6240\u4ee5\u63db\u4e0d\u5230 D\u3002"
    if (stage == "internal" && length(unique(scale_cohort(scales))) == 2) {
      # 原文：兩個世代不在同一把尺上。
      rest <- "\u5169\u500b\u4e16\u4ee3\u4e0d\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\u3002"
    }
    # 原文：、 |  還沒有內部連結，
    return(paste0(paste(off, collapse = "\u3001"), " \u9084\u6c92\u6709\u5167\u90e8\u9023\u7d50\uff0c", rest))
  }
  if (is.null(links[["D"]])) {
    # 原文：還沒有外部連結（到 D）。在上面建立外部連結後，這裡會畫出各世代在 D 上的垂直連結。
    return("\u9084\u6c92\u6709\u5916\u90e8\u9023\u7d50\uff08\u5230 D\uff09\u3002\u5728\u4e0a\u9762\u5efa\u7acb\u5916\u90e8\u9023\u7d50\u5f8c\uff0c\u9019\u88e1\u6703\u756b\u51fa\u5404\u4e16\u4ee3\u5728 D \u4e0a\u7684\u5782\u76f4\u9023\u7d50\u3002")
  }
  # 原文：、 |  還有量尺不在外部連結裡，換不到 D。
  paste0(paste(scales, collapse = "\u3001"), " \u9084\u6709\u91cf\u5c3a\u4e0d\u5728\u5916\u90e8\u9023\u7d50\u88e1\uff0c\u63db\u4e0d\u5230 D\u3002")
}

#' 這一回合任兩個世代都沒有共同的波次時，一句說明（有兩個世代有共同波次時是 NULL）
#'
#' 三個以上的世代時，只要有兩個世代有共同的波次，就有可以直接比的點，不說明。
#' @param raw 具名 list：各量尺換算前的 kits_subj（有 wave_m）
#' @param unit 波次的單位（kitsui_wave_unit()）
#' @noRd
kitsui_vertical_no_common <- function(raw, unit = "months") {
  waves <- purrr::map(raw, \(x) sort(unique(x$wave_m)))
  if (length(waves) < 2 || any(purrr::map_lgl(waves, is.null))) return(NULL)
  pairs <- utils::combn(length(waves), 2, simplify = FALSE)
  if (any(purrr::map_lgl(pairs, \(p) length(intersect(waves[[p[1]]], waves[[p[2]]])) > 0))) {
    return(NULL)
  }
  word <- kitsui_wave_word(unit)
  # 原文：：
  each <- purrr::imap_chr(waves, \(w, s) paste0(s, "\uff1a", kitsui_waves_text(w, unit)))
  # 原文：兩個世代 | 各世代之間
  who <- if (length(waves) == 2) "\u5169\u500b\u4e16\u4ee3" else "\u5404\u4e16\u4ee3\u4e4b\u9593"
  # 原文：這一回合 | 沒有共同的 | （ | ； | ）。
  paste0("\u9019\u4e00\u56de\u5408", who, "\u6c92\u6709\u5171\u540c\u7684", word, "\uff08", paste(each, collapse = "\uff1b"), "\uff09\u3002",
         # 原文：所以圖上沒有同一個 | 可以直接比的兩個點。
         "\u6240\u4ee5\u5716\u4e0a\u6c92\u6709\u540c\u4e00\u500b", word, "\u53ef\u4ee5\u76f4\u63a5\u6bd4\u7684\u5169\u500b\u9ede\u3002")
}

# 圖 ----

#' 畫圖的列：這一回合（kits_vertical() 的表）與之前回合（摘要），依世代、波次排好
#' @param v 這一回合的 kits_vertical()；earlier 是（換算過的）之前回合的摘要
#' @return tibble：cohort、wave_m、n、median、P25、P75、age_med、source、round
#' @noRd
kitsui_vertical_table <- function(v, earlier, label) {
  now <- tibble::as_tibble(as.data.frame(v)) |>
    dplyr::select(dplyr::any_of(c("cohort", "wave_m", "n", "median", "P25", "P75", "age_med"))) |>
    dplyr::mutate(source = "this", round = label %||% NA_character_)
  before <- tibble::as_tibble(earlier) |>
    dplyr::transmute(.data$cohort, .data$wave_m, n = as.integer(.data$n), median = .data$p50,
                     P25 = .data$p25, P75 = .data$p75, age_med = as.numeric(.data$age_med),
                     source = "earlier", .data$round)
  dplyr::bind_rows(now, before) |>
    dplyr::arrange(.data$cohort, .data$wave_m, .data$source == "this")
}

#' 一個版本的垂直連結圖：中位數，線段是 P25 到 P75，顏色是世代
#'
#' 只有這一回合時就是 autoplot(kits_vertical(), type = "median")。有之前回合的點時，用同一張圖畫
#' 全部的列（x 軸是波次，因為摘要沒有實際月齡）：之前回合的點是空心、較淡，滑鼠移上去看回合。
#' @param v kitsui_verticals() 的一個版本
#' @noRd
kitsui_vertical_plot <- function(v) {
  tab <- v$table
  unit <- v$wave_unit %||% "months"
  # 波次的單位不是月：x 軸一律是波次（實際月齡和波次的單位不同，不畫在同一條軸上）
  if (unit != "months" && !is.null(tab)) tab$age_med <- NA_real_
  if (unit == "months" && (is.null(tab) || !any(tab$source == "earlier"))) {
    ticks <- kitsui_vertical_ticks(as.data.frame(v$vertical)$wave_m)
    return(kitsui_vertical_axis(kitsui_plotly(ggplot2::autoplot(v$vertical, type = "median", age_ticks = ticks))))
  }
  keep <- c("cohort", "wave_m", "n", "median", "P25", "P75")
  obj <- as.data.frame(tab[keep])
  # 點畫在實際月齡的中位數；沒有的列（舊的固定檔）退回名義月齡
  obj$age_med <- kitsui_vertical_age(tab)
  obj <- structure(obj, class = class(v$vertical), scale = attr(v$vertical, "scale"))
  p <- kitsui_plotly(ggplot2::autoplot(obj, type = "median", age_ticks = kitsui_vertical_ticks(tab$wave_m)))
  p <- kitsui_vertical_axis(p, unit)
  x <- if (kitsui_vertical_actual(tab)) as.numeric(tab$age_med) else tab$wave_m
  p$x$data <- lapply(p$x$data, \(tr) kitsui_vertical_marks(tr, tab, x))
  p
}

# 點的 x：實際月齡的中位數。一張圖只用一種月齡：有一列沒有實際月齡（0.3.11 以前的固定檔、
# 資料沒有 age_m）時，整張圖都用名義月齡（全部 NA，kits 的圖就畫在波次上）
kitsui_vertical_age <- function(tab) {
  age <- as.numeric(tab$age_med %||% NA_real_)
  if (!all(is.finite(age))) return(rep(NA_real_, nrow(tab)))
  age
}

# 這張圖用實際月齡嗎（每一列都有實際月齡的中位數）
kitsui_vertical_actual <- function(tab) {
  age <- as.numeric(tab$age_med %||% NA_real_)
  length(age) > 0 && all(is.finite(age))
}

# x 軸的標題寫清楚是實際月齡還是名義月齡（圖上用英文）。
# kits 的圖用實際月齡時寫 "Age (months)"，用名義月齡（波次）時寫 "Wave (months)"
KITSUI_AGE_AXIS <- c(
  "Age (months)" = "Age (months; median actual age of each wave)",
  "Wave (months)" = "Age (months; nominal age of each wave)"
)
# 波次的單位不是月時，名義月齡的軸寫成 "Wave (years)" 或 "Wave (wave number)"
kitsui_vertical_axis <- function(p, unit = "months") {
  title <- p$x$layout$xaxis$title %||% p$x$layoutAttrs[[1]]$xaxis$title
  if (is.list(title)) title <- title$text
  if (!is.character(title) || !title %in% names(KITSUI_AGE_AXIS)) return(p)
  text <- unname(KITSUI_AGE_AXIS[title])
  if (unit != "months" && title == "Wave (months)") {
    text <- paste0("Wave (", kitsui_wave_unit_en(unit), ")")
  }
  plotly::layout(p, xaxis = list(title = text))
}

# x 軸的刻度（也是格線）：圖上有的每一個波次。kits 預設的刻度只到 96 個月，
# 之後的波次（例如 108、120、132）會沒有刻度與格線
kitsui_vertical_ticks <- function(waves) {
  sort(unique(waves[is.finite(waves)]))
}

# 一個世代的點：之前回合的點空心、較淡，滑鼠移上去多一行回合。只改畫點的 trace，
# 而且點的 x 要和 tab 裡這個世代的列一一對上（順序相同），對不上就不改
# @param x tab 每一列的 x（實際月齡的中位數，或名義月齡）
kitsui_vertical_marks <- function(tr, tab, x) {
  if (!is.character(tr$name) || !grepl("markers", tr$mode %||% "")) return(tr)
  at <- tab$cohort %in% tr$name
  rows <- tab[at, ]
  if (nrow(rows) == 0 || nrow(rows) != length(tr$x) ||
      !isTRUE(all.equal(as.numeric(tr$x), as.numeric(x[at])))) return(tr)
  old <- rows$source == "earlier"
  symbol <- tr$marker$symbol %||% "circle"
  tr$marker$symbol <- paste0(sub("-open$", "", symbol), ifelse(old, "-open", ""))
  tr$marker$opacity <- ifelse(old, 0.6, 1)
  tr$text <- paste0(tr$text %||% "", ifelse(
    old, paste0("<br />Earlier round (fixed file): ", rows$round),
    paste0("<br />This round: ", rows$round)
  ))
  tr
}
