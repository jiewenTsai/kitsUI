# ② 固定了哪些題：一個量尺這一回合每一題的狀態，並核對固定的步驟真的等於題庫的值
# 只用一回合的結果（kitsui_round()：items、drift、log）與這一回合開始時的題庫

# 每一題的狀態（kind -> 畫面上的字），照這個順序排：問題先
KITSUI_STATUS <- c(
  # 原文：偏移 → 新版本
  moved = "\u504f\u79fb \u2192 \u65b0\u7248\u672c",
  # 原文：這一回合拿掉
  out = "\u9019\u4e00\u56de\u5408\u62ff\u6389",
  # 原文：新題（這一回合估計）
  new = "\u65b0\u984c\uff08\u9019\u4e00\u56de\u5408\u4f30\u8a08\uff09",
  # 原文：固定（不判斷偏移，沿用題庫）
  kept = "\u56fa\u5b9a\uff08\u4e0d\u5224\u65b7\u504f\u79fb\uff0c\u6cbf\u7528\u984c\u5eab\uff09",
  # 原文：固定（沿用題庫）
  fixed = "\u56fa\u5b9a\uff08\u6cbf\u7528\u984c\u5eab\uff09",
  # 原文：自由校準
  free = "\u81ea\u7531\u6821\u6e96"
)
# 圖上的字（圖的標題、軸、圖例、滑鼠提示都用英文）
KITSUI_STATUS_EN <- c(
  moved = "Drifted -> new version",
  out = "Dropped this round",
  new = "New item (estimated this round)",
  kept = "Fixed (not judged, bank value)",
  fixed = "Fixed (bank value)",
  free = "Free calibration"
)
# 固定在題庫的值的狀態
KITSUI_STATUS_FIXED <- c("kept", "fixed")
# 固定的步驟和題庫差多少算不同
KITSUI_STATUS_TOL <- 1e-8

#' 一個量尺這一回合每一題的狀態
#'
#' 新版本照紀錄的 "new version"（"舊題號 -> 新題號"）；拿掉的照 "category problem, left out"；
#' 不在題庫的是新題；其他題庫的題固定在題庫的值：判斷過、沒有偏移的是「固定（沿用題庫）」，
#' 其他是「固定（不判斷偏移，沿用題庫）」，原因取自紀錄或偏移表的 reason。
#' @param item 這一回合的 kits_item()；NULL（停下來）時回傳 NULL
#' @param drift kits_drift() 或 NULL（自由校準）
#' @param log 這個量尺這一回合的紀錄（kitsui_round()$log 的列）
#' @param bank 這一回合開始時這個量尺的題庫（item_id、item_score、beta）；0 列是自由校準
#' @return tibble：key（這一回合開始時的題號）、item_id（畫面上的；新版本是「a → a_r2」）、
#'   status、kind（KITSUI_STATUS 的名稱）、steps（這一回合的步驟數）、detail
#' @noRd
kitsui_item_status <- function(item, drift, log, bank) {
  if (is.null(item)) return(NULL)
  co <- as.data.frame(stats::coef(item))
  n_steps <- \(ids) as.integer(table(co$item_id)[ids])
  pick <- \(check, ids) {
    hit <- log[log$check %in% check, ]
    hit$detail[match(ids, hit$item_id)]
  }
  row <- \(key, shown, kind, steps, detail) tibble::tibble(
    key = key, item_id = shown, status = unname(KITSUI_STATUS[kind]), kind = kind,
    steps = steps, detail = dplyr::coalesce(detail, "")
  )
  gone <- unique(log$item_id[log$check == "category problem, left out"])
  out <- row(gone, gone, rep("out", length(gone)), rep(NA_integer_, length(gone)),
             pick("category problem, left out", gone))
  ids <- unique(co$item_id)
  if (nrow(bank) == 0) {
    free <- row(ids, ids, rep("free", length(ids)), n_steps(ids), NA_character_)
    return(kitsui_status_sort(dplyr::bind_rows(out, free)))
  }
  # 新版本：紀錄的 "舊題號 -> 新題號"
  nv <- log$detail[log$check == "new version"]
  from <- sub(" -> .*$", "", nv)
  to <- sub("^.* -> ", "", nv)
  # 原文：→
  moved <- row(from, paste(from, "\u2192", to), rep("moved", length(from)), n_steps(to),
               pick("drift", from))
  rest <- setdiff(ids, to)
  fresh <- rest[!rest %in% bank$item_id]
  new <- row(fresh, fresh, rep("new", length(fresh)), n_steps(fresh),
             # 原文：不在題庫裡，這一回合第一次估計
             "\u4e0d\u5728\u984c\u5eab\u88e1\uff0c\u9019\u4e00\u56de\u5408\u7b2c\u4e00\u6b21\u4f30\u8a08")
  dplyr::bind_rows(moved, out, new, kitsui_status_fixed(setdiff(rest, fresh), co, drift, log,
                                                         bank)) |>
    kitsui_status_sort()
}

#' 固定在題庫的值的題：判斷過、沒有偏移的，與沒有判斷的（原因）；有新的步驟時也寫出來
#' @noRd
kitsui_status_fixed <- function(ids, co, drift, log, bank) {
  # 不能判斷偏移時（drift 是 NULL）沒有偏移表：每一題的原因都在紀錄裡
  items <- as.data.frame(drift$items %||% data.frame(item_id = character(), drift = logical(),
                                                     reason = character()))
  at <- match(ids, items$item_id)
  drifted <- items$drift[at]
  checks <- c("category problem, kept fixed", "no CML estimate, kept fixed",
              "drift not judged, kept fixed")
  kept_log <- log[log$check %in% checks, ]
  logged <- kept_log$detail[match(ids, kept_log$item_id)]
  judged <- drifted %in% FALSE & is.na(logged)
  reason <- unname(ITEMS_REASON_ZH[items$reason[at]])
  why <- dplyr::coalesce(logged, reason)
  # 偏移了，但新版本估不出來：固定在題庫的值（紀錄寫原因）
  # 原文：偏移了，但
  why <- dplyr::if_else(drifted %in% TRUE & !is.na(why), paste0("\u504f\u79fb\u4e86\uff0c\u4f46", why), why)
  # 原文：已判斷，沒有偏移
  detail <- dplyr::if_else(judged, "\u5df2\u5224\u65b7\uff0c\u6c92\u6709\u504f\u79fb", dplyr::coalesce(why, ""))
  # 題庫沒有的步驟：這一回合另外估（例如這一回合有比題庫更高的分數）
  extra <- dplyr::anti_join(co[co$item_id %in% ids, ], bank, by = c("item_id", "item_score"))
  more <- purrr::map_chr(ids, \(id) {
    s <- extra$item_score[extra$item_id == id]
    # 原文：（這一回合估的步驟： | 、 | ）
    if (length(s) == 0) "" else paste0("\uff08\u9019\u4e00\u56de\u5408\u4f30\u7684\u6b65\u9a5f\uff1a", paste(s, collapse = "\u3001"), "\uff09")
  })
  tibble::tibble(
    key = ids, item_id = ids, kind = dplyr::if_else(judged, "fixed", "kept"),
    steps = as.integer(table(co$item_id)[ids]), detail = paste0(detail, more)
  ) |>
    dplyr::mutate(status = unname(KITSUI_STATUS[.data$kind]), .after = "item_id")
}

#' 照 KITSUI_STATUS 的順序排（同一種狀態裡保持原來的順序）
#' @noRd
kitsui_status_sort <- function(tab) {
  tab[order(match(tab$kind, names(KITSUI_STATUS))), ]
}

#' 核對：固定的題，這一回合的參數（coef(item) 的 beta）和題庫的值差多少
#' @param status kitsui_item_status()
#' @param bank 這一回合開始時這個量尺的題庫
#' @return list(n_items, n_steps, max_diff, bad)：bad 是差大於 tol 的步驟
#'   （item_id、item_score、beta、beta_bank、diff）
#' @noRd
kitsui_fixed_check <- function(item, status, bank, tol = KITSUI_STATUS_TOL) {
  keys <- status$key[status$kind %in% KITSUI_STATUS_FIXED]
  co <- as.data.frame(stats::coef(item))[c("item_id", "item_score", "beta")]
  hit <- co[co$item_id %in% keys, ] |>
    dplyr::inner_join(dplyr::select(bank, "item_id", "item_score", beta_bank = "beta"),
                      by = c("item_id", "item_score")) |>
    dplyr::mutate(diff = abs(.data$beta - .data$beta_bank))
  bad <- hit[!(hit$diff <= tol), ]
  list(n_items = length(keys), n_steps = nrow(hit), max_diff = max(c(0, hit$diff)),
       bad = tibble::as_tibble(bad))
}

#' 最大差的寫法：0 就寫 0，其他用科學記號（例如 3.6e-15）
#' @noRd
kitsui_diff_text <- function(x) {
  if (x == 0) "0" else formatC(x, format = "e", digits = 1)
}

#' 「固定了哪些題」的兩句話：固定與其他狀態的題數；核對的結果（沒有固定的題時 NULL）
#' @param check kitsui_fixed_check()；自由校準時 NULL
#' @return list(main, verify, ok)：ok 是固定的步驟都和題庫相同
#' @noRd
kitsui_status_text <- function(status, check = NULL) {
  n <- \(kind) sum(status$kind == kind)
  # 原文：另外 %d 題這一回合拿掉。
  dropped <- if (n("out") > 0) sprintf("\u53e6\u5916 %d \u984c\u9019\u4e00\u56de\u5408\u62ff\u6389\u3002", n("out"))
  if (n("free") > 0 || is.null(check)) {
    # 原文：沒有題庫，這個量尺是自由校準，沒有固定的題：%d 題都是這一回合估計的。
    main <- sprintf("\u6c92\u6709\u984c\u5eab\uff0c\u9019\u500b\u91cf\u5c3a\u662f\u81ea\u7531\u6821\u6e96\uff0c\u6c92\u6709\u56fa\u5b9a\u7684\u984c\uff1a%d \u984c\u90fd\u662f\u9019\u4e00\u56de\u5408\u4f30\u8a08\u7684\u3002",
                    n("free"))
    return(list(main = paste0(main, dropped), verify = NULL, ok = TRUE))
  }
  main <- sprintf(
    # 原文：這一回合固定 %d 題（沿用題庫的參數），換成新版本 %d 題，新題 %d 題，拿掉 %d 題。
    "\u9019\u4e00\u56de\u5408\u56fa\u5b9a %d \u984c\uff08\u6cbf\u7528\u984c\u5eab\u7684\u53c3\u6578\uff09\uff0c\u63db\u6210\u65b0\u7248\u672c %d \u984c\uff0c\u65b0\u984c %d \u984c\uff0c\u62ff\u6389 %d \u984c\u3002",
    n("fixed") + n("kept"), n("moved"), n("new"), n("out")
  )
  # 原文：完全相同 | 相同
  same <- if (check$max_diff <= 1e-12) "\u5b8c\u5168\u76f8\u540c" else "\u76f8\u540c"
  # 原文：固定的 %d 題、%d 個步驟，參數和題庫%s（最大差 %s）。
  verify <- sprintf("\u56fa\u5b9a\u7684 %d \u984c\u3001%d \u500b\u6b65\u9a5f\uff0c\u53c3\u6578\u548c\u984c\u5eab%s\uff08\u6700\u5927\u5dee %s\uff09\u3002", check$n_items,
                    check$n_steps, same, kitsui_diff_text(check$max_diff))
  if (nrow(check$bad) > 0) {
    # 原文：固定的 %d 題、%d 個步驟裡，有 %d 個步驟和題庫不同（最大差 %s）。
    verify <- sprintf("\u56fa\u5b9a\u7684 %d \u984c\u3001%d \u500b\u6b65\u9a5f\u88e1\uff0c\u6709 %d \u500b\u6b65\u9a5f\u548c\u984c\u5eab\u4e0d\u540c\uff08\u6700\u5927\u5dee %s\uff09\u3002",
                      check$n_items, check$n_steps, nrow(check$bad),
                      kitsui_diff_text(check$max_diff))
  }
  list(main = main, verify = verify, ok = nrow(check$bad) == 0)
}

#' 和題庫不同的步驟，一步一句（紅框裡列出來）
#' @noRd
kitsui_fixed_bad_lines <- function(bad) {
  # 原文：%s 步驟 %d：這一回合 %.4f，題庫 %.4f（差 %s）
  sprintf("%s \u6b65\u9a5f %d\uff1a\u9019\u4e00\u56de\u5408 %.4f\uff0c\u984c\u5eab %.4f\uff08\u5dee %s\uff09", bad$item_id, as.integer(bad$item_score),
          bad$beta, bad$beta_bank, purrr::map_chr(bad$diff, kitsui_diff_text))
}

# 偏移把關圖：每一種狀態的點（顏色在 kit_chart_role()：固定藍、偏移朱紅、其他原因固定綠、
# 不判斷灰；shape 是 ggplot2 的點形：圓、叉、菱形、方、空心圓）；unjudged 是沒有判斷的步驟
# （上下的人不夠），不管是哪一題
KITSUI_DRIFT_LOOKS <- list(
  fixed = list(col = kit_chart_role("fixed"), shape = 16),
  moved = list(col = kit_chart_role("moved"), shape = 4),
  kept = list(col = kit_chart_role("kept"), shape = 18),
  other = list(col = kit_chart_role("other"), shape = 15),
  unjudged = list(col = kit_chart_role("unjudged"), shape = 1,
                  name = "Step not judged (too few people above/below)")
)

#' 偏移把關圖（ggplot）：新的門檻對題庫的門檻；kits 的 autoplot(drift) 的那條最後的線，
#' 點照 kitsUI 的狀態上色，加上灰色帶子（判斷用的線 ± cut 個殘差標準差；帶子外的步驟被拿掉）
#'
#' 畫面上用 kitsui_plotly() 轉成 plotly（點的 text 是滑鼠提示：題號、步驟、兩個門檻、離判斷線多遠）；
#' 下載是同一張圖的 PNG。
#' 沒有判斷的步驟（上下的人不夠）畫成灰色空心圓：它們在帶子外也不算偏移。
#' 帶子用 kits::algo_screen() 重算（和 kits_drift() 的判斷相同）；算出來和 drift 的判斷
#' 不一樣時不畫帶子。
#' @param status kitsui_item_status()（key、status、kind）
#' @noRd
kitsui_drift_plot <- function(drift, status) {
  # kits 的最後那條線（x、y、name）：照 kits 的算法與圖例的字
  line <- as.data.frame(ggplot2::autoplot(drift, type = "scatter")$layers[[1]]$data)
  # kits 1.0 的線還有判斷用的線和帶子（kind）；這裡只拿最後那條線，判斷用的線和帶子下面自己畫成灰色帶子
  if ("kind" %in% names(line)) line <- line[line$kind == "final", , drop = FALSE]
  pts <- as.data.frame(drift$points)
  at <- match(pts$item_id, status$key)
  pts$kind <- dplyr::coalesce(status$kind[at], "other")
  pts$status <- dplyr::coalesce(unname(KITSUI_STATUS_EN[pts$kind]), "Other")
  pts$look <- dplyr::if_else(pts$judged %in% TRUE, pts$kind, "unjudged")
  # 判斷的步驟離判斷用的線多遠（判斷用的數字；kits 的 max_abs_resid 是對最後的線算的）
  jd <- kitsui_drift_judging(drift)
  pts$dist <- NA_real_
  if (!is.null(jd)) pts$dist[pts$judged %in% TRUE] <- jd$points$resid_judging
  not_judged <- dplyr::if_else(pts$judged %in% TRUE, "",
                               "<br>Step not judged (too few people above/below)")
  dist <- if (is.null(jd)) "" else dplyr::if_else(
    is.na(pts$dist), "",
    sprintf("<br>Distance from judging line: %.2f (limit %.2f)", abs(pts$dist), jd$limit)
  )
  pts$hover <- sprintf(
    "%s step %d<br>%s<br>Bank threshold (fixed value): %.2f<br>Free trial threshold: %.2f%s%s",
    pts$item_id, as.integer(pts$item_score), pts$status, pts$thr_ref, pts$thr_new, dist, not_judged
  )
  looks <- intersect(names(KITSUI_DRIFT_LOOKS), unique(pts$look))
  names_of <- vapply(looks, \(k) KITSUI_DRIFT_LOOKS[[k]]$name %||% pts$status[pts$look == k][1], "")
  pts$legend <- factor(unname(names_of[pts$look]), levels = unique(unname(names_of)))
  cols <- stats::setNames(vapply(looks, \(k) KITSUI_DRIFT_LOOKS[[k]]$col, ""), names_of)
  shapes <- stats::setNames(vapply(looks, \(k) KITSUI_DRIFT_LOOKS[[k]]$shape, 1), names_of)
  # 線：kits 的最後那條線（實線）；有帶子時加上判斷用的線（虛線，帶子的中線，拿掉偏移的步驟之前）
  lines <- data.frame(x = line$x, y = line$y, name = as.character(line$name))
  band <- kitsui_drift_band(drift, pts)
  if (!is.null(band)) {
    lines <- rbind(lines, data.frame(x = band$ends, y = band$mid, name = "Judging line (all judged steps)"))
  }
  lines$name <- factor(lines$name, levels = unique(lines$name))
  g <- ggplot2::ggplot()
  if (!is.null(band)) {
    shade <- data.frame(x = band$x, y = band$y,
                        name = sprintf("Grey band: judging line \u00b1 %s SD", band$cut))
    g <- g +
      ggplot2::geom_polygon(ggplot2::aes(.data$x, .data$y, fill = .data$name), data = shade, alpha = 0.18) +
      ggplot2::scale_fill_manual(values = stats::setNames(kitDesign::kit_chart_neutral(), shade$name[1]),
                                 name = NULL)
  }
  # 點的 text 是 plotly 的滑鼠提示（ggplot2 不認得 text，靜態圖不畫它）
  dots <- suppressWarnings(ggplot2::geom_point(
    ggplot2::aes(.data$thr_new, .data$thr_ref, colour = .data$legend, shape = .data$legend, text = .data$hover),
    data = pts, size = 2.5
  ))
  # 帶子在最下面，線其次，點在最上面；軸與標題寫清楚：點是固定之前的試算，不是固定之後的參數
  g +
    ggplot2::geom_line(ggplot2::aes(.data$x, .data$y, linetype = .data$name, group = .data$name),
                       data = lines, colour = KITSUI_GG_INK, linewidth = 0.6) +
    dots +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::scale_shape_manual(values = shapes, name = NULL) +
    ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "dashed")[seq_len(nlevels(lines$name))],
                                                            levels(lines$name)), name = NULL) +
    # 圖例有線、帶子、點三組，放在同一列會超出圖的寬度：一組一列
    ggplot2::theme(legend.box = "vertical") +
    ggplot2::labs(title = "Drift check before fixing",
                  x = "Threshold, free trial this round (before fixing, own scale)",
                  y = "Bank threshold (fixed value)")
}

#' 灰色帶子的四個角：判斷用的線（全部判斷的步驟的 mean/sigma）± cut 個殘差標準差
#' @return list(x, y, cut)；判斷的步驟不到 3 個或重算不出 drift 的判斷時 NULL
#' @noRd
kitsui_drift_band <- function(drift, pts) {
  jd <- kitsui_drift_judging(drift)
  if (is.null(jd)) return(NULL)
  h <- jd$limit
  # 和 kits 的線一樣寬
  ends <- range(c(pts$thr_new, pts$thr_ref), na.rm = TRUE)
  mid <- jd$intercept0 + jd$slope0 * ends
  list(x = c(ends, rev(ends), ends[1]), y = c(mid + h, rev(mid) - h, mid[1] + h), cut = jd$cut,
       ends = ends, mid = mid)
}

#' 判斷偏移用的線（第一條線）與每個判斷的步驟離它多遠
#'
#' kits_drift() 用全部判斷的步驟（上下各有 min_n 人）畫一條 mean/sigma 的線（判斷用的線），離線超過
#' cut 個殘差標準差（帶子的半寬 band）的步驟拿掉（偏移），再用留下的步驟畫最後那條線。
#' kits 1.0 的 drift 存了判斷用的線（intercept0、slope0）、band 和每個步驟到它的殘差（points$resid0）；
#' points$resid 與 items$max_abs_resid 是對最後那條線算的。這裡只讀 kits 存的數字，不自己重算。
#' 沒有這些欄位的 drift（kits 1.0 以前存的）回傳 NULL：不畫帶子，也不顯示到判斷線的距離。
#' @return list(points：判斷的步驟，多一欄 resid_judging；cut、sd、limit（band）、
#'   intercept0、slope0、n（判斷的步驟數））；或 NULL
#' @noRd
kitsui_drift_judging <- function(drift) {
  if (is.null(drift) || is.null(drift$band) || is.null(drift$intercept0) || is.null(drift$slope0)) return(NULL)
  pts <- as.data.frame(drift$points)
  if (!"resid0" %in% names(pts)) return(NULL)
  use <- pts[pts$judged %in% TRUE, ]
  if (nrow(use) < 3) return(NULL)
  cut <- drift$info$settings$cut %||% kitsui_drift_cut()
  use$resid_judging <- use$resid0
  list(points = use, cut = cut, sd = drift$band / cut, limit = drift$band, intercept0 = drift$intercept0,
       slope0 = drift$slope0, n = nrow(use))
}

#' 偏移表的每一題：kits_drift() 的 items 加上步驟的資訊
#'
#' steps：交給 kits_drift() 比較的步驟數；steps_judged：判斷的步驟數（上下各有 min_n 人）；
#' steps_dropped：被拿掉的步驟（分數）；max_dist_judging：判斷的步驟離判斷用的線（第一條線）
#' 最遠的距離，這是判斷用的數字（重算不出來時是 NA）；max_dist_final：kits 的 max_abs_resid，
#' 所有步驟（包括沒有判斷的）離最後那條線最遠的距離。drift、suggest_fix、reason 不變。
#' @return data.frame，attr(, "judging") 是 kitsui_drift_judging()
#' @noRd
kitsui_drift_items <- function(drift) {
  items <- as.data.frame(drift$items)
  pts <- as.data.frame(drift$points)
  jd <- kitsui_drift_judging(drift)
  pts$resid_judging <- rep(NA_real_, nrow(pts))
  if (!is.null(jd)) pts$resid_judging[pts$judged %in% TRUE] <- jd$points$resid_judging
  far <- \(x) if (all(is.na(x))) NA_real_ else max(abs(x), na.rm = TRUE)
  per <- dplyr::summarise(
    pts,
    steps = dplyr::n(),
    steps_judged = sum(.data$judged %in% TRUE),
    steps_dropped = paste(as.integer(.data$item_score[.data$dropped %in% TRUE]), collapse = ", "),
    max_dist_judging = far(.data$resid_judging[.data$judged %in% TRUE]),
    .by = "item_id"
  )
  at <- match(items$item_id, per$item_id)
  out <- data.frame(
    item_id = items$item_id,
    steps = dplyr::coalesce(per$steps[at], 0L),
    steps_judged = dplyr::coalesce(per$steps_judged[at], 0L),
    steps_dropped = dplyr::coalesce(per$steps_dropped[at], ""),
    max_dist_judging = per$max_dist_judging[at],
    max_dist_final = items$max_abs_resid,
    drift = items$drift, suggest_fix = items$suggest_fix, reason = items$reason
  )
  attr(out, "judging") <- jd
  out
}

#' 偏移的題在紀錄裡的說明（中文、英文）：哪一步被拿掉、離判斷用的線多遠、界線是多少
#' @param ids 偏移的題
#' @return list(zh, en)，和 ids 一樣長
#' @noRd
kitsui_drift_detail <- function(drift, ids) {
  if (length(ids) == 0) return(list(zh = character(), en = character()))
  tab <- kitsui_drift_items(drift)
  jd <- attr(tab, "judging")
  cut <- drift$info$settings$cut %||% kitsui_drift_cut()
  pts <- as.data.frame(drift$points)
  one <- \(id) {
    s <- pts[pts$item_id == id & pts$dropped %in% TRUE, ]
    steps <- as.integer(s$item_score)
    # 原文：第  | 、 |  步
    zh_steps <- paste0("\u7b2c ", paste(steps, collapse = "\u3001"), " \u6b65")
    en_steps <- paste0(if (length(steps) > 1) "steps " else "step ", paste(steps, collapse = ", "))
    if (is.null(jd)) {
      return(c(
        # 原文：%s被拿掉：離判斷用的線（拿掉之前、用全部判斷的步驟畫的線）超過 %s 個殘差標準差
        sprintf("%s\u88ab\u62ff\u6389\uff1a\u96e2\u5224\u65b7\u7528\u7684\u7dda\uff08\u62ff\u6389\u4e4b\u524d\u3001\u7528\u5168\u90e8\u5224\u65b7\u7684\u6b65\u9a5f\u756b\u7684\u7dda\uff09\u8d85\u904e %s \u500b\u6b98\u5dee\u6a19\u6e96\u5dee",
                zh_steps, cut),
        sprintf("%s dropped: more than %s residual SD from the judging line (drawn through all judged steps before dropping)",
                en_steps, cut)
      ))
    }
    d <- abs(jd$points$resid_judging[jd$points$item_id == id & jd$points$dropped %in% TRUE])
    # 小數位數：距離四捨五入以後要看得出比界線大（例如 0.274 與 0.271 寫成 0.274、0.271）
    k <- 2
    while (k < 4 && any(round(d, k) <= round(jd$limit, k))) k <- k + 1
    dist <- formatC(d, format = "f", digits = k)
    limit <- formatC(jd$limit, format = "f", digits = k)
    c(
      # 原文：%s離判斷用的線 %s logit，超過界線 %s logit（%s 個殘差標準差，%d 個判斷的步驟算的）
      sprintf("%s\u96e2\u5224\u65b7\u7528\u7684\u7dda %s logit\uff0c\u8d85\u904e\u754c\u7dda %s logit\uff08%s \u500b\u6b98\u5dee\u6a19\u6e96\u5dee\uff0c%d \u500b\u5224\u65b7\u7684\u6b65\u9a5f\u7b97\u7684\uff09",
              # 原文：、
              zh_steps, paste(dist, collapse = "\u3001"), limit, cut, jd$n),
      sprintf("%s %s %s logit from the judging line, beyond the limit %s logit (%s residual SD of the %d judged steps)",
              en_steps, if (length(steps) > 1) "are" else "is", paste(dist, collapse = ", "),
              limit, cut, jd$n)
    )
  }
  both <- purrr::map(ids, one)
  list(zh = purrr::map_chr(both, 1), en = purrr::map_chr(both, 2))
}
