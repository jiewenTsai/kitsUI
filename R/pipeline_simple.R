# 簡易模式：寬格式的作答（一列一個人的一次施測、一欄一題）-> 一次校準全部的題、適配、
# 共同題跨波的穩定性、每一列的能力值、分數對照表。沒有固定檔、回合、連結。
# 給完全不懂心理計量的人用：選項少、每個判斷都有文獻（KITSUI_SIMPLE_REFS）。

# 共同題跨波穩定性：只用一條標準，ETS 的 A 級界線（Zwick, 2012）換成 logit：
# |差異| >= 1.0 / 2.35 = 0.43 logit，而且在 .05 顯著（|z| >= 1.96）時標「注意」
KITSUI_SIMPLE_DIF_SIZE <- 0.43
KITSUI_SIMPLE_DIF_Z <- 1.96

#' 簡易模式的示範資料：情緒表達四個波次（G1–G4）
#'
#' 400 個孩子，每一波長 0.6 logit。emo1–emo3 是共同題；emo4、emo5 只在 G1–G3；
#' emo6 只在 G4。每題 0、1、2 分。emo3 在 G4 故意變難 0.8 logit（跨波不穩定的例子）。
#' @return tibble：id、wave、emo1–emo6（沒施測是 NA）
#' @noRd
kitsui_simple_demo <- function() {
  n <- 400
  kids <- withr_seed(1, tibble::tibble(
    id = sprintf("c%03d", seq_len(n)),
    start = stats::rnorm(n, 0, 1),
    slope = stats::rnorm(n, 0.6, 0.2)
  ))
  long <- tidyr_crossing(kids, wave = 1:4)
  betas <- list(emo1 = c(-1.5, -0.5), emo2 = c(-1, 0), emo3 = c(-0.5, 0.5),
                emo4 = c(0, 1), emo5 = c(0.5, 1.5), emo6 = c(1, 2))
  theta <- long$start + long$slope * (long$wave - 1)
  X <- kits::kits_sim(theta, betas, seed = 1)
  # emo3 在 G4 變難 0.8 logit
  g4 <- long$wave == 4
  X[g4, "emo3"] <- kits::kits_sim(theta[g4], list(emo3 = c(0.3, 1.3)), seed = 101)[, "emo3"]
  X[long$wave == 4, c("emo4", "emo5")] <- NA
  X[long$wave < 4, "emo6"] <- NA
  dplyr::bind_cols(
    tibble::tibble(id = long$id, wave = paste0("G", long$wave)),
    tibble::as_tibble(X)
  )
}

# 用固定的種子跑一段（不改到使用者的亂數狀態）
withr_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else
    assign(".Random.seed", old, globalenv()))
  set.seed(seed)
  expr
}

# 每個孩子 × 每個波次一列（不用 tidyr）
tidyr_crossing <- function(df, wave) {
  rows <- rep(seq_len(nrow(df)), each = length(wave))
  dplyr::mutate(df[rows, ], wave = rep(wave, times = nrow(df)))
}

#' 猜哪一欄是 id、哪一欄是波次、哪些是題目（使用者可以改）
#' @return list(id, wave（"" 表示沒有波次）, items)
#' @noRd
kitsui_simple_guess <- function(df) {
  cols <- enc2utf8(names(df))
  names(df) <- cols
  pick <- \(pattern, from) from[grepl(pattern, from, ignore.case = TRUE)][1]
  # 原文：^(id|subj|sid|student|child|name)|編號|學號|代號|姓名
  id <- pick("^(id|subj|sid|student|child|name)|\u7de8\u865f|\u5b78\u865f|\u4ee3\u865f|\u59d3\u540d", cols)
  if (is.na(id)) id <- cols[1]
  # 原文：^(wave|time|grade|occasion|t)$|wave|波次|年級|時間點|梯次
  wave <- pick("^(wave|time|grade|occasion|t)$|wave|\u6ce2\u6b21|\u5e74\u7d1a|\u6642\u9593\u9ede|\u68af\u6b21",
               # 原文：戳記|timestamp
               setdiff(cols, c(id, cols[grepl("\u6233\u8a18|timestamp", cols, ignore.case = TRUE)])))
  if (is.na(wave)) wave <- ""
  # 不是題目的欄：總分、性別、年齡這類
  # 原文：總分|合計|平均|total|sum|mean|性別|sex|gender|年齡|age|月齡
  not_item <- grepl("\u7e3d\u5206|\u5408\u8a08|\u5e73\u5747|total|sum|mean|\u6027\u5225|sex|gender|\u5e74\u9f61|age|\u6708\u9f61", cols,
                    ignore.case = TRUE)
  rest <- setdiff(cols[!not_item], c(id, wave))
  items <- rest[purrr::map_lgl(df[rest], kitsui_simple_is_score)]
  list(id = id, wave = wave, items = items)
}

# 一欄可以當題目：數字、整數、不是負數（全部空白的欄也不算）
kitsui_simple_is_score <- function(x) {
  x <- suppressWarnings(as.numeric(unclass(x)))
  x <- x[!is.na(x)]
  length(x) > 0 && all(x == round(x)) && all(x >= 0)
}

# 「遺漏值代碼」欄的字 -> 數字（"9, 99" -> c(9, 99)）；不是數字時 NULL
kitsui_simple_codes <- function(text) {
  # 原文：[,，、 ]+
  parts <- trimws(unlist(strsplit(text %||% "", "[,\uff0c\u3001 ]+")))
  parts <- parts[nzchar(parts)]
  num <- suppressWarnings(as.numeric(parts))
  if (anyNA(num)) NULL else num
}

# 看起來像遺漏碼的分數：最大的值是 7、8、9、77、88、99… 而且比其他分數大 3 以上
KITSUI_SIMPLE_SUSPECT <- c(7, 8, 9, 77, 88, 97, 98, 99, 777, 888, 999)
kitsui_simple_suspect <- function(v) {
  u <- sort(unique(v[!is.na(v)]))
  if (length(u) < 2) return(NULL)
  top <- u[length(u)]
  rest <- u[-length(u)]
  if (!top %in% KITSUI_SIMPLE_SUSPECT || top - max(rest) < 3) return(NULL)
  list(code = top, n = sum(v == top, na.rm = TRUE), min = min(rest), max = max(rest))
}

# 波次的順序：每個值裡的數字（阿拉伯數字或一、二、三…）都不同時照數字排，否則照文字排
kitsui_simple_wave_order <- function(x) {
  u <- unique(as.character(x))
  num <- purrr::map_dbl(u, kitsui_simple_wave_number)
  if (!anyNA(num) && !anyDuplicated(num)) u[order(num)] else sort(u)
}

# 原文：一 | 二 | 三 | 四 | 五 | 六 | 七
KITSUI_ZH_DIGITS <- c("\u4e00" = 1, "\u4e8c" = 2, "\u4e09" = 3, "\u56db" = 4, "\u4e94" = 5, "\u516d" = 6, "\u4e03" = 7,
                      # 原文：八 | 九 | 十 | 十一 | 十二
                      "\u516b" = 8, "\u4e5d" = 9, "\u5341" = 10, "\u5341\u4e00" = 11, "\u5341\u4e8c" = 12)
kitsui_simple_wave_number <- function(x) {
  d <- regmatches(x, regexpr("[0-9]+(\\.[0-9]+)?", x))
  if (length(d) == 1) return(as.numeric(d))
  # 原文：十[一二]?|[一二三四五六七八九十]
  zh <- regmatches(x, regexpr("\u5341[\u4e00\u4e8c]?|[\u4e00\u4e8c\u4e09\u56db\u4e94\u516d\u4e03\u516b\u4e5d\u5341]", x))
  if (length(zh) == 1) return(unname(KITSUI_ZH_DIGITS[zh]))
  NA_real_
}

#' 整理成作答矩陣，並列出會停下來的問題、要注意的事與要知道的事
#'
#' - problems（停下來）：沒選 id、題目少於 2 題、題目欄有文字、小數、負數、看起來像遺漏碼的
#'   分數（例如 1–4 分的題出現 9），id 或波次有空白、同一個 id 在同一個波次有兩列。
#' - warnings（可以算，但請注意）：拿掉的題、共同題少於 3 題、題目很少、波次欄看起來不像波次。
#' - notes（照做了）：遺漏值代碼當成空白、全部分數減掉最低分、整列沒有作答的列拿掉。
#' @param id、wave、items 欄名；wave 是 "" 時沒有波次（一次施測）
#' @param missing 遺漏值代碼（字，例如 "9, 99"）：這些值當成空白
#' @param wave_order 波次的順序（從早到晚）；NULL 時照 kitsui_simple_wave_order()
#' @return list(X, persons（visit_id、id、wave、time）, items, dropped, shift, codes, n_coded,
#'   has_wave, waves, common, problems, warnings, notes)
#' @noRd
kitsui_simple_prepare <- function(df, id, wave = "", items, missing = "", wave_order = NULL) {
  names(df) <- enc2utf8(names(df))
  id <- enc2utf8(id %||% "")
  wave <- enc2utf8(wave %||% "")
  items <- enc2utf8(items %||% character())
  out <- \(problems) list(problems = problems, warnings = character(), notes = character())
  # 原文：請選 id 欄。
  if (!nzchar(id) || !id %in% names(df)) return(out("\u8acb\u9078 id \u6b04\u3002"))
  has_wave <- nzchar(wave) && wave %in% names(df)
  # 原文：id 欄和波次欄不能是同一欄。
  if (has_wave && wave == id) return(out("id \u6b04\u548c\u6ce2\u6b21\u6b04\u4e0d\u80fd\u662f\u540c\u4e00\u6b04\u3002"))
  items <- setdiff(intersect(items, names(df)), c(id, wave))
  # 原文：請至少勾 2 題。
  if (length(items) < 2) return(out("\u8acb\u81f3\u5c11\u52fe 2 \u984c\u3002"))
  codes <- kitsui_simple_codes(missing)
  # 原文：遺漏值代碼只能填數字，例如 9，或 9, 99。
  if (is.null(codes)) return(out("\u907a\u6f0f\u503c\u4ee3\u78bc\u53ea\u80fd\u586b\u6578\u5b57\uff0c\u4f8b\u5982 9\uff0c\u6216 9, 99\u3002"))

  problems <- kitsui_simple_value_problems(df[items], codes)
  ids <- as.character(df[[id]])
  if (anyNA(ids) || any(!nzchar(ids))) {
    # 原文：id 欄有 %s 列是空白。每一列都要有 id。
    problems <- c(problems, sprintf("id \u6b04\u6709 %s \u5217\u662f\u7a7a\u767d\u3002\u6bcf\u4e00\u5217\u90fd\u8981\u6709 id\u3002",
                                    kitDesign::kit_num(sum(is.na(ids) | !nzchar(ids)))))
  }
  waves <- if (has_wave) as.character(df[[wave]]) else rep("", nrow(df))
  if (has_wave && anyNA(waves)) {
    # 原文：波次欄有 %s 列是空白。每一列都要有波次。
    problems <- c(problems, sprintf("\u6ce2\u6b21\u6b04\u6709 %s \u5217\u662f\u7a7a\u767d\u3002\u6bcf\u4e00\u5217\u90fd\u8981\u6709\u6ce2\u6b21\u3002",
                                    kitDesign::kit_num(sum(is.na(waves)))))
  }
  key <- if (has_wave) paste(ids, waves, sep = "_") else ids
  dup <- unique(key[duplicated(key)])
  if (length(dup) > 0) {
    # 原文：同一個 id 在同一個波次有兩列以上 | 同一個 id 有兩列以上
    what <- if (has_wave) "\u540c\u4e00\u500b id \u5728\u540c\u4e00\u500b\u6ce2\u6b21\u6709\u5169\u5217\u4ee5\u4e0a" else "\u540c\u4e00\u500b id \u6709\u5169\u5217\u4ee5\u4e0a"
    # 原文：如果是同一列重複貼上，請刪掉多的列。
    hint <- if (has_wave) "\u5982\u679c\u662f\u540c\u4e00\u5217\u91cd\u8907\u8cbc\u4e0a\uff0c\u8acb\u522a\u6389\u591a\u7684\u5217\u3002" else
      # 原文：同一個人有好幾次施測時，請在「哪一欄是波次」選波次欄；同一列重複貼上時，請刪掉多的列。
      "\u540c\u4e00\u500b\u4eba\u6709\u597d\u5e7e\u6b21\u65bd\u6e2c\u6642\uff0c\u8acb\u5728\u300c\u54ea\u4e00\u6b04\u662f\u6ce2\u6b21\u300d\u9078\u6ce2\u6b21\u6b04\uff1b\u540c\u4e00\u5217\u91cd\u8907\u8cbc\u4e0a\u6642\uff0c\u8acb\u522a\u6389\u591a\u7684\u5217\u3002"
    # 原文：%s：%s 個（例如 %s）。一列只能是一個人的一次施測。%s
    problems <- c(problems, sprintf("%s\uff1a%s \u500b\uff08\u4f8b\u5982 %s\uff09\u3002\u4e00\u5217\u53ea\u80fd\u662f\u4e00\u500b\u4eba\u7684\u4e00\u6b21\u65bd\u6e2c\u3002%s",
                                    what, kitDesign::kit_num(length(dup)),
                                    # 原文：、
                                    paste(utils::head(dup, 3), collapse = "\u3001"), hint))
  }
  if (length(problems) > 0) return(out(problems))

  raw <- as.data.frame(lapply(df[items], \(x) suppressWarnings(as.numeric(unclass(x)))))
  n_coded <- sum(as.matrix(raw) %in% codes)
  X <- as.matrix(as.data.frame(lapply(raw, \(v) as.integer(replace(v, v %in% codes, NA)))))
  dimnames(X) <- list(key, items)
  order <- if (has_wave && length(wave_order) > 0 && setequal(wave_order, unique(waves))) {
    as.character(wave_order)
  } else {
    kitsui_simple_wave_order(waves)
  }
  persons <- tibble::tibble(visit_id = key, id = ids, wave = waves, time = match(waves, order))
  notes <- character()
  warnings <- character()
  if (length(codes) > 0) {
    # 原文：遺漏值代碼 %s：共 %s 格當成空白。 | 、
    notes <- c(notes, sprintf("\u907a\u6f0f\u503c\u4ee3\u78bc %s\uff1a\u5171 %s \u683c\u7576\u6210\u7a7a\u767d\u3002", paste(codes, collapse = "\u3001"),
                              kitDesign::kit_num(n_coded)))
  }
  # 量表從 1 分（或更高）開始：全部減掉最低分
  shift <- min(X, na.rm = TRUE)
  if (shift > 0) {
    X <- X - shift
    # 原文：每一題的最低分都是 %d 以上，計算時全部的分數先減 %d，
    notes <- c(notes, sprintf(paste0("\u6bcf\u4e00\u984c\u7684\u6700\u4f4e\u5206\u90fd\u662f %d \u4ee5\u4e0a\uff0c\u8a08\u7b97\u6642\u5168\u90e8\u7684\u5206\u6578\u5148\u6e1b %d\uff0c",
                                     # 原文：讓最低分是 0（例如 1–5 分變成 0–4 分）。結果不受影響；
                                     "\u8b93\u6700\u4f4e\u5206\u662f 0\uff08\u4f8b\u5982 1\u20135 \u5206\u8b8a\u6210 0\u20134 \u5206\uff09\u3002\u7d50\u679c\u4e0d\u53d7\u5f71\u97ff\uff1b",
                                     # 原文：畫面上說的分數仍然是你資料裡的原始分數。
                                     "\u756b\u9762\u4e0a\u8aaa\u7684\u5206\u6578\u4ecd\u7136\u662f\u4f60\u8cc7\u6599\u88e1\u7684\u539f\u59cb\u5206\u6578\u3002"), shift, shift))
  }
  # 分數類別有問題的題：拿掉（說明用原始分數）
  dropped <- kitsui_simple_category(X, shift)
  if (nrow(dropped) > 0) {
    warnings <- c(warnings, paste0(
      # 原文：這些題不放進計算： | ；
      "\u9019\u4e9b\u984c\u4e0d\u653e\u9032\u8a08\u7b97\uff1a", paste(dropped$reason, collapse = "\uff1b"),
      # 原文：。部分計分模式估不出沒有人得到的分數。想保留時，可以把相鄰的分數合併後再上傳
      "\u3002\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\u4f30\u4e0d\u51fa\u6c92\u6709\u4eba\u5f97\u5230\u7684\u5206\u6578\u3002\u60f3\u4fdd\u7559\u6642\uff0c\u53ef\u4ee5\u628a\u76f8\u9130\u7684\u5206\u6578\u5408\u4f75\u5f8c\u518d\u4e0a\u50b3",
      # 原文：（例如沒有人得 4 分時，把 4 分和 3 分併成 3 分）。
      "\uff08\u4f8b\u5982\u6c92\u6709\u4eba\u5f97 4 \u5206\u6642\uff0c\u628a 4 \u5206\u548c 3 \u5206\u4f75\u6210 3 \u5206\uff09\u3002"
    ))
    X <- X[, !colnames(X) %in% dropped$item_id, drop = FALSE]
  }
  empty <- rowSums(!is.na(X)) == 0
  if (any(empty)) {
    # 原文：%s 列一題都沒有作答，不放進計算。
    notes <- c(notes, sprintf("%s \u5217\u4e00\u984c\u90fd\u6c92\u6709\u4f5c\u7b54\uff0c\u4e0d\u653e\u9032\u8a08\u7b97\u3002", kitDesign::kit_num(sum(empty))))
    X <- X[!empty, , drop = FALSE]
    persons <- persons[!empty, ]
  }
  n_w <- length(unique(persons$wave))
  if (has_wave && n_w > 12 && n_w > length(unique(persons$id)) / 2) {
    return(list(problems = sprintf(paste0(
      # 原文：波次欄有 %s 個不同的值，人只有 %s 個，這一欄不像波次（年級、時間點）。
      "\u6ce2\u6b21\u6b04\u6709 %s \u500b\u4e0d\u540c\u7684\u503c\uff0c\u4eba\u53ea\u6709 %s \u500b\uff0c\u9019\u4e00\u6b04\u4e0d\u50cf\u6ce2\u6b21\uff08\u5e74\u7d1a\u3001\u6642\u9593\u9ede\uff09\u3002",
      # 原文：請確認是不是選錯欄（例如 id 和波次選反了）。
      "\u8acb\u78ba\u8a8d\u662f\u4e0d\u662f\u9078\u932f\u6b04\uff08\u4f8b\u5982 id \u548c\u6ce2\u6b21\u9078\u53cd\u4e86\uff09\u3002"
    ), kitDesign::kit_num(n_w), kitDesign::kit_num(length(unique(persons$id)))),
    warnings = warnings, notes = notes))
  }
  if (ncol(X) < 2) {
    # 原文：能計算的題目少於 2 題（其他題的分數有問題，見下面的說明）。
    return(list(problems = "\u80fd\u8a08\u7b97\u7684\u984c\u76ee\u5c11\u65bc 2 \u984c\uff08\u5176\u4ed6\u984c\u7684\u5206\u6578\u6709\u554f\u984c\uff0c\u898b\u4e0b\u9762\u7684\u8aaa\u660e\uff09\u3002",
                warnings = warnings, notes = notes))
  }
  prep <- list(X = X, persons = persons, items = colnames(X), dropped = dropped, shift = shift,
               codes = codes, n_coded = n_coded, has_wave = has_wave,
               waves = intersect(order, persons$wave), split = list(),
               problems = character(), notes = notes)
  prep$common <- kitsui_simple_common(prep)
  prep$warn_data <- warnings
  prep$warnings <- c(warnings, kitsui_simple_design_warnings(prep))
  if (!kitsui_simple_connected(prep)) {
    # 原文：各波次之間沒有共同的題，接不到同一把尺上（每一波至少要和另一波有一題
    prep$problems <- paste0("\u5404\u6ce2\u6b21\u4e4b\u9593\u6c92\u6709\u5171\u540c\u7684\u984c\uff0c\u63a5\u4e0d\u5230\u540c\u4e00\u628a\u5c3a\u4e0a\uff08\u6bcf\u4e00\u6ce2\u81f3\u5c11\u8981\u548c\u53e6\u4e00\u6ce2\u6709\u4e00\u984c",
                            # 原文：一樣）。請確認題目欄有沒有勾對，或各波次的題目欄名是否一致。
                            "\u4e00\u6a23\uff09\u3002\u8acb\u78ba\u8a8d\u984c\u76ee\u6b04\u6709\u6c92\u6709\u52fe\u5c0d\uff0c\u6216\u5404\u6ce2\u6b21\u7684\u984c\u76ee\u6b04\u540d\u662f\u5426\u4e00\u81f4\u3002")
  }
  prep
}

# 題目欄的值：文字、小數、負數、像遺漏碼的分數（遺漏值代碼先當成空白）
kitsui_simple_value_problems <- function(df, codes) {
  purrr::imap(df, \(x, item) {
    chr <- as.character(unclass(x))
    v <- suppressWarnings(as.numeric(chr))
    text <- !is.na(chr) & nzchar(trimws(chr)) & is.na(v)
    v[v %in% codes] <- NA
    if (any(text)) {
      # 原文：「%s」有不是數字的值（例如「%s」）。不是題目的欄請取消勾選；
      return(sprintf(paste0("\u300c%s\u300d\u6709\u4e0d\u662f\u6578\u5b57\u7684\u503c\uff08\u4f8b\u5982\u300c%s\u300d\uff09\u3002\u4e0d\u662f\u984c\u76ee\u7684\u6b04\u8acb\u53d6\u6d88\u52fe\u9078\uff1b",
                            # 原文：是題目的話，請把文字改成分數，或改成空白。
                            "\u662f\u984c\u76ee\u7684\u8a71\uff0c\u8acb\u628a\u6587\u5b57\u6539\u6210\u5206\u6578\uff0c\u6216\u6539\u6210\u7a7a\u767d\u3002"), item, chr[text][1]))
    }
    v <- v[!is.na(v)]
    if (any(v != round(v))) {
      # 原文：「%s」有小數（例如 %s）。分數要是整數。
      return(sprintf("\u300c%s\u300d\u6709\u5c0f\u6578\uff08\u4f8b\u5982 %s\uff09\u3002\u5206\u6578\u8981\u662f\u6574\u6578\u3002", item, v[v != round(v)][1]))
    }
    if (any(v < 0)) {
      neg <- sort(unique(v[v < 0]))
      # 原文：「%s」有負數（%s）。如果是代表遺漏的代碼，請在「遺漏值代碼」填 %s
      return(sprintf(paste0("\u300c%s\u300d\u6709\u8ca0\u6578\uff08%s\uff09\u3002\u5982\u679c\u662f\u4ee3\u8868\u907a\u6f0f\u7684\u4ee3\u78bc\uff0c\u8acb\u5728\u300c\u907a\u6f0f\u503c\u4ee3\u78bc\u300d\u586b %s",
                            # 原文：（會當成空白）；不是的話，分數要是 0 以上。
                            "\uff08\u6703\u7576\u6210\u7a7a\u767d\uff09\uff1b\u4e0d\u662f\u7684\u8a71\uff0c\u5206\u6578\u8981\u662f 0 \u4ee5\u4e0a\u3002"), item,
                     # 原文：、
                     paste(neg, collapse = "\u3001"), paste(neg, collapse = ", ")))
    }
    s <- kitsui_simple_suspect(v)
    if (!is.null(s)) {
      # 原文：「%s」有 %s 格是 %s，比其他分數（%s–%s 分）大很多，可能是代表遺漏的
      return(sprintf(paste0("\u300c%s\u300d\u6709 %s \u683c\u662f %s\uff0c\u6bd4\u5176\u4ed6\u5206\u6578\uff08%s\u2013%s \u5206\uff09\u5927\u5f88\u591a\uff0c\u53ef\u80fd\u662f\u4ee3\u8868\u907a\u6f0f\u7684",
                            # 原文：代碼。請在「遺漏值代碼」填 %s（會當成空白）；如果它真的是分數，
                            "\u4ee3\u78bc\u3002\u8acb\u5728\u300c\u907a\u6f0f\u503c\u4ee3\u78bc\u300d\u586b %s\uff08\u6703\u7576\u6210\u7a7a\u767d\uff09\uff1b\u5982\u679c\u5b83\u771f\u7684\u662f\u5206\u6578\uff0c",
                            # 原文：請確認分數是連續的。
                            "\u8acb\u78ba\u8a8d\u5206\u6578\u662f\u9023\u7e8c\u7684\u3002"), item, kitDesign::kit_num(s$n), s$code,
                     s$min, s$max, s$code))
    }
    NULL
  }) |>
    purrr::compact() |>
    unlist(use.names = FALSE)
}

# 分數類別有問題的題（只有一種分數、分數不連續、沒有人得最低分），原因用原始分數說
kitsui_simple_category <- function(X, shift) {
  rows <- purrr::map(colnames(X), \(item) {
    s <- sort(unique(stats::na.omit(X[, item])))
    if (length(s) == 0) return(NULL)
    orig <- s + shift
    # 原文：（出現的分數： | 、 | ）
    seen <- paste0("\uff08\u51fa\u73fe\u7684\u5206\u6578\uff1a", paste(orig, collapse = "\u3001"), "\uff09")
    gap <- setdiff(seq(min(s), max(s)), s) + shift
    reason <- if (length(s) == 1) {
      # 原文：%s 每個人都得 %s 分
      sprintf("%s \u6bcf\u500b\u4eba\u90fd\u5f97 %s \u5206", item, orig)
    } else if (length(gap) > 0) {
      # 原文：%s 沒有人得 %s 分%s | 、
      sprintf("%s \u6c92\u6709\u4eba\u5f97 %s \u5206%s", item, paste(gap, collapse = "\u3001"), seen)
    } else if (min(s) > 0) {
      # 原文：%s 沒有人得最低分 %s 分%s
      sprintf("%s \u6c92\u6709\u4eba\u5f97\u6700\u4f4e\u5206 %s \u5206%s", item, shift, seen)
    }
    if (is.null(reason)) NULL else tibble::tibble(item_id = item, reason = reason)
  })
  dplyr::bind_rows(tibble::tibble(item_id = character(), reason = character()), rows)
}

# 共同題：每一個波次都有人作答的題
kitsui_simple_common <- function(prep) {
  if (!prep$has_wave || length(prep$waves) < 2) return(character())
  answered <- purrr::map(prep$waves, \(w) {
    rows <- prep$persons$wave == w
    colnames(prep$X)[colSums(!is.na(prep$X[rows, , drop = FALSE])) > 0]
  })
  Reduce(intersect, answered)
}

# 作答設計要注意的事：波次欄像不像波次、共同題夠不夠、題目是不是很少
kitsui_simple_design_warnings <- function(prep) {
  w <- character()
  n_w <- length(prep$waves)
  n_people <- length(unique(prep$persons$id))
  if (prep$has_wave && n_w > 1 && (n_w > 12 || n_w > n_people / 2)) {
    # 原文：波次欄有 %s 個不同的值（例如 %s），人只有 %s 個。這一欄看起來不像
    w <- c(w, sprintf(paste0("\u6ce2\u6b21\u6b04\u6709 %s \u500b\u4e0d\u540c\u7684\u503c\uff08\u4f8b\u5982 %s\uff09\uff0c\u4eba\u53ea\u6709 %s \u500b\u3002\u9019\u4e00\u6b04\u770b\u8d77\u4f86\u4e0d\u50cf",
                             # 原文：波次（年級、時間點），請確認是不是選錯欄（例如 id 和波次選反了）。
                             "\u6ce2\u6b21\uff08\u5e74\u7d1a\u3001\u6642\u9593\u9ede\uff09\uff0c\u8acb\u78ba\u8a8d\u662f\u4e0d\u662f\u9078\u932f\u6b04\uff08\u4f8b\u5982 id \u548c\u6ce2\u6b21\u9078\u53cd\u4e86\uff09\u3002"),
                      # 原文：、
                      kitDesign::kit_num(n_w), paste(utils::head(prep$waves, 3), collapse = "\u3001"),
                      kitDesign::kit_num(n_people)))
  } else if (prep$has_wave && n_w > 1 && length(prep$common) == 0) {
    # 原文：沒有一題是每個波次都有的（沒有共同題）。各波次可能接不到同一把尺上，
    w <- c(w, paste0("\u6c92\u6709\u4e00\u984c\u662f\u6bcf\u500b\u6ce2\u6b21\u90fd\u6709\u7684\uff08\u6c92\u6709\u5171\u540c\u984c\uff09\u3002\u5404\u6ce2\u6b21\u53ef\u80fd\u63a5\u4e0d\u5230\u540c\u4e00\u628a\u5c3a\u4e0a\uff0c",
                     # 原文：能力值不能跨波比較。
                     "\u80fd\u529b\u503c\u4e0d\u80fd\u8de8\u6ce2\u6bd4\u8f03\u3002"))
  } else if (prep$has_wave && n_w > 1 && length(prep$common) < 3) {
    # 原文：共同題（每個波次都有的題）只有 %d 題：%s。建議至少 3 題，
    w <- c(w, sprintf(paste0("\u5171\u540c\u984c\uff08\u6bcf\u500b\u6ce2\u6b21\u90fd\u6709\u7684\u984c\uff09\u53ea\u6709 %d \u984c\uff1a%s\u3002\u5efa\u8b70\u81f3\u5c11 3 \u984c\uff0c",
                             # 原文：各波次接在同一把尺上才穩。
                             "\u5404\u6ce2\u6b21\u63a5\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\u624d\u7a69\u3002"), length(prep$common),
                      # 原文：、
                      paste(prep$common, collapse = "\u3001")))
  }
  fewest <- min(rowSums(!is.na(prep$X)))
  if (fewest < 4) {
    # 原文：有些列只作答了 %d 題。題目越少，能力值越不準（標準誤越大），
    w <- c(w, sprintf(paste0("\u6709\u4e9b\u5217\u53ea\u4f5c\u7b54\u4e86 %d \u984c\u3002\u984c\u76ee\u8d8a\u5c11\uff0c\u80fd\u529b\u503c\u8d8a\u4e0d\u6e96\uff08\u6a19\u6e96\u8aa4\u8d8a\u5927\uff09\uff0c",
                             # 原文：解釋個人分數時要小心。
                             "\u89e3\u91cb\u500b\u4eba\u5206\u6578\u6642\u8981\u5c0f\u5fc3\u3002"), fewest))
  }
  w
}

#' 每個波次各有幾列、每題有幾列作答（作答設計）
#' @return tibble：wave、n（列數），每一題一欄（有作答的列數）
#' @noRd
kitsui_simple_design <- function(prep) {
  answered <- !is.na(prep$X)
  purrr::map(prep$waves, \(w) {
    rows <- prep$persons$wave == w
    tibble::as_tibble(c(list(wave = w, n = sum(rows)),
                        as.list(colSums(answered[rows, , drop = FALSE]))))
  }) |>
    purrr::list_rbind()
}

#' 不穩定的共同題在某些波次當成不同的題（分開估計）
#'
#' 例如 emo3 在 G4 變了：G4 的作答移到新的一題 emo3_G4，原來的 emo3 只留 G1–G3。
#' emo3 不再用來把 G4 接到其他波次，但 G4 孩子在這題的作答仍然算進能力值。
#' @param split 具名的 list：題 -> 要分開的波次
#' @noRd
kitsui_simple_split <- function(prep, split) {
  split <- split[lengths(split) > 0 & names(split) %in% colnames(prep$X)]
  if (length(split) == 0) return(prep)
  X <- prep$X
  for (item in names(split)) {
    rows <- prep$persons$wave %in% split[[item]]
    new <- kitsui_simple_split_name(item, split[[item]])
    X <- cbind(X, matrix(ifelse(rows, X[, item], NA_integer_), ncol = 1,
                         dimnames = list(NULL, new)))
    X[rows, item] <- NA_integer_
  }
  touched <- c(names(split), setdiff(colnames(X), colnames(prep$X)))
  bad <- kitsui_simple_category(X[, touched, drop = FALSE], prep$shift)
  if (nrow(bad) > 0) {
    # 原文：分開估計之後，這些題的分數有問題，不能分開：
    kitDesign::kit_abort("\u5206\u958b\u4f30\u8a08\u4e4b\u5f8c\uff0c\u9019\u4e9b\u984c\u7684\u5206\u6578\u6709\u554f\u984c\uff0c\u4e0d\u80fd\u5206\u958b\uff1a",
                         # 原文：； | 。
                         paste(bad$reason, collapse = "\uff1b"), "\u3002")
  }
  prep$X <- X
  prep$items <- colnames(X)
  prep$split <- split
  prep$common <- kitsui_simple_common(prep)
  if (!kitsui_simple_connected(prep)) {
    # 原文：分開估計之後，各波次之間沒有共同的題，接不到同一把尺上。
    kitDesign::kit_abort("\u5206\u958b\u4f30\u8a08\u4e4b\u5f8c\uff0c\u5404\u6ce2\u6b21\u4e4b\u9593\u6c92\u6709\u5171\u540c\u7684\u984c\uff0c\u63a5\u4e0d\u5230\u540c\u4e00\u628a\u5c3a\u4e0a\u3002",
                         # 原文：這題可能是唯一的共同題：請改選「保留」，並在報告說明這題跨波不穩定。
                         "\u9019\u984c\u53ef\u80fd\u662f\u552f\u4e00\u7684\u5171\u540c\u984c\uff1a\u8acb\u6539\u9078\u300c\u4fdd\u7559\u300d\uff0c\u4e26\u5728\u5831\u544a\u8aaa\u660e\u9019\u984c\u8de8\u6ce2\u4e0d\u7a69\u5b9a\u3002")
  }
  prep$warnings <- c(prep$warn_data, kitsui_simple_design_warnings(prep))
  prep
}

kitsui_simple_split_name <- function(item, waves) paste0(item, "_", paste(waves, collapse = "_"))

#' 各波次接不接得起來：兩個波次有一題一樣就相連，全部的波次要連成一片
#' @noRd
kitsui_simple_connected <- function(prep) {
  if (!prep$has_wave || length(prep$waves) < 2) return(TRUE)
  sets <- purrr::map(prep$waves, \(w) {
    rows <- prep$persons$wave == w
    colnames(prep$X)[colSums(!is.na(prep$X[rows, , drop = FALSE])) > 0]
  })
  reached <- 1
  repeat {
    items <- unique(unlist(sets[reached]))
    more <- which(purrr::map_lgl(sets, \(x) any(x %in% items)))
    if (all(more %in% reached)) break
    reached <- union(reached, more)
  }
  length(reached) == length(sets)
}

#' 分開估計這一題（建議的波次）之後，各波次還接得起來嗎
#' @noRd
kitsui_simple_split_ok <- function(prep, item, waves) {
  if (length(waves) == 0) return(FALSE)
  tryCatch({
    kitsui_simple_split(prep, stats::setNames(list(waves), item))
    TRUE
  }, error = \(e) FALSE)
}

#' kits 停下來時的中文說明（常見的原因）
#' @noRd
kitsui_simple_error <- function(e) {
  msg <- conditionMessage(e)
  if (kitDesign::kit_is_user_error(e)) return(msg)
  zh <- if (grepl("share no item|separate groups", msg)) {
    # 原文：各波次之間沒有共同的題，接不到同一把尺上。
    "\u5404\u6ce2\u6b21\u4e4b\u9593\u6c92\u6709\u5171\u540c\u7684\u984c\uff0c\u63a5\u4e0d\u5230\u540c\u4e00\u628a\u5c3a\u4e0a\u3002"
  } else if (grepl("Hessian|converg|singular|not finite", msg, ignore.case = TRUE)) {
    # 原文：計算沒有收斂。常見原因：欄位選錯（例如 id 和波次選反）、題目或人太少、
    paste0("\u8a08\u7b97\u6c92\u6709\u6536\u6582\u3002\u5e38\u898b\u539f\u56e0\uff1a\u6b04\u4f4d\u9078\u932f\uff08\u4f8b\u5982 id \u548c\u6ce2\u6b21\u9078\u53cd\uff09\u3001\u984c\u76ee\u6216\u4eba\u592a\u5c11\u3001",
           # 原文：某些題幾乎每個人都滿分或零分。請先看資料檢查的提醒。
           "\u67d0\u4e9b\u984c\u5e7e\u4e4e\u6bcf\u500b\u4eba\u90fd\u6eff\u5206\u6216\u96f6\u5206\u3002\u8acb\u5148\u770b\u8cc7\u6599\u6aa2\u67e5\u7684\u63d0\u9192\u3002")
  } else {
    # 原文：計算時停下來了。
    "\u8a08\u7b97\u6642\u505c\u4e0b\u4f86\u4e86\u3002"
  }
  # 原文：（kits 的訊息： | ）
  paste0(zh, "\uff08kits \u7684\u8a0a\u606f\uff1a", msg, "\uff09")
}

#' 建議分開的波次：這題每一對標「注意」的波次都有的那個（例如 G1–G4、G2–G4、G3–G4 -> G4）
#' @noRd
kitsui_simple_split_suggest <- function(st, item) {
  pairs <- st$steps[st$steps$item_id == item & st$steps$flag, c("group_1", "group_2")]
  if (nrow(pairs) == 0) return(character())
  common <- Reduce(intersect, purrr::map(seq_len(nrow(pairs)), \(i) unlist(pairs[i, ])))
  intersect(st$waves, common)
}

#' 計算：一次校準、適配、共同題跨波穩定性、能力值、分數對照表
#' @param prep kitsui_simple_prepare() 的結果（沒有 problems）
#' @param exclude 計算能力值時不用的題（題目參數仍然是全部的題一次校準的）
#' @param split 不穩定的共同題在哪些波次分開估計（kitsui_simple_split()）
#' @return list(prep（分開估計後的）, item, coef, fit, stability（沒有波次或只有一波時 NULL）,
#'   scores, table, patterns, waves, exclude, n_unscored)
#' @noRd
kitsui_simple_run <- function(prep, exclude = character(), split = list()) {
  prep <- kitsui_simple_split(prep, split)
  X <- prep$X
  item <- suppressMessages(kits::kits_item(X, scale = "scale"))
  fit <- kits::kits_itemfit(X, item)
  stability <- if (prep$has_wave && length(prep$waves) >= 2) {
    dif <- suppressMessages(kits::kits_dif(X, group = prep$persons$wave, item = item))
    kitsui_simple_stability(dif, prep$waves)
  }
  res <- list(prep = prep, item = item, coef = as.data.frame(stats::coef(item)),
              fit = as.data.frame(fit), stability = stability)
  c(res, kitsui_simple_score(prep, res, exclude))
}

#' 能力值與分數對照表：用一次校準的題目參數，計分時可以不用某些題
#'
#' 不用的題在每一列都當作沒有作答；題目參數不重新估計，所以分數仍然在同一把尺上。
#' 拿掉之後一題都沒有的列，沒有能力值（n_unscored）。
#' @param res kitsui_simple_run() 的校準部分（item、coef）
#' @return list(scores, table, patterns, waves（各波次的人數、平均、標準差）, exclude, n_unscored)
#' @noRd
kitsui_simple_score <- function(prep, res, exclude = character()) {
  # 排除分開估計過的題時，連它分出來的新題一起排除
  extra <- purrr::imap(prep$split, \(w, item) if (item %in% exclude) kitsui_simple_split_name(item, w))
  exclude <- intersect(c(exclude, unlist(extra)), colnames(prep$X))
  X <- prep$X[, !colnames(prep$X) %in% exclude, drop = FALSE]
  keep <- rowSums(!is.na(X)) > 0
  X <- X[keep, , drop = FALSE]
  scores <- kits::kits_subj(X, res$item) |>
    as.data.frame() |>
    dplyr::left_join(prep$persons, by = "visit_id") |>
    dplyr::select("id", "wave", "time", "pattern_id", "raw", "raw_max", "theta", "se")
  patterns <- kitsui_simple_patterns(X, scores, prep$waves)
  pars <- dplyr::select(res$coef, "item_id", "item_score", "beta")
  # 每一種作答組合：只用那些題的參數做原始分數 -> 能力值
  table <- purrr::pmap(patterns, \(pattern_id, items, n_items, ...) {
    ids <- strsplit(items, ", ", fixed = TRUE)[[1]]
    kits::kits_subj_table(dplyr::filter(pars, .data$item_id %in% ids)) |>
      as.data.frame() |>
      dplyr::mutate(pattern_id = .env$pattern_id, items = .env$items, n_items = .env$n_items)
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(raw_original = .data$raw + prep$shift * .data$n_items) |>
    dplyr::select("pattern_id", "items", "n_items", "raw", "raw_original", "theta", "se")
  waves <- scores |>
    dplyr::summarise(n = dplyr::n(), mean = mean(.data$theta), sd = stats::sd(.data$theta),
                     .by = c("time", "wave")) |>
    dplyr::arrange(.data$time)
  list(scores = scores, table = table, patterns = patterns, waves = waves, exclude = exclude,
       n_unscored = sum(!keep))
}

#' 每人一列的能力值（寬格式，給 SEM 用）：ability_t1、ability_t2…、ability_se_t1…
#'
#' t 是波次的順序（time）；沒有波次時只有 ability、ability_se。某一波沒有的人是空白。
#' @param scores kitsui_simple_score() 的 scores（一列一人一波）
#' @noRd
kitsui_simple_wide <- function(scores, has_wave = TRUE) {
  if (!has_wave) return(dplyr::select(scores, "id", ability = "theta", ability_se = "se"))
  times <- sort(unique(scores$time))
  one <- \(t) scores |>
    dplyr::filter(.data$time == t) |>
    dplyr::select("id", "theta", "se") |>
    dplyr::rename_with(\(x) paste0(c(theta = "ability_t", se = "ability_se_t")[x], t),
                       c("theta", "se"))
  wide <- purrr::map(times, one) |>
    purrr::reduce(\(a, b) dplyr::full_join(a, b, by = "id"))
  ids <- unique(scores$id)
  wide <- wide[match(ids, wide$id), ]
  dplyr::select(wide, "id", paste0("ability_t", times), paste0("ability_se_t", times))
}

# 作答組合：每一種包含哪些題、幾題、哪些波次用、幾列（照計分用的作答）
kitsui_simple_patterns <- function(X, scores, order = unique(scores$wave)) {
  items <- apply(!is.na(X), 1, \(a) paste(colnames(X)[a], collapse = ", "))
  tibble::tibble(pattern_id = scores$pattern_id, items = unname(items),
                 n_items = unname(rowSums(!is.na(X))), wave = scores$wave) |>
    # 原文：、
    dplyr::summarise(n = dplyr::n(), waves = paste(intersect(order, .data$wave), collapse = "\u3001"),
                     .by = c("pattern_id", "items", "n_items"))
}

#' 共同題跨波穩定性：每一對波次、每一題的每個步驟的差異，照一條標準判斷
#'
#' 標準：|差異| >= 0.43 logit 而且 |z| >= 1.96（ETS 的 A 級界線，Zwick, 2012）標「注意」。
#' LR 檢定（Andersen, 1973）只顯示，不拿來判斷（樣本大時很小的差異也會顯著）。
#' 差異大但不顯著的題仍是「通過」，note 欄寫「資料不足以判斷」。
#' @param dif kits::kits_dif() 的結果（group 是波次）；waves 是波次的順序
#' @return list(steps（每一對波次 × 題 × 步驟）, items（每題一列）, lr, flagged, waves)
#' @noRd
kitsui_simple_stability <- function(dif, waves) {
  steps <- attr(dif, "diff") |>
    as.data.frame() |>
    dplyr::mutate(flag = kitsui_simple_flag(.data$diff, .data$z))
  items <- steps |>
    dplyr::summarise(
      pairs = dplyr::n_distinct(paste(.data$group_1, .data$group_2)),
      max_abs_diff = max(abs(.data$diff)),
      # 原文：–
      flagged = paste(unique(paste(.data$group_1, .data$group_2, sep = "\u2013")[.data$flag]),
                      # 原文：、
                      collapse = "\u3001"),
      # 原文：注意 | 通過
      status = if (any(.data$flag)) "\u6ce8\u610f" else "\u901a\u904e",
      .by = "item_id"
    ) |>
    dplyr::mutate(note = dplyr::case_when(
      # 原文：注意 | 差異大而且顯著：這題在那些波次的意思可能不一樣
      .data$status == "\u6ce8\u610f" ~ "\u5dee\u7570\u5927\u800c\u4e14\u986f\u8457\uff1a\u9019\u984c\u5728\u90a3\u4e9b\u6ce2\u6b21\u7684\u610f\u601d\u53ef\u80fd\u4e0d\u4e00\u6a23",
      # 原文：差異大但不顯著：資料不足以判斷，不代表一定穩定
      .data$max_abs_diff >= KITSUI_SIMPLE_DIF_SIZE ~ "\u5dee\u7570\u5927\u4f46\u4e0d\u986f\u8457\uff1a\u8cc7\u6599\u4e0d\u8db3\u4ee5\u5224\u65b7\uff0c\u4e0d\u4ee3\u8868\u4e00\u5b9a\u7a69\u5b9a",
      .default = ""
    ))
  list(steps = steps, items = items, lr = attr(dif, "lrtest")[c("LR", "df", "p")],
       # 原文：注意
       flagged = items$item_id[items$status == "\u6ce8\u610f"], waves = waves)
}

#' 一條標準：差異夠大（0.43 logit）而且顯著（|z| >= 1.96）
#' @noRd
kitsui_simple_flag <- function(diff, z) {
  abs(diff) >= KITSUI_SIMPLE_DIF_SIZE & abs(z) >= KITSUI_SIMPLE_DIF_Z
}

#' 結果的狀態框：完成（有要注意的事時，完成但請注意）
#' @noRd
kitsui_simple_status <- function(res) {
  prep <- res$prep
  n_people <- length(unique(prep$persons$id))
  # 原文：完成：%s 題、%s 列（%s 人）。
  msg <- sprintf("\u5b8c\u6210\uff1a%s \u984c\u3001%s \u5217\uff08%s \u4eba\uff09\u3002", ncol(prep$X),
                 kitDesign::kit_num(nrow(prep$X)), kitDesign::kit_num(n_people))
  warnings <- prep$warnings
  st <- res$stability
  if (!is.null(st) && length(st$flagged) > 0) {
    warnings <- c(warnings, sprintf(paste0(
      # 原文：共同題跨波穩定性：%s 在某些波次之間差異達 0.43 logit 以上而且顯著，
      "\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff1a%s \u5728\u67d0\u4e9b\u6ce2\u6b21\u4e4b\u9593\u5dee\u7570\u9054 0.43 logit \u4ee5\u4e0a\u800c\u4e14\u986f\u8457\uff0c",
      # 原文：怎麼處理見「1 題目」的「共同題跨波穩定性」。
      "\u600e\u9ebc\u8655\u7406\u898b\u300c1 \u984c\u76ee\u300d\u7684\u300c\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\u300d\u3002"
    # 原文：、
    ), paste(st$flagged, collapse = "\u3001")))
  }
  misfit <- res$fit$item_id[res$fit$flag != "ok"]
  if (length(misfit) > 0) {
    # 原文：適配：%s 不在 0.6–1.4 之間，見「1 題目」的適配表。
    warnings <- c(warnings, sprintf("\u9069\u914d\uff1a%s \u4e0d\u5728 0.6\u20131.4 \u4e4b\u9593\uff0c\u898b\u300c1 \u984c\u76ee\u300d\u7684\u9069\u914d\u8868\u3002",
                                    # 原文：、
                                    paste(misfit, collapse = "\u3001")))
  }
  notes <- c(prep$notes, kitsui_simple_split_text(prep), kitsui_simple_exclude_text(res))
  state <- if (length(warnings) > 0) "warning" else "success"
  kitDesign::kit_status(state, msg, warnings = warnings, notes = notes)
}

#' 一句話說明共同題跨波穩定性的結果（畫面上表格的上面）
#' @noRd
kitsui_simple_stability_text <- function(st) {
  # 原文：只有一個波次（或沒有選波次欄），不用檢查跨波穩定性。
  if (is.null(st)) return("\u53ea\u6709\u4e00\u500b\u6ce2\u6b21\uff08\u6216\u6c92\u6709\u9078\u6ce2\u6b21\u6b04\uff09\uff0c\u4e0d\u7528\u6aa2\u67e5\u8de8\u6ce2\u7a69\u5b9a\u6027\u3002")
  # 原文：（參考：整體 LR 檢定 = %.2f，df = %d，p = %s）
  lr <- sprintf("\uff08\u53c3\u8003\uff1a\u6574\u9ad4 LR \u6aa2\u5b9a = %.2f\uff0cdf = %d\uff0cp = %s\uff09", st$lr$LR, st$lr$df,
                kitsui_simple_p(st$lr$p))
  # 原文：通過
  weak <- st$items$item_id[st$items$status == "\u901a\u904e" &
                             st$items$max_abs_diff >= KITSUI_SIMPLE_DIF_SIZE]
  weak_text <- if (length(weak) > 0) sprintf(paste0(
    # 原文：%s 的差異雖然達 0.43 logit，但不顯著，所以是「通過」：這表示資料不足以判斷，
    "%s \u7684\u5dee\u7570\u96d6\u7136\u9054 0.43 logit\uff0c\u4f46\u4e0d\u986f\u8457\uff0c\u6240\u4ee5\u662f\u300c\u901a\u904e\u300d\uff1a\u9019\u8868\u793a\u8cc7\u6599\u4e0d\u8db3\u4ee5\u5224\u65b7\uff0c",
    # 原文：不代表一定穩定。
    "\u4e0d\u4ee3\u8868\u4e00\u5b9a\u7a69\u5b9a\u3002"
  # 原文：、
  ), paste(weak, collapse = "\u3001")) else ""
  if (length(st$flagged) == 0) {
    # 原文：通過：沒有一題的差異同時達到 0.43 logit 而且顯著，
    return(paste0("\u901a\u904e\uff1a\u6c92\u6709\u4e00\u984c\u7684\u5dee\u7570\u540c\u6642\u9054\u5230 0.43 logit \u800c\u4e14\u986f\u8457\uff0c",
                  # 原文：共同題可以把各波次放在同一把尺上。
                  "\u5171\u540c\u984c\u53ef\u4ee5\u628a\u5404\u6ce2\u6b21\u653e\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\u3002", weak_text, lr))
  }
  # 原文：注意： | 、
  paste0("\u6ce8\u610f\uff1a", paste(st$flagged, collapse = "\u3001"),
         # 原文： 在某些波次之間的差異達 0.43 logit 以上而且顯著，這題在那些波次的意思可能不一樣。
         " \u5728\u67d0\u4e9b\u6ce2\u6b21\u4e4b\u9593\u7684\u5dee\u7570\u9054 0.43 logit \u4ee5\u4e0a\u800c\u4e14\u986f\u8457\uff0c\u9019\u984c\u5728\u90a3\u4e9b\u6ce2\u6b21\u7684\u610f\u601d\u53ef\u80fd\u4e0d\u4e00\u6a23\u3002",
         # 原文：怎麼處理見下面的「怎麼處理標『注意』的題」。
         "\u600e\u9ebc\u8655\u7406\u898b\u4e0b\u9762\u7684\u300c\u600e\u9ebc\u8655\u7406\u6a19\u300e\u6ce8\u610f\u300f\u7684\u984c\u300d\u3002", weak_text, lr)
}

kitsui_simple_p <- function(p) if (p < 0.001) "< .001" else sub("^0", "", sprintf("%.3f", p))
kitsui_simple_p_text <- function(p) if (p < 0.001) "< .001" else paste("=", kitsui_simple_p(p))

# 計分時排除了哪些題（沒有排除時是空的）
kitsui_simple_exclude_text <- function(res) {
  if (length(res$exclude) == 0) return(character())
  # 原文：計算能力值時不用 %s（題目參數仍然是全部的題一次校準的）。
  c(sprintf("\u8a08\u7b97\u80fd\u529b\u503c\u6642\u4e0d\u7528 %s\uff08\u984c\u76ee\u53c3\u6578\u4ecd\u7136\u662f\u5168\u90e8\u7684\u984c\u4e00\u6b21\u6821\u6e96\u7684\uff09\u3002",
            # 原文：、
            paste(res$exclude, collapse = "\u3001")),
    if (res$n_unscored > 0) {
      # 原文：%s 列拿掉這些題之後沒有題目可以算，沒有能力值。
      sprintf("%s \u5217\u62ff\u6389\u9019\u4e9b\u984c\u4e4b\u5f8c\u6c92\u6709\u984c\u76ee\u53ef\u4ee5\u7b97\uff0c\u6c92\u6709\u80fd\u529b\u503c\u3002", kitDesign::kit_num(res$n_unscored))
    })
}

# 分開估計了哪些題（沒有時是空的）
kitsui_simple_split_text <- function(prep) {
  if (length(prep$split) == 0) return(character())
  # 原文：%s 在 %s 的作答當成另一題（%s）分開估計，不再用來把這些波次接到其他波次。
  sprintf("%s \u5728 %s \u7684\u4f5c\u7b54\u7576\u6210\u53e6\u4e00\u984c\uff08%s\uff09\u5206\u958b\u4f30\u8a08\uff0c\u4e0d\u518d\u7528\u4f86\u628a\u9019\u4e9b\u6ce2\u6b21\u63a5\u5230\u5176\u4ed6\u6ce2\u6b21\u3002",
          # 原文：、
          names(prep$split), purrr::map_chr(prep$split, \(w) paste(w, collapse = "\u3001")),
          purrr::imap_chr(prep$split, \(w, item) kitsui_simple_split_name(item, w)))
}

# 文獻：畫面上「判斷依據與文獻」與方法描述共用（都已用 OpenAlex 核對）
KITSUI_SIMPLE_REFS <- c(
  andersen = paste0("Andersen, E. B. (1973). A goodness of fit test for the Rasch model. ",
                    # 原文：Psychometrika, 38, 123–140. https://doi.org/10.1007/BF02291180
                    "Psychometrika, 38, 123\u2013140. https://doi.org/10.1007/BF02291180"),
  bechger = paste0("Bechger, T. M., & Maris, G. (2015). A statistical test for differential ",
                   # 原文：item pair functioning. Psychometrika, 80, 317–340. 
                   "item pair functioning. Psychometrika, 80, 317\u2013340. ",
                   "https://doi.org/10.1007/s11336-014-9408-y"),
  holland = paste0("Holland, P. W., & Thayer, D. T. (1986). Differential item functioning and ",
                   # 原文：the Mantel–Haenszel procedure (ETS Research Report RR-86-31). 
                   "the Mantel\u2013Haenszel procedure (ETS Research Report RR-86-31). ",
                   "https://doi.org/10.1002/j.2330-8516.1986.tb00186.x"),
  kolen = paste0("Kolen, M. J., & Brennan, R. L. (2014). Test equating, scaling, and linking: ",
                 "Methods and practices (3rd ed.). Springer. ",
                 "https://doi.org/10.1007/978-1-4939-0317-7"),
  masters = paste0("Masters, G. N. (1982). A Rasch model for partial credit scoring. ",
                   # 原文：Psychometrika, 47, 149–174. https://doi.org/10.1007/BF02296272
                   "Psychometrika, 47, 149\u2013174. https://doi.org/10.1007/BF02296272"),
  warm = paste0("Warm, T. A. (1989). Weighted likelihood estimation of ability in item ",
                # 原文：response theory. Psychometrika, 54, 427–450. https://doi.org/10.1007/BF02294627
                "response theory. Psychometrika, 54, 427\u2013450. https://doi.org/10.1007/BF02294627"),
  wright = paste0("Wright, B. D., & Linacre, J. M. (1994). Reasonable mean-square fit values. ",
                  "Rasch Measurement Transactions, 8(3), 370."),
  zwick = paste0("Zwick, R. (2012). A review of ETS differential item functioning assessment ",
                 "procedures: Flagging rules, minimum sample size requirements, and criterion ",
                 "refinement (ETS Research Report RR-12-08). ",
                 "https://doi.org/10.1002/j.2333-8504.2012.tb02290.x")
)

#' 判斷依據：每一個做法、標準與文獻（畫面上的收合區塊）
#' @return tibble：step（哪一步）、rule（怎麼做、標準）、refs（文獻的鍵）
#' @noRd
kitsui_simple_basis <- function() {
  tibble::tribble(
    ~step, ~rule, ~refs,
    # 原文：模式
    "\u6a21\u5f0f",
    # 原文：部分計分模式（partial credit model），0、1、2… 分的題都可以用；只有 0/1 的題就是 Rasch 模式。
    "\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\uff08partial credit model\uff09\uff0c0\u30011\u30012\u2026 \u5206\u7684\u984c\u90fd\u53ef\u4ee5\u7528\uff1b\u53ea\u6709 0/1 \u7684\u984c\u5c31\u662f Rasch \u6a21\u5f0f\u3002",
    "masters",
    # 原文：一次校準全部的題
    "\u4e00\u6b21\u6821\u6e96\u5168\u90e8\u7684\u984c",
    # 原文：各波次的作答疊在一起，一次估計全部題目的參數；某一波沒有施測的題留空白（設計造成的缺失）。
    paste0("\u5404\u6ce2\u6b21\u7684\u4f5c\u7b54\u758a\u5728\u4e00\u8d77\uff0c\u4e00\u6b21\u4f30\u8a08\u5168\u90e8\u984c\u76ee\u7684\u53c3\u6578\uff1b\u67d0\u4e00\u6ce2\u6c92\u6709\u65bd\u6e2c\u7684\u984c\u7559\u7a7a\u767d\uff08\u8a2d\u8a08\u9020\u6210\u7684\u7f3a\u5931\uff09\u3002",
           # 原文：共同題把各波次放在同一把尺上（共同題設計、同時校準）。題目參數用條件最大概似法（CML）估計。
           "\u5171\u540c\u984c\u628a\u5404\u6ce2\u6b21\u653e\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\uff08\u5171\u540c\u984c\u8a2d\u8a08\u3001\u540c\u6642\u6821\u6e96\uff09\u3002\u984c\u76ee\u53c3\u6578\u7528\u689d\u4ef6\u6700\u5927\u6982\u4f3c\u6cd5\uff08CML\uff09\u4f30\u8a08\u3002"),
    "kolen",
    # 原文：題目適配
    "\u984c\u76ee\u9069\u914d",
    # 原文：infit 與 outfit 均方在 0.6–1.4 之間算適配；超出時表格的 flag 欄標出來。
    "infit \u8207 outfit \u5747\u65b9\u5728 0.6\u20131.4 \u4e4b\u9593\u7b97\u9069\u914d\uff1b\u8d85\u51fa\u6642\u8868\u683c\u7684 flag \u6b04\u6a19\u51fa\u4f86\u3002",
    "wright",
    # 原文：共同題跨波穩定性
    "\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027",
    # 原文：每一對波次比較每一題每個步驟的參數差異。差異 ≥ 0.43 logit 而且 |z| ≥ 1.96（.05 顯著）
    paste0("\u6bcf\u4e00\u5c0d\u6ce2\u6b21\u6bd4\u8f03\u6bcf\u4e00\u984c\u6bcf\u500b\u6b65\u9a5f\u7684\u53c3\u6578\u5dee\u7570\u3002\u5dee\u7570 \u2265 0.43 logit \u800c\u4e14 |z| \u2265 1.96\uff08.05 \u986f\u8457\uff09",
           # 原文：時標「注意」，否則「通過」。0.43 logit 是 ETS 的 A 級界線（1.0 個 delta 單位）換成 logit：
           "\u6642\u6a19\u300c\u6ce8\u610f\u300d\uff0c\u5426\u5247\u300c\u901a\u904e\u300d\u30020.43 logit \u662f ETS \u7684 A \u7d1a\u754c\u7dda\uff081.0 \u500b delta \u55ae\u4f4d\uff09\u63db\u6210 logit\uff1a",
           # 原文：delta = −2.35 × ln(勝算比)，1.0 ÷ 2.35 = 0.43。整體 LR 檢定只當參考：
           "delta = \u22122.35 \u00d7 ln(\u52dd\u7b97\u6bd4)\uff0c1.0 \u00f7 2.35 = 0.43\u3002\u6574\u9ad4 LR \u6aa2\u5b9a\u53ea\u7576\u53c3\u8003\uff1a",
           # 原文：樣本大時很小的差異也會顯著。差異大但不顯著時仍是「通過」，表示資料不足以判斷。
           "\u6a23\u672c\u5927\u6642\u5f88\u5c0f\u7684\u5dee\u7570\u4e5f\u6703\u986f\u8457\u3002\u5dee\u7570\u5927\u4f46\u4e0d\u986f\u8457\u6642\u4ecd\u662f\u300c\u901a\u904e\u300d\uff0c\u8868\u793a\u8cc7\u6599\u4e0d\u8db3\u4ee5\u5224\u65b7\u3002"),
    "zwick,holland,andersen",
    # 原文：不穩定的共同題怎麼處理
    "\u4e0d\u7a69\u5b9a\u7684\u5171\u540c\u984c\u600e\u9ebc\u8655\u7406",
    # 原文：建議「分開估計」：這題在變了的波次當成另一題，不再用來把那些波次接在一起，
    paste0("\u5efa\u8b70\u300c\u5206\u958b\u4f30\u8a08\u300d\uff1a\u9019\u984c\u5728\u8b8a\u4e86\u7684\u6ce2\u6b21\u7576\u6210\u53e6\u4e00\u984c\uff0c\u4e0d\u518d\u7528\u4f86\u628a\u90a3\u4e9b\u6ce2\u6b21\u63a5\u5728\u4e00\u8d77\uff0c",
           # 原文：但那些作答仍然算進能力值（把不穩定的共同題移出共同題組）。
           "\u4f46\u90a3\u4e9b\u4f5c\u7b54\u4ecd\u7136\u7b97\u9032\u80fd\u529b\u503c\uff08\u628a\u4e0d\u7a69\u5b9a\u7684\u5171\u540c\u984c\u79fb\u51fa\u5171\u540c\u984c\u7d44\uff09\u3002",
           # 原文：「計分時排除」只把這題從個人分數拿掉，這題仍然用來接尺，所以不能修正接尺的偏差。
           "\u300c\u8a08\u5206\u6642\u6392\u9664\u300d\u53ea\u628a\u9019\u984c\u5f9e\u500b\u4eba\u5206\u6578\u62ff\u6389\uff0c\u9019\u984c\u4ecd\u7136\u7528\u4f86\u63a5\u5c3a\uff0c\u6240\u4ee5\u4e0d\u80fd\u4fee\u6b63\u63a5\u5c3a\u7684\u504f\u5dee\u3002"),
    "kolen",
    # 原文：限制
    "\u9650\u5236",
    # 原文：ETS 的規則原本是給 0/1 題的 Mantel–Haenszel 方法用的；這裡把同一個大小標準套用在部分計分
    paste0("ETS \u7684\u898f\u5247\u539f\u672c\u662f\u7d66 0/1 \u984c\u7684 Mantel\u2013Haenszel \u65b9\u6cd5\u7528\u7684\uff1b\u9019\u88e1\u628a\u540c\u4e00\u500b\u5927\u5c0f\u6a19\u6e96\u5957\u7528\u5728\u90e8\u5206\u8a08\u5206",
           # 原文：模式每個步驟、每一對波次的差異上，是換算後的借用。比較的次數多時，也比較容易偶然標出一題。
           "\u6a21\u5f0f\u6bcf\u500b\u6b65\u9a5f\u3001\u6bcf\u4e00\u5c0d\u6ce2\u6b21\u7684\u5dee\u7570\u4e0a\uff0c\u662f\u63db\u7b97\u5f8c\u7684\u501f\u7528\u3002\u6bd4\u8f03\u7684\u6b21\u6578\u591a\u6642\uff0c\u4e5f\u6bd4\u8f03\u5bb9\u6613\u5076\u7136\u6a19\u51fa\u4e00\u984c\u3002",
           # 原文：差異是相對的：一題真的變了，其他共同題也可能跟著被標出來。
           "\u5dee\u7570\u662f\u76f8\u5c0d\u7684\uff1a\u4e00\u984c\u771f\u7684\u8b8a\u4e86\uff0c\u5176\u4ed6\u5171\u540c\u984c\u4e5f\u53ef\u80fd\u8ddf\u8457\u88ab\u6a19\u51fa\u4f86\u3002",
           # 原文：先處理差異最大的那一題，再算一次，看其他題是否就通過。
           "\u5148\u8655\u7406\u5dee\u7570\u6700\u5927\u7684\u90a3\u4e00\u984c\uff0c\u518d\u7b97\u4e00\u6b21\uff0c\u770b\u5176\u4ed6\u984c\u662f\u5426\u5c31\u901a\u904e\u3002"),
    "zwick,bechger",
    # 原文：能力值
    "\u80fd\u529b\u503c",
    # 原文：用校準好的題目參數，估計每一列（一個人的一次施測）的能力值（WLE，加權最大概似估計）。
    paste0("\u7528\u6821\u6e96\u597d\u7684\u984c\u76ee\u53c3\u6578\uff0c\u4f30\u8a08\u6bcf\u4e00\u5217\uff08\u4e00\u500b\u4eba\u7684\u4e00\u6b21\u65bd\u6e2c\uff09\u7684\u80fd\u529b\u503c\uff08WLE\uff0c\u52a0\u6b0a\u6700\u5927\u6982\u4f3c\u4f30\u8a08\uff09\u3002",
           # 原文：各波次做的題不一樣也在同一把尺上，可以直接用在成長模式。
           "\u5404\u6ce2\u6b21\u505a\u7684\u984c\u4e0d\u4e00\u6a23\u4e5f\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\uff0c\u53ef\u4ee5\u76f4\u63a5\u7528\u5728\u6210\u9577\u6a21\u5f0f\u3002"),
    "warm"
  )
}

#' 名詞小辭典（畫面上的收合區塊）
#' @noRd
kitsui_simple_glossary <- function() {
  tibble::tribble(
    ~term, ~meaning,
    "logit",
    # 原文：能力值和題目難度共用的單位。能力值比題目難度高 1 logit，表示得到較高分的勝算大約是 2.7 倍
    paste0("\u80fd\u529b\u503c\u548c\u984c\u76ee\u96e3\u5ea6\u5171\u7528\u7684\u55ae\u4f4d\u3002\u80fd\u529b\u503c\u6bd4\u984c\u76ee\u96e3\u5ea6\u9ad8 1 logit\uff0c\u8868\u793a\u5f97\u5230\u8f03\u9ad8\u5206\u7684\u52dd\u7b97\u5927\u7d04\u662f 2.7 \u500d",
           # 原文：（e¹）。0 沒有特別意思，只是這把尺的原點；看的是差距。
           "\uff08e\u00b9\uff09\u30020 \u6c92\u6709\u7279\u5225\u610f\u601d\uff0c\u53ea\u662f\u9019\u628a\u5c3a\u7684\u539f\u9ede\uff1b\u770b\u7684\u662f\u5dee\u8ddd\u3002"),
    # 原文：步驟（item_score）
    "\u6b65\u9a5f\uff08item_score\uff09",
    # 原文：一題從 k−1 分到 k 分算一個步驟。0、1、2 分的題有兩個步驟，每個步驟各有一個難度。
    "\u4e00\u984c\u5f9e k\u22121 \u5206\u5230 k \u5206\u7b97\u4e00\u500b\u6b65\u9a5f\u30020\u30011\u30012 \u5206\u7684\u984c\u6709\u5169\u500b\u6b65\u9a5f\uff0c\u6bcf\u500b\u6b65\u9a5f\u5404\u6709\u4e00\u500b\u96e3\u5ea6\u3002",
    # 原文：difficulty（難度）
    "difficulty\uff08\u96e3\u5ea6\uff09",
    # 原文：一個步驟的難度：能力值等於它時，得 k 分和得 k−1 分的機會一樣。
    "\u4e00\u500b\u6b65\u9a5f\u7684\u96e3\u5ea6\uff1a\u80fd\u529b\u503c\u7b49\u65bc\u5b83\u6642\uff0c\u5f97 k \u5206\u548c\u5f97 k\u22121 \u5206\u7684\u6a5f\u6703\u4e00\u6a23\u3002",
    "threshold",
    # 原文：能力值到這裡時，一半的人可以得到 k 分以上。比 difficulty 好解釋。
    "\u80fd\u529b\u503c\u5230\u9019\u88e1\u6642\uff0c\u4e00\u534a\u7684\u4eba\u53ef\u4ee5\u5f97\u5230 k \u5206\u4ee5\u4e0a\u3002\u6bd4 difficulty \u597d\u89e3\u91cb\u3002",
    # 原文：能力值（ability、WLE）
    "\u80fd\u529b\u503c\uff08ability\u3001WLE\uff09",
    # 原文：每個人每一次施測在這把尺上的位置。WLE 是一種估計方法，滿分或零分的人也有有限的值，
    paste0("\u6bcf\u500b\u4eba\u6bcf\u4e00\u6b21\u65bd\u6e2c\u5728\u9019\u628a\u5c3a\u4e0a\u7684\u4f4d\u7f6e\u3002WLE \u662f\u4e00\u7a2e\u4f30\u8a08\u65b9\u6cd5\uff0c\u6eff\u5206\u6216\u96f6\u5206\u7684\u4eba\u4e5f\u6709\u6709\u9650\u7684\u503c\uff0c",
           # 原文：但標準誤（ability_se）比較大。
           "\u4f46\u6a19\u6e96\u8aa4\uff08ability_se\uff09\u6bd4\u8f03\u5927\u3002"),
    "CML",
    # 原文：條件最大概似法：估計題目參數的方法，不用假設能力的分布。
    "\u689d\u4ef6\u6700\u5927\u6982\u4f3c\u6cd5\uff1a\u4f30\u8a08\u984c\u76ee\u53c3\u6578\u7684\u65b9\u6cd5\uff0c\u4e0d\u7528\u5047\u8a2d\u80fd\u529b\u7684\u5206\u5e03\u3002",
    # 原文：infit、outfit
    "infit\u3001outfit",
    # 原文：題目和模式合不合，期望值是 1。大於 1.4：作答比模式預期的亂（題意不清楚、測到別的東西）；
    paste0("\u984c\u76ee\u548c\u6a21\u5f0f\u5408\u4e0d\u5408\uff0c\u671f\u671b\u503c\u662f 1\u3002\u5927\u65bc 1.4\uff1a\u4f5c\u7b54\u6bd4\u6a21\u5f0f\u9810\u671f\u7684\u4e82\uff08\u984c\u610f\u4e0d\u6e05\u695a\u3001\u6e2c\u5230\u5225\u7684\u6771\u897f\uff09\uff1b",
           # 原文：小於 0.6：作答比預期的整齊（和別的題太像）。
           "\u5c0f\u65bc 0.6\uff1a\u4f5c\u7b54\u6bd4\u9810\u671f\u7684\u6574\u9f4a\uff08\u548c\u5225\u7684\u984c\u592a\u50cf\uff09\u3002"),
    # 原文：n（適配表）
    "n\uff08\u9069\u914d\u8868\uff09",
    # 原文：用來算適配的列數：滿分和零分的列不提供資訊，所以不算進去。
    "\u7528\u4f86\u7b97\u9069\u914d\u7684\u5217\u6578\uff1a\u6eff\u5206\u548c\u96f6\u5206\u7684\u5217\u4e0d\u63d0\u4f9b\u8cc7\u8a0a\uff0c\u6240\u4ee5\u4e0d\u7b97\u9032\u53bb\u3002",
    # 原文：pvalue（適配表）
    "pvalue\uff08\u9069\u914d\u8868\uff09",
    # 原文：這題的平均得分 ÷ 滿分，越大越容易。
    "\u9019\u984c\u7684\u5e73\u5747\u5f97\u5206 \u00f7 \u6eff\u5206\uff0c\u8d8a\u5927\u8d8a\u5bb9\u6613\u3002",
    "rir",
    # 原文：這題和其他題總分的相關（item–rest），太低（例如 < .2）表示這題和其他題測的可能不一樣。
    "\u9019\u984c\u548c\u5176\u4ed6\u984c\u7e3d\u5206\u7684\u76f8\u95dc\uff08item\u2013rest\uff09\uff0c\u592a\u4f4e\uff08\u4f8b\u5982 < .2\uff09\u8868\u793a\u9019\u984c\u548c\u5176\u4ed6\u984c\u6e2c\u7684\u53ef\u80fd\u4e0d\u4e00\u6a23\u3002",
    # 原文：共同題
    "\u5171\u540c\u984c",
    # 原文：每個波次都有的題。共同題把各波次接在同一把尺上，建議至少 3 題。
    "\u6bcf\u500b\u6ce2\u6b21\u90fd\u6709\u7684\u984c\u3002\u5171\u540c\u984c\u628a\u5404\u6ce2\u6b21\u63a5\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\uff0c\u5efa\u8b70\u81f3\u5c11 3 \u984c\u3002"
  )
}

# 各波次作答哪些題（同一組題的波次放一起）；分開估計的題用新的題號（例如 emo3_G4）
kitsui_simple_design_groups <- function(prep) {
  base <- colnames(prep$X)
  sets <- purrr::map_chr(prep$waves, \(w) {
    rows <- prep$persons$wave == w
    paste(unique(base[colSums(!is.na(prep$X[rows, , drop = FALSE])) > 0]), collapse = ", ")
  })
  tibble::tibble(wave = prep$waves, items = sets) |>
    dplyr::summarise(waves = list(.data$wave), .by = "items") |>
    dplyr::mutate(n_items = lengths(strsplit(.data$items, ", ", fixed = TRUE)))
}

#' 可以貼進論文的方法描述（中文與英文）
#' @noRd
kitsui_simple_method <- function(res) {
  prep <- res$prep
  n_rows <- nrow(prep$X)
  n_people <- length(unique(prep$persons$id))
  st <- res$stability
  ver <- as.character(utils::packageVersion("kits"))
  ver_ui <- kitsui_version()
  groups <- kitsui_simple_design_groups(prep)
  misfit <- res$fit$item_id[res$fit$flag != "ok"]
  has_split <- length(prep$split) > 0
  # 原文：、
  zh_list <- \(x) paste(x, collapse = "\u3001")
  en_list <- \(x) paste(x, collapse = ", ")

  design_zh <- if (prep$has_wave && length(prep$waves) > 1) paste0(
    # 原文：%s 作答 %s（%d 題）
    paste(sprintf("%s \u4f5c\u7b54 %s\uff08%d \u984c\uff09", purrr::map_chr(groups$waves, zh_list),
                  # 原文：、 | ，
                  gsub(", ", "\u3001", groups$items), groups$n_items), collapse = "\uff0c"),
    # 原文：；共同題 %d 題（%s）。
    sprintf("\uff1b\u5171\u540c\u984c %d \u984c\uff08%s\uff09\u3002", length(prep$common), zh_list(prep$common))
  ) else ""
  design_en <- if (prep$has_wave && length(prep$waves) > 1) {
    given <- paste(sprintf("in %s, %s (%d items) were given", purrr::map_chr(groups$waves, en_list),
                           groups$items, groups$n_items), collapse = "; ")
    paste0(" ", toupper(substr(given, 1, 1)), substring(given, 2),
           sprintf("; %d items were common to all waves (%s).", length(prep$common),
                   en_list(prep$common)))
  } else ""
  data_zh <- paste0(
    # 原文：代表遺漏的代碼（%s）視為缺失。
    if (prep$n_coded > 0) sprintf("\u4ee3\u8868\u907a\u6f0f\u7684\u4ee3\u78bc\uff08%s\uff09\u8996\u70ba\u7f3a\u5931\u3002", zh_list(prep$codes)),
    # 原文：計算時各題分數減 %d，使最低分為 0。
    if (prep$shift > 0) sprintf("\u8a08\u7b97\u6642\u5404\u984c\u5206\u6578\u6e1b %d\uff0c\u4f7f\u6700\u4f4e\u5206\u70ba 0\u3002", prep$shift),
    # 原文：%s 因分數類別有缺口（%s）未納入分析。
    if (nrow(prep$dropped) > 0) sprintf("%s \u56e0\u5206\u6578\u985e\u5225\u6709\u7f3a\u53e3\uff08%s\uff09\u672a\u7d0d\u5165\u5206\u6790\u3002",
                                        zh_list(prep$dropped$item_id),
                                        # 原文：；
                                        paste(prep$dropped$reason, collapse = "\uff1b"))
  )
  data_en <- paste0(
    if (prep$n_coded > 0) sprintf(" Missing-value codes (%s) were treated as missing.",
                                  en_list(prep$codes)),
    if (prep$shift > 0) sprintf(" All scores were lowered by %d so that the lowest score was 0.",
                                prep$shift),
    if (nrow(prep$dropped) > 0) sprintf(paste0(
      " %s %s left out because a score category was not observed."
    ), en_list(prep$dropped$item_id), if (nrow(prep$dropped) == 1) "was" else "were")
  )
  # 原文：所有題目均在此範圍內。
  fit_zh <- if (length(misfit) == 0) "\u6240\u6709\u984c\u76ee\u5747\u5728\u6b64\u7bc4\u570d\u5167\u3002" else
    # 原文：%s 超出此範圍。
    sprintf("%s \u8d85\u51fa\u6b64\u7bc4\u570d\u3002", zh_list(misfit))
  fit_en <- if (length(misfit) == 0) " All items were within this range." else
    sprintf(" %s fell outside this range.", en_list(misfit))
  split_zh <- if (has_split) paste0(purrr::imap_chr(prep$split, \(w, item) sprintf(
    # 原文：%s 在 %s 與其他波次之間的差異達不穩定標準，因此其在 %s 的作答視為另一題（%s）分開估計，不作為該波次的共同題（Kolen & Brennan, 2014）。
    "%s \u5728 %s \u8207\u5176\u4ed6\u6ce2\u6b21\u4e4b\u9593\u7684\u5dee\u7570\u9054\u4e0d\u7a69\u5b9a\u6a19\u6e96\uff0c\u56e0\u6b64\u5176\u5728 %s \u7684\u4f5c\u7b54\u8996\u70ba\u53e6\u4e00\u984c\uff08%s\uff09\u5206\u958b\u4f30\u8a08\uff0c\u4e0d\u4f5c\u70ba\u8a72\u6ce2\u6b21\u7684\u5171\u540c\u984c\uff08Kolen & Brennan, 2014\uff09\u3002",
    item, zh_list(w), zh_list(w), kitsui_simple_split_name(item, w)
  )), collapse = "")
  split_en <- if (has_split) paste0(purrr::imap_chr(prep$split, \(w, item) sprintf(paste0(
    " %s was unstable between %s and the other waves, so its responses in %s were treated as ",
    "a separate item (%s) and not used as a common item there (Kolen & Brennan, 2014)."
  ), item, en_list(w), en_list(w), kitsui_simple_split_name(item, w))), collapse = "")
  stab_zh <- if (is.null(st)) "" else paste0(
    # 原文：共同題在各波次之間的穩定性以兩兩波次的步驟參數差異檢視，差異達 0.43 logit 且達 .05 
    "\u5171\u540c\u984c\u5728\u5404\u6ce2\u6b21\u4e4b\u9593\u7684\u7a69\u5b9a\u6027\u4ee5\u5169\u5169\u6ce2\u6b21\u7684\u6b65\u9a5f\u53c3\u6578\u5dee\u7570\u6aa2\u8996\uff0c\u5dee\u7570\u9054 0.43 logit \u4e14\u9054 .05 ",
    # 原文：顯著者視為不穩定（相當於 ETS 的 A 級界線；Zwick, 2012）。
    "\u986f\u8457\u8005\u8996\u70ba\u4e0d\u7a69\u5b9a\uff08\u76f8\u7576\u65bc ETS \u7684 A \u7d1a\u754c\u7dda\uff1bZwick, 2012\uff09\u3002", split_zh,
    # 原文：分開估計後， | 整體 Andersen (1973) 概似比檢定
    if (has_split) "\u5206\u958b\u4f30\u8a08\u5f8c\uff0c", "\u6574\u9ad4 Andersen (1973) \u6982\u4f3c\u6bd4\u6aa2\u5b9a",
    # 原文：為 LR = %.2f，df = %d，p %s；
    sprintf("\u70ba LR = %.2f\uff0cdf = %d\uff0cp %s\uff1b", st$lr$LR, st$lr$df, kitsui_simple_p_text(st$lr$p)),
    # 原文：所有共同題均未達不穩定標準。
    if (length(st$flagged) == 0) "\u6240\u6709\u5171\u540c\u984c\u5747\u672a\u9054\u4e0d\u7a69\u5b9a\u6a19\u6e96\u3002" else
      # 原文：%s 達不穩定標準。
      sprintf("%s \u9054\u4e0d\u7a69\u5b9a\u6a19\u6e96\u3002", zh_list(st$flagged))
  )
  stab_en <- if (is.null(st)) "" else paste0(
    " The stability of the common items across waves was examined with the differences of the ",
    "step parameters between every two waves; a difference of at least 0.43 logits that was ",
    "significant at .05 was taken as unstable (the ETS category A boundary; Zwick, 2012).",
    split_en, if (has_split) " After this," else "",
    sprintf(" Andersen's (1973) likelihood-ratio test gave LR = %.2f, df = %d, p %s; ",
            st$lr$LR, st$lr$df, kitsui_simple_p_text(st$lr$p)),
    if (length(st$flagged) == 0) "no common item met the instability criterion." else
      sprintf("%s met the instability criterion.", en_list(st$flagged))
  )
  # 原文：%d 個波次（%s）
  wave_zh <- if (prep$has_wave) sprintf("%d \u500b\u6ce2\u6b21\uff08%s\uff09", length(prep$waves),
                                        # 原文：一次施測
                                        zh_list(prep$waves)) else "\u4e00\u6b21\u65bd\u6e2c"
  wave_en <- if (prep$has_wave) sprintf("%d waves (%s)", length(prep$waves),
                                        en_list(prep$waves)) else "one occasion"
  zh <- paste0(
    # 原文：本研究以部分計分模式（Masters, 1982）同時校準 %d 題在 %s 的作答（%s 人，共 %s 列）。
    sprintf("\u672c\u7814\u7a76\u4ee5\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\uff08Masters, 1982\uff09\u540c\u6642\u6821\u6e96 %d \u984c\u5728 %s \u7684\u4f5c\u7b54\uff08%s \u4eba\uff0c\u5171 %s \u5217\uff09\u3002",
            ncol(prep$X), wave_zh,
            kitDesign::kit_num(n_people), kitDesign::kit_num(n_rows)),
    design_zh,
    # 原文：未施測的題目視為設計造成的缺失，以共同題將各波次置於同一量尺（Kolen & Brennan, 2014）。
    "\u672a\u65bd\u6e2c\u7684\u984c\u76ee\u8996\u70ba\u8a2d\u8a08\u9020\u6210\u7684\u7f3a\u5931\uff0c\u4ee5\u5171\u540c\u984c\u5c07\u5404\u6ce2\u6b21\u7f6e\u65bc\u540c\u4e00\u91cf\u5c3a\uff08Kolen & Brennan, 2014\uff09\u3002",
    data_zh,
    # 原文：題目參數以條件最大概似法估計，能力值以加權最大概似法估計（Warm, 1989），
    "\u984c\u76ee\u53c3\u6578\u4ee5\u689d\u4ef6\u6700\u5927\u6982\u4f3c\u6cd5\u4f30\u8a08\uff0c\u80fd\u529b\u503c\u4ee5\u52a0\u6b0a\u6700\u5927\u6982\u4f3c\u6cd5\u4f30\u8a08\uff08Warm, 1989\uff09\uff0c",
    # 原文：使用 R 套件 kits %s（kitsUI %s 簡易模式）。
    sprintf("\u4f7f\u7528 R \u5957\u4ef6 kits %s\uff08kitsUI %s \u7c21\u6613\u6a21\u5f0f\uff09\u3002", ver, ver_ui),
    # 原文：題目適配以 infit 與 outfit 均方檢視，0.6–1.4 視為適配（Wright & Linacre, 1994）；
    "\u984c\u76ee\u9069\u914d\u4ee5 infit \u8207 outfit \u5747\u65b9\u6aa2\u8996\uff0c0.6\u20131.4 \u8996\u70ba\u9069\u914d\uff08Wright & Linacre, 1994\uff09\uff1b", fit_zh,
    stab_zh,
    # 原文：計算能力值時不使用 %s，題目參數仍為全部題目同時校準的結果。
    if (length(res$exclude) > 0) sprintf("\u8a08\u7b97\u80fd\u529b\u503c\u6642\u4e0d\u4f7f\u7528 %s\uff0c\u984c\u76ee\u53c3\u6578\u4ecd\u70ba\u5168\u90e8\u984c\u76ee\u540c\u6642\u6821\u6e96\u7684\u7d50\u679c\u3002",
                                         zh_list(res$exclude))
  )
  en <- paste0(
    sprintf("The responses to %d items over %s (%s persons; %s rows) were calibrated ",
            ncol(prep$X), wave_en,
            kitDesign::kit_num(n_people), kitDesign::kit_num(n_rows)),
    "concurrently with the partial credit model (Masters, 1982).", design_en,
    " Items not administered in a wave were treated as missing by design, and the common items ",
    "placed all waves on one scale (Kolen & Brennan, 2014).", data_en,
    " Item parameters were estimated by conditional maximum likelihood and abilities by ",
    sprintf("weighted likelihood (Warm, 1989), with the R package kits %s (kitsUI %s, ", ver, ver_ui),
    "simple mode). Item fit was examined with infit and outfit mean squares, with 0.6 to 1.4 ",
    "taken as acceptable (Wright & Linacre, 1994).", fit_en, stab_en,
    if (length(res$exclude) > 0) sprintf(paste0(
      " %s %s not used to compute the abilities; the item parameters remain those of ",
      "the joint calibration of all items."
    ), en_list(res$exclude), if (length(res$exclude) == 1) "was" else "were")
  )
  keys <- c("masters", "kolen", "warm", "wright", if (!is.null(st)) c("andersen", "zwick"))
  list(zh = zh, en = en, refs = unname(KITSUI_SIMPLE_REFS[sort(keys)]))
}

# 原來的題號（分開估計的新題算回原來那一題）
kitsui_simple_base_items <- function(prep) {
  base <- colnames(prep$X)
  for (item in names(prep$split)) {
    base[base == kitsui_simple_split_name(item, prep$split[[item]])] <- item
  }
  base
}

# 共同題（分開估計前的）：每個波次都有作答的原來題號
kitsui_simple_common_base <- function(prep) {
  if (!prep$has_wave || length(prep$waves) < 2) return(character())
  base <- kitsui_simple_base_items(prep)
  answered <- purrr::map(prep$waves, \(w) {
    rows <- prep$persons$wave == w
    unique(base[colSums(!is.na(prep$X[rows, , drop = FALSE])) > 0])
  })
  Reduce(intersect, answered)
}

# 程式裡的欄名：不是合法的 R 名稱時加上 `…`
kitsui_code_name <- function(x) ifelse(make.names(x) == x, x, paste0("`", x, "`"))

#' 重現結果的 R 程式（tidyverse、每行最多 70 欄）
#' @param file 資料檔名；NULL 時是示範資料（下載的 emo_demo.csv）
#' @param encoding 讀 CSV 時的編碼（"BIG5" 時加上 locale）
#' @param res kitsui_simple_run() 或換過計分題目的結果（prep、exclude、patterns）
#' @noRd
kitsui_simple_code <- function(res, file = NULL, id, wave = "", encoding = NULL) {
  prep <- res$prep
  file <- file %||% "emo_demo.csv"
  has_wave <- isTRUE(prep$has_wave)
  nm <- kitsui_code_name
  row <- if (has_wave) sprintf('paste(%s, %s, sep = "_")', nm(id), nm(wave)) else nm(id)
  read <- if (grepl("\\.z?sav$", file, ignore.case = TRUE)) {
    sprintf("data <- haven::read_sav(%s) |>", kitsui_r(file))
  } else if (identical(encoding, "BIG5")) {
    c(sprintf("data <- readr::read_csv(%s,", kitsui_r(file)),
      '                        locale = readr::locale(encoding = "CP950")) |>')
  } else {
    sprintf("data <- readr::read_csv(%s) |>", kitsui_r(file))
  }
  items <- setdiff(kitsui_simple_base_items(prep), character())
  items <- unique(items)
  exclude <- res$exclude %||% character()
  combos <- strsplit(res$patterns$items %||% character(), ", ", fixed = TRUE)
  combo_lines <- purrr::map_chr(combos, \(ids) paste0("  ", kitsui_r(ids)))
  split_lines <- purrr::imap(prep$split, \(w, item) {
    new <- kitsui_simple_split_name(item, w)
    # 原文：# %s 在 %s 當成另一題（%s） | 、
    c(sprintf("# %s \u5728 %s \u7576\u6210\u53e6\u4e00\u984c\uff08%s\uff09", item, paste(w, collapse = "\u3001"), new),
      sprintf("in_w <- waves %%in%% %s", kitsui_r(w)),
      sprintf("X <- cbind(X, ifelse(in_w, X[, %s], NA))", kitsui_r(item)),
      sprintf("colnames(X)[ncol(X)] <- %s", kitsui_r(new)),
      sprintf("X[in_w, %s] <- NA", kitsui_r(item)))
  }) |>
    unlist(use.names = FALSE)
  c(
    "library(kits)",
    "library(dplyr)",
    "library(purrr)",
    read,
    sprintf("  mutate(row = %s)", row),
    # 原文：# 作答矩陣：一列是一個人的一次施測，一欄是一題
    "# \u4f5c\u7b54\u77e9\u9663\uff1a\u4e00\u5217\u662f\u4e00\u500b\u4eba\u7684\u4e00\u6b21\u65bd\u6e2c\uff0c\u4e00\u6b04\u662f\u4e00\u984c",
    "X <- data |>",
    "  tibble::column_to_rownames(\"row\") |>",
    "  select(", kitsui_code_pack(nm(items)), "  ) |>",
    "  as.matrix()",
    if (nrow(prep$dropped) > 0) {
      # 原文：# 不放進來的題（分數類別有問題）：%s | 、
      sprintf("# \u4e0d\u653e\u9032\u4f86\u7684\u984c\uff08\u5206\u6578\u985e\u5225\u6709\u554f\u984c\uff09\uff1a%s", paste(prep$dropped$item_id, collapse = "\u3001"))
    },
    # 原文：# 遺漏值代碼當成空白
    if (prep$n_coded > 0) c("# \u907a\u6f0f\u503c\u4ee3\u78bc\u7576\u6210\u7a7a\u767d", sprintf("X[X %%in%% %s] <- NA", kitsui_r(prep$codes))),
    # 原文：# 最低分變成 0
    if (prep$shift > 0) c("# \u6700\u4f4e\u5206\u8b8a\u6210 0", sprintf("X <- X - %d", prep$shift)),
    # 原文：# 一題都沒有作答的列不放進來
    "# \u4e00\u984c\u90fd\u6c92\u6709\u4f5c\u7b54\u7684\u5217\u4e0d\u653e\u9032\u4f86",
    "keep <- rowSums(!is.na(X)) > 0",
    "X <- X[keep, , drop = FALSE]",
    if (has_wave) sprintf("waves <- data[[%s]][keep]", kitsui_r(wave)),
    split_lines,
    # 原文：# 1 題目：一次校準全部的題
    "# 1 \u984c\u76ee\uff1a\u4e00\u6b21\u6821\u6e96\u5168\u90e8\u7684\u984c",
    "item <- kits_item(X)",
    "coef(item)",
    # 原文：# 題目適配：infit、outfit 在 0.6–1.4 之間
    "# \u984c\u76ee\u9069\u914d\uff1ainfit\u3001outfit \u5728 0.6\u20131.4 \u4e4b\u9593",
    "kits_itemfit(X, item)",
    if (has_wave && length(prep$waves) > 1) c(
      # 原文：# 共同題跨波穩定性：差異 >= 0.43 logit 而且 |z| >= 1.96
      "# \u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff1a\u5dee\u7570 >= 0.43 logit \u800c\u4e14 |z| >= 1.96",
      "dif <- kits_dif(X, group = waves, item = item)",
      "attr(dif, \"diff\") |>",
      "  filter(abs(diff) >= 0.43, abs(z) >= 1.96)"
    ),
    if (length(exclude) > 0) c(
      # 原文：# 2 每一列（一人一波）的能力值（WLE）：計分不用這些題，題目參數不變
      "# 2 \u6bcf\u4e00\u5217\uff08\u4e00\u4eba\u4e00\u6ce2\uff09\u7684\u80fd\u529b\u503c\uff08WLE\uff09\uff1a\u8a08\u5206\u4e0d\u7528\u9019\u4e9b\u984c\uff0c\u984c\u76ee\u53c3\u6578\u4e0d\u8b8a",
      sprintf("X_score <- X[, !colnames(X) %%in%% %s, drop = FALSE]", kitsui_r(exclude)),
      "X_score <- X_score[rowSums(!is.na(X_score)) > 0, , drop = FALSE]",
      "scores <- kits_subj(X_score, item)"
    ) else c(
      # 原文：# 2 每一列（一人一波）的能力值（WLE）
      "# 2 \u6bcf\u4e00\u5217\uff08\u4e00\u4eba\u4e00\u6ce2\uff09\u7684\u80fd\u529b\u503c\uff08WLE\uff09",
      "scores <- kits_subj(X, item)"
    ),
    "scores",
    # 原文：# Wright map：能力值（左）和題目的步驟（右）在同一把尺上
    "# Wright map\uff1a\u80fd\u529b\u503c\uff08\u5de6\uff09\u548c\u984c\u76ee\u7684\u6b65\u9a5f\uff08\u53f3\uff09\u5728\u540c\u4e00\u628a\u5c3a\u4e0a",
    "plot(item, type = \"wright\", scores = scores)",
    if (has_wave) c(
      # 原文：# 每人一列（寬格式，給 SEM）：ability_t1、ability_t2…
      "# \u6bcf\u4eba\u4e00\u5217\uff08\u5bec\u683c\u5f0f\uff0c\u7d66 SEM\uff09\uff1aability_t1\u3001ability_t2\u2026",
      "visits <- tibble::tibble(",
      sprintf("  visit_id = rownames(X), id = data[[%s]][keep],", kitsui_r(id)),
      sprintf("  time = match(waves, %s)", kitsui_r(prep$waves)),
      ")",
      "scores_wide <- scores |>",
      "  left_join(visits, by = \"visit_id\") |>",
      "  arrange(time) |>",
      "  select(id, time, ability = theta, ability_se = se) |>",
      "  tidyr::pivot_wider(",
      "    names_from = time, values_from = c(ability, ability_se),",
      "    names_glue = \"{.value}_t{time}\"",
      "  )",
      "scores_wide",
      # 原文：# 各波次能力值的中位數（線段是 P25 到 P75）
      "# \u5404\u6ce2\u6b21\u80fd\u529b\u503c\u7684\u4e2d\u4f4d\u6578\uff08\u7dda\u6bb5\u662f P25 \u5230 P75\uff09",
      "scores |>",
      "  left_join(visits, by = \"visit_id\") |>",
      "  transmute(theta, wave_m = time) |>",
      "  kits_vertical() |>",
      "  plot(type = \"median\")"
    ),
    # 原文：# 分數對照表：每一種作答組合，原始分數 -> 能力值
    "# \u5206\u6578\u5c0d\u7167\u8868\uff1a\u6bcf\u4e00\u7a2e\u4f5c\u7b54\u7d44\u5408\uff0c\u539f\u59cb\u5206\u6578 -> \u80fd\u529b\u503c",
    "combos <- list(", paste0(combo_lines, c(rep(",", length(combo_lines) - 1), "")), ")",
    "pars <- coef(item)",
    "combos |>",
    "  map(\\(ids) kits_subj_table(filter(pars, item_id %in% ids)))"
  ) |>
    paste(collapse = "\n")
}

#' 接成長模式的例子：lavaan 的潛在成長模式（下載的 scores.csv）
#' @param n_waves 波次的數目（時間的係數是 0、1、2…）
#' @noRd
kitsui_simple_growth_code <- function(n_waves = 4) {
  t <- paste0("ability_t", seq_len(n_waves))
  load <- \(w) kitsui_code_pack(paste0(w, "*", t), indent = "    ", sep = " +")
  paste(c(
    "library(lavaan)",
    # 原文：# scores.csv：一個人一列，每個波次一欄（ability_t1、ability_t2…）
    "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u6ce2\u6b21\u4e00\u6b04\uff08ability_t1\u3001ability_t2\u2026\uff09",
    "scores <- readr::read_csv(\"scores.csv\")",
    # 原文：# 潛在成長模式：i 是第一波的平均，s 是每一波的平均成長
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff1ai \u662f\u7b2c\u4e00\u6ce2\u7684\u5e73\u5747\uff0cs \u662f\u6bcf\u4e00\u6ce2\u7684\u5e73\u5747\u6210\u9577",
    "model <- \"",
    "  i =~", load(rep(1, n_waves)),
    "  s =~", load(seq_len(n_waves) - 1),
    "\"",
    # 原文：# 有人某一波沒來：用全訊息最大概似（FIML）
    "# \u6709\u4eba\u67d0\u4e00\u6ce2\u6c92\u4f86\uff1a\u7528\u5168\u8a0a\u606f\u6700\u5927\u6982\u4f3c\uff08FIML\uff09",
    "fit <- growth(model, data = scores, missing = \"fiml\")",
    "summary(fit, fit.measures = TRUE, standardized = TRUE)"
  ), collapse = "\n")
}

# 好幾個名字排成幾行（每行最多 70 欄，縮排 4 格），最後一個不加逗號
kitsui_code_pack <- function(x, width = 70, indent = "    ", sep = ",") {
  parts <- paste0(x, c(rep(sep, length(x) - 1), ""))
  lines <- character()
  now <- indent
  for (p in parts) {
    if (now != indent && nchar(now, type = "width") + 1 + nchar(p, type = "width") > width) {
      lines <- c(lines, now)
      now <- indent
    }
    now <- if (now == indent) paste0(now, p) else paste(now, p)
  }
  c(lines, now)
}
