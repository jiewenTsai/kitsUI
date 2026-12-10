# 簡易模式：寬格式的作答（一列一個人的一次施測、一欄一題）-> 一次校準全部的題、適配、
# 共同題跨波的穩定性、每一列的能力值、分數對照表。沒有固定檔、回合、連結。
# 給完全不懂心理計量的人用：選項少、每個判斷都有文獻（KITSUI_SIMPLE_REFS）。

# 共同題跨波穩定性：以 0.64 logit（1.5 delta / 2.35）且 |z| >= 1.96（.05 顯著）標「注意」並作為純化標準；
# 圖上另畫 0.43 logit（1.0 delta / 2.35）參考線（Holland & Thayer, 1986; Zwick, 2012）
KITSUI_SIMPLE_DIF_REF <- 0.43
KITSUI_SIMPLE_DIF_SIZE <- 0.64
KITSUI_SIMPLE_DIF_Z <- 1.96

#' 簡易模式的示範資料：情緒表達四個波次（G1–G4）
#'
#' 400 個孩子，每一波長 0.6 logit。emo1–emo3 是共同題；emo4、emo5 只在 G1–G3；
#' emo6 只在 G4。每題 0、1、2 分。emo3 在 G4 故意變難 1.6 logit（跨波不穩定的例子）。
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
  # emo3 在 G4 變難 1.6 logit
  g4 <- long$wave == 4
  X[g4, "emo3"] <- kits::kits_sim(theta[g4], list(emo3 = c(1.1, 2.1)), seed = 101)[, "emo3"]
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
  # 波次欄：不同的值不多（時間戳記這種每列都不一樣的欄不算），名字照優先順序找
  few <- cols[purrr::map_lgl(df, \(x) length(unique(stats::na.omit(x))) <= 30)]
  # 原文：戳記|timestamp
  cand <- setdiff(few, c(id, cols[grepl("\u6233\u8a18|timestamp", cols, ignore.case = TRUE)]))
  wave <- NA_character_
  # 原文：^wave$|wave|波次|梯次 | ^grade$|grade|年級 | ^(time|occasion|t)$|時間點
  for (pattern in c("^wave$|wave|\u6ce2\u6b21|\u68af\u6b21", "^grade$|grade|\u5e74\u7d1a", "^(time|occasion|t)$|\u6642\u9593\u9ede")) {
    if (is.na(wave)) wave <- pick(pattern, cand)
  }
  if (is.na(wave)) wave <- ""
  # 不是題目的欄：總分、性別、年齡這類
  # 原文：總分|合計|平均|total|sum|mean|性別|sex|gender|年齡|age|月齡
  not_item <- grepl("\u7e3d\u5206|\u5408\u8a08|\u5e73\u5747|total|sum|mean|\u6027\u5225|sex|gender|\u5e74\u9f61|age|\u6708\u9f61", cols,
                    ignore.case = TRUE)
  rest <- setdiff(cols[!not_item], c(id, wave))
  # 題目：整數、不是負數，而且（扣掉 SPSS 標成遺漏的代碼）只有 2–11 種分數；月、日、時間、編碼過的開放題不算
  miss <- kitsui_sav_missing_codes(df)
  items <- rest[purrr::map_lgl(df[rest], \(x) kitsui_simple_is_score(x) && {
    v <- unique(suppressWarnings(as.numeric(unclass(x))))
    length(setdiff(v[!is.na(v)], miss)) %in% 2:11
  })]
  # 欄太多（例如整份問卷的 SPSS 檔）時不先勾，請使用者自己勾量表的題
  many <- length(items) > 60
  list(id = id, wave = wave, items = if (many) character() else items, many = many)
}

#' SPSS 檔的值標籤裡標成遺漏（遺漏值、拒答、不知道、不適用、跳答…）的數字（90 以上或負的）
#' @noRd
kitsui_sav_missing_codes <- function(df) {
  # 原文：遺漏|拒答|拒絕|不知道|不清楚|不適用|跳答|未填|無效|missing|refus|don.?t know|not applicable
  pat <- "\u907a\u6f0f|\u62d2\u7b54|\u62d2\u7d55|\u4e0d\u77e5\u9053|\u4e0d\u6e05\u695a|\u4e0d\u9069\u7528|\u8df3\u7b54|\u672a\u586b|\u7121\u6548|missing|refus|don.?t know|not applicable"
  codes <- unlist(purrr::map(df, \(x) {
    lab <- attr(x, "labels", exact = TRUE)
    if (is.null(lab) || !is.numeric(lab)) return(NULL)
    unname(lab[grepl(pat, names(lab), ignore.case = TRUE)])
  }), use.names = FALSE)
  # 只算 90 以上或負的代碼：「不知道」這類標籤在有的題是正常的選項（例如 1 = 不知道）
  codes <- codes[codes >= 90 | codes < 0]
  sort(unique(codes))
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

# 看起來像遺漏碼的分數：最大的值是 7、8、9、77、88、99… 而且比其他分數大 3 以上，
# 或比其他分數大很多（大 10 以上、是其他最大分數的 3 倍以上，例如 1–7 分的題出現 95）
KITSUI_SIMPLE_SUSPECT <- c(7, 8, 9, 77, 88, 97, 98, 99, 777, 888, 999)
kitsui_simple_suspect <- function(v) {
  u <- sort(unique(v[!is.na(v)]))
  if (length(u) < 2) return(NULL)
  top <- u[length(u)]
  rest <- u[-length(u)]
  far <- top - max(rest) >= 10 && top >= 3 * max(rest)
  if (!(top %in% KITSUI_SIMPLE_SUSPECT || far) || top - max(rest) < 3) return(NULL)
  list(code = top, n = sum(v == top, na.rm = TRUE), min = min(rest), max = max(rest))
}

# 欄名像人的資料、不像題目（勾成題目時提醒）。kits 的人的欄（KEEP_PERSON_COLS）也在裡面：
# 設計圖的 kits_resp() 不收這些名字的題
KITSUI_SIMPLE_PERSON_COLS <- c("visit_id", "subj_id", "wave_m", "age_m", "sex", "cohort", "gender", "age")

# 一題裡比其他分數大很多的值（最大的跳躍：大 10 以上、是下面的值的 3 倍以上），例如 1–5 分的題裡的
# 8888、9999。沒有時 numeric(0)
kitsui_simple_big_values <- function(v) {
  u <- sort(unique(v[!is.na(v)]))
  if (length(u) < 2) return(numeric())
  jump <- which(u[-1] - u[-length(u)] >= 10 & u[-1] >= 3 * pmax(u[-length(u)], 1))
  if (length(jump) == 0) numeric() else u[(min(jump) + 1):length(u)]
}

# 能計算的題目少於 2 題時紅框的字：大得不像分數的值（像遺漏值代碼）先說；否則列出每一題的原因
kitsui_simple_too_few <- function(raw, reasons) {
  big <- sort(unique(unlist(lapply(raw, kitsui_simple_big_values))))
  if (length(big) > 0) {
    # 原文：能計算的題目少於 2 題：題目裡有 %s，比其他分數大很多，應該是代表遺漏的代碼。
    return(sprintf(paste0("\u80fd\u8a08\u7b97\u7684\u984c\u76ee\u5c11\u65bc 2 \u984c\uff1a\u984c\u76ee\u88e1\u6709 %s\uff0c\u6bd4\u5176\u4ed6\u5206\u6578\u5927\u5f88\u591a\uff0c\u61c9\u8a72\u662f\u4ee3\u8868\u907a\u6f0f\u7684\u4ee3\u78bc\u3002",
                          # 原文：請在「遺漏值代碼」填 %s（會當成空白）。
                          "\u8acb\u5728\u300c\u907a\u6f0f\u503c\u4ee3\u78bc\u300d\u586b %s\uff08\u6703\u7576\u6210\u7a7a\u767d\uff09\u3002"),
                   # 原文：、
                   paste(big, collapse = "\u3001"), paste(big, collapse = ", ")))
  }
  # 原文：能計算的題目少於 2 題： | ；
  paste0("\u80fd\u8a08\u7b97\u7684\u984c\u76ee\u5c11\u65bc 2 \u984c\uff1a", paste(reasons, collapse = "\uff1b"), "\u3002")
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
  person <- items[tolower(items) %in% KITSUI_SIMPLE_PERSON_COLS]
  if (length(person) > 0) {
    # 原文：「%s」的欄名像是人的資料（性別、年齡、世代、編號），不像題目。不是題目的話請取消勾選。 | 」「
    warnings <- c(warnings, sprintf("\u300c%s\u300d\u7684\u6b04\u540d\u50cf\u662f\u4eba\u7684\u8cc7\u6599\uff08\u6027\u5225\u3001\u5e74\u9f61\u3001\u4e16\u4ee3\u3001\u7de8\u865f\uff09\uff0c\u4e0d\u50cf\u984c\u76ee\u3002\u4e0d\u662f\u984c\u76ee\u7684\u8a71\u8acb\u53d6\u6d88\u52fe\u9078\u3002",
                                    paste(person, collapse = "\u300d\u300c")))
  }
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
  # Fewer than 2 items left: say why in the red box (the reasons are not shown below it),
  # before rows that only became empty because their items were dropped are counted
  if (ncol(X) < 2) {
    return(list(problems = kitsui_simple_too_few(raw[dropped$item_id], dropped$reason),
                warnings = character(), notes = notes))
  }
  # 某一波的最高分比其他波次高很多（例如 1–5 分的題在 W5 出現 7 分）：可能那一波換了題目或量尺
  if (has_wave) warnings <- c(warnings, kitsui_simple_range_warnings(X, waves, shift))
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
  prep <- list(X = X, persons = persons, items = colnames(X), dropped = dropped, shift = shift,
               codes = codes, n_coded = n_coded, has_wave = has_wave,
               waves = intersect(order, persons$wave), split = list(),
               problems = character(), notes = notes)
  prep$common <- kitsui_simple_common(prep)
  prep$warn_data <- warnings
  prep$warnings <- c(warnings, kitsui_simple_design_warnings(prep))
  prep$problems <- kitsui_simple_cost_problem(kitsui_simple_cost(X))
  if (!kitsui_simple_connected(prep)) {
    # 原文：各波次之間沒有共同的題，接不到同一把尺上（每一波至少要和另一波有一題
    prep$problems <- c(prep$problems, paste0("\u5404\u6ce2\u6b21\u4e4b\u9593\u6c92\u6709\u5171\u540c\u7684\u984c\uff0c\u63a5\u4e0d\u5230\u540c\u4e00\u628a\u5c3a\u4e0a\uff08\u6bcf\u4e00\u6ce2\u81f3\u5c11\u8981\u548c\u53e6\u4e00\u6ce2\u6709\u4e00\u984c",
                            # 原文：一樣）。請確認題目欄有沒有勾對，或各波次的題目欄名是否一致。
                            "\u4e00\u6a23\uff09\u3002\u8acb\u78ba\u8a8d\u984c\u76ee\u6b04\u6709\u6c92\u6709\u52fe\u5c0d\uff0c\u6216\u5404\u6ce2\u6b21\u7684\u984c\u76ee\u6b04\u540d\u662f\u5426\u4e00\u81f4\u3002"))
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
                            # 原文：它和其他分數之間的分數都沒有人得，這一題沒辦法計算，請先檢查這一題的計分。
                            "\u5b83\u548c\u5176\u4ed6\u5206\u6578\u4e4b\u9593\u7684\u5206\u6578\u90fd\u6c92\u6709\u4eba\u5f97\uff0c\u9019\u4e00\u984c\u6c92\u8fa6\u6cd5\u8a08\u7b97\uff0c\u8acb\u5148\u6aa2\u67e5\u9019\u4e00\u984c\u7684\u8a08\u5206\u3002"), item, kitDesign::kit_num(s$n), s$code,
                     s$min, s$max, s$code))
    }
    NULL
  }) |>
    purrr::compact() |>
    unlist(use.names = FALSE)
}

# 每一題各波次的最高分：某一波比其他波次的最高分高 2 分以上時提醒（說明用原始分數）
kitsui_simple_range_warnings <- function(X, waves, shift) {
  out <- purrr::map(colnames(X), \(item) {
    top <- tapply(X[, item], waves, \(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE))
    top <- top[!is.na(top)]
    if (length(top) < 2) return(NULL)
    hi <- names(top)[which.max(top)]
    other <- max(top[names(top) != hi])
    if (top[[hi]] - other < 2) return(NULL)
    # 原文：「%s」在 %s 的最高分是 %s，其他波次最高 %s：可能這一波換了題目或量尺。確認是同一題再算；不是同一題時，把這一波的欄改成另一個題名。
    sprintf("\u300c%s\u300d\u5728 %s \u7684\u6700\u9ad8\u5206\u662f %s\uff0c\u5176\u4ed6\u6ce2\u6b21\u6700\u9ad8 %s\uff1a\u53ef\u80fd\u9019\u4e00\u6ce2\u63db\u4e86\u984c\u76ee\u6216\u91cf\u5c3a\u3002\u78ba\u8a8d\u662f\u540c\u4e00\u984c\u518d\u7b97\uff1b\u4e0d\u662f\u540c\u4e00\u984c\u6642\uff0c\u628a\u9019\u4e00\u6ce2\u7684\u6b04\u6539\u6210\u53e6\u4e00\u500b\u984c\u540d\u3002",
            item, hi, top[[hi]] + shift, other + shift)
  })
  unlist(purrr::compact(out), use.names = FALSE)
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
      # 原文：%s 沒有人得最低分 %s 分%s。如果這一題是從 %s 分開始計分（其他題從 %s 分開始），
      sprintf(paste0("%s \u6c92\u6709\u4eba\u5f97\u6700\u4f4e\u5206 %s \u5206%s\u3002\u5982\u679c\u9019\u4e00\u984c\u662f\u5f9e %s \u5206\u958b\u59cb\u8a08\u5206\uff08\u5176\u4ed6\u984c\u5f9e %s \u5206\u958b\u59cb\uff09\uff0c",
                     # 原文：請先把這一題的分數都減 %s 再上傳：全部的題要從同一個分數開始
                     "\u8acb\u5148\u628a\u9019\u4e00\u984c\u7684\u5206\u6578\u90fd\u6e1b %s \u518d\u4e0a\u50b3\uff1a\u5168\u90e8\u7684\u984c\u8981\u5f9e\u540c\u4e00\u500b\u5206\u6578\u958b\u59cb"),
              item, shift, seen, min(orig), shift, min(orig) - shift)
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

# How long the calibration takes, and how much memory, before Start. CML computes every item
# pattern (a set of items answered; scattered missing responses make one per person) separately.
# kits keeps one polynomial per pattern, as wide as the longest pattern (W, its top score + 1),
# multiplied by the steps of the pattern's items (S_b, the score categories above 0); the Hessian
# repeats that once per step of all items (S). So the time goes with S x W x sum(S_b) and the
# memory with W x sum(S_b). When every pattern has nearly all items this is patterns x S^3; with
# forms (each person one form of a few items) it is far less. Measured on a 2024 Mac (kits 1.0.1)
# for the whole simple-mode run (calibration, stability across waves, scores); a slower computer
# takes longer. See KITSUI_COST.
# @return list(n_items, n_patterns, n_steps, seconds, gb)
kitsui_simple_cost <- function(X) {
  answered <- unique(!is.na(X))
  top <- suppressWarnings(apply(X, 2, max, na.rm = TRUE))
  top <- pmax(ifelse(is.finite(top), top, 0), 0)
  steps_b <- drop(answered %*% top)               # S_b: steps of each pattern
  width <- max(steps_b) + 1                       # W
  n_steps <- sum(top)                             # S
  list(n_items = ncol(X), n_patterns = nrow(answered), n_steps = n_steps,
       seconds = KITSUI_COST$seconds * n_steps * width * sum(steps_b),
       gb = KITSUI_COST$gb0 + KITSUI_COST$gb * width * sum(steps_b))
}

# Seconds per S x W x sum(S_b), and GB as gb0 + gb x W x sum(S_b) (kitsui_simple_cost()).
# Measured on the 1-5 items of a 3-wave file with 9% missing: 25 items (2201 patterns) took 84 s
# for the whole run, and the calibration 4.1 GB at most; 35 items (3679 patterns) 6.3 GB. A design
# with forms (93 items of 0-2, 10 forms of 30 items, 2% scattered missing, 659 patterns) calibrates
# in 5 s. Above `warn` seconds the check says how long it takes; above `stop_seconds` or `stop_gb`
# it stops
KITSUI_COST <- list(seconds = 4.4e-8, gb0 = 3.2, gb = 4.9e-8, warn = 60, stop_seconds = 20 * 60, stop_gb = 8)

# 估計時間的說法：「約 3 分鐘」「約 2 小時」
kitsui_duration <- function(seconds) {
  # 原文：約 %s 分鐘 | 約 %s 小時
  if (seconds < 90 * 60) sprintf("\u7d04 %s \u5206\u9418", max(1, round(seconds / 60))) else
    sprintf("\u7d04 %s \u5c0f\u6642", kitDesign::kit_num(round(seconds / 3600)))
}

# 估計太久或太佔記憶體時停下來的說明（給 kitsui_simple_prepare() 的 problems）；可以算時是 character()
kitsui_simple_cost_problem <- function(cost) {
  if (cost$seconds <= KITSUI_COST$stop_seconds && cost$gb <= KITSUI_COST$stop_gb) return(character())
  sprintf(paste0(
    # 原文：這份資料一次算不完：%s 題、%s 種作答組合（每個人缺的題不一樣，每一種要各算一次），
    "\u9019\u4efd\u8cc7\u6599\u4e00\u6b21\u7b97\u4e0d\u5b8c\uff1a%s \u984c\u3001%s \u7a2e\u4f5c\u7b54\u7d44\u5408\uff08\u6bcf\u500b\u4eba\u7f3a\u7684\u984c\u4e0d\u4e00\u6a23\uff0c\u6bcf\u4e00\u7a2e\u8981\u5404\u7b97\u4e00\u6b21\uff09\uff0c",
    # 原文：估計要%s、%s GB 記憶體以上，電腦可能會當掉。
    "\u4f30\u8a08\u8981%s\u3001%s GB \u8a18\u61b6\u9ad4\u4ee5\u4e0a\uff0c\u96fb\u8166\u53ef\u80fd\u6703\u7576\u6389\u3002",
    # 原文：請把題目分成幾個量尺，一次勾一個量尺的題分開算；同一個量尺的題才放在一起。
    "\u8acb\u628a\u984c\u76ee\u5206\u6210\u5e7e\u500b\u91cf\u5c3a\uff0c\u4e00\u6b21\u52fe\u4e00\u500b\u91cf\u5c3a\u7684\u984c\u5206\u958b\u7b97\uff1b\u540c\u4e00\u500b\u91cf\u5c3a\u7684\u984c\u624d\u653e\u5728\u4e00\u8d77\u3002"),
    cost$n_items, kitDesign::kit_num(cost$n_patterns), kitsui_duration(cost$seconds), max(1, round(cost$gb)))
}

# 估計要一分鐘以上時的提醒（給 kitsui_simple_design_warnings()）
kitsui_simple_cost_warning <- function(cost) {
  if (cost$seconds <= KITSUI_COST$warn || length(kitsui_simple_cost_problem(cost)) > 0) return(character())
  sprintf(paste0(
    # 原文：這份資料要算比較久（估計%s，電腦比較慢時更久）：%s 題、%s 種作答組合
    "\u9019\u4efd\u8cc7\u6599\u8981\u7b97\u6bd4\u8f03\u4e45\uff08\u4f30\u8a08%s\uff0c\u96fb\u8166\u6bd4\u8f03\u6162\u6642\u66f4\u4e45\uff09\uff1a%s \u984c\u3001%s \u7a2e\u4f5c\u7b54\u7d44\u5408",
    # 原文：（每個人缺的題不一樣，每一種要各算一次）。按「開始計算」之後請等它算完。
    "\uff08\u6bcf\u500b\u4eba\u7f3a\u7684\u984c\u4e0d\u4e00\u6a23\uff0c\u6bcf\u4e00\u7a2e\u8981\u5404\u7b97\u4e00\u6b21\uff09\u3002\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\u4e4b\u5f8c\u8acb\u7b49\u5b83\u7b97\u5b8c\u3002"),
    kitsui_duration(cost$seconds), cost$n_items, kitDesign::kit_num(cost$n_patterns))
}

# 作答設計要注意的事：波次欄像不像波次、共同題夠不夠、題目是不是很少，和要算多久
kitsui_simple_design_warnings <- function(prep) {
  w <- kitsui_simple_cost_warning(kitsui_simple_cost(prep$X))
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

#' 不穩定的共同題分開估計（預設全放寬：各波獨立估計並自動重歸 0 起點）
#'
#' 例如 emo3 跨波不穩定：把 emo3 拆成 emo3_G1、emo3_G2、emo3_G3、emo3_G4（原 emo3 移除），
#' 若某波次沒有人得 0 分則自動平移至 0 起點，避免 CML 因缺 0 分中斷。
#' 若僅傳入部分波次（例如 list(emo3 = "G4")），仍支援單獨拆出該波次以維持相容性。
#' @param split 題名向量（全放寬）或具名 list：題 -> "all" 或要分開的波次
#' @noRd
kitsui_simple_split <- function(prep, split) {
  if (is.character(split) && length(split) > 0) {
    split <- stats::setNames(rep(list("all"), length(split)), split)
  }
  split <- split[lengths(split) > 0 & names(split) %in% colnames(prep$X)]
  if (length(split) == 0) return(prep)
  X <- prep$X
  split_out <- list()
  split_meta <- list()
  new_cols_all <- character()
  kept_orig_all <- character()
  for (item in names(split)) {
    obs_waves <- prep$waves[purrr::map_lgl(prep$waves, \(w) {
      any(!is.na(X[prep$persons$wave == w, item]))
    })]
    req <- split[[item]]
    is_all <- identical(req, "all") || (length(obs_waves) > 0 && all(obs_waves %in% req))
    if (is_all) {
      kept_waves <- character()
      cols <- character()
      shifted_waves <- character()
      dropped_waves <- character()
      for (w in obs_waves) {
        rows <- prep$persons$wave == w
        vals <- X[rows, item]
        u <- sort(unique(vals[!is.na(vals)]))
        if (length(u) < 2) {
          dropped_waves <- c(dropped_waves, w)
          next
        }
        mn <- min(u)
        if (mn > 0) {
          vals <- vals - mn
          shifted_waves <- c(shifted_waves, w)
        }
        col_nm <- kitsui_simple_split_name(item, w)
        col_vec <- rep(NA_integer_, nrow(X))
        col_vec[rows] <- as.integer(vals)
        X <- cbind(X, matrix(col_vec, ncol = 1, dimnames = list(NULL, col_nm)))
        kept_waves <- c(kept_waves, w)
        cols <- c(cols, col_nm)
      }
      if (length(kept_waves) == 0) {
        # 原文：分開估計之後，%s 在每個波次都只有單一分數，不能分開。
        kitDesign::kit_abort(sprintf("\u5206\u958b\u4f30\u8a08\u4e4b\u5f8c\uff0c%s \u5728\u6bcf\u500b\u6ce2\u6b21\u90fd\u53ea\u6709\u55ae\u4e00\u5206\u6578\uff0c\u4e0d\u80fd\u5206\u958b\u3002", item))
      }
      X <- X[, colnames(X) != item, drop = FALSE]
      split_out[[item]] <- kept_waves
      split_meta[[item]] <- list(mode = "all", waves = kept_waves, cols = cols,
                                 shifted_waves = shifted_waves, dropped_waves = dropped_waves)
      new_cols_all <- c(new_cols_all, cols)
    } else {
      req <- intersect(prep$waves, req)
      rows <- prep$persons$wave %in% req
      vals_new <- X[rows, item]
      u_new <- sort(unique(vals_new[!is.na(vals_new)]))
      mn_new <- if (length(u_new) > 0) min(u_new) else 0L
      if (mn_new > 0) vals_new <- vals_new - mn_new
      new <- kitsui_simple_split_name(item, req)
      col_vec <- rep(NA_integer_, nrow(X))
      col_vec[rows] <- as.integer(vals_new)
      X <- cbind(X, matrix(col_vec, ncol = 1, dimnames = list(NULL, new)))
      X[rows, item] <- NA_integer_
      u_rem <- sort(unique(X[!rows, item][!is.na(X[!rows, item])]))
      mn_rem <- if (length(u_rem) > 0) min(u_rem) else 0L
      if (mn_rem > 0) X[!rows, item] <- X[!rows, item] - mn_rem
      split_out[[item]] <- req
      split_meta[[item]] <- list(mode = "subset", waves = req, cols = new,
                                 shifted_waves = if (mn_new > 0) req else character(),
                                 dropped_waves = character())
      new_cols_all <- c(new_cols_all, new)
      kept_orig_all <- c(kept_orig_all, item)
    }
  }
  touched <- c(kept_orig_all, new_cols_all)
  bad <- kitsui_simple_category(X[, touched, drop = FALSE], prep$shift)
  if (nrow(bad) > 0) {
    # 原文：分開估計之後，這些題的分數有問題，不能分開：
    kitDesign::kit_abort("\u5206\u958b\u4f30\u8a08\u4e4b\u5f8c\uff0c\u9019\u4e9b\u984c\u7684\u5206\u6578\u6709\u554f\u984c\uff0c\u4e0d\u80fd\u5206\u958b\uff1a",
                         # 原文：； | 。
                         paste(bad$reason, collapse = "\uff1b"), "\u3002")
  }
  prep$X <- X
  prep$items <- colnames(X)
  prep$split <- split_out
  prep$split_meta <- split_meta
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

kitsui_simple_split_cols <- function(prep, item) {
  meta <- prep$split_meta[[item]]
  if (!is.null(meta) && length(meta$cols) > 0) return(meta$cols)
  kitsui_simple_split_name(item, prep$split[[item]])
}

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

#' 分開估計這一題之後，各波次還接得起來嗎
#' @noRd
kitsui_simple_split_ok <- function(prep, item, waves = "all") {
  if (length(waves) == 0) return(FALSE)
  tryCatch({
    kitsui_simple_split(prep, stats::setNames(list(waves), item))
    TRUE
  }, error = \(e) FALSE)
}

#' 分開估計之後剩下的共同題（接不起來時 character()）
#' @noRd
kitsui_simple_split_common <- function(prep, item, waves = "all") {
  tryCatch({
    kitsui_simple_split(prep, stats::setNames(list(waves), item)) |>
      kitsui_simple_common()
  }, error = \(e) character())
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

#' 建議分開的波次（全放寬：回傳該題有出現的所有波次，各波獨立估計）
#' @noRd
kitsui_simple_split_suggest <- function(st, item) {
  src <- if (!is.null(st$item_pairs)) st$item_pairs else st$steps
  flagged <- src[src$item_id == item & src$flag, c("group_1", "group_2"), drop = FALSE]
  if (nrow(flagged) == 0) return(character())
  all_rows <- src[src$item_id == item, c("group_1", "group_2"), drop = FALSE]
  intersect(st$waves, unique(c(all_rows$group_1, all_rows$group_2)))
}

#' 自動逐步純化（auto iterative purification）：每次放寬漂移最大的一題，
#' 直到剩餘共同題皆穩定收斂，或再放寬會觸及錨題底線為止，並計算前後 WLE 相關作敏感性檢驗
#' @param prep 原始 kitsui_simple_prepare() 結果
#' @param res0 目前（或未分開估計前）的 kitsui_simple_run() 結果；NULL 時先跑一次
#' @param max_iter 最多迭代輪數（預設 20）
#' @param cache 可選快取環境
#' @param on_progress 可選即時進度回呼函式 `function(info)`，於每輪開跑前後即時通知 UI
#' @noRd
kitsui_simple_auto_split <- function(prep, res0 = NULL, max_iter = 20L, cache = NULL,
                                     on_progress = NULL) {
  t0 <- proc.time()[["elapsed"]]
  emit <- function(stage, iter = 0L, max_est = 1L, item_id = NULL,
                   max_abs_diff = NA_real_, n_flagged = NA_integer_,
                   stop_reason = NULL) {
    if (!is.function(on_progress)) return(invisible(NULL))
    on_progress(list(
      stage = stage,
      iter = as.integer(iter),
      max_est = max(1L, as.integer(max_est)),
      item_id = item_id,
      max_abs_diff = max_abs_diff,
      n_flagged = as.integer(n_flagged),
      elapsed = proc.time()[["elapsed"]] - t0,
      stop_reason = stop_reason
    ))
  }
  if (is.null(res0)) res0 <- kitsui_simple_run(prep, cache = cache)
  orig_scores <- res0$scores
  cur_res <- res0
  split_list <- res0$prep$split %||% list()
  history <- list()
  stop_reason <- "converged"
  has_all_common <- length(prep$common) > 0
  n0 <- if (!is.null(cur_res$stability)) length(cur_res$stability$flagged) else 0L
  max_est <- max(1L, min(as.integer(max_iter), n0))
  emit("start", iter = 0L, max_est = max_est, n_flagged = n0)

  for (iter in seq_len(max_iter)) {
    st <- cur_res$stability
    if (is.null(st) || length(st$flagged) == 0) {
      stop_reason <- "converged"
      break
    }
    flagged <- st$flagged
    diffs <- st$items$max_abs_diff[match(flagged, st$items$item_id)]
    ord <- order(diffs, decreasing = TRUE, na.last = TRUE)
    flagged <- flagged[ord]
    diffs <- diffs[ord]

    picked <- NULL
    picked_diff <- NA_real_
    for (k in seq_along(flagged)) {
      cand <- flagged[k]
      try_split <- split_list
      try_split[[cand]] <- "all"
      try_prep <- tryCatch(kitsui_simple_split(prep, try_split), error = \(e) NULL)
      if (is.null(try_prep)) next
      if (has_all_common && length(try_prep$common) < 2L) next
      picked <- cand
      picked_diff <- diffs[k]
      break
    }

    if (is.null(picked)) {
      stop_reason <- "anchor_limit"
      break
    }

    emit("fitting", iter = iter, max_est = max(max_est, iter),
         item_id = picked, max_abs_diff = picked_diff, n_flagged = length(flagged))
    try_split <- split_list
    try_split[[picked]] <- "all"
    next_res <- tryCatch(kitsui_simple_run(prep, split = try_split, cache = NULL), error = \(e) NULL)
    if (is.null(next_res)) {
      stop_reason <- "estimation_limit"
      break
    }
    n_after <- length(next_res$stability$flagged)
    history[[length(history) + 1L]] <- tibble::tibble(
      round = iter,
      item_id = picked,
      max_abs_diff = round(picked_diff, 3),
      n_flagged_after = n_after
    )
    split_list <- try_split
    cur_res <- next_res
    emit("round_done", iter = iter, max_est = max(max_est, iter),
         item_id = picked, max_abs_diff = picked_diff, n_flagged = n_after)
    if (n_after == 0) {
      stop_reason <- "converged"
      break
    }
    if (iter == max_iter) stop_reason <- "max_iter"
  }

  emit("sensitivity", iter = length(history), max_est = max(max_est, length(history)),
       n_flagged = if (!is.null(cur_res$stability)) length(cur_res$stability$flagged) else 0L,
       stop_reason = stop_reason)

  # 敏感性檢驗：計算純化前後各波 WLE 相關
  wave_rs <- purrr::map_dbl(prep$waves, \(w) {
    s0 <- orig_scores[orig_scores$wave == w, c("id", "theta"), drop = FALSE]
    s1 <- cur_res$scores[cur_res$scores$wave == w, c("id", "theta"), drop = FALSE]
    m <- merge(s0, s1, by = "id", suffixes = c("_0", "_1"))
    if (nrow(m) < 3L) return(NA_real_)
    suppressWarnings(stats::cor(m$theta_0, m$theta_1, use = "complete.obs"))
  })
  names(wave_rs) <- prep$waves
  valid_r <- wave_rs[is.finite(wave_rs)]
  cur_res$auto_split <- list(
    stop_reason = stop_reason,
    rounds = length(history),
    history = if (length(history) > 0) dplyr::bind_rows(history) else tibble::tibble(
      round = integer(), item_id = character(), max_abs_diff = numeric(), n_flagged_after = integer()
    ),
    wave_r = wave_rs,
    min_r = if (length(valid_r) > 0) min(valid_r) else NA_real_,
    max_r = if (length(valid_r) > 0) max(valid_r) else NA_real_
  )
  emit("done", iter = length(history), max_est = max(max_est, length(history)),
       n_flagged = if (!is.null(cur_res$stability)) length(cur_res$stability$flagged) else 0L,
       stop_reason = stop_reason)
  cur_res
}

#' 計算：一次校準、適配、共同題跨波穩定性、能力值、分數對照表
#' @param prep kitsui_simple_prepare() 的結果（沒有 problems）
#' @param exclude 計算能力值時不用的題（題目參數仍然是全部的題一次校準的）
#' @param split 不穩定的共同題在哪些波次分開估計（kitsui_simple_split()）
#' @return list(prep（分開估計後的）, item, coef, fit, stability（沒有波次或只有一波時 NULL）,
#'   scores, table, patterns, waves, exclude, n_unscored)
#' @noRd
#' @param cache NULL, or an environment that keeps the per-wave reliability and validity and the score
#'   tables of this run, so a later kitsui_simple_score(cache = ) reuses what is unchanged
kitsui_simple_run <- function(prep, exclude = character(), split = list(), cache = NULL) {
  prep <- kitsui_simple_split(prep, split)
  X <- prep$X
  item <- suppressMessages(kits::kits_item(X, scale = "scale"))
  # kits 1.0：題目適配在 summary(item, data = , type = "fit")（原本的 kits_itemfit()）
  fit <- summary(item, data = X, type = "fit")$fit
  stability <- if (prep$has_wave && length(prep$waves) >= 2) {
    # 波次照使用者的順序（成對的差異寫成「前一波–後一波」，不是照字的排序）
    waves <- factor(prep$persons$wave, levels = prep$waves)
    dif <- suppressMessages(kits::kits_dif(X, group = waves, item = item))
    kitsui_simple_stability(dif, prep$waves)
  }
  res <- list(prep = prep, item = item, coef = as.data.frame(stats::coef(item)),
              fit = as.data.frame(fit), stability = stability)
  c(res, kitsui_simple_score(prep, res, exclude, cache))
}

#' 測驗資訊（每一波一列）：題數、人數、地板、天花板、α、ω、分離信度、估計能力值的信度
#'
#' 地板、天花板是 0 分、滿分（有作答的題都拿最高分）的比例。α 與 ω 用原始分數，只用這一波每一題都有
#' 作答的列（complete cases）；α、ω 都由 kits 算（summary(item, type = "reliability") 的 alpha、omega）：ω 是
#' 單因素模式在共變數矩陣上以最大概似估計的 omega total（原始分數直接加總的信度，題目當連續變項）。
#' 分離信度是 1 − SE 平方的平均 ÷ 能力值的變異數（Wright & Masters, 1982）。估計能力值的信度是 WLE 本身的信度
#' （Bechger et al., 2003；kits 的 summary(item, type = "reliability") 的 bechger）：Var(E[WLE | θ]) ÷ Var(WLE)，在 N(μ, σ²) 上
#' 精確算，μ、σ² 由這一波的資料估（題目參數固定）；error_var = (1 − 估計能力值的信度) × Var(WLE) 是單指標
#' 信度校正（SI）的誤差變異數。
#' @param X 計分用的作答矩陣（列名是 visit_id）
#' @param persons prep$persons（visit_id、wave、time）
#' @param scores kitsui_simple_score() 的 scores（wave、raw、raw_max、theta、se）
#' @param item 題目參數（kits_item）
#' @noRd
#' @param cache NULL, or an environment: a wave with the same rows and items as before is not computed again
kitsui_item_sig <- function(item) {
  cf <- item$coef
  if (is.null(cf) || length(cf) == 0L) return("")
  paste(names(cf), sprintf("%.5f", as.numeric(cf)), collapse = ";")
}

kitsui_simple_reliability <- function(X, persons, scores, item, cache = NULL) {
  wave_of <- persons$wave[match(rownames(X), persons$visit_id)]
  time_of <- persons$time[match(rownames(X), persons$visit_id)]
  waves <- unique(data.frame(wave = wave_of, time = time_of))
  waves <- waves[order(waves$time), , drop = FALSE]
  sep <- \(theta, se) if (length(theta) >= 3 && stats::var(theta) > 0) 1 - mean(se^2) / stats::var(theta) else NA_real_
  item_sig <- kitsui_item_sig(item)
  rows <- purrr::pmap(waves, \(wave, time) {
    Xw <- X[wave_of == wave, , drop = FALSE]
    Xw <- Xw[, colSums(!is.na(Xw)) > 0, drop = FALSE]
    # Include calibrated item parameter signature so re-calibrated/split items never hit stale cache
    kitsui_cache_get(cache, kitsui_cache_key("rel", wave, colnames(Xw), item_sig), \() {
      s <- scores[scores$wave == wave, , drop = FALSE]
      # kits 1.0：WLE 的信度在 summary(item, data = , type = "reliability")（原本的 kits_marginal_rel()）；
      # kits 1.0.2 起也有原始總分的 alpha、omega（每一題都有作答的人，n_complete）
      m <- tryCatch(suppressMessages(summary(item, data = Xw, type = "reliability")$reliability),
                    error = \(e) NULL)
      tibble::tibble(time = time, wave = wave, n_items = ncol(Xw), n = nrow(s),
                     floor = mean(s$raw == 0), ceiling = mean(s$raw == s$raw_max),
                     alpha = if (is.null(m)) NA_real_ else m$alpha, omega = if (is.null(m)) NA_real_ else m$omega,
                     separation = sep(s$theta, s$se),
                     ability_rel = if (is.null(m)) NA_real_ else m$bechger,
                     n_complete = if (is.null(m)) NA_integer_ else as.integer(m$n_complete),
                     latent_mean = if (is.null(m)) NA_real_ else m$mean,
                     latent_sd = if (is.null(m)) NA_real_ else m$sd,
                     var_wle = if (nrow(s) >= 2) stats::var(s$theta) else NA_real_,
                     error_var = if (is.null(m)) NA_real_ else m$error_var)
    })
  })
  dplyr::bind_rows(rows)
}

#' 建構效度（單向度），每一波一列：單因素驗證性因素分析（CFA；題目是次序變項，WLSMV，lavaan）的
#' 適配度，和多分格相關矩陣（psych::polychoric()）的特徵值：第一與第二特徵值的比、第一個成分解釋的
#' 變異比例、平行分析（psych::fa.parallel()，主成分）建議的成分數。
#'
#' 只用這一波有人作答、而且有兩種以上分數的題；題數少於 3 時不算（一個因素至少要 3 題），3 題時
#' 模式剛好識別（df = 0），適配度沒有意義（留空）。估計失敗時那一欄留空，note 寫原因。
#' @param X 計分用的作答矩陣（列名是 visit_id）
#' @param persons prep$persons（visit_id、wave、time）
#' @noRd
#' @param cache NULL, or an environment, as in kitsui_simple_reliability()
kitsui_simple_validity <- function(X, persons, cache = NULL) {
  wave_of <- persons$wave[match(rownames(X), persons$visit_id)]
  time_of <- persons$time[match(rownames(X), persons$visit_id)]
  waves <- unique(data.frame(wave = wave_of, time = time_of))
  waves <- waves[order(waves$time), , drop = FALSE]
  rows <- purrr::pmap(waves, \(wave, time) {
    Xw <- X[wave_of == wave, , drop = FALSE]
    Xw <- Xw[, colSums(!is.na(Xw)) > 0, drop = FALSE]
    kitsui_cache_get(cache, kitsui_cache_key("val", wave, colnames(Xw)), \() {
      Xw <- Xw[, apply(Xw, 2, \(v) length(unique(v[!is.na(v)])) >= 2), drop = FALSE]
      c(list(time = time, wave = wave, n = nrow(Xw), n_items = ncol(Xw)),
        kitsui_cfa_one(Xw), kitsui_eigen_one(Xw))
    })
  })
  dplyr::bind_rows(rows)
}

#' 一波的單因素 CFA（WLSMV）：scaled 的 CFI、TLI、RMSEA（90% 信賴區間）和 SRMR
#' @noRd
kitsui_cfa_one <- function(Xw) {
  empty <- list(df = NA_real_, chisq = NA_real_, cfi = NA_real_, tli = NA_real_, rmsea = NA_real_,
                rmsea_lo = NA_real_, rmsea_hi = NA_real_, srmr = NA_real_, cfa_note = "")
  if (ncol(Xw) < 3) return(utils::modifyList(empty, list(cfa_note = "fewer than 3 items")))
  # WLSMV keeps a matrix with one row and column per threshold and polychoric correlation: about
  # k^4 / 4 numbers for k items. 60 items take 2 minutes and 1.7 GB per wave; 200 items, tens of GB
  if (ncol(Xw) > KITSUI_CFA_MAX_ITEMS) {
    return(utils::modifyList(empty, list(cfa_note = sprintf("more than %d items: CFA not run", KITSUI_CFA_MAX_ITEMS))))
  }
  d <- as.data.frame(Xw)
  names(d) <- paste0("x", seq_len(ncol(d)))   # lavaan 的變數名稱只用英文與數字
  model <- paste("f =~", paste(names(d), collapse = " + "))
  fit <- tryCatch(suppressWarnings(lavaan::cfa(model, data = d, ordered = names(d), estimator = "WLSMV",
                                                missing = "pairwise", std.lv = TRUE)),
                  error = \(e) e)
  if (inherits(fit, "error")) return(utils::modifyList(empty, list(cfa_note = conditionMessage(fit))))
  if (!lavaan::lavInspect(fit, "converged")) return(utils::modifyList(empty, list(cfa_note = "did not converge")))
  fm <- lavaan::fitMeasures(fit, c("df.scaled", "chisq.scaled", "cfi.scaled", "tli.scaled", "rmsea.scaled",
                                   "rmsea.ci.lower.scaled", "rmsea.ci.upper.scaled", "srmr"))
  if (fm[["df.scaled"]] == 0) {
    return(utils::modifyList(empty, list(df = 0, cfa_note = "3 items: just identified, no fit indices")))
  }
  list(df = unname(fm[["df.scaled"]]), chisq = unname(fm[["chisq.scaled"]]), cfi = unname(fm[["cfi.scaled"]]),
       tli = unname(fm[["tli.scaled"]]), rmsea = unname(fm[["rmsea.scaled"]]),
       rmsea_lo = unname(fm[["rmsea.ci.lower.scaled"]]), rmsea_hi = unname(fm[["rmsea.ci.upper.scaled"]]),
       srmr = unname(fm[["srmr"]]), cfa_note = "")
}

#' 一波的多分格相關矩陣：第一與第二特徵值的比、第一個成分解釋的變異比例、平行分析建議的成分數
#' @noRd
kitsui_eigen_one <- function(Xw) {
  empty <- list(eigen_ratio = NA_real_, first_share = NA_real_, n_parallel = NA_integer_)
  if (ncol(Xw) < 3) return(empty)
  rho <- tryCatch(suppressWarnings(suppressMessages(psych::polychoric(as.data.frame(Xw))$rho)),
                  error = \(e) NULL)
  if (is.null(rho)) return(empty)
  ev <- eigen(rho, symmetric = TRUE, only.values = TRUE)$values
  pa <- tryCatch(suppressWarnings(suppressMessages(utils::capture.output(
    out <- psych::fa.parallel(rho, n.obs = nrow(Xw), fa = "pc", plot = FALSE, n.iter = 20)
  ))), error = \(e) NULL)
  list(eigen_ratio = ev[1] / ev[2], first_share = ev[1] / sum(ev),
       n_parallel = if (is.null(pa)) NA_integer_ else as.integer(out$ncomp))
}

# The most items per wave for the one-factor CFA (kitsui_cfa_one()); with more, only the eigenvalues and
# the parallel analysis
KITSUI_CFA_MAX_ITEMS <- 60L

# 單向度的門檻：CFI、TLI 至少 .95，RMSEA 至多 .06，SRMR 至多 .08（Hu & Bentler, 1999）
KITSUI_FIT_CUT <- list(cfi = 0.95, tli = 0.95, rmsea = 0.06, srmr = 0.08)

#' 建構效度要注意的波次，一個問題一句（例如「G2 RMSEA .09」「G3 平行分析建議 2 個成分」）
#' @noRd
kitsui_validity_issues <- function(v) {
  name <- ifelse(nzchar(v$wave), paste0(v$wave, " "), "")
  cut <- KITSUI_FIT_CUT
  # 兩位小數；四捨五入後剛好等於界線時寫三位（例如 RMSEA .061 寫成 .061，不寫成 .06）
  r2 <- \(x, at) sub("^(-?)0\\.", "\\1.", ifelse(round(x, 2) == at, sprintf("%.3f", x), sprintf("%.2f", x)))
  c(sprintf("%sCFI %s", name, r2(v$cfi, cut$cfi))[!is.na(v$cfi) & v$cfi < cut$cfi],
    sprintf("%sTLI %s", name, r2(v$tli, cut$tli))[!is.na(v$tli) & v$tli < cut$tli],
    sprintf("%sRMSEA %s", name, r2(v$rmsea, cut$rmsea))[!is.na(v$rmsea) & v$rmsea > cut$rmsea],
    sprintf("%sSRMR %s", name, r2(v$srmr, cut$srmr))[!is.na(v$srmr) & v$srmr > cut$srmr],
    # 原文：%s平行分析建議 %d 個成分
    sprintf("%s\u5e73\u884c\u5206\u6790\u5efa\u8b70 %d \u500b\u6210\u5206", name, v$n_parallel)[!is.na(v$n_parallel) & v$n_parallel > 1])
}

#' 建構效度的方法段落範本
#' @noRd
kitsui_simple_validity_method <- function(v) {
  # 兩位小數；四捨五入後剛好等於界線（.95、.06、.08）時寫三位，免得 .061 看起來像達到 .06
  at_cut <- \(x) any(abs(round(x, 2) - unlist(KITSUI_FIT_CUT)) < 1e-9) && abs(x - round(x, 2)) > 1e-9
  r2 <- \(x) sub("^(-?)0\\.", "\\1.", sprintf(if (at_cut(x)) "%.3f" else "%.2f", x))
  rng <- \(x, zh = TRUE) {
    x <- x[!is.na(x)]
    # 原文：—
    if (length(x) == 0) return("\u2014")
    if (length(x) == 1 || isTRUE(all.equal(min(x), max(x)))) return(r2(x[1]))
    # 原文：%s 到 %s
    if (zh) sprintf("%s \u5230 %s", r2(min(x)), r2(max(x))) else sprintf("%s to %s", r2(min(x)), r2(max(x)))
  }
  many <- nrow(v) > 1
  # No CFA in any wave (more than KITSUI_CFA_MAX_ITEMS items, or fewer than 4): eigenvalues only
  cfa <- any(!is.na(v$cfi))
  par1 <- all(v$n_parallel %in% c(1L, NA))
  ver <- tryCatch(as.character(utils::packageVersion("psych")), error = \(e) "")
  year <- tryCatch(utils::citation("psych")$year, error = \(e) NULL) %||% format(Sys.Date(), "%Y")
  psych_ref <- sprintf(paste0("Revelle, W. (%s). psych: Procedures for psychological, psychometric, and personality ",
                              "research (R package version %s). Northwestern University. ",
                              "https://CRAN.R-project.org/package=psych"), year, ver)
  list(
    zh = paste0(
      if (cfa) paste0(
      # 原文：建構效度以單因素驗證性因素分析（confirmatory factor analysis, CFA）檢驗單向度：
      "\u5efa\u69cb\u6548\u5ea6\u4ee5\u55ae\u56e0\u7d20\u9a57\u8b49\u6027\u56e0\u7d20\u5206\u6790\uff08confirmatory factor analysis, CFA\uff09\u6aa2\u9a57\u55ae\u5411\u5ea6\uff1a",
      # 原文：題目視為次序變項，以加權最小平方平均數與變異數校正法（WLSMV; Flora & Curran, 2004）估計，
      "\u984c\u76ee\u8996\u70ba\u6b21\u5e8f\u8b8a\u9805\uff0c\u4ee5\u52a0\u6b0a\u6700\u5c0f\u5e73\u65b9\u5e73\u5747\u6578\u8207\u8b8a\u7570\u6578\u6821\u6b63\u6cd5\uff08WLSMV; Flora & Curran, 2004\uff09\u4f30\u8a08\uff0c",
      # 原文：使用 R 套件 lavaan（Rosseel, 2012）。
      "\u4f7f\u7528 R \u5957\u4ef6 lavaan\uff08Rosseel, 2012\uff09\u3002",
      # 原文：%sCFI 是 %s、TLI 是 %s、RMSEA 是 %s、SRMR 是 %s
      sprintf("%sCFI \u662f %s\u3001TLI \u662f %s\u3001RMSEA \u662f %s\u3001SRMR \u662f %s",
              # 原文：各波次的 
              if (many) "\u5404\u6ce2\u6b21\u7684 " else "", rng(v$cfi), rng(v$tli), rng(v$rmsea), rng(v$srmr)),
      # 原文：（良好適配是 CFI、TLI ≥ .95，RMSEA ≤ .06，SRMR ≤ .08; Hu & Bentler, 1999）。
      "\uff08\u826f\u597d\u9069\u914d\u662f CFI\u3001TLI \u2265 .95\uff0cRMSEA \u2264 .06\uff0cSRMR \u2264 .08; Hu & Bentler, 1999\uff09\u3002",
      # 原文：另以 R 套件 psych（Revelle, %s）計算多分格相關矩陣的特徵值，
      sprintf("\u53e6\u4ee5 R \u5957\u4ef6 psych\uff08Revelle, %s\uff09\u8a08\u7b97\u591a\u5206\u683c\u76f8\u95dc\u77e9\u9663\u7684\u7279\u5fb5\u503c\uff0c", year)) else
        # 原文：建構效度以 R 套件 psych（Revelle, %s）計算多分格相關矩陣的特徵值檢驗單向度：
        sprintf("\u5efa\u69cb\u6548\u5ea6\u4ee5 R \u5957\u4ef6 psych\uff08Revelle, %s\uff09\u8a08\u7b97\u591a\u5206\u683c\u76f8\u95dc\u77e9\u9663\u7684\u7279\u5fb5\u503c\u6aa2\u9a57\u55ae\u5411\u5ea6\uff1a", year),
      # 原文：第一與第二特徵值的比%s， | 到 | 在  |  之間
      sprintf("\u7b2c\u4e00\u8207\u7b2c\u4e8c\u7279\u5fb5\u503c\u7684\u6bd4%s\uff0c", if (grepl("\u5230", rng(v$eigen_ratio))) paste0("\u5728 ", rng(v$eigen_ratio), " \u4e4b\u9593") else
        # 原文：是 
        paste0("\u662f ", rng(v$eigen_ratio))),
      # 原文：平行分析（Horn, 1965）%s。 | 建議保留 1 個成分
      sprintf("\u5e73\u884c\u5206\u6790\uff08Horn, 1965\uff09%s\u3002", if (par1) "\u5efa\u8b70\u4fdd\u7559 1 \u500b\u6210\u5206" else
        # 原文：建議的成分數是 %s | 、
        sprintf("\u5efa\u8b70\u7684\u6210\u5206\u6578\u662f %s", paste(unique(stats::na.omit(v$n_parallel)), collapse = "\u3001")))),
    en = paste0(
      if (cfa) paste0(
      "Construct validity was examined by a one-factor confirmatory factor analysis (CFA) for unidimensionality, ",
      "with the items treated as ordinal and estimated by WLSMV (Flora & Curran, 2004) in the R package lavaan ",
      sprintf("(Rosseel, 2012). CFI %s, TLI %s, RMSEA %s and SRMR %s%s ",
              rng(v$cfi, FALSE), rng(v$tli, FALSE), rng(v$rmsea, FALSE), rng(v$srmr, FALSE),
              if (many) " across waves" else ""),
      "(good fit: CFI and TLI at least .95, RMSEA at most .06, SRMR at most .08; Hu & Bentler, 1999). ",
      sprintf("The eigenvalues of the polychoric correlation matrix were computed with the R package psych (Revelle, %s); ", year)) else
        sprintf("Unidimensionality was examined with the eigenvalues of the polychoric correlation matrix, computed with the R package psych (Revelle, %s); ", year),
      sprintf("the ratio of the first to the second eigenvalue %s %s, and parallel analysis (Horn, 1965) ",
              if (grepl("to", rng(v$eigen_ratio, FALSE))) "ranged from" else "was", rng(v$eigen_ratio, FALSE)),
      if (par1) "suggested one component." else
        sprintf("suggested %s components.", paste(unique(stats::na.omit(v$n_parallel)), collapse = " or "))),
    refs = sort(c(unname(KITSUI_SIMPLE_REFS[c(if (cfa) c("flora_curran", "rosseel2012", "hu_bentler"), "horn")]), psych_ref))
  )
}

# 地板或天花板超過這個比例（KIT 篩選表的門檻）時提醒：能力值在那一端被壓扁，信度修不了
KITSUI_SIMPLE_EXTREME_CUT <- 0.15
# 0 分或滿分超過 5% 時一般的提醒：成長模式的斜率變異與截距–斜率相關會偏低（論文的模擬）
KITSUI_SIMPLE_MILD_CUT <- 0.05

#' 比例寫成百分比：整數就不帶小數，否則一位（14.75% 寫 14.8%，不會看起來像到了 15%）
#' @noRd
kitsui_pct <- function(x) {
  v <- 100 * x
  ifelse(is.na(v), NA_character_,
         ifelse(abs(v - round(v)) < 1e-9, sprintf("%.0f%%", v), sprintf("%.1f%%", v)))
}

#' 要注意的波次，一個問題一句（例如「G4 滿分 25%」「G4 估計能力值的信度 .45」）：測驗資訊與簡易模式共用
#'
#' extreme：0 分或滿分超過 15%；mild：超過 5% 但沒有超過 15%（成長模式的斜率變異與截距–斜率相關會偏低）；
#' few：題數少於 3 題；low：估計能力值的信度低於 .5
#' @noRd
kitsui_testinfo_issues <- function(rl) {
  cut <- KITSUI_SIMPLE_EXTREME_CUT
  mild <- KITSUI_SIMPLE_MILD_CUT
  name <- ifelse(nzchar(rl$wave), paste0(rl$wave, " "), "")
  r2 <- \(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))
  low <- !is.na(rl$ability_rel) & rl$ability_rel < 0.5
  # 原文：%s滿分 %s（超過 15%%）
  list(extreme = c(sprintf("%s\u6eff\u5206 %s\uff08\u8d85\u904e 15%%\uff09", name, kitsui_pct(rl$ceiling))[rl$ceiling > cut],
                   # 原文：%s0 分 %s（超過 15%%）
                   sprintf("%s0 \u5206 %s\uff08\u8d85\u904e 15%%\uff09", name, kitsui_pct(rl$floor))[rl$floor > cut]),
       # 原文：%s滿分 %s
       mild = c(sprintf("%s\u6eff\u5206 %s", name, kitsui_pct(rl$ceiling))[rl$ceiling > mild & rl$ceiling <= cut],
                # 原文：%s0 分 %s
                sprintf("%s0 \u5206 %s", name, kitsui_pct(rl$floor))[rl$floor > mild & rl$floor <= cut]),
       # 原文：%s%d 題
       few = sprintf("%s%d \u984c", name, rl$n_items)[!is.na(rl$n_items) & rl$n_items < 3],
       # 原文：%s估計能力值的信度 %s（低於 .5）
       low = sprintf("%s\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6 %s\uff08\u4f4e\u65bc .5\uff09", name, r2(rl$ability_rel))[low])
}

#' 能力值與分數對照表：用一次校準的題目參數，計分時可以不用某些題
#'
#' 不用的題在每一列都當作沒有作答；題目參數不重新估計，所以分數仍然在同一把尺上。
#' 拿掉之後一題都沒有的列，沒有能力值（n_unscored）。
#' @param res kitsui_simple_run() 的校準部分（item、coef）
#' @return list(scores, table, patterns, waves（各波次的人數、平均、標準差）, exclude, n_unscored)
#' @param cache NULL, or an environment that keeps unchanged parts (kitsui_simple_score_slow())
#' @noRd
kitsui_simple_score <- function(prep, res, exclude = character(), cache = NULL) {
  quick <- kitsui_simple_score_quick(prep, res, exclude)
  slow <- kitsui_simple_score_slow(prep, res, quick, cache)
  list(scores = quick$scores, table = slow$table, patterns = quick$patterns, waves = quick$waves,
       reliability = slow$reliability,
       exclude = quick$exclude,
       n_unscored = quick$n_unscored)
}

#' Which items are left out when scoring: the ones asked for, with the items split from them
#' @return list(X (the rows that still have an item), exclude, keep)
#' @noRd
kitsui_simple_score_x <- function(prep, exclude = character()) {
  # 排除分開估計過的題時，連它分出來的新題一起排除
  extra <- purrr::map(intersect(exclude, names(prep$split)), \(item) kitsui_simple_split_cols(prep, item))
  exclude <- intersect(c(exclude, unlist(extra)), colnames(prep$X))
  X <- prep$X[, !colnames(prep$X) %in% exclude, drop = FALSE]
  keep <- rowSums(!is.na(X)) > 0
  list(X = X[keep, , drop = FALSE], exclude = exclude, keep = keep)
}

#' The fast part of kitsui_simple_score(): abilities, patterns, wave means
#'
#' What the results page shows at once. The score table and reliability
#' (kitsui_simple_score_slow()) are slow on large data, so the app computes them only when shown.
#' @return list(scores, patterns, waves, exclude, n_unscored)
#' @noRd
kitsui_simple_score_quick <- function(prep, res, exclude = character()) {
  sx <- kitsui_simple_score_x(prep, exclude)
  X <- sx$X
  scores <- kits::kits_subj(X, res$item) |>
    as.data.frame() |>
    dplyr::left_join(prep$persons, by = "visit_id") |>
    dplyr::select("id", "wave", "time", "pattern_id", "raw", "raw_max", "theta", "se")
  patterns <- kitsui_simple_patterns(X, scores, prep$waves)
  waves <- scores |>
    dplyr::summarise(n = dplyr::n(), mean = mean(.data$theta), sd = stats::sd(.data$theta),
                     .by = c("time", "wave")) |>
    dplyr::arrange(.data$time)
  list(scores = scores, patterns = patterns, waves = waves, exclude = sx$exclude,
       n_unscored = sum(!sx$keep))
}

#' The slow part of kitsui_simple_score(): score table, test information (reliability)
#'
#' cache (an environment, or NULL) keeps each pattern's table and each wave's reliability, so items
#' left out later recompute only the patterns and waves they change. Structural validity is not part
#' of it: its CFA takes minutes and many GB with many items, so it runs only when asked for
#' (kitsui_simple_validity_of(), the button on the test information tab).
#' @param quick kitsui_simple_score_quick() with the same exclude
#' @return list(table, reliability)
#' @noRd
kitsui_simple_score_slow <- function(prep, res, quick, cache = NULL) {
  X <- kitsui_simple_score_x(prep, quick$exclude)$X
  # 每一種作答組合：只用那些題的參數做原始分數 -> 能力值
  # (one table per set of items; the item parameters are fixed in a run, so the set is the key)
  tabs <- kitsui_simple_pattern_tables(res$item, quick$patterns$items, cache)
  table <- purrr::pmap(quick$patterns, \(pattern_id, items, n_items, ...) {
    dplyr::mutate(tabs[[items]], pattern_id = .env$pattern_id, items = .env$items,
                  n_items = .env$n_items)
  }) |>
    purrr::list_rbind() |>
    dplyr::mutate(raw_original = .data$raw + prep$shift * .data$n_items) |>
    dplyr::select("pattern_id", "items", "n_items", "raw", "raw_original", "theta", "se")
  list(table = table,
       reliability = kitsui_simple_reliability(X, prep$persons, quick$scores, res$item, cache))
}

#' Structural validity of a simple-mode result, with the items it scores (exclude applied)
#' @param res kitsui_simple_run() or kitsui_simple_score() merged into it (prep, exclude)
#' @noRd
kitsui_simple_validity_of <- function(res, cache = NULL) {
  X <- kitsui_simple_score_x(res$prep, res$exclude)$X
  kitsui_simple_validity(X, res$prep$persons, cache)
}

#' Score tables (raw, theta, se) for item sets, the new ones in one call
#'
#' items: item sets as "a, b, c" strings. Sets already in cache are reused; the rest go to
#' as.data.frame(item, what = "raw_table", design = ) together (kits 1.0; until then
#' kits_subj_table()), with the set itself as pattern_id, and are split
#' back by pattern_id (kits sorts its rows, so never by position).
#' @return a list of data.frames named by the item sets
#' @noRd
kitsui_simple_pattern_tables <- function(item, items, cache = NULL) {
  sets <- unique(items)
  item_sig <- kitsui_item_sig(item)
  keys <- vapply(sets, \(s) kitsui_cache_key("tab", s, item_sig), "")
  have <- if (is.null(cache)) rep(FALSE, length(sets)) else
    vapply(keys, exists, NA, envir = cache, inherits = FALSE)
  out <- stats::setNames(vector("list", length(sets)), sets)
  if (any(have)) out[have] <- mget(keys[have], envir = cache)
  if (any(!have)) {
    new <- sets[!have]
    ids <- strsplit(new, ", ", fixed = TRUE)
    design <- data.frame(pattern_id = rep(new, lengths(ids)), item_id = unlist(ids))
    all <- as.data.frame(item, what = "raw_table", design = design)
    # kits 1.0 的表帶 class 和屬性：只留要的欄，變回一般的 data.frame
    all <- data.frame(pattern_id = all$pattern_id, raw = all$raw, theta = all$theta, se = all$se)
    parts <- split(all[c("raw", "theta", "se")], factor(all$pattern_id, levels = new))
    for (s in new) {
      tab <- parts[[s]]
      tab <- tab[order(tab$raw), , drop = FALSE]
      rownames(tab) <- NULL
      out[[s]] <- tab
      if (!is.null(cache)) assign(keys[[s]], tab, envir = cache)
    }
  }
  out
}

#' A cache key: kind, then the parts (wave, item names), with a separator no name has
#' @noRd
kitsui_cache_key <- function(...) paste(c(...), collapse = "\x1f")

#' Keep a value in cache (an environment) under key; with no cache, just compute it
#' @noRd
kitsui_cache_get <- function(cache, key, compute) {
  if (is.null(cache)) return(compute())
  if (!exists(key, envir = cache, inherits = FALSE)) assign(key, compute(), envir = cache)
  get(key, envir = cache, inherits = FALSE)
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
#' 標準：|差異| >= 0.64 logit 而且 |z| >= 1.96（.05 顯著）標「注意」（圖上另附 0.43 logit 參考線）。
#' LR 檢定（Andersen, 1973）只顯示，不拿來判斷（樣本大時很小的差異也會顯著）。
#' 差異大但不顯著的題標「無法判斷」（資料不足以判斷，不必處理），note 欄寫原因。
#' @param dif kits::kits_dif() 的結果（group 是波次）；waves 是波次的順序
#' @return list(steps（每一對波次 × 題 × 步驟）, items（每題一列）, lr, flagged, waves)
#' @noRd
kitsui_simple_stability <- function(dif, waves) {
  steps <- dif$steps |>
    as.data.frame() |>
    dplyr::mutate(flag = kitsui_simple_flag(.data$diff, .data$z))
  # 題目層級（item-level）：同一題在兩波之間各步驟難度差的平均，對齊 logit 尺度下的題目漂移門檻
  item_pairs <- steps |>
    dplyr::summarise(
      n_steps = dplyr::n(),
      max_step_abs_diff = max(abs(.data$diff)),
      any_step_flag = any(.data$flag, na.rm = TRUE),
      diff = mean(.data$diff),
      se = sqrt(sum(.data$se^2)) / dplyr::n(),
      z = ifelse(is.finite(.data$se) & .data$se > 0, .data$diff / .data$se, NA_real_),
      flag = kitsui_simple_flag(.data$diff, .data$z),
      .by = c("item_id", "group_1", "group_2")
    )
  step_summary <- steps |>
    dplyr::summarise(
      max_step_diff = max(abs(.data$diff)),
      step_flagged = any(.data$flag, na.rm = TRUE),
      .by = "item_id"
    )
  items <- item_pairs |>
    dplyr::summarise(
      pairs = dplyr::n_distinct(paste(.data$group_1, .data$group_2)),
      max_abs_diff = max(abs(.data$diff)),
      se_at_max = {
        idx <- which.max(abs(.data$diff))
        if (length(idx) == 1L) .data$se[idx] else NA_real_
      },
      # 原文：–
      flagged = paste(unique(paste(.data$group_1, .data$group_2, sep = "\u2013")[.data$flag %in% TRUE]),
                      # 原文：、
                      collapse = "\u3001"),
      # 原文：注意 | 無法判斷 | 通過
      status = if (any(.data$flag, na.rm = TRUE)) "\u6ce8\u610f" else if (isTRUE(max(abs(.data$diff), na.rm = TRUE) >= KITSUI_SIMPLE_DIF_SIZE)) "\u7121\u6cd5\u5224\u65b7" else "\u901a\u904e",
      .by = "item_id"
    ) |>
    dplyr::left_join(step_summary, by = "item_id") |>
    dplyr::mutate(note = dplyr::case_when(
      # 原文：注意 | 題目平均難度差異大且顯著：這題在那些波次的意思可能不一樣
      .data$status == "\u6ce8\u610f" ~ "\u984c\u76ee\u5e73\u5747\u96e3\u5ea6\u5dee\u7570\u5927\u4e14\u986f\u8457\uff1a\u9019\u984c\u5728\u90a3\u4e9b\u6ce2\u6b21\u7684\u610f\u601d\u53ef\u80fd\u4e0d\u4e00\u6a23",
      # 原文：題目平均難度差異大但不顯著：資料不足以判斷，不代表一定穩定
      .data$max_abs_diff >= KITSUI_SIMPLE_DIF_SIZE ~ "\u984c\u76ee\u5e73\u5747\u96e3\u5ea6\u5dee\u7570\u5927\u4f46\u4e0d\u986f\u8457\uff1a\u8cc7\u6599\u4e0d\u8db3\u4ee5\u5224\u65b7\uff0c\u4e0d\u4ee3\u8868\u4e00\u5b9a\u7a69\u5b9a",
      # 原文：題目平均難度穩定（部分門檻步驟差異達 %.2f logit，詳見下方門檻明細）
      isTRUE(.data$step_flagged) | (.data$step_flagged %in% TRUE) ~ sprintf("\u984c\u76ee\u5e73\u5747\u96e3\u5ea6\u7a69\u5b9a\uff08\u90e8\u5206\u9580\u6abb\u6b65\u9a5f\u5dee\u7570\u9054 %.2f logit\uff0c\u8a73\u898b\u4e0b\u65b9\u9580\u6abb\u660e\u7d30\uff09", .data$max_step_diff),
      .default = ""
    )) |>
    dplyr::select(-"step_flagged")
  list(steps = steps, item_pairs = item_pairs, items = items,
       lr = (dif$lrtest %||% attr(dif, "lrtest"))[c("LR", "df", "p")],
       # 原文：注意
       flagged = items$item_id[items$status == "\u6ce8\u610f"], waves = waves)
}

#' 純化與「注意」標準：差異夠大（0.64 logit）而且顯著（|z| >= 1.96）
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
      # 原文：共同題跨波穩定性：%s 在某些波次之間差異達 0.64 logit 以上而且顯著，
      "\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff1a%s \u5728\u67d0\u4e9b\u6ce2\u6b21\u4e4b\u9593\u5dee\u7570\u9054 0.64 logit \u4ee5\u4e0a\u800c\u4e14\u986f\u8457\uff0c",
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
  # 原文：無法判斷
  weak <- st$items$item_id[st$items$status == "\u7121\u6cd5\u5224\u65b7"]
  weak_size <- sprintf("%.2f", st$items$max_abs_diff[match(weak, st$items$item_id)])
  weak_text <- if (length(weak) > 0) sprintf(paste0(
    # 原文：的差異超過 0.64 logit，但不顯著，所以標「無法判斷」：資料不足以判斷，
    "%s\u7684\u5dee\u7570\u8d85\u904e 0.64 logit\uff0c\u4f46\u4e0d\u986f\u8457\uff0c\u6240\u4ee5\u6a19\u300c\u7121\u6cd5\u5224\u65b7\u300d\uff1a\u8cc7\u6599\u4e0d\u8db3\u4ee5\u5224\u65b7\uff0c",
    # 原文：不代表一定穩定，也不必處理。
    "\u4e0d\u4ee3\u8868\u4e00\u5b9a\u7a69\u5b9a\uff0c\u4e5f\u4e0d\u5fc5\u8655\u7406\u3002"
  # 原文：（ | ） | 、
  ), paste0(weak, "\uff08", weak_size, " logit\uff09", collapse = "\u3001")) else ""
  if (length(st$flagged) == 0) {
    # 原文：通過：沒有一題的差異同時達到 0.64 logit 而且顯著，
    return(paste0("\u901a\u904e\uff1a\u6c92\u6709\u4e00\u984c\u7684\u5dee\u7570\u540c\u6642\u9054\u5230 0.64 logit \u800c\u4e14\u986f\u8457\uff0c",
                  # 原文：共同題可以把各波次放在同一把尺上。
                  "\u5171\u540c\u984c\u53ef\u4ee5\u628a\u5404\u6ce2\u6b21\u653e\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\u3002", weak_text, lr))
  }
  # 原文：注意： | 、
  paste0("\u6ce8\u610f\uff1a", paste(st$flagged, collapse = "\u3001"),
         # 原文： 在某些波次之間的差異達 0.64 logit 以上而且顯著，這題在那些波次的意思可能不一樣。
         " \u5728\u67d0\u4e9b\u6ce2\u6b21\u4e4b\u9593\u7684\u5dee\u7570\u9054 0.64 logit \u4ee5\u4e0a\u800c\u4e14\u986f\u8457\uff0c\u9019\u984c\u5728\u90a3\u4e9b\u6ce2\u6b21\u7684\u610f\u601d\u53ef\u80fd\u4e0d\u4e00\u6a23\u3002",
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
    if (res$n_unscored > 0 && length(lost <- kitsui_simple_lost_waves(res)) > 0) {
      # 原文：%s 拿掉這些題之後沒有題目可以算，整波沒有能力值（共 %s 列），成長模式的語法也不放它。
      sprintf("%s \u62ff\u6389\u9019\u4e9b\u984c\u4e4b\u5f8c\u6c92\u6709\u984c\u76ee\u53ef\u4ee5\u7b97\uff0c\u6574\u6ce2\u6c92\u6709\u80fd\u529b\u503c\uff08\u5171 %s \u5217\uff09\uff0c\u6210\u9577\u6a21\u5f0f\u7684\u8a9e\u6cd5\u4e5f\u4e0d\u653e\u5b83\u3002",
              # 原文：、
              paste(lost, collapse = "\u3001"), kitDesign::kit_num(res$n_unscored))
    } else if (res$n_unscored > 0) {
      # 原文：%s 列拿掉這些題之後沒有題目可以算，沒有能力值。
      sprintf("%s \u5217\u62ff\u6389\u9019\u4e9b\u984c\u4e4b\u5f8c\u6c92\u6709\u984c\u76ee\u53ef\u4ee5\u7b97\uff0c\u6c92\u6709\u80fd\u529b\u503c\u3002", kitDesign::kit_num(res$n_unscored))
    })
}

# 計分時排除題目後，整波都沒有能力值的波次（有波次欄時）
kitsui_simple_lost_waves <- function(res) {
  if (!isTRUE(res$prep$has_wave) || is.null(res$scores)) return(character())
  setdiff(res$prep$waves, unique(res$scores$wave))
}

# 分開估計了哪些題（沒有時是空的）
kitsui_simple_split_text <- function(prep) {
  if (length(prep$split) == 0) return(character())
  purrr::imap_chr(prep$split, \(w, item) {
    meta <- prep$split_meta[[item]]
    if (!is.null(meta) && identical(meta$mode, "all")) {
      shift_note <- if (length(meta$shifted_waves) > 0) {
        # 原文：（%s 無 0 分已自動重歸 0） | 、
        sprintf("\uff08%s \u7121 0 \u5206\u5df2\u81ea\u52d5\u91cd\u6b78 0\uff09", paste(meta$shifted_waves, collapse = "\u3001"))
      } else ""
      # 原文：%s 在各波次（%s）獨立估計（%s），不再作為共同題%s。 | 、 | 、
      sprintf("%s \u5728\u5404\u6ce2\u6b21\uff08%s\uff09\u7368\u7acb\u4f30\u8a08\uff08%s\uff09\uff0c\u4e0d\u518d\u4f5c\u70ba\u5171\u540c\u984c%s\u3002",
              item, paste(w, collapse = "\u3001"), paste(meta$cols, collapse = "\u3001"), shift_note)
    } else {
      # 原文：%s 在 %s 的作答當成另一題（%s）分開估計，不再用來把這些波次接到其他波次。 | 、
      sprintf("%s \u5728 %s \u7684\u4f5c\u7b54\u7576\u6210\u53e6\u4e00\u984c\uff08%s\uff09\u5206\u958b\u4f30\u8a08\uff0c\u4e0d\u518d\u7528\u4f86\u628a\u9019\u4e9b\u6ce2\u6b21\u63a5\u5230\u5176\u4ed6\u6ce2\u6b21\u3002",
              item, paste(w, collapse = "\u3001"), kitsui_simple_split_name(item, w))
    }
  })
}

# 文獻：畫面上「判斷依據與文獻」與方法描述共用（都已用 OpenAlex 核對）
KITSUI_SIMPLE_REFS <- c(
  andersen1970 = paste0("Andersen, E. B. (1970). Asymptotic properties of conditional maximum-likelihood ",
                        "estimators. Journal of the Royal Statistical Society: Series B (Methodological), ",
                        # 原文：32(2), 283–301. https://doi.org/10.1111/j.2517-6161.1970.tb00842.x
                        "32(2), 283\u2013301. https://doi.org/10.1111/j.2517-6161.1970.tb00842.x"),
  cole = paste0("Cole, D. A., & Preacher, K. J. (2014). Manifest variable path analysis: Potentially ",
                "serious and misleading consequences due to uncorrected measurement error. ",
                # 原文：Psychological Methods, 19(2), 300–315. https://doi.org/10.1037/a0033805
                "Psychological Methods, 19(2), 300\u2013315. https://doi.org/10.1037/a0033805"),
  devlieger = paste0("Devlieger, I., Mayer, A., & Rosseel, Y. (2016). Hypothesis testing using factor ",
                     "score regression: A comparison of four methods. Educational and Psychological ",
                     # 原文：Measurement, 76(5), 741–770. https://doi.org/10.1177/0013164415607618
                     "Measurement, 76(5), 741\u2013770. https://doi.org/10.1177/0013164415607618"),
  rosseel = paste0("Rosseel, Y., & Loh, W. W. (2024). A structural after measurement approach to ",
                   # 原文：structural equation modeling. Psychological Methods, 29(3), 561–588. 
                   "structural equation modeling. Psychological Methods, 29(3), 561\u2013588. ",
                   "https://doi.org/10.1037/met0000503"),
  savalei = paste0("Savalei, V. (2019). A comparison of several approaches for controlling measurement ",
                   # 原文：error in small samples. Psychological Methods, 24(3), 352–370. 
                   "error in small samples. Psychological Methods, 24(3), 352\u2013370. ",
                   "https://doi.org/10.1037/met0000181"),
  wright_masters = "Wright, B. D., & Masters, G. N. (1982). Rating scale analysis. MESA Press.",
  cronbach = paste0("Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. ",
                    # 原文：Psychometrika, 16(3), 297–334. https://doi.org/10.1007/BF02310555
                    "Psychometrika, 16(3), 297\u2013334. https://doi.org/10.1007/BF02310555"),
  mcdonald = "McDonald, R. P. (1999). Test theory: A unified treatment. Lawrence Erlbaum Associates.",
  green_yang = paste0("Green, S. B., & Yang, Y. (2009). Reliability of summed item scores using structural equation ",
                      # 原文：modeling: An alternative to coefficient alpha. Psychometrika, 74(1), 155–167.
                      "modeling: An alternative to coefficient alpha. Psychometrika, 74(1), 155\u2013167. ",
                      "https://doi.org/10.1007/s11336-008-9099-3"),
  nunnally = "Nunnally, J. C., & Bernstein, I. H. (1994). Psychometric theory (3rd ed.). McGraw-Hill.",
  bollen_curran = paste0("Bollen, K. A., & Curran, P. J. (2004). Autoregressive latent trajectory (ALT) models: ",
                         "A synthesis of two traditions. Sociological Methods & Research, 32(3), 336\u2013383. ",
                         "https://doi.org/10.1177/0049124103260222"),
  # 原文：Bechger, T. M., Maris, G., Verstralen, H. H. F. M., & Béguin, A. A. (2003). 
  bechger = paste0("Bechger, T. M., Maris, G., Verstralen, H. H. F. M., & B\u00e9guin, A. A. (2003). ",
                   "Using classical test theory in combination with item response theory. Applied ",
                   # 原文：Psychological Measurement, 27(5), 319–334. https://doi.org/10.1177/0146621603257518
                   "Psychological Measurement, 27(5), 319\u2013334. https://doi.org/10.1177/0146621603257518"),
  bollen = paste0("Bollen, K. A., & Curran, P. J. (2006). Latent curve models: A structural equation ",
                  "perspective. Wiley. https://doi.org/10.1002/0471746096"),
  enders = paste0("Enders, C. K., & Bandalos, D. L. (2001). The relative performance of full information ",
                  "maximum likelihood estimation for missing data in structural equation models. Structural ",
                  # 原文：Equation Modeling, 8(3), 430–457. https://doi.org/10.1207/S15328007SEM0803_5
                  "Equation Modeling, 8(3), 430\u2013457. https://doi.org/10.1207/S15328007SEM0803_5"),
  hu_bentler = paste0("Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure ",
                      "analysis: Conventional criteria versus new alternatives. Structural Equation Modeling, 6(1), ",
                      # 原文：1–55. https://doi.org/10.1080/10705519909540118
                      "1\u201355. https://doi.org/10.1080/10705519909540118"),
  horn = paste0("Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. ",
                # 原文：Psychometrika, 30(2), 179–185. https://doi.org/10.1007/BF02289447
                "Psychometrika, 30(2), 179\u2013185. https://doi.org/10.1007/BF02289447"),
  flora_curran = paste0("Flora, D. B., & Curran, P. J. (2004). An empirical evaluation of alternative methods of ",
                        "estimation for confirmatory factor analysis with ordinal data. Psychological Methods, 9(4), ",
                        # 原文：466–491. https://doi.org/10.1037/1082-989X.9.4.466
                        "466\u2013491. https://doi.org/10.1037/1082-989X.9.4.466"),
  rosseel2012 = paste0("Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. Journal ",
                       # 原文：of Statistical Software, 48(2), 1–36. https://doi.org/10.18637/jss.v048.i02
                       "of Statistical Software, 48(2), 1\u201336. https://doi.org/10.18637/jss.v048.i02"),
  # 原文：Rubin, D. B. (1976). Inference and missing data. Biometrika, 63(3), 581–592. 
  rubin = paste0("Rubin, D. B. (1976). Inference and missing data. Biometrika, 63(3), 581\u2013592. ",
                 "https://doi.org/10.1093/biomet/63.3.581"),
  crocker = paste0("Crocker, L., & Algina, J. (1986). Introduction to classical and modern test theory. ",
                   "Holt, Rinehart and Winston."),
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
    # 原文：部分計分模式（PCM），0、1、2… 分的題都可以用；只有 0、1 分的題就是 Rasch 模式。
    "\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\uff08PCM\uff09\uff0c0\u30011\u30012\u2026 \u5206\u7684\u984c\u90fd\u53ef\u4ee5\u7528\uff1b\u53ea\u6709 0\u30011 \u5206\u7684\u984c\u5c31\u662f Rasch \u6a21\u5f0f\u3002",
    "masters",
    # 原文：同時校準全部的題
    "\u540c\u6642\u6821\u6e96\u5168\u90e8\u7684\u984c",
    # 原文：各波次的作答疊在一起，一次估計全部題目的參數；某一波沒有施測的題是設計造成的遺漏。
    paste0("\u5404\u6ce2\u6b21\u7684\u4f5c\u7b54\u758a\u5728\u4e00\u8d77\uff0c\u4e00\u6b21\u4f30\u8a08\u5168\u90e8\u984c\u76ee\u7684\u53c3\u6578\uff1b\u67d0\u4e00\u6ce2\u6c92\u6709\u65bd\u6e2c\u7684\u984c\u662f\u8a2d\u8a08\u9020\u6210\u7684\u907a\u6f0f\u3002",
           # 原文：共同題把各波次放在同一把尺上。題目參數用條件最大概似法（CML）估計。
           "\u5171\u540c\u984c\u628a\u5404\u6ce2\u6b21\u653e\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\u3002\u984c\u76ee\u53c3\u6578\u7528\u689d\u4ef6\u6700\u5927\u6982\u4f3c\u6cd5\uff08CML\uff09\u4f30\u8a08\u3002"),
    "kolen,andersen1970",
    # 原文：題目適配
    "\u984c\u76ee\u9069\u914d",
    # 原文：infit 與 outfit 均方在 0.6–1.4 之間算適配（量表題的範圍）；超出時表格的 flag 欄標出來。
    "infit \u8207 outfit \u5747\u65b9\u5728 0.6\u20131.4 \u4e4b\u9593\u7b97\u9069\u914d\uff08\u91cf\u8868\u984c\u7684\u7bc4\u570d\uff09\uff1b\u8d85\u51fa\u6642\u8868\u683c\u7684 flag \u6b04\u6a19\u51fa\u4f86\u3002",
    "wright_masters,wright",
    # 原文：共同題跨波穩定性（DIF）
    "\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff08DIF\uff09",
    # 原文：每一對波次比較每一題的平均難度（題目層級，各步驟難度差的平均）。差異 ≥ 0.64 logit 而且 |z| ≥ 1.96（.05 顯著）
    paste0("\u6bcf\u4e00\u5c0d\u6ce2\u6b21\u6bd4\u8f03\u6bcf\u4e00\u984c\u7684\u5e73\u5747\u96e3\u5ea6\uff08\u984c\u76ee\u5c64\u7d1a\uff0c\u5404\u6b65\u9a5f\u96e3\u5ea6\u5dee\u7684\u5e73\u5747\uff09\u3002\u5dee\u7570 \u2265 0.64 logit \u800c\u4e14 |z| \u2265 1.96\uff08.05 \u986f\u8457\uff09",
           # 原文：時標「注意」並作為自動逐步純化標準，否則「通過」；圖上另附 0.43 logit 參考線，個別門檻（步驟）差異附於下方摺疊表供進階參考。
           "\u6642\u6a19\u300c\u6ce8\u610f\u300d\u4e26\u4f5c\u70ba\u81ea\u52d5\u9010\u6b65\u7d14\u5316\u6a19\u6e96\uff0c\u5426\u5247\u300c\u901a\u904e\u300d\uff1b\u5716\u4e0a\u53e6\u9644 0.43 logit \u53c3\u8003\u7dda\uff0c\u500b\u5225\u9580\u6abb\uff08\u6b65\u9a5f\uff09\u5dee\u7570\u9644\u65bc\u4e0b\u65b9\u647a\u758a\u8868\u4f9b\u9032\u968e\u53c3\u8003\u3002",
           # 原文：概似比檢定（LR）只當整體參考：樣本大時很小的差異也會顯著，所以判斷以每一題的平均難度差異為準。
           "\u6982\u4f3c\u6bd4\u6aa2\u5b9a\uff08LR\uff09\u53ea\u7576\u6574\u9ad4\u53c3\u8003\uff1a\u6a23\u672c\u5927\u6642\u5f88\u5c0f\u7684\u5dee\u7570\u4e5f\u6703\u986f\u8457\uff0c\u6240\u4ee5\u5224\u65b7\u4ee5\u6bcf\u4e00\u984c\u7684\u5e73\u5747\u96e3\u5ea6\u5dee\u7570\u70ba\u6e96\u3002",
           # 原文：差異大但不顯著時標「無法判斷」，表示資料不足以判斷，不必處理。
           "\u5dee\u7570\u5927\u4f46\u4e0d\u986f\u8457\u6642\u6a19\u300c\u7121\u6cd5\u5224\u65b7\u300d\uff0c\u8868\u793a\u8cc7\u6599\u4e0d\u8db3\u4ee5\u5224\u65b7\uff0c\u4e0d\u5fc5\u8655\u7406\u3002"),
    "zwick,holland,andersen",
    # 原文：不穩定的共同題怎麼處理
    "\u4e0d\u7a69\u5b9a\u7684\u5171\u540c\u984c\u600e\u9ebc\u8655\u7406",
    # 原文：建議「分開估計」：這題在變了的波次當成另一題，不再用來把那些波次接在一起，
    paste0("\u5efa\u8b70\u300c\u5206\u958b\u4f30\u8a08\u300d\uff1a\u9019\u984c\u5728\u8b8a\u4e86\u7684\u6ce2\u6b21\u7576\u6210\u53e6\u4e00\u984c\uff0c\u4e0d\u518d\u7528\u4f86\u628a\u90a3\u4e9b\u6ce2\u6b21\u63a5\u5728\u4e00\u8d77\uff0c",
           # 原文：但那些作答仍然算進能力值。「計分時排除」只把這題從個人分數拿掉，
           "\u4f46\u90a3\u4e9b\u4f5c\u7b54\u4ecd\u7136\u7b97\u9032\u80fd\u529b\u503c\u3002\u300c\u8a08\u5206\u6642\u6392\u9664\u300d\u53ea\u628a\u9019\u984c\u5f9e\u500b\u4eba\u5206\u6578\u62ff\u6389\uff0c",
           # 原文：這題仍然用來接尺，所以不能修正接尺的偏差。
           "\u9019\u984c\u4ecd\u7136\u7528\u4f86\u63a5\u5c3a\uff0c\u6240\u4ee5\u4e0d\u80fd\u4fee\u6b63\u63a5\u5c3a\u7684\u504f\u5dee\u3002"),
    "kolen",
    # 原文：限制
    "\u9650\u5236",
    # 原文：0.43 與 0.64 logit 來自 ETS Mantel–Haenszel DIF 的 1.0 與 1.5 delta 換算（÷ 2.35，適用 PCM 的 logit 尺度），原本用於同時間點兩群人的 0、1 分題，借用到跨波 PCM 題目參數漂移且採簡化顯著性檢定（|z| ≥ 1.96）。
    paste0("0.43 \u8207 0.64 logit \u4f86\u81ea ETS Mantel\u2013Haenszel DIF \u7684 1.0 \u8207 1.5 delta \u63db\u7b97\uff08\u00f7 2.35\uff0c\u9069\u7528 PCM \u7684 logit \u5c3a\u5ea6\uff09\uff0c\u539f\u672c\u7528\u65bc\u540c\u6642\u9593\u9ede\u5169\u7fa4\u4eba\u7684 0\u30011 \u5206\u984c\uff0c\u501f\u7528\u5230\u8de8\u6ce2 PCM \u984c\u76ee\u53c3\u6578\u6f02\u79fb\u4e14\u63a1\u7c21\u5316\u986f\u8457\u6027\u6aa2\u5b9a\uff08|z| \u2265 1.96\uff09\u3002",
           # 原文：比較的次數多時，也比較容易偶然標出一題。
           "\u6bd4\u8f03\u7684\u6b21\u6578\u591a\u6642\uff0c\u4e5f\u6bd4\u8f03\u5bb9\u6613\u5076\u7136\u6a19\u51fa\u4e00\u984c\u3002",
           # 原文：差異是相對的：一題真的變了，其他共同題也可能跟著被標出來。
           "\u5dee\u7570\u662f\u76f8\u5c0d\u7684\uff1a\u4e00\u984c\u771f\u7684\u8b8a\u4e86\uff0c\u5176\u4ed6\u5171\u540c\u984c\u4e5f\u53ef\u80fd\u8ddf\u8457\u88ab\u6a19\u51fa\u4f86\u3002",
           # 原文：先處理差異最大的那一題，再算一次，看其他題是否就通過。
           "\u5148\u8655\u7406\u5dee\u7570\u6700\u5927\u7684\u90a3\u4e00\u984c\uff0c\u518d\u7b97\u4e00\u6b21\uff0c\u770b\u5176\u4ed6\u984c\u662f\u5426\u5c31\u901a\u904e\u3002"),
    "zwick,bechger",
    # 原文：能力值
    "\u80fd\u529b\u503c",
    # 原文：用校準好的題目參數，以 WLE 估計每一列（一個人的一次施測）的能力值，只用有作答的題。
    paste0("\u7528\u6821\u6e96\u597d\u7684\u984c\u76ee\u53c3\u6578\uff0c\u4ee5 WLE \u4f30\u8a08\u6bcf\u4e00\u5217\uff08\u4e00\u500b\u4eba\u7684\u4e00\u6b21\u65bd\u6e2c\uff09\u7684\u80fd\u529b\u503c\uff0c\u53ea\u7528\u6709\u4f5c\u7b54\u7684\u984c\u3002",
           # 原文：各波次做的題不一樣也在同一把尺上。
           "\u5404\u6ce2\u6b21\u505a\u7684\u984c\u4e0d\u4e00\u6a23\u4e5f\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\u3002"),
    "warm,rubin",
    # 原文：信度、地板與天花板
    "\u4fe1\u5ea6\u3001\u5730\u677f\u8207\u5929\u82b1\u677f",
    # 原文：每一波的信度用估計能力值的信度，由題目參數和這一波估計的能力分布算出，不需要重測資料。
    paste0("\u6bcf\u4e00\u6ce2\u7684\u4fe1\u5ea6\u7528\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff0c\u7531\u984c\u76ee\u53c3\u6578\u548c\u9019\u4e00\u6ce2\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03\u7b97\u51fa\uff0c\u4e0d\u9700\u8981\u91cd\u6e2c\u8cc7\u6599\u3002",
           # 原文：分或滿分超過 | 時在測驗資訊分頁提醒。
           "0 \u5206\u6216\u6eff\u5206\u8d85\u904e 15% \u6642\u5728\u6e2c\u9a57\u8cc7\u8a0a\u5206\u9801\u63d0\u9192\u3002",
           # 原文：α、ω、分離信度列在測驗資訊分頁當參考。
           "\u03b1\u3001\u03c9\u3001\u5206\u96e2\u4fe1\u5ea6\u5217\u5728\u6e2c\u9a57\u8cc7\u8a0a\u5206\u9801\u7576\u53c3\u8003\u3002"),
    "bechger,wright_masters"
  )
}

#' 名詞小辭典（畫面最下面的收合區塊）
#'
#' 每一條只寫重點；專有名詞附中文、英文全稱、縮寫與文獻，全頁同一個東西只用一個名字。
#' formula 是 LaTeX（MathJax 顯示；NA 表示沒有公式）。寫法照 KIT 量尺分數使用說明文件。
#' @noRd
kitsui_simple_glossary <- function() {
  tibble::tribble(
    ~term, ~meaning, ~formula,
    # 原文：部分計分模式（partial credit model, PCM; Masters, 1982）
    "\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\uff08partial credit model, PCM; Masters, 1982\uff09",
    # 原文：\\(\\theta_j\\) 是受試者 \\(j\\) 的能力，\\(\\beta_{ik}\\) 是題目 \\(i\\) 第 \\(k\\) 步
    paste0("\\(\\theta_j\\) \u662f\u53d7\u8a66\u8005 \\(j\\) \u7684\u80fd\u529b\uff0c\\(\\beta_{ik}\\) \u662f\u984c\u76ee \\(i\\) \u7b2c \\(k\\) \u6b65",
           # 原文：（從 \\(k-1\\) 分進到 \\(k\\) 分）的難度。能力高於這一步的難度，得 \\(k\\) 分的機會就比停在 
           "\uff08\u5f9e \\(k-1\\) \u5206\u9032\u5230 \\(k\\) \u5206\uff09\u7684\u96e3\u5ea6\u3002\u80fd\u529b\u9ad8\u65bc\u9019\u4e00\u6b65\u7684\u96e3\u5ea6\uff0c\u5f97 \\(k\\) \u5206\u7684\u6a5f\u6703\u5c31\u6bd4\u505c\u5728 ",
           # 原文：\\(k-1\\) 分大。\\(m_i\\) 是題目 \\(i\\) 的最高分。只有 0、1 分的題就是 Rasch 模式（Rasch model）。
           "\\(k-1\\) \u5206\u5927\u3002\\(m_i\\) \u662f\u984c\u76ee \\(i\\) \u7684\u6700\u9ad8\u5206\u3002\u53ea\u6709 0\u30011 \u5206\u7684\u984c\u5c31\u662f Rasch \u6a21\u5f0f\uff08Rasch model\uff09\u3002",
           # 原文：公式的意思就是：能力減難度越大，往上一分的勝算越大。
           "\u516c\u5f0f\u7684\u610f\u601d\u5c31\u662f\uff1a\u80fd\u529b\u6e1b\u96e3\u5ea6\u8d8a\u5927\uff0c\u5f80\u4e0a\u4e00\u5206\u7684\u52dd\u7b97\u8d8a\u5927\u3002"),
    "\\ln\\frac{P(X_{ij} = k \\mid \\theta_j)}{P(X_{ij} = k - 1 \\mid \\theta_j)} = \\theta_j - \\beta_{ik},\\quad k = 1, \\ldots, m_i",
    # 原文：對數勝算（log odds, logit; Wright & Masters, 1982）
    "\u5c0d\u6578\u52dd\u7b97\uff08log odds, logit; Wright & Masters, 1982\uff09",
    # 原文：能力值和題目難度共用的單位。能力比一步的難度高 1 logit，得較高分的勝算約是 2.7 倍（\\(e \\approx 2.718\\)）。
    paste0("\u80fd\u529b\u503c\u548c\u984c\u76ee\u96e3\u5ea6\u5171\u7528\u7684\u55ae\u4f4d\u3002\u80fd\u529b\u6bd4\u4e00\u6b65\u7684\u96e3\u5ea6\u9ad8 1 logit\uff0c\u5f97\u8f03\u9ad8\u5206\u7684\u52dd\u7b97\u7d04\u662f 2.7 \u500d\uff08\\(e \\approx 2.718\\)\uff09\u3002",
           # 原文：0 是全部題目步驟難度的平均，看的是差距。
           "0 \u662f\u5168\u90e8\u984c\u76ee\u6b65\u9a5f\u96e3\u5ea6\u7684\u5e73\u5747\uff0c\u770b\u7684\u662f\u5dee\u8ddd\u3002"),
    "\\text{logit}(p) = \\ln\\frac{p}{1 - p}",
    # 原文：步驟難度（step difficulty; Masters, 1982）
    "\u6b65\u9a5f\u96e3\u5ea6\uff08step difficulty; Masters, 1982\uff09",
    # 原文：PCM 的 \\(\\beta_{ik}\\)，表裡的 difficulty 欄；item_score 欄是第幾步 \\(k\\)。
    paste0("PCM \u7684 \\(\\beta_{ik}\\)\uff0c\u8868\u88e1\u7684 difficulty \u6b04\uff1bitem_score \u6b04\u662f\u7b2c\u5e7e\u6b65 \\(k\\)\u3002",
           # 原文：能力等於它時，得 \\(k\\) 分和 \\(k-1\\) 分的機會一樣。報告題目參數時寫這個。
           "\u80fd\u529b\u7b49\u65bc\u5b83\u6642\uff0c\u5f97 \\(k\\) \u5206\u548c \\(k-1\\) \u5206\u7684\u6a5f\u6703\u4e00\u6a23\u3002\u5831\u544a\u984c\u76ee\u53c3\u6578\u6642\u5beb\u9019\u500b\u3002"),
    NA,
    # 原文：Thurstone 門檻（Thurstonian threshold; Wright & Masters, 1982）
    "Thurstone \u9580\u6abb\uff08Thurstonian threshold; Wright & Masters, 1982\uff09",
    # 原文：表裡的 threshold 欄：能力到這裡時，一半的人得 \\(k\\) 分以上。用來解釋題目，比步驟難度直觀；
    paste0("\u8868\u88e1\u7684 threshold \u6b04\uff1a\u80fd\u529b\u5230\u9019\u88e1\u6642\uff0c\u4e00\u534a\u7684\u4eba\u5f97 \\(k\\) \u5206\u4ee5\u4e0a\u3002\u7528\u4f86\u89e3\u91cb\u984c\u76ee\uff0c\u6bd4\u6b65\u9a5f\u96e3\u5ea6\u76f4\u89c0\uff1b",
           # 原文：它是題目的位置，不是判斷用的標準。
           "\u5b83\u662f\u984c\u76ee\u7684\u4f4d\u7f6e\uff0c\u4e0d\u662f\u5224\u65b7\u7528\u7684\u6a19\u6e96\u3002"),
    NA,
    # 原文：條件最大概似法（conditional maximum likelihood, CML; Andersen, 1970）
    "\u689d\u4ef6\u6700\u5927\u6982\u4f3c\u6cd5\uff08conditional maximum likelihood, CML; Andersen, 1970\uff09",
    # 原文：PCM 裡，作答同一組題、總分相同的人，能力值一定相同：能力的資訊全在總分裡
    paste0("PCM \u88e1\uff0c\u4f5c\u7b54\u540c\u4e00\u7d44\u984c\u3001\u7e3d\u5206\u76f8\u540c\u7684\u4eba\uff0c\u80fd\u529b\u503c\u4e00\u5b9a\u76f8\u540c\uff1a\u80fd\u529b\u7684\u8cc7\u8a0a\u5168\u5728\u7e3d\u5206\u88e1",
           # 原文：（總分是充分統計量，sufficient statistic）。所以估計題目難度時只看總分，不必假設能力的分布。
           "\uff08\u7e3d\u5206\u662f\u5145\u5206\u7d71\u8a08\u91cf\uff0csufficient statistic\uff09\u3002\u6240\u4ee5\u4f30\u8a08\u984c\u76ee\u96e3\u5ea6\u6642\u53ea\u770b\u7e3d\u5206\uff0c\u4e0d\u5fc5\u5047\u8a2d\u80fd\u529b\u7684\u5206\u5e03\u3002"),
    NA,
    # 原文：加權概似估計式（weighted likelihood estimator, WLE; Warm, 1989）
    "\u52a0\u6b0a\u6982\u4f3c\u4f30\u8a08\u5f0f\uff08weighted likelihood estimator, WLE; Warm, 1989\uff09",
    # 原文：每個人每一波的能力值（ability），0 分和滿分也有有限的值。每個值附有標準誤
    paste0("\u6bcf\u500b\u4eba\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\uff08ability\uff09\uff0c0 \u5206\u548c\u6eff\u5206\u4e5f\u6709\u6709\u9650\u7684\u503c\u3002\u6bcf\u500b\u503c\u9644\u6709\u6a19\u6e96\u8aa4",
           # 原文：（standard error, SE），表裡叫 ability_se。WLE 是真分數加上平均為 0 的誤差 \\(e_j\\)。
           "\uff08standard error, SE\uff09\uff0c\u8868\u88e1\u53eb ability_se\u3002WLE \u662f\u771f\u5206\u6578\u52a0\u4e0a\u5e73\u5747\u70ba 0 \u7684\u8aa4\u5dee \\(e_j\\)\u3002"),
    "\\hat{\\theta}_j^{WLE} = \\theta_j + e_j",
    # 原文：地板與天花板（floor and ceiling）
    "\u5730\u677f\u8207\u5929\u82b1\u677f\uff08floor and ceiling\uff09",
    # 原文：0 分與滿分（有作答的題都拿最高分）的人在這一波所占的比例。超過 15% 時，題目對這一波太難或太容易，
    paste0("0 \u5206\u8207\u6eff\u5206\uff08\u6709\u4f5c\u7b54\u7684\u984c\u90fd\u62ff\u6700\u9ad8\u5206\uff09\u7684\u4eba\u5728\u9019\u4e00\u6ce2\u6240\u5360\u7684\u6bd4\u4f8b\u3002\u8d85\u904e 15% \u6642\uff0c\u984c\u76ee\u5c0d\u9019\u4e00\u6ce2\u592a\u96e3\u6216\u592a\u5bb9\u6613\uff0c",
           # 原文：能力值的誤差大，而且在那一端被壓扁（再高的能力也只能拿到滿分那一個能力值）。
           "\u80fd\u529b\u503c\u7684\u8aa4\u5dee\u5927\uff0c\u800c\u4e14\u5728\u90a3\u4e00\u7aef\u88ab\u58d3\u6241\uff08\u518d\u9ad8\u7684\u80fd\u529b\u4e5f\u53ea\u80fd\u62ff\u5230\u6eff\u5206\u90a3\u4e00\u500b\u80fd\u529b\u503c\uff09\u3002"),
    NA,
    # 原文：估計能力值的信度（reliability of the WLE; Bechger et al., 2003）
    "\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff08reliability of the WLE; Bechger et al., 2003\uff09",
    # 原文：信度越接近 1，能力值的誤差越小。估計能力值的信度這樣定義：能力為 \\(\\theta\\) 的人
    paste0("\u4fe1\u5ea6\u8d8a\u63a5\u8fd1 1\uff0c\u80fd\u529b\u503c\u7684\u8aa4\u5dee\u8d8a\u5c0f\u3002\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u9019\u6a23\u5b9a\u7fa9\uff1a\u80fd\u529b\u70ba \\(\\theta\\) \u7684\u4eba",
           # 原文：在所有可能的作答下，WLE 的平均是他的真分數 \\(T = E[\\hat{\\theta} \\mid \\theta]\\)；
           "\u5728\u6240\u6709\u53ef\u80fd\u7684\u4f5c\u7b54\u4e0b\uff0cWLE \u7684\u5e73\u5747\u662f\u4ed6\u7684\u771f\u5206\u6578 \\(T = E[\\hat{\\theta} \\mid \\theta]\\)\uff1b",
           # 原文：估計能力值的信度是真分數的變異占 WLE 變異的比例。不需要重測資料：用題目參數和這一波估計的能力分布就能算出。
           "\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u662f\u771f\u5206\u6578\u7684\u8b8a\u7570\u5360 WLE \u8b8a\u7570\u7684\u6bd4\u4f8b\u3002\u4e0d\u9700\u8981\u91cd\u6e2c\u8cc7\u6599\uff1a\u7528\u984c\u76ee\u53c3\u6578\u548c\u9019\u4e00\u6ce2\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03\u5c31\u80fd\u7b97\u51fa\u3002",
           # 原文：用能力值（WLE）時，論文報這個（一個分數配一個信度：用原始總分時報 ω）。常見的參考是 | 以上適合比較團體、 | 以上才適合拿個人分數做決定
           "\u7528\u80fd\u529b\u503c\uff08WLE\uff09\u6642\uff0c\u8ad6\u6587\u5831\u9019\u500b\uff08\u4e00\u500b\u5206\u6578\u914d\u4e00\u500b\u4fe1\u5ea6\uff1a\u7528\u539f\u59cb\u7e3d\u5206\u6642\u5831 \u03c9\uff09\u3002\u5e38\u898b\u7684\u53c3\u8003\u662f .70 \u4ee5\u4e0a\u9069\u5408\u6bd4\u8f03\u5718\u9ad4\u3001.90 \u4ee5\u4e0a\u624d\u9069\u5408\u62ff\u500b\u4eba\u5206\u6578\u505a\u6c7a\u5b9a",
           # 原文：（ | ）。比 | 低的波次，論文裡照樣報告並說明；
           "\uff08Nunnally & Bernstein, 1994\uff09\u3002\u6bd4 .70 \u4f4e\u7684\u6ce2\u6b21\uff0c\u8ad6\u6587\u88e1\u7167\u6a23\u5831\u544a\u4e26\u8aaa\u660e\uff1b",
           # 原文：能力值當預測變項時用 | 校正。
           "\u80fd\u529b\u503c\u7576\u9810\u6e2c\u8b8a\u9805\u6642\u7528 SI \u6821\u6b63\u3002"),
    paste0("\\rho_B = \\frac{\\mathrm{Var}(E[\\hat{\\theta} \\mid \\theta])}",
           "{\\mathrm{Var}(E[\\hat{\\theta} \\mid \\theta]) + E[\\mathrm{Var}(\\hat{\\theta} \\mid \\theta)]}"),
    # 原文：分離信度（person separation reliability; Wright & Masters, 1982）
    "\u5206\u96e2\u4fe1\u5ea6\uff08person separation reliability; Wright & Masters, 1982\uff09",
    # 原文：算法和估計能力值的信度不同：把每個人 SE 平方的平均當作誤差變異數，從 WLE 能力值的變異數扣掉，剩下的比例就是分離信度（表裡的 separation 欄）。滿分與 0 分的人 SE 很大，
    paste0("\u7b97\u6cd5\u548c\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u4e0d\u540c\uff1a\u628a\u6bcf\u500b\u4eba SE \u5e73\u65b9\u7684\u5e73\u5747\u7576\u4f5c\u8aa4\u5dee\u8b8a\u7570\u6578\uff0c\u5f9e WLE \u80fd\u529b\u503c\u7684\u8b8a\u7570\u6578\u6263\u6389\uff0c\u5269\u4e0b\u7684\u6bd4\u4f8b\u5c31\u662f\u5206\u96e2\u4fe1\u5ea6\uff08\u8868\u88e1\u7684 separation \u6b04\uff09\u3002\u6eff\u5206\u8207 0 \u5206\u7684\u4eba SE \u5f88\u5927\uff0c",
           # 原文：這兩群人多時，分離信度會比估計能力值的信度低很多（例如只有 .1 多）；這不代表測驗壞掉，是它的算法在那一端不準。
           "\u9019\u5169\u7fa4\u4eba\u591a\u6642\uff0c\u5206\u96e2\u4fe1\u5ea6\u6703\u6bd4\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u4f4e\u5f88\u591a\uff08\u4f8b\u5982\u53ea\u6709 .1 \u591a\uff09\uff1b\u9019\u4e0d\u4ee3\u8868\u6e2c\u9a57\u58de\u6389\uff0c\u662f\u5b83\u7684\u7b97\u6cd5\u5728\u90a3\u4e00\u7aef\u4e0d\u6e96\u3002"),
    "\\rho = 1 - \\frac{\\frac{1}{N}\\sum_j SE_j^2}{\\mathrm{Var}(\\hat{\\theta}^{WLE})}",
    # 原文：Cronbach's α（coefficient alpha; Cronbach, 1951）
    "Cronbach's \u03b1\uff08coefficient alpha; Cronbach, 1951\uff09",
    # 原文：用原始分數算的內部一致性：\\(k\\) 題，\\(\\sigma_i^2\\) 是第 \\(i\\) 題的變異數，\\(\\sigma_X^2\\) 是總分的變異數。
    paste0("\u7528\u539f\u59cb\u5206\u6578\u7b97\u7684\u5167\u90e8\u4e00\u81f4\u6027\uff1a\\(k\\) \u984c\uff0c\\(\\sigma_i^2\\) \u662f\u7b2c \\(i\\) \u984c\u7684\u8b8a\u7570\u6578\uff0c\\(\\sigma_X^2\\) \u662f\u7e3d\u5206\u7684\u8b8a\u7570\u6578\u3002",
           # 原文：只用這一波每一題都有作答的人（下載的 CSV 的 n_complete 欄）。
           "\u53ea\u7528\u9019\u4e00\u6ce2\u6bcf\u4e00\u984c\u90fd\u6709\u4f5c\u7b54\u7684\u4eba\uff08\u4e0b\u8f09\u7684 CSV \u7684 n_complete \u6b04\uff09\u3002"),
    "\\alpha = \\frac{k}{k - 1}\\left(1 - \\frac{\\sum_i \\sigma_i^2}{\\sigma_X^2}\\right)",
    # 原文：McDonald's ω（omega total; McDonald, 1999）
    "McDonald's \u03c9\uff08omega total; McDonald, 1999\uff09",
    # 原文：用單因素模式的因素負荷量 \\(\\lambda_i\\) 與獨特變異 \\(\\psi_i\\) 算的信度，不假設每一題的負荷量相同
    paste0("\u7528\u55ae\u56e0\u7d20\u6a21\u5f0f\u7684\u56e0\u7d20\u8ca0\u8377\u91cf \\(\\lambda_i\\) \u8207\u7368\u7279\u8b8a\u7570 \\(\\psi_i\\) \u7b97\u7684\u4fe1\u5ea6\uff0c\u4e0d\u5047\u8a2d\u6bcf\u4e00\u984c\u7684\u8ca0\u8377\u91cf\u76f8\u540c",
           # 原文：（α 假設相同）。這裡和 JASP 一樣：單因素模式在共變數矩陣上用最大概似估計，題目當連續變項，
           "\uff08\u03b1 \u5047\u8a2d\u76f8\u540c\uff09\u3002\u9019\u88e1\u548c JASP \u4e00\u6a23\uff1a\u55ae\u56e0\u7d20\u6a21\u5f0f\u5728\u5171\u8b8a\u6578\u77e9\u9663\u4e0a\u7528\u6700\u5927\u6982\u4f3c\u4f30\u8a08\uff0c\u984c\u76ee\u7576\u9023\u7e8c\u8b8a\u9805\uff0c",
           # 原文：所以是原始分數直接加總的信度；人和 α 一樣是每一題都有作答的人。題目是次序類別時，也有類別的 ω
           "\u6240\u4ee5\u662f\u539f\u59cb\u5206\u6578\u76f4\u63a5\u52a0\u7e3d\u7684\u4fe1\u5ea6\uff1b\u4eba\u548c \u03b1 \u4e00\u6a23\u662f\u6bcf\u4e00\u984c\u90fd\u6709\u4f5c\u7b54\u7684\u4eba\u3002\u984c\u76ee\u662f\u6b21\u5e8f\u985e\u5225\u6642\uff0c\u4e5f\u6709\u985e\u5225\u7684 \u03c9",
           # 原文：（Green & Yang, 2009），這裡沒有算。
           "\uff08Green & Yang, 2009\uff09\uff0c\u9019\u88e1\u6c92\u6709\u7b97\u3002"),
    "\\omega = \\frac{(\\sum_i \\lambda_i)^2}{(\\sum_i \\lambda_i)^2 + \\sum_i \\psi_i}",
    # 原文：單指標信度校正（single-indicator reliability correction, SI; Savalei, 2019）
    "\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08single-indicator reliability correction, SI; Savalei, 2019\uff09",
    # 原文：能力值含有誤差，當預測變項放進迴歸或結構方程模式（structural equation modeling, SEM）時，
    paste0("\u80fd\u529b\u503c\u542b\u6709\u8aa4\u5dee\uff0c\u7576\u9810\u6e2c\u8b8a\u9805\u653e\u9032\u8ff4\u6b78\u6216\u7d50\u69cb\u65b9\u7a0b\u6a21\u5f0f\uff08structural equation modeling, SEM\uff09\u6642\uff0c",
           # 原文：係數會被低估（Cole & Preacher, 2014）。SI 把每一波的能力值當作潛在變項的唯一指標，
           "\u4fc2\u6578\u6703\u88ab\u4f4e\u4f30\uff08Cole & Preacher, 2014\uff09\u3002SI \u628a\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u7576\u4f5c\u6f5b\u5728\u8b8a\u9805\u7684\u552f\u4e00\u6307\u6a19\uff0c",
           # 原文：負荷固定為 1，誤差變異數固定為（1 − 估計能力值的信度）× 能力值的變異數，就是表裡的 error_var 欄。
           "\u8ca0\u8377\u56fa\u5b9a\u70ba 1\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\uff081 \u2212 \u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff09\u00d7 \u80fd\u529b\u503c\u7684\u8b8a\u7570\u6578\uff0c\u5c31\u662f\u8868\u88e1\u7684 error_var \u6b04\u3002"),
    "\\mathrm{Var}(e) = (1 - \\rho_B)\\,\\mathrm{Var}(\\hat{\\theta}^{WLE})",
    # 原文：未加權與加權適配均方（outfit and infit mean square; Wright & Masters, 1982）
    "\u672a\u52a0\u6b0a\u8207\u52a0\u6b0a\u9069\u914d\u5747\u65b9\uff08outfit and infit mean square; Wright & Masters, 1982\uff09",
    # 原文：題目和模式合不合，期望值是 1。\\(E_{ij}\\) 是模式預期的得分，\\(W_{ij}\\) 是它的變異數。
    paste0("\u984c\u76ee\u548c\u6a21\u5f0f\u5408\u4e0d\u5408\uff0c\u671f\u671b\u503c\u662f 1\u3002\\(E_{ij}\\) \u662f\u6a21\u5f0f\u9810\u671f\u7684\u5f97\u5206\uff0c\\(W_{ij}\\) \u662f\u5b83\u7684\u8b8a\u7570\u6578\u3002",
           # 原文：outfit 是每個人標準化殘差平方的平均，離題目很遠的人一個意外作答就會拉高它；
           "outfit \u662f\u6bcf\u500b\u4eba\u6a19\u6e96\u5316\u6b98\u5dee\u5e73\u65b9\u7684\u5e73\u5747\uff0c\u96e2\u984c\u76ee\u5f88\u9060\u7684\u4eba\u4e00\u500b\u610f\u5916\u4f5c\u7b54\u5c31\u6703\u62c9\u9ad8\u5b83\uff1b",
           # 原文：infit 是殘差平方的總和除以 \\(W_{ij}\\) 的總和，能力接近題目難度的人影響最大。
           "infit \u662f\u6b98\u5dee\u5e73\u65b9\u7684\u7e3d\u548c\u9664\u4ee5 \\(W_{ij}\\) \u7684\u7e3d\u548c\uff0c\u80fd\u529b\u63a5\u8fd1\u984c\u76ee\u96e3\u5ea6\u7684\u4eba\u5f71\u97ff\u6700\u5927\u3002",
           # 原文：0.6–1.4 是量表題適配的範圍（Wright & Linacre, 1994）。
           "0.6\u20131.4 \u662f\u91cf\u8868\u984c\u9069\u914d\u7684\u7bc4\u570d\uff08Wright & Linacre, 1994\uff09\u3002"),
    paste0("\\text{outfit}_i = \\frac{1}{N} \\sum_j \\frac{(X_{ij} - E_{ij})^2}{W_{ij}}, \\qquad ",
           "\\text{infit}_i = \\frac{\\sum_j (X_{ij} - E_{ij})^2}{\\sum_j W_{ij}}"),
    # 原文：共同題與同時校準（common items, concurrent calibration; Kolen & Brennan, 2014）
    "\u5171\u540c\u984c\u8207\u540c\u6642\u6821\u6e96\uff08common items, concurrent calibration; Kolen & Brennan, 2014\uff09",
    # 原文：每一波都有的題是共同題。各波的作答放在一起同時校準，共同題把各波次接在同一把量尺上，建議至少 3 題。
    "\u6bcf\u4e00\u6ce2\u90fd\u6709\u7684\u984c\u662f\u5171\u540c\u984c\u3002\u5404\u6ce2\u7684\u4f5c\u7b54\u653e\u5728\u4e00\u8d77\u540c\u6642\u6821\u6e96\uff0c\u5171\u540c\u984c\u628a\u5404\u6ce2\u6b21\u63a5\u5728\u540c\u4e00\u628a\u91cf\u5c3a\u4e0a\uff0c\u5efa\u8b70\u81f3\u5c11 3 \u984c\u3002",
    NA,
    # 原文：差異試題功能（differential item functioning, DIF; Holland & Thayer, 1986）
    "\u5dee\u7570\u8a66\u984c\u529f\u80fd\uff08differential item functioning, DIF; Holland & Thayer, 1986\uff09",
    # 原文：同一題對能力相同的兩群人難度不同。本頁的「跨波穩定性」就是看共同題在兩個波次之間有沒有 DIF：
    paste0("\u540c\u4e00\u984c\u5c0d\u80fd\u529b\u76f8\u540c\u7684\u5169\u7fa4\u4eba\u96e3\u5ea6\u4e0d\u540c\u3002\u672c\u9801\u7684\u300c\u8de8\u6ce2\u7a69\u5b9a\u6027\u300d\u5c31\u662f\u770b\u5171\u540c\u984c\u5728\u5169\u500b\u6ce2\u6b21\u4e4b\u9593\u6709\u6c92\u6709 DIF\uff1a",
           # 原文：每一波各自用 CML 估計，先將同一題各步驟在兩波 \(a\)、\(b\) 的難度差取平均（題目層級 \(\bar{d}_i\)），
           "\u6bcf\u4e00\u6ce2\u5404\u81ea\u7528 CML \u4f30\u8a08\uff0c\u5148\u5c07\u540c\u4e00\u984c\u5404\u6b65\u9a5f\u5728\u5169\u6ce2 \\(a\\)\u3001\\(b\\) \u7684\u96e3\u5ea6\u5dee\u53d6\u5e73\u5747\uff08\u984c\u76ee\u5c64\u7d1a \\(\\bar{d}_i\\)\uff09\uff0c",
           # 原文：用 Wald z 檢定判斷是否達 .05 顯著；標「注意」代表該題整體難度跨波漂移。另附門檻（步驟）層級明細供檢視選項間距變化。
           "\u7528 Wald z \u6aa2\u5b9a\u5224\u65b7\u662f\u5426\u9054 .05 \u986f\u8457\uff1b\u6a19\u300c\u6ce8\u610f\u300d\u4ee3\u8868\u8a72\u984c\u6574\u9ad4\u96e3\u5ea6\u8de8\u6ce2\u6f02\u79fb\u3002\u53e6\u9644\u9580\u6abb\uff08\u6b65\u9a5f\uff09\u5c64\u7d1a\u660e\u7d30\u4f9b\u6aa2\u8996\u9078\u9805\u9593\u8ddd\u8b8a\u5316\u3002"),
    paste0("\\bar{d}_i = \\frac{1}{m_i} \\sum_{k=1}^{m_i} (\\hat{\\beta}_{ik}^{(b)} - \\hat{\\beta}_{ik}^{(a)}), \\qquad ",
           "z_i = \\frac{\\bar{d}_i}{SE(\\bar{d}_i)}"),
    # 原文：DIF 參考界線（0.43 與 0.64 logit; Holland & Thayer, 1986; Zwick, 2012）
    "DIF \u53c3\u8003\u754c\u7dda\uff080.43 \u8207 0.64 logit; Holland & Thayer, 1986; Zwick, 2012\uff09",
    # 原文：美國教育測驗服務中心（Educational Testing Service, ETS）以 Mantel–Haenszel 勝算比換算 delta 尺度，
    paste0("\u7f8e\u570b\u6559\u80b2\u6e2c\u9a57\u670d\u52d9\u4e2d\u5fc3\uff08Educational Testing Service, ETS\uff09\u4ee5 Mantel\u2013Haenszel \u52dd\u7b97\u6bd4\u63db\u7b97 delta \u5c3a\u5ea6\uff0c",
           # 原文：\(\alpha_{MH}\) 是兩群人得分勝算的比，取對數後在 Rasch / PCM（D = 1）下單位即為 logit，乘上 −2.35 換成 delta，
           "\\(\\alpha_{MH}\\) \u662f\u5169\u7fa4\u4eba\u5f97\u5206\u52dd\u7b97\u7684\u6bd4\uff0c\u53d6\u5c0d\u6578\u5f8c\u5728 Rasch / PCM\uff08D = 1\uff09\u4e0b\u55ae\u4f4d\u5373\u70ba logit\uff0c\u4e58\u4e0a \u22122.35 \u63db\u6210 delta\uff0c",
           # 原文：負號只決定方向。所以 1.0 delta ≈ 0.43 logit（圖上參考線）、1.5 delta ≈ 0.64 logit（本工具純化與「注意」標準）。
           "\u8ca0\u865f\u53ea\u6c7a\u5b9a\u65b9\u5411\u3002\u6240\u4ee5 1.0 delta \u2248 0.43 logit\uff08\u5716\u4e0a\u53c3\u8003\u7dda\uff09\u30011.5 delta \u2248 0.64 logit\uff08\u672c\u5de5\u5177\u7d14\u5316\u8207\u300c\u6ce8\u610f\u300d\u6a19\u6e96\uff09\u3002"),
    "\\Delta = -2.35 \\ln \\alpha_{MH}, \\qquad \\frac{1.0}{2.35} \\approx 0.43, \\qquad \\frac{1.5}{2.35} \\approx 0.64",
    # 原文：概似比檢定（likelihood-ratio test, LR; Andersen, 1973）
    "\u6982\u4f3c\u6bd4\u6aa2\u5b9a\uff08likelihood-ratio test, LR; Andersen, 1973\uff09",
    # 原文：全部的題在各波次的難度是否都一樣的整體檢定。樣本大時很小的差異也會顯著，所以只當參考。
    "\u5168\u90e8\u7684\u984c\u5728\u5404\u6ce2\u6b21\u7684\u96e3\u5ea6\u662f\u5426\u90fd\u4e00\u6a23\u7684\u6574\u9ad4\u6aa2\u5b9a\u3002\u6a23\u672c\u5927\u6642\u5f88\u5c0f\u7684\u5dee\u7570\u4e5f\u6703\u986f\u8457\uff0c\u6240\u4ee5\u53ea\u7576\u53c3\u8003\u3002",
    NA,
    # 原文：計分的起點（score origin）
    "\u8a08\u5206\u7684\u8d77\u9ede\uff08score origin\uff09",
    # 原文：1–4 計分或 0–3 計分的結果完全一樣：PCM 只看相鄰兩個分數之間的步驟（Masters, 1982）。
    paste0("1\u20134 \u8a08\u5206\u6216 0\u20133 \u8a08\u5206\u7684\u7d50\u679c\u5b8c\u5168\u4e00\u6a23\uff1aPCM \u53ea\u770b\u76f8\u9130\u5169\u500b\u5206\u6578\u4e4b\u9593\u7684\u6b65\u9a5f\uff08Masters, 1982\uff09\u3002",
           # 原文：全部的題要從同一個分數開始，反向題先反向計分。
           "\u5168\u90e8\u7684\u984c\u8981\u5f9e\u540c\u4e00\u500b\u5206\u6578\u958b\u59cb\uff0c\u53cd\u5411\u984c\u5148\u53cd\u5411\u8a08\u5206\u3002"),
    NA,
    # 原文：遺漏（missing data; Rubin, 1976）
    "\u907a\u6f0f\uff08missing data; Rubin, 1976\uff09",
    # 原文：空白不是 0 分。能力值只用受試者 \\(j\\) 有作答的題 \\(A_j\\) 估計，作答的題少時 SE 比較大。
    paste0("\u7a7a\u767d\u4e0d\u662f 0 \u5206\u3002\u80fd\u529b\u503c\u53ea\u7528\u53d7\u8a66\u8005 \\(j\\) \u6709\u4f5c\u7b54\u7684\u984c \\(A_j\\) \u4f30\u8a08\uff0c\u4f5c\u7b54\u7684\u984c\u5c11\u6642 SE \u6bd4\u8f03\u5927\u3002",
           # 原文：某一波沒有施測的題是設計造成的遺漏（missing by design）；跳過沒填的題則假設
           "\u67d0\u4e00\u6ce2\u6c92\u6709\u65bd\u6e2c\u7684\u984c\u662f\u8a2d\u8a08\u9020\u6210\u7684\u907a\u6f0f\uff08missing by design\uff09\uff1b\u8df3\u904e\u6c92\u586b\u7684\u984c\u5247\u5047\u8a2d",
           # 原文：沒作答和能力無關（missing at random, MAR）。問卷規定「沒填就是 0 分」時，先改成 0 再上傳。
           "\u6c92\u4f5c\u7b54\u548c\u80fd\u529b\u7121\u95dc\uff08missing at random, MAR\uff09\u3002\u554f\u5377\u898f\u5b9a\u300c\u6c92\u586b\u5c31\u662f 0 \u5206\u300d\u6642\uff0c\u5148\u6539\u6210 0 \u518d\u4e0a\u50b3\u3002"),
    "L(\\theta_j) = \\prod_{i \\in A_j} P(X_{ij} \\mid \\theta_j)",
    # 原文：n、pvalue、rir（item p-value, item–rest correlation; Crocker & Algina, 1986）
    "n\u3001pvalue\u3001rir\uff08item p-value, item\u2013rest correlation; Crocker & Algina, 1986\uff09",
    # 原文：n：算適配的列數（滿分和 0 分的列不算）。pvalue：平均得分 ÷ 滿分（item p-value）。
    paste0("n\uff1a\u7b97\u9069\u914d\u7684\u5217\u6578\uff08\u6eff\u5206\u548c 0 \u5206\u7684\u5217\u4e0d\u7b97\uff09\u3002pvalue\uff1a\u5e73\u5747\u5f97\u5206 \u00f7 \u6eff\u5206\uff08item p-value\uff09\u3002",
           # 原文：rir：這題和其他題總分的相關（item–rest correlation），太低（< .2）值得看一下。
           "rir\uff1a\u9019\u984c\u548c\u5176\u4ed6\u984c\u7e3d\u5206\u7684\u76f8\u95dc\uff08item\u2013rest correlation\uff09\uff0c\u592a\u4f4e\uff08< .2\uff09\u503c\u5f97\u770b\u4e00\u4e0b\u3002"),
    NA,
    # 原文：潛在成長模式（latent growth model, LGM; Bollen & Curran, 2006）
    "\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08latent growth model, LGM; Bollen & Curran, 2006\uff09",
    # 原文：把每個人各波的分數看成一條線：截距 i 是時間為 0 時的平均，斜率 s 是時間每增加 1 的平均成長；
    paste0("\u628a\u6bcf\u500b\u4eba\u5404\u6ce2\u7684\u5206\u6578\u770b\u6210\u4e00\u689d\u7dda\uff1a\u622a\u8ddd i \u662f\u6642\u9593\u70ba 0 \u6642\u7684\u5e73\u5747\uff0c\u659c\u7387 s \u662f\u6642\u9593\u6bcf\u589e\u52a0 1 \u7684\u5e73\u5747\u6210\u9577\uff1b",
           # 原文：i、s 的變異數表示每個人的起點與成長速度差多少。分數當依變項時，測量誤差進到每一波的殘差，不用校正。
           "i\u3001s \u7684\u8b8a\u7570\u6578\u8868\u793a\u6bcf\u500b\u4eba\u7684\u8d77\u9ede\u8207\u6210\u9577\u901f\u5ea6\u5dee\u591a\u5c11\u3002\u5206\u6578\u7576\u4f9d\u8b8a\u9805\u6642\uff0c\u6e2c\u91cf\u8aa4\u5dee\u9032\u5230\u6bcf\u4e00\u6ce2\u7684\u6b98\u5dee\uff0c\u4e0d\u7528\u6821\u6b63\u3002"),
    NA,
    # 原文：自我迴歸潛在軌跡模式（autoregressive latent trajectory, ALT; Bollen & Curran, 2004）
    "\u81ea\u6211\u8ff4\u6b78\u6f5b\u5728\u8ecc\u8de1\u6a21\u5f0f\uff08autoregressive latent trajectory, ALT; Bollen & Curran, 2004\uff09",
    # 原文：三波以上時，si.R 用只留截距的版本：trait 是每個人穩定的個別差異，扣掉 trait 之後，前一波預測後一波（f2 ~ r*f1…）。
    # 原文：三波以上時，si.R \u7528\u53ea\u7559\u622a\u8ddd\u7684\u7248\u672c\uff1atrait \u662f\u6bcf\u500b\u4eba\u7a69\u5b9a\u7684\u500b\u5225\u5dee\u7570\uff0c\u6263\u6389 trait \u4e4b\u5f8c\uff0c\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff08f2 ~ r*f1\u2026\uff09\u3002
    paste0("\u4e09\u6ce2\u4ee5\u4e0a\u6642\uff0csi.R \u7528\u53ea\u7559\u622a\u8ddd\u7684\u7248\u672c\uff1atrait \u662f\u6bcf\u500b\u4eba\u7a69\u5b9a\u7684\u500b\u5225\u5dee\u7570\uff0c\u6263\u6389 trait \u4e4b\u5f8c\uff0c\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff08f2 ~ r*f1\u2026\uff09\u3002",
           # 原文：不用 SI 校正時，這個係數會被測量誤差低估。
           "\u4e0d\u7528 SI \u6821\u6b63\u6642\uff0c\u9019\u500b\u4fc2\u6578\u6703\u88ab\u6e2c\u91cf\u8aa4\u5dee\u4f4e\u4f30\u3002"),
    NA,
    # 原文：全訊息最大概似（full information maximum likelihood, FIML; Enders & Bandalos, 2001）
    "\u5168\u8a0a\u606f\u6700\u5927\u6982\u4f3c\uff08full information maximum likelihood, FIML; Enders & Bandalos, 2001\uff09",
    # 原文：某一波沒來的人照樣放進模式，用他有的波次估計，不必刪掉整個人。lavaan 寫 missing = \"fiml\"。
    "\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7167\u6a23\u653e\u9032\u6a21\u5f0f\uff0c\u7528\u4ed6\u6709\u7684\u6ce2\u6b21\u4f30\u8a08\uff0c\u4e0d\u5fc5\u522a\u6389\u6574\u500b\u4eba\u3002lavaan \u5beb missing = \"fiml\"\u3002",
    NA,
    # 原文：能力值的單位與標準誤（WLE、logit、SE）
    "\u80fd\u529b\u503c\u7684\u55ae\u4f4d\u8207\u6a19\u6e96\u8aa4\uff08WLE\u3001logit\u3001SE\uff09",
    # 原文：表裡的能力值是 WLE（每個人每一波一個值），單位是 logit；SE 是它的標準誤，題目少、滿分或 0 分時比較大。完整的定義在簡易模式的名詞小辭典。
    "\u8868\u88e1\u7684\u80fd\u529b\u503c\u662f WLE\uff08\u6bcf\u500b\u4eba\u6bcf\u4e00\u6ce2\u4e00\u500b\u503c\uff09\uff0c\u55ae\u4f4d\u662f logit\uff1bSE \u662f\u5b83\u7684\u6a19\u6e96\u8aa4\uff0c\u984c\u76ee\u5c11\u3001\u6eff\u5206\u6216 0 \u5206\u6642\u6bd4\u8f03\u5927\u3002\u5b8c\u6574\u7684\u5b9a\u7fa9\u5728\u7c21\u6613\u6a21\u5f0f\u7684\u540d\u8a5e\u5c0f\u8fad\u5178\u3002",
    NA
  ) |>
    dplyr::mutate(page = ifelse(grepl(KITSUI_TESTINFO_TERMS, .data$term), "testinfo", "simple"))
}

# 名詞小辭典裡放在「測驗資訊」分頁的名詞（其他的放在簡易模式）：每個名詞只在一頁
KITSUI_TESTINFO_TERMS <- paste("floor and ceiling", "reliability of the WLE", "separation reliability",
                               "coefficient alpha", "omega total", "single-indicator", "latent growth",
                               "full information", "Flora & Curran", "autoregressive latent trajectory", "WLE\u3001logit\u3001SE", sep = "|")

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
#'
#' 照 mentor-writing 的寫作準則：淺語、短鏈、零基（術語第一次出現時說明）、倒三角；
#' 方法段落一段一個重點：模式與設計、估計、適配、跨波穩定性、計分。
#' @return list：zh、en（各是段落的字串向量）、refs（用到的文獻）
#' @noRd
kitsui_simple_method <- function(res) {
  prep <- res$prep
  st <- res$stability
  multi <- prep$has_wave && length(prep$waves) > 1
  # 原文：、
  zh_list <- \(x) paste(x, collapse = "\u3001")
  # 中文的題名（常是一整句）加「」，和句子分開
  # 原文：「 | 」
  q <- \(x) ifelse(grepl("\\p{Han}", x, perl = TRUE), paste0("\u300c", x, "\u300d"), x)
  zh_items <- \(x) zh_list(q(x))
  en_list <- \(x) if (length(x) < 3) paste(x, collapse = " and ") else
    paste0(paste(utils::head(x, -1), collapse = ", "), ", and ", utils::tail(x, 1))
  num <- kitDesign::kit_num
  words <- \(w) \(n) ifelse(n >= 1 & n <= 10, w[pmin(pmax(n, 1), 10)], paste0(" ", n, " "))
  # 原文：一 | 兩 | 三 | 四 | 五 | 六 | 七 | 八 | 九 | 十
  zh_n <- words(c("\u4e00", "\u5169", "\u4e09", "\u56db", "\u4e94", "\u516d", "\u4e03", "\u516b", "\u4e5d", "\u5341"))
  en_n <- \(n) trimws(words(c("one", "two", "three", "four", "five", "six", "seven", "eight",
                              "nine", "ten"))(n))
  n_items <- ncol(prep$X)
  n_people <- num(length(unique(prep$persons$id)))

  # 1 模式與設計
  groups <- kitsui_simple_design_groups(prep)
  design_zh <- if (multi) c(
    # 原文：%s 作答 %s %s題
    paste0(paste(sprintf("%s \u4f5c\u7b54 %s %s\u984c", purrr::map_chr(groups$waves, zh_list),
                         purrr::map_chr(strsplit(groups$items, ", ", fixed = TRUE), zh_items),
                         # 原文：，
                         zh_n(groups$n_items)), collapse = "\uff0c"),
           # 原文：，其中 %s %s個波次都有，是共同題。
           sprintf("\uff0c\u5176\u4e2d %s %s\u500b\u6ce2\u6b21\u90fd\u6709\uff0c\u662f\u5171\u540c\u984c\u3002", zh_items(prep$common),
                   zh_n(length(prep$waves)))),
    # 原文：某一波沒有施測的題當作設計造成的遺漏，共同題把各波次接在同一把量尺上（Kolen & Brennan, 2014）。
    "\u67d0\u4e00\u6ce2\u6c92\u6709\u65bd\u6e2c\u7684\u984c\u7576\u4f5c\u8a2d\u8a08\u9020\u6210\u7684\u907a\u6f0f\uff0c\u5171\u540c\u984c\u628a\u5404\u6ce2\u6b21\u63a5\u5728\u540c\u4e00\u628a\u91cf\u5c3a\u4e0a\uff08Kolen & Brennan, 2014\uff09\u3002"
  )
  design_en <- if (multi) c(
    paste0(paste(sprintf("in %s, persons answered %s (%s items)",
                         purrr::map_chr(groups$waves, en_list),
                         purrr::map_chr(strsplit(groups$items, ", "), en_list),
                         en_n(groups$n_items)), collapse = ", and "), ".") |>
      (\(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2)))(),
    sprintf(paste0("Items %s were given in all %s waves and served as common items. ",
                   "Items not given in a wave were treated as missing by design, and the common ",
                   "items put all waves on one scale (Kolen & Brennan, 2014)."),
            en_list(prep$common), en_n(length(prep$waves)))
  )
  data_zh <- c(
    # 原文：沒有作答不當作 0 分。能力值只用有作答的題估計（missing at random, MAR; Rubin, 1976）。
    "\u6c92\u6709\u4f5c\u7b54\u4e0d\u7576\u4f5c 0 \u5206\u3002\u80fd\u529b\u503c\u53ea\u7528\u6709\u4f5c\u7b54\u7684\u984c\u4f30\u8a08\uff08missing at random, MAR; Rubin, 1976\uff09\u3002",
    # 原文：代表遺漏的代碼（%s）當作沒有作答。
    if (prep$n_coded > 0) sprintf("\u4ee3\u8868\u907a\u6f0f\u7684\u4ee3\u78bc\uff08%s\uff09\u7576\u4f5c\u6c92\u6709\u4f5c\u7b54\u3002", zh_list(prep$codes)),
    # 原文：%s 有分數類別沒有人得到，沒有放進分析。
    if (nrow(prep$dropped) > 0) sprintf("%s \u6709\u5206\u6578\u985e\u5225\u6c92\u6709\u4eba\u5f97\u5230\uff0c\u6c92\u6709\u653e\u9032\u5206\u6790\u3002",
                                        zh_items(prep$dropped$item_id))
  )
  data_en <- c(
    "Unanswered items were not scored as 0. Each ability used only the answered items (missing at random, MAR; Rubin, 1976).",
    if (prep$n_coded > 0) sprintf("The missing-value codes (%s) were treated as missing.",
                                  en_list(prep$codes)),
    if (nrow(prep$dropped) > 0) sprintf("Item(s) %s %s left out because no one had one of the scores.",
                                        en_list(prep$dropped$item_id),
                                        if (nrow(prep$dropped) == 1) "was" else "were")
  )
  # 各題的計分範圍（照資料裡的原始分數）
  top <- apply(prep$X, 2, max, na.rm = TRUE) + prep$shift
  low <- prep$shift
  top_txt <- if (length(unique(top)) == 1) as.character(top[1]) else
    # 原文：%d–%d
    sprintf("%d\u2013%d", min(top), max(top))
  # 原文：各題的得分是 %d 到 %s 分%s。
  score_zh <- sprintf("\u5404\u984c\u7684\u5f97\u5206\u662f %d \u5230 %s \u5206%s\u3002", low, top_txt,
                      # 原文：，計算時都減 %d，從 0 分開始
                      if (low > 0) sprintf("\uff0c\u8a08\u7b97\u6642\u90fd\u6e1b %d\uff0c\u5f9e 0 \u5206\u958b\u59cb", low) else "")
  score_en <- sprintf("Item scores ranged from %d to %s%s.", low, top_txt,
                      if (low > 0) sprintf(" and were lowered by %d to start at 0", low) else "")
  # 原文：在%s個波次（%s）
  where_zh <- if (prep$has_wave) sprintf("\u5728%s\u500b\u6ce2\u6b21\uff08%s\uff09", zh_n(length(prep$waves)),
                                         zh_list(prep$waves)) else ""
  where_en <- if (prep$has_wave) sprintf(" in %s waves (%s)", en_n(length(prep$waves)),
                                         en_list(prep$waves)) else ""
  p1_zh <- paste0(
    if (prep$has_wave && length(prep$waves) > 1) {
      # 原文：本研究採用部分計分模式（partial credit model, PCM; Masters, 1982）同時校準 %d 題%s的題目參數，並估計 %s 人在各波次的能力參數。
      sprintf("\u672c\u7814\u7a76\u63a1\u7528\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\uff08partial credit model, PCM; Masters, 1982\uff09\u540c\u6642\u6821\u6e96 %d \u984c%s\u7684\u984c\u76ee\u53c3\u6578\uff0c\u4e26\u4f30\u8a08 %s \u4eba\u5728\u5404\u6ce2\u6b21\u7684\u80fd\u529b\u53c3\u6578\u3002",
              n_items, where_zh, n_people)
    } else {
      # 原文：本研究採用部分計分模式（partial credit model, PCM; Masters, 1982）同時校準 %d 題的題目參數，並估計 %s 人的能力參數。
      sprintf("\u672c\u7814\u7a76\u63a1\u7528\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\uff08partial credit model, PCM; Masters, 1982\uff09\u540c\u6642\u6821\u6e96 %d \u984c\u7684\u984c\u76ee\u53c3\u6578\uff0c\u4e26\u4f30\u8a08 %s \u4eba\u7684\u80fd\u529b\u53c3\u6578\u3002",
              n_items, n_people)
    },
    score_zh,
    paste0(design_zh, collapse = ""), paste0(data_zh, collapse = "")
  )
  p1_en <- paste(c(
    if (prep$has_wave && length(prep$waves) > 1) {
      sprintf("We used the partial credit model (PCM; Masters, 1982) to concurrently calibrate the parameters of %s items%s and to estimate the abilities of %s persons in each wave.",
              en_n(n_items), where_en, n_people)
    } else {
      sprintf("We used the partial credit model (PCM; Masters, 1982) to concurrently calibrate the parameters of %s items and to estimate the abilities of %s persons.",
              en_n(n_items), n_people)
    },
    score_en, design_en, data_en
  ), collapse = " ")

  # 2 估計與信度：估計能力值的信度（定義在名詞小辭典）；地板或天花板超過 15% 的波次點名
  rl <- res$reliability
  r2 <- \(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))
  span <- \(x, zh = TRUE) {
    x <- x[!is.na(x)]
    if (length(x) == 0) return(NA_character_)
    if (length(x) == 1 || isTRUE(all.equal(min(x), max(x)))) return(r2(x[1]))
    # 原文：%s 到 %s
    if (zh) sprintf("%s \u5230 %s", r2(min(x)), r2(max(x))) else sprintf("%s to %s", r2(min(x)), r2(max(x)))
  }
  many <- nrow(rl) > 1
  # 原文：到 | 在  |  之間 | 是 
  verb_zh <- \(x) if (many && grepl("\u5230", x)) paste0("\u5728 ", x, " \u4e4b\u9593") else paste0("\u662f ", x)
  verb_en <- \(x) if (many && grepl("to", x)) paste0("ranged from ", x) else paste0("was ", x)
  named <- nzchar(rl$wave)
  low <- !is.na(rl$ability_rel) & rl$ability_rel < 0.5
  cut <- KITSUI_SIMPLE_EXTREME_CUT
  pct <- kitsui_pct
  ext_zh <- c(
    # 原文：%s有 %s 的人滿分
    sprintf("%s\u6709 %s \u7684\u4eba\u6eff\u5206", ifelse(named, paste0(rl$wave, " "), ""), pct(rl$ceiling))[rl$ceiling > cut],
    # 原文：%s有 %s 的人 0 分
    sprintf("%s\u6709 %s \u7684\u4eba 0 \u5206", ifelse(named, paste0(rl$wave, " "), ""), pct(rl$floor))[rl$floor > cut]
  )
  ext_en <- c(
    sprintf("%s of the persons%s had a perfect score", pct(rl$ceiling), ifelse(named, paste0(" in ", rl$wave), ""))[rl$ceiling > cut],
    sprintf("%s of the persons%s had a zero score", pct(rl$floor), ifelse(named, paste0(" in ", rl$wave), ""))[rl$floor > cut]
  )
  rel_zh <- paste0(
    if (!is.na(span(rl$ability_rel))) sprintf(
      # 原文：%s能力值的信度（reliability of the WLE; Bechger et al., 2003）%s，由題目參數與資料估計的能力平均數、變異數算出，不需要重測資料。
      "%s\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff08reliability of the WLE; Bechger et al., 2003\uff09%s\uff0c\u7531\u984c\u76ee\u53c3\u6578\u8207\u8cc7\u6599\u4f30\u8a08\u7684\u80fd\u529b\u5e73\u5747\u6578\u3001\u8b8a\u7570\u6578\u7b97\u51fa\uff0c\u4e0d\u9700\u8981\u91cd\u6e2c\u8cc7\u6599\u3002",
      # 原文：各波次
      if (many) "\u5404\u6ce2\u6b21" else "", verb_zh(span(rl$ability_rel))),
    # 原文：%s，超過 15%%，能力值在那一端被壓扁，信度無法校正這個偏誤，結果應保守解讀。
    if (length(ext_zh) > 0) sprintf("%s\uff0c\u8d85\u904e 15%%\uff0c\u80fd\u529b\u503c\u5728\u90a3\u4e00\u7aef\u88ab\u58d3\u6241\uff0c\u4fe1\u5ea6\u7121\u6cd5\u6821\u6b63\u9019\u500b\u504f\u8aa4\uff0c\u7d50\u679c\u61c9\u4fdd\u5b88\u89e3\u8b80\u3002", zh_list(ext_zh)),
    # 原文：%s信度低於 .50，個人分數要小心解釋。
    if (any(low)) sprintf("%s\u4fe1\u5ea6\u4f4e\u65bc .50\uff0c\u500b\u4eba\u5206\u6578\u8981\u5c0f\u5fc3\u89e3\u91cb\u3002",
                          # 原文： 的
                          if (any(named[low])) paste0(zh_list(rl$wave[low]), " \u7684") else "")
  )
  rel_en <- paste0(
    if (!is.na(span(rl$ability_rel, FALSE))) sprintf(
      "The reliability of the abilities (the reliability of the WLE; Bechger et al., 2003), computed from the item parameters and the ability mean and variance estimated from the data, with no retest data needed, %s%s. ",
      verb_en(span(rl$ability_rel, FALSE)), if (many) " across waves" else ""),
    if (length(ext_en) > 0) sprintf("%s, more than 15%%, so the abilities were compressed at that end, a bias no reliability corrects, and the results should be read with care. ",
                                    en_list(ext_en) |> (\(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2)))()),
    if (any(low)) sprintf("The reliability was below .50%s. ",
                          if (any(named[low])) paste0(" in ", en_list(rl$wave[low])) else "")
  )
  p2_zh <- paste0(
    # 原文：題目參數採用條件最大概似法（conditional maximum likelihood, CML; Andersen, 1970）估計，
    "\u984c\u76ee\u53c3\u6578\u63a1\u7528\u689d\u4ef6\u6700\u5927\u6982\u4f3c\u6cd5\uff08conditional maximum likelihood, CML; Andersen, 1970\uff09\u4f30\u8a08\uff0c",
    # 原文：能力值用加權概似估計式（weighted likelihood estimator, WLE; Warm, 1989）估計。
    "\u80fd\u529b\u503c\u7528\u52a0\u6b0a\u6982\u4f3c\u4f30\u8a08\u5f0f\uff08weighted likelihood estimator, WLE; Warm, 1989\uff09\u4f30\u8a08\u3002",
    rel_zh
  )
  p2_en <- paste0(
    "Item parameters were estimated by conditional maximum likelihood (CML; Andersen, 1970) and ",
    "abilities by the weighted likelihood estimator (WLE; Warm, 1989). ",
    trimws(rel_en)
  )

  # 3 適配
  misfit <- res$fit$item_id[res$fit$flag != "ok"]
  rng <- \(x) sprintf("%.2f", range(x, na.rm = TRUE))
  infit <- rng(res$fit$infit)
  outfit <- rng(res$fit$outfit)
  p3_zh <- paste0(
    # 原文：題目適配用未加權與加權適配均方（outfit and infit mean square; Wright & Masters, 1982）檢查，
    "\u984c\u76ee\u9069\u914d\u7528\u672a\u52a0\u6b0a\u8207\u52a0\u6b0a\u9069\u914d\u5747\u65b9\uff08outfit and infit mean square; Wright & Masters, 1982\uff09\u6aa2\u67e5\uff0c",
    # 原文：infit 在 %s 到 %s，outfit 在 %s 到 %s，
    sprintf("infit \u5728 %s \u5230 %s\uff0coutfit \u5728 %s \u5230 %s\uff0c", infit[1], infit[2], outfit[1], outfit[2]),
    # 原文：都在量表題的適配範圍 0.6 到 1.4 之內（Wright & Linacre, 1994）。
    if (length(misfit) == 0) "\u90fd\u5728\u91cf\u8868\u984c\u7684\u9069\u914d\u7bc4\u570d 0.6 \u5230 1.4 \u4e4b\u5167\uff08Wright & Linacre, 1994\uff09\u3002" else
      # 原文：%s 超出量表題的適配範圍 0.6 到 1.4（Wright & Linacre, 1994）。
      sprintf("%s \u8d85\u51fa\u91cf\u8868\u984c\u7684\u9069\u914d\u7bc4\u570d 0.6 \u5230 1.4\uff08Wright & Linacre, 1994\uff09\u3002", zh_items(misfit))
  )
  p3_en <- paste0(
    sprintf("Item fit was checked with the outfit and infit mean squares (Wright & Masters, 1982). Infit ranged from %s to %s and outfit from %s to %s. ",
            infit[1], infit[2], outfit[1], outfit[2]),
    if (length(misfit) == 0) "All items were within 0.6 to 1.4, the range for rating scale items (Wright & Linacre, 1994)." else
      sprintf("%s fell outside 0.6 to 1.4, the range for rating scale items (Wright & Linacre, 1994).", en_list(misfit))
  )

  # 4 共同題跨波穩定性（推導在名詞小辭典，這裡只寫做法、標準與結果）
  p4_zh <- p4_en <- NULL
  if (!is.null(st)) {
    big <- \(items) purrr::map_chr(items, \(it) {
      src <- if (!is.null(st$item_pairs)) st$item_pairs else st$steps
      s <- src[src$item_id == it & src$flag, ]
      s <- s[which.max(abs(s$diff)), ]
      sprintf("%s|%s|%s|%.2f", it, s$group_1, s$group_2, abs(s$diff))
    }) |> strsplit("|", fixed = TRUE)
    split <- prep$split
    split_zh <- purrr::imap_chr(split, \(w, it) {
      meta <- prep$split_meta[[it]]
      if (!is.null(meta) && identical(meta$mode, "all")) {
        # 原文：%s 跨波不穩定，因此在各波次（%s）獨立估計（%s），不再作為共同題（Kolen & Brennan, 2014）。
        sprintf("%s \u8de8\u6ce2\u4e0d\u7a69\u5b9a\uff0c\u56e0\u6b64\u5728\u5404\u6ce2\u6b21\uff08%s\uff09\u7368\u7acb\u4f30\u8a08\uff08%s\uff09\uff0c\u4e0d\u518d\u4f5c\u70ba\u5171\u540c\u984c\uff08Kolen & Brennan, 2014\uff09\u3002",
                q(it), zh_list(w), zh_items(meta$cols))
      } else {
        # 原文：%s 在 %s 不穩定，所以把它在 %s 的作答當作另一題（%s），不再用來連結 %s（Kolen & Brennan, 2014）。
        sprintf("%s \u5728 %s \u4e0d\u7a69\u5b9a\uff0c\u6240\u4ee5\u628a\u5b83\u5728 %s \u7684\u4f5c\u7b54\u7576\u4f5c\u53e6\u4e00\u984c\uff08%s\uff09\uff0c\u4e0d\u518d\u7528\u4f86\u9023\u7d50 %s\uff08Kolen & Brennan, 2014\uff09\u3002",
                q(it), zh_list(w), zh_list(w), q(kitsui_simple_split_name(it, w)), zh_list(w))
      }
    })
    split_en <- purrr::imap_chr(split, \(w, it) {
      meta <- prep$split_meta[[it]]
      if (!is.null(meta) && identical(meta$mode, "all")) {
        sprintf(paste0(
          "Item %s was unstable across waves, so it was estimated separately in each wave (%s) ",
          "and no longer served as a common item (Kolen & Brennan, 2014)."),
          it, en_list(meta$cols))
      } else {
        sprintf(paste0(
          "Item %s was unstable in %s, so its responses there were estimated as a separate item (%s) ",
          "that did not link %s (Kolen & Brennan, 2014)."), it, en_list(w), kitsui_simple_split_name(it, w),
          en_list(w))
      }
    })
    # 原文：LR = %.2f，df = %d，p %s
    lr <- sprintf("LR = %.2f\uff0cdf = %d\uff0cp %s", st$lr$LR, st$lr$df, kitsui_simple_p_text(st$lr$p))
    lr_en <- sprintf("LR = %.2f, df = %d, p %s", st$lr$LR, st$lr$df, kitsui_simple_p_text(st$lr$p))
    flagged <- big(st$flagged)
    result_zh <- if (length(flagged) == 0) {
      # 原文：分開估計後， | 所有共同題都穩定。
      paste0(if (length(split) > 0) "\u5206\u958b\u4f30\u8a08\u5f8c\uff0c" else "", "\u6240\u6709\u5171\u540c\u984c\u90fd\u7a69\u5b9a\u3002")
    } else paste0(purrr::map_chr(flagged, \(f) sprintf(
      # 原文：%s 不穩定（%s 和 %s 之間差 %s logit），本研究保留這一題。
      "%s \u4e0d\u7a69\u5b9a\uff08%s \u548c %s \u4e4b\u9593\u5dee %s logit\uff09\uff0c\u672c\u7814\u7a76\u4fdd\u7559\u9019\u4e00\u984c\u3002", q(f[1]), f[2], f[3], f[4])), collapse = "")
    result_en <- if (length(flagged) == 0) {
      paste0(if (length(split) > 0) "After this, " else "", "all common items were stable.")
    } else paste(purrr::map_chr(flagged, \(f) sprintf(
      "Item %s was unstable (%s logits between %s and %s) and was kept.", f[1], f[4], f[2], f[3])),
      collapse = " ")
    p4_zh <- paste0(
      # 原文：共同題的跨波穩定性用差異試題功能（differential item functioning, DIF; Holland & Thayer, 1986）檢查：
      "\u5171\u540c\u984c\u7684\u8de8\u6ce2\u7a69\u5b9a\u6027\u7528\u5dee\u7570\u8a66\u984c\u529f\u80fd\uff08differential item functioning, DIF; Holland & Thayer, 1986\uff09\u6aa2\u67e5\uff1a",
      # 原文：各波次分開估計，以 Wald z 檢定比較兩兩波次每一題的平均難度（題目層級），並附帶門檻步驟明細。
      "\u5404\u6ce2\u6b21\u5206\u958b\u4f30\u8a08\uff0c\u4ee5 Wald z \u6aa2\u5b9a\u6bd4\u8f03\u5169\u5169\u6ce2\u6b21\u6bcf\u4e00\u984c\u7684\u5e73\u5747\u96e3\u5ea6\uff08\u984c\u76ee\u5c64\u7d1a\uff09\uff0c\u4e26\u9644\u5e36\u9580\u6abb\u6b65\u9a5f\u660e\u7d30\u3002",
      # 原文：差異至少 0.64 logit 且達 .05 顯著的題當作不穩定，對應美國教育測驗服務中心
      "\u5dee\u7570\u81f3\u5c11 0.64 logit \u4e14\u9054 .05 \u986f\u8457\u7684\u984c\u7576\u4f5c\u4e0d\u7a69\u5b9a\uff0c\u5c0d\u61c9\u7f8e\u570b\u6559\u80b2\u6e2c\u9a57\u670d\u52d9\u4e2d\u5fc3",
      # 原文：（Educational Testing Service, ETS）1.5 delta 換算值（Zwick, 2012）。
      "\uff08Educational Testing Service, ETS\uff091.5 delta \u63db\u7b97\u503c\uff08Zwick, 2012\uff09\u3002",
      paste0(split_zh, collapse = ""), result_zh,
      # 原文：概似比檢定（likelihood-ratio test, LR; Andersen, 1973）只當整體參考，%s。
      sprintf("\u6982\u4f3c\u6bd4\u6aa2\u5b9a\uff08likelihood-ratio test, LR; Andersen, 1973\uff09\u53ea\u7576\u6574\u9ad4\u53c3\u8003\uff0c%s\u3002", lr)
    )
    p4_en <- paste(c(
      "The stability of the common items across waves was checked as differential item functioning (DIF; Holland & Thayer, 1986):",
      "each wave was calibrated separately, and the mean item difficulty (item-level DIF, with step-level details reported alongside) was compared between every two waves with a Wald z test.",
      "An item was flagged as unstable when a difference was at least 0.64 logits and significant at .05 (corresponding to 1.5 delta on the Educational Testing Service, ETS, logit-converted scale; Zwick, 2012; a 0.43-logit reference line is shown alongside).",
      split_en, result_en,
      sprintf("Andersen's (1973) likelihood-ratio (LR) test was used only as an overall check, %s.", lr_en)
    ), collapse = " ")
  }

  # 5 計分時不用的題
  p5_zh <- if (length(res$exclude) > 0) sprintf(
    # 原文：計算能力值時不使用 %s。題目參數仍是全部題目一起估計的結果，所以能力值仍在同一把量尺上。
    "\u8a08\u7b97\u80fd\u529b\u503c\u6642\u4e0d\u4f7f\u7528 %s\u3002\u984c\u76ee\u53c3\u6578\u4ecd\u662f\u5168\u90e8\u984c\u76ee\u4e00\u8d77\u4f30\u8a08\u7684\u7d50\u679c\uff0c\u6240\u4ee5\u80fd\u529b\u503c\u4ecd\u5728\u540c\u4e00\u628a\u91cf\u5c3a\u4e0a\u3002",
    zh_items(res$exclude))
  p5_en <- if (length(res$exclude) > 0) sprintf(paste0(
    "Item%s %s %s not used to compute the abilities. The item parameters were still those of the joint ",
    "calibration of all items, so the abilities stayed on the same scale."),
    if (length(res$exclude) == 1) "" else "s", en_list(res$exclude),
    if (length(res$exclude) == 1) "was" else "were")

  keys <- c("masters", "kolen"[multi], "warm", "wright", "wright_masters", "rubin",
            "bechger"[any(!is.na(res$reliability$ability_rel))],
            "andersen1970",
            if (!is.null(st)) c("andersen", "holland", "zwick"))
  # 中文和中文之間不留空格（題名、波次名是中文時，例如「大一、大二 作答 我會…」）
  # 原文：(?<=[\\p{Han}、，。）])\\s+(?=[\\p{Han}（])
  zh <- gsub("(?<=[\\p{Han}\u3001\uff0c\u3002\uff09])\\s+(?=[\\p{Han}\uff08])", "", c(p1_zh, p2_zh, p3_zh, p4_zh, p5_zh),
             perl = TRUE)
  list(zh = zh, en = c(p1_en, p2_en, p3_en, p4_en, p5_en),
       refs = sort(unname(kitsui_simple_refs()[keys])))
}

# 文獻（kits 的版本跟著安裝的版本）
kitsui_simple_refs <- function() {
  c(KITSUI_SIMPLE_REFS, tsai = sprintf(paste0(
    "Tsai, J.-W. (2026a). kits: Psychometric tools for the Kids in Taiwan Developmental Scale ",
    "(R package version %s) [Computer software]. https://github.com/jiewenTsai/kits"),
    utils::packageVersion("kits")),
    tsai_ui = sprintf(paste0(
      "Tsai, J.-W. (2026b). kitsUI: Shiny User Interface for 'kits' (Version %s) [Computer software]. ",
      "https://github.com/jiewenTsai/kitsUI"), kitsui_version()))
}

# 原來的題號（分開估計的新題算回原來那一題）
kitsui_simple_base_items <- function(prep) {
  base <- colnames(prep$X)
  for (item in names(prep$split)) {
    base[base %in% kitsui_simple_split_cols(prep, item)] <- item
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
  combo_lines <- purrr::map2_chr(res$patterns$pattern_id %||% character(), combos,
                                 \(pid, ids) paste0("  ", kitsui_r(pid), " = ", kitsui_r(ids)))
  split_lines <- purrr::imap(prep$split, \(w, item) {
    meta <- prep$split_meta[[item]]
    if (!is.null(meta) && identical(meta$mode, "all")) {
      c(
        # 原文：# %s 各波獨立估計（不再當共同題；無 0 分時自動重歸 0）
        sprintf("# %s \u5404\u6ce2\u7368\u7acb\u4f30\u8a08\uff08\u4e0d\u518d\u7576\u5171\u540c\u984c\uff1b\u7121 0 \u5206\u6642\u81ea\u52d5\u91cd\u6b78 0\uff09", item),
        "w_split <- c(",
        kitsui_code_pack(kitsui_r(w), width = 70, indent = "  "),
        ")",
        "for (w in w_split) {",
        sprintf("  v <- ifelse(waves == w, X[, %s], NA)", kitsui_r(item)),
        "  v <- v - min(v, na.rm = TRUE)",
        "  X <- cbind(X, v)",
        sprintf('  colnames(X)[ncol(X)] <- paste0(%s, "_", w)', kitsui_r(item)),
        "}",
        sprintf("X <- X[, colnames(X) != %s, drop = FALSE]", kitsui_r(item))
      )
    } else {
      new <- kitsui_simple_split_name(item, w)
      # 原文：# %s 在 %s 當成另一題（%s） | 、
      c(sprintf("# %s \u5728 %s \u7576\u6210\u53e6\u4e00\u984c\uff08%s\uff09", item, paste(w, collapse = "\u3001"), new),
        sprintf("in_w <- waves %%in%% %s", kitsui_r(w)),
        sprintf("v <- ifelse(in_w, X[, %s], NA)", kitsui_r(item)),
        "v <- v - min(v, na.rm = TRUE)",
        "X <- cbind(X, v)",
        sprintf("colnames(X)[ncol(X)] <- %s", kitsui_r(new)),
        sprintf("X[in_w, %s] <- NA", kitsui_r(item)))
    }
  }) |>
    unlist(use.names = FALSE)
  c(
    "library(kits)",
    "library(dplyr)",
    "library(ggplot2)",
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
    "summary(item, data = X, type = \"fit\")$fit",
    if (has_wave && length(prep$waves) > 1) c(
      # 原文：# 共同題跨波穩定性（題目層級）：差異 >= 0.64 logit 且 |z| >= 1.96
      "# \u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff08\u984c\u76ee\u5c64\u7d1a\uff09\uff1a\u5dee\u7570 >= 0.64 logit \u4e14 |z| >= 1.96",
      "dif <- kits_dif(X, group = waves, item = item)",
      "dif$steps |>",
      "  summarise(diff = mean(diff), se = sqrt(sum(se^2)) / n(),",
      "            z = diff / se, .by = c(item_id, group_1, group_2)) |>",
      "  filter(abs(diff) >= 0.64, abs(z) >= 1.96)"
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
    "autoplot(item, type = \"wright\", scores = scores)",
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
      "v <- scores |>",
      "  left_join(visits, by = \"visit_id\") |>",
      "  transmute(theta, wave_m = time) |>",
      "  summary(by = \"wave_m\")",
      "autoplot(v$vertical, type = \"median\")"
    ),
    # 原文：# 分數對照表：每一種作答組合，原始分數 -> 能力值
    "# \u5206\u6578\u5c0d\u7167\u8868\uff1a\u6bcf\u4e00\u7a2e\u4f5c\u7b54\u7d44\u5408\uff0c\u539f\u59cb\u5206\u6578 -> \u80fd\u529b\u503c",
    "combos <- list(", paste0(combo_lines, c(rep(",", length(combo_lines) - 1), "")), ")",
    # 原文：# 所有組合一次算，用 pattern_id 對回（列的順序是 kits 排的）
    "# \u6240\u6709\u7d44\u5408\u4e00\u6b21\u7b97\uff0c\u7528 pattern_id \u5c0d\u56de\uff08\u5217\u7684\u9806\u5e8f\u662f kits \u6392\u7684\uff09",
    "design <- tibble::tibble(",
    "  pattern_id = rep(names(combos), lengths(combos)),",
    "  item_id = unlist(combos, use.names = FALSE)",
    ")",
    "score_table <- item |>",
    "  as.data.frame(what = \"raw_table\", design = design)"
  ) |>
    paste(collapse = "\n")
}

#' 成長模式的方法段落範本（中文、英文與文獻）：接在方法描述後面，由使用者自己貼
#' @noRd
kitsui_simple_growth_method <- function(n_waves = 4, times = seq_len(n_waves)) {
  # 兩波：成長模式無法辨識，用配對 t 檢定（和 growth.R 一樣）
  if (length(times) == 2) return(list(
    # 原文：兩波的能力值以配對 t 檢定比較（只有兩波，潛在成長模式無法辨識），只用兩波都有能力值的人。
    zh = "\u5169\u6ce2\u7684\u80fd\u529b\u503c\u4ee5\u914d\u5c0d t \u6aa2\u5b9a\u6bd4\u8f03\uff08\u53ea\u6709\u5169\u6ce2\uff0c\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u7121\u6cd5\u8fa8\u8b58\uff09\uff0c\u53ea\u7528\u5169\u6ce2\u90fd\u6709\u80fd\u529b\u503c\u7684\u4eba\u3002",
    en = "The abilities in the two waves were compared with a paired t test (a latent growth model is not identified with two waves), using the persons with an ability in both waves.",
    refs = character()
  ))
  coded <- times - 1
  # 原文：、
  times <- paste(coded, collapse = "\u3001")
  list(
    # 原文：各波次的能力值以潛在成長模式（latent growth model, LGM; Bollen & Curran, 2006）分析，
    zh = paste0("\u5404\u6ce2\u6b21\u7684\u80fd\u529b\u503c\u4ee5\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08latent growth model, LGM; Bollen & Curran, 2006\uff09\u5206\u6790\uff0c",
                # 原文：時間的係數是 %s，截距代表第一波的平均能力值，斜率代表每一波的平均成長。
                sprintf("\u6642\u9593\u7684\u4fc2\u6578\u662f %s\uff0c\u622a\u8ddd\u4ee3\u8868\u7b2c\u4e00\u6ce2\u7684\u5e73\u5747\u80fd\u529b\u503c\uff0c\u659c\u7387\u4ee3\u8868\u6bcf\u4e00\u6ce2\u7684\u5e73\u5747\u6210\u9577\u3002", times),
                # 原文：缺席的波次以全訊息最大概似法（full information maximum likelihood, FIML; Enders & Bandalos, 2001）處理，
                "\u7f3a\u5e2d\u7684\u6ce2\u6b21\u4ee5\u5168\u8a0a\u606f\u6700\u5927\u6982\u4f3c\u6cd5\uff08full information maximum likelihood, FIML; Enders & Bandalos, 2001\uff09\u8655\u7406\uff0c",
                # 原文：分析使用 R 套件 lavaan（Rosseel, 2012）。
                "\u5206\u6790\u4f7f\u7528 R \u5957\u4ef6 lavaan\uff08Rosseel, 2012\uff09\u3002"),
    en = paste0("The abilities across waves were analyzed with a latent growth model (LGM; Bollen & Curran, 2006), ",
                sprintf("with time coded %s, so the intercept is the mean ability in the first wave and the slope is the mean growth per wave. ",
                        paste(coded, collapse = ", ")),
                "Missed waves were handled by full information maximum likelihood (FIML; Enders & Bandalos, 2001), ",
                "with the R package lavaan (Rosseel, 2012)."),
    refs = sort(unname(KITSUI_SIMPLE_REFS[c("bollen", "enders", "rosseel2012")]))
  )
}

#' 單指標信度校正（SI）的方法段落範本：誤差變異數用 (1 − 估計能力值的信度) × Var(WLE)
#' @param rl res$reliability；有不做 SI 的波次（kitsui_si_free_rows()）時多一句說明
#' @noRd
kitsui_simple_si_method <- function(rl = NULL) {
  free <- if (!is.null(rl)) kitsui_si_free_rows(rl)
  note <- if (!is.null(free) && nrow(free) > 0) {
    avoid <- kitsui_simple_growth_avoid(rl)[paste0("ability_t", free$time)]
    last <- max(free$time) == max(rl$time[!is.na(rl$error_var)])
    cut <- KITSUI_SIMPLE_EXTREME_CUT
    why_en <- purrr::map_chr(seq_len(nrow(free)), \(k) paste(c(
      if (isTRUE(free$ceiling[k] > cut)) sprintf("%s at the maximum score", kitsui_pct(free$ceiling[k])),
      if (isTRUE(free$floor[k] > cut)) sprintf("%s at the minimum score", kitsui_pct(free$floor[k])),
      if (isTRUE(free$n_items[k] < 3)) sprintf("%d items", free$n_items[k])), collapse = ", "))
    # 原文：、 | ， | 這些波次 | 這一波
    list(zh = paste0(paste(avoid, collapse = "\u3001"), "\uff0c", if (nrow(free) > 1) "\u9019\u4e9b\u6ce2\u6b21" else "\u9019\u4e00\u6ce2",
                     # 原文：不做校正，測量誤差變異數由模式估計 | （最後一波的殘差和測量誤差分不開，合在一起估計） | 。
                     "\u4e0d\u505a\u6821\u6b63\uff0c\u6e2c\u91cf\u8aa4\u5dee\u8b8a\u7570\u6578\u7531\u6a21\u5f0f\u4f30\u8a08", if (last) "\uff08\u6700\u5f8c\u4e00\u6ce2\u7684\u6b98\u5dee\u548c\u6e2c\u91cf\u8aa4\u5dee\u5206\u4e0d\u958b\uff0c\u5408\u5728\u4e00\u8d77\u4f30\u8a08\uff09", "\u3002"),
         en = paste0(" For ", paste(sprintf("%s (%s)", free$wave, why_en), collapse = " and "),
                     ", the correction was not applied, and the measurement error variance was estimated by the model",
                     if (last) " (for the last wave, the residual and the measurement error cannot be separated, so they were estimated together)", "."))
  }
  # 三波以上時 si.R 是 ALT，例子和文獻寫 ALT；兩波時是前一波預測後一波
  alt <- is.null(rl) || sum(!is.na(rl$error_var)) >= 3
  list(
    # 原文：為避免能力值的測量誤差使路徑係數產生偏誤（Cole & Preacher, 2014），以能力值當預測變項時
    zh = paste0("\u70ba\u907f\u514d\u80fd\u529b\u503c\u7684\u6e2c\u91cf\u8aa4\u5dee\u4f7f\u8def\u5f91\u4fc2\u6578\u7522\u751f\u504f\u8aa4\uff08Cole & Preacher, 2014\uff09\uff0c\u4ee5\u80fd\u529b\u503c\u7576\u9810\u6e2c\u8b8a\u9805\u6642",
                # 原文：（例如只留截距的自我迴歸潛在軌跡模式中以前一波預測後一波；Bollen & Curran, 2004），
                if (alt) "\uff08\u4f8b\u5982\u53ea\u7559\u622a\u8ddd\u7684\u81ea\u6211\u8ff4\u6b78\u6f5b\u5728\u8ecc\u8de1\u6a21\u5f0f\u4e2d\u4ee5\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff1bBollen & Curran, 2004\uff09\uff0c" else
                  # 原文：（例如以前一波預測後一波），
                  "\uff08\u4f8b\u5982\u4ee5\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff09\uff0c",
                # 原文：採用單指標信度校正（Savalei, 2019），
                "\u63a1\u7528\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08Savalei, 2019\uff09\uff0c",
                # 原文：信度為估計能力值的信度（Bechger et al., 2003），由題目參數與該波的能力分布算出。
                "\u4fe1\u5ea6\u70ba\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff08Bechger et al., 2003\uff09\uff0c\u7531\u984c\u76ee\u53c3\u6578\u8207\u8a72\u6ce2\u7684\u80fd\u529b\u5206\u5e03\u7b97\u51fa\u3002", note$zh),
    en = paste0("To keep the measurement error of the abilities from biasing the path coefficients (Cole & Preacher, ",
                "2014), the single-indicator reliability correction (Savalei, 2019) was used when an ability was a ",
                if (alt) paste0("predictor (for example, one wave predicting the next in an autoregressive latent trajectory model ",
                                "with a random intercept only; Bollen & Curran, 2004). ") else
                  "predictor (for example, one wave predicting the next). ",
                "The reliability was that of the estimated ",
                "abilities (Bechger et al., 2003), computed from the item parameters and the ability distribution of ",
                "each wave.", note$en),
    refs = sort(unname(KITSUI_SIMPLE_REFS[c("cole", "savalei", "bechger", if (alt) "bollen_curran")]))
  )
}

#' si.R 裡不做 SI 的波次（rl 的列）：有 error_var 的波次三波以上，而且在不建議的波次裡
#' @noRd
kitsui_si_free_rows <- function(rl, avoid = kitsui_simple_growth_avoid(rl)) {
  rl <- rl[!is.na(rl$error_var), , drop = FALSE]
  if (nrow(rl) < 3) return(rl[0, , drop = FALSE])
  k <- match(names(avoid), paste0("ability_t", rl$time))
  rl[kitsui_si_free(nrow(rl), k[!is.na(k)]), , drop = FALSE]
}

#' SI 的 lavaan 語法：模式寫成一行一行（數字直接寫進去），上面的註解寫每個數字怎麼來的：
#' 誤差變異數 = (1 − 估計能力值的信度) × 這一波能力值的變異數，並附一行讓使用者自己核對。
#' 三波以上是只留截距的自我迴歸潛在軌跡模式（ALT; Bollen & Curran, 2004）；兩波是前一波預測後一波；
#' 一波只有 SI。不建議放進縱貫模式的波次不做 SI（誤差變異數自由估計），見 kitsui_si_free()
#' @param rl res$reliability（time、ability_rel、var_wle、error_var）
#' @param has_wave 有波次欄嗎（沒有時 scores.csv 的欄是 ability，不是 ability_t1）
#' @param avoid kitsui_simple_growth_avoid()
#' @noRd
kitsui_simple_si_code <- function(rl, has_wave = TRUE, avoid = character()) {
  rl <- rl[!is.na(rl$error_var), , drop = FALSE]
  cols <- if (has_wave) paste0("ability_t", rl$time) else "ability"
  n <- length(cols)
  f <- paste0("f", seq_len(n))
  k <- match(names(avoid), cols)
  k <- k[!is.na(k)]
  alt <- n >= 3
  free <- if (alt) kitsui_si_free(n, k) else integer()
  # 不做 SI 的波次：寫成註解說明；波數太少、不能另外估計時，照舊寫排除的做法
  # ALT 走到這裡只會是三波：改成自由估計會無法辨識，排除後不到三波，不能刪行了事
  how <- if (length(k) > 0 && length(free) == 0 && alt && length(k) >= n / 2) c(
    # 原文：# 一半以上的波次都不建議：照樣做 SI（這些波次都改成自由估計，
    "# \u4e00\u534a\u4ee5\u4e0a\u7684\u6ce2\u6b21\u90fd\u4e0d\u5efa\u8b70\uff1a\u7167\u6a23\u505a SI\uff08\u9019\u4e9b\u6ce2\u6b21\u90fd\u6539\u6210\u81ea\u7531\u4f30\u8a08\uff0c",
    # 原文：# 就等於沒有校正了）。論文裡說明這些波次的問題。
    "# \u5c31\u7b49\u65bc\u6c92\u6709\u6821\u6b63\u4e86\uff09\u3002\u8ad6\u6587\u88e1\u8aaa\u660e\u9019\u4e9b\u6ce2\u6b21\u7684\u554f\u984c\u3002"
  ) else if (length(k) > 0 && length(free) == 0 && alt) c(
    # 原文：# 只有三波，這一波不能改成自由估計（模式會無法辨識）；
    "# \u53ea\u6709\u4e09\u6ce2\uff0c\u9019\u4e00\u6ce2\u4e0d\u80fd\u6539\u6210\u81ea\u7531\u4f30\u8a08\uff08\u6a21\u5f0f\u6703\u7121\u6cd5\u8fa8\u8b58\uff09\uff1b",
    # 原文：# 排除它就只剩兩波，要改用兩波的模式（f2 ~ f1，沒有 trait）。
    "# \u6392\u9664\u5b83\u5c31\u53ea\u5269\u5169\u6ce2\uff0c\u8981\u6539\u7528\u5169\u6ce2\u7684\u6a21\u5f0f\uff08f2 ~ f1\uff0c\u6c92\u6709 trait\uff09\u3002"
  ) else if (length(k) > 0 && length(free) == 0) c(
    # 原文：# 例如排除 %s：刪掉含 %s 或 %s 的每一行。
    sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff1a\u522a\u6389\u542b %s \u6216 %s \u7684\u6bcf\u4e00\u884c\u3002", cols[k[1]], cols[k[1]], f[k[1]]),
    # 原文：# 排除中間的波次時，下一波改由前一個留下的波次預測。
    if (any(k < n)) "# \u6392\u9664\u4e2d\u9593\u7684\u6ce2\u6b21\u6642\uff0c\u4e0b\u4e00\u6ce2\u6539\u7531\u524d\u4e00\u500b\u7559\u4e0b\u7684\u6ce2\u6b21\u9810\u6e2c\u3002"
  )
  err <- ifelse(seq_len(n) %in% free, sprintf("  %s ~~ %s", cols, cols),
                sprintf("  %s ~~ %.4f*%s", cols, rl$error_var, cols))
  model <- if (alt) c(
    sprintf("  %s =~ 1*%s", f, cols),
    err,
    if (n %in% free) sprintf("  %s ~~ 0*%s", f[n], f[n]),
    kitsui_wrap_terms("  trait =~ ", paste0("1*", f[-1]), " + ", "    "),
    "  trait ~~ f1",
    sprintf("  %s ~ r*%s", f[-1], f[-n]),
    sprintf("  %s ~ 0*1", cols),
    "  f1 ~ 1",
    sprintf("  %s ~ 0*1", f[-1]),
    "  trait ~ 1"
  ) else c(
    sprintf("  %s =~ 1*%s", f, cols),
    err,
    if (n > 1) sprintf("  %s ~ %s", f[-1], f[-n])
  )
  paste(c(
    "library(lavaan)",
    # 原文：# scores.csv：一個人一列，每個波次一欄（ability_t1、ability_t2…）
    if (has_wave) "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u6ce2\u6b21\u4e00\u6b04\uff08ability_t1\u3001ability_t2\u2026\uff09" else
      # 原文：# scores.csv：一個人一列（ability 是能力值）
      "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff08ability \u662f\u80fd\u529b\u503c\uff09",
    "scores <- readr::read_csv(\"scores.csv\")",
    "",
    # 原文：# 每一波的誤差變異數 = (1 - 估計能力值的信度) × 這一波能力值的變異數
    "# \u6bcf\u4e00\u6ce2\u7684\u8aa4\u5dee\u8b8a\u7570\u6578 = (1 - \u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6) \u00d7 \u9019\u4e00\u6ce2\u80fd\u529b\u503c\u7684\u8b8a\u7570\u6578",
    # 原文：# （三個數字是「測驗資訊」表的 ability_rel、var_wle、error_var）
    "# \uff08\u4e09\u500b\u6578\u5b57\u662f\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u8868\u7684 ability_rel\u3001var_wle\u3001error_var\uff09",
    # 原文：#   %s：(1 - %.4f) × %.4f = %.4f
    sprintf("#   %s\uff1a(1 - %.4f) \u00d7 %.4f = %.4f", cols, rl$ability_rel, rl$var_wle, rl$error_var),
    # 原文：# 自己算第一個看看：
    "# \u81ea\u5df1\u7b97\u7b2c\u4e00\u500b\u770b\u770b\uff1a",
    sprintf("(1 - %.4f) * var(scores$%s, na.rm = TRUE)", rl$ability_rel[1], cols[1]),
    "",
    if (length(free) > 0) c(
      # 原文：# 不建議放進縱貫模式（原因見「測驗資訊」分頁）：%s | 、
      sprintf("# \u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\uff08\u539f\u56e0\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\uff09\uff1a%s", paste(cols[free], collapse = "\u3001")),
      # 原文：# 這裡不做 SI：誤差變異數由模式估計（%s ~~ %s），
      sprintf("# \u9019\u88e1\u4e0d\u505a SI\uff1a\u8aa4\u5dee\u8b8a\u7570\u6578\u7531\u6a21\u5f0f\u4f30\u8a08\uff08%s ~~ %s\uff09\uff0c", cols[free[1]], cols[free[1]]),
            # 原文：# 因為這一波的分數被壓扁，依信度固定時殘差變異數可能是負的。
            "# \u56e0\u70ba\u9019\u4e00\u6ce2\u7684\u5206\u6578\u88ab\u58d3\u6241\uff0c\u4f9d\u4fe1\u5ea6\u56fa\u5b9a\u6642\u6b98\u5dee\u8b8a\u7570\u6578\u53ef\u80fd\u662f\u8ca0\u7684\u3002",
      if (n %in% free) c(
        # 原文：# 最後一波的殘差和誤差分不開，所以 %s ~~ 0*%s；
        sprintf("# \u6700\u5f8c\u4e00\u6ce2\u7684\u6b98\u5dee\u548c\u8aa4\u5dee\u5206\u4e0d\u958b\uff0c\u6240\u4ee5 %s ~~ 0*%s\uff1b", f[n], f[n]),
        # 原文：# r 和適配都和固定時相同。
        "# r \u548c\u9069\u914d\u90fd\u548c\u56fa\u5b9a\u6642\u76f8\u540c\u3002"
      ),
      # 原文：# 論文裡要說明這一波沒有做信度校正。
      "# \u8ad6\u6587\u88e1\u8981\u8aaa\u660e\u9019\u4e00\u6ce2\u6c92\u6709\u505a\u4fe1\u5ea6\u6821\u6b63\u3002",
      ""
    ) else kitsui_avoid_comment(cols[k], how),
    if (alt) c(
      # 原文：# 只留截距的自我迴歸潛在軌跡模式（ALT; Bollen & Curran, 2004）
      "# \u53ea\u7559\u622a\u8ddd\u7684\u81ea\u6211\u8ff4\u6b78\u6f5b\u5728\u8ecc\u8de1\u6a21\u5f0f\uff08ALT; Bollen & Curran, 2004\uff09",
      # 原文：# 加單指標信度校正（SI）。每一波的能力值是潛在變項 f 的唯一指標，
      "# \u52a0\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u3002\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u662f\u6f5b\u5728\u8b8a\u9805 f \u7684\u552f\u4e00\u6307\u6a19\uff0c",
      # 原文：# 負荷固定為 1，誤差變異數固定為上面的數字。
      "# \u8ca0\u8377\u56fa\u5b9a\u70ba 1\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u4e0a\u9762\u7684\u6578\u5b57\u3002",
      # 原文：# trait 是每個人穩定的個別差異（從第 2 波起每一波負荷都是 1）；
      "# trait \u662f\u6bcf\u500b\u4eba\u7a69\u5b9a\u7684\u500b\u5225\u5dee\u7570\uff08\u5f9e\u7b2c 2 \u6ce2\u8d77\u6bcf\u4e00\u6ce2\u8ca0\u8377\u90fd\u662f 1\uff09\uff1b",
      # 原文：# f2 ~ r*f1… 是扣掉 trait 之後，前一波預測後一波
      "# f2 ~ r*f1\u2026 \u662f\u6263\u6389 trait \u4e4b\u5f8c\uff0c\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2",
      # 原文：# （r 表示各波設成相同）。
      "# \uff08r \u8868\u793a\u5404\u6ce2\u8a2d\u6210\u76f8\u540c\uff09\u3002",
      # 原文：# 第 1 波當成事先決定的，和 trait 有相關（trait ~~ f1）。
      "# \u7b2c 1 \u6ce2\u7576\u6210\u4e8b\u5148\u6c7a\u5b9a\u7684\uff0c\u548c trait \u6709\u76f8\u95dc\uff08trait ~~ f1\uff09\u3002",
      # 原文：# 平均放在 f1 和 trait 上，其他的截距固定為 0（~ 0*1）。
      "# \u5e73\u5747\u653e\u5728 f1 \u548c trait \u4e0a\uff0c\u5176\u4ed6\u7684\u622a\u8ddd\u56fa\u5b9a\u70ba 0\uff08~ 0*1\uff09\u3002"
    ) else if (n > 1) c(
      # 原文：# 潛在自我迴歸模式加單指標信度校正（SI）。
      "# \u6f5b\u5728\u81ea\u6211\u8ff4\u6b78\u6a21\u5f0f\u52a0\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u3002",
      # 原文：# f2 ~ f1 是前一波預測後一波。每一波的能力值是潛在變項 f 的唯一指標，
      "# f2 ~ f1 \u662f\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\u3002\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u662f\u6f5b\u5728\u8b8a\u9805 f \u7684\u552f\u4e00\u6307\u6a19\uff0c",
      # 原文：# 負荷固定為 1，誤差變異數固定為上面的數字
      "# \u8ca0\u8377\u56fa\u5b9a\u70ba 1\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u4e0a\u9762\u7684\u6578\u5b57"
    ) else c(
      # 原文：# 單指標信度校正（SI）：能力值是潛在變項 f1 的唯一指標，
      "# \u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\uff1a\u80fd\u529b\u503c\u662f\u6f5b\u5728\u8b8a\u9805 f1 \u7684\u552f\u4e00\u6307\u6a19\uff0c",
      # 原文：# 負荷固定為 1，誤差變異數固定為上面的數字
      "# \u8ca0\u8377\u56fa\u5b9a\u70ba 1\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u4e0a\u9762\u7684\u6578\u5b57"
    ),
    "model_si <- \"",
    model,
    "\"",
    if (alt && n == 3 && n %in% free) c(
      # 原文：# 若 lavaan 警告 some estimated lv variances are negative：
      "# \u82e5 lavaan \u8b66\u544a some estimated lv variances are negative\uff1a",
      # 原文：# 只有三波，不能再把別的波次改成自由估計（模式會無法辨識），照實報。
      "# \u53ea\u6709\u4e09\u6ce2\uff0c\u4e0d\u80fd\u518d\u628a\u5225\u7684\u6ce2\u6b21\u6539\u6210\u81ea\u7531\u4f30\u8a08\uff08\u6a21\u5f0f\u6703\u7121\u6cd5\u8fa8\u8b58\uff09\uff0c\u7167\u5be6\u5831\u3002"
    ) else if (alt) c(
      # 原文：# 若 lavaan 警告 some estimated lv variances are negative：
      "# \u82e5 lavaan \u8b66\u544a some estimated lv variances are negative\uff1a",
      # 原文：# 把殘差（例如 f3 ~~ f3）是負的那一波，誤差變異數改成自由估計
      "# \u628a\u6b98\u5dee\uff08\u4f8b\u5982 f3 ~~ f3\uff09\u662f\u8ca0\u7684\u90a3\u4e00\u6ce2\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u6539\u6210\u81ea\u7531\u4f30\u8a08",
      # 原文：# （例如 ability_t3 ~~ ability_t3），方法段落也寫進這一波。
      "# \uff08\u4f8b\u5982 ability_t3 ~~ ability_t3\uff09\uff0c\u65b9\u6cd5\u6bb5\u843d\u4e5f\u5beb\u9032\u9019\u4e00\u6ce2\u3002",
      # 原文：# 是最後一波時，再加一行 %s ~~ 0*%s。
      if (!(n %in% free)) sprintf("# \u662f\u6700\u5f8c\u4e00\u6ce2\u6642\uff0c\u518d\u52a0\u4e00\u884c %s ~~ 0*%s\u3002", f[n], f[n]),
      # 原文：# 只有三波時，只有最後一波可以這樣改。
      if (n == 3) "# \u53ea\u6709\u4e09\u6ce2\u6642\uff0c\u53ea\u6709\u6700\u5f8c\u4e00\u6ce2\u53ef\u4ee5\u9019\u6a23\u6539\u3002",
      # 原文：# 接近 0 但不是負的，不用改。
      "# \u63a5\u8fd1 0 \u4f46\u4e0d\u662f\u8ca0\u7684\uff0c\u4e0d\u7528\u6539\u3002"
    ) else if (n > 1) c(
      # 原文：# 若 lavaan 警告 some estimated lv variances are negative，或沒有收斂：
      "# \u82e5 lavaan \u8b66\u544a some estimated lv variances are negative\uff0c\u6216\u6c92\u6709\u6536\u6582\uff1a",
      # 原文：# 先排除不建議放進縱貫模式的波次（見「測驗資訊」分頁的提醒）再跑。
      "# \u5148\u6392\u9664\u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u7684\u6ce2\u6b21\uff08\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\u7684\u63d0\u9192\uff09\u518d\u8dd1\u3002"
    ),
    "fit_si <- sem(model_si, data = scores, missing = \"fiml\")",
    if (alt) c("summary(fit_si, standardized = TRUE, fit.measures = TRUE)",
               # 原文：# 適配看 CFI、RMSEA；略高於常用的界線時照實報。
               "# \u9069\u914d\u770b CFI\u3001RMSEA\uff1b\u7565\u9ad8\u65bc\u5e38\u7528\u7684\u754c\u7dda\u6642\u7167\u5be6\u5831\u3002") else
      "summary(fit_si, standardized = TRUE)",
    "",
    # 原文：# 用能力值預測其他變項 y 時：先用 id 把 y 併進 scores，
    "# \u7528\u80fd\u529b\u503c\u9810\u6e2c\u5176\u4ed6\u8b8a\u9805 y \u6642\uff1a\u5148\u7528 id \u628a y \u4f75\u9032 scores\uff0c",
    # 原文：# 再在模式裡加一行 y ~ f1（或 y ~ trait） | # 再把 f2 ~ f1 那一行換成 y ~ f1
    if (alt) "# \u518d\u5728\u6a21\u5f0f\u88e1\u52a0\u4e00\u884c y ~ f1\uff08\u6216 y ~ trait\uff09" else if (n > 1) "# \u518d\u628a f2 ~ f1 \u90a3\u4e00\u884c\u63db\u6210 y ~ f1" else
      # 原文：# 再在模式裡加一行 y ~ f1
      "# \u518d\u5728\u6a21\u5f0f\u88e1\u52a0\u4e00\u884c y ~ f1",
    if (n > 1) c(
      "",
      if (alt) c(
        # 原文：# 常見的做法（沒有校正、也沒有 trait，直接前一波預測後一波）：
        "# \u5e38\u898b\u7684\u505a\u6cd5\uff08\u6c92\u6709\u6821\u6b63\u3001\u4e5f\u6c92\u6709 trait\uff0c\u76f4\u63a5\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff09\uff1a",
        # 原文：# 比較兩個 summary 裡 Regressions 的 Std.all
        "# \u6bd4\u8f03\u5169\u500b summary \u88e1 Regressions \u7684 Std.all",
        # 原文：# （f2 ~ f1 對 ability_t2 ~ ability_t1…）。校正會讓係數變大，
        "# \uff08f2 ~ f1 \u5c0d ability_t2 ~ ability_t1\u2026\uff09\u3002\u6821\u6b63\u6703\u8b93\u4fc2\u6578\u8b8a\u5927\uff0c",
        # 原文：# 扣掉 trait 會讓係數變小，所以 ALT 的 r 不一定比較大。
        "# \u6263\u6389 trait \u6703\u8b93\u4fc2\u6578\u8b8a\u5c0f\uff0c\u6240\u4ee5 ALT \u7684 r \u4e0d\u4e00\u5b9a\u6bd4\u8f03\u5927\u3002"
      ) else c(
        # 原文：# 沒有校正的版本：比較兩個 summary 裡 Regressions 的 Std.all
        "# \u6c92\u6709\u6821\u6b63\u7684\u7248\u672c\uff1a\u6bd4\u8f03\u5169\u500b summary \u88e1 Regressions \u7684 Std.all",
        # 原文：# （f2 ~ f1 對 ability_t2 ~ ability_t1…），校正後通常比較大
        "# \uff08f2 ~ f1 \u5c0d ability_t2 ~ ability_t1\u2026\uff09\uff0c\u6821\u6b63\u5f8c\u901a\u5e38\u6bd4\u8f03\u5927"
      ),
      "model_raw <- \"",
      sprintf("  %s ~ %s", cols[-1], cols[-n]),
      "\"",
      # 原文：# fixed.x = FALSE：第一波沒來的人也留在分析裡（和 fit_si 相同的人）
      "# fixed.x = FALSE\uff1a\u7b2c\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u4e5f\u7559\u5728\u5206\u6790\u88e1\uff08\u548c fit_si \u76f8\u540c\u7684\u4eba\uff09",
      "fit_raw <- sem(model_raw, data = scores, missing = \"fiml\",",
      "               fixed.x = FALSE)",
      "summary(fit_raw, standardized = TRUE)"
    )
  ), collapse = "\n")
}

#' si.R 裡不做 SI 的波次：不建議放進縱貫模式的波次，誤差變異數改成自由估計
#'
#' 最後一波的殘差和誤差分不開，所以那一波的殘差固定為 0（df 不變）；其他波次各少 1 個 df。
#' 少到 df 小於 1 時，或一半以上的波次不建議時，不改（回傳空的）
#' @param n 波數（三波以上，ALT）
#' @param k 不建議的波次（位置）
#' @noRd
kitsui_si_free <- function(n, k) {
  if (length(k) == 0) return(integer())
  k <- sort(unique(k))
  # 一半以上的波次都不做 SI 時，整個檔就沒有校正了：照樣做 SI（不建議的波次寫在註解裡）
  if (length(k) >= n / 2) return(integer())
  df <- n * (n + 3) / 2 - (6 + (n - 1)) - length(k) + (n %in% k)
  if (df < 1) integer() else k
}

#' 一行太長時換行：head 後面接 terms（用 sep 連），超過 width 就從下一行 indent 接著寫
#' @noRd
kitsui_wrap_terms <- function(head, terms, sep, indent, end = "", width = 70) {
  lines <- character()
  cur <- paste0(head, terms[1])
  for (t in terms[-1]) {
    if (nchar(paste0(cur, sep, t, end), type = "width") > width) {
      lines <- c(lines, paste0(cur, sub("\\s+$", "", sep)))
      cur <- paste0(indent, t)
    } else {
      cur <- paste0(cur, sep, t)
    }
  }
  c(lines, paste0(cur, end))
}

#' 0 分或滿分超過 15% 的波次多於一半（兩波以上）：是量表本身的特性（例如症狀量表多數人沒有症狀），
#' 不是哪一波出問題，所以不列為不建議放進縱貫模式；畫面改成提醒報告各波的比例
#' @noRd
kitsui_extreme_scale_wide <- function(rl) {
  if (is.null(rl) || nrow(rl) < 2) return(FALSE)
  ext <- (rl$floor > KITSUI_SIMPLE_EXTREME_CUT) | (rl$ceiling > KITSUI_SIMPLE_EXTREME_CUT)
  sum(ext %in% TRUE) > nrow(rl) / 2
}

#' 不建議放進縱貫模式的波次：0 分或滿分超過 15%（只有少數波次時），或題數少於 3 題（和「測驗資訊」的提醒相同）
#' @param rl res$reliability（wave、time、n_items、floor、ceiling）
#' @return 有名字的字串：名字是 scores.csv 的欄（ability_t4），值是原因（G4 滿分 25%）
#' @noRd
kitsui_simple_growth_avoid <- function(rl) {
  if (is.null(rl) || nrow(rl) == 0) return(character())
  # 多數波次都超過 15% 時，是量表本身的特性，不算哪一波不建議（見 kitsui_extreme_scale_wide()）
  cut <- if (kitsui_extreme_scale_wide(rl)) Inf else KITSUI_SIMPLE_EXTREME_CUT
  name <- ifelse(nzchar(rl$wave), paste0(rl$wave, " "), "")
  why <- purrr::map_chr(seq_len(nrow(rl)), \(k) paste(c(
    # 原文：滿分 %s
    if (isTRUE(rl$ceiling[k] > cut)) sprintf("\u6eff\u5206 %s", kitsui_pct(rl$ceiling[k])),
    # 原文：0 分 %s
    if (isTRUE(rl$floor[k] > cut)) sprintf("0 \u5206 %s", kitsui_pct(rl$floor[k])),
    # 原文：%d 題
    if (isTRUE(rl$n_items[k] < 3)) sprintf("%d \u984c", rl$n_items[k])
  # 原文：、
  ), collapse = "\u3001"))
  keep <- nzchar(why)
  stats::setNames(paste0(name, why)[keep], paste0("ability_t", rl$time)[keep])
}

#' 接成長模式的例子：lavaan 的潛在成長模式（下載的 scores.csv）
#' @param n_waves 波次的數目；times 有能力值的波次（scores.csv 的 ability_t1… 的數字），時間的係數是 times − 1
#' @param avoid kitsui_simple_growth_avoid()：不建議放進縱貫模式的波次，寫在註解裡（模式照樣放，由使用者決定）
#' @noRd
kitsui_simple_growth_code <- function(n_waves = 4, times = seq_len(n_waves), avoid = character()) {
  t <- paste0("ability_t", times)
  # 兩波：線性成長模式要估的參數比資料多（無法辨識），改用配對 t 檢定比較兩波的平均
  if (length(t) == 2) return(paste(c(
    # 原文：# scores.csv：一個人一列，每個波次一欄（ability_t1、ability_t2）
    "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u6ce2\u6b21\u4e00\u6b04\uff08ability_t1\u3001ability_t2\uff09",
    "scores <- readr::read_csv(\"scores.csv\")",
    "",
    # 原文：# 只有兩波：潛在成長模式無法辨識（要估的參數比資料多），
    "# \u53ea\u6709\u5169\u6ce2\uff1a\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u7121\u6cd5\u8fa8\u8b58\uff08\u8981\u4f30\u7684\u53c3\u6578\u6bd4\u8cc7\u6599\u591a\uff09\uff0c",
    # 原文：# 改用配對 t 檢定比較兩波的平均（只用兩波都有能力值的人）。
    "# \u6539\u7528\u914d\u5c0d t \u6aa2\u5b9a\u6bd4\u8f03\u5169\u6ce2\u7684\u5e73\u5747\uff08\u53ea\u7528\u5169\u6ce2\u90fd\u6709\u80fd\u529b\u503c\u7684\u4eba\uff09\u3002",
    kitsui_avoid_comment(names(avoid), character()),
    sprintf("t.test(scores$%s, scores$%s, paired = TRUE)", t[2], t[1])
  ), collapse = "\n"))
  avoid <- avoid[names(avoid) %in% t]
  load <- \(w) kitsui_code_pack(paste0(w, "*", t), indent = "    ", sep = " +")
  paste(c(
    "library(lavaan)",
    # 原文：# scores.csv：一個人一列，每個波次一欄（ability_t1、ability_t2…）
    "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u6ce2\u6b21\u4e00\u6b04\uff08ability_t1\u3001ability_t2\u2026\uff09",
    "scores <- readr::read_csv(\"scores.csv\")",
    # 原文：潛在成長模式：時間係數是 | 、 | 、 | …（ | 的 | 減 | ），
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff1a\u6642\u9593\u4fc2\u6578\u662f 0\u30011\u30012\u2026\uff08scores_long.csv \u7684 time \u6e1b 1\uff09\uff0c",
    # 原文：所以 | 是第一波的平均， | 是每一波的平均成長。
    "# \u6240\u4ee5 i \u662f\u7b2c\u4e00\u6ce2\u7684\u5e73\u5747\uff0cs \u662f\u6bcf\u4e00\u6ce2\u7684\u5e73\u5747\u6210\u9577\u3002",
    # 原文：各波的殘差已經包含測量誤差， | 、 | 不必再校正。
    "# \u5404\u6ce2\u7684\u6b98\u5dee\u5df2\u7d93\u5305\u542b\u6e2c\u91cf\u8aa4\u5dee\uff0ci\u3001s \u4e0d\u5fc5\u518d\u6821\u6b63\u3002",
    kitsui_avoid_comment(names(avoid), if (length(avoid) > 0) {
      k <- match(names(avoid)[1], t)
      # 原文：例如排除 | ：刪掉 | 、 | 兩行裡含 | 的那一項
      c(sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff1a\u522a\u6389 i\u3001s \u5169\u884c\u88e1\u542b %s \u7684\u90a3\u4e00\u9805", t[k], t[k]),
        # 原文：（連同旁邊的 | ）。
        "# \uff08\u9023\u540c\u65c1\u908a\u7684 +\uff09\u3002")
    }),
    "model <- \"",
    "  i =~", load(rep(1, length(t))),
    "  s =~", load(times - 1),
    "\"",
    # 原文：# 有人某一波沒來：全訊息最大概似（FIML）
    "# \u6709\u4eba\u67d0\u4e00\u6ce2\u6c92\u4f86\uff1a\u5168\u8a0a\u606f\u6700\u5927\u6982\u4f3c\uff08FIML\uff09",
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
