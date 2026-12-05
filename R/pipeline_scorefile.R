# 分數檔（每人一列，每個構面每一波一個能力值，可以有 SE）：各構面各波次的信度、分數的變異數、
# 單指標信度校正（SI）的誤差變異數，以及每個構面一個潛在成長模式（LGM）的 lavaan、Mplus 語法。
# 哪一欄是哪個構面哪一波由使用者選（kitsui_scorefile_guess() 先猜：構面_波次_wle 與 構面_波次_se，
# 或 構面_eap 這樣只有一波的欄）。只有分數與 SE 時算不出 Bechger 信度（要題目參數和逐題作答估的
# 能力分布），所以信度由使用者填；沒有填的格子沒有信度（分離信度只當參考，不會自動代入）。

# 分數欄與 SE 欄的字尾（猜欄位用）
KITSUI_SCORE_SUFFIX <- "wle|eap|theta|score"
KITSUI_SE_SUFFIX <- "se|psd|sd"
# 常見的遺漏值代碼（猜的時候，資料裡有出現的才填上）
KITSUI_MISSING_CODES <- c(9999, -9999, 999, -999, 99999, -99999, -99, -9)

#' 猜欄位：構面、波次、分數欄、SE 欄，以及 id 欄、分數種類、遺漏值代碼
#' @param df 分數檔
#' @return list(map = tibble(domain, wave, score, se)（猜不到時 0 列；se 沒有時 NA）, id, kind, codes)
#' @noRd
kitsui_scorefile_guess <- function(df) {
  nm <- names(df)
  num <- nm[purrr::map_lgl(df, is.numeric)]
  # 1 構面_波次_wle 與 構面_波次_se
  two <- regmatches(nm, regexec(sprintf("^(.+)_([^_]+)_(%s)$", KITSUI_SCORE_SUFFIX), nm, ignore.case = TRUE))
  ok <- lengths(two) == 4
  map <- tibble::tibble(domain = purrr::map_chr(two[ok], 2), wave = purrr::map_chr(two[ok], 3),
                        score = nm[ok], kind = tolower(purrr::map_chr(two[ok], 4)))
  se_of <- \(stem) {
    hit <- nm[grepl(sprintf("^%s_(%s)$", gsub("([.])", "\\\\\\1", stem), KITSUI_SE_SUFFIX), nm, ignore.case = TRUE)]
    if (length(hit) > 0) hit[1] else NA_character_
  }
  map$se <- purrr::map_chr(seq_len(nrow(map)), \(k) se_of(paste(map$domain[k], map$wave[k], sep = "_")))
  # 1b 構面_eap_波次（例如幾個波次的 IRT 檔合在一起：cog_eap_w03）與 構面_se_波次
  if (nrow(map) == 0) {
    mid <- regmatches(nm, regexec(sprintf("^(.+)_(%s)_([^_]+)$", KITSUI_SCORE_SUFFIX), nm, ignore.case = TRUE))
    ok <- lengths(mid) == 4
    map <- tibble::tibble(domain = purrr::map_chr(mid[ok], 2), wave = purrr::map_chr(mid[ok], 4),
                          score = nm[ok], kind = tolower(purrr::map_chr(mid[ok], 3)))
    map$se <- purrr::map_chr(seq_len(nrow(map)), \(k) {
      hit <- nm[tolower(nm) %in% tolower(paste(map$domain[k], c("se", "psd", "sd"), map$wave[k], sep = "_"))]
      if (length(hit) > 0) hit[1] else NA_character_
    })
  }
  # 2 沒有波次：構面_eap（一個檔一波），波次叫 t1
  if (nrow(map) == 0) {
    one <- regmatches(nm, regexec(sprintf("^(.+)_(%s)$", KITSUI_SCORE_SUFFIX), nm, ignore.case = TRUE))
    ok <- lengths(one) == 3
    map <- tibble::tibble(domain = purrr::map_chr(one[ok], 2), wave = "t1", score = nm[ok],
                          kind = tolower(purrr::map_chr(one[ok], 3)))
    map$se <- purrr::map_chr(map$domain, se_of)
  }
  map <- map[map$score %in% num, , drop = FALSE]
  map$se[!map$se %in% num] <- NA_character_
  kind <- if (nrow(map) > 0 && all(map$kind == "eap")) "eap" else "wle"
  used <- c(map$score, map$se)
  rest <- setdiff(nm, used)
  named <- rest[tolower(rest) %in% c("id", "release_id", "subj_id", "visit_id", "pid")]
  id <- if (length(named) > 0) named[1] else if (length(setdiff(rest, num)) > 0) setdiff(rest, num)[1] else
    if (length(rest) > 0) rest[1] else NA_character_
  cols <- if (nrow(map) > 0) used[!is.na(used)] else num
  vals <- unlist(lapply(df[cols], \(v) unique(v[!is.na(v)])), use.names = FALSE)
  codes <- KITSUI_MISSING_CODES[KITSUI_MISSING_CODES %in% vals]
  list(map = dplyr::select(map, "domain", "wave", "score", "se"), id = id, kind = kind, codes = codes)
}

#' 使用者選好的欄位對不對：至少一列、構面與波次不重複、欄存在而且是數字
#' @param map tibble(domain, wave, score, se)
#' @return 問題的句子（沒有問題時 character(0)）
#' @noRd
kitsui_scorefile_check <- function(df, map) {
  if (nrow(map) == 0) {
    # 原文：還沒有選任何分數欄：在下面的表每一列選構面、波次與分數欄。
    return("\u9084\u6c92\u6709\u9078\u4efb\u4f55\u5206\u6578\u6b04\uff1a\u5728\u4e0b\u9762\u7684\u8868\u6bcf\u4e00\u5217\u9078\u69cb\u9762\u3001\u6ce2\u6b21\u8207\u5206\u6578\u6b04\u3002")
  }
  key <- paste(map$domain, map$wave, sep = " ")
  cols <- c(map$score, map$se[!is.na(map$se)])
  c(
    if (any(!nzchar(trimws(map$domain)) | !nzchar(trimws(map$wave))))
      # 原文：每一列都要填構面與波次。
      "\u6bcf\u4e00\u5217\u90fd\u8981\u586b\u69cb\u9762\u8207\u6ce2\u6b21\u3002",
    # 原文：構面與波次重複：%s。 | 、
    if (anyDuplicated(key)) sprintf("\u69cb\u9762\u8207\u6ce2\u6b21\u91cd\u8907\uff1a%s\u3002", paste(unique(key[duplicated(key)]), collapse = "\u3001")),
    # 原文：同一個分數欄選了兩次：%s。
    if (anyDuplicated(map$score)) sprintf("\u540c\u4e00\u500b\u5206\u6578\u6b04\u9078\u4e86\u5169\u6b21\uff1a%s\u3002",
                                          # 原文：、
                                          paste(unique(map$score[duplicated(map$score)]), collapse = "\u3001")),
    {
      miss <- setdiff(cols, names(df))
      # 原文：檔案裡沒有這些欄：%s。 | 、
      if (length(miss) > 0) sprintf("\u6a94\u6848\u88e1\u6c92\u6709\u9019\u4e9b\u6b04\uff1a%s\u3002", paste(miss, collapse = "\u3001"))
    },
    {
      bad <- intersect(cols, names(df))
      bad <- bad[!purrr::map_lgl(df[bad], is.numeric)]
      # 原文：%s 不是數字。 | 、
      if (length(bad) > 0) sprintf("%s \u4e0d\u662f\u6578\u5b57\u3002", paste(bad, collapse = "\u3001"))
    }
  )
}

#' 先猜再檢查（舊的介面：測試與只要猜的地方用）
#' @noRd
kitsui_scorefile_map <- function(df) {
  g <- kitsui_scorefile_guess(df)
  list(map = g$map, id = g$id, kind = g$kind, codes = g$codes, waves = unique(g$map$wave),
       domains = unique(g$map$domain), problems = kitsui_scorefile_check(df, g$map))
}

#' 遺漏值代碼換成 NA（只換選到的分數欄與 SE 欄）
#' @noRd
kitsui_scorefile_recode <- function(df, map, codes) {
  if (length(codes) == 0) return(df)
  for (col in unique(c(map$score, map$se[!is.na(map$se)]))) df[[col]][df[[col]] %in% codes] <- NA
  df
}

#' 遺漏值代碼的文字（逗號或空白分開）轉成數字
#' @noRd
kitsui_parse_codes <- function(text) {
  # 原文：[,，、[:space:]]+
  parts <- strsplit(trimws(text %||% ""), "[,\uff0c\u3001[:space:]]+")[[1]]
  v <- suppressWarnings(as.numeric(parts[nzchar(parts)]))
  v[!is.na(v)]
}

#' 時間的預設值：每個波次的名字都有一個數字（w03、M06、12）時用那個數字（3、6、12）；
#' 只是編號（t1、t2、t3）或沒有數字時 0、1、2…
#' @noRd
kitsui_scorefile_times <- function(waves) {
  num <- suppressWarnings(as.numeric(sub("^[^0-9.-]*(-?[0-9]+([.][0-9]+)?)[^0-9]*$", "\\1", waves)))
  ok <- length(waves) > 0 && all(grepl("[0-9]", waves)) && !anyNA(num) && !anyDuplicated(num)
  # 只是編號（t1、t2、t3）時用 0、1、2：截距在第一波
  if (ok && !identical(as.numeric(num), as.numeric(seq_along(waves)))) num else seq_along(waves) - 1
}

#' 使用者填的時間：空著的格子用預設值（說出來），而且要由早到晚、不重複
#' @param raw 每一波填的時間（照 waves 的順序；NA 是空著）
#' @return list(times（空著的已補上預設值）, notes（補了哪些）, problems（不能用時的句子；能用時 character(0)）)
#' @noRd
kitsui_scorefile_time_check <- function(raw, waves) {
  default <- kitsui_scorefile_times(waves)
  blank <- is.na(raw)
  times <- ifelse(blank, default, raw)
  # 原文：%s 沒有填時間，暫時用 %s。
  notes <- sprintf("%s \u6c92\u6709\u586b\u6642\u9593\uff0c\u66ab\u6642\u7528 %s\u3002", waves[blank], format_time(default[blank]))
  problems <- if (length(times) > 1 && any(diff(times) <= 0)) {
    # 原文：時間要由早到晚、不能重複（例如 0、1、2、3）；現在是 %s。改好之前不產生成長模式的語法。
    sprintf("\u6642\u9593\u8981\u7531\u65e9\u5230\u665a\u3001\u4e0d\u80fd\u91cd\u8907\uff08\u4f8b\u5982 0\u30011\u30012\u30013\uff09\uff1b\u73fe\u5728\u662f %s\u3002\u6539\u597d\u4e4b\u524d\u4e0d\u7522\u751f\u6210\u9577\u6a21\u5f0f\u7684\u8a9e\u6cd5\u3002",
            # 原文：、
            paste(format_time(times), collapse = "\u3001"))
  } else character()
  list(times = times, notes = notes, problems = problems)
}

#' 每個構面每一波一列：人數、分數的變異數、SE 平方的平均、分離信度（參考）、填的信度、誤差變異數
#' @param rel 使用者填的信度：和 map 同順序的數字向量（NA 是沒填）
#' @return source 是 input（填的）、none（沒填）或 invalid（填了但不在 0 到 1 之間，不用）；none 與 invalid 的
#'   reliability 與 error_var 是 NA。分離信度只列出來當參考，
#'   不會自動代入：滿分或 0 分多時它偏低很多，拿來校正會過頭
#' @noRd
kitsui_scorefile_info <- function(df, map, rel = rep(NA_real_, nrow(map))) {
  rows <- purrr::pmap(map, \(domain, wave, score, se) {
    x <- df[[score]]
    s <- if (is.na(se)) rep(NA_real_, length(x)) else df[[se]]
    s <- s[!is.na(x)]
    x <- x[!is.na(x)]
    v <- if (length(x) >= 2) stats::var(x) else NA_real_
    m2 <- if (all(is.na(s))) NA_real_ else mean(s^2, na.rm = TRUE)
    tibble::tibble(domain = domain, wave = wave, n = length(x), var_score = v,
                   mean_se2 = m2, separation = 1 - m2 / v)
  })
  info <- dplyr::bind_rows(rows)
  info$reliability <- ifelse(is.finite(rel) & rel > 0 & rel < 1, rel, NA_real_)
  info$source <- ifelse(!is.na(info$reliability), "input", ifelse(is.finite(rel), "invalid", "none"))
  info$error_var <- (1 - info$reliability) * info$var_score
  info
}

# 腳本裡讀分數檔的幾行（lavaan 與 MplusAutomation 共用）：有遺漏值代碼時，分數欄裡的代碼換成 NA
kitsui_scorefile_read_lines <- function(file, cols, codes = numeric()) {
  read <- if (grepl("\\.z?sav$", file, ignore.case = TRUE)) sprintf("scores <- haven::read_sav(%s)", kitsui_r(file)) else
    sprintf("scores <- readr::read_csv(%s)", kitsui_r(file))
  if (length(codes) == 0) return(read)
  c(read,
    # 原文：# 遺漏值代碼當成空白
    "# \u907a\u6f0f\u503c\u4ee3\u78bc\u7576\u6210\u7a7a\u767d",
    sprintf("cols <- %s", kitsui_r(cols)),
    sprintf("scores[cols] <- lapply(scores[cols], \\(x) replace(x, x %%in%% %s, NA))", kitsui_r(codes)))
}

# 線性成長模式至少要 3 波：夠的構面
kitsui_scorefile_lgm_domains <- function(map) {
  n <- table(factor(map$domain, unique(map$domain)))
  names(n)[n >= 3]
}

#' lavaan：每個構面一個潛在成長模式。每一波的分數直接當觀察變項，殘差變異數自由估計：
#' 分數當依變項時，測量誤差進到每一波的殘差，截距與斜率不受影響，所以不做單指標信度校正
#' @param map 欄位對應；times 每一波的時間（照 waves 的順序）；codes 遺漏值代碼
#' @noRd
kitsui_scorefile_lavaan <- function(map, times, file = "scores.csv", codes = numeric()) {
  waves <- unique(map$wave)
  blocks <- purrr::map(unique(map$domain), \(d) {
    m <- map[map$domain == d, ]
    if (nrow(m) < 3) {
      # 原文：# %s：只有 %d 波，線性成長模式至少要 3 波，這裡不跑
      return(c(sprintf("# %s\uff1a\u53ea\u6709 %d \u6ce2\uff0c\u7dda\u6027\u6210\u9577\u6a21\u5f0f\u81f3\u5c11\u8981 3 \u6ce2\uff0c\u9019\u88e1\u4e0d\u8dd1", d, nrow(m)), ""))
    }
    t <- times[match(m$wave, waves)]
    obj <- make.names(d)
    c(
      sprintf("model_%s <- \"", obj),
      paste0("  i =~ ", paste0("1*", m$score, collapse = " + ")),
      paste0("  s =~ ", paste0(format_time(t), "*", m$score, collapse = " + ")),
      "\"",
      sprintf("fit_%s <- growth(model_%s, data = scores, missing = \"fiml\")", obj, obj),
      sprintf("summary(fit_%s, fit.measures = TRUE, standardized = TRUE)", obj),
      ""
    )
  })
  paste(c(
    "library(lavaan)",
    # 原文：# 分數檔：每人一列，每個構面每一波一個能力值
    "# \u5206\u6578\u6a94\uff1a\u6bcf\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u4e00\u500b\u80fd\u529b\u503c",
    kitsui_scorefile_read_lines(file, map$score, codes),
    # 原文：# 潛在成長模式（LGM）：每一波的分數直接當觀察變項，
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08LGM\uff09\uff1a\u6bcf\u4e00\u6ce2\u7684\u5206\u6578\u76f4\u63a5\u7576\u89c0\u5bdf\u8b8a\u9805\uff0c",
    # 原文：# 不做信度校正（測量誤差進到殘差）
    "# \u4e0d\u505a\u4fe1\u5ea6\u6821\u6b63\uff08\u6e2c\u91cf\u8aa4\u5dee\u9032\u5230\u6b98\u5dee\uff09",
    # 原文：# i 是時間為 0 時的平均，s 是時間每增加 1 的平均成長。
    "# i \u662f\u6642\u9593\u70ba 0 \u6642\u7684\u5e73\u5747\uff0cs \u662f\u6642\u9593\u6bcf\u589e\u52a0 1 \u7684\u5e73\u5747\u6210\u9577\u3002",
    # 原文：# 某一波沒來的人用 FIML
    "# \u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 FIML",
    "",
    unlist(blocks)
  ), collapse = "\n")
}

# 時間係數寫成最短的數字（0、1、2.5）
format_time <- function(t) sub("\\.?0+$", "", sprintf("%.4f", t))

# Mplus 的欄名最多 8 個字：D<構面序號>T<波次序號>
kitsui_scorefile_short <- function(map) {
  sprintf("D%dT%d", match(map$domain, unique(map$domain)), match(map$wave, unique(map$wave)))
}

#' MplusAutomation：和 lgm.R 相同的潛在成長模式，由 R 把資料傳給 Mplus（mplusObject() 與 mplusModeler()）
#'
#' 分數欄換成 Mplus 能用的短名 D1T1…（構面 d、波次 t），對照寫在建資料的那幾行；
#' 輸入檔與資料檔由 mplusModeler() 寫出（lgm_D1.inp），所以不用另外的 .dat 與列號對照
#' @return 一段 R 腳本（lgm_mplus.R）
#' @param same 腳本註解裡說「和哪個檔相同」；header 是第二行的註解（簡易模式用另一句）
#' @param single 只有一份量表（簡易模式）：短欄名 T1、T2…，不寫構面；avoid 是不建議放進縱貫模式的波次（名字是分數欄）
#' @noRd
kitsui_scorefile_mplus <- function(map, times, file = "scores.csv", codes = numeric(), same = "lgm.R",
                                   # 原文：# 分數檔：每人一列，每個構面每一波一個能力值
                                   header = "# \u5206\u6578\u6a94\uff1a\u6bcf\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u4e00\u500b\u80fd\u529b\u503c",
                                   single = FALSE, avoid = character()) {
  short <- if (single) sprintf("T%d", match(map$wave, unique(map$wave))) else kitsui_scorefile_short(map)
  avoid <- avoid[names(avoid) %in% map$score]
  waves <- unique(map$wave)
  domains <- unique(map$domain)
  blocks <- purrr::map(kitsui_scorefile_lgm_domains(map), \(d) {
    k <- which(map$domain == d)
    t <- times[match(map$wave[k], waves)]
    obj <- make.names(d)
    tag <- if (single) "growth" else paste0("D", match(d, domains))
    c(
      if (!single) sprintf("# %s: %s", tag, d),
      if (length(avoid) > 0) c(
        # 原文：# 不建議放進縱貫模式的波次（見「測驗資訊」分頁）：
        "# \u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u7684\u6ce2\u6b21\uff08\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\uff09\uff1a",
        # 原文：：
        sprintf("#   %s（%s）\uff1a%s", short[match(names(avoid), map$score)], names(avoid), avoid),
        # 原文：# 要排除時，把它從 MODEL 和 usevariables 刪掉，並在論文裡說明；保留時也要說明。
        "# \u8981\u6392\u9664\u6642\uff0c\u628a\u5b83\u5f9e MODEL \u548c usevariables \u522a\u6389\uff0c\u4e26\u5728\u8ad6\u6587\u88e1\u8aaa\u660e\uff1b\u4fdd\u7559\u6642\u4e5f\u8981\u8aaa\u660e\u3002"
      ),
      sprintf("model_%s <- mplusObject(", obj),
      if (single) "  TITLE = \"LGM;\"," else sprintf("  TITLE = \"LGM of %s;\",", tag),
      sprintf("  MODEL = \"i s | %s;\",", paste0(short[k], "@", format_time(t), collapse = " ")),
      "  OUTPUT = \"STANDARDIZED;\",",
      sprintf("  usevariables = %s,", kitsui_r(short[k])),
      "  rdata = mplus_data",
      ")",
      sprintf("fit_%s <- mplusModeler(model_%s, modelout = \"%s.inp\", run = 1L)", obj, obj,
              if (single) tag else paste0("lgm_", tag)),
      ""
    )
  })
  paste(c(
    "library(MplusAutomation)",
    header,
    kitsui_scorefile_read_lines(file, map$score, codes),
    # 原文：# Mplus 的欄名最多 8 個字：T1 是第 1 波（ability_t1），T2 是第 2 波
    if (single) "# Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff1aT1 \u662f\u7b2c 1 \u6ce2\uff08ability_t1\uff09\uff0cT2 \u662f\u7b2c 2 \u6ce2" else
      # 原文：# Mplus 的欄名最多 8 個字：D1T1 是第 1 個構面第 1 波
      "# Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff1aD1T1 \u662f\u7b2c 1 \u500b\u69cb\u9762\u7b2c 1 \u6ce2",
    "mplus_data <- data.frame(",
    sprintf("  %s = as.numeric(scores[[%s]])%s", short, vapply(map$score, kitsui_r, ""), c(rep(",", length(short) - 1), "")),
    ")",
    # 原文：# 潛在成長模式：和 %s 相同（殘差變異數自由估計，不做信度校正）。
    sprintf("# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff1a\u548c %s \u76f8\u540c\uff08\u6b98\u5dee\u8b8a\u7570\u6578\u81ea\u7531\u4f30\u8a08\uff0c\u4e0d\u505a\u4fe1\u5ea6\u6821\u6b63\uff09\u3002", same),
    # 原文：# 要先裝好 Mplus；某一波沒來的人用 Mplus 預設的 FIML
    "# \u8981\u5148\u88dd\u597d Mplus\uff1b\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 Mplus \u9810\u8a2d\u7684 FIML",
    "",
    unlist(blocks)
  ), collapse = "\n")
}

#' 分數檔的方法段落範本：LGM（每一波的分數直接當觀察變項，不做信度校正）、FIML、lavaan
#' @noRd
kitsui_scorefile_method <- function(times) {
  # 原文：、
  t_zh <- paste(format_time(times), collapse = "\u3001")
  t_en <- paste(format_time(times), collapse = ", ")
  list(
    # 原文：各構面的能力值以潛在成長模式（latent growth model, LGM; Bollen & Curran, 2006）分析，
    zh = paste0("\u5404\u69cb\u9762\u7684\u80fd\u529b\u503c\u4ee5\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08latent growth model, LGM; Bollen & Curran, 2006\uff09\u5206\u6790\uff0c",
                # 原文：時間係數是 %s。
                sprintf("\u6642\u9593\u4fc2\u6578\u662f %s\u3002", t_zh),
                # 原文：每一波的能力值直接作為觀察變項，殘差變異數自由估計：能力值的測量誤差進入各波的殘差，
                "\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u76f4\u63a5\u4f5c\u70ba\u89c0\u5bdf\u8b8a\u9805\uff0c\u6b98\u5dee\u8b8a\u7570\u6578\u81ea\u7531\u4f30\u8a08\uff1a\u80fd\u529b\u503c\u7684\u6e2c\u91cf\u8aa4\u5dee\u9032\u5165\u5404\u6ce2\u7684\u6b98\u5dee\uff0c",
                # 原文：不影響截距與斜率，因此不做信度校正。
                "\u4e0d\u5f71\u97ff\u622a\u8ddd\u8207\u659c\u7387\uff0c\u56e0\u6b64\u4e0d\u505a\u4fe1\u5ea6\u6821\u6b63\u3002",
                # 原文：缺席的波次以全訊息最大概似法（full information maximum likelihood, FIML; Enders & Bandalos, 2001）處理，
                "\u7f3a\u5e2d\u7684\u6ce2\u6b21\u4ee5\u5168\u8a0a\u606f\u6700\u5927\u6982\u4f3c\u6cd5\uff08full information maximum likelihood, FIML; Enders & Bandalos, 2001\uff09\u8655\u7406\uff0c",
                # 原文：分析使用 R 套件 lavaan（Rosseel, 2012）。
                "\u5206\u6790\u4f7f\u7528 R \u5957\u4ef6 lavaan\uff08Rosseel, 2012\uff09\u3002"),
    en = paste0("The abilities of each domain were analyzed with a latent growth model (LGM; Bollen & Curran, 2006), ",
                sprintf("with time coded %s. ", t_en),
                "Each wave's ability was an observed variable with a freely estimated residual variance: the ",
                "measurement error of the abilities goes into these residuals and does not bias the intercept and ",
                "slope, so no reliability correction was applied. ",
                "Missed waves were handled by full information maximum likelihood (FIML; Enders & Bandalos, 2001), ",
                "with the R package lavaan (Rosseel, 2012)."),
    refs = sort(unname(KITSUI_SIMPLE_REFS[c("bollen", "enders", "rosseel2012")]))
  )
}
