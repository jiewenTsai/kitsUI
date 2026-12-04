# 分數檔（每人一列，每個構面每一波一個能力值，可以有 SE）：各構面各波次的信度、分數的變異數、
# 單指標信度校正（SI）的誤差變異數，以及每個構面一個潛在成長模式（LGM）的 lavaan、Mplus 語法。
# 哪一欄是哪個構面哪一波由使用者選（kitsui_scorefile_guess() 先猜：構面_波次_wle 與 構面_波次_se，
# 或 構面_eap 這樣只有一波的欄）。只有分數與 SE 時算不出 Bechger 信度（要題目參數和逐題作答估的
# 能力分布），所以信度由使用者填，沒有填的用分離信度（要有 SE；滿分或 0 分多時偏低）。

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

#' 每個構面每一波一列：人數、分數的變異數、SE 平方的平均、分離信度、用的信度與來源、SI 的誤差變異數
#' @param rel 使用者填的信度：和 map 同順序的數字向量（NA 是沒填）
#' @return source 是 input（填的）、separation（分離信度）或 none（沒填也沒有 SE：無法校正，error_var 是 NA）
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
  rel <- ifelse(is.finite(rel) & rel > 0 & rel < 1, rel, NA_real_)
  info$reliability <- dplyr::coalesce(rel, info$separation)
  info$source <- dplyr::case_when(!is.na(rel) ~ "input", !is.na(info$separation) ~ "separation", .default = "none")
  info$error_var <- (1 - info$reliability) * info$var_score
  info
}

#' lavaan：每個構面一個潛在成長模式，每一波單指標信度校正（數字直接寫在模式裡）
#' @param info kitsui_scorefile_info()；map 給欄名；times 每一波的時間（照 waves 的順序）
#' @noRd
kitsui_scorefile_lavaan <- function(info, map, times, file = "scores.csv") {
  read <- if (grepl("\\.sav$", file, ignore.case = TRUE)) sprintf("scores <- haven::read_sav(\"%s\")", file) else
    sprintf("scores <- readr::read_csv(\"%s\")", file)
  waves <- unique(map$wave)
  blocks <- purrr::map(unique(map$domain), \(d) {
    m <- dplyr::left_join(map[map$domain == d, ], info, by = c("domain", "wave"))
    if (nrow(m) < 3) {
      # 原文：# %s：只有 %d 波，線性成長模式至少要 3 波，這裡不跑
      return(c(sprintf("# %s\uff1a\u53ea\u6709 %d \u6ce2\uff0c\u7dda\u6027\u6210\u9577\u6a21\u5f0f\u81f3\u5c11\u8981 3 \u6ce2\uff0c\u9019\u88e1\u4e0d\u8dd1", d, nrow(m)), ""))
    }
    if (anyNA(m$error_var)) {
      # 原文：# %s：%s 沒有信度（沒填也沒有 SE），算不出誤差變異數，這裡不跑
      return(c(sprintf("# %s\uff1a%s \u6c92\u6709\u4fe1\u5ea6\uff08\u6c92\u586b\u4e5f\u6c92\u6709 SE\uff09\uff0c\u7b97\u4e0d\u51fa\u8aa4\u5dee\u8b8a\u7570\u6578\uff0c\u9019\u88e1\u4e0d\u8dd1", d,
                       # 原文：、
                       paste(m$wave[is.na(m$error_var)], collapse = "\u3001")), ""))
    }
    t <- times[match(m$wave, waves)]
    f <- paste0("f", seq_len(nrow(m)))
    obj <- make.names(d)
    c(
      # 原文：# %s：每一波的誤差變異數 = (1 - 信度) × 這一波分數的變異數
      sprintf("# %s\uff1a\u6bcf\u4e00\u6ce2\u7684\u8aa4\u5dee\u8b8a\u7570\u6578 = (1 - \u4fe1\u5ea6) \u00d7 \u9019\u4e00\u6ce2\u5206\u6578\u7684\u8b8a\u7570\u6578", d),
      # 原文：#   %s：(1 - %.4f) × %.4f = %.4f
      sprintf("#   %s\uff1a(1 - %.4f) \u00d7 %.4f = %.4f", m$score, m$reliability, m$var_score, m$error_var),
      sprintf("model_%s <- \"", obj),
      sprintf("  %s =~ 1*%s", f, m$score),
      sprintf("  %s ~~ %.4f*%s", m$score, m$error_var, m$score),
      sprintf("  %s ~ 0*1", f),
      paste0("  i =~ ", paste0("1*", f, collapse = " + ")),
      paste0("  s =~ ", paste0(format_time(t), "*", f, collapse = " + ")),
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
    read,
    # 原文：# 潛在成長模式（LGM）：f 是每一波的能力（單指標信度校正：
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08LGM\uff09\uff1af \u662f\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\uff08\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff1a",
    # 原文：# 負荷 1、誤差變異數固定）。i 是時間為 0 時的平均，
    "# \u8ca0\u8377 1\u3001\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\uff09\u3002i \u662f\u6642\u9593\u70ba 0 \u6642\u7684\u5e73\u5747\uff0c",
    # 原文：# s 是時間每增加 1 的平均成長。某一波沒來的人用 FIML
    "# s \u662f\u6642\u9593\u6bcf\u589e\u52a0 1 \u7684\u5e73\u5747\u6210\u9577\u3002\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 FIML",
    "",
    unlist(blocks)
  ), collapse = "\n")
}

# 時間係數寫成最短的數字（0、1、2.5）
format_time <- function(t) sub("\\.?0+$", "", sprintf("%.4f", t))

#' Mplus 的資料檔：第一欄是列號（ROW），每個分數一欄，短欄名 D1T1…（構面 d、波次 t），遺漏是 -999
#' @noRd
kitsui_scorefile_mplus_data <- function(df, map) {
  short <- kitsui_scorefile_short(map)
  out <- data.frame(ROW = seq_len(nrow(df)))
  for (k in seq_len(nrow(map))) out[[short[k]]] <- df[[map$score[k]]]
  out
}

# Mplus 的欄名最多 8 個字：D<構面序號>T<波次序號>
kitsui_scorefile_short <- function(map) {
  sprintf("D%dT%d", match(map$domain, unique(map$domain)), match(map$wave, unique(map$wave)))
}

#' Mplus：一個構面一個 .inp（只用英文與數字：Mplus 不一定讀得懂中文）
#' @return 具名的字串向量：名稱是檔名（lgm_<構面>.inp）
#' @noRd
kitsui_scorefile_mplus <- function(info, map, times, dat = "scores_mplus.dat") {
  short <- kitsui_scorefile_short(map)
  waves <- unique(map$wave)
  wrap <- \(words, lead) {
    lines <- kitsui_code_pack(words, width = 76, indent = "    ", sep = "")
    lines[1] <- paste0("  ", lead, " ", trimws(lines[1]))
    lines[length(lines)] <- paste0(lines[length(lines)], ";")
    lines
  }
  # 線性成長模式至少要 3 波
  # 每一波都要有誤差變異數
  domains <- names(which(table(factor(map$domain, unique(map$domain))) >= 3))
  full <- dplyr::left_join(map, info, by = c("domain", "wave"))
  domains <- setdiff(domains, unique(full$domain[is.na(full$error_var)]))
  out <- purrr::map_chr(domains, \(d) {
    k <- which(map$domain == d)
    m <- dplyr::left_join(map[k, ], info, by = c("domain", "wave"))
    v <- short[k]
    f <- paste0("F", seq_along(k))
    t <- times[match(m$wave, waves)]
    paste(c(
      sprintf("TITLE: LGM of %s with single-indicator reliability correction (SI);", ascii(d)),
      "DATA: FILE = scores_mplus.dat;",
      "VARIABLE:",
      wrap(c("ROW", short), "NAMES ="),
      wrap(v, "USEVARIABLES ="),
      "  IDVARIABLE = ROW;",
      "  MISSING = ALL (-999);",
      "MODEL:",
      sprintf("  ! %s = %s; error variance = (1 - %.4f) * %.4f", v, ascii(m$score), m$reliability, m$var_score),
      sprintf("  %s BY %s@1;", f, v),
      sprintf("  %s@%.4f;", v, m$error_var),
      sprintf("  [%s@0];", v),
      paste0("  i s | ", paste0(f, "@", format_time(t), collapse = " "), ";"),
      "OUTPUT: STANDARDIZED;"
    ), collapse = "\n")
  })
  stats::setNames(out, paste0("lgm_", make.names(domains), ".inp"))
}

# 非 ASCII 的字換成 ?（Mplus 的輸入檔只放英文）
ascii <- function(x) iconv(x, "UTF-8", "ASCII", sub = "?")

#' 分數檔的方法段落範本：LGM、每一波 SI、信度的來源、FIML、lavaan
#' @noRd
kitsui_scorefile_method <- function(info, times, kind = "wle") {
  # 原文：、
  t_zh <- paste(format_time(times), collapse = "\u3001")
  t_en <- paste(format_time(times), collapse = ", ")
  info <- info[info$source != "none", , drop = FALSE]
  sep <- info$source == "separation"
  inp <- info$source == "input"
  wle <- identical(kind, "wle")
  # 原文：、
  cells <- \(x) paste(sprintf("%s %s", info$domain[x], info$wave[x]), collapse = "\u3001")
  rel_zh <- c(
    # 原文：%s信度使用 WLE 的重測信度（Bechger et al., 2003）。 | %s信度使用（請填信度的來源）。
    if (any(inp)) sprintf(if (wle) "%s\u4fe1\u5ea6\u4f7f\u7528 WLE \u7684\u91cd\u6e2c\u4fe1\u5ea6\uff08Bechger et al., 2003\uff09\u3002" else "%s\u4fe1\u5ea6\u4f7f\u7528\uff08\u8acb\u586b\u4fe1\u5ea6\u7684\u4f86\u6e90\uff09\u3002",
                          # 原文： 的
                          if (any(sep)) paste0(cells(inp), " \u7684") else ""),
    # 原文：%s的信度使用分離信度（person separation reliability; Wright & Masters, 1982）。
    if (any(sep)) sprintf("%s\u7684\u4fe1\u5ea6\u4f7f\u7528\u5206\u96e2\u4fe1\u5ea6\uff08person separation reliability; Wright & Masters, 1982\uff09\u3002",
                          if (any(inp)) paste0(cells(sep), " ") else "")
  )
  rel_en <- c(
    if (any(inp)) sprintf(if (wle) "The reliability was the retest reliability of the WLE (Bechger et al., 2003)%s." else
                            "The reliability was (fill in its source)%s.",
                          # 原文：、
                          if (any(sep)) paste0(" for ", gsub("\u3001", ", ", cells(inp))) else ""),
    if (any(sep)) sprintf("The person separation reliability (Wright & Masters, 1982) was used%s.",
                          # 原文：、
                          if (any(inp)) paste0(" for ", gsub("\u3001", ", ", cells(sep))) else "")
  )
  keys <- c("bollen", "savalei", "enders", "rosseel2012", "bechger"[any(inp) && wle], "wright_masters"[any(sep)])
  list(
    # 原文：各構面的能力值以潛在成長模式（latent growth model, LGM; Bollen & Curran, 2006）分析，
    zh = paste0("\u5404\u69cb\u9762\u7684\u80fd\u529b\u503c\u4ee5\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08latent growth model, LGM; Bollen & Curran, 2006\uff09\u5206\u6790\uff0c",
                # 原文：時間係數是 %s。
                sprintf("\u6642\u9593\u4fc2\u6578\u662f %s\u3002", t_zh),
                # 原文：每一波的能力值以單指標信度校正（single-indicator reliability correction, SI; Savalei, 2019）
                "\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u4ee5\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08single-indicator reliability correction, SI; Savalei, 2019\uff09",
                # 原文：作為潛在變項的唯一指標，負荷固定為 1，誤差變異數固定為（1 − 該波的信度）× 該波能力值的變異數。
                "\u4f5c\u70ba\u6f5b\u5728\u8b8a\u9805\u7684\u552f\u4e00\u6307\u6a19\uff0c\u8ca0\u8377\u56fa\u5b9a\u70ba 1\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\uff081 \u2212 \u8a72\u6ce2\u7684\u4fe1\u5ea6\uff09\u00d7 \u8a72\u6ce2\u80fd\u529b\u503c\u7684\u8b8a\u7570\u6578\u3002",
                paste(rel_zh, collapse = ""),
                # 原文：缺席的波次以全訊息最大概似法（full information maximum likelihood, FIML; Enders & Bandalos, 2001）處理，
                "\u7f3a\u5e2d\u7684\u6ce2\u6b21\u4ee5\u5168\u8a0a\u606f\u6700\u5927\u6982\u4f3c\u6cd5\uff08full information maximum likelihood, FIML; Enders & Bandalos, 2001\uff09\u8655\u7406\uff0c",
                # 原文：分析使用 R 套件 lavaan（Rosseel, 2012）。
                "\u5206\u6790\u4f7f\u7528 R \u5957\u4ef6 lavaan\uff08Rosseel, 2012\uff09\u3002"),
    en = paste0("The abilities of each domain were analyzed with a latent growth model (LGM; Bollen & Curran, 2006), ",
                sprintf("with time coded %s. ", t_en),
                "Each wave's ability was the only indicator of a latent variable (single-indicator reliability ",
                "correction, SI; Savalei, 2019), with its loading fixed at 1 and its error variance fixed at ",
                # 原文：(1 − reliability) times the variance of the abilities in that wave. 
                "(1 \u2212 reliability) times the variance of the abilities in that wave. ",
                paste(rel_en, collapse = " "), " ",
                "Missed waves were handled by full information maximum likelihood (FIML; Enders & Bandalos, 2001), ",
                "with the R package lavaan (Rosseel, 2012)."),
    refs = sort(unname(KITSUI_SIMPLE_REFS[keys]))
  )
}
