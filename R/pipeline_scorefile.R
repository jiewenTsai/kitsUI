# 分數檔（每人一列，每個構面每一波有 WLE 與 SE）：各構面各波次的信度、Var(WLE)、
# 單指標信度校正（SI）的誤差變異數，以及每個構面一個潛在成長模式（LGM）的 lavaan、Mplus 語法。
# 欄名照「構面_波次_wle」「構面_波次_se」配對（例如 lan_t1_wle、lan_t1_se）。
# 只有 WLE 與 SE 時算不出修正式邊際信度（真分數的變異數要用逐題作答估），所以信度由使用者填，
# 沒有填的用分離信度（滿分或 0 分多時偏低）。

#' 配對欄位：構面、波次、WLE 欄、SE 欄（照欄位出現的順序）
#' @param df 分數檔
#' @return list(map = tibble(domain, wave, wle, se), id = 猜的 id 欄, waves, problems)
#' @noRd
kitsui_scorefile_map <- function(df) {
  nm <- names(df)
  hit <- regmatches(nm, regexec("^(.+)_([^_]+)_(wle|se)$", nm, ignore.case = TRUE))
  ok <- lengths(hit) == 4
  parts <- tibble::tibble(col = nm[ok], domain = purrr::map_chr(hit[ok], 2),
                          wave = purrr::map_chr(hit[ok], 3), kind = tolower(purrr::map_chr(hit[ok], 4)))
  wle <- dplyr::filter(parts, .data$kind == "wle")
  se <- dplyr::filter(parts, .data$kind == "se")
  map <- wle |>
    dplyr::select("domain", "wave", wle = "col") |>
    dplyr::left_join(dplyr::select(se, "domain", "wave", se = "col"), by = c("domain", "wave"))
  problems <- c(
    # 原文：找不到「構面_波次_wle」「構面_波次_se」這樣的欄（例如 lan_t1_wle、lan_t1_se）。
    if (nrow(map) == 0) paste0("\u627e\u4e0d\u5230\u300c\u69cb\u9762_\u6ce2\u6b21_wle\u300d\u300c\u69cb\u9762_\u6ce2\u6b21_se\u300d\u9019\u6a23\u7684\u6b04\uff08\u4f8b\u5982 lan_t1_wle\u3001lan_t1_se\uff09\u3002"),
    # 原文：%s 沒有對應的 SE 欄（應該叫 %s）。
    if (any(is.na(map$se))) sprintf("%s \u6c92\u6709\u5c0d\u61c9\u7684 SE \u6b04\uff08\u61c9\u8a72\u53eb %s\uff09\u3002",
                                    # 原文：、
                                    paste(map$wle[is.na(map$se)], collapse = "\u3001"),
                                    paste(sub("_wle$", "_se", map$wle[is.na(map$se)], ignore.case = TRUE),
                                          # 原文：、
                                          collapse = "\u3001")),
    {
      cols <- c(map$wle, map$se[!is.na(map$se)])
      bad <- cols[!purrr::map_lgl(df[cols], is.numeric)]
      # 原文：%s 不是數字。 | 、
      if (length(bad) > 0) sprintf("%s \u4e0d\u662f\u6578\u5b57\u3002", paste(bad, collapse = "\u3001"))
    }
  )
  rest <- setdiff(nm, parts$col)
  id <- if (any(tolower(rest) == "id")) rest[tolower(rest) == "id"][1] else if (length(rest) > 0) rest[1] else NA
  list(map = map, id = id, waves = unique(map$wave), domains = unique(map$domain), problems = problems)
}

#' 每個構面每一波一列：人數、Var(WLE)、SE 平方的平均、分離信度、用的信度與來源、SI 的誤差變異數
#' @param rel 使用者填的信度：和 map 同順序的數字向量（NA 是沒填）
#' @noRd
kitsui_scorefile_info <- function(df, map, rel = rep(NA_real_, nrow(map))) {
  rows <- purrr::pmap(map, \(domain, wave, wle, se) {
    x <- df[[wle]]
    s <- df[[se]][!is.na(x)]
    x <- x[!is.na(x)]
    v <- if (length(x) >= 2) stats::var(x) else NA_real_
    tibble::tibble(domain = domain, wave = wave, n = length(x), var_wle = v,
                   mean_se2 = mean(s^2, na.rm = TRUE),
                   separation = 1 - mean(s^2, na.rm = TRUE) / v)
  })
  info <- dplyr::bind_rows(rows)
  rel <- ifelse(is.finite(rel) & rel > 0 & rel < 1, rel, NA_real_)
  info$reliability <- dplyr::coalesce(rel, info$separation)
  info$source <- ifelse(is.na(rel), "separation", "input")
  info$error_var <- (1 - info$reliability) * info$var_wle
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
    t <- times[match(m$wave, waves)]
    f <- paste0("f", seq_len(nrow(m)))
    obj <- make.names(d)
    c(
      # 原文：# %s：每一波的誤差變異數 = (1 - 信度) × 這一波 WLE 的變異數
      sprintf("# %s\uff1a\u6bcf\u4e00\u6ce2\u7684\u8aa4\u5dee\u8b8a\u7570\u6578 = (1 - \u4fe1\u5ea6) \u00d7 \u9019\u4e00\u6ce2 WLE \u7684\u8b8a\u7570\u6578", d),
      # 原文：#   %s：(1 - %.4f) × %.4f = %.4f
      sprintf("#   %s\uff1a(1 - %.4f) \u00d7 %.4f = %.4f", m$wle, m$reliability, m$var_wle, m$error_var),
      sprintf("model_%s <- \"", obj),
      sprintf("  %s =~ 1*%s", f, m$wle),
      sprintf("  %s ~~ %.4f*%s", m$wle, m$error_var, m$wle),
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
    # 原文：# 分數檔：每人一列，每個構面每一波有 WLE（_wle）與 SE（_se）
    "# \u5206\u6578\u6a94\uff1a\u6bcf\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u6709 WLE\uff08_wle\uff09\u8207 SE\uff08_se\uff09",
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

#' Mplus 的資料檔：第一欄是列號（ROW），每個 WLE 一欄，短欄名 D1T1…（構面 d、波次 t），遺漏是 -999
#' @noRd
kitsui_scorefile_mplus_data <- function(df, map) {
  short <- kitsui_scorefile_short(map)
  out <- data.frame(ROW = seq_len(nrow(df)))
  for (k in seq_len(nrow(map))) out[[short[k]]] <- df[[map$wle[k]]]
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
  domains <- names(which(table(factor(map$domain, unique(map$domain))) >= 3))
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
      sprintf("  ! %s = %s; error variance = (1 - %.4f) * %.4f", v, ascii(m$wle), m$reliability, m$var_wle),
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
kitsui_scorefile_method <- function(info, times) {
  # 原文：、
  t_zh <- paste(format_time(times), collapse = "\u3001")
  t_en <- paste(format_time(times), collapse = ", ")
  sep <- info$source == "separation"
  # 原文：、
  cells <- \(x) paste(sprintf("%s %s", info$domain[x], info$wave[x]), collapse = "\u3001")
  rel_zh <- c(
    # 原文：%s信度使用邊際信度（marginal reliability; Green et al., 1984）。
    if (any(!sep)) sprintf("%s\u4fe1\u5ea6\u4f7f\u7528\u908a\u969b\u4fe1\u5ea6\uff08marginal reliability; Green et al., 1984\uff09\u3002",
                           # 原文： 的
                           if (any(sep)) paste0(cells(!sep), " \u7684") else ""),
    # 原文：%s的信度使用分離信度（person separation reliability; Wright & Masters, 1982）。
    if (any(sep)) sprintf("%s\u7684\u4fe1\u5ea6\u4f7f\u7528\u5206\u96e2\u4fe1\u5ea6\uff08person separation reliability; Wright & Masters, 1982\uff09\u3002",
                          if (any(!sep)) paste0(cells(sep), " ") else "")
  )
  rel_en <- c(
    if (any(!sep)) sprintf("The reliability was the marginal reliability (Green et al., 1984)%s.",
                           # 原文：、
                           if (any(sep)) paste0(" for ", gsub("\u3001", ", ", cells(!sep))) else ""),
    if (any(sep)) sprintf("The person separation reliability (Wright & Masters, 1982) was used%s.",
                          # 原文：、
                          if (any(!sep)) paste0(" for ", gsub("\u3001", ", ", cells(sep))) else "")
  )
  keys <- c("bollen", "savalei", "enders", "rosseel2012", "green"[any(!sep)], "wright_masters"[any(sep)])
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
