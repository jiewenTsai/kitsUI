# 簡易模式的 growth_mplus.R：和 growth.R 相同的潛在成長模式，由 R 套件 MplusAutomation 跑 Mplus
# （mplusObject() 與 mplusModeler() 寫出輸入檔、資料檔並執行）。Mplus 的欄名最多 8 個字，
# 所以 ability_t1… 換成 T1…
# 另有 SI 放進 STARTS 模式的 si_starts.R（lavaan）與 si_starts_mplus.R

# 時間係數寫成最短的數字（0、1、2.5）
format_time <- function(t) sub("\\.?0+$", "", sprintf("%.4f", t))

#' 不建議放進縱貫模式的波次寫成註解（growth.R、growth_mplus.R、si.R、si_starts.R、si_starts_mplus.R 共用）
#'
#' 原因（例如滿分 25%）只寫在畫面上，語法檔只列欄名和這個檔案排除一波的做法
#' @param cols 不建議的欄（ability_t4）
#' @param how 這個檔案排除一波的做法（幾行註解）
#' @noRd
kitsui_avoid_comment <- function(cols, how) {
  if (length(cols) == 0) return(character())
  c(
    # 原文：不建議放進縱貫模式（原因見「測驗資訊」分頁）： | 、
    sprintf("# \u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\uff08\u539f\u56e0\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\uff09\uff1a%s", paste(cols, collapse = "\u3001")),
    how,
    # 原文：排除或保留都要在論文裡說明。
    "# \u6392\u9664\u6216\u4fdd\u7559\u90fd\u8981\u5728\u8ad6\u6587\u88e1\u8aaa\u660e\u3002"
  )
}

#' Mplus 版的成長模式語法
#' @param times 有能力值的波次（scores.csv 的 ability_t1… 的數字）；時間係數是 times − 1，和 growth.R 一樣
#' @param avoid kitsui_simple_growth_avoid()：不建議放進縱貫模式的波次，寫在註解裡（模式照樣放）
#' @return 一段 R 腳本（growth_mplus.R）
#' @noRd
kitsui_simple_growth_mplus <- function(times, avoid = character()) {
  cols <- paste0("ability_t", times)
  short <- paste0("T", seq_along(times))
  k <- match(names(avoid), cols)
  k <- k[!is.na(k)]
  how <- if (length(k) > 0) c(
    # 原文：例如排除 | （ | ）：刪掉 | 裡的 | ，
    sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff08%s\uff09\uff1a\u522a\u6389 MODEL \u88e1\u7684 %s@%s\uff0c", short[k[1]], cols[k[1]], short[k[1]],
            format_time(times[k[1]] - 1)),
    # 原文：並把 | 裡的 | 刪掉。
    sprintf("# \u4e26\u628a usevariables \u88e1\u7684 \"%s\" \u522a\u6389\u3002", short[k[1]])
  )
  model <- if (length(times) < 3) {
    # 原文：只有 | 波，線性成長模式至少要 | 波，這裡不跑
    sprintf("# \u53ea\u6709 %d \u6ce2\uff0c\u7dda\u6027\u6210\u9577\u6a21\u5f0f\u81f3\u5c11\u8981 3 \u6ce2\uff0c\u9019\u88e1\u4e0d\u8dd1", length(times))
  } else c(
    kitsui_avoid_comment(cols[k], how),
    "model_ability <- mplusObject(",
    "  TITLE = \"LGM;\",",
    sprintf("  MODEL = \"i s | %s;\",", paste0(short, "@", format_time(times - 1), collapse = " ")),
    "  OUTPUT = \"STANDARDIZED;\",",
    sprintf("  usevariables = %s,", kitsui_r(short)),
    "  rdata = mplus_data",
    ")",
    "fit_ability <- mplusModeler(model_ability, modelout = \"growth.inp\",",
    "                            run = 1L)"
  )
  paste(c(
    kitsui_mplus_data_lines(cols, short),
    # 原文：潛在成長模式：和 | 相同（殘差變異數自由估計，不做信度校正）。
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff1a\u548c growth.R \u76f8\u540c\uff08\u6b98\u5dee\u8b8a\u7570\u6578\u81ea\u7531\u4f30\u8a08\uff0c\u4e0d\u505a\u4fe1\u5ea6\u6821\u6b63\uff09\u3002",
    # 原文：要先裝好 | ；某一波沒來的人用 | 預設的
    "# \u8981\u5148\u88dd\u597d Mplus\uff1b\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 Mplus \u9810\u8a2d\u7684 FIML",
    "",
    model,
    ""
  ), collapse = "\n")
}

# 讀 scores.csv、把 ability_t1… 換成 Mplus 的短名 T1…（growth_mplus.R 與 si_starts_mplus.R 共用）
kitsui_mplus_data_lines <- function(cols, short) {
  c(
    "library(MplusAutomation)",
    # 原文：：簡易模式下載的能力值，每人一列
    "# scores.csv\uff1a\u7c21\u6613\u6a21\u5f0f\u4e0b\u8f09\u7684\u80fd\u529b\u503c\uff0c\u6bcf\u4eba\u4e00\u5217",
    "scores <- readr::read_csv(\"scores.csv\")",
    # 原文：的欄名最多 | 個字： | 是第 | 波（ | ）， | 是第 | 波
    "# Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff1aT1 \u662f\u7b2c 1 \u6ce2\uff08ability_t1\uff09\uff0cT2 \u662f\u7b2c 2 \u6ce2",
    "mplus_data <- data.frame(",
    sprintf("  %s = as.numeric(scores[[%s]])%s", short, vapply(cols, kitsui_r, ""), c(rep(",", length(short) - 1), "")),
    ")"
  )
}

#' 單指標信度校正（SI）放進 STARTS 模式：lavaan 版（si_starts.R）
#'
#' STARTS（stable trait, autoregressive trait, state; Kenny & Zautra, 2001）：每一波的能力值 =
#' 穩定特質 trait + 自我迴歸的部分 ar_t + 測量誤差。測量誤差（STARTS 的 state）的變異數用 SI 固定為
#' error_var，不另外估計；ar_t 之間的自我迴歸係數因此不會被測量誤差低估。
#' 和 RI-CLPM（Hamaker et al., 2015）只有一個變項時相同。
#' @param rl res$reliability（time、error_var）；avoid 同 growth.R
#' @return 一段 R 腳本；有 error_var 的波次少於 3 波時是 NULL
#' @noRd
kitsui_simple_si_starts_code <- function(rl, avoid = character()) {
  rl <- rl[!is.na(rl$error_var), , drop = FALSE]
  if (nrow(rl) < 3) return(NULL)
  cols <- paste0("ability_t", rl$time)
  ar <- paste0("ar", seq_along(cols))
  k <- match(names(avoid), cols)
  k <- k[!is.na(k)]
  how <- if (length(k) > 0) c(
    # 原文：例如排除 | ：刪掉以 | 或 | 開頭的行，
    sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff1a\u522a\u6389\u4ee5 %s \u6216 %s \u958b\u982d\u7684\u884c\uff0c", cols[k[1]], ar[k[1]], cols[k[1]]),
    # 原文：再刪掉 | 裡的 | （連同旁邊的 | ）。
    sprintf("# \u518d\u522a\u6389 trait =~ \u88e1\u7684 1*%s\uff08\u9023\u540c\u65c1\u908a\u7684 +\uff09\u3002", cols[k[1]]),
    # 原文：排除中間的波次時，下一波的 | 改由前一個留下的波次預測。
    if (any(k > 1 & k < length(cols))) "# \u6392\u9664\u4e2d\u9593\u7684\u6ce2\u6b21\u6642\uff0c\u4e0b\u4e00\u6ce2\u7684 ar \u6539\u7531\u524d\u4e00\u500b\u7559\u4e0b\u7684\u6ce2\u6b21\u9810\u6e2c\u3002",
    # 原文：排除第一波時，把 | 的 | 改成下一個留下的波次。
    if (any(k == 1)) "# \u6392\u9664\u7b2c\u4e00\u6ce2\u6642\uff0c\u628a trait ~~ 0*ar1 \u7684 ar1 \u6539\u6210\u4e0b\u4e00\u500b\u7559\u4e0b\u7684\u6ce2\u6b21\u3002"
  )
  pack <- kitsui_code_pack(paste0("1*", cols), indent = "    ", sep = " +")
  paste(c(
    "library(lavaan)",
    # 原文：：一個人一列，每個波次一欄（ | 、 | …）
    "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u6ce2\u6b21\u4e00\u6b04\uff08ability_t1\u3001ability_t2\u2026\uff09",
    "scores <- readr::read_csv(\"scores.csv\")",
    "",
    # 原文：模式（ | ）加單指標信度校正（ | ）。
    "# STARTS \u6a21\u5f0f\uff08Kenny & Zautra, 2001\uff09\u52a0\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u3002",
    # 原文：每一波的能力值 | 穩定特質 | 這一波的起伏 | 測量誤差。
    "# \u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c = \u7a69\u5b9a\u7279\u8cea trait + \u9019\u4e00\u6ce2\u7684\u8d77\u4f0f ar + \u6e2c\u91cf\u8aa4\u5dee\u3002",
    # 原文：：前一波偏離自己特質的部分，有多少帶到下一波。
    "# ar2 ~ ar1\uff1a\u524d\u4e00\u6ce2\u504f\u96e2\u81ea\u5df1\u7279\u8cea\u7684\u90e8\u5206\uff0c\u6709\u591a\u5c11\u5e36\u5230\u4e0b\u4e00\u6ce2\u3002",
    # 原文：測量誤差的變異數固定為測驗資訊表的 | （算法見 | ），
    "# \u6e2c\u91cf\u8aa4\u5dee\u7684\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u6e2c\u9a57\u8cc7\u8a0a\u8868\u7684 error_var\uff08\u7b97\u6cd5\u898b si.R\uff09\uff0c",
    # 原文：也就是 | 的 | 變異數用 | 固定，不另外估計。
    "# \u4e5f\u5c31\u662f STARTS \u7684 state \u8b8a\u7570\u6578\u7528 SI \u56fa\u5b9a\uff0c\u4e0d\u53e6\u5916\u4f30\u8a08\u3002",
    kitsui_avoid_comment(cols[k], how),
    "model_starts <- \"",
    "  trait =~", pack,
    sprintf("  %s =~ 1*%s", ar, cols),
    sprintf("  %s ~~ %.4f*%s", cols, rl$error_var, cols),
    sprintf("  %s ~ %s", ar[-1], ar[-length(ar)]),
    "  trait ~~ 0*ar1",
    "\"",
    # 原文：若 | 警告 | ：
    "# \u82e5 lavaan \u8b66\u544a some estimated lv variances are negative\uff1a",
    # 原文：看 | 裡 | 下的 | 與 | 。
    "# \u770b summary() \u88e1 Variances \u4e0b\u7684 trait \u8207 ar\u3002",
    # 原文：負值接近 | 而且不顯著時，可以固定為 | 再跑
    "# \u8ca0\u503c\u63a5\u8fd1 0 \u800c\u4e14\u4e0d\u986f\u8457\u6642\uff0c\u53ef\u4ee5\u56fa\u5b9a\u70ba 0 \u518d\u8dd1",
    # 原文：（例如在模式裡加一行 | ），論文裡說明。
    "# \uff08\u4f8b\u5982\u5728\u6a21\u5f0f\u88e1\u52a0\u4e00\u884c ar2 ~~ 0*ar2\uff09\uff0c\u8ad6\u6587\u88e1\u8aaa\u660e\u3002",
    "fit_starts <- sem(model_starts, data = scores, missing = \"fiml\")",
    "summary(fit_starts, fit.measures = TRUE, standardized = TRUE)",
    "",
    # 原文：用穩定特質預測其他變項 | 時：先用 | 把 | 併進 | ，
    "# \u7528\u7a69\u5b9a\u7279\u8cea\u9810\u6e2c\u5176\u4ed6\u8b8a\u9805 y \u6642\uff1a\u5148\u7528 id \u628a y \u4f75\u9032 scores\uff0c",
    # 原文：再在模式裡加一行
    "# \u518d\u5728\u6a21\u5f0f\u88e1\u52a0\u4e00\u884c y ~ trait"
  ), collapse = "\n")
}

#' 單指標信度校正（SI）放進 STARTS 模式：Mplus 版（si_starts_mplus.R），和 si_starts.R 相同的模式
#' @noRd
kitsui_simple_si_starts_mplus <- function(rl, avoid = character()) {
  rl <- rl[!is.na(rl$error_var), , drop = FALSE]
  if (nrow(rl) < 3) return(NULL)
  cols <- paste0("ability_t", rl$time)
  short <- paste0("T", seq_along(cols))
  ar <- paste0("ar", seq_along(cols))
  k <- match(names(avoid), cols)
  k <- k[!is.na(k)]
  how <- if (length(k) > 0) c(
    # 原文：例如排除 | （ | ）：刪掉 | 裡以 | 或 | 開頭的行、
    sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff08%s\uff09\uff1a\u522a\u6389 MODEL \u88e1\u4ee5 %s \u6216 %s \u958b\u982d\u7684\u884c\u3001", short[k[1]], cols[k[1]], ar[k[1]], short[k[1]]),
    # 原文：裡的 | ，以及 | 裡的 | 。
    sprintf("# trait BY \u88e1\u7684 %s@1\uff0c\u4ee5\u53ca usevariables \u88e1\u7684 \"%s\"\u3002", short[k[1]], short[k[1]]),
    # 原文：排除中間的波次時，下一波的 | 改由前一個留下的波次預測。
    if (any(k > 1 & k < length(cols))) "# \u6392\u9664\u4e2d\u9593\u7684\u6ce2\u6b21\u6642\uff0c\u4e0b\u4e00\u6ce2\u7684 ar \u6539\u7531\u524d\u4e00\u500b\u7559\u4e0b\u7684\u6ce2\u6b21\u9810\u6e2c\u3002",
    # 原文：排除第一波時，把 | 的 | 改成下一個留下的波次。
    if (any(k == 1)) "# \u6392\u9664\u7b2c\u4e00\u6ce2\u6642\uff0c\u628a trait WITH ar1@0 \u7684 ar1 \u6539\u6210\u4e0b\u4e00\u500b\u7559\u4e0b\u7684\u6ce2\u6b21\u3002"
  )
  paste(c(
    kitsui_mplus_data_lines(cols, short),
    # 原文：模式加 | ：和 | 相同。 | 後面的 | 是固定的負荷，
    "# STARTS \u6a21\u5f0f\u52a0 SI\uff1a\u548c si_starts.R \u76f8\u540c\u3002BY \u5f8c\u9762\u7684 @1 \u662f\u56fa\u5b9a\u7684\u8ca0\u8377\uff0c",
    # 原文：是固定的測量誤差變異數， | 是自我迴歸。
    "# T1@0.xxxx \u662f\u56fa\u5b9a\u7684\u6e2c\u91cf\u8aa4\u5dee\u8b8a\u7570\u6578\uff0cON \u662f\u81ea\u6211\u8ff4\u6b78\u3002",
    # 原文：要先裝好 | ；某一波沒來的人用 | 預設的
    "# \u8981\u5148\u88dd\u597d Mplus\uff1b\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 Mplus \u9810\u8a2d\u7684 FIML",
    "",
    kitsui_avoid_comment(cols[k], how),
    # 原文：某個變異數是負的、接近 | 而且不顯著時，
    "# \u67d0\u500b\u8b8a\u7570\u6578\u662f\u8ca0\u7684\u3001\u63a5\u8fd1 0 \u800c\u4e14\u4e0d\u986f\u8457\u6642\uff0c",
    # 原文：可以固定為 | （例如 | ）再跑，論文裡說明。
    "# \u53ef\u4ee5\u56fa\u5b9a\u70ba 0\uff08\u4f8b\u5982 ar2@0;\uff09\u518d\u8dd1\uff0c\u8ad6\u6587\u88e1\u8aaa\u660e\u3002",
    "model_starts <- mplusObject(",
    "  TITLE = \"STARTS with SI;\",",
    "  MODEL = \"",
    sprintf("    trait BY %s;", paste0(short, "@1", collapse = " ")),
    sprintf("    %s BY %s@1;", ar, short),
    sprintf("    %s@%.4f;", short, rl$error_var),
    sprintf("    %s ON %s;", ar[-1], ar[-length(ar)]),
    "    trait WITH ar1@0;\",",
    "  OUTPUT = \"STANDARDIZED;\",",
    sprintf("  usevariables = %s,", kitsui_r(short)),
    "  rdata = mplus_data",
    ")",
    "fit_starts <- mplusModeler(model_starts, modelout = \"si_starts.inp\",",
    "                           run = 1L)",
    ""
  ), collapse = "\n")
}
