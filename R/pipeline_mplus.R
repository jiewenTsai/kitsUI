# 簡易模式的 growth_mplus.R：和 growth.R 相同的潛在成長模式，由 R 套件 MplusAutomation 跑 Mplus
# （mplusObject() 與 mplusModeler() 寫出輸入檔、資料檔並執行）。Mplus 的欄名最多 8 個字，
# 所以 ability_t1… 換成 T1…
# 另有 SI 放進潛在成長模式的 si_lgm.R（lavaan）與 si_lgm_mplus.R

# 時間係數寫成最短的數字（0、1、2.5）
format_time <- function(t) sub("\\.?0+$", "", sprintf("%.4f", t))

#' 不建議放進縱貫模式的波次寫成註解（growth.R、growth_mplus.R、si.R、si_lgm.R、si_lgm_mplus.R 共用）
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

# 讀 scores.csv、把 ability_t1… 換成 Mplus 的短名 T1…（growth_mplus.R 與 si_lgm_mplus.R 共用）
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

#' 單指標信度校正（SI）放進潛在成長模式：lavaan 版（si_lgm.R）
#'
#' 每一波的能力值是潛在變項 f 的唯一指標（負荷 1、誤差變異數固定為 error_var），
#' 截距 i、斜率 s 建在 f1、f2… 上，時間係數 time − 1（和 growth.R 一樣）
#' @param rl res$reliability（time、error_var）；avoid 同 growth.R
#' @return 一段 R 腳本；有 error_var 的波次少於 3 波時是 NULL
#' @noRd
kitsui_simple_si_lgm_code <- function(rl, avoid = character()) {
  rl <- rl[!is.na(rl$error_var), , drop = FALSE]
  if (nrow(rl) < 3) return(NULL)
  cols <- paste0("ability_t", rl$time)
  f <- paste0("f", seq_along(cols))
  k <- match(names(avoid), cols)
  k <- k[!is.na(k)]
  how <- if (length(k) > 0) c(
    # 原文：例如排除 | ：刪掉含 | 或 | 的 | 行，
    sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff1a\u522a\u6389\u542b %s \u6216 %s \u7684 4 \u884c\uff0c", cols[k[1]], cols[k[1]], f[k[1]]),
    # 原文：再刪掉 | 、 | 兩行裡含 | 的那一項（連同旁邊的 | ）。
    sprintf("# \u518d\u522a\u6389 i\u3001s \u5169\u884c\u88e1\u542b %s \u7684\u90a3\u4e00\u9805\uff08\u9023\u540c\u65c1\u908a\u7684 +\uff09\u3002", f[k[1]])
  )
  pack <- \(w) kitsui_code_pack(paste0(w, "*", f), indent = "    ", sep = " +")
  paste(c(
    "library(lavaan)",
    # 原文：：一個人一列，每個波次一欄（ | 、 | …）
    "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u6ce2\u6b21\u4e00\u6b04\uff08ability_t1\u3001ability_t2\u2026\uff09",
    "scores <- readr::read_csv(\"scores.csv\")",
    "",
    # 原文：潛在成長模式加單指標信度校正（ | ）。
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u52a0\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u3002",
    # 原文：每一波的能力值是潛在變項 | 的唯一指標，負荷固定為 | ，
    "# \u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u662f\u6f5b\u5728\u8b8a\u9805 f \u7684\u552f\u4e00\u6307\u6a19\uff0c\u8ca0\u8377\u56fa\u5b9a\u70ba 1\uff0c",
    # 原文：誤差變異數固定為測驗資訊表的 | （算法見 | ）。
    "# \u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u6e2c\u9a57\u8cc7\u8a0a\u8868\u7684 error_var\uff08\u7b97\u6cd5\u898b si.R\uff09\u3002",
    # 原文：截距 | 、斜率 | 建在 | 、 | …上，
    "# \u622a\u8ddd i\u3001\u659c\u7387 s \u5efa\u5728 f1\u3001f2\u2026\u4e0a\uff0c",
    # 原文：時間係數 | 、 | 、 | …（和 | 一樣）。
    "# \u6642\u9593\u4fc2\u6578 0\u30011\u30012\u2026\uff08\u548c growth.R \u4e00\u6a23\uff09\u3002",
    # 原文：把截距固定為 | ，平均放在 | 、 | 。
    "# ~ 0*1 \u628a\u622a\u8ddd\u56fa\u5b9a\u70ba 0\uff0c\u5e73\u5747\u653e\u5728 i\u3001s\u3002",
    kitsui_avoid_comment(cols[k], how),
    "model_si_lgm <- \"",
    sprintf("  %s =~ 1*%s", f, cols),
    sprintf("  %s ~~ %.4f*%s", cols, rl$error_var, cols),
    sprintf("  %s ~ 0*1", c(cols, f)),
    "  i =~", pack(rep(1, length(f))),
    "  s =~", pack(format_time(rl$time - 1)),
    "\"",
    # 原文：若 | 警告 | ：
    "# \u82e5 lavaan \u8b66\u544a some estimated lv variances are negative\uff1a",
    # 原文：看 | 裡 | 下的 | 。負值接近 | 而且不顯著時，
    "# \u770b summary() \u88e1 Variances \u4e0b\u7684 f\u3002\u8ca0\u503c\u63a5\u8fd1 0 \u800c\u4e14\u4e0d\u986f\u8457\u6642\uff0c",
    # 原文：可以固定為 | 再跑（例如在模式裡加一行 | ），論文裡說明。
    "# \u53ef\u4ee5\u56fa\u5b9a\u70ba 0 \u518d\u8dd1\uff08\u4f8b\u5982\u5728\u6a21\u5f0f\u88e1\u52a0\u4e00\u884c f1 ~~ 0*f1\uff09\uff0c\u8ad6\u6587\u88e1\u8aaa\u660e\u3002",
    "fit_si_lgm <- growth(model_si_lgm, data = scores, missing = \"fiml\")",
    "summary(fit_si_lgm, fit.measures = TRUE, standardized = TRUE)",
    "",
    # 原文：用某一波的 | 預測其他變項 | 時：先用 | 把 | 併進 | ，
    "# \u7528\u67d0\u4e00\u6ce2\u7684 f \u9810\u6e2c\u5176\u4ed6\u8b8a\u9805 y \u6642\uff1a\u5148\u7528 id \u628a y \u4f75\u9032 scores\uff0c",
    # 原文：再在模式裡加一行，例如
    "# \u518d\u5728\u6a21\u5f0f\u88e1\u52a0\u4e00\u884c\uff0c\u4f8b\u5982 y ~ f2"
  ), collapse = "\n")
}

#' 單指標信度校正（SI）放進潛在成長模式：Mplus 版（si_lgm_mplus.R），和 si_lgm.R 相同的模式
#' @noRd
kitsui_simple_si_lgm_mplus <- function(rl, avoid = character()) {
  rl <- rl[!is.na(rl$error_var), , drop = FALSE]
  if (nrow(rl) < 3) return(NULL)
  cols <- paste0("ability_t", rl$time)
  short <- paste0("T", seq_along(cols))
  f <- paste0("f", seq_along(cols))
  k <- match(names(avoid), cols)
  k <- k[!is.na(k)]
  how <- if (length(k) > 0) c(
    # 原文：例如排除 | （ | ）：刪掉 | 裡含 | 或 | 的兩行、
    sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff08%s\uff09\uff1a\u522a\u6389 MODEL \u88e1\u542b %s \u6216 %s \u7684\u5169\u884c\u3001", short[k[1]], cols[k[1]], short[k[1]], f[k[1]]),
    # 原文：裡的 | 、 | 裡的 | ，
    sprintf("# [ ] \u88e1\u7684 %s@0\u3001i s | \u88e1\u7684 %s@%s\uff0c", short[k[1]], f[k[1]], format_time(rl$time[k[1]] - 1)),
    # 原文：以及 | 裡的 | 。
    sprintf("# \u4ee5\u53ca usevariables \u88e1\u7684 \"%s\"\u3002", short[k[1]])
  )
  paste(c(
    kitsui_mplus_data_lines(cols, short),
    # 原文：潛在成長模式加 | ：和 | 相同。
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u52a0 SI\uff1a\u548c si_lgm.R \u76f8\u540c\u3002",
    # 原文：是唯一指標（負荷 | ）， | 後面是固定的誤差變異數，
    "# BY \u662f\u552f\u4e00\u6307\u6a19\uff08\u8ca0\u8377 1\uff09\uff0c@ \u5f8c\u9762\u662f\u56fa\u5b9a\u7684\u8aa4\u5dee\u8b8a\u7570\u6578\uff0c",
    # 原文：把指標的截距固定為 | ， | 是建在 | 、 | …上的截距與斜率。
    "# [T1@0 \u2026] \u628a\u6307\u6a19\u7684\u622a\u8ddd\u56fa\u5b9a\u70ba 0\uff0ci s | \u662f\u5efa\u5728 f1\u3001f2\u2026\u4e0a\u7684\u622a\u8ddd\u8207\u659c\u7387\u3002",
    # 原文：要先裝好 | ；某一波沒來的人用 | 預設的
    "# \u8981\u5148\u88dd\u597d Mplus\uff1b\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 Mplus \u9810\u8a2d\u7684 FIML",
    "",
    kitsui_avoid_comment(cols[k], how),
    # 原文：某個 | 的殘差變異數是負的、接近 | 而且不顯著時，
    "# \u67d0\u500b f \u7684\u6b98\u5dee\u8b8a\u7570\u6578\u662f\u8ca0\u7684\u3001\u63a5\u8fd1 0 \u800c\u4e14\u4e0d\u986f\u8457\u6642\uff0c",
    # 原文：可以固定為 | （例如 | ）再跑，論文裡說明。
    "# \u53ef\u4ee5\u56fa\u5b9a\u70ba 0\uff08\u4f8b\u5982 f1@0;\uff09\u518d\u8dd1\uff0c\u8ad6\u6587\u88e1\u8aaa\u660e\u3002",
    "model_si_lgm <- mplusObject(",
    "  TITLE = \"LGM with SI;\",",
    "  MODEL = \"",
    sprintf("    %s BY %s@1;", f, short),
    sprintf("    %s@%.4f;", short, rl$error_var),
    sprintf("    [%s@0];", paste(short, collapse = "@0 ")),
    sprintf("    i s | %s;\",", paste0(f, "@", format_time(rl$time - 1), collapse = " ")),
    "  OUTPUT = \"STANDARDIZED;\",",
    sprintf("  usevariables = %s,", kitsui_r(short)),
    "  rdata = mplus_data",
    ")",
    "fit_si_lgm <- mplusModeler(model_si_lgm, modelout = \"si_lgm.inp\",",
    "                           run = 1L)",
    ""
  ), collapse = "\n")
}
