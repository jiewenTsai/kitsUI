# 簡易模式的 growth_mplus.R：和 growth.R 相同的潛在成長模式，由 R 套件 MplusAutomation 跑 Mplus
# （mplusObject() 與 mplusModeler() 寫出輸入檔、資料檔並執行）。Mplus 的欄名最多 8 個字，
# 所以 ability_t1… 換成 T1…

# 時間係數寫成最短的數字（0、1、2.5）
format_time <- function(t) sub("\\.?0+$", "", sprintf("%.4f", t))

#' Mplus 版的成長模式語法
#' @param times 有能力值的波次（scores.csv 的 ability_t1… 的數字）；時間係數是 times − 1，和 growth.R 一樣
#' @param avoid kitsui_simple_growth_avoid()：不建議放進縱貫模式的波次，寫在註解裡（模式照樣放）
#' @return 一段 R 腳本（growth_mplus.R）
#' @noRd
kitsui_simple_growth_mplus <- function(times, avoid = character()) {
  cols <- paste0("ability_t", times)
  short <- paste0("T", seq_along(times))
  model <- if (length(times) < 3) {
    # 原文：# 只有 %d 波，線性成長模式至少要 3 波，這裡不跑
    sprintf("# \u53ea\u6709 %d \u6ce2\uff0c\u7dda\u6027\u6210\u9577\u6a21\u5f0f\u81f3\u5c11\u8981 3 \u6ce2\uff0c\u9019\u88e1\u4e0d\u8dd1", length(times))
  } else c(
    kitsui_mplus_avoid_lines(avoid, cols, short),
    "model_ability <- mplusObject(",
    "  TITLE = \"LGM;\",",
    sprintf("  MODEL = \"i s | %s;\",", paste0(short, "@", format_time(times - 1), collapse = " ")),
    "  OUTPUT = \"STANDARDIZED;\",",
    sprintf("  usevariables = %s,", kitsui_r(short)),
    "  rdata = mplus_data",
    ")",
    "fit_ability <- mplusModeler(model_ability, modelout = \"growth.inp\", run = 1L)"
  )
  paste(c(
    kitsui_mplus_data_lines(cols, short),
    # 原文：# 潛在成長模式：和 growth.R 相同（殘差變異數自由估計，不做信度校正）。
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff1a\u548c growth.R \u76f8\u540c\uff08\u6b98\u5dee\u8b8a\u7570\u6578\u81ea\u7531\u4f30\u8a08\uff0c\u4e0d\u505a\u4fe1\u5ea6\u6821\u6b63\uff09\u3002",
    # 原文：# 要先裝好 Mplus；某一波沒來的人用 Mplus 預設的 FIML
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
    # 原文：# scores.csv：簡易模式下載的能力值，每人一列
    "# scores.csv\uff1a\u7c21\u6613\u6a21\u5f0f\u4e0b\u8f09\u7684\u80fd\u529b\u503c\uff0c\u6bcf\u4eba\u4e00\u5217",
    "scores <- readr::read_csv(\"scores.csv\")",
    # 原文：# Mplus 的欄名最多 8 個字：T1 是第 1 波（ability_t1），T2 是第 2 波
    "# Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff1aT1 \u662f\u7b2c 1 \u6ce2\uff08ability_t1\uff09\uff0cT2 \u662f\u7b2c 2 \u6ce2",
    "mplus_data <- data.frame(",
    sprintf("  %s = as.numeric(scores[[%s]])%s", short, vapply(cols, kitsui_r, ""), c(rep(",", length(short) - 1), "")),
    ")"
  )
}

# 不建議放進縱貫模式的波次寫成註解（Mplus 版）
kitsui_mplus_avoid_lines <- function(avoid, cols, short) {
  avoid <- avoid[names(avoid) %in% cols]
  if (length(avoid) == 0) return(character())
  c(
    # 原文：# 不建議放進縱貫模式的波次（見「測驗資訊」分頁）：
    "# \u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u7684\u6ce2\u6b21\uff08\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\uff09\uff1a",
    # 原文：：
    sprintf("#   %s（%s）\uff1a%s", short[match(names(avoid), cols)], names(avoid), avoid),
    # 原文：# 要排除時，把它從 MODEL 和 usevariables 刪掉，並在論文裡說明；保留時也要說明。
    "# \u8981\u6392\u9664\u6642\uff0c\u628a\u5b83\u5f9e MODEL \u548c usevariables \u522a\u6389\uff0c\u4e26\u5728\u8ad6\u6587\u88e1\u8aaa\u660e\uff1b\u4fdd\u7559\u6642\u4e5f\u8981\u8aaa\u660e\u3002"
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
  avoid <- avoid[names(avoid) %in% cols]
  pack <- \(w) kitsui_code_pack(paste0(w, "*", f), indent = "    ", sep = " +")
  paste(c(
    "library(lavaan)",
    # 原文：# scores.csv：一個人一列，每個波次一欄（ability_t1、ability_t2…）
    "# scores.csv\uff1a\u4e00\u500b\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u6ce2\u6b21\u4e00\u6b04\uff08ability_t1\u3001ability_t2\u2026\uff09",
    "scores <- readr::read_csv(\"scores.csv\")",
    "",
    # 原文：# 潛在成長模式加單指標信度校正（SI）：每一波的能力值是潛在變項 f 的唯一指標，
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u52a0\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\uff1a\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u662f\u6f5b\u5728\u8b8a\u9805 f \u7684\u552f\u4e00\u6307\u6a19\uff0c",
    # 原文：# 誤差變異數固定為測驗資訊表的 error_var（算法見 si.R）；
    "# \u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u6e2c\u9a57\u8cc7\u8a0a\u8868\u7684 error_var\uff08\u7b97\u6cd5\u898b si.R\uff09\uff1b",
    # 原文：# 截距 i、斜率 s 建在 f1、f2… 上，時間係數 0、1、2…（和 growth.R 一樣）；~ 0*1 把截距固定為 0，平均放在 i、s
    "# \u622a\u8ddd i\u3001\u659c\u7387 s \u5efa\u5728 f1\u3001f2\u2026 \u4e0a\uff0c\u6642\u9593\u4fc2\u6578 0\u30011\u30012\u2026\uff08\u548c growth.R \u4e00\u6a23\uff09\uff1b~ 0*1 \u628a\u622a\u8ddd\u56fa\u5b9a\u70ba 0\uff0c\u5e73\u5747\u653e\u5728 i\u3001s",
    if (length(avoid) > 0) c(
      # 原文：# 不建議放進縱貫模式的波次（見「測驗資訊」分頁）：
      "# \u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u7684\u6ce2\u6b21\uff08\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\uff09\uff1a",
      # 原文：：
      sprintf("#   %s\uff1a%s", names(avoid), avoid),
      # 原文：# 要排除時，把它的三行（=~、~~ 與 i、s 裡的 f）刪掉，並在論文裡說明；保留時也要說明。
      "# \u8981\u6392\u9664\u6642\uff0c\u628a\u5b83\u7684\u4e09\u884c\uff08=~\u3001~~ \u8207 i\u3001s \u88e1\u7684 f\uff09\u522a\u6389\uff0c\u4e26\u5728\u8ad6\u6587\u88e1\u8aaa\u660e\uff1b\u4fdd\u7559\u6642\u4e5f\u8981\u8aaa\u660e\u3002"
    ),
    "model_si_lgm <- \"",
    sprintf("  %s =~ 1*%s", f, cols),
    sprintf("  %s ~~ %.4f*%s", cols, rl$error_var, cols),
    sprintf("  %s ~ 0*1", c(cols, f)),
    "  i =~", pack(rep(1, length(f))),
    "  s =~", pack(format_time(rl$time - 1)),
    "\"",
    "fit_si_lgm <- growth(model_si_lgm, data = scores, missing = \"fiml\")",
    "summary(fit_si_lgm, fit.measures = TRUE, standardized = TRUE)",
    "",
    # 原文：# i、s 的估計和 growth.R 相同：SI 只把每一波的殘差分成固定的測量誤差
    "# i\u3001s \u7684\u4f30\u8a08\u548c growth.R \u76f8\u540c\uff1aSI \u53ea\u628a\u6bcf\u4e00\u6ce2\u7684\u6b98\u5dee\u5206\u6210\u56fa\u5b9a\u7684\u6e2c\u91cf\u8aa4\u5dee",
    # 原文：# 與這一波特有的變動（f1 ~~ f1… 自由估計）。之後要用 i、s 或某一波的 f 預測其他變項時，
    "# \u8207\u9019\u4e00\u6ce2\u7279\u6709\u7684\u8b8a\u52d5\uff08f1 ~~ f1\u2026 \u81ea\u7531\u4f30\u8a08\uff09\u3002\u4e4b\u5f8c\u8981\u7528 i\u3001s \u6216\u67d0\u4e00\u6ce2\u7684 f \u9810\u6e2c\u5176\u4ed6\u8b8a\u9805\u6642\uff0c",
    # 原文：# 在這個模式裡加上那幾行（例如 y ~ i + s）。
    "# \u5728\u9019\u500b\u6a21\u5f0f\u88e1\u52a0\u4e0a\u90a3\u5e7e\u884c\uff08\u4f8b\u5982 y ~ i + s\uff09\u3002"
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
  paste(c(
    kitsui_mplus_data_lines(cols, short),
    # 原文：# 潛在成長模式加 SI：和 si_lgm.R 相同。BY 是唯一指標（負荷 1），@ 後面是固定的誤差變異數，
    "# \u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u52a0 SI\uff1a\u548c si_lgm.R \u76f8\u540c\u3002BY \u662f\u552f\u4e00\u6307\u6a19\uff08\u8ca0\u8377 1\uff09\uff0c@ \u5f8c\u9762\u662f\u56fa\u5b9a\u7684\u8aa4\u5dee\u8b8a\u7570\u6578\uff0c",
    # 原文：# [T1@0 …] 把指標的截距固定為 0，i s | 是建在 f1、f2… 上的截距與斜率
    "# [T1@0 \u2026] \u628a\u6307\u6a19\u7684\u622a\u8ddd\u56fa\u5b9a\u70ba 0\uff0ci s | \u662f\u5efa\u5728 f1\u3001f2\u2026 \u4e0a\u7684\u622a\u8ddd\u8207\u659c\u7387",
    # 原文：# 要先裝好 Mplus；某一波沒來的人用 Mplus 預設的 FIML
    "# \u8981\u5148\u88dd\u597d Mplus\uff1b\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 Mplus \u9810\u8a2d\u7684 FIML",
    "",
    kitsui_mplus_avoid_lines(avoid, cols, short),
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
    "fit_si_lgm <- mplusModeler(model_si_lgm, modelout = \"si_lgm.inp\", run = 1L)",
    ""
  ), collapse = "\n")
}
