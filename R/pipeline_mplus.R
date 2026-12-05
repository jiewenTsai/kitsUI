# 簡易模式的 growth_mplus.R：和 growth.R 相同的潛在成長模式，由 R 套件 MplusAutomation 跑 Mplus
# （mplusObject() 與 mplusModeler() 寫出輸入檔、資料檔並執行）。Mplus 的欄名最多 8 個字，
# 所以 ability_t1… 換成 T1…
# 另有 si.R（只留截距的 ALT 加 SI）的 Mplus 版 si_mplus.R

# 時間係數寫成最短的數字（0、1、2.5）
format_time <- function(t) sub("\\.?0+$", "", sprintf("%.4f", t))

#' 不建議放進縱貫模式的波次寫成註解（growth.R、growth_mplus.R、si.R、si_mplus.R 共用）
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
        # 原文：# COVERAGE = 0：很少人同時有某兩波時（例如輪流施測），
        "# COVERAGE = 0\uff1a\u5f88\u5c11\u4eba\u540c\u6642\u6709\u67d0\u5169\u6ce2\u6642\uff08\u4f8b\u5982\u8f2a\u6d41\u65bd\u6e2c\uff09\uff0c",
    # 原文：# Mplus 預設會停下來、不給適配；這樣設和 lavaan 一樣照樣估計，
    "# Mplus \u9810\u8a2d\u6703\u505c\u4e0b\u4f86\u3001\u4e0d\u7d66\u9069\u914d\uff1b\u9019\u6a23\u8a2d\u548c lavaan \u4e00\u6a23\u7167\u6a23\u4f30\u8a08\uff0c",
    # 原文：# 但那兩波之間的關係不穩。
    "# \u4f46\u90a3\u5169\u6ce2\u4e4b\u9593\u7684\u95dc\u4fc2\u4e0d\u7a69\u3002",
    "model_ability <- mplusObject(",
    "  TITLE = \"LGM;\",",
    sprintf("  MODEL = \"i s | %s;\",", paste0(short, "@", format_time(times - 1), collapse = " ")),
    "  ANALYSIS = \"COVERAGE = 0;\",",
    "  OUTPUT = \"STANDARDIZED;\",",
    sprintf("  usevariables = %s,", kitsui_r(short)),
    "  rdata = mplus_data",
    ")",
    "fit_ability <- mplusModeler(model_ability, modelout = \"growth.inp\",",
    "                            run = 1L)",
    # 原文：先看有沒有錯誤或警告（例如 | ）；沒有時是空的
    "# \u5148\u770b\u6709\u6c92\u6709\u932f\u8aa4\u6216\u8b66\u544a\uff08\u4f8b\u5982 NO CONVERGENCE\uff09\uff1b\u6c92\u6709\u6642\u662f\u7a7a\u7684",
    "fit_ability$results$errors",
    "fit_ability$results$warnings"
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

# 讀 scores.csv、把 ability_t1… 換成 Mplus 的短名 T1…（growth_mplus.R 與 si_mplus.R 共用）
kitsui_mplus_data_lines <- function(cols, short) {
  c(
    "library(MplusAutomation)",
    # 原文：：簡易模式下載的能力值，每人一列
    "# scores.csv\uff1a\u7c21\u6613\u6a21\u5f0f\u4e0b\u8f09\u7684\u80fd\u529b\u503c\uff0c\u6bcf\u4eba\u4e00\u5217",
    "scores <- readr::read_csv(\"scores.csv\")",
    # 原文：# Mplus 的欄名最多 8 個字：%s | %s 是 %s | ，
    sprintf("# Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff1a%s", paste0(paste(sprintf("%s \u662f %s", short, cols)[seq_len(min(2, length(short)))], collapse = "\uff0c"), if (length(short) > 2) "\u2026")),
    "mplus_data <- data.frame(",
    sprintf("  %s = as.numeric(scores[[%s]])%s", short, vapply(cols, kitsui_r, ""), c(rep(",", length(short) - 1), "")),
    ")"
  )
}

#' si.R 的 Mplus 版（si_mplus.R）：和 si.R 相同的模式
#'
#' 三波以上是只留截距的 ALT（Bollen & Curran, 2004）加 SI；兩波是 f2 ON f1。
#' 不建議的波次不做 SI（誤差變異數自由估計），和 si.R 一樣用 kitsui_si_free()
#' @param rl res$reliability（time、error_var）；avoid 同 growth.R
#' @return 一段 R 腳本；有 error_var 的波次少於 2 波時是 NULL
#' @noRd
kitsui_simple_si_mplus <- function(rl, avoid = character()) {
  rl <- rl[!is.na(rl$error_var), , drop = FALSE]
  n <- nrow(rl)
  if (n < 2) return(NULL)
  cols <- paste0("ability_t", rl$time)
  short <- paste0("T", seq_len(n))
  f <- paste0("f", seq_len(n))
  k <- match(names(avoid), cols)
  k <- k[!is.na(k)]
  alt <- n >= 3
  free <- if (alt) kitsui_si_free(n, k) else integer()
  how <- if (length(k) > 0 && length(free) == 0 && alt && length(k) >= n / 2) c(
    # 原文：# 一半以上的波次都不建議：照樣做 SI（這些波次都改成自由估計，
    "# \u4e00\u534a\u4ee5\u4e0a\u7684\u6ce2\u6b21\u90fd\u4e0d\u5efa\u8b70\uff1a\u7167\u6a23\u505a SI\uff08\u9019\u4e9b\u6ce2\u6b21\u90fd\u6539\u6210\u81ea\u7531\u4f30\u8a08\uff0c",
    # 原文：# 就等於沒有校正了）。論文裡說明這些波次的問題。
    "# \u5c31\u7b49\u65bc\u6c92\u6709\u6821\u6b63\u4e86\uff09\u3002\u8ad6\u6587\u88e1\u8aaa\u660e\u9019\u4e9b\u6ce2\u6b21\u7684\u554f\u984c\u3002"
  ) else if (length(k) > 0 && length(free) == 0 && alt) c(
    # 原文：# 只有三波，這一波不能改成自由估計（模式會無法辨識）；
    "# \u53ea\u6709\u4e09\u6ce2\uff0c\u9019\u4e00\u6ce2\u4e0d\u80fd\u6539\u6210\u81ea\u7531\u4f30\u8a08\uff08\u6a21\u5f0f\u6703\u7121\u6cd5\u8fa8\u8b58\uff09\uff1b",
    # 原文：# 排除它就只剩兩波，要改用兩波的模式（f2 ON f1，沒有 trait）。
    "# \u6392\u9664\u5b83\u5c31\u53ea\u5269\u5169\u6ce2\uff0c\u8981\u6539\u7528\u5169\u6ce2\u7684\u6a21\u5f0f\uff08f2 ON f1\uff0c\u6c92\u6709 trait\uff09\u3002"
  ) else if (length(k) > 0 && length(free) == 0) c(
    # 原文：# 例如排除 %s（%s）：刪掉 MODEL 裡含 %s 或 %s 的行，
    sprintf("# \u4f8b\u5982\u6392\u9664 %s\uff08%s\uff09\uff1a\u522a\u6389 MODEL \u88e1\u542b %s \u6216 %s \u7684\u884c\uff0c", short[k[1]], cols[k[1]], short[k[1]], f[k[1]]),
    # 原文：# 以及 usevariables 裡的 \"%s\"。
    sprintf("# \u4ee5\u53ca usevariables \u88e1\u7684 \"%s\"\u3002", short[k[1]])
  )
  err <- ifelse(seq_len(n) %in% free, sprintf("    %s;", short), sprintf("    %s@%.4f;", short, rl$error_var))
  model <- c(
    sprintf("    %s BY %s@1;", f, short),
    err,
    if (alt) c(
      if (n %in% free) sprintf("    %s@0;", f[n]),
      kitsui_wrap_terms("    trait BY ", paste0(f[-1], "@1"), " ", "      ", end = ";"),
      "    trait WITH f1;",
      sprintf("    %s ON %s (r);", f[-1], f[-n]),
      sprintf("    [%s@0];", short),
      "    [f1];",
      sprintf("    [%s@0];", f[-1]),
      "    [trait];"
    ) else "    f2 ON f1;"
  )
  model[length(model)] <- paste0(model[length(model)], "\",")
  paste(c(
    kitsui_mplus_data_lines(cols, short),
    # 原文：# 和 si.R 相同的模式。f1 BY T1@1 是唯一指標，T1@0.xxxx 是固定的
    "# \u548c si.R \u76f8\u540c\u7684\u6a21\u5f0f\u3002f1 BY T1@1 \u662f\u552f\u4e00\u6307\u6a19\uff0cT1@0.xxxx \u662f\u56fa\u5b9a\u7684",
    # 原文：# 測量誤差變異數。
    "# \u6e2c\u91cf\u8aa4\u5dee\u8b8a\u7570\u6578\u3002",
    if (alt) c(
      # 原文：# trait 是穩定的個別差異；f2 ON f1 (r) 是前一波預測後一波，
      "# trait \u662f\u7a69\u5b9a\u7684\u500b\u5225\u5dee\u7570\uff1bf2 ON f1 (r) \u662f\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff0c",
      # 原文：# (r) 表示各波設成相同；[ ] 是平均或截距。
      "# (r) \u8868\u793a\u5404\u6ce2\u8a2d\u6210\u76f8\u540c\uff1b[ ] \u662f\u5e73\u5747\u6216\u622a\u8ddd\u3002"
    # 原文：# f2 ON f1 是前一波預測後一波。
    ) else "# f2 ON f1 \u662f\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\u3002",
    # 原文：# 要先裝好 Mplus；某一波沒來的人用 Mplus 預設的 FIML
    "# \u8981\u5148\u88dd\u597d Mplus\uff1b\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7528 Mplus \u9810\u8a2d\u7684 FIML",
    "",
    if (length(free) > 0) c(
      # 原文：# %s 不做 SI（只寫 %s;%s），原因見 si.R。 | 、
      sprintf("# %s \u4e0d\u505a SI\uff08\u53ea\u5beb %s;%s\uff09\uff0c\u539f\u56e0\u898b si.R\u3002", paste(short[free], collapse = "\u3001"), short[free[1]],
              # 原文： 和 %s@0;
              if (n %in% free) sprintf(" \u548c %s@0;", f[n]) else ""),
      ""
    ) else kitsui_avoid_comment(cols[k], how),
        # 原文：# COVERAGE = 0：很少人同時有某兩波時（例如輪流施測），
        "# COVERAGE = 0\uff1a\u5f88\u5c11\u4eba\u540c\u6642\u6709\u67d0\u5169\u6ce2\u6642\uff08\u4f8b\u5982\u8f2a\u6d41\u65bd\u6e2c\uff09\uff0c",
    # 原文：# Mplus 預設會停下來、不給適配；這樣設和 lavaan 一樣照樣估計，
    "# Mplus \u9810\u8a2d\u6703\u505c\u4e0b\u4f86\u3001\u4e0d\u7d66\u9069\u914d\uff1b\u9019\u6a23\u8a2d\u548c lavaan \u4e00\u6a23\u7167\u6a23\u4f30\u8a08\uff0c",
    # 原文：# 但那兩波之間的關係不穩。
    "# \u4f46\u90a3\u5169\u6ce2\u4e4b\u9593\u7684\u95dc\u4fc2\u4e0d\u7a69\u3002",
    "model_si <- mplusObject(",
    sprintf("  TITLE = \"%s\",", if (alt) "Intercept-only ALT with SI;" else "Quasi-simplex with SI;"),
    "  ANALYSIS = \"COVERAGE = 0;\",",
    "  MODEL = \"",
    model,
    "  OUTPUT = \"STANDARDIZED;\",",
    sprintf("  usevariables = %s,", kitsui_r(short)),
    "  rdata = mplus_data",
    ")",
    "fit_si <- mplusModeler(model_si, modelout = \"si.inp\", run = 1L)",
    # 原文：# 先看有沒有錯誤或警告（例如 NO CONVERGENCE、負的變異數）；
    "# \u5148\u770b\u6709\u6c92\u6709\u932f\u8aa4\u6216\u8b66\u544a\uff08\u4f8b\u5982 NO CONVERGENCE\u3001\u8ca0\u7684\u8b8a\u7570\u6578\uff09\uff1b",
    # 原文：# 沒有時是空的。
    "# \u6c92\u6709\u6642\u662f\u7a7a\u7684\u3002",
    # 原文：# 有負的變異數時，照 si.R 的說明改。
    if (alt) "# \u6709\u8ca0\u7684\u8b8a\u7570\u6578\u6642\uff0c\u7167 si.R \u7684\u8aaa\u660e\u6539\u3002" else
      # 原文：# 有負的變異數或沒有收斂時，先排除不建議放進縱貫模式的波次再跑。
      "# \u6709\u8ca0\u7684\u8b8a\u7570\u6578\u6216\u6c92\u6709\u6536\u6582\u6642\uff0c\u5148\u6392\u9664\u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u7684\u6ce2\u6b21\u518d\u8dd1\u3002",
    "fit_si$results$errors",
    "fit_si$results$warnings",
    ""
  ), collapse = "\n")
}
