# 測驗資訊：簡易模式那一次結果的題數、人數、地板、天花板、各類信度，和單指標信度校正（SI）的語法。
# 不另外放資料：用簡易模式算好的結果（mod_simple_server() 傳回的 full）。計算在 pipeline_simple.R。

#' @noRd
mod_testinfo_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    kitDesign::kit_tab_guide(
      # 原文：看這份測驗在每一波測得準不準：題數、人數、0 分與滿分的比例（地板、天花板）、
      goal = paste0("\u770b\u9019\u4efd\u6e2c\u9a57\u5728\u6bcf\u4e00\u6ce2\u6e2c\u5f97\u6e96\u4e0d\u6e96\uff1a\u984c\u6578\u3001\u4eba\u6578\u30010 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\uff08\u5730\u677f\u3001\u5929\u82b1\u677f\uff09\u3001",
                    # 原文：各類信度，以及把能力值放進結構方程模式時的單指標信度校正（SI）語法。
                    "\u5404\u985e\u4fe1\u5ea6\uff0c\u4ee5\u53ca\u628a\u80fd\u529b\u503c\u653e\u9032\u7d50\u69cb\u65b9\u7a0b\u6a21\u5f0f\u6642\u7684\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u8a9e\u6cd5\u3002"),
      steps = c(
        # 原文：先在「簡易模式」放資料、按「開始計算」。
        "\u5148\u5728\u300c\u7c21\u6613\u6a21\u5f0f\u300d\u653e\u8cc7\u6599\u3001\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\u3002",
        # 原文：回到這裡看每一波一列的測驗資訊；有橘色的提醒先看。
        "\u56de\u5230\u9019\u88e1\u770b\u6bcf\u4e00\u6ce2\u4e00\u5217\u7684\u6e2c\u9a57\u8cc7\u8a0a\uff1b\u6709\u6a58\u8272\u7684\u63d0\u9192\u5148\u770b\u3002",
        # 原文：要把能力值當預測變項時，複製 SI 的語法。
        "\u8981\u628a\u80fd\u529b\u503c\u7576\u9810\u6e2c\u8b8a\u9805\u6642\uff0c\u8907\u88fd SI \u7684\u8a9e\u6cd5\u3002"
      ),
      # 原文：測驗資訊表（CSV）、SI 的 lavaan 語法與方法段落範本。
      output = "\u6e2c\u9a57\u8cc7\u8a0a\u8868\uff08CSV\uff09\u3001SI \u7684 lavaan \u8a9e\u6cd5\u8207\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\u3002"
    ),
    shiny::uiOutput(ns("body"))
  )
}

#' @param simple 簡易模式的結果（reactive；還沒算時是 NULL）
#' @noRd
mod_testinfo_server <- function(id, simple) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$body <- shiny::renderUI({
      res <- simple()
      if (is.null(res)) {
        return(shiny::tags$p(class = "kit-hint",
                             # 原文：還沒有結果：先到「簡易模式」放資料、按「開始計算」，這裡會列出那一次的測驗資訊。
                             "\u9084\u6c92\u6709\u7d50\u679c\uff1a\u5148\u5230\u300c\u7c21\u6613\u6a21\u5f0f\u300d\u653e\u8cc7\u6599\u3001\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\uff0c\u9019\u88e1\u6703\u5217\u51fa\u90a3\u4e00\u6b21\u7684\u6e2c\u9a57\u8cc7\u8a0a\u3002"))
      }
      testinfo_body_ui(ns, res)
    })
    output$table <- kit_table(testinfo_display(shiny::req(simple())$reliability))
    # 原文：下載測驗資訊（CSV）
    output$dl_testinfo_ui <- render_download_csv(session, "dl_testinfo", "\u4e0b\u8f09\u6e2c\u9a57\u8cc7\u8a0a\uff08CSV\uff09",
                                                 \() shiny::req(simple())$reliability, "test_info")
  })
}

# 畫面：提醒、表、說明，再來是 SI
testinfo_body_ui <- function(ns, res) {
  rl <- res$reliability
  si_ok <- any(!is.na(rl$error_var))
  shiny::tagList(
    # 原文：測驗資訊
    shiny::h4("\u6e2c\u9a57\u8cc7\u8a0a"),
    testinfo_warning_ui(rl),
    shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("table"))),
    shiny::tags$div(class = "kit-downloads", ui_download(ns("dl_testinfo"))),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：n_items 是這一波有人作答的題數，n 是人數。floor、ceiling 是 0 分與滿分（有作答的題都拿最高分）的比例，
      "n_items \u662f\u9019\u4e00\u6ce2\u6709\u4eba\u4f5c\u7b54\u7684\u984c\u6578\uff0cn \u662f\u4eba\u6578\u3002floor\u3001ceiling \u662f 0 \u5206\u8207\u6eff\u5206\uff08\u6709\u4f5c\u7b54\u7684\u984c\u90fd\u62ff\u6700\u9ad8\u5206\uff09\u7684\u6bd4\u4f8b\uff0c",
      # 原文：超過 15% 時有橘色提醒。marginal 是邊際信度，論文裡報這個（方法描述已經寫好）。
      "\u8d85\u904e 15% \u6642\u6709\u6a58\u8272\u63d0\u9192\u3002marginal \u662f\u908a\u969b\u4fe1\u5ea6\uff0c\u8ad6\u6587\u88e1\u5831\u9019\u500b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\u3002",
      # 原文：alpha、omega、separation（分離信度）當參考：α、ω 用原始分數、只用每一題都有作答的人，
      "alpha\u3001omega\u3001separation\uff08\u5206\u96e2\u4fe1\u5ea6\uff09\u7576\u53c3\u8003\uff1a\u03b1\u3001\u03c9 \u7528\u539f\u59cb\u5206\u6578\u3001\u53ea\u7528\u6bcf\u4e00\u984c\u90fd\u6709\u4f5c\u7b54\u7684\u4eba\uff0c",
      # 原文：邊際信度看的是能力值的誤差，定義不同，數字不必相同。
      "\u908a\u969b\u4fe1\u5ea6\u770b\u7684\u662f\u80fd\u529b\u503c\u7684\u8aa4\u5dee\uff0c\u5b9a\u7fa9\u4e0d\u540c\uff0c\u6578\u5b57\u4e0d\u5fc5\u76f8\u540c\u3002",
      # 原文：error_var 是 SI 用的誤差變異數（見下面）。
      "error_var \u662f SI \u7528\u7684\u8aa4\u5dee\u8b8a\u7570\u6578\uff08\u898b\u4e0b\u9762\uff09\u3002",
      # 原文：下載的 CSV 另外有 n_complete（α、ω 用的人數）、ability_mean、ability_sd（估計的能力分布）
      "\u4e0b\u8f09\u7684 CSV \u53e6\u5916\u6709 n_complete\uff08\u03b1\u3001\u03c9 \u7528\u7684\u4eba\u6578\uff09\u3001ability_mean\u3001ability_sd\uff08\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03\uff09",
      # 原文：與 var_wle（能力值的變異數）。名詞的定義見簡易模式最下面的名詞小辭典。
      "\u8207 var_wle\uff08\u80fd\u529b\u503c\u7684\u8b8a\u7570\u6578\uff09\u3002\u540d\u8a5e\u7684\u5b9a\u7fa9\u898b\u7c21\u6613\u6a21\u5f0f\u6700\u4e0b\u9762\u7684\u540d\u8a5e\u5c0f\u8fad\u5178\u3002"
    )),
    kitDesign::kit_detail(
      # 原文：公式
      "\u516c\u5f0f",
      shiny::withMathJax(
        # 原文：邊際信度：每一個能力值的條件信度，在這一波估計的能力分布 \\(N(\\mu, \\sigma^2)\\) 上取平均；
        shiny::tags$p("\u908a\u969b\u4fe1\u5ea6\uff1a\u6bcf\u4e00\u500b\u80fd\u529b\u503c\u7684\u689d\u4ef6\u4fe1\u5ea6\uff0c\u5728\u9019\u4e00\u6ce2\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03 \\(N(\\mu, \\sigma^2)\\) \u4e0a\u53d6\u5e73\u5747\uff1b",
                      # 原文：\\(I(\\theta)\\) 是作答的題的測驗資訊。
                      "\\(I(\\theta)\\) \u662f\u4f5c\u7b54\u7684\u984c\u7684\u6e2c\u9a57\u8cc7\u8a0a\u3002"),
        shiny::tags$div("$$\\rho_m = \\int \\frac{\\sigma^2 I(\\theta)}{\\sigma^2 I(\\theta) + 1}\\,\\phi(\\theta; \\mu, \\sigma^2)\\,d\\theta$$"),
        # 原文：SI 的誤差變異數：
        shiny::tags$p("SI \u7684\u8aa4\u5dee\u8b8a\u7570\u6578\uff1a"),
        shiny::tags$div("$$\\mathrm{Var}(e) = (1 - \\rho_m)\\,\\mathrm{Var}(\\hat{\\theta}^{WLE})$$")
      )
    ),
    # 原文：單指標信度校正（SI）
    shiny::h4("\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09"),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：什麼時候要用：把能力值當預測變項放進迴歸或結構方程模式時，例如同一群人追蹤好幾波、
      "\u4ec0\u9ebc\u6642\u5019\u8981\u7528\uff1a\u628a\u80fd\u529b\u503c\u7576\u9810\u6e2c\u8b8a\u9805\u653e\u9032\u8ff4\u6b78\u6216\u7d50\u69cb\u65b9\u7a0b\u6a21\u5f0f\u6642\uff0c\u4f8b\u5982\u540c\u4e00\u7fa4\u4eba\u8ffd\u8e64\u597d\u5e7e\u6ce2\u3001",
      # 原文：用前一波的能力值預測後一波，或用能力值預測其他變項。能力值有測量誤差，不校正時係數會被低估。
      "\u7528\u524d\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff0c\u6216\u7528\u80fd\u529b\u503c\u9810\u6e2c\u5176\u4ed6\u8b8a\u9805\u3002\u80fd\u529b\u503c\u6709\u6e2c\u91cf\u8aa4\u5dee\uff0c\u4e0d\u6821\u6b63\u6642\u4fc2\u6578\u6703\u88ab\u4f4e\u4f30\u3002",
      # 原文：只比較各波的平均、或跑潛在成長模式（簡易模式的 growth.R），不需要 SI。
      "\u53ea\u6bd4\u8f03\u5404\u6ce2\u7684\u5e73\u5747\u3001\u6216\u8dd1\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08\u7c21\u6613\u6a21\u5f0f\u7684 growth.R\uff09\uff0c\u4e0d\u9700\u8981 SI\u3002",
      # 原文：SI 把每一波的能力值當作潛在變項的唯一指標，誤差變異數固定為上表的 error_var。
      "SI \u628a\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u7576\u4f5c\u6f5b\u5728\u8b8a\u9805\u7684\u552f\u4e00\u6307\u6a19\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u4e0a\u8868\u7684 error_var\u3002",
      # 原文：邊際信度低於 .5 的波次，校正後的結果不可靠（例如標準化係數大於 1）。
      "\u908a\u969b\u4fe1\u5ea6\u4f4e\u65bc .5 \u7684\u6ce2\u6b21\uff0c\u6821\u6b63\u5f8c\u7684\u7d50\u679c\u4e0d\u53ef\u9760\uff08\u4f8b\u5982\u6a19\u6e96\u5316\u4fc2\u6578\u5927\u65bc 1\uff09\u3002"
    )),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：語法讀簡易模式下載的 scores.csv（每人一列），
      "\u8a9e\u6cd5\u8b80\u7c21\u6613\u6a21\u5f0f\u4e0b\u8f09\u7684 scores.csv\uff08\u6bcf\u4eba\u4e00\u5217\uff09\uff0c",
      # 原文：。
      testinfo_wave_map(rl), "\u3002"
    )),
    if (si_ok) kitDesign::kit_code(kitsui_simple_si_code(rl, res$prep$has_wave), label = "si.R") else
      # 原文：這一次的邊際信度算不出來，所以沒有 SI 的語法。
      shiny::tags$p(class = "kit-hint", "\u9019\u4e00\u6b21\u7684\u908a\u969b\u4fe1\u5ea6\u7b97\u4e0d\u51fa\u4f86\uff0c\u6240\u4ee5\u6c92\u6709 SI \u7684\u8a9e\u6cd5\u3002"),
    # 原文：SI 的方法段落範本（用了 si.R 才貼）
    kitDesign::kit_detail("SI \u7684\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\uff08\u7528\u4e86 si.R \u624d\u8cbc\uff09", simple_method_ui(kitsui_simple_si_method()))
  )
}

# 提醒：地板或天花板超過 15%、邊際信度低於 .5 的波次
testinfo_warning_ui <- function(rl) {
  issues <- kitsui_testinfo_issues(rl)
  shiny::tagList(
    if (length(issues$extreme) > 0) kitDesign::kit_callout(
      # 原文：地板或天花板超過 15%： | 、 | 。
      shiny::tags$strong("\u5730\u677f\u6216\u5929\u82b1\u677f\u8d85\u904e 15%\uff1a"), paste(issues$extreme, collapse = "\u3001"), "\u3002",
      # 原文：題目對這些波次太容易（或太難），能力值的誤差大，能力分布也不像常態，邊際信度只是概略的值。
      "\u984c\u76ee\u5c0d\u9019\u4e9b\u6ce2\u6b21\u592a\u5bb9\u6613\uff08\u6216\u592a\u96e3\uff09\uff0c\u80fd\u529b\u503c\u7684\u8aa4\u5dee\u5927\uff0c\u80fd\u529b\u5206\u5e03\u4e5f\u4e0d\u50cf\u5e38\u614b\uff0c\u908a\u969b\u4fe1\u5ea6\u53ea\u662f\u6982\u7565\u7684\u503c\u3002",
      # 原文：論文裡照樣報這些波次的邊際信度，並寫出滿分或 0 分的比例（方法描述已經寫好）。
      "\u8ad6\u6587\u88e1\u7167\u6a23\u5831\u9019\u4e9b\u6ce2\u6b21\u7684\u908a\u969b\u4fe1\u5ea6\uff0c\u4e26\u5beb\u51fa\u6eff\u5206\u6216 0 \u5206\u7684\u6bd4\u4f8b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\u3002",
      warn = TRUE
    ),
    if (length(issues$low) > 0) kitDesign::kit_callout(
      # 原文：邊際信度低於 .5： | 、 | 。
      shiny::tags$strong("\u908a\u969b\u4fe1\u5ea6\u4f4e\u65bc .5\uff1a"), paste(issues$low, collapse = "\u3001"), "\u3002",
      # 原文：這些波次的個人分數要小心解釋，SI 的結果也可能不可靠。
      "\u9019\u4e9b\u6ce2\u6b21\u7684\u500b\u4eba\u5206\u6578\u8981\u5c0f\u5fc3\u89e3\u91cb\uff0cSI \u7684\u7d50\u679c\u4e5f\u53ef\u80fd\u4e0d\u53ef\u9760\u3002",
      warn = TRUE
    )
  )
}

# 畫面上的表：比例寫成百分比；沒有波次時不列 wave
testinfo_display <- function(rl) {
  d <- rl |>
    dplyr::mutate(floor = kitsui_pct(.data$floor), ceiling = kitsui_pct(.data$ceiling)) |>
    dplyr::select("wave", "n_items", "n", "floor", "ceiling", "alpha", "omega", "separation", "marginal",
                  "error_var")
  if (all(!nzchar(d$wave))) d$wave <- NULL
  d
}

# scores.csv 的欄名和波次的對應（例如「ability_t1 是 G1、ability_t2 是 G2」）；沒有波次時只有 ability
testinfo_wave_map <- function(rl) {
  # 原文：能力值在 ability 欄
  if (all(!nzchar(rl$wave))) return("\u80fd\u529b\u503c\u5728 ability \u6b04")
  # 原文：ability_t%d 是 %s | 、
  paste(sprintf("ability_t%d \u662f %s", rl$time, rl$wave), collapse = "\u3001")
}
