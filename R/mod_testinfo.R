# 測驗資訊：題數、人數、地板、天花板、各類信度、結構效度，和單指標信度校正（SI）的語法。
# 資料來源是簡易模式算好的結果（mod_simple_server() 傳回的 full；計算在 pipeline_simple.R）。
# 只有能力值與 SE 的分數檔算不出估計能力值的信度（要題目參數與逐題作答），所以不收分數檔。

#' @noRd
mod_testinfo_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    kitDesign::kit_tab_guide(
      # 原文：看這份測驗在每一波測得準不準：題數、人數、0 分與滿分的比例（地板、天花板）、
      goal = paste0("\u770b\u9019\u4efd\u6e2c\u9a57\u5728\u6bcf\u4e00\u6ce2\u6e2c\u5f97\u6e96\u4e0d\u6e96\uff1a\u984c\u6578\u3001\u4eba\u6578\u30010 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\uff08\u5730\u677f\u3001\u5929\u82b1\u677f\uff09\u3001",
                    # 原文：各類信度、結構效度（單向度），以及把能力值放進結構方程模式時的單指標信度校正（SI）語法。
                    "\u5404\u985e\u4fe1\u5ea6\u3001\u7d50\u69cb\u6548\u5ea6\uff08\u55ae\u5411\u5ea6\uff09\uff0c\u4ee5\u53ca\u628a\u80fd\u529b\u503c\u653e\u9032\u7d50\u69cb\u65b9\u7a0b\u6a21\u5f0f\u6642\u7684\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u8a9e\u6cd5\u3002"),
      steps = c(
        # 原文：先在「簡易模式」放資料、按「開始計算」。
        "\u5148\u5728\u300c\u7c21\u6613\u6a21\u5f0f\u300d\u653e\u8cc7\u6599\u3001\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\u3002",
        # 原文：看每一波的測驗資訊；有【要處理】【留意】的提醒先看。
        "\u770b\u6bcf\u4e00\u6ce2\u7684\u6e2c\u9a57\u8cc7\u8a0a\uff1b\u6709\u3010\u8981\u8655\u7406\u3011\u3010\u7559\u610f\u3011\u7684\u63d0\u9192\u5148\u770b\u3002",
        # 原文：複製或下載語法。
        "\u8907\u88fd\u6216\u4e0b\u8f09\u8a9e\u6cd5\u3002"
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
    # Structural validity: only when the button is pressed (the CFA takes minutes with many items).
    # It belongs to one result: a new run or other excluded items show the button again
    validity <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$run_validity, {
      res <- shiny::req(simple())
      # 原文：計算結構效度中…
      v <- shiny::withProgress(message = "\u8a08\u7b97\u7d50\u69cb\u6548\u5ea6\u4e2d\u2026", value = 0.3,
                               kitsui_simple_validity_of(res))
      validity(list(res = res, v = v))
    })
    current_validity <- shiny::reactive({
      st <- validity()
      if (!is.null(st) && identical(st$res, simple())) st$v
    })
    output$validity_block <- shiny::renderUI({
      v <- current_validity()
      if (is.null(v)) validity_start_ui(ns) else validity_ui(ns, v)
    })
    output$validity <- kit_table(validity_display(shiny::req(current_validity())))
    # 原文：下載結構效度（CSV）
    output$dl_validity_ui <- render_download_csv(session, "dl_validity", "\u4e0b\u8f09\u7d50\u69cb\u6548\u5ea6\uff08CSV\uff09",
                                                 \() shiny::req(current_validity()), "structural_validity")
    # 原文：下載測驗資訊（CSV）
    output$dl_testinfo_ui <- render_download_csv(session, "dl_testinfo", "\u4e0b\u8f09\u6e2c\u9a57\u8cc7\u8a0a\uff08CSV\uff09",
                                                 \() testinfo_csv(shiny::req(simple())$reliability), "test_info")
  })
}

# 成長模式跑完看哪裡（簡易模式的 growth.R）
lgm_read_hint <- function() {
  shiny::tags$p(class = "kit-hint", paste0(
    # 原文：跑完看 summary() 的兩處。Intercepts 下的 i 是時間為 0 時的平均能力值，s 是時間每增加 1 平均成長多少
    "\u8dd1\u5b8c\u770b summary() \u7684\u5169\u8655\u3002Intercepts \u4e0b\u7684 i \u662f\u6642\u9593\u70ba 0 \u6642\u7684\u5e73\u5747\u80fd\u529b\u503c\uff0cs \u662f\u6642\u9593\u6bcf\u589e\u52a0 1 \u5e73\u5747\u6210\u9577\u591a\u5c11",
    # 原文：（單位和分數一樣，WLE 是 logit）；s 的 P(>|z|) 小於 .05 表示平均有成長（正）或下降（負）。
    "\uff08\u55ae\u4f4d\u548c\u5206\u6578\u4e00\u6a23\uff0cWLE \u662f logit\uff09\uff1bs \u7684 P(>|z|) \u5c0f\u65bc .05 \u8868\u793a\u5e73\u5747\u6709\u6210\u9577\uff08\u6b63\uff09\u6216\u4e0b\u964d\uff08\u8ca0\uff09\u3002",
    # 原文：Variances 下的 s 是每個人成長速度的差異，顯著表示每個人改變的速度不一樣。
    "Variances \u4e0b\u7684 s \u662f\u6bcf\u500b\u4eba\u6210\u9577\u901f\u5ea6\u7684\u5dee\u7570\uff0c\u986f\u8457\u8868\u793a\u6bcf\u500b\u4eba\u6539\u8b8a\u7684\u901f\u5ea6\u4e0d\u4e00\u6a23\u3002"))
}

# 畫面：提醒、表、說明，再來是 SI
testinfo_body_ui <- function(ns, res) {
  rl <- res$reliability
  si_ok <- any(!is.na(rl$error_var))
  shiny::tagList(
    # 原文：測驗資訊
    shiny::h4("\u6e2c\u9a57\u8cc7\u8a0a"),
    testinfo_summary_ui(rl),
    testinfo_warning_ui(rl),
    shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("table"))),
    shiny::tags$div(class = "kit-downloads", ui_download(ns("dl_testinfo"))),
    testinfo_report_ui(),
    shiny::uiOutput(ns("validity_block")),
    # 原文：單指標信度校正（SI）
    shiny::h4("\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09"),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：能力值有測量誤差，當預測變項時不校正，係數會被低估；只當依變項時不用校正。
      "\u80fd\u529b\u503c\u6709\u6e2c\u91cf\u8aa4\u5dee\uff0c\u7576\u9810\u6e2c\u8b8a\u9805\u6642\u4e0d\u6821\u6b63\uff0c\u4fc2\u6578\u6703\u88ab\u4f4e\u4f30\uff1b\u53ea\u7576\u4f9d\u8b8a\u9805\u6642\u4e0d\u7528\u6821\u6b63\u3002",
      # 原文：照你要做的分析選語法檔：
      "\u7167\u4f60\u8981\u505a\u7684\u5206\u6790\u9078\u8a9e\u6cd5\u6a94\uff1a"
    )),
    si_choice_ui(),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：語法讀簡易模式下載的 scores.csv（每人一列），
      "\u8a9e\u6cd5\u8b80\u7c21\u6613\u6a21\u5f0f\u4e0b\u8f09\u7684 scores.csv\uff08\u6bcf\u4eba\u4e00\u5217\uff09\uff0c",
      # 原文：。
      testinfo_wave_map(rl), "\u3002"
    )),
    if (si_ok) kitDesign::kit_code(kitsui_simple_si_code(rl, res$prep$has_wave, kitsui_simple_growth_avoid(rl)), label = "si.R") else
      # 原文：這一次的估計能力值的信度算不出來，所以沒有 SI 的語法。
      shiny::tags$p(class = "kit-hint", "\u9019\u4e00\u6b21\u7684\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u7b97\u4e0d\u51fa\u4f86\uff0c\u6240\u4ee5\u6c92\u6709 SI \u7684\u8a9e\u6cd5\u3002"),
    if (si_ok && nrow(rl) > 1) si_model_ui(rl),
    # 原文：的方法段落範本（用了 | 才貼）
    kitDesign::kit_detail("SI \u7684\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\uff08\u7528\u4e86 si.R \u624d\u8cbc\uff09", simple_method_ui(kitsui_simple_si_method(rl))),
    # 原文：名詞小辭典
    kitDesign::kit_detail("\u540d\u8a5e\u5c0f\u8fad\u5178", simple_glossary_ui("testinfo"))
  )
}

# Literature for the reliability hint on the test information tab (not in the method text)
KITSUI_TESTINFO_REFS <- c(
  # 原文：Benckwitz, L., Kohl, K., Roloff, J., Lüdtke, O., & Guill, K. (2023). Reciprocal relationships
  benckwitz = paste0("Benckwitz, L., Kohl, K., Roloff, J., L\u00fcdtke, O., & Guill, K. (2023). Reciprocal relationships ",
                     # 原文：between parental and scholastic homework assistance and students’ academic functioning at
                     "between parental and scholastic homework assistance and students\u2019 academic functioning at ",
                     "elementary school. Frontiers in Psychology, 14, 1106362. https://doi.org/10.3389/fpsyg.2023.1106362"),
  # 原文：Kvasková, L., Hlaďo, P., Palíšek, P., Šašinka, V., Hirschi, A., Ježek, S., & Macek, P. (2023).
  kvaskova = paste0("Kvaskov\u00e1, L., Hla\u010fo, P., Pal\u00ed\u0161ek, P., \u0160a\u0161inka, V., Hirschi, A., Je\u017eek, S., & Macek, P. (2023). ",
                    # 原文：A longitudinal study of relationships between vocational graduates’ career adaptability,
                    "A longitudinal study of relationships between vocational graduates\u2019 career adaptability, ",
                    "career decision-making self-efficacy, vocational identity clarity, and life satisfaction. ",
                    # 原文：Journal of Career Assessment, 31, 27–49. https://doi.org/10.1177/10690727221084106
                    "Journal of Career Assessment, 31, 27\u201349. https://doi.org/10.1177/10690727221084106"),
  marino = paste0("Marino, C., Zagaria, A., Casale, S., Vieno, A., Canale, N., Franceschini, C., Mansueto, G., & ",
                  "Spada, M. M. (2025). Restless minds, restless nights: A 2-wave preliminary study on the ",
                  "associations between sleep quality, negative metacognitions and problematic smartphone use. ",
                  # 原文：Journal of Behavioral Addictions, 14(2), 1107–1113. https://doi.org/10.1556/2006.2025.00055
                  "Journal of Behavioral Addictions, 14(2), 1107\u20131113. https://doi.org/10.1556/2006.2025.00055"),
  lewandowsky = paste0("Lewandowsky, S., Gignac, G. E., & Oberauer, K. (2013). The role of conspiracist ideation and ",
                       "worldviews in predicting rejection of science. PLoS ONE, 8(10), e75637. ",
                       "https://doi.org/10.1371/journal.pone.0075637"),
  tanaka = paste0("Tanaka, A., Tamura, A., Ishii, R., Ishikawa, S., Nakazato, N., Ohtani, K., Sakaki, M., ",
                  "Suzuki, T., & Murayama, K. (2023). Longitudinal association between maternal autonomy support ",
                  # 原文：and controlling parenting and adolescents’ depressive symptoms. Journal of Youth and
                  "and controlling parenting and adolescents\u2019 depressive symptoms. Journal of Youth and ",
                  # 原文：Adolescence, 52, 1058–1073. https://doi.org/10.1007/s10964-022-01722-1
                  "Adolescence, 52, 1058\u20131073. https://doi.org/10.1007/s10964-022-01722-1"),
  hoffmann = paste0("Hoffmann, L., Hilger, N., Riolino, E., Lenz, A., & Banse, R. (2023). Partner support and ",
                    "relationship quality as potential resources for childbirth and the transition to parenthood. ",
                    "BMC Pregnancy and Childbirth, 23(1), 435. https://doi.org/10.1186/s12884-023-05748-6"),
  schmid = paste0("Schmid, J., Conzelmann, A., Engel, R., Kuettel, A., & Schmid, M. J. (2023). Retirement from ",
                  "elite sport and self-esteem: A longitudinal study over 12 years. Frontiers in Psychology, 14, ",
                  "1176573. https://doi.org/10.3389/fpsyg.2023.1176573"),
  # 原文：Schumacher, A., Kammerer, Y., Scharinger, C., Gottschling, S., Hübner, N., Tibus, M., Kasneci, E.,
  schumacher = paste0("Schumacher, A., Kammerer, Y., Scharinger, C., Gottschling, S., H\u00fcbner, N., Tibus, M., Kasneci, E., ",
                      "Appel, T., Gerjets, P., & Bardach, L. (2025). How do intellectually curious and interested ",
                      "people learn and attain knowledge? A focus on behavioral traces of information seeking. ",
                      "European Journal of Personality, 40, 87\u2013110. https://doi.org/10.1177/08902070241309124")
)

# How to report reliability: the raw total score (alpha, omega) or the WLE (reliability of the
# estimated abilities), each with the literature behind it, then the full references
testinfo_report_ui <- function() {
  refs <- sort(unname(c(KITSUI_TESTINFO_REFS, KITSUI_SIMPLE_REFS[c("bechger", "green_yang")])))
  shiny::tags$div(
    class = "kit-hint",
    # 原文：n_items 是題數，n 是人數，floor、ceiling 是 0 分與滿分的比例。信度照你用的分數選一種報，論文寫兩位小數（例如 .62）：
    shiny::tags$p("n_items \u662f\u984c\u6578\uff0cn \u662f\u4eba\u6578\uff0cfloor\u3001ceiling \u662f 0 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\u3002\u4fe1\u5ea6\u7167\u4f60\u7528\u7684\u5206\u6578\u9078\u4e00\u7a2e\u5831\uff0c\u8ad6\u6587\u5beb\u5169\u4f4d\u5c0f\u6578\uff08\u4f8b\u5982 .62\uff09\uff1a"),
    shiny::tags$ol(
      shiny::tags$li(
        # 原文：用原始總分時：文獻上常報 alpha（例如 Benckwitz et al., 2023）或 omega（例如 Kvasková et al., 2023; Marino et al., 2025）；
        "\u7528\u539f\u59cb\u7e3d\u5206\u6642\uff1a\u6587\u737b\u4e0a\u5e38\u5831 alpha\uff08\u4f8b\u5982 Benckwitz et al., 2023\uff09\u6216 omega\uff08\u4f8b\u5982 Kvaskov\u00e1 et al., 2023; Marino et al., 2025\uff09\uff1b",
        # 原文：為什麼用 omega 而不用 alpha，見 Lewandowsky et al. (2013)。這裡的 omega 是 ω total（題目當連續變項）。
        "\u70ba\u4ec0\u9ebc\u7528 omega \u800c\u4e0d\u7528 alpha\uff0c\u898b Lewandowsky et al. (2013)\u3002\u9019\u88e1\u7684 omega \u662f \u03c9 total\uff08\u984c\u76ee\u7576\u9023\u7e8c\u8b8a\u9805\uff09\u3002",
        # 原文：兩個都只用每一題都有作答的人（人數在下載的 CSV 的 n_complete 欄）。
        "\u5169\u500b\u90fd\u53ea\u7528\u6bcf\u4e00\u984c\u90fd\u6709\u4f5c\u7b54\u7684\u4eba\uff08\u4eba\u6578\u5728\u4e0b\u8f09\u7684 CSV \u7684 n_complete \u6b04\uff09\u3002",
        # 原文：註：題目是次序類別時，也有類別的 ω（Green & Yang, 2009），這裡沒有算。
        shiny::tags$small(class = "d-block", "\u8a3b\uff1a\u984c\u76ee\u662f\u6b21\u5e8f\u985e\u5225\u6642\uff0c\u4e5f\u6709\u985e\u5225\u7684 \u03c9\uff08Green & Yang, 2009\uff09\uff0c\u9019\u88e1\u6c92\u6709\u7b97\u3002")
      ),
      shiny::tags$li(
        # 原文：用能力值（WLE，下載的 ability 欄）時：報 ability_rel，也就是估計能力值的信度（Bechger et al., 2003），
        "\u7528\u80fd\u529b\u503c\uff08WLE\uff0c\u4e0b\u8f09\u7684 ability \u6b04\uff09\u6642\uff1a\u5831 ability_rel\uff0c\u4e5f\u5c31\u662f\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff08Bechger et al., 2003\uff09\uff0c",
        # 原文：由題目參數和這一波的能力分布算出，缺答的人也算得到。對 IRT 能力值做單指標校正的例子見 Schumacher et al. (2025)。
        "\u7531\u984c\u76ee\u53c3\u6578\u548c\u9019\u4e00\u6ce2\u7684\u80fd\u529b\u5206\u5e03\u7b97\u51fa\uff0c\u7f3a\u7b54\u7684\u4eba\u4e5f\u7b97\u5f97\u5230\u3002\u5c0d IRT \u80fd\u529b\u503c\u505a\u55ae\u6307\u6a19\u6821\u6b63\u7684\u4f8b\u5b50\u898b Schumacher et al. (2025)\u3002",
        # 原文：separation（用標準誤平均算的信度）只當參考。
        "separation\uff08\u7528\u6a19\u6e96\u8aa4\u5e73\u5747\u7b97\u7684\u4fe1\u5ea6\uff09\u53ea\u7576\u53c3\u8003\u3002"
      )
    ),
    # 原文：一個分數配一個信度：總分配 omega，WLE 配估計能力值的信度。文獻上也有人把信度直接固定成 .80 或 .90
    # 原文：（Tanaka et al., 2023; Hoffmann et al., 2023; Schmid et al., 2023），但很少說明為什麼選這個數字。
    shiny::tags$p(paste0("\u4e00\u500b\u5206\u6578\u914d\u4e00\u500b\u4fe1\u5ea6\uff1a\u7e3d\u5206\u914d omega\uff0cWLE \u914d\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u3002\u6587\u737b\u4e0a\u4e5f\u6709\u4eba\u628a\u4fe1\u5ea6\u76f4\u63a5\u56fa\u5b9a\u6210 .80 \u6216 .90",
                         "\uff08Tanaka et al., 2023; Hoffmann et al., 2023; Schmid et al., 2023\uff09\uff0c\u4f46\u5f88\u5c11\u8aaa\u660e\u70ba\u4ec0\u9ebc\u9078\u9019\u500b\u6578\u5b57\u3002")),
    # 原文：var_wle、error_var 給 SI 用（見下面）。各欄的意思見最下面的名詞小辭典。
    shiny::tags$p("var_wle\u3001error_var \u7d66 SI \u7528\uff08\u898b\u4e0b\u9762\uff09\u3002\u5404\u6b04\u7684\u610f\u601d\u898b\u6700\u4e0b\u9762\u7684\u540d\u8a5e\u5c0f\u8fad\u5178\u3002"),
    shiny::tags$details(
      # 原文：文獻
      shiny::tags$summary("\u6587\u737b"),
      shiny::tags$ul(lapply(refs, shiny::tags$li))
    )
  )
}

# 提醒：地板或天花板超過 15%（黃色）或 5%（一般）、題數少於 3 題、估計能力值的信度低於 .5 的波次
testinfo_warning_ui <- function(rl) {
  issues <- kitsui_testinfo_issues(rl)
  shiny::tagList(
    if (length(issues$extreme) > 0 && kitsui_extreme_scale_wide(rl)) kitDesign::kit_callout(
      # 原文：【留意】多數波次的地板或天花板超過 15%： | 、 | 。
      shiny::tags$strong("\u3010\u7559\u610f\u3011\u591a\u6578\u6ce2\u6b21\u7684\u5730\u677f\u6216\u5929\u82b1\u677f\u8d85\u904e 15%\uff1a"), paste0(paste(issues$extreme, collapse = "\u3001"), "\u3002"),
      # 原文：這是量表本身的特性（例如症狀量表多數人沒有症狀），不是哪一波出了問題，所以每一波照樣放進縱貫模式（growth.R、si.R）。
      "\u9019\u662f\u91cf\u8868\u672c\u8eab\u7684\u7279\u6027\uff08\u4f8b\u5982\u75c7\u72c0\u91cf\u8868\u591a\u6578\u4eba\u6c92\u6709\u75c7\u72c0\uff09\uff0c\u4e0d\u662f\u54ea\u4e00\u6ce2\u51fa\u4e86\u554f\u984c\uff0c\u6240\u4ee5\u6bcf\u4e00\u6ce2\u7167\u6a23\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\uff08growth.R\u3001si.R\uff09\u3002",
      # 原文：能力值在那一端被壓扁，斜率變異和相關會偏低，信度也修不了；論文裡報各波的比例（方法描述已經寫好）。
      "\u80fd\u529b\u503c\u5728\u90a3\u4e00\u7aef\u88ab\u58d3\u6241\uff0c\u659c\u7387\u8b8a\u7570\u548c\u76f8\u95dc\u6703\u504f\u4f4e\uff0c\u4fe1\u5ea6\u4e5f\u4fee\u4e0d\u4e86\uff1b\u8ad6\u6587\u88e1\u5831\u5404\u6ce2\u7684\u6bd4\u4f8b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\u3002",
      warn = TRUE
    ) else if (length(issues$extreme) > 0) kitDesign::kit_callout(
      # 原文：地板或天花板超過 15%： | 、 | 。
      # 原文：【要處理】地板或天花板超過 15%：
      shiny::tags$strong("\u3010\u8981\u8655\u7406\u3011\u5730\u677f\u6216\u5929\u82b1\u677f\u8d85\u904e 15%\uff1a"), paste0(paste(issues$extreme, collapse = "\u3001"), "\u3002"),
      # 原文：題目對這些波次太容易（或太難），能力值在那一端被壓扁（見名詞小辭典的地板與天花板）。
      "\u984c\u76ee\u5c0d\u9019\u4e9b\u6ce2\u6b21\u592a\u5bb9\u6613\uff08\u6216\u592a\u96e3\uff09\uff0c\u80fd\u529b\u503c\u5728\u90a3\u4e00\u7aef\u88ab\u58d3\u6241\uff08\u898b\u540d\u8a5e\u5c0f\u8fad\u5178\u7684\u5730\u677f\u8207\u5929\u82b1\u677f\uff09\u3002",
      # 原文：信度處理的是誤差，修不了壓扁：論文裡照樣報這些波次的信度並寫出滿分或 0 分的比例（方法描述已經寫好）。
      "\u4fe1\u5ea6\u8655\u7406\u7684\u662f\u8aa4\u5dee\uff0c\u4fee\u4e0d\u4e86\u58d3\u6241\uff1a\u8ad6\u6587\u88e1\u7167\u6a23\u5831\u9019\u4e9b\u6ce2\u6b21\u7684\u4fe1\u5ea6\u4e26\u5beb\u51fa\u6eff\u5206\u6216 0 \u5206\u7684\u6bd4\u4f8b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\u3002",
      warn = TRUE
    ),
    if (length(issues$mild) > 0) kitDesign::kit_callout(
      # 原文：滿分或 0 分超過 5%： | 、 | 。
      # 原文：【留意】滿分或 0 分超過 5%：
      shiny::tags$strong("\u3010\u7559\u610f\u3011\u6eff\u5206\u6216 0 \u5206\u8d85\u904e 5%\uff1a"), paste0(paste(issues$mild, collapse = "\u3001"), "\u3002"),
      # 原文：成長模式的斜率變異與截距–斜率相關會偏低，信度校正修不了。斜率平均受影響較小。
      "\u6210\u9577\u6a21\u5f0f\u7684\u659c\u7387\u8b8a\u7570\u8207\u622a\u8ddd\u2013\u659c\u7387\u76f8\u95dc\u6703\u504f\u4f4e\uff0c\u4fe1\u5ea6\u6821\u6b63\u4fee\u4e0d\u4e86\u3002\u659c\u7387\u5e73\u5747\u53d7\u5f71\u97ff\u8f03\u5c0f\u3002"
    ),
    if (length(issues$few) > 0) kitDesign::kit_callout(
      # 原文：題數少於 3 題： | 、 | 。
      # 原文：【要處理】題數少於 3 題：
      shiny::tags$strong("\u3010\u8981\u8655\u7406\u3011\u984c\u6578\u5c11\u65bc 3 \u984c\uff1a"), paste0(paste(issues$few, collapse = "\u3001"), "\u3002"),
      # 原文：分數只有很少幾種可能值。
      "\u5206\u6578\u53ea\u6709\u5f88\u5c11\u5e7e\u7a2e\u53ef\u80fd\u503c\u3002",
      warn = TRUE
    ),
    if (length(issues$low) > 0) kitDesign::kit_callout(
      # 原文：估計能力值的信度低於 .5： | 、 | 。
      # 原文：【要小心】估計能力值的信度低於 .5：
      shiny::tags$strong("\u3010\u8981\u5c0f\u5fc3\u3011\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u4f4e\u65bc .5\uff1a"), paste0(paste(issues$low, collapse = "\u3001"), "\u3002"),
      # 原文：這些波次的分數誤差大，個人的分數要小心解釋。
      "\u9019\u4e9b\u6ce2\u6b21\u7684\u5206\u6578\u8aa4\u5dee\u5927\uff0c\u500b\u4eba\u7684\u5206\u6578\u8981\u5c0f\u5fc3\u89e3\u91cb\u3002",
      warn = TRUE
    )
  )
}

# 最上面一句：哪些波次可以放進縱貫模式（兩波以上時）
testinfo_summary_ui <- function(rl) {
  if (nrow(rl) < 2 || all(!nzchar(rl$wave))) return(NULL)
  avoid <- kitsui_simple_growth_avoid(rl)
  bad <- paste0("ability_t", rl$time) %in% names(avoid)
  # 原文：縱貫分析： | 每一波都可以放進成長模式。
  shiny::tags$p(shiny::tags$strong("\u7e31\u8cab\u5206\u6790\uff1a"), if (!any(bad)) "\u6bcf\u4e00\u6ce2\u90fd\u53ef\u4ee5\u653e\u9032\u6210\u9577\u6a21\u5f0f\u3002" else paste0(
    # 原文：%s 可以放進成長模式； | 、
    if (any(!bad)) sprintf("%s \u53ef\u4ee5\u653e\u9032\u6210\u9577\u6a21\u5f0f\uff1b", paste(rl$wave[!bad], collapse = "\u3001")) else "",
    # 原文：不建議（原因見下面的【要處理】）。要保留也可以，論文裡要說明。
    sprintf("%s \u4e0d\u5efa\u8b70\uff08\u539f\u56e0\u898b\u4e0b\u9762\u7684\u3010\u8981\u8655\u7406\u3011\uff09\u3002\u8981\u4fdd\u7559\u4e5f\u53ef\u4ee5\uff0c\u8ad6\u6587\u88e1\u8981\u8aaa\u660e\u3002",
            # 原文：、
            paste(rl$wave[bad], collapse = "\u3001"))))
}

# 畫面上的表：比例寫成百分比；SI 用的 var_wle、error_var 放最右邊；信度與 SI 的欄到小數第四位；沒有波次時不列 wave
testinfo_display <- function(rl) {
  d <- rl |>
    dplyr::mutate(floor = kitsui_pct(.data$floor), ceiling = kitsui_pct(.data$ceiling)) |>
    dplyr::select("wave", "n_items", "n", "floor", "ceiling", "ability_rel", "alpha", "omega", "separation",
                  "var_wle", "error_var")
  if (all(!nzchar(d$wave))) d$wave <- NULL
  # 信度與 SI 的欄都寫到小數第四位（同一張表位數一致；論文寫兩位）
  for (v in c("ability_rel", "alpha", "omega", "separation", "var_wle", "error_var")) d[[v]] <- kit_fixed(d[[v]], 4)
  d
}

# scores.csv 的欄名和波次的對應（例如「ability_t1 是 G1、ability_t2 是 G2」）；沒有波次時只有 ability
testinfo_wave_map <- function(rl) {
  # 原文：能力值在 ability 欄
  if (all(!nzchar(rl$wave))) return("\u80fd\u529b\u503c\u5728 ability \u6b04")
  # 原文：ability_t%d 是 %s | 、
  paste(sprintf("ability_t%d \u662f %s", rl$time, rl$wave), collapse = "\u3001")
}

# 結構效度（單向度）：提醒、表、說明、方法段落
# 結構效度還沒算：說明和按鈕
validity_start_ui <- function(ns) {
  shiny::tagList(
    # 原文：結構效度（單向度）
    shiny::h4("\u7d50\u69cb\u6548\u5ea6\uff08\u55ae\u5411\u5ea6\uff09"),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：看題目是不是只測一個能力：每一波做一個單因素驗證性因素分析（CFA）與平行分析。
      "\u770b\u984c\u76ee\u662f\u4e0d\u662f\u53ea\u6e2c\u4e00\u500b\u80fd\u529b\uff1a\u6bcf\u4e00\u6ce2\u505a\u4e00\u500b\u55ae\u56e0\u7d20\u9a57\u8b49\u6027\u56e0\u7d20\u5206\u6790\uff08CFA\uff09\u8207\u5e73\u884c\u5206\u6790\u3002",
      # 原文：題目多時要幾分鐘，所以按了才算。一波超過 | 題時只做平行分析（CFA 會用掉太多記憶體）。
      "\u984c\u76ee\u591a\u6642\u8981\u5e7e\u5206\u9418\uff0c\u6240\u4ee5\u6309\u4e86\u624d\u7b97\u3002\u4e00\u6ce2\u8d85\u904e ", KITSUI_CFA_MAX_ITEMS,
      " \u984c\u6642\u53ea\u505a\u5e73\u884c\u5206\u6790\uff08CFA \u6703\u7528\u6389\u592a\u591a\u8a18\u61b6\u9ad4\uff09\u3002")),
    # 原文：計算結構效度
    shiny::actionButton(ns("run_validity"), "\u8a08\u7b97\u7d50\u69cb\u6548\u5ea6", class = kitDesign::kit_btn_class("secondary"))
  )
}

validity_ui <- function(ns, v) {
  if (is.null(v) || nrow(v) == 0) return(NULL)
  issues <- kitsui_validity_issues(v)
  shiny::tagList(
    # 原文：結構效度（單向度）
    shiny::h4("\u7d50\u69cb\u6548\u5ea6\uff08\u55ae\u5411\u5ea6\uff09"),
    if (length(issues) > 0) kitDesign::kit_callout(
      # 原文：沒有達到良好適配的波次： | 、 | 。
      shiny::tags$strong("\u6c92\u6709\u9054\u5230\u826f\u597d\u9069\u914d\u7684\u6ce2\u6b21\uff1a"), paste0(paste(issues, collapse = "\u3001"), "\u3002"),
      # 原文：這些波次的題目可能不只測一個能力（或有幾題彼此特別相關）。看一下這一波的題目內容；
      "\u9019\u4e9b\u6ce2\u6b21\u7684\u984c\u76ee\u53ef\u80fd\u4e0d\u53ea\u6e2c\u4e00\u500b\u80fd\u529b\uff08\u6216\u6709\u5e7e\u984c\u5f7c\u6b64\u7279\u5225\u76f8\u95dc\uff09\u3002\u770b\u4e00\u4e0b\u9019\u4e00\u6ce2\u7684\u984c\u76ee\u5167\u5bb9\uff1b",
      # 原文：論文裡照實報告這些數字。
      "\u8ad6\u6587\u88e1\u7167\u5be6\u5831\u544a\u9019\u4e9b\u6578\u5b57\u3002",
      warn = TRUE
    ),
    shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("validity"))),
    shiny::tags$div(class = "kit-downloads", ui_download(ns("dl_validity"))),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：每一波一個單因素驗證性因素分析（CFA）：題目當作次序變項，用 WLSMV 估計（R 套件 lavaan），
      "\u6bcf\u4e00\u6ce2\u4e00\u500b\u55ae\u56e0\u7d20\u9a57\u8b49\u6027\u56e0\u7d20\u5206\u6790\uff08CFA\uff09\uff1a\u984c\u76ee\u7576\u4f5c\u6b21\u5e8f\u8b8a\u9805\uff0c\u7528 WLSMV \u4f30\u8a08\uff08R \u5957\u4ef6 lavaan\uff09\uff0c",
      # 原文：cfi、tli、rmsea（rmsea_ci 是 90% 信賴區間）、srmr 是適配度，良好適配是 CFI、TLI 至少 .95，
      "cfi\u3001tli\u3001rmsea\uff08rmsea_ci \u662f 90% \u4fe1\u8cf4\u5340\u9593\uff09\u3001srmr \u662f\u9069\u914d\u5ea6\uff0c\u826f\u597d\u9069\u914d\u662f CFI\u3001TLI \u81f3\u5c11 .95\uff0c",
      # 原文：RMSEA 至多 .06，SRMR 至多 .08（Hu & Bentler, 1999），沒達到的有黃色提醒。
      "RMSEA \u81f3\u591a .06\uff0cSRMR \u81f3\u591a .08\uff08Hu & Bentler, 1999\uff09\uff0c\u6c92\u9054\u5230\u7684\u6709\u9ec3\u8272\u63d0\u9192\u3002",
      # 原文：只有 3 題時模式剛好識別，沒有適配度（留空）。eigen_ratio 是多分格相關矩陣第一與第二特徵值的比，
      "\u53ea\u6709 3 \u984c\u6642\u6a21\u5f0f\u525b\u597d\u8b58\u5225\uff0c\u6c92\u6709\u9069\u914d\u5ea6\uff08\u7559\u7a7a\uff09\u3002eigen_ratio \u662f\u591a\u5206\u683c\u76f8\u95dc\u77e9\u9663\u7b2c\u4e00\u8207\u7b2c\u4e8c\u7279\u5fb5\u503c\u7684\u6bd4\uff0c",
      # 原文：first_share 是第一個成分解釋的變異比例，n_parallel 是平行分析建議的成分數（1 就是單向度；R 套件 psych）。
      "first_share \u662f\u7b2c\u4e00\u500b\u6210\u5206\u89e3\u91cb\u7684\u8b8a\u7570\u6bd4\u4f8b\uff0cn_parallel \u662f\u5e73\u884c\u5206\u6790\u5efa\u8b70\u7684\u6210\u5206\u6578\uff081 \u5c31\u662f\u55ae\u5411\u5ea6\uff1bR \u5957\u4ef6 psych\uff09\u3002",
      # 原文：只用這一波有人作答、而且有兩種以上分數的題。TLI 大於 1 是正常的，表示適配很好。
      "\u53ea\u7528\u9019\u4e00\u6ce2\u6709\u4eba\u4f5c\u7b54\u3001\u800c\u4e14\u6709\u5169\u7a2e\u4ee5\u4e0a\u5206\u6578\u7684\u984c\u3002TLI \u5927\u65bc 1 \u662f\u6b63\u5e38\u7684\uff0c\u8868\u793a\u9069\u914d\u5f88\u597d\u3002")),
    # 原文：結構效度的方法段落範本
    kitDesign::kit_detail("\u7d50\u69cb\u6548\u5ea6\u7684\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c", simple_method_ui(kitsui_simple_validity_method(v)))
  )
}

# 結構效度的表：適配度到小數 3 位，RMSEA 的信賴區間寫成一欄；沒有波次時不列 wave
validity_display <- function(v) {
  f3 <- \(x) ifelse(is.na(x), "", sprintf("%.3f", x))
  d <- data.frame(wave = v$wave, n = v$n, n_items = v$n_items, df = ifelse(is.na(v$df), "", format(v$df)),
                  cfi = f3(v$cfi), tli = f3(v$tli), rmsea = f3(v$rmsea),
                  rmsea_ci = ifelse(is.na(v$rmsea_lo), "", sprintf("[%.3f, %.3f]", v$rmsea_lo, v$rmsea_hi)),
                  srmr = f3(v$srmr), eigen_ratio = ifelse(is.na(v$eigen_ratio), "", sprintf("%.2f", v$eigen_ratio)),
                  first_share = ifelse(is.na(v$first_share), "", kitsui_pct(v$first_share)),
                  n_parallel = ifelse(is.na(v$n_parallel), "", format(v$n_parallel)),
                  note = v$cfa_note)
  if (all(!nzchar(d$note))) d$note <- NULL
  if (all(!nzchar(d$wave))) d$wave <- NULL
  d
}

# Mplus 語法的收合區塊（簡易模式的成長模式）：same 是模式相同的 lavaan 檔名，short 是短欄名的例子
mplus_detail_ui <- function(code, same = "growth.R", label = "growth_mplus.R", short = "T1", brief = FALSE) {
  kitDesign::kit_detail(
    # 原文：Mplus 語法（MplusAutomation）
    "Mplus \u8a9e\u6cd5\uff08MplusAutomation\uff09",
    # 原文：和 | 相同的模式。 | 怎麼執行，見簡易模式的 | 。
    # 原文：和 | 相同的模式，用 | 套件 | 寫出輸入檔並執行 | ；跑完先看最後兩行印出的錯誤與警告。
    if (brief) shiny::tags$p(class = "kit-hint", sprintf("\u548c %s \u76f8\u540c\u7684\u6a21\u5f0f\uff0c\u7528 R \u5957\u4ef6 MplusAutomation \u5beb\u51fa\u8f38\u5165\u6a94\u4e26\u57f7\u884c Mplus\uff1b\u8dd1\u5b8c\u5148\u770b\u6700\u5f8c\u5169\u884c\u5370\u51fa\u7684\u932f\u8aa4\u8207\u8b66\u544a\u3002", same)) else shiny::tags$p(class = "kit-hint", sprintf(paste0(
      # 原文：Mplus 是要授權的付費軟體；沒有的話用上面的 %s 就好，模式相同。
      "Mplus \u662f\u8981\u6388\u6b0a\u7684\u4ed8\u8cbb\u8edf\u9ad4\uff1b\u6c92\u6709\u7684\u8a71\u7528\u4e0a\u9762\u7684 %s \u5c31\u597d\uff0c\u6a21\u5f0f\u76f8\u540c\u3002",
      # 原文：有 Mplus 時用 R 套件 MplusAutomation 執行：腳本把分數欄換成 %s 這樣的短名（Mplus 的欄名最多 8 個字），
      "\u6709 Mplus \u6642\u7528 R \u5957\u4ef6 MplusAutomation \u57f7\u884c\uff1a\u8173\u672c\u628a\u5206\u6578\u6b04\u63db\u6210 %s \u9019\u6a23\u7684\u77ed\u540d\uff08Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff09\uff0c",
      # 原文：再由 mplusModeler() 寫出輸入檔、資料檔並執行 Mplus。
      "\u518d\u7531 mplusModeler() \u5beb\u51fa\u8f38\u5165\u6a94\u3001\u8cc7\u6599\u6a94\u4e26\u57f7\u884c Mplus\u3002"), same, short)),
    kitDesign::kit_code(code, label = label)
  )
}

# si.R 的模式（三波以上是只留截距的 ALT，兩波是前一波預測後一波）：怎麼讀結果、不做 SI 的波次，與 Mplus 版
si_model_ui <- function(rl) {
  avoid <- kitsui_simple_growth_avoid(rl)
  m <- kitsui_simple_si_mplus(rl, avoid)
  free <- kitsui_si_free_rows(rl, avoid)
  alt <- sum(!is.na(rl$error_var)) >= 3
  shiny::tagList(
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：si.R 是只留截距的自我迴歸潛在軌跡模式（ALT; Bollen & Curran, 2004），模式的說明寫在 si.R 的註解。
      if (alt) "si.R \u662f\u53ea\u7559\u622a\u8ddd\u7684\u81ea\u6211\u8ff4\u6b78\u6f5b\u5728\u8ecc\u8de1\u6a21\u5f0f\uff08ALT; Bollen & Curran, 2004\uff09\uff0c\u6a21\u5f0f\u7684\u8aaa\u660e\u5beb\u5728 si.R \u7684\u8a3b\u89e3\u3002" else
        # 原文：si.R 是潛在自我迴歸模式：每一波一個潛在變項 f，前一波預測後一波。
        "si.R \u662f\u6f5b\u5728\u81ea\u6211\u8ff4\u6b78\u6a21\u5f0f\uff1a\u6bcf\u4e00\u6ce2\u4e00\u500b\u6f5b\u5728\u8b8a\u9805 f\uff0c\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\u3002",
      # 原文：跑完看 summary() 裡 Regressions 的 Std.all，可以和不校正的 fit_raw 比（ALT 扣掉了 trait，r 不一定比較大）。
      if (alt) "\u8dd1\u5b8c\u770b summary() \u88e1 Regressions \u7684 Std.all\uff0c\u53ef\u4ee5\u548c\u4e0d\u6821\u6b63\u7684 fit_raw \u6bd4\uff08ALT \u6263\u6389\u4e86 trait\uff0cr \u4e0d\u4e00\u5b9a\u6bd4\u8f03\u5927\uff09\u3002" else
        # 原文：跑完看 summary() 裡 Regressions 的 Std.all，和不校正的 fit_raw 比，校正後通常比較大。
        "\u8dd1\u5b8c\u770b summary() \u88e1 Regressions \u7684 Std.all\uff0c\u548c\u4e0d\u6821\u6b63\u7684 fit_raw \u6bd4\uff0c\u6821\u6b63\u5f8c\u901a\u5e38\u6bd4\u8f03\u5927\u3002",
      # 原文：、 |  不做 SI，原因見 si.R；方法段落已寫進去。
      if (nrow(free) > 0) paste0(paste(free$wave, collapse = "\u3001"), " \u4e0d\u505a SI\uff0c\u539f\u56e0\u898b si.R\uff1b\u65b9\u6cd5\u6bb5\u843d\u5df2\u5beb\u9032\u53bb\u3002") else
        # 原文：有負的變異數或沒有收斂時，先排除不建議放進縱貫模式的波次再跑。
        if (!alt) "\u6709\u8ca0\u7684\u8b8a\u7570\u6578\u6216\u6c92\u6709\u6536\u6582\u6642\uff0c\u5148\u6392\u9664\u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u7684\u6ce2\u6b21\u518d\u8dd1\u3002")),
    if (!is.null(m)) mplus_detail_ui(m, same = "si.R", label = "si_mplus.R", brief = TRUE)
  )
}

# SI 用哪個語法檔：照要做的分析選（growth.R 或 si.R）
si_choice_ui <- function() {
  shiny::tags$table(class = "table table-sm kit-table", shiny::tags$tbody(purrr::map(list(
    # 原文：只看各波的平均或平均成長；用 | 、 | 預測其他變項 | （簡易模式），不用
    c("\u53ea\u770b\u5404\u6ce2\u7684\u5e73\u5747\u6216\u5e73\u5747\u6210\u9577\uff1b\u7528 i\u3001s \u9810\u6e2c\u5176\u4ed6\u8b8a\u9805", "growth.R\uff08\u7c21\u6613\u6a21\u5f0f\uff09\uff0c\u4e0d\u7528 SI"),
    # 原文：用前一波的能力值預測後一波（只留截距的 ALT），或用能力值預測其他變項
    c("\u7528\u524d\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff08\u53ea\u7559\u622a\u8ddd\u7684 ALT\uff09\uff0c\u6216\u7528\u80fd\u529b\u503c\u9810\u6e2c\u5176\u4ed6\u8b8a\u9805", "si.R\uff08Mplus \u7248\u662f si_mplus.R\uff09")
  ), \(r) shiny::tags$tr(shiny::tags$td(r[1]), shiny::tags$td(r[2])))))
}

# 下載的測驗資訊：小數四捨五入到第四位（畫面上的 floor、ceiling 是百分比，這裡是比例）
testinfo_csv <- function(rl) {
  dplyr::mutate(rl, dplyr::across(dplyr::where(is.double), \(x) round(x, 4)))
}
