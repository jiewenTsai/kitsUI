# 測驗資訊：題數、人數、地板、天花板、各類信度，和單指標信度校正（SI）的語法。兩種資料來源：
# 1 簡易模式算好的結果（mod_simple_server() 傳回的 full；計算在 pipeline_simple.R）；
# 2 上傳的分數檔：每人一列、每個構面每一波有 WLE 與 SE（計算在 pipeline_scorefile.R），
#   信度由使用者填（沒填的用分離信度），每個構面一個潛在成長模式（lavaan、Mplus）。

#' @noRd
mod_testinfo_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    kitDesign::kit_tab_guide(
      # 原文：看這份測驗在每一波測得準不準：題數、人數、0 分與滿分的比例（地板、天花板）、
      goal = paste0("\u770b\u9019\u4efd\u6e2c\u9a57\u5728\u6bcf\u4e00\u6ce2\u6e2c\u5f97\u6e96\u4e0d\u6e96\uff1a\u984c\u6578\u3001\u4eba\u6578\u30010 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\uff08\u5730\u677f\u3001\u5929\u82b1\u677f\uff09\u3001",
                    # 原文：各類信度，以及把能力值放進結構方程模式時的單指標信度校正（SI）語法。
                    "\u5404\u985e\u4fe1\u5ea6\uff0c\u4ee5\u53ca\u628a\u80fd\u529b\u503c\u653e\u9032\u7d50\u69cb\u65b9\u7a0b\u6a21\u5f0f\u6642\u7684\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u8a9e\u6cd5\u3002",
                    # 原文：只有分數檔（每個構面每一波的 WLE 與 SE）時，也可以在這裡算 SI 的校正值，
                    "\u53ea\u6709\u5206\u6578\u6a94\uff08\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u7684 WLE \u8207 SE\uff09\u6642\uff0c\u4e5f\u53ef\u4ee5\u5728\u9019\u88e1\u7b97 SI \u7684\u6821\u6b63\u503c\uff0c",
                    # 原文：並產生潛在成長模式的 lavaan 與 Mplus 語法。
                    "\u4e26\u7522\u751f\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u7684 lavaan \u8207 Mplus \u8a9e\u6cd5\u3002"),
      steps = c(
        # 原文：選資料來源：簡易模式的結果（先在「簡易模式」按「開始計算」），或上傳分數檔。
        "\u9078\u8cc7\u6599\u4f86\u6e90\uff1a\u7c21\u6613\u6a21\u5f0f\u7684\u7d50\u679c\uff08\u5148\u5728\u300c\u7c21\u6613\u6a21\u5f0f\u300d\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\uff09\uff0c\u6216\u4e0a\u50b3\u5206\u6578\u6a94\u3002",
        # 原文：分數檔：欄名是「構面_波次_wle」「構面_波次_se」（例如 lan_t1_wle、lan_t1_se）；填每一波的信度與時間。
        "\u5206\u6578\u6a94\uff1a\u6b04\u540d\u662f\u300c\u69cb\u9762_\u6ce2\u6b21_wle\u300d\u300c\u69cb\u9762_\u6ce2\u6b21_se\u300d\uff08\u4f8b\u5982 lan_t1_wle\u3001lan_t1_se\uff09\uff1b\u586b\u6bcf\u4e00\u6ce2\u7684\u4fe1\u5ea6\u8207\u6642\u9593\u3002",
        # 原文：看每一列的測驗資訊；有橘色的提醒先看。
        "\u770b\u6bcf\u4e00\u5217\u7684\u6e2c\u9a57\u8cc7\u8a0a\uff1b\u6709\u6a58\u8272\u7684\u63d0\u9192\u5148\u770b\u3002",
        # 原文：複製或下載 SI 的語法。
        "\u8907\u88fd\u6216\u4e0b\u8f09 SI \u7684\u8a9e\u6cd5\u3002"
      ),
      # 原文：測驗資訊表（CSV）、SI 的 lavaan 語法（分數檔另有 Mplus 語法）與方法段落範本。
      output = "\u6e2c\u9a57\u8cc7\u8a0a\u8868\uff08CSV\uff09\u3001SI \u7684 lavaan \u8a9e\u6cd5\uff08\u5206\u6578\u6a94\u53e6\u6709 Mplus \u8a9e\u6cd5\uff09\u8207\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\u3002"
    ),
    # 原文：資料來源
    shiny::radioButtons(ns("source"), "\u8cc7\u6599\u4f86\u6e90",
                        # 原文：簡易模式的結果
                        c("\u7c21\u6613\u6a21\u5f0f\u7684\u7d50\u679c" = "simple",
                          # 原文：上傳分數檔（每人一列：構面_波次_wle、構面_波次_se）
                          "\u4e0a\u50b3\u5206\u6578\u6a94\uff08\u6bcf\u4eba\u4e00\u5217\uff1a\u69cb\u9762_\u6ce2\u6b21_wle\u3001\u69cb\u9762_\u6ce2\u6b21_se\uff09" = "file")),
    shiny::conditionalPanel(
      sprintf("input['%s'] == 'file'", ns("source")),
      # 原文：分數檔（CSV 或 SAV）
      shiny::fileInput(ns("file"), "\u5206\u6578\u6a94\uff08CSV \u6216 SAV\uff09", accept = c(".csv", ".sav", ".zsav"),
                       # 原文：選擇檔案… | 還沒有選檔案
                       buttonLabel = "\u9078\u64c7\u6a94\u6848\u2026", placeholder = "\u9084\u6c92\u6709\u9078\u6a94\u6848"),
      shiny::uiOutput(ns("file_inputs"))
    ),
    shiny::uiOutput(ns("body"))
  )
}

#' @param simple 簡易模式的結果（reactive；還沒算時是 NULL）
#' @noRd
mod_testinfo_server <- function(id, simple) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    use_file <- shiny::reactive(identical(input$source, "file"))

    # 分數檔：讀檔、配對欄位
    sf_raw <- shiny::reactive({
      f <- input$file
      if (is.null(f)) return(NULL)
      r <- tryCatch(read_data_file(f$datapath, f$name),
                    # 原文：讀取分數檔
                    error = \(e) list(error = kit_error_text(e, "\u8b80\u53d6\u5206\u6578\u6a94")))
      if (!is.null(r$error)) return(r)
      df <- r$data
      names(df) <- enc2utf8(names(df))
      c(list(data = df, name = f$name), kitsui_scorefile_map(df))
    })
    # 每個構面每一波一格信度、每一波一格時間（換檔案時重畫）
    output$file_inputs <- shiny::renderUI({
      r <- sf_raw()
      if (is.null(r)) return(NULL)
      if (!is.null(r$error)) return(kitDesign::kit_status_ui(kitDesign::kit_status("error", r$error)))
      if (length(r$problems) > 0) {
        # 原文：分數檔的欄位有問題。
        return(kitDesign::kit_status_ui(kitDesign::kit_status("error", "\u5206\u6578\u6a94\u7684\u6b04\u4f4d\u6709\u554f\u984c\u3002",
                                                              warnings = r$problems)))
      }
      scorefile_inputs_ui(ns, r)
    })
    sf_info <- shiny::reactive({
      r <- sf_raw()
      shiny::req(r, is.null(r$error), length(r$problems) == 0)
      rel <- purrr::map_dbl(seq_len(nrow(r$map)), \(k) as.numeric(input[[paste0("rel_", k)]] %||% NA))
      times <- purrr::map_dbl(seq_along(r$waves), \(j) as.numeric(input[[paste0("time_", j)]] %||% (j - 1)))
      times[is.na(times)] <- (seq_along(times) - 1)[is.na(times)]
      list(info = kitsui_scorefile_info(r$data, r$map, rel), map = r$map, times = times,
           data = r$data, name = r$name, id = r$id)
    })

    output$body <- shiny::renderUI({
      if (use_file()) {
        r <- sf_raw()
        if (is.null(r) || !is.null(r$error) || length(r$problems) > 0) return(NULL)
        return(scorefile_body_ui(ns, sf_info()))
      }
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
    output$sf_table <- kit_table(sf_info()$info, digits = 3)
    output$dl_sf_ui <- shiny::renderUI(download_button_ui(
      # 原文：下載校正值與語法（zip）
      session, "dl_sf", "\u4e0b\u8f09\u6821\u6b63\u503c\u8207\u8a9e\u6cd5\uff08zip\uff09", "score_file_si", "zip",
      \(file) scorefile_write_zip(sf_info(), file),
      class = kitDesign::kit_btn_class("primary")
    ))
  })
}

# 分數檔：每個構面一列、每一波一欄的信度輸入格，和每一波的時間
scorefile_inputs_ui <- function(ns, r) {
  map <- r$map
  cell <- \(k) shiny::numericInput(ns(paste0("rel_", k)), NULL, value = NA, min = 0, max = 1,
                                   step = 0.01, width = "6rem")
  rows <- purrr::map(r$domains, \(d) shiny::tags$tr(
    shiny::tags$th(d),
    purrr::map(r$waves, \(w) {
      k <- which(map$domain == d & map$wave == w)
      # 原文：—
      shiny::tags$td(if (length(k) == 1) cell(k) else "\u2014")
    })
  ))
  times <- shiny::tags$tr(
    # 原文：時間
    shiny::tags$th("\u6642\u9593"),
    purrr::map(seq_along(r$waves), \(j) shiny::tags$td(
      shiny::numericInput(ns(paste0("time_", j)), NULL, value = j - 1, step = 1, width = "6rem")
    ))
  )
  shiny::tagList(
    kitDesign::kit_status_ui(kitDesign::kit_status("success", sprintf(
      # 原文：讀進 %s 人；%d 個構面（%s），%d 個波次（%s）；id 欄是 %s。
      "\u8b80\u9032 %s \u4eba\uff1b%d \u500b\u69cb\u9762\uff08%s\uff09\uff0c%d \u500b\u6ce2\u6b21\uff08%s\uff09\uff1bid \u6b04\u662f %s\u3002",
      # 原文：、
      kitDesign::kit_num(nrow(r$data)), length(r$domains), paste(r$domains, collapse = "\u3001"),
      # 原文：、
      length(r$waves), paste(r$waves, collapse = "\u3001"), r$id))),
    # 原文：每一波的信度
    shiny::tags$p(shiny::tags$strong("\u6bcf\u4e00\u6ce2\u7684\u4fe1\u5ea6"), class = "mb-1"),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：只有 WLE 與 SE 時算不出 Bechger 信度（要用題目參數和逐題作答估的能力分布），
      "\u53ea\u6709 WLE \u8207 SE \u6642\u7b97\u4e0d\u51fa Bechger \u4fe1\u5ea6\uff08\u8981\u7528\u984c\u76ee\u53c3\u6578\u548c\u9010\u984c\u4f5c\u7b54\u4f30\u7684\u80fd\u529b\u5206\u5e03\uff09\uff0c",
      # 原文：請填 kitsUI「測驗資訊」或 KIT 官方的 Bechger 信度（0 到 1）。空著的格子用分離信度：
      "\u8acb\u586b kitsUI\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u6216 KIT \u5b98\u65b9\u7684 Bechger \u4fe1\u5ea6\uff080 \u5230 1\uff09\u3002\u7a7a\u8457\u7684\u683c\u5b50\u7528\u5206\u96e2\u4fe1\u5ea6\uff1a",
      # 原文：滿分或 0 分多時它偏低很多，校正會過頭。
      "\u6eff\u5206\u6216 0 \u5206\u591a\u6642\u5b83\u504f\u4f4e\u5f88\u591a\uff0c\u6821\u6b63\u6703\u904e\u982d\u3002")),
    shiny::tags$div(class = "kit-table-scroll", shiny::tags$table(
      class = "table table-sm w-auto",
      # 原文：構面
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th("\u69cb\u9762"), purrr::map(r$waves, shiny::tags$th))),
      shiny::tags$tbody(rows, times)
    )),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：時間是潛在成長模式的時間係數：預設 0、1、2…（截距是第一波）；
      "\u6642\u9593\u662f\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u7684\u6642\u9593\u4fc2\u6578\uff1a\u9810\u8a2d 0\u30011\u30012\u2026\uff08\u622a\u8ddd\u662f\u7b2c\u4e00\u6ce2\uff09\uff1b",
      # 原文：波次間隔不等時填實際的時間，例如月齡 36、48、60，或從第一波算起的年數 0、1、3。
      "\u6ce2\u6b21\u9593\u9694\u4e0d\u7b49\u6642\u586b\u5be6\u969b\u7684\u6642\u9593\uff0c\u4f8b\u5982\u6708\u9f61 36\u300148\u300160\uff0c\u6216\u5f9e\u7b2c\u4e00\u6ce2\u7b97\u8d77\u7684\u5e74\u6578 0\u30011\u30013\u3002"))
  )
}

# 分數檔的結果：提醒、表、lavaan 與 Mplus 語法、下載
scorefile_body_ui <- function(ns, s) {
  info <- s$info
  sep <- info$source == "separation"
  syntax <- kitsui_scorefile_mplus(info, s$map, s$times)
  n_waves <- table(factor(s$map$domain, unique(s$map$domain)))
  few <- names(n_waves)[n_waves < 3]
  shiny::tagList(
    # 原文：測驗資訊（分數檔）
    shiny::h4("\u6e2c\u9a57\u8cc7\u8a0a\uff08\u5206\u6578\u6a94\uff09"),
    if (any(sep)) kitDesign::kit_callout(
      # 原文：用分離信度的格子：
      shiny::tags$strong("\u7528\u5206\u96e2\u4fe1\u5ea6\u7684\u683c\u5b50\uff1a"),
      # 原文：、 | 。
      paste(sprintf("%s %s", info$domain[sep], info$wave[sep]), collapse = "\u3001"), "\u3002",
      # 原文：分離信度在滿分或 0 分多時偏低很多，誤差變異數會被高估，成長模式裡每一波的殘差變異數可能變成負的。
      "\u5206\u96e2\u4fe1\u5ea6\u5728\u6eff\u5206\u6216 0 \u5206\u591a\u6642\u504f\u4f4e\u5f88\u591a\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u6703\u88ab\u9ad8\u4f30\uff0c\u6210\u9577\u6a21\u5f0f\u88e1\u6bcf\u4e00\u6ce2\u7684\u6b98\u5dee\u8b8a\u7570\u6578\u53ef\u80fd\u8b8a\u6210\u8ca0\u7684\u3002",
      # 原文：有 Bechger 信度時請填在上面的表。
      "\u6709 Bechger \u4fe1\u5ea6\u6642\u8acb\u586b\u5728\u4e0a\u9762\u7684\u8868\u3002",
      warn = TRUE
    ),
    shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("sf_table"))),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：每個構面每一波一列。n 是有分數的人數，var_wle 是 WLE 的變異數，mean_se2 是 SE 平方的平均，
      "\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u4e00\u5217\u3002n \u662f\u6709\u5206\u6578\u7684\u4eba\u6578\uff0cvar_wle \u662f WLE \u7684\u8b8a\u7570\u6578\uff0cmean_se2 \u662f SE \u5e73\u65b9\u7684\u5e73\u5747\uff0c",
      # 原文：separation 是分離信度（1 − mean_se2 ÷ var_wle）。reliability 是這裡用的信度，
      "separation \u662f\u5206\u96e2\u4fe1\u5ea6\uff081 \u2212 mean_se2 \u00f7 var_wle\uff09\u3002reliability \u662f\u9019\u88e1\u7528\u7684\u4fe1\u5ea6\uff0c",
      # 原文：source 寫它是你填的（input）還是分離信度（separation）。
      "source \u5beb\u5b83\u662f\u4f60\u586b\u7684\uff08input\uff09\u9084\u662f\u5206\u96e2\u4fe1\u5ea6\uff08separation\uff09\u3002",
      # 原文：error_var = (1 − reliability) × var_wle，是 SI 固定的誤差變異數。
      "error_var = (1 \u2212 reliability) \u00d7 var_wle\uff0c\u662f SI \u56fa\u5b9a\u7684\u8aa4\u5dee\u8b8a\u7570\u6578\u3002")),
    shiny::tags$div(class = "kit-downloads", ui_download(ns("dl_sf"))),
    shiny::tags$small(class = "kit-hint d-block", paste0(
      # 原文：zip 裡有這張表（test_info.csv）、lavaan 語法（lgm_si.R）、每個構面一個 Mplus 輸入檔（lgm_<構面>.inp）、
      "zip \u88e1\u6709\u9019\u5f35\u8868\uff08test_info.csv\uff09\u3001lavaan \u8a9e\u6cd5\uff08lgm_si.R\uff09\u3001\u6bcf\u500b\u69cb\u9762\u4e00\u500b Mplus \u8f38\u5165\u6a94\uff08lgm_<\u69cb\u9762>.inp\uff09\u3001",
      # 原文：Mplus 的資料檔（scores_mplus.dat，沒有欄名，遺漏是 -999）與列號對照（id_map.csv）。
      "Mplus \u7684\u8cc7\u6599\u6a94\uff08scores_mplus.dat\uff0c\u6c92\u6709\u6b04\u540d\uff0c\u907a\u6f0f\u662f -999\uff09\u8207\u5217\u865f\u5c0d\u7167\uff08id_map.csv\uff09\u3002")),
    # 原文：潛在成長模式：每一波單指標信度校正
    shiny::h4("\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff1a\u6bcf\u4e00\u6ce2\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63"),
    if (length(few) > 0) shiny::tags$p(class = "kit-hint", sprintf(
      # 原文：%s 少於 3 波，線性成長模式至少要 3 波，所以沒有它的模式（校正值仍在上表）。
      "%s \u5c11\u65bc 3 \u6ce2\uff0c\u7dda\u6027\u6210\u9577\u6a21\u5f0f\u81f3\u5c11\u8981 3 \u6ce2\uff0c\u6240\u4ee5\u6c92\u6709\u5b83\u7684\u6a21\u5f0f\uff08\u6821\u6b63\u503c\u4ecd\u5728\u4e0a\u8868\uff09\u3002",
      # 原文：、
      paste(few, collapse = "\u3001"))),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：每個構面一個模式：每一波的 WLE 是潛在變項 f 的唯一指標（負荷 1，誤差變異數固定為 error_var），
      "\u6bcf\u500b\u69cb\u9762\u4e00\u500b\u6a21\u5f0f\uff1a\u6bcf\u4e00\u6ce2\u7684 WLE \u662f\u6f5b\u5728\u8b8a\u9805 f \u7684\u552f\u4e00\u6307\u6a19\uff08\u8ca0\u8377 1\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba error_var\uff09\uff0c",
      # 原文：i 是時間為 0 時的平均，s 是時間每增加 1 的平均成長。f 的殘差變異數是扣掉測量誤差後，
      "i \u662f\u6642\u9593\u70ba 0 \u6642\u7684\u5e73\u5747\uff0cs \u662f\u6642\u9593\u6bcf\u589e\u52a0 1 \u7684\u5e73\u5747\u6210\u9577\u3002f \u7684\u6b98\u5dee\u8b8a\u7570\u6578\u662f\u6263\u6389\u6e2c\u91cf\u8aa4\u5dee\u5f8c\uff0c",
      # 原文：那一波偏離成長線的部分。
      "\u90a3\u4e00\u6ce2\u504f\u96e2\u6210\u9577\u7dda\u7684\u90e8\u5206\u3002")),
    kitDesign::kit_code(kitsui_scorefile_lavaan(s$info, s$map, s$times, s$name %||% "scores.csv"),
                        label = "lgm_si.R"),
    kitDesign::kit_detail(
      # 原文：Mplus 語法
      "Mplus \u8a9e\u6cd5",
      shiny::tags$p(class = "kit-hint", paste0(
        # 原文：Mplus 的欄名最多 8 個字，所以資料檔 scores_mplus.dat 用 D1T1（第 1 個構面第 1 波）這樣的短名，
        "Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff0c\u6240\u4ee5\u8cc7\u6599\u6a94 scores_mplus.dat \u7528 D1T1\uff08\u7b2c 1 \u500b\u69cb\u9762\u7b2c 1 \u6ce2\uff09\u9019\u6a23\u7684\u77ed\u540d\uff0c",
        # 原文：對照寫在每個檔案的 ! 註解裡；ROW 是列號，對到原始 id 見 id_map.csv。
        "\u5c0d\u7167\u5beb\u5728\u6bcf\u500b\u6a94\u6848\u7684 ! \u8a3b\u89e3\u88e1\uff1bROW \u662f\u5217\u865f\uff0c\u5c0d\u5230\u539f\u59cb id \u898b id_map.csv\u3002")),
      purrr::imap(syntax, \(txt, f) kitDesign::kit_code(txt, label = f))
    ),
    # 原文：方法段落範本
    kitDesign::kit_detail("\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c", simple_method_ui(kitsui_scorefile_method(info, s$times)))
  )
}

# 分數檔的 zip：表、lavaan、Mplus（輸入檔與資料檔）、列號對照
scorefile_write_zip <- function(s, file) {
  dir <- tempfile("scorefile_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  readr::write_excel_csv(s$info, file.path(dir, "test_info.csv"))
  writeLines(kitsui_scorefile_lavaan(s$info, s$map, s$times, s$name %||% "scores.csv"),
             file.path(dir, "lgm_si.R"), useBytes = TRUE)
  syntax <- kitsui_scorefile_mplus(s$info, s$map, s$times)
  purrr::iwalk(syntax, \(txt, f) writeLines(txt, file.path(dir, f)))
  utils::write.table(kitsui_scorefile_mplus_data(s$data, s$map), file.path(dir, "scores_mplus.dat"),
                     row.names = FALSE, col.names = FALSE, na = "-999", sep = " ")
  ids <- if (!is.na(s$id) && s$id %in% names(s$data)) s$data[[s$id]] else seq_len(nrow(s$data))
  readr::write_excel_csv(data.frame(ROW = seq_len(nrow(s$data)), id = ids), file.path(dir, "id_map.csv"))
  zip::zip(file, list.files(dir), root = dir)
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
      # 原文：超過 15% 時有橘色提醒。bechger 是 Bechger 信度（WLE 的重測信度），論文裡報這個（方法描述已經寫好）。
      "\u8d85\u904e 15% \u6642\u6709\u6a58\u8272\u63d0\u9192\u3002bechger \u662f Bechger \u4fe1\u5ea6\uff08WLE \u7684\u91cd\u6e2c\u4fe1\u5ea6\uff09\uff0c\u8ad6\u6587\u88e1\u5831\u9019\u500b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\u3002",
      # 原文：alpha、omega、separation（分離信度）當參考：α、ω 用原始分數、只用每一題都有作答的人，
      "alpha\u3001omega\u3001separation\uff08\u5206\u96e2\u4fe1\u5ea6\uff09\u7576\u53c3\u8003\uff1a\u03b1\u3001\u03c9 \u7528\u539f\u59cb\u5206\u6578\u3001\u53ea\u7528\u6bcf\u4e00\u984c\u90fd\u6709\u4f5c\u7b54\u7684\u4eba\uff0c",
      # 原文：Bechger 信度看的是能力值本身，定義不同，數字不必相同。
      "Bechger \u4fe1\u5ea6\u770b\u7684\u662f\u80fd\u529b\u503c\u672c\u8eab\uff0c\u5b9a\u7fa9\u4e0d\u540c\uff0c\u6578\u5b57\u4e0d\u5fc5\u76f8\u540c\u3002",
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
        # 原文：Bechger 信度：真分數 \\(T = E[\\hat{\\theta} \\mid \\theta]\\)（重測無限多次的 WLE 平均）
        shiny::tags$p("Bechger \u4fe1\u5ea6\uff1a\u771f\u5206\u6578 \\(T = E[\\hat{\\theta} \\mid \\theta]\\)\uff08\u91cd\u6e2c\u7121\u9650\u591a\u6b21\u7684 WLE \u5e73\u5747\uff09",
                      # 原文：的變異占 WLE 變異的比例，在這一波估計的能力分布 \\(N(\\mu, \\sigma^2)\\) 上精確算。
                      "\u7684\u8b8a\u7570\u5360 WLE \u8b8a\u7570\u7684\u6bd4\u4f8b\uff0c\u5728\u9019\u4e00\u6ce2\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03 \\(N(\\mu, \\sigma^2)\\) \u4e0a\u7cbe\u78ba\u7b97\u3002"),
        shiny::tags$div("$$\\rho_B = \\frac{\\mathrm{Var}(E[\\hat{\\theta} \\mid \\theta])}{\\mathrm{Var}(E[\\hat{\\theta} \\mid \\theta]) + E[\\mathrm{Var}(\\hat{\\theta} \\mid \\theta)]}$$"),
        # 原文：SI 的誤差變異數：
        shiny::tags$p("SI \u7684\u8aa4\u5dee\u8b8a\u7570\u6578\uff1a"),
        shiny::tags$div("$$\\mathrm{Var}(e) = (1 - \\rho_B)\\,\\mathrm{Var}(\\hat{\\theta}^{WLE})$$")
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
      # 原文：Bechger 信度低於 .5 的波次，校正後的結果不可靠（例如標準化係數大於 1）。
      "Bechger \u4fe1\u5ea6\u4f4e\u65bc .5 \u7684\u6ce2\u6b21\uff0c\u6821\u6b63\u5f8c\u7684\u7d50\u679c\u4e0d\u53ef\u9760\uff08\u4f8b\u5982\u6a19\u6e96\u5316\u4fc2\u6578\u5927\u65bc 1\uff09\u3002"
    )),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：語法讀簡易模式下載的 scores.csv（每人一列），
      "\u8a9e\u6cd5\u8b80\u7c21\u6613\u6a21\u5f0f\u4e0b\u8f09\u7684 scores.csv\uff08\u6bcf\u4eba\u4e00\u5217\uff09\uff0c",
      # 原文：。
      testinfo_wave_map(rl), "\u3002"
    )),
    if (si_ok) kitDesign::kit_code(kitsui_simple_si_code(rl, res$prep$has_wave), label = "si.R") else
      # 原文：這一次的 Bechger 信度算不出來，所以沒有 SI 的語法。
      shiny::tags$p(class = "kit-hint", "\u9019\u4e00\u6b21\u7684 Bechger \u4fe1\u5ea6\u7b97\u4e0d\u51fa\u4f86\uff0c\u6240\u4ee5\u6c92\u6709 SI \u7684\u8a9e\u6cd5\u3002"),
    # 原文：SI 的方法段落範本（用了 si.R 才貼）
    kitDesign::kit_detail("SI \u7684\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\uff08\u7528\u4e86 si.R \u624d\u8cbc\uff09", simple_method_ui(kitsui_simple_si_method()))
  )
}

# 提醒：地板或天花板超過 15%、Bechger 信度低於 .5 的波次
testinfo_warning_ui <- function(rl) {
  issues <- kitsui_testinfo_issues(rl)
  shiny::tagList(
    if (length(issues$extreme) > 0) kitDesign::kit_callout(
      # 原文：地板或天花板超過 15%： | 、 | 。
      shiny::tags$strong("\u5730\u677f\u6216\u5929\u82b1\u677f\u8d85\u904e 15%\uff1a"), paste(issues$extreme, collapse = "\u3001"), "\u3002",
      # 原文：題目對這些波次太容易（或太難），能力值在那一端被壓扁（再高的能力也只能拿到滿分那一個能力值）。
      "\u984c\u76ee\u5c0d\u9019\u4e9b\u6ce2\u6b21\u592a\u5bb9\u6613\uff08\u6216\u592a\u96e3\uff09\uff0c\u80fd\u529b\u503c\u5728\u90a3\u4e00\u7aef\u88ab\u58d3\u6241\uff08\u518d\u9ad8\u7684\u80fd\u529b\u4e5f\u53ea\u80fd\u62ff\u5230\u6eff\u5206\u90a3\u4e00\u500b\u80fd\u529b\u503c\uff09\u3002",
      # 原文：信度處理的是誤差，修不了壓扁：論文裡照樣報這些波次的信度並寫出滿分或 0 分的比例（方法描述已經寫好），
      "\u4fe1\u5ea6\u8655\u7406\u7684\u662f\u8aa4\u5dee\uff0c\u4fee\u4e0d\u4e86\u58d3\u6241\uff1a\u8ad6\u6587\u88e1\u7167\u6a23\u5831\u9019\u4e9b\u6ce2\u6b21\u7684\u4fe1\u5ea6\u4e26\u5beb\u51fa\u6eff\u5206\u6216 0 \u5206\u7684\u6bd4\u4f8b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\uff0c",
      # 原文：用這些波次做成長或預測時要小心。
      "\u7528\u9019\u4e9b\u6ce2\u6b21\u505a\u6210\u9577\u6216\u9810\u6e2c\u6642\u8981\u5c0f\u5fc3\u3002",
      warn = TRUE
    ),
    if (length(issues$low) > 0) kitDesign::kit_callout(
      # 原文：Bechger 信度低於 .5： | 、 | 。
      shiny::tags$strong("Bechger \u4fe1\u5ea6\u4f4e\u65bc .5\uff1a"), paste(issues$low, collapse = "\u3001"), "\u3002",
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
    dplyr::select("wave", "n_items", "n", "floor", "ceiling", "alpha", "omega", "separation", "bechger",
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
