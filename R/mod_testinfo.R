# 測驗資訊：題數、人數、地板、天花板、各類信度，和單指標信度校正（SI）的語法。兩種資料來源：
# 1 簡易模式算好的結果（mod_simple_server() 傳回的 full；計算在 pipeline_simple.R）；
# 2 上傳的分數檔：每人一列、每個構面每一波一個能力值（可以有 SE；計算在 pipeline_scorefile.R）。
#   哪一欄是哪個構面哪一波由使用者選（先猜好），信度由使用者填（沒填的格子沒有誤差變異數），
#   每個構面一個潛在成長模式（lavaan、MplusAutomation；不做信度校正）。

#' @noRd
mod_testinfo_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    kitDesign::kit_tab_guide(
      # 原文：看這份測驗在每一波測得準不準：題數、人數、0 分與滿分的比例（地板、天花板）、
      goal = paste0("\u770b\u9019\u4efd\u6e2c\u9a57\u5728\u6bcf\u4e00\u6ce2\u6e2c\u5f97\u6e96\u4e0d\u6e96\uff1a\u984c\u6578\u3001\u4eba\u6578\u30010 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\uff08\u5730\u677f\u3001\u5929\u82b1\u677f\uff09\u3001",
                    # 原文：各類信度、結構效度（單向度），以及把能力值放進結構方程模式時的單指標信度校正（SI）語法。
                    "\u5404\u985e\u4fe1\u5ea6\u3001\u7d50\u69cb\u6548\u5ea6\uff08\u55ae\u5411\u5ea6\uff09\uff0c\u4ee5\u53ca\u628a\u80fd\u529b\u503c\u653e\u9032\u7d50\u69cb\u65b9\u7a0b\u6a21\u5f0f\u6642\u7684\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u8a9e\u6cd5\u3002",
                    # 原文：只有分數檔（每個構面每一波一個能力值，例如 WLE 或 EAP）時，也可以在這裡算誤差變異數，
                    "\u53ea\u6709\u5206\u6578\u6a94\uff08\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u4e00\u500b\u80fd\u529b\u503c\uff0c\u4f8b\u5982 WLE \u6216 EAP\uff09\u6642\uff0c\u4e5f\u53ef\u4ee5\u5728\u9019\u88e1\u7b97\u8aa4\u5dee\u8b8a\u7570\u6578\uff0c",
                    # 原文：並產生潛在成長模式的 lavaan 與 Mplus（MplusAutomation）語法。
                    "\u4e26\u7522\u751f\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u7684 lavaan \u8207 Mplus\uff08MplusAutomation\uff09\u8a9e\u6cd5\u3002"),
      steps = c(
        # 原文：選資料來源：簡易模式的結果（先在「簡易模式」按「開始計算」），或上傳分數檔。
        "\u9078\u8cc7\u6599\u4f86\u6e90\uff1a\u7c21\u6613\u6a21\u5f0f\u7684\u7d50\u679c\uff08\u5148\u5728\u300c\u7c21\u6613\u6a21\u5f0f\u300d\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\uff09\uff0c\u6216\u4e0a\u50b3\u5206\u6578\u6a94\u3002",
        # 原文：分數檔：選 id 欄、遺漏值代碼，每一列選構面、波次、分數欄（和 SE 欄）；再填每一波的信度與時間。
        "\u5206\u6578\u6a94\uff1a\u9078 id \u6b04\u3001\u907a\u6f0f\u503c\u4ee3\u78bc\uff0c\u6bcf\u4e00\u5217\u9078\u69cb\u9762\u3001\u6ce2\u6b21\u3001\u5206\u6578\u6b04\uff08\u548c SE \u6b04\uff09\uff1b\u518d\u586b\u6bcf\u4e00\u6ce2\u7684\u4fe1\u5ea6\u8207\u6642\u9593\u3002",
        # 原文：看每一列的測驗資訊；有黃色的提醒先看。
        "\u770b\u6bcf\u4e00\u5217\u7684\u6e2c\u9a57\u8cc7\u8a0a\uff1b\u6709\u9ec3\u8272\u7684\u63d0\u9192\u5148\u770b\u3002",
        # 原文：複製或下載語法。
        "\u8907\u88fd\u6216\u4e0b\u8f09\u8a9e\u6cd5\u3002"
      ),
      # 原文：測驗資訊表（CSV）、SI 的 lavaan 語法（分數檔是潛在成長模式的 lavaan 與 Mplus 語法）與方法段落範本。
      output = "\u6e2c\u9a57\u8cc7\u8a0a\u8868\uff08CSV\uff09\u3001SI \u7684 lavaan \u8a9e\u6cd5\uff08\u5206\u6578\u6a94\u662f\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u7684 lavaan \u8207 Mplus \u8a9e\u6cd5\uff09\u8207\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\u3002"
    ),
    # 原文：資料來源
    shiny::radioButtons(ns("source"), "\u8cc7\u6599\u4f86\u6e90",
                        # 原文：簡易模式的結果
                        c("\u7c21\u6613\u6a21\u5f0f\u7684\u7d50\u679c" = "simple",
                          # 原文：上傳分數檔（每人一列，每個構面每一波一個能力值）
                          "\u4e0a\u50b3\u5206\u6578\u6a94\uff08\u6bcf\u4eba\u4e00\u5217\uff0c\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u4e00\u500b\u80fd\u529b\u503c\uff09" = "file")),
    shiny::conditionalPanel(
      sprintf("input['%s'] == 'file'", ns("source")),
      # 原文：分數檔（CSV 或 SAV）
      shiny::fileInput(ns("file"), "\u5206\u6578\u6a94\uff08CSV \u6216 SAV\uff09", accept = c(".csv", ".sav", ".zsav"),
                       # 原文：選擇檔案… | 還沒有選檔案
                       buttonLabel = "\u9078\u64c7\u6a94\u6848\u2026", placeholder = "\u9084\u6c92\u6709\u9078\u6a94\u6848"),
      shiny::uiOutput(ns("file_inputs")),
      shiny::uiOutput(ns("rel_inputs"))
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

    # 分數檔：讀檔，先猜欄位（換檔案時，對應表的列數回到猜的列數）
    sf_raw <- shiny::reactive({
      f <- input$file
      if (is.null(f)) return(NULL)
      r <- tryCatch(read_data_file(f$datapath, f$name),
                    # 原文：讀取分數檔
                    error = \(e) list(error = kit_error_text(e, "\u8b80\u53d6\u5206\u6578\u6a94")))
      if (!is.null(r$error)) return(r)
      df <- as.data.frame(r$data)
      names(df) <- enc2utf8(names(df))
      df[] <- lapply(df, \(v) if (inherits(v, "haven_labelled")) as.vector(v) else v)   # SAV 的數值標籤拿掉
      list(data = df, name = f$name, guess = kitsui_scorefile_guess(df))
    })
    n_rows <- shiny::reactiveVal(1)
    shiny::observeEvent(sf_raw(), n_rows(max(1, nrow(sf_raw()$guess$map))))
    shiny::observeEvent(input$add_row, n_rows(n_rows() + 1))
    shiny::observeEvent(input$drop_row, n_rows(max(1, n_rows() - 1)))
    # 選欄位：id 欄、遺漏值代碼、分數種類、每一列的構面／波次／分數欄／SE 欄
    output$file_inputs <- shiny::renderUI({
      r <- sf_raw()
      if (is.null(r)) return(NULL)
      if (!is.null(r$error)) return(kitDesign::kit_status_ui(kitDesign::kit_status("error", r$error)))
      old <- shiny::isolate(shiny::reactiveValuesToList(input))   # 加一列時留住已經選的
      scorefile_setup_ui(ns, r, n_rows(), old)
    })
    sf_map <- shiny::reactive({
      r <- sf_raw()
      shiny::req(r, is.null(r$error))
      rows <- purrr::map(seq_len(n_rows()), \(k) {
        sc <- input[[paste0("map_score_", k)]] %||% ""
        if (!nzchar(sc)) return(NULL)
        se <- input[[paste0("map_se_", k)]] %||% ""
        tibble::tibble(domain = trimws(input[[paste0("map_dom_", k)]] %||% ""),
                       wave = trimws(input[[paste0("map_wave_", k)]] %||% ""),
                       score = sc, se = if (nzchar(se)) se else NA_character_)
      })
      map <- dplyr::bind_rows(rows)
      if (nrow(map) == 0) map <- tibble::tibble(domain = character(), wave = character(), score = character(),
                                                se = character())
      codes <- kitsui_parse_codes(input$codes)
      list(map = map, problems = kitsui_scorefile_check(r$data, map), codes = codes,
           data = kitsui_scorefile_recode(r$data, map, codes))
    })
    # 每個構面每一波一格信度、每一波一格時間
    output$rel_inputs <- shiny::renderUI({
      m <- sf_map()
      if (length(m$problems) > 0) {
        # 原文：欄位還不能用。
        return(kitDesign::kit_status_ui(kitDesign::kit_status("error", "\u6b04\u4f4d\u9084\u4e0d\u80fd\u7528\u3002", warnings = m$problems)))
      }
      old <- shiny::isolate(shiny::reactiveValuesToList(input))
      scorefile_rel_ui(ns, m$map, nrow(m$data), old)
    })
    sf_info <- shiny::reactive({
      r <- sf_raw()
      m <- sf_map()
      shiny::req(length(m$problems) == 0)
      map <- m$map
      waves <- unique(map$wave)
      rel <- purrr::map_dbl(seq_len(nrow(map)), \(k) {
        as.numeric(input[[scorefile_key("rel", map$domain[k], map$wave[k])]] %||% NA)
      })
      # 時間格還沒出現時用預設值；清空的格子是 NA（補預設值並說出來）
      default <- kitsui_scorefile_times(waves)
      raw_times <- purrr::map_dbl(seq_along(waves), \(j) {
        v <- input[[scorefile_key("time", waves[j])]]
        if (is.null(v)) default[j] else as.numeric(v)
      })
      tc <- kitsui_scorefile_time_check(raw_times, waves)
      id <- input$id_col %||% r$guess$id
      list(info = kitsui_scorefile_info(m$data, map, rel), rel = rel, map = map, times = tc$times,
           time_notes = tc$notes, time_problems = tc$problems, data = m$data,
           name = r$name, id = if (nzchar(id %||% "")) id else NA_character_, kind = input$kind %||% "wle",
           codes = m$codes)
    })
    output$rel_msg <- shiny::renderUI(scorefile_rel_msg_ui(sf_info()))

    output$body <- shiny::renderUI({
      if (use_file()) {
        r <- sf_raw()
        if (is.null(r) || !is.null(r$error) || length(sf_map()$problems) > 0) return(NULL)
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
    output$validity <- kit_table(validity_display(shiny::req(simple())$validity))
    # 原文：下載結構效度（CSV）
    output$dl_validity_ui <- render_download_csv(session, "dl_validity", "\u4e0b\u8f09\u7d50\u69cb\u6548\u5ea6\uff08CSV\uff09",
                                                 \() shiny::req(simple())$validity, "structural_validity")
    # 原文：下載測驗資訊（CSV）
    output$dl_testinfo_ui <- render_download_csv(session, "dl_testinfo", "\u4e0b\u8f09\u6e2c\u9a57\u8cc7\u8a0a\uff08CSV\uff09",
                                                 \() shiny::req(simple())$reliability, "test_info")
    output$sf_table <- kit_table(sf_info()$info, digits = 3)
    output$dl_sf_ui <- shiny::renderUI(download_button_ui(
      # 原文：下載測驗資訊與語法（zip）
      session, "dl_sf", "\u4e0b\u8f09\u6e2c\u9a57\u8cc7\u8a0a\u8207\u8a9e\u6cd5\uff08zip\uff09", "score_file_lgm", "zip",
      \(file) scorefile_write_zip(sf_info(), file),
      class = kitDesign::kit_btn_class("primary")
    ))
  })
}

# 輸入格的 id：信度是 rel + 構面 + 波次、時間是 time + 波次，寫成位元組的十六進位（中文也行；
# 換欄位對應時，同一格留住填過的值）
scorefile_key <- function(prefix, ...) {
  key <- enc2utf8(paste(c(...), collapse = "\r"))
  paste0(prefix, "_", paste(as.character(charToRaw(key)), collapse = ""))
}

# 分數檔：id 欄、遺漏值代碼、分數種類，和欄位對應表（每一列：構面、波次、分數欄、SE 欄）
scorefile_setup_ui <- function(ns, r, n, old) {
  df <- r$data
  g <- r$guess
  num <- names(df)[purrr::map_lgl(df, is.numeric)]
  pick <- \(key, default) if (!is.null(old[[key]])) old[[key]] else default
  row_ui <- \(k) {
    gk <- if (k <= nrow(g$map)) g$map[k, ] else NULL
    shiny::tags$tr(
      shiny::tags$td(shiny::textInput(ns(paste0("map_dom_", k)), NULL,
                                      pick(paste0("map_dom_", k), gk$domain %||% ""), width = "8rem")),
      shiny::tags$td(shiny::textInput(ns(paste0("map_wave_", k)), NULL,
                                      pick(paste0("map_wave_", k), gk$wave %||% ""), width = "6rem")),
      # 原文：（選一欄）
      shiny::tags$td(shiny::selectInput(ns(paste0("map_score_", k)), NULL, c("\uff08\u9078\u4e00\u6b04\uff09" = "", num),
                                        pick(paste0("map_score_", k), gk$score %||% ""), width = "12rem")),
      # 原文：（沒有）
      shiny::tags$td(shiny::selectInput(ns(paste0("map_se_", k)), NULL, c("\uff08\u6c92\u6709\uff09" = "", num),
                                        pick(paste0("map_se_", k), if (is.null(gk) || is.na(gk$se)) "" else gk$se),
                                        width = "12rem"))
    )
  }
  shiny::tagList(
    kitDesign::kit_status_ui(kitDesign::kit_status("success", sprintf(
      # 原文：讀進 %s 列、%d 欄。%s
      "\u8b80\u9032 %s \u5217\u3001%d \u6b04\u3002%s", kitDesign::kit_num(nrow(df)), ncol(df),
      # 原文：先猜了 %d 個分數欄，不對的話在下面改。
      if (nrow(g$map) > 0) sprintf("\u5148\u731c\u4e86 %d \u500b\u5206\u6578\u6b04\uff0c\u4e0d\u5c0d\u7684\u8a71\u5728\u4e0b\u9762\u6539\u3002", nrow(g$map)) else
        # 原文：猜不出哪些是分數欄，請在下面選。
        "\u731c\u4e0d\u51fa\u54ea\u4e9b\u662f\u5206\u6578\u6b04\uff0c\u8acb\u5728\u4e0b\u9762\u9078\u3002"))),
    shiny::tags$div(class = "d-flex flex-wrap gap-3",
      # 原文：id 欄 | （沒有）
      shiny::selectInput(ns("id_col"), "id \u6b04", c("\uff08\u6c92\u6709\uff09" = "", names(df)), pick("id_col", g$id %||% ""),
                         width = "14rem"),
      # 原文：遺漏值代碼（逗號分開）
      shiny::textInput(ns("codes"), "\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u9017\u865f\u5206\u958b\uff09",
                       pick("codes", paste(g$codes, collapse = ", ")), width = "14rem"),
      # 原文：分數是 | 其他
      shiny::radioButtons(ns("kind"), "\u5206\u6578\u662f", c("WLE" = "wle", "EAP" = "eap", "\u5176\u4ed6" = "other"),
                          pick("kind", g$kind), inline = TRUE)
    ),
    # 原文：欄位對應
    shiny::tags$p(shiny::tags$strong("\u6b04\u4f4d\u5c0d\u61c9"), class = "mb-1"),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：每一列是一個構面的一個波次：填構面與波次的名字，選分數欄；有 SE 欄就選，可以算分離信度。
      "\u6bcf\u4e00\u5217\u662f\u4e00\u500b\u69cb\u9762\u7684\u4e00\u500b\u6ce2\u6b21\uff1a\u586b\u69cb\u9762\u8207\u6ce2\u6b21\u7684\u540d\u5b57\uff0c\u9078\u5206\u6578\u6b04\uff1b\u6709 SE \u6b04\u5c31\u9078\uff0c\u53ef\u4ee5\u7b97\u5206\u96e2\u4fe1\u5ea6\u3002",
      # 原文：同一個構面要有 3 個波次以上才有成長模式。分數欄空著的列不用。
      "\u540c\u4e00\u500b\u69cb\u9762\u8981\u6709 3 \u500b\u6ce2\u6b21\u4ee5\u4e0a\u624d\u6709\u6210\u9577\u6a21\u5f0f\u3002\u5206\u6578\u6b04\u7a7a\u8457\u7684\u5217\u4e0d\u7528\u3002")),
    shiny::tags$div(class = "kit-table-scroll", shiny::tags$table(
      class = "table table-sm w-auto",
      # 原文：構面 | 波次
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th("\u69cb\u9762"), shiny::tags$th("\u6ce2\u6b21"),
                                       # 原文：分數欄 | SE 欄
                                       shiny::tags$th("\u5206\u6578\u6b04"), shiny::tags$th("SE \u6b04"))),
      shiny::tags$tbody(purrr::map(seq_len(n), row_ui))
    )),
    shiny::tags$div(class = "d-flex gap-2 mb-3",
      # 原文：加一列
      shiny::actionButton(ns("add_row"), "\u52a0\u4e00\u5217", class = kitDesign::kit_btn_class("secondary")),
      # 原文：刪最後一列
      if (n > 1) shiny::actionButton(ns("drop_row"), "\u522a\u6700\u5f8c\u4e00\u5217", class = kitDesign::kit_btn_class("secondary")))
  )
}

# 分數檔：每個構面一列、每一波一欄的信度輸入格，和每一波的時間；下面是填錯時的訊息（rel_msg）
scorefile_rel_ui <- function(ns, map, n_persons, old) {
  domains <- unique(map$domain)
  waves <- unique(map$wave)
  pick <- \(key, default) if (!is.null(old[[key]])) old[[key]] else default
  # 數字格加上範例（placeholder）
  hinted <- \(x, text) {
    k <- which(vapply(x$children, \(t) identical(t$name, "input"), NA))
    x$children[[k]]$attribs$placeholder <- text
    x
  }
  cell <- \(d, w) {
    key <- scorefile_key("rel", d, w)
    hinted(shiny::numericInput(ns(key), NULL, value = pick(key, NA), min = 0, max = 1, step = 0.01, width = "7rem"),
           # 原文：例如 0.62
           "\u4f8b\u5982 0.62")
  }
  rows <- purrr::map(domains, \(d) shiny::tags$tr(
    # 原文：%s 的信度
    shiny::tags$th(sprintf("%s \u7684\u4fe1\u5ea6", d)),
    # 原文：—
    purrr::map(waves, \(w) shiny::tags$td(if (any(map$domain == d & map$wave == w)) cell(d, w) else "\u2014"))
  ))
  default <- kitsui_scorefile_times(waves)
  times <- shiny::tags$tr(
    # 原文：時間（成長模式）
    shiny::tags$th("\u6642\u9593\uff08\u6210\u9577\u6a21\u5f0f\uff09"),
    purrr::map(seq_along(waves), \(j) {
      key <- scorefile_key("time", waves[j])
      shiny::tags$td(shiny::numericInput(ns(key), NULL, value = pick(key, default[j]), step = 1, width = "7rem"))
    })
  )
  shiny::tagList(
    # 原文：每一波的信度與時間
    shiny::tags$p(shiny::tags$strong("\u6bcf\u4e00\u6ce2\u7684\u4fe1\u5ea6\u8207\u6642\u9593"), class = "mb-1"),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：信度可以空著：成長模式不需要信度。要在其他模式做單指標信度校正（下面表的 error_var）時，
      "\u4fe1\u5ea6\u53ef\u4ee5\u7a7a\u8457\uff1a\u6210\u9577\u6a21\u5f0f\u4e0d\u9700\u8981\u4fe1\u5ea6\u3002\u8981\u5728\u5176\u4ed6\u6a21\u5f0f\u505a\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08\u4e0b\u9762\u8868\u7684 error_var\uff09\u6642\uff0c",
      # 原文：才填估計能力值的信度（Bechger 信度），填 0 到 1 之間的小數，例如 0.62。
      "\u624d\u586b\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff08Bechger \u4fe1\u5ea6\uff09\uff0c\u586b 0 \u5230 1 \u4e4b\u9593\u7684\u5c0f\u6578\uff0c\u4f8b\u5982 0.62\u3002",
      # 原文：用 kitsUI 的簡易模式算過的話，就是簡易模式算完後「測驗資訊」表上的 bechger 欄；也可以用 KIT 官方提供的值。
      "\u7528 kitsUI \u7684\u7c21\u6613\u6a21\u5f0f\u7b97\u904e\u7684\u8a71\uff0c\u5c31\u662f\u7c21\u6613\u6a21\u5f0f\u7b97\u5b8c\u5f8c\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u8868\u4e0a\u7684 bechger \u6b04\uff1b\u4e5f\u53ef\u4ee5\u7528 KIT \u5b98\u65b9\u63d0\u4f9b\u7684\u503c\u3002",
      # 原文：只有分數（和 SE）時算不出 Bechger 信度（要用題目參數和逐題作答）。
      "\u53ea\u6709\u5206\u6578\uff08\u548c SE\uff09\u6642\u7b97\u4e0d\u51fa Bechger \u4fe1\u5ea6\uff08\u8981\u7528\u984c\u76ee\u53c3\u6578\u548c\u9010\u984c\u4f5c\u7b54\uff09\u3002",
      # 原文：分離信度在滿分或 0 分多時偏低很多，拿來校正會過頭，所以這裡不會自動代入。
      "\u5206\u96e2\u4fe1\u5ea6\u5728\u6eff\u5206\u6216 0 \u5206\u591a\u6642\u504f\u4f4e\u5f88\u591a\uff0c\u62ff\u4f86\u6821\u6b63\u6703\u904e\u982d\uff0c\u6240\u4ee5\u9019\u88e1\u4e0d\u6703\u81ea\u52d5\u4ee3\u5165\u3002")),
    shiny::tags$div(class = "kit-table-scroll", shiny::tags$table(
      class = "table table-sm w-auto",
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th(""), purrr::map(waves, shiny::tags$th))),
      shiny::tags$tbody(rows, times)
    )),
    shiny::uiOutput(ns("rel_msg")),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：時間是潛在成長模式的時間係數（截距是時間為 0 的那一點），要由早到晚、不能重複。
      "\u6642\u9593\u662f\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\u7684\u6642\u9593\u4fc2\u6578\uff08\u622a\u8ddd\u662f\u6642\u9593\u70ba 0 \u7684\u90a3\u4e00\u9ede\uff09\uff0c\u8981\u7531\u65e9\u5230\u665a\u3001\u4e0d\u80fd\u91cd\u8907\u3002",
      # 原文：波次名字裡的數字是實際的時間時（例如 w03、w06、w12），預設用那個數字（3、6、12）；
      "\u6ce2\u6b21\u540d\u5b57\u88e1\u7684\u6578\u5b57\u662f\u5be6\u969b\u7684\u6642\u9593\u6642\uff08\u4f8b\u5982 w03\u3001w06\u3001w12\uff09\uff0c\u9810\u8a2d\u7528\u90a3\u500b\u6578\u5b57\uff083\u30016\u300112\uff09\uff1b",
      # 原文：只是編號（t1、t2、t3）或沒有數字時，預設 0、1、2…。可以改成實際的時間，例如月齡或從第一波算起的年數。
      "\u53ea\u662f\u7de8\u865f\uff08t1\u3001t2\u3001t3\uff09\u6216\u6c92\u6709\u6578\u5b57\u6642\uff0c\u9810\u8a2d 0\u30011\u30012\u2026\u3002\u53ef\u4ee5\u6539\u6210\u5be6\u969b\u7684\u6642\u9593\uff0c\u4f8b\u5982\u6708\u9f61\u6216\u5f9e\u7b2c\u4e00\u6ce2\u7b97\u8d77\u7684\u5e74\u6578\u3002"))
  )
}

# 信度或時間填錯時的訊息（表的正下方）
scorefile_rel_msg_ui <- function(s) {
  bad <- s$info$source == "invalid"
  errors <- c(
    if (any(bad)) sprintf(
      # 原文：信度要在 0 到 1 之間（不含 0 與 1），例如 0.62；%s 填的數字沒有用，請改正或清空。
      "\u4fe1\u5ea6\u8981\u5728 0 \u5230 1 \u4e4b\u9593\uff08\u4e0d\u542b 0 \u8207 1\uff09\uff0c\u4f8b\u5982 0.62\uff1b%s \u586b\u7684\u6578\u5b57\u6c92\u6709\u7528\uff0c\u8acb\u6539\u6b63\u6216\u6e05\u7a7a\u3002",
      # 原文：填了 | 、
      paste(sprintf("%s %s \u586b\u4e86 %s", s$info$domain[bad], s$info$wave[bad], format(s$rel[bad])), collapse = "\u3001")),
    s$time_problems
  )
  shiny::tagList(
    # 原文：有格子要改：
    if (length(errors) > 0) kitDesign::kit_status_ui(kitDesign::kit_status("error", "\u6709\u683c\u5b50\u8981\u6539\uff1a", warnings = errors)),
    if (length(s$time_notes) > 0) shiny::tags$p(class = "kit-hint", paste(s$time_notes, collapse = " "))
  )
}

# 成長模式跑完看哪裡（分數檔與簡易模式共用）
lgm_read_hint <- function() {
  shiny::tags$p(class = "kit-hint", paste0(
    # 原文：跑完看 summary() 的兩處。Intercepts 下的 i 是時間為 0 時的平均能力值，s 是時間每增加 1 平均成長多少
    "\u8dd1\u5b8c\u770b summary() \u7684\u5169\u8655\u3002Intercepts \u4e0b\u7684 i \u662f\u6642\u9593\u70ba 0 \u6642\u7684\u5e73\u5747\u80fd\u529b\u503c\uff0cs \u662f\u6642\u9593\u6bcf\u589e\u52a0 1 \u5e73\u5747\u6210\u9577\u591a\u5c11",
    # 原文：（單位和分數一樣，WLE 是 logit）；s 的 P(>|z|) 小於 .05 表示平均有成長（正）或下降（負）。
    "\uff08\u55ae\u4f4d\u548c\u5206\u6578\u4e00\u6a23\uff0cWLE \u662f logit\uff09\uff1bs \u7684 P(>|z|) \u5c0f\u65bc .05 \u8868\u793a\u5e73\u5747\u6709\u6210\u9577\uff08\u6b63\uff09\u6216\u4e0b\u964d\uff08\u8ca0\uff09\u3002",
    # 原文：Variances 下的 s 是每個人成長速度的差異，顯著表示孩子成長得不一樣快。
    "Variances \u4e0b\u7684 s \u662f\u6bcf\u500b\u4eba\u6210\u9577\u901f\u5ea6\u7684\u5dee\u7570\uff0c\u986f\u8457\u8868\u793a\u5b69\u5b50\u6210\u9577\u5f97\u4e0d\u4e00\u6a23\u5feb\u3002"))
}

# 分數檔的結果：提醒、表、lavaan 與 MplusAutomation 語法、下載
scorefile_body_ui <- function(ns, s) {
  info <- s$info
  file <- s$name %||% "scores.csv"
  codes <- s$codes %||% numeric()
  few <- setdiff(unique(s$map$domain), kitsui_scorefile_lgm_domains(s$map))
  none <- info$source != "input"
  time_ok <- length(s$time_problems) == 0
  shiny::tagList(
    # 原文：測驗資訊（分數檔）
    shiny::h4("\u6e2c\u9a57\u8cc7\u8a0a\uff08\u5206\u6578\u6a94\uff09"),
    if (identical(s$kind, "eap")) kitDesign::kit_callout(
      # 原文：分數是 EAP：
      shiny::tags$strong("\u5206\u6578\u662f EAP\uff1a"),
      # 原文：EAP 往平均縮，縮多少看信度：各波信度不同時，各波的平均被縮的程度不同，
      "EAP \u5f80\u5e73\u5747\u7e2e\uff0c\u7e2e\u591a\u5c11\u770b\u4fe1\u5ea6\uff1a\u5404\u6ce2\u4fe1\u5ea6\u4e0d\u540c\u6642\uff0c\u5404\u6ce2\u7684\u5e73\u5747\u88ab\u7e2e\u7684\u7a0b\u5ea6\u4e0d\u540c\uff0c",
      # 原文：成長的平均與斜率會被扭曲（相關係數與標準化的結果大致不受影響）。
      "\u6210\u9577\u7684\u5e73\u5747\u8207\u659c\u7387\u6703\u88ab\u626d\u66f2\uff08\u76f8\u95dc\u4fc2\u6578\u8207\u6a19\u6e96\u5316\u7684\u7d50\u679c\u5927\u81f4\u4e0d\u53d7\u5f71\u97ff\uff09\u3002",
      # 原文：有 WLE 時建議改用 WLE；只有 EAP 時，成長的平均與斜率要保守解讀。
      "\u6709 WLE \u6642\u5efa\u8b70\u6539\u7528 WLE\uff1b\u53ea\u6709 EAP \u6642\uff0c\u6210\u9577\u7684\u5e73\u5747\u8207\u659c\u7387\u8981\u4fdd\u5b88\u89e3\u8b80\u3002",
      warn = TRUE
    ),
    kitDesign::kit_callout(
      # 原文：先確認 0 分與滿分的比例：
      # 原文：【留意】先確認 0 分與滿分的比例：
      shiny::tags$strong("\u3010\u7559\u610f\u3011\u5148\u78ba\u8a8d 0 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\uff1a"),
      # 原文：分數檔看不出每一波有多少人 0 分或滿分。請另外確認：超過 15% 的波次不建議放進縱貫模式；
      "\u5206\u6578\u6a94\u770b\u4e0d\u51fa\u6bcf\u4e00\u6ce2\u6709\u591a\u5c11\u4eba 0 \u5206\u6216\u6eff\u5206\u3002\u8acb\u53e6\u5916\u78ba\u8a8d\uff1a\u8d85\u904e 15% \u7684\u6ce2\u6b21\u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\uff1b",
      # 原文：超過 5% 時，成長模式的斜率變異與截距–斜率相關會偏低。有逐題作答的話，放進簡易模式會自動檢查。
      "\u8d85\u904e 5% \u6642\uff0c\u6210\u9577\u6a21\u5f0f\u7684\u659c\u7387\u8b8a\u7570\u8207\u622a\u8ddd\u2013\u659c\u7387\u76f8\u95dc\u6703\u504f\u4f4e\u3002\u6709\u9010\u984c\u4f5c\u7b54\u7684\u8a71\uff0c\u653e\u9032\u7c21\u6613\u6a21\u5f0f\u6703\u81ea\u52d5\u6aa2\u67e5\u3002"
    ),
    if (any(none)) kitDesign::kit_callout(
      # 原文：參考：沒有信度的格子：
      # 原文：【參考】沒有信度的格子：
      shiny::tags$strong("\u3010\u53c3\u8003\u3011\u6c92\u6709\u4fe1\u5ea6\u7684\u683c\u5b50\uff1a"),
      # 原文：、 | 。
      paste(sprintf("%s %s", info$domain[none], info$wave[none]), collapse = "\u3001"), "\u3002",
      # 原文：成長模式不需要信度，這些格子可以空著；它們沒有誤差變異數（error_var）。
      "\u6210\u9577\u6a21\u5f0f\u4e0d\u9700\u8981\u4fe1\u5ea6\uff0c\u9019\u4e9b\u683c\u5b50\u53ef\u4ee5\u7a7a\u8457\uff1b\u5b83\u5011\u6c92\u6709\u8aa4\u5dee\u8b8a\u7570\u6578\uff08error_var\uff09\u3002",
      # 原文：要在其他模式做單指標信度校正時，才在上面的表填 Bechger 信度（分離信度不會自動代入）。
      "\u8981\u5728\u5176\u4ed6\u6a21\u5f0f\u505a\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\u6642\uff0c\u624d\u5728\u4e0a\u9762\u7684\u8868\u586b Bechger \u4fe1\u5ea6\uff08\u5206\u96e2\u4fe1\u5ea6\u4e0d\u6703\u81ea\u52d5\u4ee3\u5165\uff09\u3002"
    ),
    shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("sf_table"))),
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：每個構面每一波一列。n 是有分數的人數，var_score 是分數的變異數，mean_se2 是 SE 平方的平均，
      "\u6bcf\u500b\u69cb\u9762\u6bcf\u4e00\u6ce2\u4e00\u5217\u3002n \u662f\u6709\u5206\u6578\u7684\u4eba\u6578\uff0cvar_score \u662f\u5206\u6578\u7684\u8b8a\u7570\u6578\uff0cmean_se2 \u662f SE \u5e73\u65b9\u7684\u5e73\u5747\uff0c",
      # 原文：separation 是分離信度（1 − mean_se2 ÷ var_score；沒有 SE 欄時空白），只當參考。
      "separation \u662f\u5206\u96e2\u4fe1\u5ea6\uff081 \u2212 mean_se2 \u00f7 var_score\uff1b\u6c92\u6709 SE \u6b04\u6642\u7a7a\u767d\uff09\uff0c\u53ea\u7576\u53c3\u8003\u3002",
      # 原文：reliability 是你填的信度；source 寫它是你填的（input）、沒有填（none），
      "reliability \u662f\u4f60\u586b\u7684\u4fe1\u5ea6\uff1bsource \u5beb\u5b83\u662f\u4f60\u586b\u7684\uff08input\uff09\u3001\u6c92\u6709\u586b\uff08none\uff09\uff0c",
      # 原文：還是填了但不在 0 到 1 之間（invalid，沒有用）。
      "\u9084\u662f\u586b\u4e86\u4f46\u4e0d\u5728 0 \u5230 1 \u4e4b\u9593\uff08invalid\uff0c\u6c92\u6709\u7528\uff09\u3002",
      # 原文：error_var = (1 − reliability) × var_score，是在其他模式做單指標信度校正（SI）時固定的誤差變異數。
      "error_var = (1 \u2212 reliability) \u00d7 var_score\uff0c\u662f\u5728\u5176\u4ed6\u6a21\u5f0f\u505a\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u6642\u56fa\u5b9a\u7684\u8aa4\u5dee\u8b8a\u7570\u6578\u3002")),
    shiny::tags$div(class = "kit-downloads", ui_download(ns("dl_sf"))),
    shiny::tags$small(class = "kit-hint d-block",
      # 原文：zip 裡有這張表（test_info.csv）、lavaan 語法（lgm.R）與 Mplus 語法（lgm_mplus.R，用 MplusAutomation）。
      if (time_ok) "zip \u88e1\u6709\u9019\u5f35\u8868\uff08test_info.csv\uff09\u3001lavaan \u8a9e\u6cd5\uff08lgm.R\uff09\u8207 Mplus \u8a9e\u6cd5\uff08lgm_mplus.R\uff0c\u7528 MplusAutomation\uff09\u3002" else
        # 原文：時間還沒填好，zip 裡只有這張表（test_info.csv）。
        "\u6642\u9593\u9084\u6c92\u586b\u597d\uff0czip \u88e1\u53ea\u6709\u9019\u5f35\u8868\uff08test_info.csv\uff09\u3002"),
    # 原文：潛在成長模式
    shiny::h4("\u6f5b\u5728\u6210\u9577\u6a21\u5f0f"),
    if (!time_ok) kitDesign::kit_callout(
      # 原文：時間還不能用：
      shiny::tags$strong("\u6642\u9593\u9084\u4e0d\u80fd\u7528\uff1a"), paste(s$time_problems, collapse = " "),
      # 原文：在上面的「時間（成長模式）」那一列改。
      "\u5728\u4e0a\u9762\u7684\u300c\u6642\u9593\uff08\u6210\u9577\u6a21\u5f0f\uff09\u300d\u90a3\u4e00\u5217\u6539\u3002",
      warn = TRUE
    ),
    if (time_ok) shiny::tagList(
      if (length(few) > 0) shiny::tags$p(class = "kit-hint", sprintf(
        # 原文：%s 少於 3 波，線性成長模式至少要 3 波，所以沒有它的模式。
        "%s \u5c11\u65bc 3 \u6ce2\uff0c\u7dda\u6027\u6210\u9577\u6a21\u5f0f\u81f3\u5c11\u8981 3 \u6ce2\uff0c\u6240\u4ee5\u6c92\u6709\u5b83\u7684\u6a21\u5f0f\u3002",
        # 原文：、
        paste(few, collapse = "\u3001"))),
      shiny::tags$p(class = "kit-hint", paste0(
        # 原文：每個構面一個模式：每一波的分數直接當觀察變項，殘差變異數自由估計。
        "\u6bcf\u500b\u69cb\u9762\u4e00\u500b\u6a21\u5f0f\uff1a\u6bcf\u4e00\u6ce2\u7684\u5206\u6578\u76f4\u63a5\u7576\u89c0\u5bdf\u8b8a\u9805\uff0c\u6b98\u5dee\u8b8a\u7570\u6578\u81ea\u7531\u4f30\u8a08\u3002",
        # 原文：分數放在成長模式裡當依變項時，測量誤差會進到每一波的殘差，截距與斜率不受影響，
        "\u5206\u6578\u653e\u5728\u6210\u9577\u6a21\u5f0f\u88e1\u7576\u4f9d\u8b8a\u9805\u6642\uff0c\u6e2c\u91cf\u8aa4\u5dee\u6703\u9032\u5230\u6bcf\u4e00\u6ce2\u7684\u6b98\u5dee\uff0c\u622a\u8ddd\u8207\u659c\u7387\u4e0d\u53d7\u5f71\u97ff\uff0c",
        # 原文：所以不需要校正（Bollen & Curran, 2006）。
        "\u6240\u4ee5\u4e0d\u9700\u8981\u6821\u6b63\uff08Bollen & Curran, 2006\uff09\u3002")),
      lgm_read_hint(),
      kitDesign::kit_code(kitsui_scorefile_lavaan(s$map, s$times, file, codes), label = "lgm.R"),
      kitDesign::kit_detail(
        # 原文：Mplus 語法（MplusAutomation）
        "Mplus \u8a9e\u6cd5\uff08MplusAutomation\uff09",
        shiny::tags$p(class = "kit-hint", paste0(
          # 原文：Mplus 是要授權的付費軟體；沒有的話用上面的 lgm.R 就好，模式相同。
          "Mplus \u662f\u8981\u6388\u6b0a\u7684\u4ed8\u8cbb\u8edf\u9ad4\uff1b\u6c92\u6709\u7684\u8a71\u7528\u4e0a\u9762\u7684 lgm.R \u5c31\u597d\uff0c\u6a21\u5f0f\u76f8\u540c\u3002",
          # 原文：有 Mplus 時用 R 套件 MplusAutomation 執行。Mplus 的欄名最多 8 個字，
          "\u6709 Mplus \u6642\u7528 R \u5957\u4ef6 MplusAutomation \u57f7\u884c\u3002Mplus \u7684\u6b04\u540d\u6700\u591a 8 \u500b\u5b57\uff0c",
          # 原文：所以腳本把分數欄換成 D1T1（第 1 個構面第 1 波）這樣的短名，再由 mplusModeler() 寫出輸入檔、
          "\u6240\u4ee5\u8173\u672c\u628a\u5206\u6578\u6b04\u63db\u6210 D1T1\uff08\u7b2c 1 \u500b\u69cb\u9762\u7b2c 1 \u6ce2\uff09\u9019\u6a23\u7684\u77ed\u540d\uff0c\u518d\u7531 mplusModeler() \u5beb\u51fa\u8f38\u5165\u6a94\u3001",
          # 原文：資料檔並執行 Mplus。
          "\u8cc7\u6599\u6a94\u4e26\u57f7\u884c Mplus\u3002")),
        kitDesign::kit_code(kitsui_scorefile_mplus(s$map, s$times, file, codes), label = "lgm_mplus.R")
      ),
      # 原文：方法段落範本
      kitDesign::kit_detail("\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c", simple_method_ui(kitsui_scorefile_method(s$times)))
    ),
    # 原文：名詞小辭典
    kitDesign::kit_detail("\u540d\u8a5e\u5c0f\u8fad\u5178", simple_glossary_ui())
  )
}

# 分數檔的 zip：表、lavaan、MplusAutomation（時間還不能用時只有表）
scorefile_write_zip <- function(s, file) {
  dir <- tempfile("scorefile_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  name <- s$name %||% "scores.csv"
  codes <- s$codes %||% numeric()
  readr::write_excel_csv(s$info, file.path(dir, "test_info.csv"))
  if (length(s$time_problems) == 0) {
    writeLines(kitsui_scorefile_lavaan(s$map, s$times, name, codes), file.path(dir, "lgm.R"), useBytes = TRUE)
    writeLines(kitsui_scorefile_mplus(s$map, s$times, name, codes), file.path(dir, "lgm_mplus.R"), useBytes = TRUE)
  }
  zip::zip(file, list.files(dir), root = dir)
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
    shiny::tags$p(class = "kit-hint", paste0(
      # 原文：n_items 是這一波有人作答的題數，n 是人數。floor、ceiling 是 0 分與滿分（有作答的題都拿最高分）的比例，
      "n_items \u662f\u9019\u4e00\u6ce2\u6709\u4eba\u4f5c\u7b54\u7684\u984c\u6578\uff0cn \u662f\u4eba\u6578\u3002floor\u3001ceiling \u662f 0 \u5206\u8207\u6eff\u5206\uff08\u6709\u4f5c\u7b54\u7684\u984c\u90fd\u62ff\u6700\u9ad8\u5206\uff09\u7684\u6bd4\u4f8b\uff0c",
      # 原文：超過 5% 時有藍色的【留意】，超過 15% 時有黃色的【要處理】。
      "\u8d85\u904e 5% \u6642\u6709\u85cd\u8272\u7684\u3010\u7559\u610f\u3011\uff0c\u8d85\u904e 15% \u6642\u6709\u9ec3\u8272\u7684\u3010\u8981\u8655\u7406\u3011\u3002",
      # 原文：bechger 是 Bechger 信度（估計能力值的信度，由模式算出，不需要重測）：論文裡報這個（方法描述已經寫好）。
      "bechger \u662f Bechger \u4fe1\u5ea6\uff08\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff0c\u7531\u6a21\u5f0f\u7b97\u51fa\uff0c\u4e0d\u9700\u8981\u91cd\u6e2c\uff09\uff1a\u8ad6\u6587\u88e1\u5831\u9019\u500b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\u3002",
      # 原文：error_var 是 SI 用的誤差變異數（見下面）。
      "error_var \u662f SI \u7528\u7684\u8aa4\u5dee\u8b8a\u7570\u6578\uff08\u898b\u4e0b\u9762\uff09\u3002",
      # 原文：alpha、omega、separation（分離信度）只當參考：α、ω 用原始分數、只用每一題都有作答的人；
      "alpha\u3001omega\u3001separation\uff08\u5206\u96e2\u4fe1\u5ea6\uff09\u53ea\u7576\u53c3\u8003\uff1a\u03b1\u3001\u03c9 \u7528\u539f\u59cb\u5206\u6578\u3001\u53ea\u7528\u6bcf\u4e00\u984c\u90fd\u6709\u4f5c\u7b54\u7684\u4eba\uff1b",
      # 原文：分離信度在滿分或 0 分多的波次會偏低很多（例如只有 .1 多），這不代表測驗壞掉，是它的算法在那一端不準。
      "\u5206\u96e2\u4fe1\u5ea6\u5728\u6eff\u5206\u6216 0 \u5206\u591a\u7684\u6ce2\u6b21\u6703\u504f\u4f4e\u5f88\u591a\uff08\u4f8b\u5982\u53ea\u6709 .1 \u591a\uff09\uff0c\u9019\u4e0d\u4ee3\u8868\u6e2c\u9a57\u58de\u6389\uff0c\u662f\u5b83\u7684\u7b97\u6cd5\u5728\u90a3\u4e00\u7aef\u4e0d\u6e96\u3002",
      # 原文：下載的 CSV 另外有 n_complete（α、ω 用的人數）、ability_mean、ability_sd（估計的能力分布）
      "\u4e0b\u8f09\u7684 CSV \u53e6\u5916\u6709 n_complete\uff08\u03b1\u3001\u03c9 \u7528\u7684\u4eba\u6578\uff09\u3001ability_mean\u3001ability_sd\uff08\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03\uff09",
      # 原文：與 var_wle（能力值的變異數）。名詞的定義見這一頁最下面的名詞小辭典。
      "\u8207 var_wle\uff08\u80fd\u529b\u503c\u7684\u8b8a\u7570\u6578\uff09\u3002\u540d\u8a5e\u7684\u5b9a\u7fa9\u898b\u9019\u4e00\u9801\u6700\u4e0b\u9762\u7684\u540d\u8a5e\u5c0f\u8fad\u5178\u3002"
    )),
    kitDesign::kit_detail(
      # 原文：公式
      "\u516c\u5f0f",
      shiny::withMathJax(
        # 原文：估計能力值的信度（Bechger et al., 2003）：真分數 \\(T = E[\\mathrm{WLE} \\mid \\theta]\\)，
        shiny::tags$p("\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff08Bechger et al., 2003\uff09\uff1a\u771f\u5206\u6578 \\(T = E[\\mathrm{WLE} \\mid \\theta]\\)\uff0c",
                      # 原文：是能力為 \\(\\theta\\) 的兒童在所有可能的作答下 WLE 的平均。信度是 T 的變異占 WLE 變異的比例。
                      "\u662f\u80fd\u529b\u70ba \\(\\theta\\) \u7684\u5152\u7ae5\u5728\u6240\u6709\u53ef\u80fd\u7684\u4f5c\u7b54\u4e0b WLE \u7684\u5e73\u5747\u3002\u4fe1\u5ea6\u662f T \u7684\u8b8a\u7570\u5360 WLE \u8b8a\u7570\u7684\u6bd4\u4f8b\u3002",
                      # 原文：這個值不需要重測資料：用題目參數算出每個 \\(\\theta\\) 的 WLE 平均與變異數，
                      "\u9019\u500b\u503c\u4e0d\u9700\u8981\u91cd\u6e2c\u8cc7\u6599\uff1a\u7528\u984c\u76ee\u53c3\u6578\u7b97\u51fa\u6bcf\u500b \\(\\theta\\) \u7684 WLE \u5e73\u5747\u8207\u8b8a\u7570\u6578\uff0c",
                      # 原文：再在該波估計的能力分布 \\(N(\\mu, \\sigma^2)\\) 上取平均：
                      "\u518d\u5728\u8a72\u6ce2\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03 \\(N(\\mu, \\sigma^2)\\) \u4e0a\u53d6\u5e73\u5747\uff1a"),
        shiny::tags$div("$$\\rho = \\frac{\\mathrm{Var}(T)}{\\mathrm{Var}(T) + E[\\mathrm{Var}(\\mathrm{WLE} \\mid \\theta)]}$$"),
        # 原文：SI 的誤差變異數 = (1 − ρ) × 樣本 Var(WLE)
        shiny::tags$p("SI \u7684\u8aa4\u5dee\u8b8a\u7570\u6578 = (1 \u2212 \u03c1) \u00d7 \u6a23\u672c Var(WLE)")
      )
    ),
    validity_ui(ns, res$validity),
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
      "SI \u628a\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u7576\u4f5c\u6f5b\u5728\u8b8a\u9805\u7684\u552f\u4e00\u6307\u6a19\uff0c\u8aa4\u5dee\u8b8a\u7570\u6578\u56fa\u5b9a\u70ba\u4e0a\u8868\u7684 error_var\u3002"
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
    kitDesign::kit_detail("SI \u7684\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\uff08\u7528\u4e86 si.R \u624d\u8cbc\uff09", simple_method_ui(kitsui_simple_si_method())),
    # 原文：名詞小辭典
    kitDesign::kit_detail("\u540d\u8a5e\u5c0f\u8fad\u5178", simple_glossary_ui())
  )
}

# 提醒：地板或天花板超過 15%（黃色）或 5%（一般）、題數少於 3 題、Bechger 信度低於 .5 的波次
testinfo_warning_ui <- function(rl) {
  issues <- kitsui_testinfo_issues(rl)
  shiny::tagList(
    if (length(issues$extreme) > 0) kitDesign::kit_callout(
      # 原文：地板或天花板超過 15%： | 、 | 。
      # 原文：【要處理】地板或天花板超過 15%：
      shiny::tags$strong("\u3010\u8981\u8655\u7406\u3011\u5730\u677f\u6216\u5929\u82b1\u677f\u8d85\u904e 15%\uff1a"), paste(issues$extreme, collapse = "\u3001"), "\u3002",
      # 原文：題目對這些波次太容易（或太難），能力值在那一端被壓扁（再高的能力也只能拿到滿分那一個能力值）。
      "\u984c\u76ee\u5c0d\u9019\u4e9b\u6ce2\u6b21\u592a\u5bb9\u6613\uff08\u6216\u592a\u96e3\uff09\uff0c\u80fd\u529b\u503c\u5728\u90a3\u4e00\u7aef\u88ab\u58d3\u6241\uff08\u518d\u9ad8\u7684\u80fd\u529b\u4e5f\u53ea\u80fd\u62ff\u5230\u6eff\u5206\u90a3\u4e00\u500b\u80fd\u529b\u503c\uff09\u3002",
      # 原文：信度處理的是誤差，修不了壓扁：論文裡照樣報這些波次的信度並寫出滿分或 0 分的比例（方法描述已經寫好）。
      "\u4fe1\u5ea6\u8655\u7406\u7684\u662f\u8aa4\u5dee\uff0c\u4fee\u4e0d\u4e86\u58d3\u6241\uff1a\u8ad6\u6587\u88e1\u7167\u6a23\u5831\u9019\u4e9b\u6ce2\u6b21\u7684\u4fe1\u5ea6\u4e26\u5beb\u51fa\u6eff\u5206\u6216 0 \u5206\u7684\u6bd4\u4f8b\uff08\u65b9\u6cd5\u63cf\u8ff0\u5df2\u7d93\u5beb\u597d\uff09\u3002",
      # 原文：這些波次不建議放進縱貫模式。
      "\u9019\u4e9b\u6ce2\u6b21\u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u3002",
      warn = TRUE
    ),
    if (length(issues$mild) > 0) kitDesign::kit_callout(
      # 原文：滿分或 0 分超過 5%： | 、 | 。
      # 原文：【留意】滿分或 0 分超過 5%：
      shiny::tags$strong("\u3010\u7559\u610f\u3011\u6eff\u5206\u6216 0 \u5206\u8d85\u904e 5%\uff1a"), paste(issues$mild, collapse = "\u3001"), "\u3002",
      # 原文：成長模式的斜率變異與截距–斜率相關會偏低，信度校正修不了。斜率平均受影響較小。
      "\u6210\u9577\u6a21\u5f0f\u7684\u659c\u7387\u8b8a\u7570\u8207\u622a\u8ddd\u2013\u659c\u7387\u76f8\u95dc\u6703\u504f\u4f4e\uff0c\u4fe1\u5ea6\u6821\u6b63\u4fee\u4e0d\u4e86\u3002\u659c\u7387\u5e73\u5747\u53d7\u5f71\u97ff\u8f03\u5c0f\u3002"
    ),
    if (length(issues$few) > 0) kitDesign::kit_callout(
      # 原文：題數少於 3 題： | 、 | 。
      # 原文：【要處理】題數少於 3 題：
      shiny::tags$strong("\u3010\u8981\u8655\u7406\u3011\u984c\u6578\u5c11\u65bc 3 \u984c\uff1a"), paste(issues$few, collapse = "\u3001"), "\u3002",
      # 原文：分數只有很少幾種可能值，不建議放進縱貫模式。
      "\u5206\u6578\u53ea\u6709\u5f88\u5c11\u5e7e\u7a2e\u53ef\u80fd\u503c\uff0c\u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\u3002",
      warn = TRUE
    ),
    if (length(issues$low) > 0) kitDesign::kit_callout(
      # 原文：Bechger 信度低於 .5： | 、 | 。
      # 原文：【要小心】Bechger 信度低於 .5：
      shiny::tags$strong("\u3010\u8981\u5c0f\u5fc3\u3011Bechger \u4fe1\u5ea6\u4f4e\u65bc .5\uff1a"), paste(issues$low, collapse = "\u3001"), "\u3002",
      # 原文：這些波次的個人分數誤差大，個別兒童的分數要小心解釋。
      "\u9019\u4e9b\u6ce2\u6b21\u7684\u500b\u4eba\u5206\u6578\u8aa4\u5dee\u5927\uff0c\u500b\u5225\u5152\u7ae5\u7684\u5206\u6578\u8981\u5c0f\u5fc3\u89e3\u91cb\u3002",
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
    # 原文：%s 不建議（%s，見下面的黃色提醒）。要保留也可以，論文裡要說明。
    sprintf("%s \u4e0d\u5efa\u8b70\uff08%s\uff0c\u898b\u4e0b\u9762\u7684\u9ec3\u8272\u63d0\u9192\uff09\u3002\u8981\u4fdd\u7559\u4e5f\u53ef\u4ee5\uff0c\u8ad6\u6587\u88e1\u8981\u8aaa\u660e\u3002",
            # 原文：、 | ；
            paste(rl$wave[bad], collapse = "\u3001"), paste(avoid, collapse = "\uff1b"))))
}

# 畫面上的表：比例寫成百分比；沒有波次時不列 wave
testinfo_display <- function(rl) {
  d <- rl |>
    dplyr::mutate(floor = kitsui_pct(.data$floor), ceiling = kitsui_pct(.data$ceiling)) |>
    dplyr::select("wave", "n_items", "n", "floor", "ceiling", "bechger", "error_var", "alpha", "omega",
                  "separation")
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

# 結構效度（單向度）：提醒、表、說明、方法段落
validity_ui <- function(ns, v) {
  if (is.null(v) || nrow(v) == 0) return(NULL)
  issues <- kitsui_validity_issues(v)
  shiny::tagList(
    # 原文：結構效度（單向度）
    shiny::h4("\u7d50\u69cb\u6548\u5ea6\uff08\u55ae\u5411\u5ea6\uff09"),
    if (length(issues) > 0) kitDesign::kit_callout(
      # 原文：沒有達到良好適配的波次： | 、 | 。
      shiny::tags$strong("\u6c92\u6709\u9054\u5230\u826f\u597d\u9069\u914d\u7684\u6ce2\u6b21\uff1a"), paste(issues, collapse = "\u3001"), "\u3002",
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
      # 原文：只用這一波有人作答、而且有兩種以上分數的題。
      "\u53ea\u7528\u9019\u4e00\u6ce2\u6709\u4eba\u4f5c\u7b54\u3001\u800c\u4e14\u6709\u5169\u7a2e\u4ee5\u4e0a\u5206\u6578\u7684\u984c\u3002")),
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
