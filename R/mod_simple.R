# 簡易模式：不用做量尺連結。放上寬格式的作答，選欄位，按「開始計算」，
# 得到題目參數、適配、共同題跨波穩定性、每一列的能力值與分數對照表，附文獻與方法描述。
# 計算都在 pipeline_simple.R；這裡只有畫面。

#' @noRd
mod_simple_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    kitDesign::kit_tab_guide(
      # 原文：不用做量尺連結：放上作答資料，照左邊三步做，
      goal = paste0("\u4e0d\u7528\u505a\u91cf\u5c3a\u9023\u7d50\uff1a\u653e\u4e0a\u4f5c\u7b54\u8cc7\u6599\uff0c\u7167\u5de6\u908a\u4e09\u6b65\u505a\uff0c",
                    # 原文：就得到題目參數、題目適配、共同題跨波穩定性與每個人的能力值，
                    "\u5c31\u5f97\u5230\u984c\u76ee\u53c3\u6578\u3001\u984c\u76ee\u9069\u914d\u3001\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\u8207\u6bcf\u500b\u4eba\u7684\u80fd\u529b\u503c\uff0c",
                    # 原文：每一個判斷都附文獻，還有可以貼進論文的方法描述。
                    "\u6bcf\u4e00\u500b\u5224\u65b7\u90fd\u9644\u6587\u737b\uff0c\u9084\u6709\u53ef\u4ee5\u8cbc\u9032\u8ad6\u6587\u7684\u65b9\u6cd5\u63cf\u8ff0\u3002"),
      steps = c(
        # 原文：放上作答資料：一列是一個人的一次施測，一欄是一題（或先用示範資料試試看）。
        "\u653e\u4e0a\u4f5c\u7b54\u8cc7\u6599\uff1a\u4e00\u5217\u662f\u4e00\u500b\u4eba\u7684\u4e00\u6b21\u65bd\u6e2c\uff0c\u4e00\u6b04\u662f\u4e00\u984c\uff08\u6216\u5148\u7528\u793a\u7bc4\u8cc7\u6599\u8a66\u8a66\u770b\uff09\u3002",
        # 原文：告訴我們哪一欄是 id、哪一欄是波次（只施測一次就不用選）、哪些欄是題目、遺漏值怎麼記。
        "\u544a\u8a34\u6211\u5011\u54ea\u4e00\u6b04\u662f id\u3001\u54ea\u4e00\u6b04\u662f\u6ce2\u6b21\uff08\u53ea\u65bd\u6e2c\u4e00\u6b21\u5c31\u4e0d\u7528\u9078\uff09\u3001\u54ea\u4e9b\u6b04\u662f\u984c\u76ee\u3001\u907a\u6f0f\u503c\u600e\u9ebc\u8a18\u3002",
        # 原文：看右邊的資料檢查：有紅色的問題要先處理；橘色的提醒看過再按「開始計算」。
        "\u770b\u53f3\u908a\u7684\u8cc7\u6599\u6aa2\u67e5\uff1a\u6709\u7d05\u8272\u7684\u554f\u984c\u8981\u5148\u8655\u7406\uff1b\u6a58\u8272\u7684\u63d0\u9192\u770b\u904e\u518d\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\u3002",
        # 原文：從上到下看結果：每一段都有「怎麼看」。最後下載全部結果。
        "\u5f9e\u4e0a\u5230\u4e0b\u770b\u7d50\u679c\uff1a\u6bcf\u4e00\u6bb5\u90fd\u6709\u300c\u600e\u9ebc\u770b\u300d\u3002\u6700\u5f8c\u4e0b\u8f09\u5168\u90e8\u7d50\u679c\u3002"
      ),
      # 原文：題目參數、適配、跨波穩定性、每一列的能力值（可以直接用在成長模式）、
      output = paste0("\u984c\u76ee\u53c3\u6578\u3001\u9069\u914d\u3001\u8de8\u6ce2\u7a69\u5b9a\u6027\u3001\u6bcf\u4e00\u5217\u7684\u80fd\u529b\u503c\uff08\u53ef\u4ee5\u76f4\u63a5\u7528\u5728\u6210\u9577\u6a21\u5f0f\uff09\u3001",
                      # 原文：分數對照表、方法描述與文獻、重現結果的 R 程式。
                      "\u5206\u6578\u5c0d\u7167\u8868\u3001\u65b9\u6cd5\u63cf\u8ff0\u8207\u6587\u737b\u3001\u91cd\u73fe\u7d50\u679c\u7684 R \u7a0b\u5f0f\u3002")
    ),
    kitDesign::kit_detail(
      # 原文：這個模式在做什麼？
      "\u9019\u500b\u6a21\u5f0f\u5728\u505a\u4ec0\u9ebc\uff1f",
      # 原文：例如情緒表達在 G1–G3 有五題，G4 有四題，其中三題四波都有。
      paste0("\u4f8b\u5982\u60c5\u7dd2\u8868\u9054\u5728 G1\u2013G3 \u6709\u4e94\u984c\uff0cG4 \u6709\u56db\u984c\uff0c\u5176\u4e2d\u4e09\u984c\u56db\u6ce2\u90fd\u6709\u3002",
             # 原文：不用只留三題共同題：把四波疊在一起一次估計全部題目的參數，
             "\u4e0d\u7528\u53ea\u7559\u4e09\u984c\u5171\u540c\u984c\uff1a\u628a\u56db\u6ce2\u758a\u5728\u4e00\u8d77\u4e00\u6b21\u4f30\u8a08\u5168\u90e8\u984c\u76ee\u7684\u53c3\u6578\uff0c",
             # 原文：共同題就把四波放在同一把尺上；再用這組參數估每個人每一波的能力值。
             "\u5171\u540c\u984c\u5c31\u628a\u56db\u6ce2\u653e\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\uff1b\u518d\u7528\u9019\u7d44\u53c3\u6578\u4f30\u6bcf\u500b\u4eba\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\u3002",
             # 原文：G1–G3 用五題、G4 用四題，分數仍然可以直接比較。
             "G1\u2013G3 \u7528\u4e94\u984c\u3001G4 \u7528\u56db\u984c\uff0c\u5206\u6578\u4ecd\u7136\u53ef\u4ee5\u76f4\u63a5\u6bd4\u8f03\u3002")
    ),
    bslib::layout_columns(
      col_widths = c(4, 8),
      simple_choices_ui(ns),
      shiny::tagList(
        shiny::uiOutput(ns("check")),
        shiny::uiOutput(ns("design_ui")),
        shiny::uiOutput(ns("status")),
        shiny::uiOutput(ns("results"))
      )
    )
  )
}

# 左欄：1 資料、2 欄位、3 開始計算
simple_choices_ui <- function(ns) {
  shiny::tagList(
    # 原文：1. 放上作答資料
    shiny::h5("1. \u653e\u4e0a\u4f5c\u7b54\u8cc7\u6599"),
    # 原文：示範資料（情緒表達四個波次）
    shiny::radioButtons(ns("source"), NULL, c("\u793a\u7bc4\u8cc7\u6599\uff08\u60c5\u7dd2\u8868\u9054\u56db\u500b\u6ce2\u6b21\uff09" = "demo",
                                              # 原文：上傳檔案
                                              "\u4e0a\u50b3\u6a94\u6848" = "upload")),
    shiny::conditionalPanel(
      "input.source == 'demo'", ns = ns,
      shiny::tags$small(
        class = "kit-hint d-block",
        # 原文：400 個孩子 × 4 個波次（G1–G4）。emo1–emo3 四波都有（共同題）；
        "400 \u500b\u5b69\u5b50 \u00d7 4 \u500b\u6ce2\u6b21\uff08G1\u2013G4\uff09\u3002emo1\u2013emo3 \u56db\u6ce2\u90fd\u6709\uff08\u5171\u540c\u984c\uff09\uff1b",
        # 原文：emo4、emo5 只在 G1–G3；emo6 只在 G4。每題 0、1、2 分。
        "emo4\u3001emo5 \u53ea\u5728 G1\u2013G3\uff1bemo6 \u53ea\u5728 G4\u3002\u6bcf\u984c 0\u30011\u30012 \u5206\u3002",
        # 原文：emo3 在 G4 故意變難，示範「跨波不穩定」長什麼樣子、怎麼處理。
        "emo3 \u5728 G4 \u6545\u610f\u8b8a\u96e3\uff0c\u793a\u7bc4\u300c\u8de8\u6ce2\u4e0d\u7a69\u5b9a\u300d\u9577\u4ec0\u9ebc\u6a23\u5b50\u3001\u600e\u9ebc\u8655\u7406\u3002"
      ),
      shiny::tags$div(class = "kit-downloads", ui_download(ns("dl_demo")))
    ),
    shiny::conditionalPanel(
      "input.source == 'upload'", ns = ns,
      # 原文：資料檔（CSV 或 SAV）
      shiny::fileInput(ns("file"), "\u8cc7\u6599\u6a94\uff08CSV \u6216 SAV\uff09", accept = c(".csv", ".sav", ".zsav"),
                       # 原文：選擇檔案… | 尚未選擇檔案
                       buttonLabel = "\u9078\u64c7\u6a94\u6848\u2026", placeholder = "\u5c1a\u672a\u9078\u64c7\u6a94\u6848"),
      shiny::tags$small(class = "kit-hint d-block",
                        # 原文：格式：一列是一個人的一次施測，一欄是一題；沒有作答的格子留空白。例如：
                        "\u683c\u5f0f\uff1a\u4e00\u5217\u662f\u4e00\u500b\u4eba\u7684\u4e00\u6b21\u65bd\u6e2c\uff0c\u4e00\u6b04\u662f\u4e00\u984c\uff1b\u6c92\u6709\u4f5c\u7b54\u7684\u683c\u5b50\u7559\u7a7a\u767d\u3002\u4f8b\u5982\uff1a"),
      kitDesign::kit_static_table(simple_format_example()),
      shiny::tags$small(
        class = "kit-hint d-block",
        # 原文：計分：分數要是整數，1、2、3、4 或 0、1、2、3 都可以，結果完全一樣；
        "\u8a08\u5206\uff1a\u5206\u6578\u8981\u662f\u6574\u6578\uff0c1\u30012\u30013\u30014 \u6216 0\u30011\u30012\u30013 \u90fd\u53ef\u4ee5\uff0c\u7d50\u679c\u5b8c\u5168\u4e00\u6a23\uff1b",
        # 原文：但全部的題要從同一個分數開始，反向題請先反向計分。
        "\u4f46\u5168\u90e8\u7684\u984c\u8981\u5f9e\u540c\u4e00\u500b\u5206\u6578\u958b\u59cb\uff0c\u53cd\u5411\u984c\u8acb\u5148\u53cd\u5411\u8a08\u5206\u3002",
        # 原文：沒有作答：留空白（不要填 0），或用 9 這類代碼再填在下面的「遺漏值代碼」。
        "\u6c92\u6709\u4f5c\u7b54\uff1a\u7559\u7a7a\u767d\uff08\u4e0d\u8981\u586b 0\uff09\uff0c\u6216\u7528 9 \u9019\u985e\u4ee3\u78bc\u518d\u586b\u5728\u4e0b\u9762\u7684\u300c\u907a\u6f0f\u503c\u4ee3\u78bc\u300d\u3002",
        # 原文：空白不算 0 分，每個人的能力值只用他有作答的題算。
        "\u7a7a\u767d\u4e0d\u7b97 0 \u5206\uff0c\u6bcf\u500b\u4eba\u7684\u80fd\u529b\u503c\u53ea\u7528\u4ed6\u6709\u4f5c\u7b54\u7684\u984c\u7b97\u3002",
        # 原文：Excel 檔請先另存成 CSV；中文欄名、Big5 編碼都可以。
        "Excel \u6a94\u8acb\u5148\u53e6\u5b58\u6210 CSV\uff1b\u4e2d\u6587\u6b04\u540d\u3001Big5 \u7de8\u78bc\u90fd\u53ef\u4ee5\u3002"
      ),
      shiny::uiOutput(ns("upload_info"))
    ),
    # 原文：2. 告訴我們哪一欄是什麼
    shiny::h5("2. \u544a\u8a34\u6211\u5011\u54ea\u4e00\u6b04\u662f\u4ec0\u9ebc"),
    shiny::uiOutput(ns("cols_ui")),
    # 原文：遺漏值代碼（選填） | 例如 9，或 9, 99
    shiny::textInput(ns("missing"), "\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u9078\u586b\uff09", "", placeholder = "\u4f8b\u5982 9\uff0c\u6216 9, 99"),
    shiny::tags$small(class = "kit-hint d-block",
                      # 原文：資料裡用來代表「沒有作答」的數字。這些值會當成空白；空白的格子本來就是遺漏。
                      "\u8cc7\u6599\u88e1\u7528\u4f86\u4ee3\u8868\u300c\u6c92\u6709\u4f5c\u7b54\u300d\u7684\u6578\u5b57\u3002\u9019\u4e9b\u503c\u6703\u7576\u6210\u7a7a\u767d\uff1b\u7a7a\u767d\u7684\u683c\u5b50\u672c\u4f86\u5c31\u662f\u907a\u6f0f\u3002"),
    # 原文：3. 開始計算
    shiny::h5("3. \u958b\u59cb\u8a08\u7b97"),
    shiny::tags$small(class = "kit-hint d-block",
                      # 原文：用部分計分模式一次估計全部的題，一般約幾秒到一分鐘；題目多、缺答又分散時會久很多（右邊會先估計）。
                      "\u7528\u90e8\u5206\u8a08\u5206\u6a21\u5f0f\u4e00\u6b21\u4f30\u8a08\u5168\u90e8\u7684\u984c\uff0c\u4e00\u822c\u7d04\u5e7e\u79d2\u5230\u4e00\u5206\u9418\uff1b\u984c\u76ee\u591a\u3001\u7f3a\u7b54\u53c8\u5206\u6563\u6642\u6703\u4e45\u5f88\u591a\uff08\u53f3\u908a\u6703\u5148\u4f30\u8a08\uff09\u3002"),
    shiny::uiOutput(ns("ready")),
    shiny::tags$small(class = "kit-hint d-block",
                      # 原文：按「開始計算」會從頭算一次（之前的分開估計會取消）。
                      "\u6309\u300c\u958b\u59cb\u8a08\u7b97\u300d\u6703\u5f9e\u982d\u7b97\u4e00\u6b21\uff08\u4e4b\u524d\u7684\u5206\u958b\u4f30\u8a08\u6703\u53d6\u6d88\uff09\u3002"),
    # 原文：開始計算
    kitDesign::kit_button(ns("run"), "\u958b\u59cb\u8a08\u7b97", "primary", disabled = TRUE)
  )
}

# 題目欄的選項：欄名，SPSS 檔有變項標籤時在後面括號加前 20 個字
simple_col_labels <- function(df) {
  purrr::imap_chr(df, \(x, nm) {
    lab <- attr(x, "label", exact = TRUE)
    # 原文：%s（%s）
    if (is.character(lab) && length(lab) == 1 && nzchar(lab)) sprintf("%s\uff08%s\uff09", nm, substr(lab, 1, 20)) else nm
  }) |> unname()
}

# 欄很多時題目欄下面的說明與「勾開頭相同的欄」；有 SPSS 變項標籤時才說括號裡是什麼
simple_many_ui <- function(ns, df) {
  has_label <- any(simple_col_labels(df) != names(df))
  shiny::tagList(
    shiny::tags$small(class = "kit-hint d-block", paste0(
      # 原文：這個檔的欄很多（像是整份問卷），所以沒有先勾。請只勾要分析的量表的題目
      "\u9019\u500b\u6a94\u7684\u6b04\u5f88\u591a\uff08\u50cf\u662f\u6574\u4efd\u554f\u5377\uff09\uff0c\u6240\u4ee5\u6c92\u6709\u5148\u52fe\u3002\u8acb\u53ea\u52fe\u8981\u5206\u6790\u7684\u91cf\u8868\u7684\u984c\u76ee",
      # 原文：（欄名後面括號裡是 SPSS 的變項標籤）
      if (has_label) "\uff08\u6b04\u540d\u5f8c\u9762\u62ec\u865f\u88e1\u662f SPSS \u7684\u8b8a\u9805\u6a19\u7c64\uff09",
      # 原文：。同一個量表的題目欄名開頭相同時（例如 emo1、emo2…），可以在下面一次勾好。
      "\u3002\u540c\u4e00\u500b\u91cf\u8868\u7684\u984c\u76ee\u6b04\u540d\u958b\u982d\u76f8\u540c\u6642\uff08\u4f8b\u5982 emo1\u3001emo2\u2026\uff09\uff0c\u53ef\u4ee5\u5728\u4e0b\u9762\u4e00\u6b21\u52fe\u597d\u3002"
    )),
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-end mt-1",
      # 原文：欄名開頭（例如 emo）
      shiny::div(style = "max-width: 12rem;", shiny::textInput(ns("prefix"), "\u6b04\u540d\u958b\u982d\uff08\u4f8b\u5982 emo\uff09")),
      # 原文：勾開頭是這個的欄
      shiny::div(class = "mb-3", shiny::actionButton(ns("pick_prefix"), "\u52fe\u958b\u982d\u662f\u9019\u500b\u7684\u6b04", class = kitDesign::kit_btn_class())),
      # 原文：全部取消
      shiny::div(class = "mb-3", shiny::actionButton(ns("pick_none"), "\u5168\u90e8\u53d6\u6d88", class = kitDesign::kit_btn_class()))
    )
  )
}

# 欄名以 prefix 開頭、看起來像分數的欄（不含 id、波次欄）
simple_prefix_cols <- function(df, prefix, exclude = character()) {
  prefix <- trimws(prefix %||% "")
  if (!nzchar(prefix)) return(character())
  cols <- setdiff(names(df)[startsWith(names(df), prefix)], exclude)
  cols[purrr::map_lgl(df[cols], kitsui_simple_is_score)]
}

# 上傳格式的小例子
simple_format_example <- function() {
  data.frame(id = c("c001", "c001", "c002"), wave = c("G1", "G4", "G1"),
             emo1 = c("1", "2", "0"), emo4 = c("0", "", "1"), emo6 = c("", "1", ""))
}

#' @noRd
mod_simple_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    demo <- kitsui_simple_demo()
    # 原文：下載示範資料（CSV）
    output$dl_demo_ui <- render_download_csv(session, "dl_demo", "\u4e0b\u8f09\u793a\u7bc4\u8cc7\u6599\uff08CSV\uff09",
                                             \() demo, "emo_demo")

    # 這一次的資料（讀不了時是錯誤訊息）
    raw <- shiny::reactive({
      if (!identical(input$source, "upload")) return(list(data = demo, name = NULL))
      f <- input$file
      # 原文：請選擇資料檔（CSV 或 SAV）。
      if (is.null(f)) return(list(error = "\u8acb\u9078\u64c7\u8cc7\u6599\u6a94\uff08CSV \u6216 SAV\uff09\u3002"))
      r <- tryCatch(read_data_file(f$datapath, f$name),
                    # 原文：讀取資料檔
                    error = \(e) list(error = kit_error_text(e, "\u8b80\u53d6\u8cc7\u6599\u6a94")))
      if (!is.null(r$error)) return(r)
      df <- r$data
      names(df) <- enc2utf8(names(df))
      list(data = df, name = f$name, encoding = r$encoding)
    })
    output$upload_info <- shiny::renderUI({
      r <- raw()
      if (!identical(input$source, "upload") || is.null(input$file)) return(NULL)
      if (!is.null(r$error)) return(kitDesign::kit_status_ui(kitDesign::kit_status("error", r$error)))
      miss <- kitsui_sav_missing_codes(r$data)
      shiny::tagList(
        kitDesign::kit_status_ui(kitDesign::kit_status(
          # 原文：讀進 %s 列、%s 欄。
          "success", sprintf("\u8b80\u9032 %s \u5217\u3001%s \u6b04\u3002", kitDesign::kit_num(nrow(r$data)),
                             kitDesign::kit_num(ncol(r$data)))
        )),
        if (length(miss) > 0) shiny::tags$small(class = "kit-hint d-block", sprintf(
          # 原文：SPSS 檔的值標籤把 %s 標成遺漏（例如「遺漏值」「拒答」），但讀進來仍然是數字。已經填進下面的「遺漏值代碼」；不是遺漏的話請刪掉。
          "SPSS \u6a94\u7684\u503c\u6a19\u7c64\u628a %s \u6a19\u6210\u907a\u6f0f\uff08\u4f8b\u5982\u300c\u907a\u6f0f\u503c\u300d\u300c\u62d2\u7b54\u300d\uff09\uff0c\u4f46\u8b80\u9032\u4f86\u4ecd\u7136\u662f\u6578\u5b57\u3002\u5df2\u7d93\u586b\u9032\u4e0b\u9762\u7684\u300c\u907a\u6f0f\u503c\u4ee3\u78bc\u300d\uff1b\u4e0d\u662f\u907a\u6f0f\u7684\u8a71\u8acb\u522a\u6389\u3002",
          # 原文：、
          paste(utils::head(miss, 8), collapse = "\u3001")))
      )
    })

    # 換資料（換檔、換成示範資料）時清掉上一個檔的遺漏值代碼；SPSS 檔的值標籤標成遺漏的
    # 代碼（90 以上或負的）直接填進去
    shiny::observeEvent(raw(), {
      r <- raw()
      miss <- if (identical(input$source, "upload") && is.null(r$error)) kitsui_sav_missing_codes(r$data)
      shiny::updateTextInput(session, "missing", value = paste(miss, collapse = ", "))
    })

    # 欄位：預設照猜的；換資料時重來
    output$cols_ui <- shiny::renderUI({
      df <- raw()$data
      # 原文：先放上資料。
      if (is.null(df)) return(shiny::tags$p(class = "kit-hint", "\u5148\u653e\u4e0a\u8cc7\u6599\u3002"))
      g <- kitsui_simple_guess(df)
      cols <- names(df)
      shiny::tagList(
        # 原文：哪一欄是 id（每個人的編號）
        shiny::selectInput(ns("id"), "\u54ea\u4e00\u6b04\u662f id\uff08\u6bcf\u500b\u4eba\u7684\u7de8\u865f\uff09", cols, g$id),
        # 原文：哪一欄是波次（年級、時間點）
        shiny::selectInput(ns("wave"), "\u54ea\u4e00\u6b04\u662f\u6ce2\u6b21\uff08\u5e74\u7d1a\u3001\u6642\u9593\u9ede\uff09",
                           # 原文：（沒有：只施測一次）
                           c("\uff08\u6c92\u6709\uff1a\u53ea\u65bd\u6e2c\u4e00\u6b21\uff09" = "", cols), g$wave),
        shiny::uiOutput(ns("order_ui")),
        # 原文：哪些欄是題目
        shiny::checkboxGroupInput(ns("items"), "\u54ea\u4e9b\u6b04\u662f\u984c\u76ee", choiceNames = simple_col_labels(df),
                                  choiceValues = cols, selected = g$items),
        if (isTRUE(g$many)) simple_many_ui(ns, df),
        if (!isTRUE(g$many)) shiny::tags$small(class = "kit-hint d-block",
                          # 原文：已經先勾了看起來像分數的欄（整數）。
                          "\u5df2\u7d93\u5148\u52fe\u4e86\u770b\u8d77\u4f86\u50cf\u5206\u6578\u7684\u6b04\uff08\u6574\u6578\uff09\u3002",
                          # 原文：不是題目的欄（例如總分、性別、年齡）請不要勾。
                          "\u4e0d\u662f\u984c\u76ee\u7684\u6b04\uff08\u4f8b\u5982\u7e3d\u5206\u3001\u6027\u5225\u3001\u5e74\u9f61\uff09\u8acb\u4e0d\u8981\u52fe\u3002")
      )
    })
    # 欄很多時：勾開頭相同的欄（只勾像分數的欄，不動已經勾的）、全部取消
    shiny::observeEvent(input$pick_prefix, {
      df <- shiny::req(raw()$data)
      pick <- simple_prefix_cols(df, input$prefix, c(input$id, input$wave))
      shiny::updateCheckboxGroupInput(session, "items", selected = union(input$items, pick))
    })
    shiny::observeEvent(input$pick_none, shiny::updateCheckboxGroupInput(session, "items", selected = character()))
    # 波次的順序：可以拖曳調整；照這個順序編號 1、2、3…（ability_t1…），成長模式的時間係數是 0、1、2…
    output$order_ui <- shiny::renderUI({
      df <- raw()$data
      w <- input$wave %||% ""
      if (is.null(df) || !nzchar(w) || !w %in% names(df)) return(NULL)
      values <- stats::na.omit(as.character(df[[w]]))
      if (length(unique(values)) > 30) return(NULL)
      order <- kitsui_simple_wave_order(values)
      shiny::tagList(
        # 原文：波次的順序（從早到晚，可以拖曳調整）
        shiny::selectizeInput(ns("wave_order"), "\u6ce2\u6b21\u7684\u9806\u5e8f\uff08\u5f9e\u65e9\u5230\u665a\uff0c\u53ef\u4ee5\u62d6\u66f3\u8abf\u6574\uff09", order, order,
                              multiple = TRUE,
                              options = list(plugins = list("drag_drop", "remove_button"))),
        shiny::tags$small(class = "kit-hint d-block",
                          # 原文：波次照這個順序編號 1、2、3…（能力值的欄是 ability_t1、ability_t2…）；
                          "\u6ce2\u6b21\u7167\u9019\u500b\u9806\u5e8f\u7de8\u865f 1\u30012\u30013\u2026\uff08\u80fd\u529b\u503c\u7684\u6b04\u662f ability_t1\u3001ability_t2\u2026\uff09\uff1b",
                          # 原文：成長模式的時間係數從 0 開始（0、1、2…），截距是第一波。
                          "\u6210\u9577\u6a21\u5f0f\u7684\u6642\u9593\u4fc2\u6578\u5f9e 0 \u958b\u59cb\uff080\u30011\u30012\u2026\uff09\uff0c\u622a\u8ddd\u662f\u7b2c\u4e00\u6ce2\u3002")
      )
    })

    # 整理與檢查（選完停半秒才算）
    picks <- shiny::debounce(shiny::reactive(list(
      id = input$id, wave = input$wave %||% "", items = input$items,
      missing = input$missing %||% "", order = input$wave_order
    )), 500)
    prep <- shiny::reactive({
      r <- raw()
      if (!is.null(r$error) || is.null(r$data)) return(NULL)
      p <- picks()
      if (is.null(p$id)) return(NULL)
      kitsui_simple_prepare(r$data, p$id, p$wave, p$items, p$missing, p$order)
    })
    output$check <- shiny::renderUI({
      p <- prep()
      if (is.null(p)) return(NULL)
      simple_check_ui(ns, p, done = !is.null(result()$res))
    })
    output$design_ui <- shiny::renderUI(simple_design_ui(ns, prep()))
    output$design <- kit_table({
      p <- shiny::req(prep())
      shiny::req(length(p$problems) == 0)
      kitsui_simple_design(p)
    }, digits = 0)
    output$design_plot <- kitsui_render_plot(\() {
      p <- shiny::req(prep())
      shiny::req(length(p$problems) == 0)
      kitsui_static(simple_design_plot(p))
    })

    kitDesign::kit_run_gate(session, output, missing = shiny::reactive({
      r <- raw()
      # 原文：放上資料檔
      if (!is.null(r$error)) return("\u653e\u4e0a\u8cc7\u6599\u6a94")
      p <- prep()
      # 原文：選欄位
      if (is.null(p)) return("\u9078\u6b04\u4f4d")
      # 原文：先處理右邊紅色框裡的問題
      if (length(p$problems) > 0) return("\u5148\u8655\u7406\u53f3\u908a\u7d05\u8272\u6846\u88e1\u7684\u554f\u984c")
      character()
    }))

    # 計算：按「開始計算」才算；資料或欄位變了，舊的結果就拿掉
    result <- shiny::reactiveVal(NULL)
    shiny::observeEvent(prep(), result(NULL), ignoreNULL = FALSE)
    run_with <- function(p, split = list()) {
      # Keeps this run's per-wave reliability and score tables for later exclusions
      cache <- new.env(parent = emptyenv())
      # 原文：計算中…
      res <- shiny::withProgress(message = "\u8a08\u7b97\u4e2d\u2026", value = 0.3, tryCatch(
        kitsui_simple_run(p, split = split, cache = cache),
        error = \(e) list(error = kitsui_simple_error(e))
      ))
      if (!is.null(res$error) && length(split) > 0 && !is.null(result()$res)) {
        # 分開估計失敗：留著原來的結果，上面說明為什麼不行
        old <- result()
        old$split_error <- res$error
        result(old)
        # 原文：分開估計停下來了，結果還是原來的。
        kitsui_after_run("error", "\u5206\u958b\u4f30\u8a08\u505c\u4e0b\u4f86\u4e86\uff0c\u7d50\u679c\u9084\u662f\u539f\u4f86\u7684\u3002")
        return()
      }
      if (!is.null(res$error)) {
        result(list(error = res$error))
        # 原文：計算停下來了，沒有結果。
        kitsui_after_run("error", "\u8a08\u7b97\u505c\u4e0b\u4f86\u4e86\uff0c\u6c92\u6709\u7d50\u679c\u3002")
        return()
      }
      r <- raw()
      result(list(res = res, cache = cache, file = r$name, encoding = r$encoding,
                  id = shiny::isolate(input$id), wave = shiny::isolate(input$wave %||% "")))
      st <- kitsui_simple_status(res)
      kitsui_after_run(st$state, st$message)
    }
    shiny::observeEvent(input$run, {
      p <- prep()
      if (is.null(p) || length(p$problems) > 0) return()
      run_with(p)
    })
    # 標「注意」的題分開估計（全放寬：各波獨立估計），再算一次
    shiny::observeEvent(input$split_run, {
      p <- prep()
      st <- result()$res$stability
      if (is.null(p) || is.null(st)) return()
      items <- input$split_items %||% character()
      # 已經分開估計過的題留著，再加這一次勾的
      split <- result()$res$prep$split %||% list()
      for (it in items) {
        split[[it]] <- "all"
      }
      split <- split[lengths(split) > 0]
      if (length(split) == 0) return()
      run_with(p, split)
    })
    # 自動逐步純化（auto）：逐題放寬漂移最大者直到收斂或達錨題底線，附前後 WLE 相關敏感性檢驗
    shiny::observeEvent(input$split_auto, {
      p <- prep()
      cur <- result()$res
      if (is.null(p) || is.null(cur) || is.null(cur$stability)) return()
      cache <- new.env(parent = emptyenv())
      prog <- shiny::Progress$new(session, min = 0, max = 1)
      on.exit(prog$close(), add = TRUE)
      # 原文：自動逐步純化中…
      prog$set(value = 0.05, message = "\u81ea\u52d5\u9010\u6b65\u7d14\u5316\u4e2d\u2026")
      done_lines <- character()
      on_prog <- function(info) {
        el <- sprintf("%.1f", info$elapsed %||% 0)
        if (identical(info$stage, "start")) {
          prog$set(
            value = 0.08,
            # 原文：自動逐步純化：偵測到 %d 題超標
            message = sprintf("\u81ea\u52d5\u9010\u6b65\u7d14\u5316\uff1a\u5075\u6e2c\u5230 %d \u984c\u8d85\u6a19", info$n_flagged),
            # 原文：準備開始逐輪放寬漂移最大的共同題…
            detail = "\u6e96\u5099\u958b\u59cb\u9010\u8f2a\u653e\u5bec\u6f02\u79fb\u6700\u5927\u7684\u5171\u540c\u984c\u2026"
          )
        } else if (identical(info$stage, "fitting")) {
          frac <- min(0.88, 0.10 + 0.78 * ((info$iter - 0.5) / info$max_est))
          # 原文：目前進度：正在放寬 %s（%.2f logit）並重估 PCM 與跨波穩定性…（已耗時 %s 秒）
          cur_line <- sprintf(
            "\u76ee\u524d\u9032\u5ea6\uff1a\u6b63\u5728\u653e\u5bec %s\uff08%.2f logit\uff09\u4e26\u91cd\u4f30 PCM \u8207\u8de8\u6ce2\u7a69\u5b9a\u6027\u2026\uff08\u5df2\u8017\u6642 %s \u79d2\uff09",
            info$item_id, info$max_abs_diff, el
          )
          recent <- utils::tail(done_lines, 3L)
          det <- paste(c(cur_line, recent), collapse = "\n")
          prog$set(
            value = frac,
            # 原文：自動逐步純化：第 %d 輪（預估最多 %d 輪）
            message = sprintf("\u81ea\u52d5\u9010\u6b65\u7d14\u5316\uff1a\u7b2c %d \u8f2a\uff08\u9810\u4f30\u6700\u591a %d \u8f2a\uff09", info$iter, info$max_est),
            detail = det
          )
        } else if (identical(info$stage, "round_done")) {
          frac <- min(0.90, 0.10 + 0.78 * (info$iter / info$max_est))
          # 原文：• 第 %d 輪完成：放寬 %s（%.2f）→ 剩 %d 題超標（%s 秒）
          done_lines <<- c(done_lines, sprintf(
            "\u2022 \u7b2c %d \u8f2a\u5b8c\u6210\uff1a\u653e\u5bec %s\uff08%.2f\uff09\u2192 \u5269 %d \u984c\u8d85\u6a19\uff08%s \u79d2\uff09",
            info$iter, info$item_id, info$max_abs_diff, info$n_flagged, el
          ))
          prog$set(
            value = frac,
            # 原文：自動逐步純化：第 %d 輪完成（剩 %d 題超標）
            message = sprintf("\u81ea\u52d5\u9010\u6b65\u7d14\u5316\uff1a\u7b2c %d \u8f2a\u5b8c\u6210\uff08\u5269 %d \u984c\u8d85\u6a19\uff09", info$iter, info$n_flagged),
            detail = paste(utils::tail(done_lines, 4L), collapse = "\n")
          )
        } else if (identical(info$stage, "sensitivity")) {
          prog$set(
            value = 0.94,
            # 原文：自動逐步純化：計算敏感性檢驗…
            message = "\u81ea\u52d5\u9010\u6b65\u7d14\u5316\uff1a\u8a08\u7b97\u654f\u611f\u6027\u6aa2\u9a57\u2026",
            # 原文：正在計算純化前後各波 WLE 相關…（已耗時 %s 秒）
            detail = paste(c(
              sprintf("\u6b63\u5728\u8a08\u7b97\u7d14\u5316\u524d\u5f8c\u5404\u6ce2 WLE \u76f8\u95dc\u2026\uff08\u5df2\u8017\u6642 %s \u79d2\uff09", el),
              utils::tail(done_lines, 3L)
            ), collapse = "\n")
          )
        } else if (identical(info$stage, "done")) {
          prog$set(
            value = 1,
            # 原文：自動逐步純化完成（共 %d 輪，耗時 %s 秒）
            message = sprintf("\u81ea\u52d5\u9010\u6b65\u7d14\u5316\u5b8c\u6210\uff08\u5171 %d \u8f2a\uff0c\u8017\u6642 %s \u79d2\uff09", info$iter, el)
          )
        }
      }
      res <- tryCatch(
        kitsui_simple_auto_split(p, res0 = cur, cache = cache, on_progress = on_prog),
        error = \(e) list(error = kitsui_simple_error(e))
      )
      if (!is.null(res$error)) {
        old <- result()
        old$split_error <- res$error
        result(old)
        # 原文：自動逐步純化停下來了，結果還是原來的。
        kitsui_after_run("error", "\u81ea\u52d5\u9010\u6b65\u7d14\u5316\u505c\u4e0b\u4f86\u4e86\uff0c\u7d50\u679c\u9084\u662f\u539f\u4f86\u7684\u3002")
        return()
      }
      r <- raw()
      result(list(res = res, cache = cache, file = r$name, encoding = r$encoding,
                  id = shiny::isolate(input$id), wave = shiny::isolate(input$wave %||% "")))
      st <- kitsui_simple_status(res)
      kitsui_after_run(st$state, st$message)
    })
    # 取消分開估計：用原來的資料重算
    shiny::observeEvent(input$split_reset, {
      p <- prep()
      if (is.null(p) || length(p$problems) > 0) return()
      run_with(p)
    })

    output$status <- shiny::renderUI({
      r <- result()
      if (is.null(r)) return(NULL)
      if (!is.null(r$error)) return(kitDesign::kit_status_ui(kitDesign::kit_status("error", r$error)))
      shiny::tagList(
        if (!is.null(r$split_error)) {
          kitDesign::kit_status_ui(kitDesign::kit_status("error", r$split_error))
        },
        kitDesign::kit_status_ui(kitsui_simple_status(scored()))
      )
    })
    output$results <- shiny::renderUI({
      r <- result()
      if (is.null(r$res)) return(NULL)
      simple_results_ui(ns, r$res)
    })

    # 計分時不用的題（題目參數不變）：預設全部的題都算
    res <- shiny::reactive(shiny::req(result()$res))
    exclude <- shiny::reactive({
      if (!identical(input$score_mode, "exclude")) return(character())
      input$exclude %||% character()
    })
    # Abilities with the items left out. The run already scored with no item left out, so then
    # this is the run itself; otherwise only the fast part (abilities, patterns, wave means).
    scored <- shiny::reactive({
      r <- res()
      ex <- exclude()
      shiny::validate(shiny::need(length(setdiff(r$prep$items, ex)) > 0,
                                  # 原文：至少要留一題來計算能力值。
                                  "\u81f3\u5c11\u8981\u7559\u4e00\u984c\u4f86\u8a08\u7b97\u80fd\u529b\u503c\u3002"))
      if (identical(kitsui_simple_score_x(r$prep, ex)$exclude, r$exclude)) return(r)
      quick <- kitsui_simple_score_quick(r$prep, r, ex)
      r[names(quick)] <- quick
      r[c("table", "reliability")] <- list(NULL)
      r
    })
    # Everything, with the score table and reliability. Slow on large data, so it is
    # read only by what needs it: the score table and method (closed until opened), the code,
    # the zip and the test information tab. Waves and patterns the exclusion does not change
    # come from the run's cache.
    full <- shiny::reactive({
      r <- scored()
      if (!is.null(r$reliability)) return(r)
      # 原文：計算分數對照表與信度中…
      slow <- shiny::withProgress(message = "\u8a08\u7b97\u5206\u6578\u5c0d\u7167\u8868\u8207\u4fe1\u5ea6\u4e2d\u2026",
                                  value = 0.3, kitsui_simple_score_slow(r$prep, r, r, result()$cache))
      r[names(slow)] <- slow
      r
    })
    # 結果的表（畫面上 2 位小數；下載的 CSV 是完整的數字）
    # quick_tables() is what the page shows at once; tables() adds the score table and test information
    quick_tables <- shiny::reactive(simple_tables(scored()))
    tables <- shiny::reactive(simple_tables(full()))
    output$coef <- kit_table(quick_tables()$items)
    output$fit <- kit_table(quick_tables()$fit)
    output$stability <- kit_table(quick_tables()$stability)
    output$stability_steps <- kit_table(quick_tables()$stability_steps)
    output$waves <- kit_table(quick_tables()$waves)
    output$scores <- kit_table(utils::head(quick_tables()$scores, 10))
    output$patterns <- kit_table(quick_tables()$patterns, digits = 0)
    output$table <- kit_table(tables()$table)
    # 靜態圖（看整體就好；數字在旁邊的表）
    output$stability_plot <- kitsui_render_plot(\() kitsui_static(simple_stability_plot(res()$stability)))
    output$wright <- kitsui_render_plot(\() kitsui_static(simple_wright_plot(scored())))
    output$growth <- kitsui_render_plot(\() kitsui_static(simple_growth_plot(scored())))
    output$reliability_note <- shiny::renderUI(simple_reliability_note(scored()$exclude, kitsui_simple_lost_waves(scored())))
    # 成長模式的語法跟著計分（排除題目後整波沒有能力值的波次不放）；不建議放進縱貫模式的波次寫在註解
    output$growth_code <- shiny::renderUI(simple_growth_ui(scored(), res()$reliability))
    output$basis <- shiny::renderUI(simple_basis_ui())
    output$glossary <- shiny::renderUI(simple_glossary_ui())
    output$method <- shiny::renderUI(simple_method_ui(kitsui_simple_method(full())))

    csv <- \(name, label, key) {
      # Only the score table needs the slow part
      from <- if (key == "table") tables else quick_tables
      output[[paste0(name, "_ui")]] <- render_download_csv(session, name, label,
                                                           \() from()[[key]], paste0("simple_", key))
    }
    # 原文：下載題目參數（CSV）
    csv("dl_items", "\u4e0b\u8f09\u984c\u76ee\u53c3\u6578\uff08CSV\uff09", "items")
    # 原文：下載題目適配（CSV）
    csv("dl_fit", "\u4e0b\u8f09\u984c\u76ee\u9069\u914d\uff08CSV\uff09", "fit")
    # 原文：下載跨波穩定性（CSV）
    csv("dl_stability", "\u4e0b\u8f09\u8de8\u6ce2\u7a69\u5b9a\u6027\uff08CSV\uff09", "stability_steps")
    # 原文：下載每人一列的能力值（CSV）
    csv("dl_scores", "\u4e0b\u8f09\u6bcf\u4eba\u4e00\u5217\u7684\u80fd\u529b\u503c\uff08CSV\uff09", "scores")
    # 原文：下載一列一人一波的能力值（CSV）
    csv("dl_scores_long", "\u4e0b\u8f09\u4e00\u5217\u4e00\u4eba\u4e00\u6ce2\u7684\u80fd\u529b\u503c\uff08CSV\uff09", "scores_long")
    # 原文：下載分數對照表（CSV）
    csv("dl_table", "\u4e0b\u8f09\u5206\u6578\u5c0d\u7167\u8868\uff08CSV\uff09", "table")
    output$dl_all_ui <- shiny::renderUI(download_button_ui(
      # 原文：下載全部結果（zip）
      session, "dl_all", "\u4e0b\u8f09\u5168\u90e8\u7d50\u679c\uff08zip\uff09", "simple_results", "zip",
      \(file) simple_write_zip(result(), full(), tables(), demo, file),
      class = kitDesign::kit_btn_class("primary")
    ))

    code_text <- shiny::reactive({
      r <- shiny::req(result())
      kitsui_simple_code(full(), r$file, r$id, r$wave, r$encoding)
    })
    # 原文：kits 版
    output$code <- kitDesign::kit_render_code_panel(\() list("kits \u7248" = code_text()))
    # 給「測驗資訊」分頁：這一次的結果（還沒算、或算不出能力值時是 NULL）
    shiny::reactive(if (is.null(result()$res)) NULL else tryCatch(full(), error = \(e) NULL))
  })
}

# 資料檢查（按「開始計算」之前）：紅色是要先處理的問題；可以算時是一段說明（不是【完成】）與設計圖
simple_check_ui <- function(ns, p, done = FALSE) {
  if (length(p$problems) > 0) {
    return(kitDesign::kit_status_ui(kitDesign::kit_status(
      # 原文：資料還不能計算，請先處理這些問題：
      "error", "\u8cc7\u6599\u9084\u4e0d\u80fd\u8a08\u7b97\uff0c\u8acb\u5148\u8655\u7406\u9019\u4e9b\u554f\u984c\uff1a", warnings = p$problems, notes = p$notes
    )))
  }
  waves <- if (p$has_wave) length(p$waves) else 1
  # 原文：已經計算，結果在下面。 | 還沒有計算，請按左邊的「開始計算」。
  then <- if (done) "\u5df2\u7d93\u8a08\u7b97\uff0c\u7d50\u679c\u5728\u4e0b\u9762\u3002" else "\u9084\u6c92\u6709\u8a08\u7b97\uff0c\u8acb\u6309\u5de6\u908a\u7684\u300c\u958b\u59cb\u8a08\u7b97\u300d\u3002"
  # 原文：可以計算：%s 題、%s 列（%s 人、%s 個波次）。%s
  msg <- sprintf("\u53ef\u4ee5\u8a08\u7b97\uff1a%s \u984c\u3001%s \u5217\uff08%s \u4eba\u3001%s \u500b\u6ce2\u6b21\uff09\u3002%s",
                 length(p$items), kitDesign::kit_num(nrow(p$X)),
                 kitDesign::kit_num(length(unique(p$persons$id))), waves, then)
  list_of <- \(x) if (length(x) > 0) shiny::tags$ul(purrr::map(x, shiny::tags$li))
  kitDesign::kit_callout(
    shiny::tags$strong(msg),
    # 原文：先看過這些提醒：
    if (length(p$warnings) > 0) shiny::tagList(shiny::tags$p("\u5148\u770b\u904e\u9019\u4e9b\u63d0\u9192\uff1a"), list_of(p$warnings)),
    # 原文：已經自動處理：
    if (length(p$notes) > 0) shiny::tagList(shiny::tags$p("\u5df2\u7d93\u81ea\u52d5\u8655\u7406\uff1a"), list_of(p$notes)),
    warn = length(p$warnings) > 0
  )
}

# 設計圖（自己一個 output，只在資料或欄位換了時重畫；重畫時是打開的：
# plotly 畫在收起來、0 寬的區塊裡會出錯，連帶後面的結果都畫不出來）
simple_design_ui <- function(ns, p) {
  if (is.null(p) || length(p$problems) > 0) return(NULL)
  waves <- if (p$has_wave) length(p$waves) else 1
  kitDesign::kit_detail(
      # 原文：設計圖：每個波次有哪些題
      "\u8a2d\u8a08\u5716\uff1a\u6bcf\u500b\u6ce2\u6b21\u6709\u54ea\u4e9b\u984c",
      shiny::tags$p(class = "kit-hint",
                    # 原文：有顏色的格子是那個波次有施測的題，空白是沒有施測。
                    "\u6709\u984f\u8272\u7684\u683c\u5b50\u662f\u90a3\u500b\u6ce2\u6b21\u6709\u65bd\u6e2c\u7684\u984c\uff0c\u7a7a\u767d\u662f\u6c92\u6709\u65bd\u6e2c\u3002",
                    # 原文：顏色（圖例的 Pass）是得分高於最低分的人的比例，越深越多人；題名太長時圖上只寫前 7 個字。
                    "\u984f\u8272\uff08\u5716\u4f8b\u7684 Pass\uff09\u662f\u5f97\u5206\u9ad8\u65bc\u6700\u4f4e\u5206\u7684\u4eba\u7684\u6bd4\u4f8b\uff0c\u8d8a\u6df1\u8d8a\u591a\u4eba\uff1b\u984c\u540d\u592a\u9577\u6642\u5716\u4e0a\u53ea\u5beb\u524d 7 \u500b\u5b57\u3002",
                    # 原文：共同題（每一波都有的題）把各波次接在同一把尺上，最好至少 3 題。
                    "\u5171\u540c\u984c\uff08\u6bcf\u4e00\u6ce2\u90fd\u6709\u7684\u984c\uff09\u628a\u5404\u6ce2\u6b21\u63a5\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\uff0c\u6700\u597d\u81f3\u5c11 3 \u984c\u3002"),
      shiny::plotOutput(ns("design_plot"), height = simple_plot_height(waves, extra = 160)),
      # 原文：每一格的列數
      kitDesign::kit_detail("\u6bcf\u4e00\u683c\u7684\u5217\u6578", shiny::tags$div(class = "kit-table-scroll",
                                                       shiny::tableOutput(ns("design")))),
      open = TRUE
  )
}

# 結果：三段，每一段先說怎麼看；次要的表收在「點開看」裡
simple_results_ui <- function(ns, res) {
  multi <- length(res$prep$waves) > 1
  section <- \(title, how, ...) shiny::tagList(
    shiny::h4(title),
    # 原文：怎麼看：
    shiny::tags$p(class = "kit-hint", shiny::tags$strong("\u600e\u9ebc\u770b\uff1a"), how),
    ...
  )
  scroll <- \(id) shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns(id)))
  downloads <- \(...) shiny::tags$div(class = "kit-downloads", ...)
  shiny::tagList(
    section(
      # 原文：1 題目
      "1 \u984c\u76ee",
      # 原文：Wright map 左邊是每個人每一波的能力值（圖上的 theta），右邊是每一題每一步的門檻
      paste0("Wright map \u5de6\u908a\u662f\u6bcf\u500b\u4eba\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\uff08\u5716\u4e0a\u7684 theta\uff09\uff0c\u53f3\u908a\u662f\u6bcf\u4e00\u984c\u6bcf\u4e00\u6b65\u7684\u9580\u6abb",
             # 原文：（Step 1、Step 2…，見名詞小辭典），單位都是 logit；題名太長時圖上只寫前 7 個字。
             "\uff08Step 1\u3001Step 2\u2026\uff0c\u898b\u540d\u8a5e\u5c0f\u8fad\u5178\uff09\uff0c\u55ae\u4f4d\u90fd\u662f logit\uff1b\u984c\u540d\u592a\u9577\u6642\u5716\u4e0a\u53ea\u5beb\u524d 7 \u500b\u5b57\u3002",
             # 原文：步驟落在大部分人的範圍內，題目就測得到這群人。
             "\u6b65\u9a5f\u843d\u5728\u5927\u90e8\u5206\u4eba\u7684\u7bc4\u570d\u5167\uff0c\u984c\u76ee\u5c31\u6e2c\u5f97\u5230\u9019\u7fa4\u4eba\u3002",
             # 原文：下面的表是題目適配：infit、outfit 在 0.6–1.4 之間算適配（Wright & Linacre, 1994）；
             "\u4e0b\u9762\u7684\u8868\u662f\u984c\u76ee\u9069\u914d\uff1ainfit\u3001outfit \u5728 0.6\u20131.4 \u4e4b\u9593\u7b97\u9069\u914d\uff08Wright & Linacre, 1994\uff09\uff1b",
             # 原文：flag 不是 ok 的題，看看題意是否不清楚或和其他題測的不一樣。
             "flag \u4e0d\u662f ok \u7684\u984c\uff0c\u770b\u770b\u984c\u610f\u662f\u5426\u4e0d\u6e05\u695a\u6216\u548c\u5176\u4ed6\u984c\u6e2c\u7684\u4e0d\u4e00\u6a23\u3002"),
      shiny::plotOutput(ns("wright"), height = "380px"),
      simple_reverse_hint(res),
      scroll("fit"),
      shiny::tags$small(class = "kit-hint d-block",
                        # 原文：n 是用來算適配的列數（滿分和零分的列不算）；pvalue 是平均得分 ÷ 滿分；
                        "n \u662f\u7528\u4f86\u7b97\u9069\u914d\u7684\u5217\u6578\uff08\u6eff\u5206\u548c\u96f6\u5206\u7684\u5217\u4e0d\u7b97\uff09\uff1bpvalue \u662f\u5e73\u5747\u5f97\u5206 \u00f7 \u6eff\u5206\uff1b",
                        # 原文：rir 是這題和其他題總分的相關，太低（例如 < .2）也值得看一下。
                        "rir \u662f\u9019\u984c\u548c\u5176\u4ed6\u984c\u7e3d\u5206\u7684\u76f8\u95dc\uff0c\u592a\u4f4e\uff08\u4f8b\u5982 < .2\uff09\u4e5f\u503c\u5f97\u770b\u4e00\u4e0b\u3002"),
      kitDesign::kit_detail(
        # 原文：題目參數（difficulty、threshold）
        "\u984c\u76ee\u53c3\u6578\uff08difficulty\u3001threshold\uff09",
        shiny::tags$p(class = "kit-hint",
                      # 原文：每一題每一個步驟（從 k−1 分到 k 分）一列。difficulty 越大越難；
                      "\u6bcf\u4e00\u984c\u6bcf\u4e00\u500b\u6b65\u9a5f\uff08\u5f9e k\u22121 \u5206\u5230 k \u5206\uff09\u4e00\u5217\u3002difficulty \u8d8a\u5927\u8d8a\u96e3\uff1b",
                      # 原文：threshold 是能力值到這裡時，一半的人可以得到這個分數以上。
                      "threshold \u662f\u80fd\u529b\u503c\u5230\u9019\u88e1\u6642\uff0c\u4e00\u534a\u7684\u4eba\u53ef\u4ee5\u5f97\u5230\u9019\u500b\u5206\u6578\u4ee5\u4e0a\u3002",
                      # 原文：每一題的參數只有一組，各波次共用。
                      "\u6bcf\u4e00\u984c\u7684\u53c3\u6578\u53ea\u6709\u4e00\u7d44\uff0c\u5404\u6ce2\u6b21\u5171\u7528\u3002"),
        scroll("coef")
      ),
      simple_stability_ui(ns, res),
      downloads(ui_download(ns("dl_items")), ui_download(ns("dl_fit")),
                if (!is.null(res$stability)) ui_download(ns("dl_stability")))
    ),
    section(
      # 原文：2 每個人的能力值
      "2 \u6bcf\u500b\u4eba\u7684\u80fd\u529b\u503c",
      # 原文：圖是各波次能力值的中位數，線段是 P25 到 P75。
      # 原文：「能力值」是 IRT 的叫法，指量表測的那個特質的高低；症狀量表就是症狀的多寡（越高症狀越多）。
      paste0("\u300c\u80fd\u529b\u503c\u300d\u662f IRT \u7684\u53eb\u6cd5\uff0c\u6307\u91cf\u8868\u6e2c\u7684\u90a3\u500b\u7279\u8cea\u7684\u9ad8\u4f4e\uff1b\u75c7\u72c0\u91cf\u8868\u5c31\u662f\u75c7\u72c0\u7684\u591a\u5be1\uff08\u8d8a\u9ad8\u75c7\u72c0\u8d8a\u591a\uff09\u3002",
             if (multi) "\u5716\u662f\u5404\u6ce2\u6b21\u80fd\u529b\u503c\u7684\u4e2d\u4f4d\u6578\uff0c\u7dda\u6bb5\u662f P25 \u5230 P75\u3002" else "",
             # 原文：表是每個人一列：ability_t1、ability_t2… 是每一波的能力值（WLE，Warm, 1989），
             "\u8868\u662f\u6bcf\u500b\u4eba\u4e00\u5217\uff1aability_t1\u3001ability_t2\u2026 \u662f\u6bcf\u4e00\u6ce2\u7684\u80fd\u529b\u503c\uff08WLE\uff0cWarm, 1989\uff09\uff0c",
             # 原文：單位是 logit，t1、t2… 照波次的順序；ability_se_t1… 是標準誤，題目少時比較大，
             "\u55ae\u4f4d\u662f logit\uff0ct1\u3001t2\u2026 \u7167\u6ce2\u6b21\u7684\u9806\u5e8f\uff1bability_se_t1\u2026 \u662f\u6a19\u6e96\u8aa4\uff0c\u984c\u76ee\u5c11\u6642\u6bd4\u8f03\u5927\uff0c",
             # 原文：滿分或零分的人特別大。某一波沒來的人那一欄是空白。各波次做的題不一樣也在同一把尺上，
             "\u6eff\u5206\u6216\u96f6\u5206\u7684\u4eba\u7279\u5225\u5927\u3002\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u90a3\u4e00\u6b04\u662f\u7a7a\u767d\u3002\u5404\u6ce2\u6b21\u505a\u7684\u984c\u4e0d\u4e00\u6a23\u4e5f\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\uff0c",
             # 原文：這張表可以直接拿去跑 SEM（例如 lavaan、Mplus）。畫面只列前 10 人，全部請下載。
             "\u9019\u5f35\u8868\u53ef\u4ee5\u76f4\u63a5\u62ff\u53bb\u8dd1 SEM\uff08\u4f8b\u5982 lavaan\u3001Mplus\uff09\u3002\u756b\u9762\u53ea\u5217\u524d 10 \u4eba\uff0c\u5168\u90e8\u8acb\u4e0b\u8f09\u3002"),
      if (multi) shiny::plotOutput(ns("growth"), height = "320px"),
      simple_reliability_ui(res),
      shiny::uiOutput(ns("reliability_note")),
      simple_exclude_ui(ns, res),
      scroll("scores"),
      downloads(ui_download(ns("dl_scores")), ui_download(ns("dl_scores_long"))),
      shiny::tags$small(class = "kit-hint d-block",
                        # 原文：一列一人一波的版本（scores_long）給多層次模式用。
                        "\u4e00\u5217\u4e00\u4eba\u4e00\u6ce2\u7684\u7248\u672c\uff08scores_long\uff09\u7d66\u591a\u5c64\u6b21\u6a21\u5f0f\u7528\u3002"),
      # 原文：各波次的人數、平均、標準差
      kitDesign::kit_detail("\u5404\u6ce2\u6b21\u7684\u4eba\u6578\u3001\u5e73\u5747\u3001\u6a19\u6e96\u5dee", scroll("waves")),
      kitDesign::kit_detail(
        # 原文：分數對照表（手算總分時查表）
        "\u5206\u6578\u5c0d\u7167\u8868\uff08\u624b\u7b97\u7e3d\u5206\u6642\u67e5\u8868\uff09",
        shiny::tags$p(class = "kit-hint",
                      # 原文：每一種作答組合（做了哪些題）的原始分數 → 能力值。raw_original 是用你資料裡的分數
                      "\u6bcf\u4e00\u7a2e\u4f5c\u7b54\u7d44\u5408\uff08\u505a\u4e86\u54ea\u4e9b\u984c\uff09\u7684\u539f\u59cb\u5206\u6578 \u2192 \u80fd\u529b\u503c\u3002raw_original \u662f\u7528\u4f60\u8cc7\u6599\u88e1\u7684\u5206\u6578",
                      # 原文：加起來的原始總分；手算總分的人可以直接查表得到能力值。
                      "\u52a0\u8d77\u4f86\u7684\u539f\u59cb\u7e3d\u5206\uff1b\u624b\u7b97\u7e3d\u5206\u7684\u4eba\u53ef\u4ee5\u76f4\u63a5\u67e5\u8868\u5f97\u5230\u80fd\u529b\u503c\u3002"),
        scroll("patterns"), scroll("table"),
        downloads(ui_download(ns("dl_table")))
      )
    ),
    # 原文：下載與引用
    shiny::h4("\u4e0b\u8f09\u8207\u5f15\u7528"),
    downloads(ui_download(ns("dl_all"))),
    shiny::tags$small(class = "kit-hint d-block",
                      # 原文：zip 裡有每一張結果表（CSV，含測驗資訊 test_info.csv）、方法描述與文獻（method.txt）、
                      "zip \u88e1\u6709\u6bcf\u4e00\u5f35\u7d50\u679c\u8868\uff08CSV\uff0c\u542b\u6e2c\u9a57\u8cc7\u8a0a test_info.csv\uff09\u3001\u65b9\u6cd5\u63cf\u8ff0\u8207\u6587\u737b\uff08method.txt\uff09\u3001",
                      # 原文：重現結果的 | 程式（ | ）、成長模式的例子（ | ， | 版是 | ）、
                      "\u91cd\u73fe\u7d50\u679c\u7684 R \u7a0b\u5f0f\uff08code.R\uff09\u3001\u6210\u9577\u6a21\u5f0f\u7684\u4f8b\u5b50\uff08growth.R\uff0cMplus \u7248\u662f growth_mplus.R\uff09\u3001",
                      # 原文：SI 的語法（si.R，Mplus 版是 si_mplus.R），
                      "SI \u7684\u8a9e\u6cd5\uff08si.R\uff0cMplus \u7248\u662f si_mplus.R\uff09\uff0c",
                      # 原文：以及說明每個檔案的 README.txt；用示範資料時也附上 emo_demo.csv。
                      "\u4ee5\u53ca\u8aaa\u660e\u6bcf\u500b\u6a94\u6848\u7684 README.txt\uff1b\u7528\u793a\u7bc4\u8cc7\u6599\u6642\u4e5f\u9644\u4e0a emo_demo.csv\u3002"),
    kitDesign::kit_details_row(
      # 原文：判斷依據與文獻
      kitDesign::kit_detail("\u5224\u65b7\u4f9d\u64da\u8207\u6587\u737b", shiny::uiOutput(ns("basis"))),
      kitDesign::kit_detail(
        # 原文：方法描述（可以貼進論文）
        "\u65b9\u6cd5\u63cf\u8ff0\uff08\u53ef\u4ee5\u8cbc\u9032\u8ad6\u6587\uff09",
        shiny::tags$p(class = "kit-hint",
                      # 原文：裡面的人數、題數、範圍和檢定值都是用你這一次的資料算的，可以直接貼；
                      "\u88e1\u9762\u7684\u4eba\u6578\u3001\u984c\u6578\u3001\u7bc4\u570d\u548c\u6aa2\u5b9a\u503c\u90fd\u662f\u7528\u4f60\u9019\u4e00\u6b21\u7684\u8cc7\u6599\u7b97\u7684\uff0c\u53ef\u4ee5\u76f4\u63a5\u8cbc\uff1b",
                      # 原文：換了資料或處理方式（分開估計、計分時排除），這一段會跟著改。
                      "\u63db\u4e86\u8cc7\u6599\u6216\u8655\u7406\u65b9\u5f0f\uff08\u5206\u958b\u4f30\u8a08\u3001\u8a08\u5206\u6642\u6392\u9664\uff09\uff0c\u9019\u4e00\u6bb5\u6703\u8ddf\u8457\u6539\u3002"),
        shiny::uiOutput(ns("method"))
      ),
      kitDesign::kit_code_panel(ns("code"))
    ),
    if (multi) kitDesign::kit_detail(
      # 原文：接下來：成長模式（lavaan／Mplus）
      "\u63a5\u4e0b\u4f86\uff1a\u6210\u9577\u6a21\u5f0f\uff08lavaan\uff0fMplus\uff09",
      shiny::tags$p(class = "kit-hint", paste0(
        # 原文：下載「每人一列的能力值」（scores.csv），用 lavaan 的潛在成長模式（growth()）分析。
        "\u4e0b\u8f09\u300c\u6bcf\u4eba\u4e00\u5217\u7684\u80fd\u529b\u503c\u300d\uff08scores.csv\uff09\uff0c\u7528 lavaan \u7684\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff08growth()\uff09\u5206\u6790\u3002",
        # 原文：時間的係數是 0、1、2…：截距 i 是第一波的平均能力值，斜率 s 是每一波的平均成長。
        "\u6642\u9593\u7684\u4fc2\u6578\u662f 0\u30011\u30012\u2026\uff1a\u622a\u8ddd i \u662f\u7b2c\u4e00\u6ce2\u7684\u5e73\u5747\u80fd\u529b\u503c\uff0c\u659c\u7387 s \u662f\u6bcf\u4e00\u6ce2\u7684\u5e73\u5747\u6210\u9577\u3002",
        # 原文：某一波沒來的人照樣放進來（missing = \"fiml\"）。能力值的單位是 logit：
        "\u67d0\u4e00\u6ce2\u6c92\u4f86\u7684\u4eba\u7167\u6a23\u653e\u9032\u4f86\uff08missing = \"fiml\"\uff09\u3002\u80fd\u529b\u503c\u7684\u55ae\u4f4d\u662f logit\uff1a",
        # 原文：例如每一波平均成長 0.5 logit、各波的標準差約 1.2，就是每一波成長約 0.4 個標準差。
        "\u4f8b\u5982\u6bcf\u4e00\u6ce2\u5e73\u5747\u6210\u9577 0.5 logit\u3001\u5404\u6ce2\u7684\u6a19\u6e96\u5dee\u7d04 1.2\uff0c\u5c31\u662f\u6bcf\u4e00\u6ce2\u6210\u9577\u7d04 0.4 \u500b\u6a19\u6e96\u5dee\u3002",
        # 原文：把能力值當預測變項時（例如前一波預測後一波），
        "\u628a\u80fd\u529b\u503c\u7576\u9810\u6e2c\u8b8a\u9805\u6642\uff08\u4f8b\u5982\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff09\uff0c",
        # 原文：用「測驗資訊」分頁的單指標信度校正（SI）語法。
        "\u7528\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\u7684\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u8a9e\u6cd5\u3002",
        # 原文：要加性別這類其他變項時，用 id 合併：
        "\u8981\u52a0\u6027\u5225\u9019\u985e\u5176\u4ed6\u8b8a\u9805\u6642\uff0c\u7528 id \u5408\u4f75\uff1a",
        # 原文：dplyr::left_join(scores, dplyr::distinct(你的資料, id, 性別), by = \"id\")。
        "dplyr::left_join(scores, dplyr::distinct(\u4f60\u7684\u8cc7\u6599, id, \u6027\u5225), by = \"id\")\u3002"
      )),
      lgm_read_hint(),
      shiny::uiOutput(ns("growth_code"))
    ),
    # 原文：名詞小辭典
    kitDesign::kit_detail("\u540d\u8a5e\u5c0f\u8fad\u5178", shiny::uiOutput(ns("glossary")))
  )
}

# 共同題跨波穩定性：有題標「注意」（或已經分開估計過）時攤開提示；全部通過時收起來
simple_stability_ui <- function(ns, res) {
  st <- res$stability
  if (is.null(st)) return(NULL)
  scroll <- \(id) shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns(id)))
  # 收起來的區塊裡只放表：plotly 畫在收起來（0 寬）的區塊會出錯
  tables <- shiny::tagList(
    shiny::tags$p(class = "kit-hint", kitsui_simple_stability_text(st)),
    scroll("stability"),
    # 原文：附帶檢視：每一對波次、每個門檻（步驟）的差異
    kitDesign::kit_detail("\u9644\u5e36\u6aa2\u8996\uff1a\u6bcf\u4e00\u5c0d\u6ce2\u6b21\u3001\u6bcf\u500b\u9580\u6abb\uff08\u6b65\u9a5f\uff09\u7684\u5dee\u7570", scroll("stability_steps"))
  )
  if (length(st$flagged) == 0 && length(res$prep$split) == 0) {
    # 原文：共同題跨波穩定性：沒有一題標「注意」（點開看細節）
    return(kitDesign::kit_detail("\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff1a\u6c92\u6709\u4e00\u984c\u6a19\u300c\u6ce8\u610f\u300d\uff08\u9ede\u958b\u770b\u7d30\u7bc0\uff09", tables))
  }
  shiny::tagList(
    # 原文：共同題跨波穩定性
    shiny::h5("\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027"),
    shiny::plotOutput(ns("stability_plot"), height = simple_plot_height(nrow(st$items))),
    shiny::tags$small(class = "kit-hint d-block",
                      # 原文：圖例：pass 是「通過」，check 是「注意」，unclear 是「無法判斷」（差異大但不顯著）。
                      "\u5716\u4f8b\uff1apass \u662f\u300c\u901a\u904e\u300d\uff0ccheck \u662f\u300c\u6ce8\u610f\u300d\uff0cunclear \u662f\u300c\u7121\u6cd5\u5224\u65b7\u300d\uff08\u5dee\u7570\u5927\u4f46\u4e0d\u986f\u8457\uff09\u3002"),
    simple_split_ui(ns, res),
    # 原文：穩定性的細節：每一題的差異
    kitDesign::kit_detail("\u7a69\u5b9a\u6027\u7684\u7d30\u7bc0\uff1a\u6bcf\u4e00\u984c\u7684\u5dee\u7570", tables, open = length(st$flagged) > 0)
  )
}

# 一列一格的橫向圖：高度跟著列數
simple_plot_height <- function(n, extra = 0) {
  paste0(150 + extra + 40 * max(n, 1), "px")
}

# The reliability above is the run's (all items). With items left out, say so in one line:
# the test information tab recomputes it when opened.
simple_reliability_note <- function(exclude, lost = character()) {
  if (length(exclude) == 0) return(NULL)
  shiny::tags$p(class = "kit-hint", paste0(
    # 原文：上面的信度是計分時排除題目之前（全部的題）算的。排除 %s 之後的信度在「測驗資訊」分頁，
    sprintf("\u4e0a\u9762\u7684\u4fe1\u5ea6\u662f\u8a08\u5206\u6642\u6392\u9664\u984c\u76ee\u4e4b\u524d\uff08\u5168\u90e8\u7684\u984c\uff09\u7b97\u7684\u3002\u6392\u9664 %s \u4e4b\u5f8c\u7684\u4fe1\u5ea6\u5728\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\uff0c",
            # 原文：、
            paste(exclude, collapse = "\u3001")),
    # 原文：打開那一頁時才重算；資料大時要等幾分鐘。
    "\u6253\u958b\u90a3\u4e00\u9801\u6642\u624d\u91cd\u7b97\uff1b\u8cc7\u6599\u5927\u6642\u8981\u7b49\u5e7e\u5206\u9418\u3002",
    # 原文：排除後 %s 沒有能力值，上面關於 %s 的提醒不再適用。
    if (length(lost) > 0) sprintf("\u6392\u9664\u5f8c %s \u6c92\u6709\u80fd\u529b\u503c\uff0c\u4e0a\u9762\u95dc\u65bc %s \u7684\u63d0\u9192\u4e0d\u518d\u9069\u7528\u3002",
                                  # 原文：、 | 、
                                  paste(lost, collapse = "\u3001"), paste(lost, collapse = "\u3001"))))
}

# 成長模式：growth.R 與方法段落（照有能力值的波次；不建議放進縱貫模式的波次寫在註解與一句提醒）
simple_growth_ui <- function(res, rl = res$reliability) {
  times <- sort(unique(res$scores$time))
  avoid <- kitsui_simple_growth_avoid(rl)
  avoid <- avoid[names(avoid) %in% paste0("ability_t", times)]
  avoid_wave <- rl$wave[match(names(avoid), paste0("ability_t", rl$time))]
  avoid_wave <- ifelse(is.na(avoid_wave) | !nzchar(avoid_wave), names(avoid), avoid_wave)
  shiny::tagList(
    if (length(avoid) > 0) shiny::tags$p(class = "kit-hint", sprintf(paste0(
      # 原文：照樣放了所有的波次，但 | 不建議放進縱貫模式（原因見上面的提醒），註解裡寫了怎麼拿掉。
      "growth.R \u7167\u6a23\u653e\u4e86\u6240\u6709\u7684\u6ce2\u6b21\uff0c\u4f46 %s \u4e0d\u5efa\u8b70\u653e\u9032\u7e31\u8cab\u6a21\u5f0f\uff08\u539f\u56e0\u898b\u4e0a\u9762\u7684\u63d0\u9192\uff09\uff0c\u8a3b\u89e3\u88e1\u5beb\u4e86\u600e\u9ebc\u62ff\u6389\u3002",
      # 原文：要不要排除由你決定，論文裡要說明。 | 、
      "\u8981\u4e0d\u8981\u6392\u9664\u7531\u4f60\u6c7a\u5b9a\uff0c\u8ad6\u6587\u88e1\u8981\u8aaa\u660e\u3002"), paste(avoid_wave, collapse = "\u3001"))),
    kitDesign::kit_code(kitsui_simple_growth_code(times = times, avoid = avoid), label = "growth.R"),
    mplus_detail_ui(kitsui_simple_growth_mplus(times, avoid), "growth.R", "growth_mplus.R", short = "T1"),
    # 原文：方法段落範本（用了 growth.R 或 growth_mplus.R 才貼；用 Mplus 時，把「R 套件 lavaan（Rosseel, 2012）」換成「Mplus」）
    shiny::tags$p(shiny::tags$strong("\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\uff08\u7528\u4e86 growth.R \u6216 growth_mplus.R \u624d\u8cbc\uff1b\u7528 Mplus \u6642\uff0c\u628a\u300cR \u5957\u4ef6 lavaan\uff08Rosseel, 2012\uff09\u300d\u63db\u6210\u300cMplus\u300d\uff09")),
    simple_method_ui(kitsui_simple_growth_method(times = times))
  )
}

# 信度與地板、天花板在「測驗資訊」分頁：這裡一句話指過去；有波次要注意時用橘色框
simple_reliability_ui <- function(res) {
  rl <- res$reliability
  r2 <- \(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))
  m <- rl$ability_rel[!is.na(rl$ability_rel)]
  # 和常用的 .70 比（Nunnally & Bernstein, 1994；在測驗資訊的名詞小辭典）
  # 原文：，都低於常用的 | ，有的低於常用的
  low <- if (length(m) > 0 && all(m < .70)) "\uff0c\u90fd\u4f4e\u65bc\u5e38\u7528\u7684 .70" else if (any(m < .70)) "\uff0c\u6709\u7684\u4f4e\u65bc\u5e38\u7528\u7684 .70" else ""
  # 原文：（ | 信度 | ）
  rng <- if (length(m) == 0) "" else if (length(m) == 1) sprintf("\uff08\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6 %s%s\uff09", r2(m), low) else
    # 原文：（各波次的 | 信度 | 到 | ）
    sprintf("\uff08\u5404\u6ce2\u6b21\u7684\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6 %s \u5230 %s%s\uff09", r2(min(m)), r2(max(m)), low)
  # 5% 一級只在測驗資訊分頁提醒（很常見；這裡只列要小心的）
  # 多數波次都超過 15% 時是量表的特性，只在測驗資訊分頁說明（見 kitsui_extreme_scale_wide()）
  issues <- unlist(kitsui_testinfo_issues(rl)[c(if (!kitsui_extreme_scale_wide(rl)) "extreme", "few", "low")])
  if (length(issues) == 0) {
    return(shiny::tags$p(class = "kit-hint",
                         # 原文：信度、0 分與滿分的比例（地板、天花板）見「測驗資訊」分頁 | 。
                         paste0("\u4fe1\u5ea6\u30010 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\uff08\u5730\u677f\u3001\u5929\u82b1\u677f\uff09\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801", rng, "\u3002")))
  }
  kitDesign::kit_callout(
    # 原文：有波次要注意： | 、
    shiny::tags$strong("\u6709\u6ce2\u6b21\u8981\u6ce8\u610f\uff1a"),
    # 原文：、 | 。這些波次的個人分數要小心解釋。細節見「測驗資訊」分頁 | 。
    paste0(paste(issues, collapse = "\u3001"), "\u3002\u9019\u4e9b\u6ce2\u6b21\u7684\u500b\u4eba\u5206\u6578\u8981\u5c0f\u5fc3\u89e3\u91cb\u3002\u7d30\u7bc0\u898b\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801", rng, "\u3002"),
    warn = TRUE
  )
}

# 和其他題總分負相關的題：多半是反向題沒有反向計分
simple_reverse_hint <- function(res) {
  f <- res$fit
  if (is.null(f$rir)) return(NULL)
  neg <- f$item_id[!is.na(f$rir) & f$rir < 0]
  if (length(neg) == 0) return(NULL)
  kitDesign::kit_callout(
    # 原文：%s 和其他題的總分是負相關（rir 小於 0）： | 、
    shiny::tags$strong(sprintf("%s \u548c\u5176\u4ed6\u984c\u7684\u7e3d\u5206\u662f\u8ca0\u76f8\u95dc\uff08rir \u5c0f\u65bc 0\uff09\uff1a", paste(neg, collapse = "\u3001"))),
    # 原文：多半是反向題沒有反向計分。反向計分後重新上傳（例如 1–5 分的題，新分數 = 6 − 原分數）；不是反向題的話，看看題意。
    "\u591a\u534a\u662f\u53cd\u5411\u984c\u6c92\u6709\u53cd\u5411\u8a08\u5206\u3002\u53cd\u5411\u8a08\u5206\u5f8c\u91cd\u65b0\u4e0a\u50b3\uff08\u4f8b\u5982 1\u20135 \u5206\u7684\u984c\uff0c\u65b0\u5206\u6578 = 6 \u2212 \u539f\u5206\u6578\uff09\uff1b\u4e0d\u662f\u53cd\u5411\u984c\u7684\u8a71\uff0c\u770b\u770b\u984c\u610f\u3002",
    warn = TRUE
  )
}

# 標「注意」的題怎麼處理：分開估計（建議）、計分時排除、保留
# 輸入的 id 用題目的序號（split_w_1…），不用題名：題名可能是中文的整句
simple_split_ui <- function(ns, res) {
  st <- res$stability
  done <- res$prep$split
  auto_box <- if (!is.null(res$auto_split)) {
    au <- res$auto_split
    reason_zh <- switch(
      au$stop_reason,
      # 原文：已收斂：剩餘共同題皆在 0.64 logit 標準內。
      converged = "\u5df2\u6536\u6582\uff1a\u5269\u9918\u5171\u540c\u984c\u7686\u5728 0.64 logit \u6a19\u6e96\u5167\u3002",
      # 原文：已達錨題底線（再放寬會破壞跨波連結或共同題少於 2 題），故停在此輪。
      anchor_limit = "\u5df2\u9054\u9328\u984c\u5e95\u7dda\uff08\u518d\u653e\u5bec\u6703\u7834\u58de\u8de8\u6ce2\u9023\u7d50\u6216\u5171\u540c\u984c\u5c11\u65bc 2 \u984c\uff09\uff0c\u6545\u505c\u5728\u6b64\u8f2a\u3002",
      # 原文：再放寬時估計無法收斂，故停在前一輪。
      estimation_limit = "\u518d\u653e\u5bec\u6642\u4f30\u8a08\u7121\u6cd5\u6536\u6582\uff0c\u6545\u505c\u5728\u524d\u4e00\u8f2a\u3002",
      # 原文：已達最大迭代輪數上限。
      "\u5df2\u9054\u6700\u5927\u8fed\u4ee3\u8f2a\u6578\u4e0a\u9650\u3002"
    )
    sens_zh <- if (is.finite(au$min_r) && is.finite(au$max_r)) {
      # 原文：敏感性檢驗：與純化前相比，各波能力值（WLE）相關為 r = %.4f–%.4f。
      sprintf("\u654f\u611f\u6027\u6aa2\u9a57\uff1a\u8207\u7d14\u5316\u524d\u76f8\u6bd4\uff0c\u5404\u6ce2\u80fd\u529b\u503c\uff08WLE\uff09\u76f8\u95dc\u70ba r = %.4f\u2013%.4f\u3002",
              au$min_r, au$max_r)
    } else ""
    trace_zh <- if (is.data.frame(au$history) && nrow(au$history) > 0) {
      steps <- sprintf(
        # 原文：第 %d 輪 %s (%.2f) → 剩 %d 題
        "\u7b2c %d \u8f2a %s (%.2f) \u2192 \u5269 %d \u984c",
        au$history$round, au$history$item_id, au$history$max_abs_diff, au$history$n_flagged_after
      )
      # 原文：純化軌跡： | ；
      shiny::tags$small(class = "kit-hint d-block mb-1", paste0("\u7d14\u5316\u8ecc\u8de1\uff1a", paste(steps, collapse = "\uff1b"), "\u3002"))
    }
    shiny::tagList(
      shiny::tags$p(
        # 原文：自動逐步純化（共 %d 輪）：
        shiny::tags$strong(sprintf("\u81ea\u52d5\u9010\u6b65\u7d14\u5316\uff08\u5171 %d \u8f2a\uff09\uff1a", au$rounds)),
        reason_zh, " ", sens_zh
      ),
      trace_zh
    )
  }
  undo <- if (length(done) > 0 || !is.null(auto_box)) shiny::tagList(
    auto_box,
    if (length(done) > 0) shiny::tags$p(
      # 原文：已經分開估計：
      shiny::tags$strong("\u5df2\u7d93\u5206\u958b\u4f30\u8a08\uff1a"),
      paste(kitsui_simple_split_text(res$prep), collapse = " "),
      # 原文：所以題數變成 %d 題（分出來的題算另一題）。
      sprintf("\u6240\u4ee5\u984c\u6578\u8b8a\u6210 %d \u984c\uff08\u5206\u51fa\u4f86\u7684\u984c\u7b97\u53e6\u4e00\u984c\uff09\u3002", length(res$prep$items))
    ),
    # 原文：取消分開估計，回到原來的結果
    if (length(done) > 0) kitDesign::kit_button(ns("split_reset"), "\u53d6\u6d88\u5206\u958b\u4f30\u8a08\uff0c\u56de\u5230\u539f\u4f86\u7684\u7d50\u679c", "secondary")
  )
  if (length(st$flagged) == 0 && length(done) == 0) return(NULL)
  if (length(st$flagged) == 0) {
    # 原文：分開估計後，沒有一題標「注意」。
    return(kitDesign::kit_callout(undo, "\u5206\u958b\u4f30\u8a08\u5f8c\uff0c\u6c92\u6709\u4e00\u984c\u6a19\u300c\u6ce8\u610f\u300d\u3002"))
  }
  items <- st$flagged
  suggest <- purrr::map(stats::setNames(items, items), \(it) kitsui_simple_split_suggest(st, it))
  can_connect <- purrr::imap_lgl(suggest, \(w, it) kitsui_simple_split_ok(res$prep, it, w))
  left <- purrr::imap(suggest, \(w, it) kitsui_simple_split_common(res$prep, it, w))
  ok <- lengths(suggest) > 0 & can_connect & (if (length(res$prep$common) > 0) lengths(left) >= 2 else TRUE)
  blocked <- items[!ok]
  # 不能分開的原因：每題各自說（分開後接不起來或分數有缺漏，或共同題太少）
  why_blocked <- purrr::map_chr(blocked, \(it) if (!isTRUE(can_connect[[it]]))
    # 原文：%s（分開之後各波次接不起來或某波次分數類別有缺漏）
    sprintf("%s\uff08\u5206\u958b\u4e4b\u5f8c\u5404\u6ce2\u6b21\u63a5\u4e0d\u8d77\u4f86\u6216\u67d0\u6ce2\u6b21\u5206\u6578\u985e\u5225\u6709\u7f3a\u6f0f\uff09", it) else
    # 原文：%s（分開之後共同題少於 2 題，各波次接不穩）
    sprintf("%s\uff08\u5206\u958b\u4e4b\u5f8c\u5171\u540c\u984c\u5c11\u65bc 2 \u984c\uff0c\u5404\u6ce2\u6b21\u63a5\u4e0d\u7a69\uff09", it))
  # 很多題都在同一波標「注意」：可能是這一波整體不同，不是個別題目的問題
  pairs <- st$steps[st$steps$flag & st$steps$item_id %in% items, c("item_id", "group_1", "group_2")]
  # 每題標「注意」的那幾對裡最常出現的波次（同樣多時都算），再數每一波是幾題的「最常出現」
  top <- purrr::map(unique(pairs$item_id), \(it) {
    n <- table(unlist(pairs[pairs$item_id == it, c("group_1", "group_2")]))
    names(n)[n == max(n)]
  })
  per_wave <- purrr::map_int(st$waves, \(w) sum(purrr::map_lgl(top, \(x) w %in% x)))
  wide <- st$waves[per_wave >= max(3, length(res$prep$items) / 2)]
  # 預設只勾差異最大、而且分開後還有 2 題以上共同題的那一題
  size <- st$items$max_abs_diff[match(items, st$items$item_id)]
  first <- if (any(ok)) items[ok][which.max(size[ok])] else character()
  kitDesign::kit_callout(
    undo,
    # 原文：怎麼處理標「注意」的題
    shiny::tags$strong("\u600e\u9ebc\u8655\u7406\u6a19\u300c\u6ce8\u610f\u300d\u7684\u984c"),
    shiny::tags$ol(
      # 原文：自動逐步純化：
      shiny::tags$li(shiny::tags$strong("\u81ea\u52d5\u9010\u6b65\u7d14\u5316\uff1a"),
                     # 原文：系統每輪自動將漂移最大的一題拆成各波獨立估計（若某波無 0 分會自動重歸 0）並重估量尺，直到剩餘共同題皆收斂或觸及錨題底線，並回報純化前後 WLE 相關（敏感性檢驗）。
                     "\u7cfb\u7d71\u6bcf\u8f2a\u81ea\u52d5\u5c07\u6f02\u79fb\u6700\u5927\u7684\u4e00\u984c\u62c6\u6210\u5404\u6ce2\u7368\u7acb\u4f30\u8a08\uff08\u82e5\u67d0\u6ce2\u7121 0 \u5206\u6703\u81ea\u52d5\u91cd\u6b78 0\uff09\u4e26\u91cd\u4f30\u91cf\u5c3a\uff0c\u76f4\u5230\u5269\u9918\u5171\u540c\u984c\u7686\u6536\u6582\u6216\u89f8\u53ca\u9328\u984c\u5e95\u7dda\uff0c\u4e26\u56de\u5831\u7d14\u5316\u524d\u5f8c WLE \u76f8\u95dc\uff08\u654f\u611f\u6027\u6aa2\u9a57\uff09\u3002",
                     # 原文：若想自行挑選特定題目，也可展開下方「手動逐步純化（選備）」。依據：Woods (2009)、Kolen & Brennan (2014)、Kopf et al. (2015)。
                     "\u82e5\u60f3\u81ea\u884c\u6311\u9078\u7279\u5b9a\u984c\u76ee\uff0c\u4e5f\u53ef\u5c55\u958b\u4e0b\u65b9\u300c\u624b\u52d5\u9010\u6b65\u7d14\u5316\uff08\u9078\u5099\uff09\u300d\u3002\u4f9d\u64da\uff1aWoods (2009)\u3001Kolen & Brennan (2014)\u3001Kopf et al. (2015)\u3002"),
      # 原文：計分時排除：
      shiny::tags$li(shiny::tags$strong("\u8a08\u5206\u6642\u6392\u9664\uff1a"),
                     # 原文：在「2 每個人的能力值」選「排除某些題」。這題仍然用來接尺，
                     "\u5728\u300c2 \u6bcf\u500b\u4eba\u7684\u80fd\u529b\u503c\u300d\u9078\u300c\u6392\u9664\u67d0\u4e9b\u984c\u300d\u3002\u9019\u984c\u4ecd\u7136\u7528\u4f86\u63a5\u5c3a\uff0c",
                     # 原文：只是不算進個人分數，所以不能修正接尺的偏差；適合題目本身有問題、不想用來計分時。
                     "\u53ea\u662f\u4e0d\u7b97\u9032\u500b\u4eba\u5206\u6578\uff0c\u6240\u4ee5\u4e0d\u80fd\u4fee\u6b63\u63a5\u5c3a\u7684\u504f\u5dee\uff1b\u9069\u5408\u984c\u76ee\u672c\u8eab\u6709\u554f\u984c\u3001\u4e0d\u60f3\u7528\u4f86\u8a08\u5206\u6642\u3002"),
      # 原文：保留： | 不改，在報告說明這題跨波不穩定。
      shiny::tags$li(shiny::tags$strong("\u4fdd\u7559\uff1a"), "\u4e0d\u6539\uff0c\u5728\u5831\u544a\u8aaa\u660e\u9019\u984c\u8de8\u6ce2\u4e0d\u7a69\u5b9a\u3002")
    ),
    if (length(wide) > 0) shiny::tags$p(shiny::tags$strong(sprintf(
      # 原文：%s 有很多題都標「注意」：可能是這一波整體不同（例如施測方式、年齡、題本版本），不是個別題目的問題。先確認這一波怎麼施測的，再決定要不要分開估計；把每一題都分開，這一波就接不上其他波次了。
      "%s \u6709\u5f88\u591a\u984c\u90fd\u6a19\u300c\u6ce8\u610f\u300d\uff1a\u53ef\u80fd\u662f\u9019\u4e00\u6ce2\u6574\u9ad4\u4e0d\u540c\uff08\u4f8b\u5982\u65bd\u6e2c\u65b9\u5f0f\u3001\u5e74\u9f61\u3001\u984c\u672c\u7248\u672c\uff09\uff0c\u4e0d\u662f\u500b\u5225\u984c\u76ee\u7684\u554f\u984c\u3002\u5148\u78ba\u8a8d\u9019\u4e00\u6ce2\u600e\u9ebc\u65bd\u6e2c\u7684\uff0c\u518d\u6c7a\u5b9a\u8981\u4e0d\u8981\u5206\u958b\u4f30\u8a08\uff1b\u628a\u6bcf\u4e00\u984c\u90fd\u5206\u958b\uff0c\u9019\u4e00\u6ce2\u5c31\u63a5\u4e0d\u4e0a\u5176\u4ed6\u6ce2\u6b21\u4e86\u3002",
      # 原文：、
      paste(wide, collapse = "\u3001")))),
    if (length(blocked) > 0) shiny::tags$p(shiny::tags$strong(paste0(
      # 原文：不建議分開估計： | ；
      "\u4e0d\u5efa\u8b70\u5206\u958b\u4f30\u8a08\uff1a", paste(why_blocked, collapse = "\uff1b"),
      # 原文：。建議選「保留」，並在報告說明這題跨波不穩定。
      "\u3002\u5efa\u8b70\u9078\u300c\u4fdd\u7559\u300d\uff0c\u4e26\u5728\u5831\u544a\u8aaa\u660e\u9019\u984c\u8de8\u6ce2\u4e0d\u7a69\u5b9a\u3002"))),
    shiny::tags$div(
      class = "mt-2",
      # 原文：自動逐步純化
      kitDesign::kit_button(ns("split_auto"), "\u81ea\u52d5\u9010\u6b65\u7d14\u5316", "primary"),
      shiny::tags$small(
        class = "kit-hint d-block mt-1",
        # 原文：執行中右下角會即時顯示目前輪次、正在放寬的題目與經過秒數；完成後方法描述與 R 程式也會自動更新。
        "\u57f7\u884c\u4e2d\u53f3\u4e0b\u89d2\u6703\u5373\u6642\u986f\u793a\u76ee\u524d\u8f2a\u6b21\u3001\u6b63\u5728\u653e\u5bec\u7684\u984c\u76ee\u8207\u7d93\u904e\u79d2\u6578\uff1b\u5b8c\u6210\u5f8c\u65b9\u6cd5\u63cf\u8ff0\u8207 R \u7a0b\u5f0f\u4e5f\u6703\u81ea\u52d5\u66f4\u65b0\u3002"
      )
    ),
    shiny::tags$details(
      class = "kitsui-manual-split mt-2",
      # 原文：選備：手動逐步純化（自行勾選要分開估計的題目）
      shiny::tags$summary("\u9078\u5099\uff1a\u624b\u52d5\u9010\u6b65\u7d14\u5316\uff08\u81ea\u884c\u52fe\u9078\u8981\u5206\u958b\u4f30\u8a08\u7684\u984c\u76ee\uff09"),
      shiny::tags$div(
        class = "mt-2",
        # 原文：要手動分開估計的題（勾選即全放寬：各波獨立估計）
        shiny::checkboxGroupInput(ns("split_items"), "\u8981\u624b\u52d5\u5206\u958b\u4f30\u8a08\u7684\u984c\uff08\u52fe\u9078\u5373\u5168\u653e\u5bec\uff1a\u5404\u6ce2\u7368\u7acb\u4f30\u8a08\uff09", items, first, inline = TRUE),
        shiny::tags$small(class = "kit-hint d-block",
                          # 原文：已經先勾了 | ：可以分開估計的題裡，差異最大的一題（ | ）。
                          if (length(first) > 0) sprintf("\u5df2\u7d93\u5148\u52fe\u4e86 %s\uff1a\u53ef\u4ee5\u5206\u958b\u4f30\u8a08\u7684\u984c\u88e1\uff0c\u5dee\u7570\u6700\u5927\u7684\u4e00\u984c\uff08%s logit\uff09\u3002", first,
                                                           sprintf("%.2f", size[ok][which.max(size[ok])])),
                          # 原文：可勾選一題或多題，按「手動逐步純化，重新計算」後各波將獨立估計；若仍有題標「注意」可再勾選重算。
                          "\u53ef\u52fe\u9078\u4e00\u984c\u6216\u591a\u984c\uff0c\u6309\u300c\u624b\u52d5\u9010\u6b65\u7d14\u5316\uff0c\u91cd\u65b0\u8a08\u7b97\u300d\u5f8c\u5404\u6ce2\u5c07\u7368\u7acb\u4f30\u8a08\uff1b\u82e5\u4ecd\u6709\u984c\u6a19\u300c\u6ce8\u610f\u300d\u53ef\u518d\u52fe\u9078\u91cd\u7b97\u3002"),
        shiny::tags$div(
          class = "mt-2",
          # 原文：手動逐步純化，重新計算
          kitDesign::kit_button(ns("split_run"), "\u624b\u52d5\u9010\u6b65\u7d14\u5316\uff0c\u91cd\u65b0\u8a08\u7b97", "secondary")
        )
      )
    ),
    warn = TRUE
  )
}

# 計算能力值時用哪些題：全部（預設），或排除某些題
simple_exclude_ui <- function(ns, res) {
  shiny::tags$div(
    class = "kit-callout",
    # 原文：計算能力值時用哪些題
    shiny::radioButtons(ns("score_mode"), "\u8a08\u7b97\u80fd\u529b\u503c\u6642\u7528\u54ea\u4e9b\u984c",
                        # 原文：全部的題都算 | 排除某些題
                        c("\u5168\u90e8\u7684\u984c\u90fd\u7b97" = "all", "\u6392\u9664\u67d0\u4e9b\u984c" = "exclude"), "all", inline = TRUE),
    shiny::conditionalPanel(
      "input.score_mode == 'exclude'", ns = ns,
      # 原文：計分時不用這些題
      shiny::checkboxGroupInput(ns("exclude"), "\u8a08\u5206\u6642\u4e0d\u7528\u9019\u4e9b\u984c", res$prep$items,
                                inline = TRUE),
      shiny::tags$small(
        class = "kit-hint d-block",
        # 原文：題目參數不會重新估計，這些題仍然用來把各波次接在一起，分數仍然在同一把尺上；
        "\u984c\u76ee\u53c3\u6578\u4e0d\u6703\u91cd\u65b0\u4f30\u8a08\uff0c\u9019\u4e9b\u984c\u4ecd\u7136\u7528\u4f86\u628a\u5404\u6ce2\u6b21\u63a5\u5728\u4e00\u8d77\uff0c\u5206\u6578\u4ecd\u7136\u5728\u540c\u4e00\u628a\u5c3a\u4e0a\uff1b",
        # 原文：只是不算進個人分數。跨波不穩定的共同題，建議用「1 題目」裡的「自動逐步純化」。
        "\u53ea\u662f\u4e0d\u7b97\u9032\u500b\u4eba\u5206\u6578\u3002\u8de8\u6ce2\u4e0d\u7a69\u5b9a\u7684\u5171\u540c\u984c\uff0c\u5efa\u8b70\u7528\u300c1 \u984c\u76ee\u300d\u88e1\u7684\u300c\u81ea\u52d5\u9010\u6b65\u7d14\u5316\u300d\u3002",
        # 原文：排除分開估計過的題（例如 emo3）時，它分出來的各波題目（例如 emo3_G1–emo3_G4）也會一起排除。
        "\u6392\u9664\u5206\u958b\u4f30\u8a08\u904e\u7684\u984c\uff08\u4f8b\u5982 emo3\uff09\u6642\uff0c\u5b83\u5206\u51fa\u4f86\u7684\u5404\u6ce2\u984c\u76ee\uff08\u4f8b\u5982 emo3_G1\u2013emo3_G4\uff09\u4e5f\u6703\u4e00\u8d77\u6392\u9664\u3002",
        # 原文：下面的能力值、分數對照表、下載與方法描述都會跟著換。
        "\u4e0b\u9762\u7684\u80fd\u529b\u503c\u3001\u5206\u6578\u5c0d\u7167\u8868\u3001\u4e0b\u8f09\u8207\u65b9\u6cd5\u63cf\u8ff0\u90fd\u6703\u8ddf\u8457\u63db\u3002"
      )
    )
  )
}

# 畫面與下載用的表（欄名照 kitsUI 的畫面用名稱：difficulty、threshold、ability）
simple_tables <- function(res) {
  st <- res$stability
  # 題目照資料檔裡的順序（不是照字排序）
  in_order <- \(d) if (is.null(d)) d else d[order(match(d$item_id, res$prep$items)), , drop = FALSE]
  res$coef <- in_order(res$coef)
  res$fit <- in_order(res$fit)
  if (!is.null(st)) st$items <- in_order(st$items)
  list(
    items = kitsui_display_names(res$coef),
    fit = res$fit,
    stability = if (!is.null(st)) dplyr::rename(st$items, max_abs_diff_logit = "max_abs_diff"),
    stability_steps = if (!is.null(st)) {
      st$steps |>
        # 原文：注意
        dplyr::mutate(flag = dplyr::if_else(.data$flag, "\u6ce8\u610f", "")) |>
        dplyr::rename(wave_1 = "group_1", wave_2 = "group_2")
    },
    waves = dplyr::rename(res$waves, ability_mean = "mean", ability_sd = "sd"),
    test_info = testinfo_csv(res$reliability),
    scores = kitsui_simple_wide(res$scores, res$prep$has_wave),
    scores_long = kitsui_display_names(res$scores),
    patterns = res$patterns,
    table = if (!is.null(res$table)) kitsui_display_names(res$table)
  )
}

# 每一題最大的差異（含 ±1.96 SE 誤差棒），和 0.43、0.64 logit 兩條參考線（靜態圖；圖上的字用英文）
simple_stability_plot <- function(st) {
  shiny::req(st)
  d <- st$items
  if (!("se_at_max" %in% names(d))) d$se_at_max <- NA_real_
  d <- d |>
    # 原文：通過 | 注意 | 無法判斷
    dplyr::mutate(
      status = c("\u901a\u904e" = "pass", "\u6ce8\u610f" = "check", "\u7121\u6cd5\u5224\u65b7" = "unclear")[.data$status],
      item_id = unname(simple_plot_labels(.data$item_id)[.data$item_id]),
      ci_low = pmax(0, .data$max_abs_diff - KITSUI_SIMPLE_DIF_Z * .data$se_at_max),
      ci_high = .data$max_abs_diff + KITSUI_SIMPLE_DIF_Z * .data$se_at_max
    )
  # 第一題在最上面
  d$item_id <- factor(d$item_id, levels = rev(unique(d$item_id)))
  cols <- kitDesign::kit_chart_colors()
  ggplot2::ggplot(d, ggplot2::aes(.data$max_abs_diff, .data$item_id, fill = .data$status)) +
    ggplot2::geom_col(width = 0.65, alpha = 0.85) +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = .data$ci_low, xmax = .data$ci_high),
      width = 0.22, linewidth = 0.55, colour = KITSUI_GG_INK, na.rm = TRUE
    ) +
    ggplot2::geom_vline(xintercept = KITSUI_SIMPLE_DIF_REF, linetype = "dotted", colour = "#6e6a60") +
    ggplot2::annotate("text", x = KITSUI_SIMPLE_DIF_REF, y = Inf, label = "0.43", hjust = 1.15,
                      vjust = -0.35, size = 3.5, colour = "#6e6a60") +
    ggplot2::geom_vline(xintercept = KITSUI_SIMPLE_DIF_SIZE, linetype = "dashed", colour = KITSUI_GG_INK) +
    ggplot2::annotate("text", x = KITSUI_SIMPLE_DIF_SIZE, y = Inf, label = "0.64", hjust = -0.15,
                      vjust = -0.35, size = 3.5, colour = KITSUI_GG_INK) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.6, 1.1))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::scale_fill_manual(values = c(pass = cols[[1]], check = cols[[2]], unclear = cols[[3]]), name = NULL) +
    ggplot2::labs(x = "largest item-level |difference| between two waves (logit; error bar = \u00b11.96 SE, left > 0 => p < .05)", y = NULL) +
    ggplot2::theme(plot.margin = ggplot2::margin(18, 12, 10, 8))
}

# 圖上的題名：太長（例如整句中文題目）會把圖的座標軸擠壞，取前 7 個字加「…」；
# 表格與下載仍是完整的題名
simple_plot_labels <- function(items) {
  # 原文：…
  short <- ifelse(nchar(items) > 8, paste0(substr(items, 1, 7), "\u2026"), items)
  stats::setNames(make.unique(short, sep = ""), items)
}

# 設計圖：kits 的 autoplot(kits_resp())，y 軸換成波次的名稱（靜態圖；圖上的字用英文）
simple_design_plot <- function(p) {
  waves <- if (p$has_wave) p$waves else "all"
  time <- if (p$has_wave) p$persons$time else rep(1L, nrow(p$X))
  X <- p$X
  colnames(X) <- simple_plot_labels(colnames(X))[colnames(X)]
  # kits_resp() stops on items named like its person columns (sex, age_m...): add a trailing space
  person <- colnames(X) %in% KITSUI_SIMPLE_PERSON_COLS
  colnames(X)[person] <- paste0(colnames(X)[person], " ")
  resp <- kits::kits_resp(X, persons = tibble::tibble(visit_id = rownames(X), wave_m = time))
  # kits 的 y 軸是波次（照 wave_m 排）；這裡的 wave_m 是第幾波，換成波次的名稱
  kitsui_design_look(
    ggplot2::autoplot(resp) +
      ggplot2::scale_y_discrete(labels = waves[sort(unique(time))]) +
      ggplot2::labs(y = "Wave", title = "Design: the items of each wave (colour = share scoring 1 or more)")
  )
}

# Wright map：kits 的 autoplot(item, type = "wright")，能力值是每一列（一人一波）
simple_wright_plot <- function(res) {
  item <- res$item
  lab <- simple_plot_labels(unique(item$thresholds$item_id))
  item$thresholds$item_id <- unname(lab[item$thresholds$item_id])
  kitsui_wright_static(ggplot2::autoplot(item, type = "wright", scores = res$scores))
}

# 各波次能力值的中位數與 P25、P75：kits 的 autoplot(kits_vertical(), type = "median")
simple_growth_plot <- function(res) {
  waves <- res$prep$waves
  shiny::req(length(waves) > 1)
  s <- res$scores
  v <- kitsui_vertical_kits(data.frame(theta = s$theta, wave_m = s$time))
  # x 軸換成波次的名稱（kits 的 x 尺度換掉，ggplot2 會說「已經有 x 尺度」，不必顯示）
  suppressMessages(
    ggplot2::autoplot(v, type = "median", age_ticks = seq_along(waves)) +
      ggplot2::scale_x_continuous(breaks = seq_along(waves), labels = waves) +
      ggplot2::labs(x = "Wave", y = "ability (logit)", title = "Ability of each wave: median (bars = P25 to P75)")
  )
}

# 判斷依據：跨波穩定性的判斷規則、限制與文獻
# 畫面上只列名詞小辭典與各段「怎麼看」沒有寫的：跨波穩定性的判斷規則與限制（method.txt 照樣全列）
simple_basis_ui <- function() {
  basis <- kitsui_simple_basis()
  # 原文：共同題跨波穩定性 | 限制
  basis <- basis[startsWith(basis$step, "\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027") | basis$step == "\u9650\u5236", ]
  shiny::tagList(
    shiny::tags$dl(purrr::pmap(basis, \(step, rule, refs) shiny::tagList(
      shiny::tags$dt(step), shiny::tags$dd(rule)
    ))),
    # 原文：文獻
    shiny::tags$p(shiny::tags$strong("\u6587\u737b")),
    shiny::tags$ul(purrr::map(unname(sort(kitsui_simple_refs())), shiny::tags$li))
  )
}

# 名詞小辭典：每個名詞只放在一頁（page 是 simple 或 testinfo），最後一句指到另一頁
simple_glossary_ui <- function(page = "simple", drop = NULL) {
  g <- kitsui_simple_glossary()
  g <- g[g$page == page, c("term", "meaning", "formula")]
  if (!is.null(drop)) g <- g[!grepl(drop, g$term), ]
  # 原文：信度、地板與天花板、SI、成長模式、建構效度的名詞在「測驗資訊」分頁的名詞小辭典。
  other <- if (page == "simple") "\u4fe1\u5ea6\u3001\u5730\u677f\u8207\u5929\u82b1\u677f\u3001SI\u3001\u6210\u9577\u6a21\u5f0f\u3001\u5efa\u69cb\u6548\u5ea6\u7684\u540d\u8a5e\u5728\u300c\u6e2c\u9a57\u8cc7\u8a0a\u300d\u5206\u9801\u7684\u540d\u8a5e\u5c0f\u8fad\u5178\u3002" else
    # 原文：模式、能力值、題目適配、跨波穩定性的名詞在「簡易模式」分頁的名詞小辭典。
    "\u6a21\u5f0f\u3001\u80fd\u529b\u503c\u3001\u984c\u76ee\u9069\u914d\u3001\u8de8\u6ce2\u7a69\u5b9a\u6027\u7684\u540d\u8a5e\u5728\u300c\u7c21\u6613\u6a21\u5f0f\u300d\u5206\u9801\u7684\u540d\u8a5e\u5c0f\u8fad\u5178\u3002"
  shiny::withMathJax(
    shiny::tags$dl(purrr::pmap(g, \(term, meaning, formula) shiny::tagList(
      shiny::tags$dt(term),
      shiny::tags$dd(meaning, if (!is.na(formula)) shiny::tags$div(paste0("$$", formula, "$$")))
    ))),
    shiny::tags$p(class = "kit-hint", other)
  )
}

simple_method_ui <- function(m) {
  shiny::tagList(
    # 原文：中文
    shiny::tags$p(shiny::tags$strong("\u4e2d\u6587")), purrr::map(m$zh, shiny::tags$p),
    shiny::tags$p(shiny::tags$strong("English")), purrr::map(m$en, shiny::tags$p),
    # 原文：文獻
    shiny::tags$p(shiny::tags$strong("\u6587\u737b")), shiny::tags$ul(purrr::map(m$refs, shiny::tags$li))
  )
}

# zip 裡的檔案與說明
SIMPLE_ZIP_FILES <- c(
  # 原文：題目參數：每一題每一個步驟的 difficulty、threshold（logit）
  items.csv = "\u984c\u76ee\u53c3\u6578\uff1a\u6bcf\u4e00\u984c\u6bcf\u4e00\u500b\u6b65\u9a5f\u7684 difficulty\u3001threshold\uff08logit\uff09",
  # 原文：題目適配：infit、outfit、flag
  fit.csv = "\u984c\u76ee\u9069\u914d\uff1ainfit\u3001outfit\u3001flag",
  # 原文：共同題跨波穩定性：每題一列（通過、注意或無法判斷）
  stability.csv = "\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff1a\u6bcf\u984c\u4e00\u5217\uff08\u901a\u904e\u3001\u6ce8\u610f\u6216\u7121\u6cd5\u5224\u65b7\uff09",
  # 原文：共同題跨波穩定性：每一對波次、每個步驟的差異
  stability_steps.csv = "\u5171\u540c\u984c\u8de8\u6ce2\u7a69\u5b9a\u6027\uff1a\u6bcf\u4e00\u5c0d\u6ce2\u6b21\u3001\u6bcf\u500b\u6b65\u9a5f\u7684\u5dee\u7570",
  # 原文：各波次能力值的人數、平均、標準差
  waves.csv = "\u5404\u6ce2\u6b21\u80fd\u529b\u503c\u7684\u4eba\u6578\u3001\u5e73\u5747\u3001\u6a19\u6e96\u5dee",
  # 原文：測驗資訊（每一波一列）： | 題數、 | 人數、 | 、 | 是 | 分與滿分的比例（ | ）、
  test_info.csv = paste0("\u6e2c\u9a57\u8cc7\u8a0a\uff08\u6bcf\u4e00\u6ce2\u4e00\u5217\uff09\uff1an_items \u984c\u6578\u3001n \u4eba\u6578\u3001floor\u3001ceiling \u662f 0 \u5206\u8207\u6eff\u5206\u7684\u6bd4\u4f8b\uff080.0275 = 2.8%\uff09\u3001",
                         # 原文：、 | 、 | 、 | 信度、 | （ | 、 | 用的人數）、
                         "alpha\u3001omega\u3001separation\u3001ability_rel\uff08\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\uff09\u3001n_complete\uff08\u03b1\u3001\u03c9 \u7528\u7684\u4eba\u6578\uff09\u3001",
                         # 原文：、 | （模式估計的能力分布， | 信度用它算）、
                         "latent_mean\u3001latent_sd\uff08\u6a21\u5f0f\u4f30\u8a08\u7684\u80fd\u529b\u5206\u5e03\uff0c\u4f30\u8a08\u80fd\u529b\u503c\u7684\u4fe1\u5ea6\u7528\u5b83\u7b97\uff09\u3001",
                         # 原文：（能力值的變異數）、 | （ | 的誤差變異數）；小數四捨五入到第四位
                         "var_wle\uff08\u80fd\u529b\u503c\u7684\u8b8a\u7570\u6578\uff09\u3001error_var\uff08SI \u7684\u8aa4\u5dee\u8b8a\u7570\u6578\uff09\uff1b\u5c0f\u6578\u56db\u6368\u4e94\u5165\u5230\u7b2c\u56db\u4f4d"),
  # 原文：每人一列的能力值（id、ability_t1…、ability_se_t1…）：跑 SEM、成長模式用這個
  scores.csv = "\u6bcf\u4eba\u4e00\u5217\u7684\u80fd\u529b\u503c\uff08id\u3001ability_t1\u2026\u3001ability_se_t1\u2026\uff09\uff1a\u8dd1 SEM\u3001\u6210\u9577\u6a21\u5f0f\u7528\u9019\u500b",
  # 原文：一列一人一波的能力值（ | 、 | 、 | 、 | 作答組合、 | 原始分數、
  scores_long.csv = paste0("\u4e00\u5217\u4e00\u4eba\u4e00\u6ce2\u7684\u80fd\u529b\u503c\uff08id\u3001wave\u3001time\u3001pattern_id \u4f5c\u7b54\u7d44\u5408\u3001raw \u539f\u59cb\u5206\u6578\u3001",
                           # 原文：滿分、 | 、 | ）：給多層次模式用。 | 是 | 、 | 、 | …；
                           "raw_max \u6eff\u5206\u3001ability\u3001ability_se\uff09\uff1a\u7d66\u591a\u5c64\u6b21\u6a21\u5f0f\u7528\u3002time \u662f 1\u30012\u30013\u2026\uff1b",
                           # 原文：成長模式的時間係數是 | − | （ | 、 | 、 | …）
                           "\u6210\u9577\u6a21\u5f0f\u7684\u6642\u9593\u4fc2\u6578\u662f time \u2212 1\uff080\u30011\u30012\u2026\uff09"),
  # 原文：作答組合：每一種包含哪些題、哪些波次、幾列
  patterns.csv = "\u4f5c\u7b54\u7d44\u5408\uff1a\u6bcf\u4e00\u7a2e\u5305\u542b\u54ea\u4e9b\u984c\u3001\u54ea\u4e9b\u6ce2\u6b21\u3001\u5e7e\u5217",
  # 原文：分數對照表：每一種作答組合的原始分數 -> 能力值
  table.csv = "\u5206\u6578\u5c0d\u7167\u8868\uff1a\u6bcf\u4e00\u7a2e\u4f5c\u7b54\u7d44\u5408\u7684\u539f\u59cb\u5206\u6578 -> \u80fd\u529b\u503c",
  # 原文：方法描述（中文、英文）、判斷依據與文獻
  method.txt = "\u65b9\u6cd5\u63cf\u8ff0\uff08\u4e2d\u6587\u3001\u82f1\u6587\uff09\u3001\u5224\u65b7\u4f9d\u64da\u8207\u6587\u737b",
  # 原文：重現這些結果的 R 程式
  code.R = "\u91cd\u73fe\u9019\u4e9b\u7d50\u679c\u7684 R \u7a0b\u5f0f",
  # 原文：成長模式的例子（lavaan 的潛在成長模式）
  growth.R = "\u6210\u9577\u6a21\u5f0f\u7684\u4f8b\u5b50\uff08lavaan \u7684\u6f5b\u5728\u6210\u9577\u6a21\u5f0f\uff09",
  # 原文：和 growth.R 相同的成長模式，用 Mplus（MplusAutomation）跑
  growth_mplus.R = "\u548c growth.R \u76f8\u540c\u7684\u6210\u9577\u6a21\u5f0f\uff0c\u7528 Mplus\uff08MplusAutomation\uff09\u8dd1",
  # 原文：單指標信度校正（ | ）的 | 語法：能力值當預測變項時用（例如前一波預測後一波）
  si.R = "\u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u7684 lavaan \u8a9e\u6cd5\uff1a\u80fd\u529b\u503c\u7576\u9810\u6e2c\u8b8a\u9805\u6642\u7528\uff08\u4f8b\u5982\u524d\u4e00\u6ce2\u9810\u6e2c\u5f8c\u4e00\u6ce2\uff09",
  # 原文：和 si.R 相同的模式，用 Mplus（MplusAutomation）跑
  si_mplus.R = "\u548c si.R \u76f8\u540c\u7684\u6a21\u5f0f\uff0c\u7528 Mplus\uff08MplusAutomation\uff09\u8dd1",
  # 原文：示範資料（用示範資料時才有）
  emo_demo.csv = "\u793a\u7bc4\u8cc7\u6599\uff08\u7528\u793a\u7bc4\u8cc7\u6599\u6642\u624d\u6709\uff09",
  # 原文：這個說明
  README.txt = "\u9019\u500b\u8aaa\u660e"
)

# 全部結果寫成一個 zip
simple_write_zip <- function(r, res, tables, demo, file) {
  dir <- tempfile("simple_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  keys <- c("items", "fit", "stability", "stability_steps", "waves", "test_info", "scores", "scores_long",
            "patterns", "table")
  keys <- keys[!purrr::map_lgl(tables[keys], is.null)]
  purrr::walk(keys, \(k) readr::write_excel_csv(tables[[k]], file.path(dir, paste0(k, ".csv"))))
  if (is.null(r$file)) readr::write_excel_csv(demo, file.path(dir, "emo_demo.csv"))
  m <- kitsui_simple_method(res)
  basis <- kitsui_simple_basis()
  others <- setdiff(unname(sort(kitsui_simple_refs())), m$refs)
  # 原文：# 方法描述
  writeLines(c("# \u65b9\u6cd5\u63cf\u8ff0", "", paste0(m$zh, "\n"), paste0(m$en, "\n"),
               # 原文：# 方法描述引用的文獻（貼方法描述時，參考文獻列這些）
               "# \u65b9\u6cd5\u63cf\u8ff0\u5f15\u7528\u7684\u6587\u737b\uff08\u8cbc\u65b9\u6cd5\u63cf\u8ff0\u6642\uff0c\u53c3\u8003\u6587\u737b\u5217\u9019\u4e9b\uff09", "", m$refs, "",
               if (length(res$prep$waves) > 1) {
                 g <- kitsui_simple_growth_method(times = sort(unique(res$scores$time)))
                 # 原文：# 成長模式的方法段落範本（用了 growth.R 或 growth_mplus.R 才貼；用 Mplus 時，把「R 套件 lavaan（Rosseel, 2012）」換成「Mplus」）
                 c("# \u6210\u9577\u6a21\u5f0f\u7684\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\uff08\u7528\u4e86 growth.R \u6216 growth_mplus.R \u624d\u8cbc\uff1b\u7528 Mplus \u6642\uff0c\u628a\u300cR \u5957\u4ef6 lavaan\uff08Rosseel, 2012\uff09\u300d\u63db\u6210\u300cMplus\u300d\uff09", "",
                   # 原文：文獻：
                   paste0(g$zh, "\n"), paste0(g$en, "\n"), "\u6587\u737b\uff1a", "", g$refs, "")
               },
               if (any(!is.na(res$reliability$error_var))) {
                 si <- kitsui_simple_si_method(res$reliability)
                 # 原文：# 單指標信度校正（SI）的方法段落範本（用了 si.R 或 si_mplus.R 才貼）
                 c("# \u55ae\u6307\u6a19\u4fe1\u5ea6\u6821\u6b63\uff08SI\uff09\u7684\u65b9\u6cd5\u6bb5\u843d\u7bc4\u672c\uff08\u7528\u4e86 si.R \u6216 si_mplus.R \u624d\u8cbc\uff09", "",
                   # 原文：文獻：
                   paste0(si$zh, "\n"), paste0(si$en, "\n"), "\u6587\u737b\uff1a", "", si$refs, "")
               },
               # 原文：# 判斷依據 | ：
               "# \u5224\u65b7\u4f9d\u64da", "", paste0("- ", basis$step, "\uff1a", basis$rule), "",
               # 原文：# 判斷依據與名詞小辭典的其他文獻
               "# \u5224\u65b7\u4f9d\u64da\u8207\u540d\u8a5e\u5c0f\u8fad\u5178\u7684\u5176\u4ed6\u6587\u737b", "", others),
             file.path(dir, "method.txt"), useBytes = TRUE)
  writeLines(kitsui_simple_code(res, r$file, r$id, r$wave, r$encoding), file.path(dir, "code.R"),
             useBytes = TRUE)
  writeLines(kitsui_simple_growth_code(times = sort(unique(res$scores$time)),
                                       avoid = kitsui_simple_growth_avoid(res$reliability)), file.path(dir, "growth.R"),
             useBytes = TRUE)
  writeLines(kitsui_simple_growth_mplus(sort(unique(res$scores$time)), kitsui_simple_growth_avoid(res$reliability)), file.path(dir, "growth_mplus.R"), useBytes = TRUE)
  if (any(!is.na(res$reliability$error_var))) {
    writeLines(kitsui_simple_si_code(res$reliability, res$prep$has_wave, kitsui_simple_growth_avoid(res$reliability)), file.path(dir, "si.R"), useBytes = TRUE)
    si_mplus <- kitsui_simple_si_mplus(res$reliability, kitsui_simple_growth_avoid(res$reliability))
    if (!is.null(si_mplus)) writeLines(si_mplus, file.path(dir, "si_mplus.R"), useBytes = TRUE)
  }
  files <- c(list.files(dir), "README.txt")
  # 原文：kitsUI 簡易模式的結果 | ：
  writeLines(c("kitsUI \u7c21\u6613\u6a21\u5f0f\u7684\u7d50\u679c", "", paste0(files, "\uff1a", SIMPLE_ZIP_FILES[files])),
             file.path(dir, "README.txt"), useBytes = TRUE)
  zip::zip(file, list.files(dir), root = dir)
}
