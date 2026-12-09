# 檔案格式轉換：一個檔案進、一個檔案出
#
# 完全獨立的小工具：有自己的上傳，不讀也不改 ①～⑦ 的檔案或任何共用狀態。

# 檔案格式轉換的頁面：骨架是 kitDesign::kit_run_tab_ui()；按鈕一直能按（沒有「還差」），沒有細節列
mod_convert_ui <- function(id) {
  ns <- shiny::NS(id)
  kit_run_tab_ui(
    # 原文：開始轉換
    id, "\u958b\u59cb\u8f49\u63db",
    guide = kit_tab_guide(
      # 原文：把一個 CSV、CSV.GZ、SPSS（.sav）或 Stata（.dta）檔轉成另一種格式，也可把中文亂碼的 CSV（BIG5 或無 BOM）轉成無亂碼的 UTF-8 CSV。
      goal = "\u628a\u4e00\u500b CSV\u3001CSV.GZ\u3001SPSS\uff08.sav\uff09\u6216 Stata\uff08.dta\uff09\u6a94\u8f49\u6210\u53e6\u4e00\u7a2e\u683c\u5f0f\uff0c\u4e5f\u53ef\u628a\u4e2d\u6587\u4e82\u78bc\u7684 CSV\uff08BIG5 \u6216\u7121 BOM\uff09\u8f49\u6210\u7121\u4e82\u78bc\u7684 UTF-8 CSV\u3002",
      steps = kit_steps(
        # 原文：按「選擇檔案…」選一個檔案
        "\u6309\u300c\u9078\u64c7\u6a94\u6848\u2026\u300d\u9078\u4e00\u500b\u6a94\u6848",
        # 原文：選要轉成哪一種格式
        "\u9078\u8981\u8f49\u6210\u54ea\u4e00\u7a2e\u683c\u5f0f",
        # 原文：按「開始轉換」，再按下載
        "\u6309\u300c\u958b\u59cb\u8f49\u63db\u300d\uff0c\u518d\u6309\u4e0b\u8f09"
      ),
      output = paste0(
        # 原文：內容相同、格式不同的新檔。
        "\u5167\u5bb9\u76f8\u540c\u3001\u683c\u5f0f\u4e0d\u540c\u7684\u65b0\u6a94\u3002",
        # 原文：這一頁和其他分頁無關：這裡上傳的檔案不會出現在其他分頁。
        "\u9019\u4e00\u9801\u548c\u5176\u4ed6\u5206\u9801\u7121\u95dc\uff1a\u9019\u88e1\u4e0a\u50b3\u7684\u6a94\u6848\u4e0d\u6703\u51fa\u73fe\u5728\u5176\u4ed6\u5206\u9801\u3002",
        # 原文：只換格式，不處理遺漏值。SAV 轉 CSV 時會多一個變項檔。選好檔案就可以下載 codebook，不用轉換。
        "\u53ea\u63db\u683c\u5f0f\uff0c\u4e0d\u8655\u7406\u907a\u6f0f\u503c\u3002SAV \u8f49 CSV \u6642\u6703\u591a\u4e00\u500b\u8b8a\u9805\u6a94\u3002\u9078\u597d\u6a94\u6848\u5c31\u53ef\u4ee5\u4e0b\u8f09 codebook\uff0c\u4e0d\u7528\u8f49\u63db\u3002",
        # 原文：要把 9999 這類代碼改成遺漏值：在「檔案上傳」加入檔案，到「遺漏值處理」按「執行轉換」。
        "\u8981\u628a 9999 \u9019\u985e\u4ee3\u78bc\u6539\u6210\u907a\u6f0f\u503c\uff1a\u5728\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848\uff0c\u5230\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u6309\u300c\u57f7\u884c\u8f49\u63db\u300d\u3002"
      ),
      technical = paste0(
        # 原文：CSV 與 CSV.GZ 互轉時逐段處理、不讀成表格，大檔也不會佔用太多記憶體；
        "CSV \u8207 CSV.GZ \u4e92\u8f49\u6642\u9010\u6bb5\u8655\u7406\u3001\u4e0d\u8b80\u6210\u8868\u683c\uff0c\u5927\u6a94\u4e5f\u4e0d\u6703\u4f54\u7528\u592a\u591a\u8a18\u61b6\u9ad4\uff1b",
        # 原文：UTF-8 檔內容一個位元組都不變（轉成 CSV 時開頭補 BOM，Excel 開中文才不會亂碼），BIG5 檔轉成 UTF-8。
        "UTF-8 \u6a94\u5167\u5bb9\u4e00\u500b\u4f4d\u5143\u7d44\u90fd\u4e0d\u8b8a\uff08\u8f49\u6210 CSV \u6642\u958b\u982d\u88dc BOM\uff0cExcel \u958b\u4e2d\u6587\u624d\u4e0d\u6703\u4e82\u78bc\uff09\uff0cBIG5 \u6a94\u8f49\u6210 UTF-8\u3002",
        # 原文：有 SPSS 檔的轉換要把整個檔案讀進來（haven），大檔建議用本機版。
        "\u6709 SPSS \u6a94\u7684\u8f49\u63db\u8981\u628a\u6574\u500b\u6a94\u6848\u8b80\u9032\u4f86\uff08haven\uff09\uff0c\u5927\u6a94\u5efa\u8b70\u7528\u672c\u6a5f\u7248\u3002",
        # 原文：以 0 開頭的 ID（例如 0012）保留為文字。
        "\u4ee5 0 \u958b\u982d\u7684 ID\uff08\u4f8b\u5982 0012\uff09\u4fdd\u7559\u70ba\u6587\u5b57\u3002"
      )
    ),
    shiny::fileInput(
      ns("file"),
      # 原文：要轉換的檔案
      "\u8981\u8f49\u63db\u7684\u6a94\u6848",
      multiple = FALSE,
      accept = c(".csv", ".csv.gz", ".gz", ".sav", ".zsav", ".dta"),
      # 原文：選擇檔案…
      buttonLabel = "\u9078\u64c7\u6a94\u6848\u2026",
      # 原文：尚未選擇檔案
      placeholder = "\u5c1a\u672a\u9078\u64c7\u6a94\u6848",
      width = "100%"
    ),
    shiny::tags$small(
      class = "kit-hint",
      sprintf(
        # 原文：支援 CSV（.csv）、CSV.GZ（.csv.gz、.gz）、SPSS（.sav）與 Stata（.dta）。單檔上限 %d MB。
        "\u652f\u63f4 CSV\uff08.csv\uff09\u3001CSV.GZ\uff08.csv.gz\u3001.gz\uff09\u3001SPSS\uff08.sav\uff09\u8207 Stata\uff08.dta\uff09\u3002\u55ae\u6a94\u4e0a\u9650 %d MB\u3002",
        kit_max_upload_mb()
      )
    ),
    # 選好檔案就能下載 codebook（不用轉換）
    shiny::uiOutput(ns("codebook_ui")),
    shiny::uiOutput(ns("target_ui")),
    shiny::uiOutput(ns("dict_ui")),
    gate = FALSE, result = TRUE, downloads = FALSE, details = FALSE, code = TRUE
  )
}

# 檔案格式轉換：狀態流在 kit_run_tab_server()；這裡是格式的選項、轉換、摘要表與下載
mod_convert_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    run_dir <- NULL

    # 每次轉換用新的暫存資料夾；舊的與離線時刪掉，避免大檔佔用伺服器空間
    new_run_dir <- function() {
      if (!is.null(run_dir)) unlink(run_dir, recursive = TRUE)
      run_dir <<- tempfile("kitconvert_")
      dir.create(run_dir)
      run_dir
    }
    session$onSessionEnded(function() {
      if (!is.null(run_dir)) unlink(run_dir, recursive = TRUE)
    })

    kind <- shiny::reactive({
      if (is.null(input$file)) NA_character_ else convert_kind(input$file$name)
    })

    # 選好檔案就能下載 codebook：不用先轉換（SAV 沒有「轉成 SAV」，以前要轉一次才拿得到）
    output$codebook_ui <- shiny::renderUI({
      if (is.null(input$file) || is.na(kind())) return(NULL)
      shiny::tags$div(
        class = "kit-downloads mb-2",
        kit_download_button(
          # 原文：下載 codebook
          session, "download_upload_codebook", "\u4e0b\u8f09 codebook", convert_codebook_name(input$file$name),
          function(file) convert_upload_codebook(shiny::isolate(input$file$datapath), shiny::isolate(input$file$name), file),
          class = kit_btn_class("secondary")
        ),
        shiny::tags$small(
          class = "kit-hint",
          # 原文：不用轉換：這個檔案的每個直欄一個橫列，有變項標籤、數值標籤、測量水準與有效筆數。
          "\u4e0d\u7528\u8f49\u63db\uff1a\u9019\u500b\u6a94\u6848\u7684\u6bcf\u500b\u76f4\u6b04\u4e00\u500b\u6a6b\u5217\uff0c\u6709\u8b8a\u9805\u6a19\u7c64\u3001\u6578\u503c\u6a19\u7c64\u3001\u6e2c\u91cf\u6c34\u6e96\u8207\u6709\u6548\u7b46\u6578\u3002"
        )
      )
    })

    # 只列出另外兩種格式
    output$target_ui <- shiny::renderUI({
      choices <- convert_targets(kind())
      shiny::tagList(
        shiny::radioButtons(
          # 原文：轉成
          ns("target"), "\u8f49\u6210",
          choices = choices, selected = choices[[1]], width = "100%"
        ),
        if (identical(kind(), "csv")) {
          shiny::conditionalPanel("input.target == 'csv_utf8'", ns = ns, kit_callout(
            shiny::selectInput(
              # 原文：原檔編碼
              ns("source_encoding"), "\u539f\u6a94\u7de8\u78bc",
              choices = KIT_CONVERT_ENCODINGS, selected = "auto", width = "100%"
            ),
            shiny::tags$small(
              class = "kit-hint",
              # 原文：預設會自動判斷（支援 BIG5／BIG5-HKSCS 罕見字、無 BOM 的 UTF-8、GB18030、UTF-16）；若自動判斷結果仍有亂碼，可在此手動指定編碼再轉一次。
              "\u9810\u8a2d\u6703\u81ea\u52d5\u5224\u65b7\uff08\u652f\u63f4 BIG5\uff0fBIG5-HKSCS \u7f55\u898b\u5b57\u3001\u7121 BOM \u7684 UTF-8\u3001GB18030\u3001UTF-16\uff09\uff1b\u82e5\u81ea\u52d5\u5224\u65b7\u7d50\u679c\u4ecd\u6709\u4e82\u78bc\uff0c\u53ef\u5728\u6b64\u624b\u52d5\u6307\u5b9a\u7de8\u78bc\u518d\u8f49\u4e00\u6b21\u3002"
            )
          ))
        },
        if (isTRUE(kind() %in% c("sav", "dta"))) {
          # 轉成 DTA、SAV 時標籤留在轉出來的檔裡，不用這一塊
          shiny::conditionalPanel("input.target != 'dta' && input.target != 'sav'", ns = ns, kit_callout(
            # 原文：數值標籤轉成文字（例如 1 → 男）
            shiny::checkboxInput(ns("labels_as_text"), "\u6578\u503c\u6a19\u7c64\u8f49\u6210\u6587\u5b57\uff08\u4f8b\u5982 1 \u2192 \u7537\uff09"),
            shiny::tags$small(
              class = "kit-hint",
              if (identical(kind(), "dta")) {
                # 原文：不勾選時資料檔寫出代碼（1、2…）；Stata 的特殊遺漏值（.a、.b…）會變成空白。
                "\u4e0d\u52fe\u9078\u6642\u8cc7\u6599\u6a94\u5beb\u51fa\u4ee3\u78bc\uff081\u30012\u2026\uff09\uff1bStata \u7684\u7279\u6b8a\u907a\u6f0f\u503c\uff08.a\u3001.b\u2026\uff09\u6703\u8b8a\u6210\u7a7a\u767d\u3002"
              } else {
                # 原文：不勾選時資料檔寫出代碼（1、2…）；SPSS 自訂遺漏值會變成空白。
                "\u4e0d\u52fe\u9078\u6642\u8cc7\u6599\u6a94\u5beb\u51fa\u4ee3\u78bc\uff081\u30012\u2026\uff09\uff1bSPSS \u81ea\u8a02\u907a\u6f0f\u503c\u6703\u8b8a\u6210\u7a7a\u767d\u3002"
              }
            ),
            # 先一句白話，細節收起來
            shiny::tags$p(
              class = "kit-hint kit-dict-lead",
              # 原文：另外會多一個變項檔（_variables.csv）：可以不理；之後要轉回 SAV，把它和資料檔一起上傳。
              "\u53e6\u5916\u6703\u591a\u4e00\u500b\u8b8a\u9805\u6a94\uff08_variables.csv\uff09\uff1a\u53ef\u4ee5\u4e0d\u7406\uff1b\u4e4b\u5f8c\u8981\u8f49\u56de SAV\uff0c\u628a\u5b83\u548c\u8cc7\u6599\u6a94\u4e00\u8d77\u4e0a\u50b3\u3002"
            ),
            kit_detail(
              # 原文：變項檔是什麼？
              "\u8b8a\u9805\u6a94\u662f\u4ec0\u9ebc\uff1f",
              shiny::tags$small(
                class = "kit-hint",
                convert_dict_note(),
                # 原文：變項標籤、數值標籤與自訂遺漏值都記在裡面（格式同 labelled::generate_dictionary()）。
                "\u8b8a\u9805\u6a19\u7c64\u3001\u6578\u503c\u6a19\u7c64\u8207\u81ea\u8a02\u907a\u6f0f\u503c\u90fd\u8a18\u5728\u88e1\u9762\uff08\u683c\u5f0f\u540c labelled::generate_dictionary()\uff09\u3002"
              )
            )
          ))
        }
      )
    })

    # CSV 轉 SAV：可以附上變項檔，把標籤貼回去
    to_sav <- shiny::reactive(isTRUE(kind() %in% c("csv", "csv.gz")) && identical(input$target, "sav"))
    output$dict_ui <- shiny::renderUI({
      if (!to_sav()) return(NULL)
      shiny::tagList(kit_callout(
        shiny::tags$p(
          class = "kit-dict-lead",
          # 原文：變項檔可以不理；有 _variables.csv 就一起上傳，SAV 會有標籤。
          "\u8b8a\u9805\u6a94\u53ef\u4ee5\u4e0d\u7406\uff1b\u6709 _variables.csv \u5c31\u4e00\u8d77\u4e0a\u50b3\uff0cSAV \u6703\u6709\u6a19\u7c64\u3002"
        ),
        shiny::fileInput(
          ns("dict"),
          # 原文：變項檔（選填）
          "\u8b8a\u9805\u6a94\uff08\u9078\u586b\uff09",
          multiple = FALSE, accept = ".csv",
          # 原文：選擇變項檔…
          buttonLabel = "\u9078\u64c7\u8b8a\u9805\u6a94\u2026",
          # 原文：沒有：寫出的 SAV 沒有標籤
          placeholder = "\u6c92\u6709\uff1a\u5beb\u51fa\u7684 SAV \u6c92\u6709\u6a19\u7c64",
          width = "100%"
        ),
        kit_detail(
          # 原文：變項檔怎麼填？沒有的話怎麼辦？
          "\u8b8a\u9805\u6a94\u600e\u9ebc\u586b\uff1f\u6c92\u6709\u7684\u8a71\u600e\u9ebc\u8fa6\uff1f",
          shiny::tags$small(
            class = "kit-hint",
            # 原文：沒有的話可以下載空白變項檔照著填：variable 已填好這個檔案的直欄名稱，
            "\u6c92\u6709\u7684\u8a71\u53ef\u4ee5\u4e0b\u8f09\u7a7a\u767d\u8b8a\u9805\u6a94\u7167\u8457\u586b\uff1avariable \u5df2\u586b\u597d\u9019\u500b\u6a94\u6848\u7684\u76f4\u6b04\u540d\u7a31\uff0c",
            # 原文：其他直欄不用的留空。label 填變項標籤；value_labels 填數值標籤，寫成「[1] 男; [2] 女」
            "\u5176\u4ed6\u76f4\u6b04\u4e0d\u7528\u7684\u7559\u7a7a\u3002label \u586b\u8b8a\u9805\u6a19\u7c64\uff1bvalue_labels \u586b\u6578\u503c\u6a19\u7c64\uff0c\u5beb\u6210\u300c[1] \u7537; [2] \u5973\u300d",
            # 原文：或「1 = 男；2 = 女」；na_values 填自訂遺漏值，例如「97; 98」；na_range 填遺漏值範圍，
            "\u6216\u300c1 = \u7537\uff1b2 = \u5973\u300d\uff1bna_values \u586b\u81ea\u8a02\u907a\u6f0f\u503c\uff0c\u4f8b\u5982\u300c97; 98\u300d\uff1bna_range \u586b\u907a\u6f0f\u503c\u7bc4\u570d\uff0c",
            # 原文：例如「90; 99」。直欄名稱寫中文（欄位、變項標籤、數值標籤、使用者自訂遺漏值、測量水準）也可以。
            "\u4f8b\u5982\u300c90; 99\u300d\u3002\u76f4\u6b04\u540d\u7a31\u5beb\u4e2d\u6587\uff08\u6b04\u4f4d\u3001\u8b8a\u9805\u6a19\u7c64\u3001\u6578\u503c\u6a19\u7c64\u3001\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c\u3001\u6e2c\u91cf\u6c34\u6e96\uff09\u4e5f\u53ef\u4ee5\u3002"
          ),
          shiny::tags$div(
            class = "kit-downloads",
            kit_download_button(
              # 原文：下載空白變項檔
              session, "download_template", "\u4e0b\u8f09\u7a7a\u767d\u8b8a\u9805\u6a94",
              convert_dict_name(input$file$name),
              function(file) {
                cols <- csv_header_names(shiny::isolate(input$file$datapath), shiny::isolate(kind()))
                write_kit_csv(variables_template(cols), file)
              },
              class = kit_btn_class("secondary")
            )
          )
        )
      ),
      # 變項檔和 codebook 的關係只在這裡說一次（說明裡不重複）
      shiny::tags$p(class = "kit-hint", convert_dict_note()))
    })
    use_dict <- function() {
      if (!to_sav() || is.null(input$dict)) return(NULL)
      list(path = input$dict$datapath, name = input$dict$name)
    }

    tab <- kit_run_tab_server(
      # 原文：開始轉換
      input, output, session, "\u958b\u59cb\u8f49\u63db",
      # 設定摘要：「本次：w1.sav → CSV（數值標籤轉成文字）」
      settings = function() {
        if (is.null(input$file)) return(NULL)
        if (!isTRUE(input$target %in% convert_targets(kind()))) return(NULL)
        target_label <- if (identical(input$target, "csv_utf8")) "CSV UTF-8" else toupper(input$target)
        paste0(
          # 原文： → 
          input$file$name, " \u2192 ", target_label,
          # 原文：（數值標籤轉成文字）
          if (isTRUE(kind() %in% c("sav", "dta")) && !isTRUE(input$target %in% c("dta", "sav")) && isTRUE(input$labels_as_text)) "\uff08\u6578\u503c\u6a19\u7c64\u8f49\u6210\u6587\u5b57\uff09",
          # 原文：（標籤來自  | ）
          if (!is.null(use_dict())) paste0("\uff08\u6a19\u7c64\u4f86\u81ea ", input$dict$name, "\uff09")
        )
      },
      stale_on = function() list(input$file, input$target, input$labels_as_text, input$dict, input$source_encoding),
      # 還沒選檔案：按鈕一直能按，所以在這裡說
      guard = function() {
        # 原文：請先按「選擇檔案…」選一個要轉換的檔案。
        if (is.null(input$file)) kit_status("error", "\u8acb\u5148\u6309\u300c\u9078\u64c7\u6a94\u6848\u2026\u300d\u9078\u4e00\u500b\u8981\u8f49\u63db\u7684\u6a94\u6848\u3002")
      },
      # 原文：正在轉換…
      progress = "\u6b63\u5728\u8f49\u63db\u2026",
      run = function() {
        convert_file(
          input$file$datapath, input$file$name, input$target, new_run_dir(),
          labels_as_text = isTRUE(input$labels_as_text),
          dict = use_dict(),
          source_encoding = input$source_encoding %||% "auto"
        )
      },
      done = function(res) {
        kit_done_status(
          # 原文：轉換完成： |  →  | 。
          paste0("\u8f49\u63db\u5b8c\u6210\uff1a", res$name, " \u2192 ", res$out_name, "\u3002"),
          warnings = c(
            res$warnings,
            if (isTRUE(res$code_cells > 0)) {
              # 例子用這個檔案裡真的有的代碼（convert_df() 的 code_examples），沒有時 9999
              ex <- res$code_examples %||% character(0)
              if (length(ex) == 0) ex <- "9999"
              # 原文：有  |  格像遺漏值代碼（例如  | 、
              paste0("\u6709 ", kit_num(res$code_cells), " \u683c\u50cf\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u4f8b\u5982 ", paste(ex, collapse = "\u3001"),
                     # 原文：），這一頁不會改它們；要改成遺漏值，請用「遺漏值處理」。
                     "\uff09\uff0c\u9019\u4e00\u9801\u4e0d\u6703\u6539\u5b83\u5011\uff1b\u8981\u6539\u6210\u907a\u6f0f\u503c\uff0c\u8acb\u7528\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u3002")
            }
          ),
          notes = res$notes
        )
      },
      # 原文：轉換
      error = function(e) kit_error_status(e, "\u8f49\u63db"),
      code = function() {
        if (is.null(input$file)) return(NULL)
        code_convert(
          input$file$name, input$target %||% "", isTRUE(input$labels_as_text),
          dict_name = use_dict()$name
        )
      },
      result_ui = function(res) {
        shiny::tagList(
          shiny::tags$div(
            class = "kit-table-scroll",
            shiny::tableOutput(ns("summary_table"))
          ),
          if (identical(res$target, "csv_utf8")) shiny::tagList(
            shiny::tags$small(
              class = "kit-hint d-block mt-2 mb-1",
              # 原文：轉換後前 3 列預覽（最多顯示前 8 欄，用來確認中文已無亂碼）：
              "\u8f49\u63db\u5f8c\u524d 3 \u5217\u9810\u89bd\uff08\u6700\u591a\u986f\u793a\u524d 8 \u6b04\uff0c\u7528\u4f86\u78ba\u8a8d\u4e2d\u6587\u5df2\u7121\u4e82\u78bc\uff09\uff1a"
            ),
            shiny::tags$div(
              class = "kit-table-scroll",
              shiny::tableOutput(ns("preview_table"))
            )
          ),
          shiny::tags$div(
            class = "kit-downloads",
            kit_download_button(
              # 原文：下載 
              session, "download_file", paste0("\u4e0b\u8f09 ", res$out_name), res$out_name,
              function(file) file.copy(res$out_path, file, overwrite = TRUE),
              class = kit_btn_class("secondary")
            ),
            if (!is.null(res$dict_path)) {
              kit_download_button(
                # 原文：下載 
                session, "download_dict", paste0("\u4e0b\u8f09 ", res$dict_name), res$dict_name,
                function(file) file.copy(res$dict_path, file, overwrite = TRUE),
                class = kit_btn_class("secondary")
              )
            },
            kit_download_button(
              # 原文：下載 codebook
              session, "download_codebook", "\u4e0b\u8f09 codebook", convert_codebook_name(res$out_name),
              function(file) convert_write_codebook(res, file),
              class = kit_btn_class("secondary")
            )
          ),
          shiny::tags$small(
            class = "kit-hint",
            # 原文：codebook 是資料字典：每個直欄一個橫列，有變項標籤、數值標籤、遺漏值設定與有效筆數（CSV，Excel 可以開）。
            "codebook \u662f\u8cc7\u6599\u5b57\u5178\uff1a\u6bcf\u500b\u76f4\u6b04\u4e00\u500b\u6a6b\u5217\uff0c\u6709\u8b8a\u9805\u6a19\u7c64\u3001\u6578\u503c\u6a19\u7c64\u3001\u907a\u6f0f\u503c\u8a2d\u5b9a\u8207\u6709\u6548\u7b46\u6578\uff08CSV\uff0cExcel \u53ef\u4ee5\u958b\uff09\u3002"
          ),
          # 狀態框只留一兩行；變項檔的細節收在這裡
          if (!is.null(res$dict_path)) {
            kit_detail(
              # 原文：變項檔的細節
              "\u8b8a\u9805\u6a94\u7684\u7d30\u7bc0",
              shiny::tags$small(
                class = "kit-hint",
                # 原文：CSV 本身不存標籤，所以變項標籤、數值標籤與自訂遺漏值另外寫在 
                "CSV \u672c\u8eab\u4e0d\u5b58\u6a19\u7c64\uff0c\u6240\u4ee5\u8b8a\u9805\u6a19\u7c64\u3001\u6578\u503c\u6a19\u7c64\u8207\u81ea\u8a02\u907a\u6f0f\u503c\u53e6\u5916\u5beb\u5728 ", res$dict_name,
                # 原文：（格式同 labelled::generate_dictionary()，一個直欄一個橫列）。
                "\uff08\u683c\u5f0f\u540c labelled::generate_dictionary()\uff0c\u4e00\u500b\u76f4\u6b04\u4e00\u500b\u6a6b\u5217\uff09\u3002",
                if (identical(res$kind, "dta")) {
                  # 原文：資料檔裡的 Stata 特殊遺漏值（.a、.b…）已變成空白。
                  "\u8cc7\u6599\u6a94\u88e1\u7684 Stata \u7279\u6b8a\u907a\u6f0f\u503c\uff08.a\u3001.b\u2026\uff09\u5df2\u8b8a\u6210\u7a7a\u767d\u3002"
                } else if (isTRUE(res$user_na_cols > 0)) {
                  # 有 SPSS 自訂遺漏值落在資料裡才說
                  # 原文：資料檔裡的 SPSS 自訂遺漏值已變成空白；變項檔記著原本的設定，轉回 SAV 時會貼回去。
                  "\u8cc7\u6599\u6a94\u88e1\u7684 SPSS \u81ea\u8a02\u907a\u6f0f\u503c\u5df2\u8b8a\u6210\u7a7a\u767d\uff1b\u8b8a\u9805\u6a94\u8a18\u8457\u539f\u672c\u7684\u8a2d\u5b9a\uff0c\u8f49\u56de SAV \u6642\u6703\u8cbc\u56de\u53bb\u3002"
                }
              )
            )
          }
        )
      }
    )
    result <- tab$result

    output$summary_table <- shiny::renderTable(
      convert_summary_table(shiny::req(result())),
      striped = TRUE, spacing = "s"
    )
    output$preview_table <- shiny::renderTable(
      {
        res <- shiny::req(result())
        if (!identical(res$target, "csv_utf8")) return(NULL)
        tryCatch(convert_preview_table(res$out_path), error = function(e) NULL)
      },
      striped = TRUE, spacing = "s"
    )

    # 這一頁的狀態（步驟分頁打 ✓ 用）
    list(state = tab$state)
  })
}
