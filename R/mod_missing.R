# 遺漏值處理

# 「依數值標籤」轉換前的預覽表最多列幾個欄位
KIT_LABEL_NA_ROWS <- 200L

# 遺漏值處理的頁面：骨架是 kitDesign::kit_run_tab_ui()；下載在重點（output result）裡，一次一個檔案
mod_missing_ui <- function(id) {
  ns <- shiny::NS(id)
  kit_run_tab_ui(
    # 原文：執行轉換
    id, "\u57f7\u884c\u8f49\u63db",
    guide = kit_tab_guide(
      goal = paste0(
        # 原文：把代表遺漏的代碼（例如 9999，或 SPSS 數值標籤寫著「遺漏值」「跳答」的 98、99）
        "\u628a\u4ee3\u8868\u907a\u6f0f\u7684\u4ee3\u78bc\uff08\u4f8b\u5982 9999\uff0c\u6216 SPSS \u6578\u503c\u6a19\u7c64\u5beb\u8457\u300c\u907a\u6f0f\u503c\u300d\u300c\u8df3\u7b54\u300d\u7684 98\u300199\uff09",
        # 原文：改成真正的遺漏值（NA），避免它們在分析時被當成數字。資料裡有這類代碼就要做；沒有才可以跳過。
        "\u6539\u6210\u771f\u6b63\u7684\u907a\u6f0f\u503c\uff08NA\uff09\uff0c\u907f\u514d\u5b83\u5011\u5728\u5206\u6790\u6642\u88ab\u7576\u6210\u6578\u5b57\u3002\u8cc7\u6599\u88e1\u6709\u9019\u985e\u4ee3\u78bc\u5c31\u8981\u505a\uff1b\u6c92\u6709\u624d\u53ef\u4ee5\u8df3\u904e\u3002"
      ),
      steps = kit_steps(
        # 原文：選擇判斷方式：用一組代碼套用到所有直欄，或依 SPSS 數值標籤逐直欄判斷
        "\u9078\u64c7\u5224\u65b7\u65b9\u5f0f\uff1a\u7528\u4e00\u7d44\u4ee3\u78bc\u5957\u7528\u5230\u6240\u6709\u76f4\u6b04\uff0c\u6216\u4f9d SPSS \u6578\u503c\u6a19\u7c64\u9010\u76f4\u6b04\u5224\u65b7",
        # 原文：確認代碼（已預填常用代碼；你的檔案裡真的出現的代碼列在代碼框下面）或遺漏值標籤的關鍵字
        "\u78ba\u8a8d\u4ee3\u78bc\uff08\u5df2\u9810\u586b\u5e38\u7528\u4ee3\u78bc\uff1b\u4f60\u7684\u6a94\u6848\u88e1\u771f\u7684\u51fa\u73fe\u7684\u4ee3\u78bc\u5217\u5728\u4ee3\u78bc\u6846\u4e0b\u9762\uff09\u6216\u907a\u6f0f\u503c\u6a19\u7c64\u7684\u95dc\u9375\u5b57",
        # 原文：確認不要處理的直欄（ID 已預先排除）
        "\u78ba\u8a8d\u4e0d\u8981\u8655\u7406\u7684\u76f4\u6b04\uff08ID \u5df2\u9810\u5148\u6392\u9664\uff09",
        # 原文：按「執行轉換」，檢查每個直欄替換了幾格
        "\u6309\u300c\u57f7\u884c\u8f49\u63db\u300d\uff0c\u6aa2\u67e5\u6bcf\u500b\u76f4\u6b04\u66ff\u63db\u4e86\u5e7e\u683c",
        # 原文：只想改遺漏值：在「下載處理後的檔案」下載就完成了（1 個檔案就可以）
        "\u53ea\u60f3\u6539\u907a\u6f0f\u503c\uff1a\u5728\u300c\u4e0b\u8f09\u8655\u7406\u5f8c\u7684\u6a94\u6848\u300d\u4e0b\u8f09\u5c31\u5b8c\u6210\u4e86\uff081 \u500b\u6a94\u6848\u5c31\u53ef\u4ee5\uff09",
        # 原文：要接著做：後面的分頁（篩選與摘要、串接、疊加、流失樣本、kits 作答檔、長/寬格式轉換）會自動使用處理後的資料
        "\u8981\u63a5\u8457\u505a\uff1a\u5f8c\u9762\u7684\u5206\u9801\uff08\u7be9\u9078\u8207\u6458\u8981\u3001\u4e32\u63a5\u3001\u758a\u52a0\u3001\u6d41\u5931\u6a23\u672c\u3001kits \u4f5c\u7b54\u6a94\u3001\u9577/\u5bec\u683c\u5f0f\u8f49\u63db\uff09\u6703\u81ea\u52d5\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599"
      ),
      # 原文：每個檔案各自轉換；橫列數與直欄不變，只有遺漏值代碼變成空白（NA）。可以直接下載處理後的檔案。
      output = "\u6bcf\u500b\u6a94\u6848\u5404\u81ea\u8f49\u63db\uff1b\u6a6b\u5217\u6578\u8207\u76f4\u6b04\u4e0d\u8b8a\uff0c\u53ea\u6709\u907a\u6f0f\u503c\u4ee3\u78bc\u8b8a\u6210\u7a7a\u767d\uff08NA\uff09\u3002\u53ef\u4ee5\u76f4\u63a5\u4e0b\u8f09\u8655\u7406\u5f8c\u7684\u6a94\u6848\u3002",
      note = paste0(
        # 原文：轉換後無法再區分遺漏原因（例如哪一格是不適用、哪一格是拒答）；分析需要區分時請保留原檔。
        "\u8f49\u63db\u5f8c\u7121\u6cd5\u518d\u5340\u5206\u907a\u6f0f\u539f\u56e0\uff08\u4f8b\u5982\u54ea\u4e00\u683c\u662f\u4e0d\u9069\u7528\u3001\u54ea\u4e00\u683c\u662f\u62d2\u7b54\uff09\uff1b\u5206\u6790\u9700\u8981\u5340\u5206\u6642\u8acb\u4fdd\u7559\u539f\u6a94\u3002",
        # 原文：SAV 檔中 SPSS 已設定為遺漏的值，讀入時就已經是 NA。
        "SAV \u6a94\u4e2d SPSS \u5df2\u8a2d\u5b9a\u70ba\u907a\u6f0f\u7684\u503c\uff0c\u8b80\u5165\u6642\u5c31\u5df2\u7d93\u662f NA\u3002"
      ),
      technical = paste0(
        # 原文：依代碼：數值直欄（含 SAV 標籤直欄）中等於任一代碼的值改為 NA，SAV 標籤直欄同時移除這些代碼的數值標籤；
        "\u4f9d\u4ee3\u78bc\uff1a\u6578\u503c\u76f4\u6b04\uff08\u542b SAV \u6a19\u7c64\u76f4\u6b04\uff09\u4e2d\u7b49\u65bc\u4efb\u4e00\u4ee3\u78bc\u7684\u503c\u6539\u70ba NA\uff0cSAV \u6a19\u7c64\u76f4\u6b04\u540c\u6642\u79fb\u9664\u9019\u4e9b\u4ee3\u78bc\u7684\u6578\u503c\u6a19\u7c64\uff1b",
        # 原文：勾選「文字直欄也比對」時，文字直欄中完全等於代碼的值也會改為 NA。
        "\u52fe\u9078\u300c\u6587\u5b57\u76f4\u6b04\u4e5f\u6bd4\u5c0d\u300d\u6642\uff0c\u6587\u5b57\u76f4\u6b04\u4e2d\u5b8c\u5168\u7b49\u65bc\u4ee3\u78bc\u7684\u503c\u4e5f\u6703\u6539\u70ba NA\u3002",
        # 原文：依數值標籤：每一個直欄只轉換自己的數值標籤含關鍵字（遺漏、跳答、不適用…）的值，
        "\u4f9d\u6578\u503c\u6a19\u7c64\uff1a\u6bcf\u4e00\u500b\u76f4\u6b04\u53ea\u8f49\u63db\u81ea\u5df1\u7684\u6578\u503c\u6a19\u7c64\u542b\u95dc\u9375\u5b57\uff08\u907a\u6f0f\u3001\u8df3\u7b54\u3001\u4e0d\u9069\u7528\u2026\uff09\u7684\u503c\uff0c",
        # 原文：而且代碼要是負數或大於其他選項的值（例如 1–5 分的 98、99），
        "\u800c\u4e14\u4ee3\u78bc\u8981\u662f\u8ca0\u6578\u6216\u5927\u65bc\u5176\u4ed6\u9078\u9805\u7684\u503c\uff08\u4f8b\u5982 1\u20135 \u5206\u7684 98\u300199\uff09\uff0c",
        # 原文：所以量表中間的「不清楚」或剛好等於 99 的真實數值（例如體重 99 公斤）不會被轉換。
        "\u6240\u4ee5\u91cf\u8868\u4e2d\u9593\u7684\u300c\u4e0d\u6e05\u695a\u300d\u6216\u525b\u597d\u7b49\u65bc 99 \u7684\u771f\u5be6\u6578\u503c\uff08\u4f8b\u5982\u9ad4\u91cd 99 \u516c\u65a4\uff09\u4e0d\u6703\u88ab\u8f49\u63db\u3002"
      ),
      diagram = missing_diagram()
    ),
    shiny::radioButtons(
      # 原文：怎麼判斷遺漏值？
      ns("na_mode"), "\u600e\u9ebc\u5224\u65b7\u907a\u6f0f\u503c\uff1f",
      choices = na_mode_choices(),
      selected = "codes", width = "100%"
    ),
    shiny::uiOutput(ns("mode_note")),
    shiny::conditionalPanel(
      "input.na_mode != 'labels'", ns = ns,
      shiny::textInput(
        # 原文：遺漏值代碼（以逗號分隔）
        ns("codes"), "\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u4ee5\u9017\u865f\u5206\u9694\uff09",
        value = kit_na_codes_default(), width = "60%"
      ),
      shiny::uiOutput(ns("codes_parsed")),
      shiny::radioButtons(
        # 原文：預設代碼
        ns("preset"), "\u9810\u8a2d\u4ee3\u78bc",
        choices = c(
          # 原文：常用代碼（7777、8888、9995、9996、9999；幼兒發展調查資料庫用的）
          "\u5e38\u7528\u4ee3\u78bc\uff087777\u30018888\u30019995\u30019996\u30019999\uff1b\u5e7c\u5152\u767c\u5c55\u8abf\u67e5\u8cc7\u6599\u5eab\u7528\u7684\uff09" = "kit",
          # 原文：一般研究資料：自己填（例如 -99、999）
          "\u4e00\u822c\u7814\u7a76\u8cc7\u6599\uff1a\u81ea\u5df1\u586b\uff08\u4f8b\u5982 -99\u3001999\uff09" = "general"
        ),
        selected = "kit", inline = TRUE, width = "100%"
      ),
      shiny::uiOutput(ns("codes_found")),
      shiny::textAreaInput(
        ns("codes_by_col"),
        # 原文：個別直欄自己的代碼（選填）：每行一個「直欄: 代碼」，列在這裡的直欄只用自己的代碼
        "\u500b\u5225\u76f4\u6b04\u81ea\u5df1\u7684\u4ee3\u78bc\uff08\u9078\u586b\uff09\uff1a\u6bcf\u884c\u4e00\u500b\u300c\u76f4\u6b04: \u4ee3\u78bc\u300d\uff0c\u5217\u5728\u9019\u88e1\u7684\u76f4\u6b04\u53ea\u7528\u81ea\u5df1\u7684\u4ee3\u78bc",
        value = "", rows = 3, width = "60%",
        # 原文：age: 999\nq1, q2, q3: 8, 9\nweight:　（冒號後面空白＝這一個直欄不處理）
        placeholder = "age: 999\nq1, q2, q3: 8, 9\nweight:\u3000\uff08\u5192\u865f\u5f8c\u9762\u7a7a\u767d\uff1d\u9019\u4e00\u500b\u76f4\u6b04\u4e0d\u8655\u7406\uff09"
      ),
      shiny::uiOutput(ns("by_col_parsed"))
    ),
    shiny::uiOutput(ns("user_na_ui")),
    shiny::conditionalPanel(
      "input.na_mode == 'labels'", ns = ns,
      shiny::textInput(
        # 原文：數值標籤含這些字的值，視為遺漏值（以逗號分隔）
        ns("keywords"), "\u6578\u503c\u6a19\u7c64\u542b\u9019\u4e9b\u5b57\u7684\u503c\uff0c\u8996\u70ba\u907a\u6f0f\u503c\uff08\u4ee5\u9017\u865f\u5206\u9694\uff09",
        value = kit_na_label_keywords_default(), width = "100%"
      ),
      shiny::tags$small(
        class = "kit-hint",
        # 原文：預設不含「不知道」「不清楚」（有些題是有效的答案）；要轉成 NA 時請自己加上。
        "\u9810\u8a2d\u4e0d\u542b\u300c\u4e0d\u77e5\u9053\u300d\u300c\u4e0d\u6e05\u695a\u300d\uff08\u6709\u4e9b\u984c\u662f\u6709\u6548\u7684\u7b54\u6848\uff09\uff1b\u8981\u8f49\u6210 NA \u6642\u8acb\u81ea\u5df1\u52a0\u4e0a\u3002"
      ),
      shiny::uiOutput(ns("label_found"))
    ),
    shiny::selectizeInput(
      # 原文：不要處理的直欄（例如 ID，可多選）
      ns("exclude_cols"), "\u4e0d\u8981\u8655\u7406\u7684\u76f4\u6b04\uff08\u4f8b\u5982 ID\uff0c\u53ef\u591a\u9078\uff09",
      choices = NULL, multiple = TRUE, options = list(create = FALSE),
      width = "60%"
    ),
    # 「ID 可能剛好等於…」：用檔案裡真的出現的代碼（output$id_hint）
    shiny::uiOutput(ns("id_hint")),
    shiny::checkboxInput(
      # 原文：後面的分頁（篩選與摘要、串接、疊加、流失樣本、kits 作答檔、長/寬格式轉換）使用處理後的資料
      ns("use_downstream"), "\u5f8c\u9762\u7684\u5206\u9801\uff08\u7be9\u9078\u8207\u6458\u8981\u3001\u4e32\u63a5\u3001\u758a\u52a0\u3001\u6d41\u5931\u6a23\u672c\u3001kits \u4f5c\u7b54\u6a94\u3001\u9577/\u5bec\u683c\u5f0f\u8f49\u63db\uff09\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599",
      value = TRUE, width = "100%"
    ),
    kit_advanced(
      shiny::conditionalPanel(
        "input.na_mode != 'labels'", ns = ns,
        shiny::checkboxInput(
          # 原文：文字直欄也比對（例如 CSV 中被讀成文字的 \"9999\"）
          ns("match_text"), "\u6587\u5b57\u76f4\u6b04\u4e5f\u6bd4\u5c0d\uff08\u4f8b\u5982 CSV \u4e2d\u88ab\u8b80\u6210\u6587\u5b57\u7684 \"9999\"\uff09",
          value = TRUE, width = "100%"
        )
      ),
      shiny::conditionalPanel(
        "input.na_mode == 'labels'", ns = ns,
        # 原文：依 SPSS 數值標籤時沒有進階設定。
        shiny::tags$p(class = "kit-hint", "\u4f9d SPSS \u6578\u503c\u6a19\u7c64\u6642\u6c92\u6709\u9032\u968e\u8a2d\u5b9a\u3002")
      )
    ),
    result = TRUE, downloads = FALSE, next_step = TRUE
  )
}

# 遺漏值處理。files：mod_upload_server()；goto：NULL 或 function(tab)。回傳 list(data, source,
# code_cells, state)：後面的分頁用的資料與這一頁的狀態。按鈕、狀態框、通知在 kit_run_tab_server()；
# 結果過期的規則是這一頁自己的（移除或調整檔案順序時保留結果、記下「要重新執行」給後面的分頁看）
mod_missing_server <- function(id, files, goto = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!is.null(goto)) watch_goto_links(input, goto)

    codes <- shiny::reactive(parse_na_codes(input$codes))
    all_file_cols <- shiny::reactive(unique(unlist(purrr::map(files$data(), names))))
    by_col <- shiny::reactive(parse_na_codes_by_col(input$codes_by_col, all_file_cols()))
    # 資料裡有 SPSS／Stata 使用者自訂遺漏值（上傳時勾了保留）
    user_na_present <- shiny::reactive(has_user_na(files$data()))
    user_na_on <- shiny::reactive(user_na_present() && !identical(input$user_na_to_na, FALSE))

    # 預設代碼：KIT 資料庫或一般研究資料（只換代碼欄的內容，使用者還可以改）
    shiny::observeEvent(input$preset, {
      shiny::updateTextInput(session, "codes", value = kit_na_codes_default(input$preset))
    }, ignoreInit = TRUE)

    output$by_col_parsed <- shiny::renderUI({
      p <- by_col()
      # 檔案裡沒有的直欄不算進「個別設定 N 直欄」，另外列在下面
      known <- setdiff(names(p$map), p$unknown)
      msgs <- c(
        if (length(known) > 0) {
          # 原文：個別設定  |  直欄：
          paste0("\u500b\u5225\u8a2d\u5b9a ", kit_num(length(known)), " \u76f4\u6b04\uff1a",
                 paste(utils::head(vapply(known, function(v) {
                   # 原文： →  | 不處理
                   paste0(v, " \u2192 ", if (length(p$map[[v]]) == 0) "\u4e0d\u8655\u7406"
                          # 原文：、
                          else paste(num_to_text(p$map[[v]]), collapse = "\u3001"))
                 # 原文：；
                 }, character(1)), 5), collapse = "\uff1b"),
                 # 原文：…
                 if (length(known) > 5) "\u2026" else "")
        }
      )
      warn <- c(
        # 原文：格式不對，這幾行不會用： | ； | 。每行要寫「直欄: 代碼」，中間要有冒號，例如 emo1: 9999。
        if (length(p$invalid) > 0) paste0("\u683c\u5f0f\u4e0d\u5c0d\uff0c\u9019\u5e7e\u884c\u4e0d\u6703\u7528\uff1a", paste(p$invalid, collapse = "\uff1b"), "\u3002\u6bcf\u884c\u8981\u5beb\u300c\u76f4\u6b04: \u4ee3\u78bc\u300d\uff0c\u4e2d\u9593\u8981\u6709\u5192\u865f\uff0c\u4f8b\u5982 emo1: 9999\u3002"),
        # 原文：檔案裡沒有這些直欄，不會用： | 、 | 。請檢查直欄名稱（大小寫要一樣）。
        if (length(p$unknown) > 0) paste0("\u6a94\u6848\u88e1\u6c92\u6709\u9019\u4e9b\u76f4\u6b04\uff0c\u4e0d\u6703\u7528\uff1a", paste(p$unknown, collapse = "\u3001"), "\u3002\u8acb\u6aa2\u67e5\u76f4\u6b04\u540d\u7a31\uff08\u5927\u5c0f\u5beb\u8981\u4e00\u6a23\uff09\u3002")
      )
      if (length(msgs) == 0 && length(warn) == 0) return(NULL)
      shiny::tagList(
        if (length(msgs) > 0) shiny::tags$small(class = "kit-hint", msgs),
        if (length(warn) > 0) kit_callout(warn = TRUE, paste(warn, collapse = " "))
      )
    })

    output$user_na_ui <- shiny::renderUI({
      if (!user_na_present()) return(NULL)
      shiny::tagList(
        shiny::checkboxInput(
          ns("user_na_to_na"),
          # 原文：SPSS／Stata 檔裡設成「使用者自訂遺漏值」的值（例如 99 = 拒答）也轉成空白（NA）
          "SPSS\uff0fStata \u6a94\u88e1\u8a2d\u6210\u300c\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c\u300d\u7684\u503c\uff08\u4f8b\u5982 99 = \u62d2\u7b54\uff09\u4e5f\u8f49\u6210\u7a7a\u767d\uff08NA\uff09",
          value = isTRUE(input$user_na_to_na %||% TRUE), width = "100%"
        ),
        shiny::tags$small(
          class = "kit-hint",
          # 原文：上傳時勾了保留使用者自訂遺漏值，這些值目前還是原來的代碼。不勾的話留著，匯出 SAV 時 SPSS 裡仍是遺漏值。
          "\u4e0a\u50b3\u6642\u52fe\u4e86\u4fdd\u7559\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c\uff0c\u9019\u4e9b\u503c\u76ee\u524d\u9084\u662f\u539f\u4f86\u7684\u4ee3\u78bc\u3002\u4e0d\u52fe\u7684\u8a71\u7559\u8457\uff0c\u532f\u51fa SAV \u6642 SPSS \u88e1\u4ecd\u662f\u907a\u6f0f\u503c\u3002"
        )
      )
    })
    keywords <- shiny::reactive(
      parse_na_keywords(input$keywords %||% kit_na_label_keywords_default())
    )
    mode <- shiny::reactive(if (identical(input$na_mode, "labels")) "labels" else "codes")
    default_keywords <- function() parse_na_keywords(kit_na_label_keywords_default())

    # 新的一批檔案：SPSS 數值標籤標的遺漏值遠多於 KIT 代碼時，改用「依數值標籤」（na_mode_suggestion()）
    auto_note <- shiny::reactiveVal(NULL)
    # 「依代碼清單」選項裡的例子：資料裡真的有的代碼（TDCYP 是 97、98，不是 9999）
    example_codes <- shiny::reactive({
      dfs <- files$data()
      if (length(dfs) == 0) "9999" else kit_example_missing_codes(dfs)
    })
    shown_example <- "9999"
    shiny::observeEvent(files$keys(), {
      dfs <- files$data()
      auto_note(NULL)
      selected <- NULL
      if (length(dfs) > 0 && mode() == "codes") {
        s <- na_mode_suggestion(
          count_code_cells(dfs, hits = upload_code_hits(files)),
          count_code_cells(dfs, codes = numeric(0), keywords = keywords())
        )
        if (isTRUE(s$switch)) selected <- "labels"
        auto_note(s$note)
      }
      ex <- example_codes()
      if (!identical(ex, shown_example)) {
        shown_example <<- ex
        shiny::updateRadioButtons(session, "na_mode", choices = na_mode_choices(ex), selected = selected %||% mode())
      } else if (!is.null(selected)) {
        shiny::updateRadioButtons(session, "na_mode", selected = selected)
      }
    })
    # 讀進來時 SPSS 自訂遺漏值已變成空白的檔案（各檔）；沒有時 NULL
    zapped_now <- function() {
      if (!is.function(files$user_na_cols) || length(files$keys()) == 0) return(NULL)
      n <- files$user_na_cols()
      shown <- na_file_shown(files)
      if (length(n) != length(shown)) return(NULL)
      stats::setNames(n, shown)
    }
    output$mode_note <- shiny::renderUI({
      note <- auto_note()
      # 執行前就說：這些值讀進來時已變成空白（不是代碼沒填對）
      zap <- na_zapped_text(zapped_now(), after = FALSE)
      if (is.null(note) && is.null(zap)) return(NULL)
      shiny::tagList(
        if (!is.null(note)) kit_callout(note),
        if (!is.null(zap)) shiny::tags$small(class = "kit-hint d-block kit-zapped-note", zap)
      )
    })

    # 「你的檔案裡出現的代碼」以外、沒有標籤又像遺漏值代碼的值（97、999）：「。你的檔案裡有像…」或 ""
    # （代碼框下面那一行、依標籤的預覽、一格都沒換時的狀態框共用）
    unlabelled_extra <- shiny::reactive(na_unlabelled_extra(files$data(), keywords()))
    # 依數值標籤：轉換前先列出每個欄位會轉換哪些代碼
    label_found <- shiny::reactive({
      label_na_table(
        files$data(), files$names(), keywords(),
        exclude = input$exclude_cols %||% character(0)
      )
    })
    output$label_found <- shiny::renderUI({
      if (mode() != "labels" || length(files$keys()) == 0) return(NULL)
      tbl <- label_found()
      if (nrow(tbl) == 0) {
        any_labels <- any(purrr::map_lgl(files$data(), function(df) {
          any(vapply(df, function(x) length(attr(x, "labels", exact = TRUE)) > 0, logical(1)))
        }))
        # 有標籤含這些字、但落在其他選項範圍內（「3 不適用」）：不說「沒有找到」，說為什麼不換
        in_range <- label_na_in_range(files$data(), keywords(), exclude = input$exclude_cols %||% character(0))
        if (length(in_range) > 0) {
          return(kit_callout(
            warn = TRUE,
            # 原文：數值標籤含這些字的值（ | 、 | ）在其他選項的範圍內，照範圍規則當成答案，所以不當成遺漏值代碼；按「執行轉換」不會換掉任何格子。要換的話，請改用「依代碼清單」填這個代碼。
            paste0("\u6578\u503c\u6a19\u7c64\u542b\u9019\u4e9b\u5b57\u7684\u503c\uff08", paste(in_range, collapse = "\u3001"), "\uff09\u5728\u5176\u4ed6\u9078\u9805\u7684\u7bc4\u570d\u5167\uff0c\u7167\u7bc4\u570d\u898f\u5247\u7576\u6210\u7b54\u6848\uff0c\u6240\u4ee5\u4e0d\u7576\u6210\u907a\u6f0f\u503c\u4ee3\u78bc\uff1b\u6309\u300c\u57f7\u884c\u8f49\u63db\u300d\u4e0d\u6703\u63db\u6389\u4efb\u4f55\u683c\u5b50\u3002\u8981\u63db\u7684\u8a71\uff0c\u8acb\u6539\u7528\u300c\u4f9d\u4ee3\u78bc\u6e05\u55ae\u300d\u586b\u9019\u500b\u4ee3\u78bc\u3002")
          ))
        }
        return(kit_callout(
          warn = TRUE,
          # 原文：沒有找到數值標籤含這些字的值，按「執行轉換」不會換掉任何格子。
          "\u6c92\u6709\u627e\u5230\u6578\u503c\u6a19\u7c64\u542b\u9019\u4e9b\u5b57\u7684\u503c\uff0c\u6309\u300c\u57f7\u884c\u8f49\u63db\u300d\u4e0d\u6703\u63db\u6389\u4efb\u4f55\u683c\u5b50\u3002",
          if (any_labels) {
            words <- na_label_words_found(files$data(), keywords = union(default_keywords(), keywords()), skip = keywords())
            if (length(words) > 0) {
              # 原文：你的檔案裡遺漏值代碼的標籤寫著： | 、 | 。請把這些字加進上面的關鍵字（用逗號分隔）。
              paste0("\u4f60\u7684\u6a94\u6848\u88e1\u907a\u6f0f\u503c\u4ee3\u78bc\u7684\u6a19\u7c64\u5beb\u8457\uff1a", paste(words, collapse = "\u3001"), "\u3002\u8acb\u628a\u9019\u4e9b\u5b57\u52a0\u9032\u4e0a\u9762\u7684\u95dc\u9375\u5b57\uff08\u7528\u9017\u865f\u5206\u9694\uff09\u3002")
            } else {
              # 原文：檔案裡有數值標籤：請看預覽裡遺漏值代碼的標籤寫什麼字，把那個字加進上面的關鍵字；或改用「依代碼清單」。
              "\u6a94\u6848\u88e1\u6709\u6578\u503c\u6a19\u7c64\uff1a\u8acb\u770b\u9810\u89bd\u88e1\u907a\u6f0f\u503c\u4ee3\u78bc\u7684\u6a19\u7c64\u5beb\u4ec0\u9ebc\u5b57\uff0c\u628a\u90a3\u500b\u5b57\u52a0\u9032\u4e0a\u9762\u7684\u95dc\u9375\u5b57\uff1b\u6216\u6539\u7528\u300c\u4f9d\u4ee3\u78bc\u6e05\u55ae\u300d\u3002"
            }
          } else {
            # 原文：這些檔案沒有數值標籤（CSV 檔都沒有），請改用「依代碼清單」。
            "\u9019\u4e9b\u6a94\u6848\u6c92\u6709\u6578\u503c\u6a19\u7c64\uff08CSV \u6a94\u90fd\u6c92\u6709\uff09\uff0c\u8acb\u6539\u7528\u300c\u4f9d\u4ee3\u78bc\u6e05\u55ae\u300d\u3002"
          }
        ))
      }
      shown <- utils::head(tbl, KIT_LABEL_NA_ROWS)
      # 「依代碼清單」下面那一行在這個模式看不到：沒有標籤、像遺漏值代碼的值（97、999）在這裡也說
      extra <- unlabelled_extra()
      details <- shiny::tags$details(
        class = "kit-example",
        shiny::tags$summary(paste0(
          # 原文：偵測到  |  個直欄有遺漏值標籤，資料中共 
          "\u5075\u6e2c\u5230 ", kit_num(nrow(tbl)), " \u500b\u76f4\u6b04\u6709\u907a\u6f0f\u503c\u6a19\u7c64\uff0c\u8cc7\u6599\u4e2d\u5171 ",
          # 原文：資料中的格數
          kit_num(sum(tbl[["\u8cc7\u6599\u4e2d\u7684\u683c\u6578"]])),
          # 原文： 格會轉成 NA（按這裡看每個直欄）
          " \u683c\u6703\u8f49\u6210 NA\uff08\u6309\u9019\u88e1\u770b\u6bcf\u500b\u76f4\u6b04\uff09"
        )),
        shiny::tags$small(
          class = "kit-hint",
          # 原文：某個直欄不該轉換（例如「不適用」在這題是有效答案）時，把它加到下方「不要處理的直欄」。
          "\u67d0\u500b\u76f4\u6b04\u4e0d\u8a72\u8f49\u63db\uff08\u4f8b\u5982\u300c\u4e0d\u9069\u7528\u300d\u5728\u9019\u984c\u662f\u6709\u6548\u7b54\u6848\uff09\u6642\uff0c\u628a\u5b83\u52a0\u5230\u4e0b\u65b9\u300c\u4e0d\u8981\u8655\u7406\u7684\u76f4\u6b04\u300d\u3002"
        ),
        shiny::tags$div(class = "kit-table-scroll", kit_static_table(shown)),
        if (nrow(tbl) > nrow(shown)) {
          shiny::tags$small(
            class = "kit-hint",
            paste0(
              # 原文：共  |  個直欄，只列出前 
              "\u5171 ", kit_num(nrow(tbl)), " \u500b\u76f4\u6b04\uff0c\u53ea\u5217\u51fa\u524d ", kit_num(nrow(shown)),
              # 原文： 個；轉換後的「各直欄替換格數」會列出全部。
              " \u500b\uff1b\u8f49\u63db\u5f8c\u7684\u300c\u5404\u76f4\u6b04\u66ff\u63db\u683c\u6578\u300d\u6703\u5217\u51fa\u5168\u90e8\u3002"
            )
          )
        }
      )
      if (!nzchar(extra)) return(details)
      shiny::tagList(details, shiny::tags$small(class = "kit-hint d-block", substring(extra, 2)))
    })
    # 舊結果失效時記下來：③～⑦ 才能告訴使用者「② 要重新執行」，而不是默默改用原始資料
    stale <- shiny::reactiveVal(FALSE)

    tab <- kit_run_tab_server(
      # 原文：執行轉換
      input, output, session, "\u57f7\u884c\u8f49\u63db",
      # 主要按鈕：還沒有檔案、沒有代碼或關鍵字時停用
      ready = shiny::reactive({
        if (length(files$keys()) == 0) return(kit_need_files(0L, 1L))
        # 原文：輸入至少一個遺漏值標籤的關鍵字
        if (mode() == "labels" && length(keywords()) == 0) return("\u8f38\u5165\u81f3\u5c11\u4e00\u500b\u907a\u6f0f\u503c\u6a19\u7c64\u7684\u95dc\u9375\u5b57")
        # 原文：修正「個別直欄自己的代碼」的格式（要有冒號，例如 emo1: 9999）
        if (mode() == "codes" && length(by_col()$invalid) > 0) return("\u4fee\u6b63\u300c\u500b\u5225\u76f4\u6b04\u81ea\u5df1\u7684\u4ee3\u78bc\u300d\u7684\u683c\u5f0f\uff08\u8981\u6709\u5192\u865f\uff0c\u4f8b\u5982 emo1: 9999\uff09")
        # 原文：輸入至少一個遺漏值代碼
        if (mode() == "codes" && length(codes()$codes) == 0 && length(by_col()$map) == 0 &&
              !user_na_on()) return("\u8f38\u5165\u81f3\u5c11\u4e00\u500b\u907a\u6f0f\u503c\u4ee3\u78bc")
        character(0)
      }),
      ready_link = function() {
        if (length(files$keys()) == 0) {
          # 原文：到「檔案上傳」加入檔案 →
          shiny::actionLink(ns("goto_upload"), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848 \u2192")
        }
      },
      # 設定摘要：主要按鈕上面一行小字
      settings = function() {
        n <- length(files$keys())
        if (n == 0) return(NULL)
        how <- if (mode() == "labels") {
          # 原文：依 SPSS 數值標籤
          "\u4f9d SPSS \u6578\u503c\u6a19\u7c64"
        } else {
          shown <- utils::head(codes()$codes, 4)
          paste0(
            # 原文：依代碼清單（
            "\u4f9d\u4ee3\u78bc\u6e05\u55ae\uff08",
            paste(format(shown, scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
                  # 原文：、
                  collapse = "\u3001"),
            # 原文：… | ）
            if (length(codes()$codes) > 4) "\u2026", "\uff09"
          )
        }
        n_ex <- length(input$exclude_cols %||% character(0))
        c(
          # 原文： 個檔案
          how, paste0(kit_num(n), " \u500b\u6a94\u6848"),
          # 原文：不處理  |  直欄
          if (n_ex > 0) paste0("\u4e0d\u8655\u7406 ", kit_num(n_ex), " \u76f4\u6b04"),
          # 原文：後面的分頁用處理後的資料 | 後面的分頁仍用原始資料
          if (isTRUE(input$use_downstream)) "\u5f8c\u9762\u7684\u5206\u9801\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599" else "\u5f8c\u9762\u7684\u5206\u9801\u4ecd\u7528\u539f\u59cb\u8cc7\u6599"
        )
      },
      run = function() {
        stale(FALSE)
        dfs <- files$data()
        # 原文：請先到「檔案上傳」加入檔案。
        if (length(dfs) == 0) kit_abort("\u8acb\u5148\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848\u3002")
        exclude <- input$exclude_cols %||% character(0)
        # ID 以外的直欄全部放進「不要處理的直欄」：一格都不會換，狀態框直接說
        cols_all <- unique(unlist(purrr::map(dfs, names)))
        non_id <- setdiff(cols_all, guess_id_cols(cols_all))
        all_excluded <- length(non_id) > 0 && all(non_id %in% exclude)
        user <- NULL
        if (user_na_on()) {
          user <- purrr::map(dfs, replace_user_na, exclude = exclude)
          dfs <- purrr::map(user, "data")
        }
        converted <- if (mode() == "labels") {
          if (length(keywords()) == 0) {
            # 原文：請至少輸入一個遺漏值標籤的關鍵字，例如 遺漏。
            kit_abort("\u8acb\u81f3\u5c11\u8f38\u5165\u4e00\u500b\u907a\u6f0f\u503c\u6a19\u7c64\u7684\u95dc\u9375\u5b57\uff0c\u4f8b\u5982 \u907a\u6f0f\u3002")
          }
          purrr::map(dfs, replace_na_by_labels, keywords = keywords(), exclude = exclude)
        } else {
          if (length(by_col()$invalid) > 0) {
            kit_abort(
              # 原文：「個別直欄自己的代碼」有幾行格式不對： | ；
              "\u300c\u500b\u5225\u76f4\u6b04\u81ea\u5df1\u7684\u4ee3\u78bc\u300d\u6709\u5e7e\u884c\u683c\u5f0f\u4e0d\u5c0d\uff1a", paste(by_col()$invalid, collapse = "\uff1b"),
              # 原文：。每行要寫「直欄: 代碼」，中間要有冒號，例如 emo1: 9999。
              "\u3002\u6bcf\u884c\u8981\u5beb\u300c\u76f4\u6b04: \u4ee3\u78bc\u300d\uff0c\u4e2d\u9593\u8981\u6709\u5192\u865f\uff0c\u4f8b\u5982 emo1: 9999\u3002"
            )
          }
          if (length(codes()$codes) == 0 && length(by_col()$map) == 0 && !user_na_on()) {
            # 原文：請至少輸入一個遺漏值代碼，例如  | 、 | 。
            kit_abort("\u8acb\u81f3\u5c11\u8f38\u5165\u4e00\u500b\u907a\u6f0f\u503c\u4ee3\u78bc\uff0c\u4f8b\u5982 ", paste(example_codes(), collapse = "\u3001"), "\u3002")
          }
          purrr::map(
            dfs, replace_na_codes,
            codes = codes()$codes,
            exclude = exclude,
            match_text = isTRUE(input$match_text),
            codes_by_col = by_col()$map
          )
        }
        out_data <- purrr::map(converted, "data")
        shown <- na_file_shown(files)
        small <- if (mode() == "labels") na_small_codes(dfs, converted, keywords())
        list(
          keys = files$keys(),
          names = files$names(),
          shown = shown,
          data = out_data,
          # 依數值標籤：沒有數值標籤的值（金額題的 9999）不算「看起來是遺漏值代碼」
          left = na_left_over(out_data, exclude, by_col()$map, keywords(), labelled_only = mode() == "labels"),
          # 依數值標籤：換掉的代碼在 1–9 的直欄（可能是一般選項）
          small = small,
          # 1–9 提醒的直欄裡依標籤也換掉的其他代碼（加到「不要處理的直欄」後也會留著）
          small_big = if (length(small) > 0) na_small_codes_big(dfs, small, keywords()),
          # 讀進來時 SPSS 自訂遺漏值已變成空白的直欄數（各檔）
          zapped = if (is.function(files$user_na_cols)) stats::setNames(files$user_na_cols(), shown),
          detail = purrr::map(converted, "detail"),
          summary = na_summary_table(shown, dfs, converted),
          user_na = if (!is.null(user)) purrr::map(user, "detail"),
          settings = current_settings(),
          mode = mode(),
          all_excluded = all_excluded,
          # 依數值標籤：標籤含關鍵字、但在其他選項範圍內而沒換的值（「3 不適用」）
          in_range = if (mode() == "labels") label_na_in_range(files$data(), keywords(), exclude),
          # 同上，逐直欄（直欄、格數、擋住它的「97 不知道」）：有換到格子時狀態框用（na_in_range_text()）
          in_range_info = if (mode() == "labels") label_na_in_range_info(files$data(), keywords(), exclude)
        )
      },
      done = done_status <- function(res) {
        n_cells <- sum(purrr::map_int(res$detail, function(d) {
          # 原文：合計
          if (is.null(d)) 0L else as.integer(sum(d[["\u5408\u8a08"]]))
        }))
        n_user <- sum(purrr::map_int(res$user_na %||% list(), function(d) {
          # 原文：合計
          if (is.null(d)) 0L else as.integer(sum(d[["\u5408\u8a08"]]))
        }))
        # 讀進來時 SPSS 自訂遺漏值已變成空白（res$zapped）：一格都沒換是因為已經是空白，
        # 不說「沒有任何格子換成 NA、請填代碼」，只留下面那一句（還有沒換的代碼時 left_msg 會說）
        zapped_any <- any(res$zapped > 0, na.rm = TRUE)
        # 一格都沒換：多半是關鍵字或代碼不對，用黃色提醒，不要讓人以為處理好了
        none <- if (n_cells == 0 && n_user == 0 && isTRUE(res$all_excluded)) {
          paste0(
            # 原文：沒有任何格子換成 NA：「不要處理的直欄」選了全部的直欄（ID 以外），所以沒有直欄會處理。
            "\u6c92\u6709\u4efb\u4f55\u683c\u5b50\u63db\u6210 NA\uff1a\u300c\u4e0d\u8981\u8655\u7406\u7684\u76f4\u6b04\u300d\u9078\u4e86\u5168\u90e8\u7684\u76f4\u6b04\uff08ID \u4ee5\u5916\uff09\uff0c\u6240\u4ee5\u6c92\u6709\u76f4\u6b04\u6703\u8655\u7406\u3002",
            # 原文：請把要處理的直欄從那一格拿掉（ID 留著），再按一次「執行轉換」。
            "\u8acb\u628a\u8981\u8655\u7406\u7684\u76f4\u6b04\u5f9e\u90a3\u4e00\u683c\u62ff\u6389\uff08ID \u7559\u8457\uff09\uff0c\u518d\u6309\u4e00\u6b21\u300c\u57f7\u884c\u8f49\u63db\u300d\u3002"
          )
        } else if (n_cells == 0 && n_user == 0 && !zapped_any) {
          paste0(
            # 原文：沒有任何格子換成 NA。
            "\u6c92\u6709\u4efb\u4f55\u683c\u5b50\u63db\u6210 NA\u3002",
            if (identical(res$mode, "labels") && length(res$in_range) > 0) {
              # 原文：依數值標籤：標籤含上面關鍵字的值（ | 、 | ）在其他選項的範圍內，照範圍規則當成答案，所以沒有換成 NA。要換的話，請改用「依代碼清單」填這個代碼。
              paste0("\u4f9d\u6578\u503c\u6a19\u7c64\uff1a\u6a19\u7c64\u542b\u4e0a\u9762\u95dc\u9375\u5b57\u7684\u503c\uff08", paste(res$in_range, collapse = "\u3001"), "\uff09\u5728\u5176\u4ed6\u9078\u9805\u7684\u7bc4\u570d\u5167\uff0c\u7167\u7bc4\u570d\u898f\u5247\u7576\u6210\u7b54\u6848\uff0c\u6240\u4ee5\u6c92\u6709\u63db\u6210 NA\u3002\u8981\u63db\u7684\u8a71\uff0c\u8acb\u6539\u7528\u300c\u4f9d\u4ee3\u78bc\u6e05\u55ae\u300d\u586b\u9019\u500b\u4ee3\u78bc\u3002")
            } else if (identical(res$mode, "labels")) {
              # 原文：依數值標籤：沒有標籤含上面關鍵字的值，請把資料裡遺漏值代碼的標籤字加進關鍵字，或改用「依代碼清單」。
              "\u4f9d\u6578\u503c\u6a19\u7c64\uff1a\u6c92\u6709\u6a19\u7c64\u542b\u4e0a\u9762\u95dc\u9375\u5b57\u7684\u503c\uff0c\u8acb\u628a\u8cc7\u6599\u88e1\u907a\u6f0f\u503c\u4ee3\u78bc\u7684\u6a19\u7c64\u5b57\u52a0\u9032\u95dc\u9375\u5b57\uff0c\u6216\u6539\u7528\u300c\u4f9d\u4ee3\u78bc\u6e05\u55ae\u300d\u3002"
            } else {
              # 原文：依代碼清單：資料裡沒有等於這些代碼的值，請確認代碼。
              "\u4f9d\u4ee3\u78bc\u6e05\u55ae\uff1a\u8cc7\u6599\u88e1\u6c92\u6709\u7b49\u65bc\u9019\u4e9b\u4ee3\u78bc\u7684\u503c\uff0c\u8acb\u78ba\u8a8d\u4ee3\u78bc\u3002"
            },
            # 一格都沒換時，列出檔案裡真的有的代碼，學生才知道該填什麼
            found_codes_hint(res$mode)
          )
        }
        # 依數值標籤、有換到格子：標籤含關鍵字、但在範圍內而沒換的值（同一欄有「97 不知道」時的「7 跳答」）
        # 也要說（一格都沒換時在上面 none 那一句說）。只說明，不叫人改用代碼清單（會套到每一個直欄）
        in_range_msg <- if (is.null(none) && identical(res$mode, "labels")) na_in_range_text(res$in_range_info)
        # 轉完還有像遺漏值代碼的格子（例如只填了 9999，8888 不適用還在）：黃色提醒
        left <- res$left
        left_msg <- if (is.null(none) && !is.null(left) && left$n > 0) {
          paste0(
            # 原文：還有  |  格看起來是遺漏值代碼，沒有換成 NA
            "\u9084\u6709 ", kit_num(left$n), " \u683c\u770b\u8d77\u4f86\u662f\u907a\u6f0f\u503c\u4ee3\u78bc\uff0c\u6c92\u6709\u63db\u6210 NA",
            # 原文：（ | ）
            if (nzchar(left$codes)) paste0("\uff08", left$codes, "\uff09"),
            if (identical(res$mode, "labels")) {
              # 原文：。如果它們也代表遺漏，請把它們的標籤字加進上面的關鍵字
              "\u3002\u5982\u679c\u5b83\u5011\u4e5f\u4ee3\u8868\u907a\u6f0f\uff0c\u8acb\u628a\u5b83\u5011\u7684\u6a19\u7c64\u5b57\u52a0\u9032\u4e0a\u9762\u7684\u95dc\u9375\u5b57"
            } else {
              # 原文：。如果它們也代表遺漏，請把代碼加進上面的清單，或改用「依 SPSS 數值標籤」
              "\u3002\u5982\u679c\u5b83\u5011\u4e5f\u4ee3\u8868\u907a\u6f0f\uff0c\u8acb\u628a\u4ee3\u78bc\u52a0\u9032\u4e0a\u9762\u7684\u6e05\u55ae\uff0c\u6216\u6539\u7528\u300c\u4f9d SPSS \u6578\u503c\u6a19\u7c64\u300d"
            },
            # 原文：，再按一次「執行轉換」。
            "\uff0c\u518d\u6309\u4e00\u6b21\u300c\u57f7\u884c\u8f49\u63db\u300d\u3002"
          )
        }
        kit_done_status(
          # 1–9 的代碼被換掉的直欄放第一行（「7 沒有上網過_跳答」可能是一般選項）
          warnings = c(na_small_codes_text(res$small, res$small_big), none, in_range_msg, left_msg) %||% character(0),
          # 原文：轉換完成： |  個檔案共替換  |  格為 NA。
          paste0("\u8f49\u63db\u5b8c\u6210\uff1a", kit_num(length(res$data)), " \u500b\u6a94\u6848\u5171\u66ff\u63db ", kit_num(n_cells), " \u683c\u70ba NA\u3002"),
          # 原文：另外，SPSS／Stata 使用者自訂遺漏值轉了  |  格（不在上面的格數裡）。
          notes = c(if (n_user > 0) paste0("\u53e6\u5916\uff0cSPSS\uff0fStata \u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c\u8f49\u4e86 ", kit_num(n_user), " \u683c\uff08\u4e0d\u5728\u4e0a\u9762\u7684\u683c\u6578\u88e1\uff09\u3002"),
                    na_zapped_text(res$zapped),
                    downstream_note())
        )
      },
      # 原文：轉換
      error = function(e) kit_error_status(e, "\u8f49\u63db", kit_upload_todo(ns, length(files$keys()))),
      # 重點：各檔案替換摘要，下面是下載（一次一個檔案）
      result_ui = function(res) {
        choices <- stats::setNames(seq_along(res$names), res$shown %||% res$names)
        shiny::tagList(
          # 原文：各檔案替換摘要
          shiny::h4("\u5404\u6a94\u6848\u66ff\u63db\u6458\u8981"),
          shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("summary"))),
          # 原文：下載處理後的檔案
          shiny::h5("\u4e0b\u8f09\u8655\u7406\u5f8c\u7684\u6a94\u6848"),
          shiny::tags$p(
            class = "kit-hint",
            # 原文：一次下載一個檔案。只想改遺漏值的話，下載後就完成了，不用到後面的分頁。
            "\u4e00\u6b21\u4e0b\u8f09\u4e00\u500b\u6a94\u6848\u3002\u53ea\u60f3\u6539\u907a\u6f0f\u503c\u7684\u8a71\uff0c\u4e0b\u8f09\u5f8c\u5c31\u5b8c\u6210\u4e86\uff0c\u4e0d\u7528\u5230\u5f8c\u9762\u7684\u5206\u9801\u3002"
          ),
          # 原文：要下載與檢視的檔案
          shiny::selectInput(ns("view_file"), "\u8981\u4e0b\u8f09\u8207\u6aa2\u8996\u7684\u6a94\u6848", choices = choices),
          shiny::uiOutput(ns("downloads"))
        )
      },
      # 細節：上面選的那個檔案的每欄替換格數與預覽（收起來）
      details_ui = function(res) {
        shiny::tagList(
          kit_detail(
            # 原文：各直欄替換格數（上面選的檔案）
            "\u5404\u76f4\u6b04\u66ff\u63db\u683c\u6578\uff08\u4e0a\u9762\u9078\u7684\u6a94\u6848\uff09",
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("detail")))
          ),
          kit_detail(
            # 原文：轉換後預覽（上面選的檔案）
            "\u8f49\u63db\u5f8c\u9810\u89bd\uff08\u4e0a\u9762\u9078\u7684\u6a94\u6848\uff09",
            shiny::tags$p(class = "kit-hint", shiny::textOutput(ns("preview_meta"), inline = TRUE)),
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("preview")))
          )
        )
      },
      # page_code：同一個函式也交給 app 的流程紀錄（pipeline_log_server()）
      code = page_code <- function() {
        code_missing(
          code_files_from(files),
          codes()$codes,
          input$exclude_cols,
          isTRUE(input$match_text),
          mode = mode(),
          keywords = keywords(),
          codes_by_col = by_col()$map,
          user_na = user_na_on()
        )
      },
      code_note = KIT_CODE_NOTE_JOIN
    )
    clear_error_on_new_files(tab, files)
    result <- tab$result
    status <- tab$status

    # 檔案裡真的出現的代碼（一格都沒換時列出來）；沒有找到時是 ""
    found_codes_hint <- function(mode) {
      dfs <- files$data()
      if (length(dfs) == 0) return("")
      if (identical(mode, "labels")) {
        words <- na_label_words_found(dfs, keywords = union(default_keywords(), keywords()), skip = keywords())
        if (length(words) > 0) {
          return(paste0(
            # 原文：你的檔案裡遺漏值代碼的標籤寫著： | 、
            "\u4f60\u7684\u6a94\u6848\u88e1\u907a\u6f0f\u503c\u4ee3\u78bc\u7684\u6a19\u7c64\u5beb\u8457\uff1a", paste(words, collapse = "\u3001"),
            # 原文：。請把這些字加進上面的關鍵字（用逗號分隔），再按一次「執行轉換」。
            "\u3002\u8acb\u628a\u9019\u4e9b\u5b57\u52a0\u9032\u4e0a\u9762\u7684\u95dc\u9375\u5b57\uff08\u7528\u9017\u865f\u5206\u9694\uff09\uff0c\u518d\u6309\u4e00\u6b21\u300c\u57f7\u884c\u8f49\u63db\u300d\u3002"
          ))
        }
      }
      # 依代碼清單：也列每個直欄都標成遺漏的 1–9 代碼（「7 跳答」），照著填才會換掉（第十五輪）
      found <- na_codes_found_text(dfs, keywords = keywords(), hits = upload_code_hits(files), max = 6L,
                                   safe_small = !identical(mode, "labels"))
      # 和代碼框下面那一行同一套說法（na_unlabelled_code_text()）
      if (!nzchar(found)) return(na_unlabelled_code_text(dfs))
      paste0(
        # 原文：你的檔案裡出現的代碼：
        "\u4f60\u7684\u6a94\u6848\u88e1\u51fa\u73fe\u7684\u4ee3\u78bc\uff1a", found,
        # 原文：。 | ，請把要換成 NA 的代碼填進上面的清單。
        if (identical(mode, "labels")) "\u3002" else "\uff0c\u8acb\u628a\u8981\u63db\u6210 NA \u7684\u4ee3\u78bc\u586b\u9032\u4e0a\u9762\u7684\u6e05\u55ae\u3002",
        # 列出的代碼以外，還有沒有標籤的 97、999 時也說（和代碼框下面那一行一樣），放在最後
        substring(unlabelled_extra(), 2)
      )
    }

    # 狀態框裡「後面的分頁用哪一份資料」跟著目前的勾選（勾掉、勾回來不用重新執行）
    downstream_note <- function() {
      if (isTRUE(input$use_downstream)) {
        # 原文：後面的分頁會使用處理後的資料。
        "\u5f8c\u9762\u7684\u5206\u9801\u6703\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\u3002"
      } else {
        # 原文：已處理，但沒有勾選「後面的分頁使用處理後的資料」：後面的分頁仍使用原始資料。
        "\u5df2\u8655\u7406\uff0c\u4f46\u6c92\u6709\u52fe\u9078\u300c\u5f8c\u9762\u7684\u5206\u9801\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\u300d\uff1a\u5f8c\u9762\u7684\u5206\u9801\u4ecd\u4f7f\u7528\u539f\u59cb\u8cc7\u6599\u3002"
      }
    }
    shiny::observeEvent(input$use_downstream, {
      res <- result()
      if (!is.null(res) && !is.null(res$detail) && isTRUE(status()$state %in% c("success", "warning"))) {
        status(done_status(res))
      }
    }, ignoreInit = TRUE)

    # 上傳的檔案裡真的出現的代碼（值或數值標籤）：學生才不會以為「常用代碼」就是自己的代碼
    output$codes_found <- shiny::renderUI({
      dfs <- files$data()
      if (length(dfs) == 0) return(NULL)
      # 也列每個直欄都標成遺漏的 1–9 代碼（「7 跳答」）：這一行在「依代碼清單」才看得到，照著填才會換掉（第十五輪）
      found <- na_codes_found_text(dfs, keywords = keywords(), hits = upload_code_hits(files), max = 6L,
                                   safe_small = TRUE)
      # 沒有常用代碼、也沒有標籤標成遺漏的值時，用「依代碼清單」選項例子同一套候選（一串 9、比其他值都大），
      # 才不會這裡說「沒有找到」、選項卻寫「例如 97、99」
      runs <- if (!nzchar(found)) na_unlabelled_code_text(dfs) else ""
      shiny::tags$small(
        class = "kit-hint d-block kit-codes-found",
        if (nzchar(found)) {
          # 列出的代碼以外，還有沒有標籤、像遺漏值代碼的值（97、999）時，接在後面
          # 原文：你的檔案裡出現的代碼：
          paste0("\u4f60\u7684\u6a94\u6848\u88e1\u51fa\u73fe\u7684\u4ee3\u78bc\uff1a", found, unlabelled_extra())
        } else if (nzchar(runs)) {
          runs
        } else if (!is.null(na_zapped_text(zapped_now()))) {
          # 自訂遺漏值讀進來時已變成空白（上面 mode_note 有說）：不說「沒有數值標籤寫著遺漏…」
          # 原文：你的檔案裡沒有找到其他遺漏值代碼；有自己的代碼請填在上面。
          "\u4f60\u7684\u6a94\u6848\u88e1\u6c92\u6709\u627e\u5230\u5176\u4ed6\u907a\u6f0f\u503c\u4ee3\u78bc\uff1b\u6709\u81ea\u5df1\u7684\u4ee3\u78bc\u8acb\u586b\u5728\u4e0a\u9762\u3002"
        } else {
          # 原文：你的檔案裡沒有找到常用的遺漏值代碼，也沒有數值標籤寫著「遺漏、不適用…」的值；有自己的代碼請填在上面。
          "\u4f60\u7684\u6a94\u6848\u88e1\u6c92\u6709\u627e\u5230\u5e38\u7528\u7684\u907a\u6f0f\u503c\u4ee3\u78bc\uff0c\u4e5f\u6c92\u6709\u6578\u503c\u6a19\u7c64\u5beb\u8457\u300c\u907a\u6f0f\u3001\u4e0d\u9069\u7528\u2026\u300d\u7684\u503c\uff1b\u6709\u81ea\u5df1\u7684\u4ee3\u78bc\u8acb\u586b\u5728\u4e0a\u9762\u3002"
        }
      )
    })

    output$id_hint <- shiny::renderUI({
      dfs <- files$data()
      found <- if (length(dfs) > 0) {
        na_codes_found_text(dfs, keywords = keywords(), hits = upload_code_hits(files), labels = FALSE)
      } else {
        ""
      }
      if (!nzchar(found)) found <- "9999"
      shiny::tags$small(
        class = "kit-hint d-block",
        # 原文：已預先排除名稱像 ID 的直欄（例如 id、w3id、學號），因為 ID 可能剛好等於遺漏值代碼（例如  | ）。
        paste0("\u5df2\u9810\u5148\u6392\u9664\u540d\u7a31\u50cf ID \u7684\u76f4\u6b04\uff08\u4f8b\u5982 id\u3001w3id\u3001\u5b78\u865f\uff09\uff0c\u56e0\u70ba ID \u53ef\u80fd\u525b\u597d\u7b49\u65bc\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u4f8b\u5982 ", found, "\uff09\u3002")
      )
    })

    output$codes_parsed <- shiny::renderUI({
      p <- codes()
      shiny::tags$div(
        class = "kit-codes-parsed",
        if (length(p$codes) > 0) {
          shiny::tags$small(
            class = "text-muted d-block",
            # 原文：會替換的代碼：
            "\u6703\u66ff\u63db\u7684\u4ee3\u78bc\uff1a",
            paste(
              format(
                p$codes,
                scientific = FALSE,
                trim = TRUE,
                drop0trailing = TRUE
              ),
              # 原文：、
              collapse = "\u3001"
            )
          )
        },
        if (length(p$invalid) > 0) {
          shiny::tags$small(
            class = "text-danger d-block",
            # 原文：這些不是數字，會略過： | 、
            "\u9019\u4e9b\u4e0d\u662f\u6578\u5b57\uff0c\u6703\u7565\u904e\uff1a", paste(p$invalid, collapse = "\u3001")
          )
        }
      )
    })

    # 不處理的欄位：選項為各檔欄位聯集；新出現的欄位若像 ID 則預設選取
    all_cols <- shiny::reactive(unique(unlist(purrr::map(files$data(), names))))
    known_cols <- character(0)
    shiny::observeEvent(all_cols(), {
      cols <- all_cols()
      prev <- input$exclude_cols %||% character(0)
      selected <- union(
        intersect(prev, cols),
        guess_id_cols(setdiff(cols, known_cols))
      )
      known_cols <<- cols
      shiny::updateSelectizeInput(
        session,
        "exclude_cols",
        choices = cols,
        selected = selected
      )
    }, ignoreNULL = FALSE)

    invalidate <- function() {
      if (is.null(result())) return()
      result(NULL)
      stale(TRUE)
      # 原文：執行轉換
      status(kit_stale_status("\u57f7\u884c\u8f49\u63db"))
    }

    # 檔案變動：只是移除或調整順序時，其他檔案的轉換結果仍然有效，直接保留；
    # 加入新檔案時舊結果失效（新檔案還沒轉換）
    shiny::observeEvent(files$data(), {
      res <- result()
      if (is.null(res)) return()
      keys <- files$keys()
      if (length(keys) == 0) {
        result(NULL)
        stale(FALSE)
        status(kit_status())
        return()
      }
      if (!all(keys %in% res$keys)) {
        invalidate()
        return()
      }
      idx <- match(keys, res$keys)
      if (identical(idx, seq_along(res$keys))) return()
      only_order <- length(keys) == length(res$keys)
      result(list(
        keys = res$keys[idx],
        names = res$names[idx],
        shown = if (!is.null(res$shown)) na_file_shown(files),
        data = res$data[idx],
        detail = res$detail[idx],
        summary = na_reorder_summary(res$summary, idx, if (!is.null(res$shown)) na_file_shown(files)),
        settings = res$settings,
        mode = res$mode,
        small = res$small,
        small_big = res$small_big,
        zapped = if (length(res$zapped) == length(res$keys)) {
          stats::setNames(unname(res$zapped[idx]), if (!is.null(res$shown)) na_file_shown(files) else res$names[idx])
        }
      ))
      status(kit_done_status(if (only_order) {
        # 原文：檔案的順序改了，轉換結果不變，不用重新執行。
        "\u6a94\u6848\u7684\u9806\u5e8f\u6539\u4e86\uff0c\u8f49\u63db\u7d50\u679c\u4e0d\u8b8a\uff0c\u4e0d\u7528\u91cd\u65b0\u57f7\u884c\u3002"
      } else {
        paste0(
          # 原文：檔案已移除；其他  |  個檔案的轉換結果保留，不用重新執行。
          "\u6a94\u6848\u5df2\u79fb\u9664\uff1b\u5176\u4ed6 ", kit_num(length(keys)), " \u500b\u6a94\u6848\u7684\u8f49\u63db\u7d50\u679c\u4fdd\u7559\uff0c\u4e0d\u7528\u91cd\u65b0\u57f7\u884c\u3002"
        )
      }))
    }, ignoreInit = TRUE)

    # 實際影響轉換的設定（另一種判斷方式的輸入框改了不算）
    current_settings <- function() {
      list(
        mode = mode(),
        codes = if (mode() == "codes") codes()$codes,
        match_text = if (mode() == "codes") isTRUE(input$match_text),
        keywords = if (mode() == "labels") keywords(),
        exclude = sort(input$exclude_cols %||% character(0)),
        by_col = if (mode() == "codes") by_col()$map,
        user_na = user_na_on()
      )
    }
    same_settings <- function(a, b) {
      # 排除欄只比對目前檔案裡有的欄：移除檔案時，它的 ID 從清單消失不算改設定
      cols <- all_cols()
      a$exclude <- intersect(a$exclude, cols)
      b$exclude <- intersect(b$exclude, cols)
      identical(a, b)
    }

    # 代碼、判斷方式、關鍵字、排除欄、文字比對改了：舊結果失效
    shiny::observeEvent(
      list(
        input$na_mode, input$codes, input$keywords, input$exclude_cols,
        input$match_text, all_cols(), input$codes_by_col, input$user_na_to_na
      ),
      {
        res <- result()
        if (!is.null(res) && !same_settings(res$settings, current_settings())) invalidate()
      },
      ignoreInit = TRUE, ignoreNULL = FALSE
    )

    # 下一步：有 2 個以上的檔案時，「並排」（橫向資料串接）和「疊起來」（直向波次疊加）一樣列出來
    output$next_step <- shiny::renderUI({
      if (is.null(result()) || length(files$keys()) < 2) return(NULL)
      kit_next_step(shiny::tagList(
        if (isTRUE(input$use_downstream)) {
          # 原文：後面的分頁會用這一頁的結果；改了設定要再按一次「執行轉換」。
          "\u5f8c\u9762\u7684\u5206\u9801\u6703\u7528\u9019\u4e00\u9801\u7684\u7d50\u679c\uff1b\u6539\u4e86\u8a2d\u5b9a\u8981\u518d\u6309\u4e00\u6b21\u300c\u57f7\u884c\u8f49\u63db\u300d\u3002"
        } else {
          # 原文：已處理，但沒有勾選「後面的分頁使用處理後的資料」，後面的分頁仍用原始資料。要用處理後的資料，請勾選上面的選項（遺漏值不用重新執行；篩選過的話，篩選要再按一次「執行篩選」）。
          "\u5df2\u8655\u7406\uff0c\u4f46\u6c92\u6709\u52fe\u9078\u300c\u5f8c\u9762\u7684\u5206\u9801\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\u300d\uff0c\u5f8c\u9762\u7684\u5206\u9801\u4ecd\u7528\u539f\u59cb\u8cc7\u6599\u3002\u8981\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\uff0c\u8acb\u52fe\u9078\u4e0a\u9762\u7684\u9078\u9805\uff08\u907a\u6f0f\u503c\u4e0d\u7528\u91cd\u65b0\u57f7\u884c\uff1b\u7be9\u9078\u904e\u7684\u8a71\uff0c\u7be9\u9078\u8981\u518d\u6309\u4e00\u6b21\u300c\u57f7\u884c\u7be9\u9078\u300d\uff09\u3002"
        },
        kit_combine_choices(ns)
      ), button = kit_combine_buttons(ns))
    })
    watch_combine_links(input, goto)

    output$summary <- shiny::renderTable(
      result()$summary, digits = 0, format.args = list(big.mark = ",")
    )

    view <- shiny::reactive({
      res <- result()
      i <- suppressWarnings(as.integer(input$view_file))
      if (is.null(res) || length(i) == 0 || is.na(i) || i > length(res$data)) {
        return(NULL)
      }
      list(
        data = res$data[[i]],
        detail = res$detail[[i]],
        name = res$names[[i]]
      )
    })

    output$detail <- shiny::renderTable({
      v <- view()
      shiny::req(v)
      # 原文：說明 | 這個檔案沒有符合遺漏值代碼的值
      if (is.null(v$detail)) return(data.frame("\u8aaa\u660e" = "\u9019\u500b\u6a94\u6848\u6c92\u6709\u7b26\u5408\u907a\u6f0f\u503c\u4ee3\u78bc\u7684\u503c"))
      v$detail
    }, striped = TRUE, spacing = "s", digits = 0, format.args = list(big.mark = ","))

    output$preview_meta <- shiny::renderText({
      v <- view()
      shiny::req(v)
      kit_rows_note(nrow(v$data), ncol(v$data), KIT_PREVIEW_ROWS, KIT_PREVIEW_COLS)
    })

    output$preview <- shiny::renderTable({
      v <- view()
      shiny::req(v)
      # 原文：直欄
      replaced <- if (is.null(v$detail)) character(0) else v$detail[["\u76f4\u6b04"]]
      kit_preview_table(v$data, priority_cols = c(input$exclude_cols, replaced))
    }, striped = TRUE, spacing = "s")

    kit_download_server(
      session, output,
      data_fn = function() view()$data,
      filename_fn = function(ext) na_export_name(view()$name, ext),
      # 原文：執行轉換
      run_label = "\u57f7\u884c\u8f49\u63db"
    )

    use_processed <- shiny::reactive({
      res <- result()
      isTRUE(input$use_downstream) && !is.null(res) &&
        identical(res$keys, files$keys())
    })

    # 有處理好、檔案也沒變的結果（不管有沒有勾選往後傳）：後面的分頁用來說「已處理，但沒有勾選」
    processed <- shiny::reactive({
      res <- result()
      !is.null(res) && identical(res$keys, files$keys())
    })
    source_now <- shiny::reactive({
      if (use_processed()) {
        "na"
      } else if (stale() && isTRUE(input$use_downstream)) {
        "stale"
      } else {
        "raw"
      }
    })
    # 「檔案上傳」比這一頁先建立，拿不到這一頁的回傳值：放在 session$userData（和 kit_active_tab 一樣）
    session$userData$kit_missing_source <- source_now
    # 上傳頁也要知道「已處理，但沒有勾選」（kit_processed_not_used() 的說法）
    session$userData$kit_missing_processed <- processed

    list(
      result = tab$result,
      code = page_code,
      data = shiny::reactive(
        if (use_processed()) result()$data else files$data()
      ),
      processed = processed,
      # "stale"：② 的結果因為設定或檔案改了而清除，還沒重新執行（後面的分頁用原始資料並提醒）
      source = source_now,
      code_cells = shiny::reactive(
        count_code_cells(files$data(), keywords = keywords(), hits = upload_code_hits(files))
      ),
      # 這一頁的狀態（步驟分頁打 ✓ 用）
      state = tab$state
    )
  })
}

# 「怎麼判斷遺漏值？」的兩個選項；example 是資料裡真的有的代碼（kit_example_missing_codes()），
# 沒有檔案時是 9999
na_mode_choices <- function(example = "9999") {
  # 原文：、
  ex <- paste(example, collapse = "\u3001")
  stats::setNames(
    c("codes", "labels"),
    c(
      # 原文：依代碼清單：同一組代碼套用到所有直欄（例如  | ）
      paste0("\u4f9d\u4ee3\u78bc\u6e05\u55ae\uff1a\u540c\u4e00\u7d44\u4ee3\u78bc\u5957\u7528\u5230\u6240\u6709\u76f4\u6b04\uff08\u4f8b\u5982 ", ex, "\uff09"),
      # 原文：依 SPSS 數值標籤：每一個直欄只轉換標籤寫著「遺漏、跳答、不適用…」的值
      "\u4f9d SPSS \u6578\u503c\u6a19\u7c64\uff1a\u6bcf\u4e00\u500b\u76f4\u6b04\u53ea\u8f49\u63db\u6a19\u7c64\u5beb\u8457\u300c\u907a\u6f0f\u3001\u8df3\u7b54\u3001\u4e0d\u9069\u7528\u2026\u300d\u7684\u503c"
    )
  )
}

# 依數值標籤換掉的代碼落在 1–9 的直欄（「7 沒有上網過_跳答」這種可能是一般選項的代碼；
# 「9 拒答」只是遺漏值，不列：na_small_answer_codes()）
# dfs：轉換前的資料；converted：replace_na_by_labels() 的結果
# 回傳具名文字向量：名稱是直欄，值是代碼（「7」「3、6」）；沒有時 character(0)
na_small_codes <- function(dfs, converted, keywords) {
  out <- list()
  for (i in seq_along(dfs)) {
    detail <- converted[[i]]$detail
    if (is.null(detail)) next
    # 原文：直欄
    for (col in detail[["\u76f4\u6b04"]]) {
      x <- dfs[[i]][[col]]
      codes <- unname(na_small_answer_codes(x, keywords))
      codes <- codes[vapply(codes, function(v) any(na_code_hits(x, v)), logical(1))]
      if (length(codes) > 0) out[[col]] <- sort(union(out[[col]], codes))
    }
  }
  # 原文：、
  vapply(out, function(v) paste(num_to_text(v), collapse = "\u3001"), character(1))
}

# 沒有常用代碼、也沒有標籤標成遺漏的值時，資料裡像遺漏值代碼的值（kit_example_missing_codes() 的一串 9）：
# 「你的檔案裡有像遺漏值代碼的值：97、999（…請先確認…）」；沒有時 ""
# skip：已經在「你的檔案裡出現的代碼」列出來的代碼（na_listed_code_values()）：不再列，只留沒有標籤的
# 第十五輪：每一個出現的直欄都有數值標籤的值（TDCYP 的「97 不知道或不清楚」）不列，
# 才不會把有標籤的值說成「沒有數值標籤說它們是遺漏值」
na_unlabelled_code_text <- function(dfs, skip = NULL) {
  ex <- if (is.null(skip)) {
    kit_example_missing_codes(dfs, n = 6, fallback = character(0))
  } else {
    all <- kit_example_missing_codes(dfs, n = Inf, fallback = character(0))
    all <- all[!suppressWarnings(as.numeric(all)) %in% skip]
    all[na_has_unlabelled(dfs, all)]
  }
  if (is.null(skip)) ex <- ex[na_has_unlabelled(dfs, ex)]
  ex <- utils::head(ex, 6)
  if (length(ex) == 0) return("")
  paste0(
    # 原文：你的檔案裡有像遺漏值代碼的值：
    "\u4f60\u7684\u6a94\u6848\u88e1\u6709\u50cf\u907a\u6f0f\u503c\u4ee3\u78bc\u7684\u503c\uff1a",
    # 原文：、
    paste(ex, collapse = "\u3001"),
    # 第十五輪：有標籤的直欄不算（TDCYP 的 97 多半有「不知道或不清楚」標籤），說清楚只算沒有標籤的直欄
    # 原文：（只算沒有這個值的數值標籤的格子，請先確認不是真的值）
    "\uff08\u53ea\u7b97\u6c92\u6709\u9019\u500b\u503c\u7684\u6578\u503c\u6a19\u7c64\u7684\u683c\u5b50\uff0c\u8acb\u5148\u78ba\u8a8d\u4e0d\u662f\u771f\u7684\u503c\uff09"
  )
}

# values（文字，「97」）各自有沒有出現在某個直欄（不含 ID 欄）、而那個直欄沒有這個值的數值標籤
# （給 na_unlabelled_code_text()：只有標籤是「97 不知道」的 97 不算沒有標籤）
na_has_unlabelled <- function(dfs, values) {
  num <- suppressWarnings(as.numeric(values))
  out <- rep(FALSE, length(values))
  if (length(values) == 0) return(out)
  for (df in dfs) {
    for (col in setdiff(names(df), guess_id_cols(names(df)))) {
      x <- df[[col]]
      if (!is.numeric(x) || all(out)) next
      lab <- attr(x, "labels", exact = TRUE)
      labelled <- if (length(lab) > 0 && is.numeric(lab)) num %in% as.numeric(unclass(lab)) else rep(FALSE, length(num))
      todo <- !out & !labelled & !is.na(num)
      if (any(todo)) out[todo] <- num[todo] %in% as.numeric(unclass(x))
    }
  }
  out
}

# 「你的檔案裡出現的代碼」會列的代碼：常用代碼，以及數值標籤標成遺漏的值（預設關鍵字和使用者填的關鍵字）
# 給 na_unlabelled_code_text(skip = ) 用：那一行已經有的代碼不再說「沒有數值標籤」
na_listed_code_values <- function(dfs, keywords = character(0)) {
  words <- union(parse_na_keywords(kit_na_label_keywords_default()), keywords)
  out <- parse_na_codes(kit_na_codes_default())$codes
  memo <- new.env(parent = emptyenv())
  for (df in dfs) {
    for (col in names(df)) {
      lab <- attr(df[[col]], "labels", exact = TRUE)
      if (length(lab) == 0 || !is.numeric(lab)) next
      key <- paste(c(names(lab), format(unclass(lab), digits = 15)), collapse = "\r")
      if (exists(key, envir = memo, inherits = FALSE)) next
      assign(key, TRUE, envir = memo)
      codes <- label_na_codes_of(df[[col]], words)
      if (is.numeric(codes)) out <- union(out, as.numeric(unname(codes)))
    }
  }
  out
}

# 「你的檔案裡出現的代碼：…」後面接上沒有標籤、像遺漏值代碼的值（97、999）；沒有時 ""
na_unlabelled_extra <- function(dfs, keywords = character(0)) {
  extra <- na_unlabelled_code_text(dfs, skip = na_listed_code_values(dfs, keywords))
  # 原文：。
  if (nzchar(extra)) paste0("\u3002", extra) else ""
}

# 依數值標籤、有換到格子時：範圍內沒換、資料裡還留著的值（label_na_in_range_info()）；沒有時 NULL
# 第十五輪：不再說「可能是真的答案」。「95 不適用」留著是因為同一直欄有不當成遺漏值的「97 不知道」：
# 說是哪些直欄、真正的原因，請使用者分析前先檢查。只說明，不叫人改用代碼清單（會套到每一個直欄，
# 體重 95–99 這種真值也會換掉）。
na_in_range_text <- function(info) {
  if (is.null(info) || nrow(info) == 0) return(NULL)
  info <- info[info$n > 0, , drop = FALSE]
  if (nrow(info) == 0) return(NULL)
  # 原文：、 | …
  few <- function(x, k) paste0(paste(utils::head(x, k), collapse = "\u3001"), if (length(x) > k) "\u2026" else "")
  # 第十七輪：照直欄分開寫「yn2 的 2 沒有_請跳答（44 格）、only 的 95 不適用（3 格）」，
  # 不再把不同直欄的代碼寫成一串（讀起來像每一欄都留著每一個代碼）
  # 同一直欄、同一個代碼在好幾個檔案裡：格數加起來
  items <- function(d) {
    d <- stats::aggregate(n ~ col + text, data = d, FUN = sum)
    d <- d[order(match(d$col, unique(info$col)), d$text), , drop = FALSE]
    # 原文： 的  | （ |  格）
    shown <- paste0(d$col, " \u7684 ", d$text, "\uff08", kit_num(d$n), " \u683c\uff09")
    cols <- unique(d$col)
    paste0(
      few(shown, 4),
      # 原文：等  |  個直欄，共  |  格
      if (length(shown) > 4) paste0(" \u7b49 ", kit_num(length(cols)), " \u500b\u76f4\u6b04\uff0c\u5171 ", kit_num(sum(d$n)), " \u683c")
    )
  }
  a <- info[nzchar(info$blocker), , drop = FALSE]
  b <- info[!nzchar(info$blocker), , drop = FALSE]
  part_a <- if (nrow(a) > 0) {
    paste0(
      # 原文：這些直欄還有不當成遺漏值的代碼（
      "\u9019\u4e9b\u76f4\u6b04\u9084\u6709\u4e0d\u7576\u6210\u907a\u6f0f\u503c\u7684\u4ee3\u78bc\uff08", few(unique(a$blocker), 2),
      # 原文：），比它小的有標籤代碼照範圍規則當成答案留著，沒有換成 NA：
      "\uff09\uff0c\u6bd4\u5b83\u5c0f\u7684\u6709\u6a19\u7c64\u4ee3\u78bc\u7167\u7bc4\u570d\u898f\u5247\u7576\u6210\u7b54\u6848\u7559\u8457\uff0c\u6c92\u6709\u63db\u6210 NA\uff1a",
      # 原文：。分析前請先檢查這些直欄。
      items(a), "\u3002\u5206\u6790\u524d\u8acb\u5148\u6aa2\u67e5\u9019\u4e9b\u76f4\u6b04\u3002"
    )
  }
  part_b <- if (nrow(b) > 0) {
    paste0(
      # 原文：標籤含上面關鍵字的值在同一直欄其他選項的範圍內，照範圍規則當成答案留著，沒有換成 NA：
      "\u6a19\u7c64\u542b\u4e0a\u9762\u95dc\u9375\u5b57\u7684\u503c\u5728\u540c\u4e00\u76f4\u6b04\u5176\u4ed6\u9078\u9805\u7684\u7bc4\u570d\u5167\uff0c\u7167\u7bc4\u570d\u898f\u5247\u7576\u6210\u7b54\u6848\u7559\u8457\uff0c\u6c92\u6709\u63db\u6210 NA\uff1a",
      # 原文：。
      items(b), "\u3002"
    )
  }
  # 原文：依數值標籤：
  paste0("\u4f9d\u6578\u503c\u6a19\u7c64\uff1a", part_a, part_b)
}

# 狀態框第一行：1–9 的代碼被換成空白的直欄，最多列 KIT_SMALL_CODE_COLS 個；沒有時 NULL
# big：這些直欄裡依標籤也換掉的其他代碼（na_small_codes_big()）：加到「不要處理的直欄」後也會留著，照實說
# 第十三輪：不再建議「改用依代碼清單、只填大的代碼」。代碼清單套到每一個直欄，TDCYP 照做會多換掉
# 「97 不知道」和沒有標籤的真值（體重 99 公斤）；加到「不要處理的直欄」只動這幾欄，其他直欄的結果不變
KIT_SMALL_CODE_COLS <- 30L
na_small_codes_text <- function(small, big = character(0)) {
  if (length(small) == 0) return(NULL)
  shown <- utils::head(small, KIT_SMALL_CODE_COLS)
  paste0(
    # 原文：這些直欄有 1–9 之間的代碼被換成空白，可能是一般選項，請在下面「各直欄替換格數」確認：
    "\u9019\u4e9b\u76f4\u6b04\u6709 1\u20139 \u4e4b\u9593\u7684\u4ee3\u78bc\u88ab\u63db\u6210\u7a7a\u767d\uff0c\u53ef\u80fd\u662f\u4e00\u822c\u9078\u9805\uff0c\u8acb\u5728\u4e0b\u9762\u300c\u5404\u76f4\u6b04\u66ff\u63db\u683c\u6578\u300d\u78ba\u8a8d\uff1a",
    # 原文：（ | ） | 、
    paste0(names(shown), "\uff08", shown, "\uff09", collapse = "\u3001"),
    # 原文：等  |  個直欄
    if (length(small) > length(shown)) paste0("\u7b49 ", kit_num(length(small)), " \u500b\u76f4\u6b04"),
    # 原文：。要留著這些代碼的話，把這些直欄加到「不要處理的直欄」，再按一次「執行轉換」。
    "\u3002\u8981\u7559\u8457\u9019\u4e9b\u4ee3\u78bc\u7684\u8a71\uff0c\u628a\u9019\u4e9b\u76f4\u6b04\u52a0\u5230\u300c\u4e0d\u8981\u8655\u7406\u7684\u76f4\u6b04\u300d\uff0c\u518d\u6309\u4e00\u6b21\u300c\u57f7\u884c\u8f49\u63db\u300d\u3002",
    if (length(big) > 0) {
      # 原文：這些直欄整欄不處理（ | 、 |  也會留著），其他直欄換的格子不變。
      paste0("\u9019\u4e9b\u76f4\u6b04\u6574\u6b04\u4e0d\u8655\u7406\uff08", paste(big, collapse = "\u3001"), " \u4e5f\u6703\u7559\u8457\uff09\uff0c\u5176\u4ed6\u76f4\u6b04\u63db\u7684\u683c\u5b50\u4e0d\u8b8a\u3002")
    } else {
      # 原文：這些直欄整欄不處理，其他直欄換的格子不變。
      "\u9019\u4e9b\u76f4\u6b04\u6574\u6b04\u4e0d\u8655\u7406\uff0c\u5176\u4ed6\u76f4\u6b04\u63db\u7684\u683c\u5b50\u4e0d\u8b8a\u3002"
    },
    # 原文：不建議改用「依代碼清單」：清單裡的代碼會套到每一個直欄，沒有標籤的真值（例如體重 99 公斤）也會被換掉。
    "\u4e0d\u5efa\u8b70\u6539\u7528\u300c\u4f9d\u4ee3\u78bc\u6e05\u55ae\u300d\uff1a\u6e05\u55ae\u88e1\u7684\u4ee3\u78bc\u6703\u5957\u5230\u6bcf\u4e00\u500b\u76f4\u6b04\uff0c\u6c92\u6709\u6a19\u7c64\u7684\u771f\u503c\uff08\u4f8b\u5982\u9ad4\u91cd 99 \u516c\u65a4\uff09\u4e5f\u6703\u88ab\u63db\u6389\u3002"
  )
}

# 1–9 提醒的直欄裡，依標籤也換掉的其他代碼（98、99 這類）：把直欄加到「不要處理的直欄」後，
# 這些代碼也會留著。dfs：轉換前的資料；small：na_small_codes() 的結果；只算資料裡真的有的值
# 回傳文字向量（由小到大）；沒有時 character(0)
na_small_codes_big <- function(dfs, small, keywords) {
  if (length(small) == 0) return(character(0))
  num <- numeric(0)
  txt <- character(0)
  for (df in dfs) {
    for (col in intersect(names(small), names(df))) {
      x <- df[[col]]
      codes <- label_na_codes_of(x, keywords)
      if (length(codes) == 0) next
      codes <- unname(codes)
      if (is.numeric(codes)) codes <- setdiff(codes, na_small_answer_codes(x, keywords))
      codes <- codes[vapply(codes, function(v) any(na_code_hits(x, v)), logical(1))]
      if (is.numeric(codes)) num <- union(num, codes) else txt <- union(txt, trimws(codes))
    }
  }
  c(num_to_text(sort(num)), sort(txt))
}

# 讀進來時 SPSS 自訂遺漏值已變成空白的檔案（read_data_file() 的 user_na_cols）：狀態框說一句，
# t5 換的格數少才不會被看成沒處理。zapped：具名整數（名稱是檔案稱呼）；沒有時 NULL
# after：FALSE 時是執行前的說明（不提「上面的格數」）
na_zapped_text <- function(zapped, after = TRUE) {
  zapped <- zapped[!is.na(zapped) & zapped > 0]
  if (length(zapped) == 0) return(NULL)
  paste0(
    # 原文： 有  |  個直欄 | 、
    paste0(names(zapped), " \u6709 ", kit_num(zapped), " \u500b\u76f4\u6b04", collapse = "\u3001"),
    if (isTRUE(after)) {
      # 原文：的 SPSS 自訂遺漏值，讀進來時已變成空白，不在上面的格數裡。
      "\u7684 SPSS \u81ea\u8a02\u907a\u6f0f\u503c\uff0c\u8b80\u9032\u4f86\u6642\u5df2\u8b8a\u6210\u7a7a\u767d\uff0c\u4e0d\u5728\u4e0a\u9762\u7684\u683c\u6578\u88e1\u3002"
    } else {
      # 原文：的 SPSS 自訂遺漏值，讀進來時已變成空白。
      "\u7684 SPSS \u81ea\u8a02\u907a\u6f0f\u503c\uff0c\u8b80\u9032\u4f86\u6642\u5df2\u8b8a\u6210\u7a7a\u767d\u3002"
    }
  )
}

# 結果表裡的檔案稱呼：和「篩選與摘要」一樣是「t1（emo_w1.sav）」（沒有波次名稱時只有檔名）
na_file_shown <- function(files) {
  nm <- files$names()
  lab <- if (is.function(files$labels)) files$labels() else NULL
  if (length(lab) != length(nm)) return(nm)
  file_display_name(lab, nm)
}

# 調整順序或移除檔案後的摘要表：照新的順序取列，檔案稱呼換成現在的波次名稱
na_reorder_summary <- function(summary, idx, shown = NULL) {
  out <- summary[idx, , drop = FALSE]
  # 原文：檔案
  if (length(shown) == nrow(out)) out[["\u6a94\u6848"]] <- shown
  out
}

# 各檔案替換摘要表（file_names：給使用者看的檔案稱呼）
na_summary_table <- function(file_names, dfs, converted) {
  tibble::tibble(
    # 原文：檔案
    "\u6a94\u6848" = file_names,
    # 原文：橫列數
    "\u6a6b\u5217\u6578" = purrr::map_int(dfs, nrow),
    # 原文：直欄數
    "\u76f4\u6b04\u6578" = purrr::map_int(dfs, ncol),
    # 原文：有替換的直欄數
    "\u6709\u66ff\u63db\u7684\u76f4\u6b04\u6578" = purrr::map_int(converted, function(x) {
      if (is.null(x$detail)) 0L else nrow(x$detail)
    }),
    # 原文：替換為NA的格數
    "\u66ff\u63db\u70baNA\u7684\u683c\u6578" = purrr::map_int(converted, function(x) {
      # 原文：合計
      if (is.null(x$detail)) 0L else as.integer(sum(x$detail[["\u5408\u8a08"]]))
    })
  )
}

# 頁首的圖解：遺漏值代碼變成空白
missing_diagram <- function() {
  kit_diagram(
    # 原文：處理前
    before = kit_dg_table(data.frame(id = c(1, 2), q1 = c(4, 9999), q2 = c(99, 3)), "\u8655\u7406\u524d"),
    # 原文：處理後
    after = kit_dg_table(data.frame(id = c(1, 2), q1 = c(4, NA), q2 = c(NA, 3)), "\u8655\u7406\u5f8c"),
    # 原文：遺漏值代碼（例如 99、9999）改成空白（NA）；其他的值不變
    caption = "\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u4f8b\u5982 99\u30019999\uff09\u6539\u6210\u7a7a\u767d\uff08NA\uff09\uff1b\u5176\u4ed6\u7684\u503c\u4e0d\u8b8a"
  )
}

# 轉換後還像遺漏值代碼的格數與代碼（不算不要處理的直欄、個別設定代碼的直欄）
# labelled_only：「依數值標籤」時只算有數值標籤的值（沒有標籤的 9999 可能是真的金額，也沒有標籤字可加）
na_left_over <- function(dfs, exclude = character(0), by_col = list(), keywords = NULL, labelled_only = FALSE) {
  skip <- union(exclude, names(by_col))
  kw <- keywords %||% parse_na_keywords(kit_na_label_keywords_default())
  # 很多直欄的數值標籤一模一樣（同一個量表）：同樣的標籤只判斷一次
  memo <- new.env(parent = emptyenv())
  dfs <- purrr::map(dfs, function(df) {
    df <- df[setdiff(names(df), skip)]
    # 1–9 裡可能是一般選項的代碼（「7 沒有上網過_跳答」，na_small_answer_codes()）不算還沒換的代碼：
    # 照 1–9 提醒改用「依代碼清單」留下它們之後，不要再叫人把它們填進清單
    for (col in names(df)) {
      lab <- attr(df[[col]], "labels", exact = TRUE)
      if (length(lab) == 0 || !is.numeric(lab)) next
      key <- paste(c(names(lab), format(unclass(lab), digits = 15)), collapse = "\r")
      if (!exists(key, envir = memo, inherits = FALSE)) {
        assign(key, na_small_answer_codes(df[[col]], kw), envir = memo)
      }
      keep <- get(key, envir = memo, inherits = FALSE)
      if (length(keep) == 0) next
      x <- df[[col]]
      x[na_code_hits(x, keep)] <- NA
      df[[col]] <- x
    }
    if (!isTRUE(labelled_only)) return(df)
    has_labels <- vapply(df, function(x) length(attr(x, "labels", exact = TRUE)) > 0, logical(1))
    df <- df[has_labels]
    for (col in names(df)) {
      x <- df[[col]]
      lab <- attr(x, "labels", exact = TRUE)
      if (!is.numeric(x) || !is.numeric(lab)) next
      v <- as.numeric(unclass(x))
      off <- !is.na(v) & !(v %in% as.numeric(unclass(lab)))
      if (any(off)) {
        x[off] <- NA
        df[[col]] <- x
      }
    }
    df
  })
  n <- count_code_cells(dfs, keywords = keywords)
  list(n = n, codes = if (n > 0) na_codes_found_text(dfs, keywords = keywords) else "")
}
