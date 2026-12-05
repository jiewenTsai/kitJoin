# 篩選與摘要
#
# 上半是篩選（保留哪些欄、哪些列、排序），結果往後傳給串接、疊加等分頁；
# 下半是分組摘要（人數、平均數…），只用來看，不往後傳。
# 每個檔案各自設定：輸入的 id 後面接檔案代號（keep_cols_f1），條件一列一個編號（c3_col）。
# 換檔案時畫面重畫，初始值從 input 拿（isolate），所以每個檔案的設定都留著。

# 選欄框的標題（跟著模式換）
FILTER_KEEP_LABEL <- c(
  # 原文：要保留的直欄（點選；沒挑＝全部保留）
  include = "\u8981\u4fdd\u7559\u7684\u76f4\u6b04\uff08\u9ede\u9078\uff1b\u6c92\u6311\uff1d\u5168\u90e8\u4fdd\u7559\uff09",
  # 原文：要拿掉的直欄（點選；其餘全部保留）
  exclude = "\u8981\u62ff\u6389\u7684\u76f4\u6b04\uff08\u9ede\u9078\uff1b\u5176\u9918\u5168\u90e8\u4fdd\u7559\uff09"
)

# 摘要的表在畫面上最多列幾列（下載的檔案是全部）
SUMMARY_SHOW_ROWS <- 500L

# 篩選與摘要的頁面：骨架是 kitDesign::kit_run_tab_ui()，下面另外一塊是摘要
mod_filter_ui <- function(id) {
  ns <- shiny::NS(id)
  section <- function(title) shiny::tags$h5(class = "mt-3", title)
  shiny::tagList(
    kit_run_tab_ui(
      # 原文：執行篩選
      id, "\u57f7\u884c\u7be9\u9078",
      guide = kit_tab_guide(
        goal = paste0(
          # 原文：依條件留下需要的橫列與直欄（例如只留男生、只留有語言分數的人），也可以排序；
          "\u4f9d\u689d\u4ef6\u7559\u4e0b\u9700\u8981\u7684\u6a6b\u5217\u8207\u76f4\u6b04\uff08\u4f8b\u5982\u53ea\u7559\u7537\u751f\u3001\u53ea\u7559\u6709\u8a9e\u8a00\u5206\u6578\u7684\u4eba\uff09\uff0c\u4e5f\u53ef\u4ee5\u6392\u5e8f\uff1b",
          # 原文：下面還可以看各組的人數、平均數。這一步是選用的。
          "\u4e0b\u9762\u9084\u53ef\u4ee5\u770b\u5404\u7d44\u7684\u4eba\u6578\u3001\u5e73\u5747\u6578\u3002\u9019\u4e00\u6b65\u662f\u9078\u7528\u7684\u3002"
        ),
        steps = kit_steps(
          # 原文：有好幾個檔案時，先選要設定的檔案（每個檔案各自設定；沒設定的檔案原樣往後傳）
          "\u6709\u597d\u5e7e\u500b\u6a94\u6848\u6642\uff0c\u5148\u9078\u8981\u8a2d\u5b9a\u7684\u6a94\u6848\uff08\u6bcf\u500b\u6a94\u6848\u5404\u81ea\u8a2d\u5b9a\uff1b\u6c92\u8a2d\u5b9a\u7684\u6a94\u6848\u539f\u6a23\u5f80\u5f8c\u50b3\uff09",
          # 原文：選要保留的直欄（不選＝全部保留）
          "\u9078\u8981\u4fdd\u7559\u7684\u76f4\u6b04\uff08\u4e0d\u9078\uff1d\u5168\u90e8\u4fdd\u7559\uff09",
          # 原文：按「加一個條件」：選直欄 → 選比較方式 → 選或填值
          "\u6309\u300c\u52a0\u4e00\u500b\u689d\u4ef6\u300d\uff1a\u9078\u76f4\u6b04 \u2192 \u9078\u6bd4\u8f03\u65b9\u5f0f \u2192 \u9078\u6216\u586b\u503c",
          # 原文：（選用）選排序的直欄
          "\uff08\u9078\u7528\uff09\u9078\u6392\u5e8f\u7684\u76f4\u6b04",
          # 原文：按「執行篩選」，看每個檔案留下幾橫列、有幾橫列是因為空白而排除
          "\u6309\u300c\u57f7\u884c\u7be9\u9078\u300d\uff0c\u770b\u6bcf\u500b\u6a94\u6848\u7559\u4e0b\u5e7e\u6a6b\u5217\u3001\u6709\u5e7e\u6a6b\u5217\u662f\u56e0\u70ba\u7a7a\u767d\u800c\u6392\u9664",
          # 原文：最下面的「摘要」可以算各組的人數、平均數；摘要只用來看，不會傳到後面的分頁
          "\u6700\u4e0b\u9762\u7684\u300c\u6458\u8981\u300d\u53ef\u4ee5\u7b97\u5404\u7d44\u7684\u4eba\u6578\u3001\u5e73\u5747\u6578\uff1b\u6458\u8981\u53ea\u7528\u4f86\u770b\uff0c\u4e0d\u6703\u50b3\u5230\u5f8c\u9762\u7684\u5206\u9801"
        ),
        output = paste0(
          # 原文：每個檔案各自篩選。後面的分頁（串接、疊加、流失樣本、kits 作答檔、長/寬格式轉換）
          "\u6bcf\u500b\u6a94\u6848\u5404\u81ea\u7be9\u9078\u3002\u5f8c\u9762\u7684\u5206\u9801\uff08\u4e32\u63a5\u3001\u758a\u52a0\u3001\u6d41\u5931\u6a23\u672c\u3001kits \u4f5c\u7b54\u6a94\u3001\u9577/\u5bec\u683c\u5f0f\u8f49\u63db\uff09",
          # 原文：會用篩選後的資料。也可以直接下載篩選後的檔案。
          "\u6703\u7528\u7be9\u9078\u5f8c\u7684\u8cc7\u6599\u3002\u4e5f\u53ef\u4ee5\u76f4\u63a5\u4e0b\u8f09\u7be9\u9078\u5f8c\u7684\u6a94\u6848\u3002"
        ),
        note = paste0(
          # 原文：條件用到的直欄是空白時，「大於」「等於」這類比較判斷不了，那一個橫列不會留下；
          "\u689d\u4ef6\u7528\u5230\u7684\u76f4\u6b04\u662f\u7a7a\u767d\u6642\uff0c\u300c\u5927\u65bc\u300d\u300c\u7b49\u65bc\u300d\u9019\u985e\u6bd4\u8f03\u5224\u65b7\u4e0d\u4e86\uff0c\u90a3\u4e00\u500b\u6a6b\u5217\u4e0d\u6703\u7559\u4e0b\uff1b",
          # 原文：狀態框會寫出有幾橫列是這樣排除的。要留下空白的橫列，加一個「是空白」的條件，
          "\u72c0\u614b\u6846\u6703\u5beb\u51fa\u6709\u5e7e\u6a6b\u5217\u662f\u9019\u6a23\u6392\u9664\u7684\u3002\u8981\u7559\u4e0b\u7a7a\u767d\u7684\u6a6b\u5217\uff0c\u52a0\u4e00\u500b\u300c\u662f\u7a7a\u767d\u300d\u7684\u689d\u4ef6\uff0c",
          # 原文：再選「任一條件符合」。
          "\u518d\u9078\u300c\u4efb\u4e00\u689d\u4ef6\u7b26\u5408\u300d\u3002"
        ),
        technical = paste0(
          # 原文：照 dplyr 的順序：filter() 篩橫列（全部符合用逗號，任一符合用 |；條件算出 NA 的橫列不留下），
          "\u7167 dplyr \u7684\u9806\u5e8f\uff1afilter() \u7be9\u6a6b\u5217\uff08\u5168\u90e8\u7b26\u5408\u7528\u9017\u865f\uff0c\u4efb\u4e00\u7b26\u5408\u7528 |\uff1b\u689d\u4ef6\u7b97\u51fa NA \u7684\u6a6b\u5217\u4e0d\u7559\u4e0b\uff09\uff0c",
          # 原文：arrange() 排序（desc() 是由大到小，空白排最後），select() 選直欄。
          "arrange() \u6392\u5e8f\uff08desc() \u662f\u7531\u5927\u5230\u5c0f\uff0c\u7a7a\u767d\u6392\u6700\u5f8c\uff09\uff0cselect() \u9078\u76f4\u6b04\u3002",
          # 原文：「包含文字」用 grepl(fixed = TRUE)，照字面比對，不是正規表示式。
          "\u300c\u5305\u542b\u6587\u5b57\u300d\u7528 grepl(fixed = TRUE)\uff0c\u7167\u5b57\u9762\u6bd4\u5c0d\uff0c\u4e0d\u662f\u6b63\u898f\u8868\u793a\u5f0f\u3002",
          # 原文：「是其中之一」用 %in%：空白不屬於任何一個值，所以「不是其中之一」會留下空白的橫列。
          "\u300c\u662f\u5176\u4e2d\u4e4b\u4e00\u300d\u7528 %in%\uff1a\u7a7a\u767d\u4e0d\u5c6c\u65bc\u4efb\u4f55\u4e00\u500b\u503c\uff0c\u6240\u4ee5\u300c\u4e0d\u662f\u5176\u4e2d\u4e4b\u4e00\u300d\u6703\u7559\u4e0b\u7a7a\u767d\u7684\u6a6b\u5217\u3002",
          # 原文：SPSS 的數值標籤、變項標籤會保留。摘要用 group_by() 與 summarise()，na.rm = TRUE。
          "SPSS \u7684\u6578\u503c\u6a19\u7c64\u3001\u8b8a\u9805\u6a19\u7c64\u6703\u4fdd\u7559\u3002\u6458\u8981\u7528 group_by() \u8207 summarise()\uff0cna.rm = TRUE\u3002"
        ),
        diagram = filter_diagram()
      ),
      shiny::uiOutput(ns("source_note")),
      shiny::uiOutput(ns("file_ui")),
      shiny::uiOutput(ns("file_note")),
      # 原文：1. 保留哪些直欄
      section("1. \u4fdd\u7559\u54ea\u4e9b\u76f4\u6b04"),
      shiny::uiOutput(ns("keep_ui")),
      shiny::uiOutput(ns("keep_quick")),
      shiny::uiOutput(ns("keep_count")),
      # 原文：2. 保留哪些橫列
      section("2. \u4fdd\u7559\u54ea\u4e9b\u6a6b\u5217"),
      shiny::uiOutput(ns("conds_hint")),
      # 條件一列一列用 insertUI() 加進各檔案的區塊（加、拿掉條件時，其他條件不重畫，選好的值不會不見）
      shiny::tags$div(id = ns("conds_area")),
      # 原文：加一個條件
      shiny::tags$div(class = "mb-2", kit_button(ns("add_cond"), "\u52a0\u4e00\u500b\u689d\u4ef6", class = "btn-sm")),
      shiny::uiOutput(ns("combine_ui")),
      # 原文：3. 排序（選用）
      section("3. \u6392\u5e8f\uff08\u9078\u7528\uff09"),
      shiny::uiOutput(ns("sort_ui")),
      # 有好幾個檔案時：同一組設定套用到其他檔案
      shiny::uiOutput(ns("apply_all_ui")),
      shiny::checkboxInput(
        # 原文：後面的分頁使用篩選後的資料
        ns("use_downstream"), "\u5f8c\u9762\u7684\u5206\u9801\u4f7f\u7528\u7be9\u9078\u5f8c\u7684\u8cc7\u6599", value = TRUE, width = "100%"
      ),
      result = TRUE, next_step = TRUE
    ),
    filter_summary_ui(ns)
  )
}

# 摘要那一塊：分組欄、變項、統計量、計算按鈕、結果
filter_summary_ui <- function(ns) {
  shiny::tags$div(
    class = "kit-filter-summary mt-4 pt-3 border-top",
    # 原文：摘要：各組的人數與統計量
    shiny::tags$h4("\u6458\u8981\uff1a\u5404\u7d44\u7684\u4eba\u6578\u8207\u7d71\u8a08\u91cf"),
    shiny::tags$p(
      class = "kit-hint",
      # 原文：用上面選的檔案。摘要只用來看，不會改資料，也不會傳到後面的分頁。
      "\u7528\u4e0a\u9762\u9078\u7684\u6a94\u6848\u3002\u6458\u8981\u53ea\u7528\u4f86\u770b\uff0c\u4e0d\u6703\u6539\u8cc7\u6599\uff0c\u4e5f\u4e0d\u6703\u50b3\u5230\u5f8c\u9762\u7684\u5206\u9801\u3002"
    ),
    shiny::uiOutput(ns("sum_source")),
    shiny::selectizeInput(
      # 原文：分組直欄（可以不選；選好幾直欄就是交叉分組）
      ns("sum_groups"), "\u5206\u7d44\u76f4\u6b04\uff08\u53ef\u4ee5\u4e0d\u9078\uff1b\u9078\u597d\u5e7e\u76f4\u6b04\u5c31\u662f\u4ea4\u53c9\u5206\u7d44\uff09",
      choices = NULL, multiple = TRUE, width = "100%",
      # 原文：不分組
      options = list(placeholder = "\u4e0d\u5206\u7d44", plugins = list("remove_button"))
    ),
    shiny::selectizeInput(
      # 原文：要摘要的變項（數值直欄，可多選）
      ns("sum_vars"), "\u8981\u6458\u8981\u7684\u8b8a\u9805\uff08\u6578\u503c\u76f4\u6b04\uff0c\u53ef\u591a\u9078\uff09",
      choices = NULL, multiple = TRUE, width = "100%",
      # 原文：點這裡選變項
      options = list(placeholder = "\u9ede\u9019\u88e1\u9078\u8b8a\u9805", plugins = list("remove_button"))
    ),
    shiny::uiOutput(ns("sum_quick")),
    shiny::checkboxGroupInput(
      # 原文：統計量（人數 n 一定會算）
      ns("sum_stats"), "\u7d71\u8a08\u91cf\uff08\u4eba\u6578 n \u4e00\u5b9a\u6703\u7b97\uff09",
      choices = stats::setNames(names(SUMMARY_STATS), SUMMARY_STATS),
      selected = SUMMARY_STATS_DEFAULT, inline = TRUE, width = "100%"
    ),
    # 原文：計算摘要
    kit_button(ns("sum_run"), "\u8a08\u7b97\u6458\u8981"),
    shiny::uiOutput(ns("sum_result"))
  )
}

# 篩選與摘要。files：mod_upload_server()；working：mod_missing_server()；goto：NULL 或
# function(tab)。回傳和 working 一樣的 list（data、source、code_cells、state、result、code），
# 另外有 filtered()：後面的分頁拿到的是不是篩選後的資料；filter_state()："on"、"stale"、"off"
mod_filter_server <- function(id, files, working, goto = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!is.null(goto)) watch_goto_links(input, goto)
    fid <- function(name, key) paste0(name, "_", key)
    cid <- function(n, name) paste0("c", n, "_", name)
    # 「同一組條件套用到所有檔案」設好的值：別的檔案的輸入還沒畫出來（沒打開過那個檔案、條件剛加上）
    # 時用它；那個輸入送回新的值以後（畫出來了，或使用者改了）就照輸入
    preset <- new.env(parent = emptyenv())
    preset_tick <- shiny::reactiveVal(0L)
    set_preset <- function(id, value) {
      assign(id, list(value = value, was = shiny::isolate(input[[id]])), envir = preset)
    }
    val <- function(id) {
      v <- input[[id]]
      p <- get0(id, envir = preset, inherits = FALSE)
      if (is.null(p)) return(v)
      if (!identical(v, p$was)) {
        rm(list = id, envir = preset)
        return(v)
      }
      p$value
    }

    processed_not_used <- shiny::reactive(kit_processed_not_used(working))
    output$source_note <- shiny::renderUI({
      reshape_source_note_ui(length(files$keys()), working$source(), working$code_cells(), ns,
                             processed = processed_not_used())
    })

    # 各檔資料，名稱是檔案代號
    dfs <- shiny::reactive({
      keys <- files$keys()
      d <- working$data()
      if (length(d) != length(keys)) return(list())
      stats::setNames(d, keys)
    })
    shown_names <- shiny::reactive(file_display_name(files$labels(), files$names()))
    shown_of <- function(keys) shown_names()[match(keys, files$keys())]
    # 各檔欄名：沒變就不重畫設定
    cols_rv <- shiny::reactiveVal(list())
    shiny::observe({
      cols <- purrr::map(dfs(), names)
      if (!identical(cols, shiny::isolate(cols_rv()))) cols_rv(cols)
    })
    cur <- shiny::reactive({
      keys <- files$keys()
      if (length(keys) == 0) return(NULL)
      if (isTRUE(input$file %in% keys)) input$file else keys[1]
    })
    cur_cols <- shiny::reactive({
      key <- cur()
      if (is.null(key)) character(0) else cols_rv()[[key]] %||% character(0)
    })

    output$file_ui <- shiny::renderUI({
      keys <- files$keys()
      if (length(keys) < 2) return(NULL)
      shiny::selectInput(
        # 原文：要設定的檔案（每個檔案各自設定）
        ns("file"), "\u8981\u8a2d\u5b9a\u7684\u6a94\u6848\uff08\u6bcf\u500b\u6a94\u6848\u5404\u81ea\u8a2d\u5b9a\uff09",
        choices = stats::setNames(keys, shown_names()), selected = shiny::isolate(cur())
      )
    })

    # ── 1. 保留哪些欄 ──────────────────────────────────────────────────────────
    output$keep_ui <- shiny::renderUI({
      key <- cur()
      if (is.null(key)) {
        # 原文：先到「檔案上傳」加入檔案。
        return(shiny::tags$p(class = "kit-hint", "\u5148\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848\u3002"))
      }
      mode <- shiny::isolate(val(fid("keep_mode", key))) %||% "include"
      shiny::tagList(
        shiny::radioButtons(
          ns(fid("keep_mode", key)), NULL,
          # 原文：挑要保留的直欄 | 挑要拿掉的直欄
          choices = c("\u6311\u8981\u4fdd\u7559\u7684\u76f4\u6b04" = "include", "\u6311\u8981\u62ff\u6389\u7684\u76f4\u6b04" = "exclude"),
          selected = mode, inline = TRUE
        ),
        shiny::selectizeInput(
          ns(fid("keep_cols", key)), FILTER_KEEP_LABEL[[mode]], choices = cur_cols(),
          selected = shiny::isolate(val(fid("keep_cols", key))),
          multiple = TRUE, width = "100%",
          # 原文：沒挑＝全部保留
          options = list(placeholder = "\u6c92\u6311\uff1d\u5168\u90e8\u4fdd\u7559", plugins = list("remove_button"))
        )
      )
    })
    output$keep_quick <- shiny::renderUI({
      if (is.null(cur())) return(NULL)
      pivot_quick_ui(ns("keep_pick"), pivot_name_groups(cur_cols()))
    })
    output$keep_count <- shiny::renderUI({
      key <- cur()
      if (is.null(key)) return(NULL)
      shiny::tags$div(class = "small mb-3", filter_keep_count_text(
        cur_cols(), val(fid("keep_mode", key)), val(fid("keep_cols", key))
      ))
    })
    # 快速選欄：全選、清除、加入一組（和寬轉長的選欄一樣）
    shiny::observeEvent(input$keep_pick, {
      key <- cur()
      if (is.null(key)) return()
      id <- fid("keep_cols", key)
      sel <- pivot_quick_pick(
        input$keep_pick, val(id), cur_cols(), pivot_name_groups(cur_cols())
      )
      shiny::updateSelectizeInput(session, id, selected = sel)
    })
    # 換模式：標題跟著換；已挑的欄換成另一半，保留的欄不變
    last_mode <- new.env()
    shiny::observe({
      key <- cur()
      mode <- if (is.null(key)) NULL else val(fid("keep_mode", key))
      shiny::isolate({
        prev <- if (is.null(key)) NULL else get0(key, envir = last_mode, inherits = FALSE)
        if (!is.null(mode) && !identical(mode, prev %||% "include")) {
          assign(key, mode, envir = last_mode)
          now <- val(fid("keep_cols", key)) %||% character(0)
          flip <- if (length(now) > 0) pivot_order_cols(setdiff(cur_cols(), now), cur_cols())
          shiny::updateSelectizeInput(
            session, fid("keep_cols", key), label = FILTER_KEEP_LABEL[[mode]],
            selected = flip %||% character(0)
          )
        }
      })
    })

    # ── 2. 保留哪些列 ──────────────────────────────────────────────────────────
    # 每個檔案的條件編號（檔案代號 → 編號）；編號不重複，所以各檔的輸入不會混在一起
    cond_ids <- shiny::reactiveVal(list())
    counter <- 0L
    shiny::observeEvent(input$add_cond, {
      key <- cur()
      if (is.null(key)) return()
      counter <<- counter + 1L
      n <- counter
      ids <- cond_ids()
      ids[[key]] <- c(ids[[key]], n)
      cond_ids(ids)
      shiny::insertUI(
        paste0("#", ns(fid("conds", key))), "beforeEnd", cond_row_ui(n, cur_cols())
      )
      make_cond_row(n, key)
    })

    # 一個條件的比較方式與值（跟著欄的種類換）、拿掉按鈕
    make_cond_row <- function(n, key) {
      col_x <- function() {
        col <- val(cid(n, "col")) %||% ""
        df <- dfs()[[key]]
        if (!nzchar(col) || is.null(df) || !col %in% names(df)) return(NULL)
        df[[col]]
      }
      op_of <- function(x, ops) {
        op <- val(cid(n, "op"))
        if (isTRUE(op %in% ops)) op else unname(ops[1])
      }
      output[[cid(n, "op_ui")]] <- shiny::renderUI({
        x <- col_x()
        # 原文：先選直欄
        if (is.null(x)) return(shiny::tags$span(class = "kit-hint d-inline-block pt-2", "\u5148\u9078\u76f4\u6b04"))
        ops <- filter_ops_for(filter_col_kind(x), many = is.null(filter_value_choices(x)))
        shiny::selectInput(
          ns(cid(n, "op")), NULL, choices = ops,
          selected = shiny::isolate(op_of(x, ops)), width = "13rem"
        )
      })
      output[[cid(n, "value_ui")]] <- shiny::renderUI({
        x <- col_x()
        if (is.null(x)) return(NULL)
        op <- op_of(x, filter_ops_for(filter_col_kind(x)))
        now <- shiny::isolate(list(
          num = val(cid(n, "num")), lo = val(cid(n, "lo")), hi = val(cid(n, "hi")),
          values = val(cid(n, "values")), text = val(cid(n, "text"))
        ))
        filter_value_ui(function(name) ns(cid(n, name)), op, filter_value_choices(x), now,
                        labels = filter_value_labels_text(x), date = inherits(x, "Date"))
      })
      shiny::observeEvent(input[[cid(n, "rm")]], {
        ids <- cond_ids()
        ids[[key]] <- setdiff(ids[[key]], n)
        cond_ids(ids)
        shiny::removeUI(paste0("#", ns(cid(n, "row"))))
      }, ignoreInit = TRUE, once = TRUE)
    }

    # 各檔案的條件區塊：第一次看到這個檔案時加進畫面，之後只顯示或藏起來（不重畫）
    output$cur_file <- shiny::renderText(cur() %||% "")
    shiny::outputOptions(output, "cur_file", suspendWhenHidden = FALSE)
    made <- character(0)
    make_conds_area <- function(key) {
      if (key %in% made) return()
      made <<- c(made, key)
      shiny::insertUI(
        paste0("#", ns("conds_area")), "beforeEnd",
        shiny::conditionalPanel(
          sprintf("output['%s'] == '%s'", ns("cur_file"), key),
          shiny::tags$div(id = ns(fid("conds", key)))
        )
      )
    }
    shiny::observe({
      key <- cur()
      if (!is.null(key)) make_conds_area(key)
    })
    # 一個條件的一列：欄、比較方式、值、拿掉
    cond_row_ui <- function(n, cols, selected = "") {
      shiny::tags$div(
        id = ns(cid(n, "row")),
        class = "kit-filter-cond d-flex flex-wrap align-items-start gap-2",
        shiny::selectizeInput(
          # 原文：（選直欄）
          # 原文：（選直欄）
          ns(cid(n, "col")), NULL, choices = c("\uff08\u9078\u76f4\u6b04\uff09" = "", cols), selected = selected,
          width = "14rem"
        ),
        shiny::uiOutput(ns(cid(n, "op_ui"))),
        shiny::uiOutput(ns(cid(n, "value_ui"))),
        # 原文：拿掉
        # 原文：拿掉
        kit_button(ns(cid(n, "rm")), "\u62ff\u6389", class = "btn-sm")
      )
    }
    # 欄名改了（例如 ② 重新執行）：各條件的選欄跟著換，還在的欄保留
    shiny::observeEvent(cols_rv(), {
      ids <- cond_ids()
      for (key in names(ids)) {
        cols <- cols_rv()[[key]] %||% character(0)
        for (n in ids[[key]]) {
          col <- val(cid(n, "col")) %||% ""
          shiny::updateSelectizeInput(
            # 原文：（選直欄）
            # 原文：（選直欄）
            session, cid(n, "col"), choices = c("\uff08\u9078\u76f4\u6b04\uff09" = "", cols),
            selected = if (col %in% cols) col else ""
          )
        }
      }
    }, ignoreInit = TRUE)
    output$conds_hint <- shiny::renderUI({
      key <- cur()
      if (is.null(key) || length(cond_ids()[[key]] %||% integer(0)) > 0) return(NULL)
      # 原文：還沒有條件：全部的橫列都保留。
      # 原文：還沒有條件：全部的橫列都保留。
      shiny::tags$p(class = "kit-hint", "\u9084\u6c92\u6709\u689d\u4ef6\uff1a\u5168\u90e8\u7684\u6a6b\u5217\u90fd\u4fdd\u7559\u3002")
    })
    output$combine_ui <- shiny::renderUI({
      key <- cur()
      if (is.null(key) || length(cond_ids()[[key]]) < 2) return(NULL)
      shiny::radioButtons(
        # 原文：條件怎麼合起來
        ns(fid("combine", key)), "\u689d\u4ef6\u600e\u9ebc\u5408\u8d77\u4f86",
        # 原文：全部條件都符合（而且） | 任一條件符合（或）
        choices = c("\u5168\u90e8\u689d\u4ef6\u90fd\u7b26\u5408\uff08\u800c\u4e14\uff09" = "and", "\u4efb\u4e00\u689d\u4ef6\u7b26\u5408\uff08\u6216\uff09" = "or"),
        selected = shiny::isolate(val(fid("combine", key))) %||% "and", inline = TRUE
      )
    })

    # ── 3. 排序 ────────────────────────────────────────────────────────────────
    output$sort_ui <- shiny::renderUI({
      key <- cur()
      if (is.null(key)) return(NULL)
      shiny::tagList(
        shiny::selectizeInput(
          # 原文：依哪些直欄排序（照點選的順序；不選＝不排序）
          ns(fid("sort_cols", key)), "\u4f9d\u54ea\u4e9b\u76f4\u6b04\u6392\u5e8f\uff08\u7167\u9ede\u9078\u7684\u9806\u5e8f\uff1b\u4e0d\u9078\uff1d\u4e0d\u6392\u5e8f\uff09",
          choices = cur_cols(), selected = shiny::isolate(val(fid("sort_cols", key))),
          multiple = TRUE, width = "100%",
          # 原文：不排序
          options = list(placeholder = "\u4e0d\u6392\u5e8f", plugins = list("remove_button"))
        ),
        shiny::uiOutput(ns("sort_desc_ui"))
      )
    })
    output$sort_desc_ui <- shiny::renderUI({
      key <- cur()
      sort_cols <- if (is.null(key)) NULL else val(fid("sort_cols", key))
      if (length(sort_cols) == 0) return(NULL)
      shiny::checkboxGroupInput(
        # 原文：由大到小排的直欄（沒勾的由小到大；空白一律排最後）
        ns(fid("sort_desc", key)), "\u7531\u5927\u5230\u5c0f\u6392\u7684\u76f4\u6b04\uff08\u6c92\u52fe\u7684\u7531\u5c0f\u5230\u5927\uff1b\u7a7a\u767d\u4e00\u5f8b\u6392\u6700\u5f8c\uff09",
        choices = sort_cols,
        selected = intersect(shiny::isolate(val(fid("sort_desc", key))), sort_cols),
        inline = TRUE
      )
    })

    # ── 設定 ──────────────────────────────────────────────────────────────────
    raw_spec <- function(key) {
      preset_tick()
      list(
        keep_mode = val(fid("keep_mode", key)),
        keep_cols = val(fid("keep_cols", key)),
        conds = purrr::map(cond_ids()[[key]] %||% integer(0), function(n) {
          list(
            col = val(cid(n, "col")), op = val(cid(n, "op")),
            num = val(cid(n, "num")), lo = val(cid(n, "lo")), hi = val(cid(n, "hi")),
            values = val(cid(n, "values")), text = val(cid(n, "text"))
          )
        }),
        combine = val(fid("combine", key)),
        sort_cols = val(fid("sort_cols", key)),
        sort_desc = val(fid("sort_desc", key))
      )
    }
    specs_now <- shiny::reactive({
      purrr::imap(dfs(), function(df, key) filter_spec_clean(raw_spec(key), df))
    })
    # 設定真的改了才算（reactiveVal 遇到一樣的值不會通知）：舊結果失效用
    specs <- shiny::reactiveVal(list())
    shiny::observe(specs(specs_now()))

    output$file_note <- shiny::renderUI({
      s <- specs()
      if (length(files$keys()) < 2 || length(s) == 0) return(NULL)
      on <- names(s)[purrr::map_lgl(s, "active")]
      shiny::tags$p(
        class = "kit-hint",
        if (length(on) == 0) {
          # 原文：還沒有檔案有設定。
          "\u9084\u6c92\u6709\u6a94\u6848\u6709\u8a2d\u5b9a\u3002"
        } else {
          # 原文：有設定的檔案： | 、 | 。
          paste0("\u6709\u8a2d\u5b9a\u7684\u6a94\u6848\uff1a", paste(shown_of(on), collapse = "\u3001"), "\u3002")
        },
        # 原文：沒有設定的檔案原樣往後傳。
        "\u6c92\u6709\u8a2d\u5b9a\u7684\u6a94\u6848\u539f\u6a23\u5f80\u5f8c\u50b3\u3002"
      )
    })

    # ── 同一組條件套用到所有檔案 ──────────────────────────────────────────────
    # 把上面選的檔案的保留直欄、條件、排序照樣設到其他檔案（取代那些檔案原來的設定）；
    # 別的檔案沒有的直欄就跳過，下面說哪些沒套用
    apply_msg <- shiny::reactiveVal(NULL)
    output$apply_all_ui <- shiny::renderUI({
      if (length(files$keys()) < 2) return(NULL)
      msg <- apply_msg()
      shiny::tags$div(
        class = "mt-2 mb-2",
        # 原文：同一組條件套用到所有檔案
        kit_button(ns("apply_all"), "\u540c\u4e00\u7d44\u689d\u4ef6\u5957\u7528\u5230\u6240\u6709\u6a94\u6848", class = "btn-sm"),
        shiny::tags$small(
          class = "kit-hint d-block",
          # 原文：把這個檔案的保留直欄、條件和排序照樣設到其他檔案；別的檔案沒有的直欄就跳過。
          "\u628a\u9019\u500b\u6a94\u6848\u7684\u4fdd\u7559\u76f4\u6b04\u3001\u689d\u4ef6\u548c\u6392\u5e8f\u7167\u6a23\u8a2d\u5230\u5176\u4ed6\u6a94\u6848\uff1b\u5225\u7684\u6a94\u6848\u6c92\u6709\u7684\u76f4\u6b04\u5c31\u8df3\u904e\u3002",
          # 原文：其他檔案原來的設定會被取代。
          "\u5176\u4ed6\u6a94\u6848\u539f\u4f86\u7684\u8a2d\u5b9a\u6703\u88ab\u53d6\u4ee3\u3002"
        ),
        if (!is.null(msg)) {
          if (isTRUE(msg$warn)) kit_callout(warn = TRUE, msg$text) else shiny::tags$p(class = "kit-source-note", msg$text)
        }
      )
    })
    # 換檔案、檔案變了：舊的套用訊息清掉
    shiny::observeEvent(list(cur(), files$keys()), apply_msg(NULL), ignoreInit = TRUE)
    shiny::observeEvent(input$apply_all, {
      key <- cur()
      keys <- files$keys()
      if (is.null(key) || length(keys) < 2) return()
      if (!isTRUE(specs_now()[[key]]$active)) {
        # 原文：這個檔案還沒有設定，先設定再套用。
        apply_msg(list(warn = TRUE, text = "\u9019\u500b\u6a94\u6848\u9084\u6c92\u6709\u8a2d\u5b9a\uff0c\u5148\u8a2d\u5b9a\u518d\u5957\u7528\u3002"))
        return()
      }
      src <- raw_spec(key)
      cond_cols <- purrr::map_chr(src$conds, function(cond) cond$col %||% "")
      used <- unique(c(src$keep_cols, cond_cols, src$sort_cols))
      used <- used[nzchar(used)]
      some <- function(x) if (length(x) > 0) x
      ids <- cond_ids()
      notes <- character(0)
      targets <- setdiff(keys, key)
      # 原來就有自己設定的檔案：套用後會被取代，訊息裡要說
      replaced <- targets[purrr::map_lgl(targets, function(k) isTRUE(specs_now()[[k]]$active))]
      for (k in targets) {
        cols <- cols_rv()[[k]] %||% character(0)
        mode <- src$keep_mode %||% "include"
        set_preset(fid("keep_mode", k), mode)
        # 換模式的 observer 不要把套用的直欄翻成另一半
        assign(k, mode, envir = last_mode)
        set_preset(fid("keep_cols", k), some(intersect(src$keep_cols, cols)))
        sort_cols <- some(intersect(src$sort_cols, cols))
        set_preset(fid("sort_cols", k), sort_cols)
        set_preset(fid("sort_desc", k), some(intersect(src$sort_desc, sort_cols)))
        set_preset(fid("combine", k), src$combine)
        # 條件：拿掉這個檔案原來的，換成一樣的（直欄在這個檔案裡才加）
        for (n in ids[[k]] %||% integer(0)) shiny::removeUI(paste0("#", ns(cid(n, "row"))))
        ids[[k]] <- integer(0)
        make_conds_area(k)
        for (cond in src$conds) {
          if (!isTRUE(cond$col %in% cols)) next
          counter <<- counter + 1L
          n <- counter
          ids[[k]] <- c(ids[[k]], n)
          for (nm in names(cond)) set_preset(cid(n, nm), cond[[nm]])
          shiny::insertUI(
            paste0("#", ns(fid("conds", k))), "beforeEnd", cond_row_ui(n, cols, selected = cond$col)
          )
          make_cond_row(n, k)
        }
        lost <- setdiff(used, cols)
        if (length(lost) > 0) {
          notes <- c(notes, paste0(
            # 原文：：沒有直欄  | 、 | ，用到它們的設定沒有套用。
            shown_of(k), "\uff1a\u6c92\u6709\u76f4\u6b04 ", paste(lost, collapse = "\u3001"), "\uff0c\u7528\u5230\u5b83\u5011\u7684\u8a2d\u5b9a\u6c92\u6709\u5957\u7528\u3002"
          ))
        }
      }
      cond_ids(ids)
      preset_tick(preset_tick() + 1L)
      if (length(replaced) > 0) {
        notes <- c(notes, paste0(
          # 原文：、 | 原來的設定已被取代。
          paste(shown_of(replaced), collapse = "\u3001"), "\u539f\u4f86\u7684\u8a2d\u5b9a\u5df2\u88ab\u53d6\u4ee3\u3002"
        ))
      }
      if (length(src$conds) > 0) {
        # 條件是每個檔案各自判斷（例如 age_m 大於 36 在 t1 排除了一些人，在 t2、t3 可能全部留下）
        notes <- c(notes, paste0(
          # 原文：注意：條件是在每個檔案各自檢查，不是照同一個人跨波次檢查；同一個人可能在一波被排除、在另一波留下。
          "\u6ce8\u610f\uff1a\u689d\u4ef6\u662f\u5728\u6bcf\u500b\u6a94\u6848\u5404\u81ea\u6aa2\u67e5\uff0c\u4e0d\u662f\u7167\u540c\u4e00\u500b\u4eba\u8de8\u6ce2\u6b21\u6aa2\u67e5\uff1b\u540c\u4e00\u500b\u4eba\u53ef\u80fd\u5728\u4e00\u6ce2\u88ab\u6392\u9664\u3001\u5728\u53e6\u4e00\u6ce2\u7559\u4e0b\u3002"
        ))
      }
      apply_msg(list(
        warn = length(notes) > 0,
        # 原文：已套用到： | 、 | 。
        text = paste0("\u5df2\u5957\u7528\u5230\uff1a", paste(shown_of(targets), collapse = "\u3001"), "\u3002", paste(notes, collapse = ""))
      ))
    })

    tab <- kit_run_tab_server(
      # 原文：執行篩選
      input, output, session, "\u57f7\u884c\u7be9\u9078",
      ready = shiny::reactive({
        if (length(files$keys()) == 0) return(kit_need_files(0L, 1L))
        s <- specs()
        probs <- unlist(purrr::imap(s, function(sp, key) {
          # 原文：：
          if (isTRUE(sp$active) && length(sp$problems) > 0) paste0(shown_of(key), "\uff1a", sp$problems)
        }))
        if (length(probs) > 0) return(utils::head(unname(probs), 3))
        # 原文：選要保留的直欄、加一個條件，或選排序的直欄
        if (!any(purrr::map_lgl(s, "active"))) return("\u9078\u8981\u4fdd\u7559\u7684\u76f4\u6b04\u3001\u52a0\u4e00\u500b\u689d\u4ef6\uff0c\u6216\u9078\u6392\u5e8f\u7684\u76f4\u6b04")
        character(0)
      }),
      ready_link = function() {
        if (length(files$keys()) == 0) {
          # 原文：到「檔案上傳」加入檔案 →
          shiny::actionLink(ns("goto_upload"), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848 \u2192")
        }
      },
      # 設定摘要：「本次：t1（w1.csv） · 2 個條件（全部符合） · 保留 3／5 欄 · 後面的分頁用篩選後的資料」
      settings = function() {
        s <- specs()
        on <- names(s)[purrr::map_lgl(s, "active")]
        if (length(on) == 0) return(NULL)
        off <- setdiff(names(s), on)
        c(
          # 原文：、
          paste(shown_of(on), collapse = "\u3001"),
          filter_specs_summary(s[on], cols_rv()[on], shown_of(on), dfs()[on]),
          # 原文：沒有篩選、原樣往後傳： | 、
          if (length(off) > 0) paste0("\u6c92\u6709\u7be9\u9078\u3001\u539f\u6a23\u5f80\u5f8c\u50b3\uff1a", paste(shown_of(off), collapse = "\u3001")),
          # 原文：後面的分頁用篩選後的資料 | 後面的分頁不用篩選後的資料
          if (use_downstream()) "\u5f8c\u9762\u7684\u5206\u9801\u7528\u7be9\u9078\u5f8c\u7684\u8cc7\u6599" else "\u5f8c\u9762\u7684\u5206\u9801\u4e0d\u7528\u7be9\u9078\u5f8c\u7684\u8cc7\u6599"
        )
      },
      stale_on = function() list(working$data(), specs()),
      # 原文：正在篩選…
      progress = "\u6b63\u5728\u7be9\u9078\u2026",
      run = function() {
        keys <- files$keys()
        d <- dfs()
        # 原文：請先到「檔案上傳」加入檔案。
        if (length(d) == 0) kit_abort("\u8acb\u5148\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848\u3002")
        s <- specs_now()[keys]
        out <- filter_files(unname(d[keys]), unname(s), shown_names())
        # 條件的值在「遺漏值處理」已經換成空白（例如 emo1 等於 9999）：篩不到人，說一聲
        raw <- files$data()
        if (length(raw) == length(keys)) {
          out$warnings <- c(filter_na_code_notes(unname(s), raw, unname(d[keys])), out$warnings)
        }
        c(out, list(keys = keys, names = shown_names(), files = files$names(), labels = files$labels(), specs = s))
      },
      done = function(res) filter_done_status(res, use_downstream()),
      # 原文：篩選
      error = function(e) kit_error_status(e, "\u7be9\u9078", kit_upload_todo(ns, length(files$keys()))),
      result_ui = function(res) {
        shiny::tagList(
          # 原文：各檔案篩選結果
          shiny::h4("\u5404\u6a94\u6848\u7be9\u9078\u7d50\u679c"),
          shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("report"))),
          shiny::tags$p(
            class = "kit-hint",
            # 原文：「被條件排除的橫列數」已經包含「因為空白（判斷不了）而排除」的橫列。
            "\u300c\u88ab\u689d\u4ef6\u6392\u9664\u7684\u6a6b\u5217\u6578\u300d\u5df2\u7d93\u5305\u542b\u300c\u56e0\u70ba\u7a7a\u767d\uff08\u5224\u65b7\u4e0d\u4e86\uff09\u800c\u6392\u9664\u300d\u7684\u6a6b\u5217\u3002",
            # 原文：下面的下載、預覽是上面選的檔案。
            "\u4e0b\u9762\u7684\u4e0b\u8f09\u3001\u9810\u89bd\u662f\u4e0a\u9762\u9078\u7684\u6a94\u6848\u3002"
          )
        )
      },
      details_ui = function(res) {
        shiny::tagList(
          kit_detail(
            # 原文：結果預覽（上面選的檔案）
            "\u7d50\u679c\u9810\u89bd\uff08\u4e0a\u9762\u9078\u7684\u6a94\u6848\uff09",
            shiny::tags$p(class = "kit-hint", shiny::textOutput(ns("preview_meta"), inline = TRUE)),
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("preview")))
          ),
          kit_detail(
            # 原文：每個條件各有幾橫列符合（上面選的檔案）
            "\u6bcf\u500b\u689d\u4ef6\u5404\u6709\u5e7e\u6a6b\u5217\u7b26\u5408\uff08\u4e0a\u9762\u9078\u7684\u6a94\u6848\uff09",
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("cond_table")))
          )
        )
      },
      # page_code：同一個函式也交給 app 的流程紀錄（pipeline_log_server()）
      code = page_code <- function() {
        f <- code_files_from(files)
        keys <- files$keys()
        in_place <- use_downstream()
        filt <- if (length(keys) > 0) {
          code_filter(f, unname(specs_now()[keys]), shown_names(), in_place)
        }
        summ <- summary_code_now(f, in_place)
        if (is.null(filt) && is.null(summ)) return(NULL)
        list(
          tidy = code_lines(
            "library(dplyr)", if (!is.null(summ)) "library(tidyr)   # pivot_longer()", "",
            filt, summ
          ),
          base = NULL
        )
      },
      code_note = KIT_CODE_NOTE_JOIN
    )
    clear_error_on_new_files(tab, files)
    result <- tab$result
    status <- tab$status

    # 設定改了（例如補上數字、換了直欄）：舊的【停下來】已經不對了，清掉；還有問題時主要按鈕上面會說
    # 狀態框不留白：說設定改了，要再按一次
    shiny::observeEvent(specs(), {
      if (identical(status()$state, "error")) {
        # 原文：設定改了，請再按「執行篩選」。
        status(kit_status("stale", "\u8a2d\u5b9a\u6539\u4e86\uff0c\u8acb\u518d\u6309\u300c\u57f7\u884c\u7be9\u9078\u300d\u3002"))
      }
    }, ignoreInit = TRUE)

    # 下一步：篩選是選用的；2 個以上的檔案時，「並排」（橫向資料串接）和「疊起來」（直向波次疊加）一樣列出來
    output$next_step <- shiny::renderUI({
      n <- length(files$keys())
      if (n == 0) return(NULL)
      res <- result()
      text <- if (is.null(res)) {
        # 原文：這一步是選用的：不需要篩選橫列或直欄，就直接到下一步。
        "\u9019\u4e00\u6b65\u662f\u9078\u7528\u7684\uff1a\u4e0d\u9700\u8981\u7be9\u9078\u6a6b\u5217\u6216\u76f4\u6b04\uff0c\u5c31\u76f4\u63a5\u5230\u4e0b\u4e00\u6b65\u3002"
      } else if (use_downstream()) {
        # 原文：篩選好了，後面的分頁會用篩選後的資料。
        "\u7be9\u9078\u597d\u4e86\uff0c\u5f8c\u9762\u7684\u5206\u9801\u6703\u7528\u7be9\u9078\u5f8c\u7684\u8cc7\u6599\u3002"
      } else {
        # 原文：篩選好了，但沒有勾選「後面的分頁使用篩選後的資料」，後面的分頁仍用篩選前的資料。
        "\u7be9\u9078\u597d\u4e86\uff0c\u4f46\u6c92\u6709\u52fe\u9078\u300c\u5f8c\u9762\u7684\u5206\u9801\u4f7f\u7528\u7be9\u9078\u5f8c\u7684\u8cc7\u6599\u300d\uff0c\u5f8c\u9762\u7684\u5206\u9801\u4ecd\u7528\u7be9\u9078\u524d\u7684\u8cc7\u6599\u3002"
      }
      if (n < 2) {
        return(kit_next_step(shiny::tagList(
          # 原文： 1 個檔案可以接著到 
          text, " 1 \u500b\u6a94\u6848\u53ef\u4ee5\u63a5\u8457\u5230 ",
          # 原文：kits 作答檔 |  或 
          shiny::actionLink(ns("goto_kitsdata"), "kits \u4f5c\u7b54\u6a94"), " \u6216 ",
          # 原文：長/寬格式轉換
          shiny::actionLink(ns("goto_reshape"), "\u9577/\u5bec\u683c\u5f0f\u8f49\u63db"),
          # 原文：；橫向資料串接要 2 個以上的檔案。
          "\uff1b\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5\u8981 2 \u500b\u4ee5\u4e0a\u7684\u6a94\u6848\u3002"
        )))
      }
      kit_next_step(shiny::tagList(text, kit_combine_choices(ns)), button = kit_combine_buttons(ns))
    })
    watch_combine_links(input, goto)
    if (!is.null(goto)) {
      shiny::observeEvent(input$goto_kitsdata, goto("kitsdata"))
      shiny::observeEvent(input$goto_reshape, goto("reshape"))
    }

    # 檔案全部移除：清掉結果與狀態
    shiny::observeEvent(files$keys(), {
      if (length(files$keys()) == 0 && !is.null(result())) {
        result(NULL)
        status(kit_status())
      }
    }, ignoreInit = TRUE)

    use_downstream <- shiny::reactive(!identical(input$use_downstream, FALSE))
    # 執行後才勾或取消「後面的分頁使用篩選後的資料」：狀態框最後一句跟著改
    shiny::observeEvent(use_downstream(), {
      st <- status()
      if (!is.null(result()) && isTRUE(st$state %in% c("success", "warning"))) {
        st$notes <- filter_downstream_note(use_downstream())
        status(st)
      }
    }, ignoreInit = TRUE)

    output$report <- shiny::renderTable(
      result()$report, digits = 0, format.args = list(big.mark = ",")
    )
    view <- shiny::reactive({
      res <- result()
      key <- cur()
      pos <- if (is.null(res) || is.null(key)) NA else match(key, res$keys)
      if (is.na(pos)) return(NULL)
      list(data = res$data[[pos]], conds = res$conds[[pos]], file = res$files[[pos]],
           active = res$active[[pos]])
    })
    output$preview_meta <- shiny::renderText({
      v <- shiny::req(view())
      kit_rows_note(nrow(v$data), ncol(v$data), KIT_PREVIEW_ROWS, KIT_PREVIEW_COLS)
    })
    output$preview <- shiny::renderTable({
      v <- shiny::req(view())
      kit_preview_table(v$data)
    }, striped = TRUE, spacing = "s")
    output$cond_table <- shiny::renderTable({
      v <- shiny::req(view())
      # 原文：說明 | 這個檔案沒有條件（所有的橫列都保留）
      v$conds %||% data.frame("\u8aaa\u660e" = "\u9019\u500b\u6a94\u6848\u6c92\u6709\u689d\u4ef6\uff08\u6240\u6709\u7684\u6a6b\u5217\u90fd\u4fdd\u7559\uff09", check.names = FALSE)
    }, digits = 0, format.args = list(big.mark = ","))

    kit_download_server(
      session, output,
      data_fn = function() view()$data,
      filename_fn = function(ext) {
        paste0(tools::file_path_sans_ext(view()$file), "_filtered.", ext)
      },
      # 原文：執行篩選
      run_label = "\u57f7\u884c\u7be9\u9078",
      code_cells = leftover_code_cells(working)
    )

    # ── 摘要 ──────────────────────────────────────────────────────────────────
    # 上面選的檔案：有篩選結果時用篩選後的資料，不然用篩選前的資料
    sum_src <- shiny::reactive({
      key <- cur()
      if (is.null(key)) return(NULL)
      v <- view()
      if (!is.null(v) && isTRUE(v$active)) {
        return(list(data = v$data, filtered = TRUE, key = key))
      }
      list(data = dfs()[[key]], filtered = FALSE, key = key)
    })
    output$sum_source <- shiny::renderUI({
      src <- sum_src()
      if (is.null(src) || is.null(src$data)) return(NULL)
      dims <- kit_dims(nrow(src$data), ncol(src$data))
      pending <- isTRUE(specs()[[src$key]]$active)
      n_codes <- leftover_code_cells(working)()
      # 哪一個檔案：「t1（emo_w1.sav）」
      who <- shown_of(src$key)
      head_text <- if (src$filtered) {
        # 原文：摘要用的是： | 上面篩選後的資料（ | ）。
        paste0("\u6458\u8981\u7528\u7684\u662f\uff1a", who, " \u4e0a\u9762\u7be9\u9078\u5f8c\u7684\u8cc7\u6599\uff08", dims, "\uff09\u3002")
      } else if (pending) {
        # 原文：摘要用的是： | 篩選前的資料（ | ）。這個檔案有篩選設定，按「執行篩選」後才會用篩選後的資料。
        paste0("\u6458\u8981\u7528\u7684\u662f\uff1a", who, " \u7be9\u9078\u524d\u7684\u8cc7\u6599\uff08", dims, "\uff09\u3002\u9019\u500b\u6a94\u6848\u6709\u7be9\u9078\u8a2d\u5b9a\uff0c\u6309\u300c\u57f7\u884c\u7be9\u9078\u300d\u5f8c\u624d\u6703\u7528\u7be9\u9078\u5f8c\u7684\u8cc7\u6599\u3002")
      } else {
        # 原文：摘要用的是： | 篩選前的資料（ | ；這個檔案沒有篩選設定）。
        paste0("\u6458\u8981\u7528\u7684\u662f\uff1a", who, " \u7be9\u9078\u524d\u7684\u8cc7\u6599\uff08", dims, "\uff1b\u9019\u500b\u6a94\u6848\u6c92\u6709\u7be9\u9078\u8a2d\u5b9a\uff09\u3002")
      }
      shiny::tagList(shiny::tags$p(class = "kit-source-note", head_text), if (n_codes > 0) {
        found <- na_codes_found_text(
          files$data(), keywords = parse_na_keywords(kit_na_label_keywords_default()),
          hits = upload_code_hits(files)
        )
        # 原文：（ | ） | （例如 9999）
        what <- if (nzchar(found)) paste0("\uff08", found, "\uff09") else "\uff08\u4f8b\u5982 9999\uff09"
        if (processed_not_used()) {
          kit_callout(
            warn = TRUE,
            # 原文：這裡用的是原始資料，有  |  格像遺漏值代碼
            "\u9019\u88e1\u7528\u7684\u662f\u539f\u59cb\u8cc7\u6599\uff0c\u6709 ", kit_num(n_codes), " \u683c\u50cf\u907a\u6f0f\u503c\u4ee3\u78bc", what,
            # 原文：，會被當成一般數字算進平均數。「遺漏值處理」已處理，但沒有勾選「後面的分頁使用處理後的資料」；請
            "\uff0c\u6703\u88ab\u7576\u6210\u4e00\u822c\u6578\u5b57\u7b97\u9032\u5e73\u5747\u6578\u3002\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u5df2\u8655\u7406\uff0c\u4f46\u6c92\u6709\u52fe\u9078\u300c\u5f8c\u9762\u7684\u5206\u9801\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\u300d\uff1b\u8acb",
            # 原文：到「遺漏值處理」勾選
            shiny::actionLink(ns("goto_missing_2"), "\u5230\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u52fe\u9078"),
            # 原文：，再回來看摘要。
            "\uff0c\u518d\u56de\u4f86\u770b\u6458\u8981\u3002"
          )
        } else {
          kit_callout(
            warn = TRUE,
            # 原文：上傳的檔案裡有  |  格像遺漏值代碼
            "\u4e0a\u50b3\u7684\u6a94\u6848\u88e1\u6709 ", kit_num(n_codes), " \u683c\u50cf\u907a\u6f0f\u503c\u4ee3\u78bc", what,
            # 原文：，還沒處理。它們會被當成一般數字，算進平均數、標準差和最大值；請先
            "\uff0c\u9084\u6c92\u8655\u7406\u3002\u5b83\u5011\u6703\u88ab\u7576\u6210\u4e00\u822c\u6578\u5b57\uff0c\u7b97\u9032\u5e73\u5747\u6578\u3001\u6a19\u6e96\u5dee\u548c\u6700\u5927\u503c\uff1b\u8acb\u5148",
            # 原文：到「遺漏值處理」處理
            shiny::actionLink(ns("goto_missing_2"), "\u5230\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u8655\u7406"),
            # 原文：，再回來看摘要。
            "\uff0c\u518d\u56de\u4f86\u770b\u6458\u8981\u3002"
          )
        }
      })
    })
    sum_cols <- shiny::reactive(names(sum_src()$data) %||% character(0))
    sum_num_cols <- shiny::reactive({
      df <- sum_src()$data
      if (is.null(df)) character(0) else summary_numeric_cols(df)
    })
    shiny::observeEvent(list(sum_cols(), sum_num_cols()), {
      shiny::updateSelectizeInput(
        session, "sum_groups", choices = sum_cols(),
        selected = intersect(input$sum_groups %||% character(0), sum_cols())
      )
      shiny::updateSelectizeInput(
        session, "sum_vars", choices = sum_num_cols(),
        selected = intersect(input$sum_vars %||% character(0), sum_num_cols())
      )
    }, ignoreNULL = FALSE)
    output$sum_quick <- shiny::renderUI({
      if (length(sum_num_cols()) == 0) return(NULL)
      pivot_quick_ui(ns("sum_pick"), pivot_name_groups(sum_num_cols()))
    })
    shiny::observeEvent(input$sum_pick, {
      all <- sum_num_cols()
      sel <- pivot_quick_pick(input$sum_pick, input$sum_vars, all, pivot_name_groups(all))
      shiny::updateSelectizeInput(session, "sum_vars", selected = sel)
    })

    sum_res <- shiny::reactiveVal(NULL)
    sum_err <- shiny::reactiveVal(NULL)
    # 換了檔案、舊的摘要清掉時說一聲（不然表格不見了，不知道要再按）
    sum_note <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$sum_run, {
      sum_note(NULL)
      src <- sum_src()
      out <- tryCatch({
        # 原文：請先到「檔案上傳」加入檔案。
        if (is.null(src$data)) kit_abort("\u8acb\u5148\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848\u3002")
        groups <- input$sum_groups %||% character(0)
        vars <- setdiff(input$sum_vars %||% character(0), groups)
        # 同時選成分組直欄和變項的直欄：不摘要，下面說一聲
        in_groups <- intersect(input$sum_vars %||% character(0), groups)
        # 大資料（幾十萬列、幾百個變項）要幾秒鐘：顯示進度
        # 原文：正在計算摘要…
        tbl <- shiny::withProgress(message = "\u6b63\u5728\u8a08\u7b97\u6458\u8981\u2026", value = 0.3, {
          summary_table(src$data, groups, vars, input$sum_stats %||% character(0))
        })
        # 有數值標籤的變項（例如 sex：1 男、2 女）：多半是類別，平均數不一定有意義
        done_vars <- setdiff(vars, attr(tbl, "skipped"))
        # 只算內容標籤（去掉 8888 不適用這類遺漏值代碼）：3 個以內才當成類別；1–5 的量表題不列
        na_kw <- parse_na_keywords(kit_na_label_keywords_default())
        labelled <- done_vars[purrr::map_lgl(done_vars, function(v) {
          x <- src$data[[v]]
          if (!haven::is.labelled(x)) return(FALSE)
          labs <- setdiff(unname(attr(x, "labels", exact = TRUE)), label_na_codes_of(x, na_kw))
          length(labs) <= 3
        })]
        list(table = tbl, filtered = src$filtered, skipped = attr(tbl, "skipped"), labelled = labelled,
             in_groups = in_groups, key = src$key)
      }, error = function(e) e)
      if (inherits(out, "error")) {
        sum_res(NULL)
        sum_err(conditionMessage(out))
      } else {
        sum_res(out)
        sum_err(NULL)
      }
    })
    # 資料改了（換了檔案、重新篩選、重新處理遺漏值）：舊的摘要清掉，說為什麼不見了
    shiny::observeEvent(sum_src(), {
      prev <- sum_res()
      if (!is.null(prev)) {
        sum_note(if (!identical(prev$key, sum_src()$key)) {
          # 原文：換了檔案，請再按「計算摘要」。
          "\u63db\u4e86\u6a94\u6848\uff0c\u8acb\u518d\u6309\u300c\u8a08\u7b97\u6458\u8981\u300d\u3002"
        } else {
          # 原文：資料改過了，請再按「計算摘要」。
          "\u8cc7\u6599\u6539\u904e\u4e86\uff0c\u8acb\u518d\u6309\u300c\u8a08\u7b97\u6458\u8981\u300d\u3002"
        })
      }
      sum_res(NULL)
      sum_err(NULL)
    }, ignoreInit = TRUE, ignoreNULL = FALSE)
    # 設定改了：舊的摘要清掉
    shiny::observeEvent(
      list(input$sum_groups, input$sum_vars, input$sum_stats),
      {
        sum_res(NULL)
        sum_err(NULL)
      },
      ignoreInit = TRUE
    )
    output$sum_result <- shiny::renderUI({
      err <- sum_err()
      if (!is.null(err)) return(shiny::tags$div(class = "mt-3", kit_callout(warn = TRUE, err)))
      r <- sum_res()
      if (is.null(r)) {
        note <- sum_note()
        if (!is.null(note)) return(shiny::tags$div(class = "mt-3", kit_callout(note)))
        return(shiny::tags$p(class = "kit-hint mt-2", if (length(input$sum_vars) > 0) {
          # 原文：按「計算摘要」。
          "\u6309\u300c\u8a08\u7b97\u6458\u8981\u300d\u3002"
        } else {
          # 原文：選好變項後按「計算摘要」。
          "\u9078\u597d\u8b8a\u9805\u5f8c\u6309\u300c\u8a08\u7b97\u6458\u8981\u300d\u3002"
        }))
      }
      n <- nrow(r$table)
      shiny::tags$div(
        class = "mt-3",
        shiny::tags$p(
          class = "kit-hint",
          paste0(
            # 原文：共  |  橫列（一個橫列 = 一組 × 一個變項）
            "\u5171 ", kit_num(n), " \u6a6b\u5217\uff08\u4e00\u500b\u6a6b\u5217 = \u4e00\u7d44 \u00d7 \u4e00\u500b\u8b8a\u9805\uff09",
            # 原文：，畫面上只列出前  |  橫列
            if (n > SUMMARY_SHOW_ROWS) paste0("\uff0c\u756b\u9762\u4e0a\u53ea\u5217\u51fa\u524d ", kit_num(SUMMARY_SHOW_ROWS), " \u6a6b\u5217"),
            # 只說明表裡有的直欄
            # 原文：。n 是這一組的橫列數
            "\u3002n \u662f\u9019\u4e00\u7d44\u7684\u6a6b\u5217\u6578",
            # 原文：；n_valid 是有效值個數
            if ("n_valid" %in% names(r$table)) "\uff1bn_valid \u662f\u6709\u6548\u503c\u500b\u6578",
            # 原文：；n_missing 是遺漏數 | 。
            if ("n_missing" %in% names(r$table)) "\uff1bn_missing \u662f\u907a\u6f0f\u6578", "\u3002",
            # 原文：畫面上四捨五入到小數 3 位，下載的檔案是完整的數字。
            "\u756b\u9762\u4e0a\u56db\u6368\u4e94\u5165\u5230\u5c0f\u6578 3 \u4f4d\uff0c\u4e0b\u8f09\u7684\u6a94\u6848\u662f\u5b8c\u6574\u7684\u6578\u5b57\u3002"
          )
        ),
        if (length(r$labelled) > 0 && any(c("mean", "sd") %in% names(r$table))) {
          kit_callout(warn = TRUE, paste0(
            # 原文：有數值標籤的直欄： | 、 | …
            "\u6709\u6578\u503c\u6a19\u7c64\u7684\u76f4\u6b04\uff1a", paste(utils::head(r$labelled, 6), collapse = "\u3001"), if (length(r$labelled) > 6) "\u2026",
            # 原文：。它們可能是類別（例如 1 男、2 女），平均數不一定有意義；要看各類別的人數，把它選成分組直欄。量表分數（例如 1 從不到 5 總是）算平均數沒問題。
            "\u3002\u5b83\u5011\u53ef\u80fd\u662f\u985e\u5225\uff08\u4f8b\u5982 1 \u7537\u30012 \u5973\uff09\uff0c\u5e73\u5747\u6578\u4e0d\u4e00\u5b9a\u6709\u610f\u7fa9\uff1b\u8981\u770b\u5404\u985e\u5225\u7684\u4eba\u6578\uff0c\u628a\u5b83\u9078\u6210\u5206\u7d44\u76f4\u6b04\u3002\u91cf\u8868\u5206\u6578\uff08\u4f8b\u5982 1 \u5f9e\u4e0d\u5230 5 \u7e3d\u662f\uff09\u7b97\u5e73\u5747\u6578\u6c92\u554f\u984c\u3002"
          ))
        },
        if (length(r$in_groups) > 0) {
          shiny::tags$p(
            class = "kit-source-note",
            # 原文：、 | ：分組直欄不會再摘要。
            paste0(paste(r$in_groups, collapse = "\u3001"), "\uff1a\u5206\u7d44\u76f4\u6b04\u4e0d\u6703\u518d\u6458\u8981\u3002")
          )
        },
        if (length(r$skipped) > 0) {
          # 原文：這些直欄不是數字，沒有算： | 、 | 。
          kit_callout(warn = TRUE, paste0("\u9019\u4e9b\u76f4\u6b04\u4e0d\u662f\u6578\u5b57\uff0c\u6c92\u6709\u7b97\uff1a", paste(r$skipped, collapse = "\u3001"), "\u3002"))
        },
        shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("sum_table"))),
        shiny::tags$div(
          class = "kit-downloads",
          kit_download_button(
            # 原文：下載摘要 CSV
            session, "sum_csv", "\u4e0b\u8f09\u6458\u8981 CSV", timestamped_name("summary")("csv"),
            function(file) write_kit_csv(r$table, file), kit_btn_class("secondary")
          ),
          if (requireNamespace("writexl", quietly = TRUE)) {
            kit_download_button(
              # 原文：下載摘要 Excel
              session, "sum_xlsx", "\u4e0b\u8f09\u6458\u8981 Excel", timestamped_name("summary")("xlsx"),
              function(file) writexl::write_xlsx(summary_plain(r$table), file),
              kit_btn_class("secondary")
            )
          }
        )
      )
    })
    output$sum_table <- shiny::renderTable({
      r <- shiny::req(sum_res())
      summary_plain(utils::head(r$table, SUMMARY_SHOW_ROWS)) |>
        summary_display_ints()
    # 原文：—
    }, striped = TRUE, spacing = "s", digits = 3, na = "\u2014")

    # 摘要的程式碼：上面選的檔案、目前的分組與變項
    summary_code_now <- function(f, in_place) {
      src <- sum_src()
      vars <- setdiff(input$sum_vars %||% character(0), input$sum_groups %||% character(0))
      if (!is.null(src$data)) vars <- intersect(vars, summary_numeric_cols(src$data))
      if (is.null(src) || length(vars) == 0) return(NULL)
      pos <- match(src$key, files$keys())
      groups <- input$sum_groups %||% character(0)
      df <- src$data
      labelled <- groups[purrr::map_lgl(groups, function(g) haven::is.labelled(df[[g]]))]
      filtered <- isTRUE(specs_now()[[src$key]]$active)
      obj <- if (filtered) filter_target_obj(f$obj[pos], in_place) else f$obj[pos]
      code_summary(
        obj, sub("^data_", "summary_", f$obj[pos]), groups, vars,
        input$sum_stats %||% character(0), labelled, name = shown_of(src$key)
      )
    }

    use_filtered <- shiny::reactive({
      res <- result()
      !is.null(res) && use_downstream() && identical(res$keys, files$keys())
    })

    list(
      result = tab$result,
      code = page_code,
      data = shiny::reactive(if (use_filtered()) result()$data else working$data()),
      source = working$source,
      code_cells = working$code_cells,
      processed = working$processed,
      filtered = use_filtered,
      # "stale"：篩選的設定或資料改了、舊結果已清除（後面的分頁用沒篩選的資料並提醒）
      filter_state = shiny::reactive({
        if (use_filtered()) {
          "on"
        } else if (identical(tab$state(), "stale") && use_downstream()) {
          "stale"
        } else {
          "off"
        }
      }),
      # 這一頁的狀態（步驟分頁打 ✓ 用）
      state = tab$state
    )
  })
}

#' 一個條件的值：依比較方式換成數字框、兩個數字框、選值、輸入文字
#' @param id function(name) 回傳輸入的完整 id
#' @param choices filter_value_choices() 的結果（NULL：值太多，自己輸入）
#' @param now 目前的值（換欄、換比較方式時保留）
#' @param labels 數值標籤的說明（「1 男、2 女」，filter_value_labels_text()）；NULL 時不顯示
#' @param date 日期欄：自己輸入時提示格式（2017-04-15）
#' @noRd
filter_value_ui <- function(id, op, choices, now, labels = NULL, date = FALSE) {
  num <- function(name) {
    shiny::numericInput(id(name), NULL, value = now[[name]] %||% NA, width = "9rem")
  }
  hint <- function(text) shiny::tags$small(class = "kit-hint d-block", text)
  if (op %in% c("eq", "ne", "gt", "ge", "lt", "le")) {
    if (is.null(labels)) return(num("num"))
    # 數字框旁邊列出數值標籤（sex：1 男、2 女），不用回 SPSS 查
    return(shiny::tags$div(
      class = "d-flex gap-2 align-items-start",
      num("num"), shiny::tags$small(class = "kit-hint pt-2", labels)
    ))
  }
  if (op == "between") {
    return(shiny::tags$div(
      class = "d-flex gap-2 align-items-start",
      # 原文：到
      num("lo"), shiny::tags$span(class = "pt-2", "\u5230"), num("hi")
    ))
  }
  if (op %in% c("in", "not_in")) {
    widget <- if (is.null(choices)) {
      shiny::textInput(
        id("text"), NULL, value = now$text %||% "", width = "16rem",
        # 原文：格式：2017-04-15 | 輸入一個值（要完全一樣）
        placeholder = if (isTRUE(date)) "\u683c\u5f0f\uff1a2017-04-15" else "\u8f38\u5165\u4e00\u500b\u503c\uff08\u8981\u5b8c\u5168\u4e00\u6a23\uff09"
      )
    } else {
      shiny::selectizeInput(
        id("values"), NULL, choices = choices, selected = now$values, multiple = TRUE,
        width = "20rem",
        # 原文：點這裡選值
        options = list(placeholder = "\u9ede\u9019\u88e1\u9078\u503c", plugins = list("remove_button"))
      )
    }
    return(shiny::tags$div(
      widget,
      hint(paste0(
        # 原文：格式：2017-04-15（2017/4/15 也可以）。
        if (isTRUE(date) && is.null(choices)) "\u683c\u5f0f\uff1a2017-04-15\uff082017/4/15 \u4e5f\u53ef\u4ee5\uff09\u3002",
        # 原文：空白的橫列不算符合。 | 空白的橫列會留下（空白不屬於任何一個值）。
        if (op == "in") "\u7a7a\u767d\u7684\u6a6b\u5217\u4e0d\u7b97\u7b26\u5408\u3002" else "\u7a7a\u767d\u7684\u6a6b\u5217\u6703\u7559\u4e0b\uff08\u7a7a\u767d\u4e0d\u5c6c\u65bc\u4efb\u4f55\u4e00\u500b\u503c\uff09\u3002"
      ))
    ))
  }
  if (op == "contains") {
    return(shiny::tags$div(
      shiny::textInput(
        id("text"), NULL, value = now$text %||% "", width = "16rem",
        # 原文：例如 臺北
        placeholder = "\u4f8b\u5982 \u81fa\u5317"
      ),
      # 原文：照字面比對，要一模一樣（全形、半形不同）；空白的橫列不算符合。
      hint("\u7167\u5b57\u9762\u6bd4\u5c0d\uff0c\u8981\u4e00\u6a21\u4e00\u6a23\uff08\u5168\u5f62\u3001\u534a\u5f62\u4e0d\u540c\uff09\uff1b\u7a7a\u767d\u7684\u6a6b\u5217\u4e0d\u7b97\u7b26\u5408\u3002")
    ))
  }
  NULL
}

#' 選欄的效果：「保留 3 欄、拿掉 2 欄（city、age_m）」
#' @noRd
filter_keep_count_text <- function(all, mode, picked) {
  # 原文：還沒有資料。
  if (length(all) == 0) return("\u9084\u6c92\u6709\u8cc7\u6599\u3002")
  kept <- filter_keep_cols(all, mode, intersect(picked %||% character(0), all))
  dropped <- setdiff(all, kept)
  # 原文：每一個直欄都拿掉了，至少要保留一個直欄。
  if (length(kept) == 0) return("\u6bcf\u4e00\u500b\u76f4\u6b04\u90fd\u62ff\u6389\u4e86\uff0c\u81f3\u5c11\u8981\u4fdd\u7559\u4e00\u500b\u76f4\u6b04\u3002")
  # 原文：全部  |  直欄都保留。
  if (length(dropped) == 0) return(paste0("\u5168\u90e8 ", kit_num(length(all)), " \u76f4\u6b04\u90fd\u4fdd\u7559\u3002"))
  paste0(
    # 原文：保留  |  直欄，拿掉  |  直欄（
    "\u4fdd\u7559 ", kit_num(length(kept)), " \u76f4\u6b04\uff0c\u62ff\u6389 ", kit_num(length(dropped)), " \u76f4\u6b04\uff08",
    # 原文：、 | … | ）。
    paste(utils::head(dropped, 6), collapse = "\u3001"), if (length(dropped) > 6) "\u2026", "\uff09\u3002"
  )
}

#' 摘要表給畫面與 Excel：類別欄轉成文字
#' @noRd
summary_plain <- function(tbl) {
  tbl[] <- lapply(tbl, function(x) if (is.factor(x)) as.character(x) else x)
  tbl
}

# 頁首的圖解：留下符合條件的列與要的欄
filter_diagram <- function() {
  kit_diagram(
    before = kit_dg_table(
      # 原文：篩選前
      data.frame(id = c(1, 2, 3), sex = c(1, 2, 1), score = c(52, NA, 61)), "\u7be9\u9078\u524d"
    ),
    # 原文：sex 等於 1，拿掉 sex
    after = kit_dg_table(data.frame(id = c(1, 3), score = c(52, 61)), "sex \u7b49\u65bc 1\uff0c\u62ff\u6389 sex"),
    # 原文：留下符合條件的橫列與要的直欄；沒有設定的檔案原樣往後傳
    caption = "\u7559\u4e0b\u7b26\u5408\u689d\u4ef6\u7684\u6a6b\u5217\u8207\u8981\u7684\u76f4\u6b04\uff1b\u6c92\u6709\u8a2d\u5b9a\u7684\u6a94\u6848\u539f\u6a23\u5f80\u5f8c\u50b3"
  )
}

#' 畫面上的摘要表：整數的欄（分組欄的代碼、人數）顯示成整數，不要寫成 1.000
#' @noRd
summary_display_ints <- function(tab) {
  whole <- function(x) is.double(x) && all(is.na(x) | (is.finite(x) & x == round(x)))
  dplyr::mutate(tab, dplyr::across(dplyr::where(whole), as.integer))
}
