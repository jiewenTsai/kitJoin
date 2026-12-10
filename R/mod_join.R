# 橫向資料串接

# 橫向資料串接的頁面：骨架是 kitDesign::kit_run_tab_ui()，中間是 ID 與串接方法的設定
mod_join_ui <- function(id) {
  ns <- shiny::NS(id)
  kit_run_tab_ui(
    # 原文：執行串接
    id, "\u57f7\u884c\u4e32\u63a5",
    guide = kit_tab_guide(
      goal = paste0(
        # 原文：把各波資料左右並排：每個人一個橫列，各波的變項加上波次名稱（例如 score_t1、score_t2）。
        "\u628a\u5404\u6ce2\u8cc7\u6599\u5de6\u53f3\u4e26\u6392\uff1a\u6bcf\u500b\u4eba\u4e00\u500b\u6a6b\u5217\uff0c\u5404\u6ce2\u7684\u8b8a\u9805\u52a0\u4e0a\u6ce2\u6b21\u540d\u7a31\uff08\u4f8b\u5982 score_t1\u3001score_t2\uff09\u3002",
        # 原文：寬格式（每人一個橫列、各波並排）適合重複量數變異數分析、成對 t 檢定，或在 SPSS 分析。
        "\u5bec\u683c\u5f0f\uff08\u6bcf\u4eba\u4e00\u500b\u6a6b\u5217\u3001\u5404\u6ce2\u4e26\u6392\uff09\u9069\u5408\u91cd\u8907\u91cf\u6578\u8b8a\u7570\u6578\u5206\u6790\u3001\u6210\u5c0d t \u6aa2\u5b9a\uff0c\u6216\u5728 SPSS \u5206\u6790\u3002"
      ),
      steps = kit_steps(
        # 原文：選擇用來辨識同一個人的 ID 直欄（各檔直欄名稱不同時，可以分別指定）
        "\u9078\u64c7\u7528\u4f86\u8fa8\u8b58\u540c\u4e00\u500b\u4eba\u7684 ID \u76f4\u6b04\uff08\u5404\u6a94\u76f4\u6b04\u540d\u7a31\u4e0d\u540c\u6642\uff0c\u53ef\u4ee5\u5206\u5225\u6307\u5b9a\uff09",
        # 原文：選擇要保留哪些人
        "\u9078\u64c7\u8981\u4fdd\u7559\u54ea\u4e9b\u4eba",
        # 原文：按「執行串接」，看結果與預覽
        "\u6309\u300c\u57f7\u884c\u4e32\u63a5\u300d\uff0c\u770b\u7d50\u679c\u8207\u9810\u89bd",
        # 原文：下載 CSV 或 SAV
        "\u4e0b\u8f09 CSV \u6216 SAV"
      ),
      # 原文：寬格式資料：一人一個橫列；直欄是 ID 加上各波的變項。
      output = "\u5bec\u683c\u5f0f\u8cc7\u6599\uff1a\u4e00\u4eba\u4e00\u500b\u6a6b\u5217\uff1b\u76f4\u6b04\u662f ID \u52a0\u4e0a\u5404\u6ce2\u7684\u8b8a\u9805\u3002",
      technical = paste0(
        # 原文：依序以 dplyr 的 left_join / inner_join / full_join 合併，ID 空白的橫列不互相配對；
        "\u4f9d\u5e8f\u4ee5 dplyr \u7684 left_join / inner_join / full_join \u5408\u4f75\uff0cID \u7a7a\u767d\u7684\u6a6b\u5217\u4e0d\u4e92\u76f8\u914d\u5c0d\uff1b",
        # 原文：非 ID 直欄依波次名稱加後綴（t1 → _t1）避免同名衝突。
        "\u975e ID \u76f4\u6b04\u4f9d\u6ce2\u6b21\u540d\u7a31\u52a0\u5f8c\u7db4\uff08t1 \u2192 _t1\uff09\u907f\u514d\u540c\u540d\u885d\u7a81\u3002"
      ),
      diagram = join_diagram()
    ),
    shiny::uiOutput(ns("source_note")),
    # 第一個檔案不是最早的一波時，執行前就提醒（黃色）
    shiny::uiOutput(ns("order_note")),
    shiny::checkboxInput(
      ns("id_per_file"),
      # 原文：各檔的 ID 直欄名稱不同（例如 w1_id、w2_id、w3id），分別指定每個檔案的 ID 直欄
      "\u5404\u6a94\u7684 ID \u76f4\u6b04\u540d\u7a31\u4e0d\u540c\uff08\u4f8b\u5982 w1_id\u3001w2_id\u3001w3id\uff09\uff0c\u5206\u5225\u6307\u5b9a\u6bcf\u500b\u6a94\u6848\u7684 ID \u76f4\u6b04",
      value = FALSE, width = "100%"
    ),
    shiny::conditionalPanel(
      "!input.id_per_file", ns = ns,
      shiny::selectizeInput(
        # 原文：用哪個直欄辨識同一個人？（ID，可多選）
        ns("by_vars"), "\u7528\u54ea\u500b\u76f4\u6b04\u8fa8\u8b58\u540c\u4e00\u500b\u4eba\uff1f\uff08ID\uff0c\u53ef\u591a\u9078\uff09",
        choices = NULL, multiple = TRUE,
        # 原文：請選擇 ID 直欄，例如 id
        options = list(create = FALSE, placeholder = "\u8acb\u9078\u64c7 ID \u76f4\u6b04\uff0c\u4f8b\u5982 id")
      ),
      shiny::tags$small(
        class = "kit-hint",
        # 原文：只列出每個檔案都有的直欄；括號裡是「不重複的比例」，ID 應該接近 100%。
        "\u53ea\u5217\u51fa\u6bcf\u500b\u6a94\u6848\u90fd\u6709\u7684\u76f4\u6b04\uff1b\u62ec\u865f\u88e1\u662f\u300c\u4e0d\u91cd\u8907\u7684\u6bd4\u4f8b\u300d\uff0cID \u61c9\u8a72\u63a5\u8fd1 100%\u3002",
        # 原文：請選每個人唯一的編號（例如受訪者編號）；不要用姓名，因為可能有人同名。
        "\u8acb\u9078\u6bcf\u500b\u4eba\u552f\u4e00\u7684\u7de8\u865f\uff08\u4f8b\u5982\u53d7\u8a2a\u8005\u7de8\u865f\uff09\uff1b\u4e0d\u8981\u7528\u59d3\u540d\uff0c\u56e0\u70ba\u53ef\u80fd\u6709\u4eba\u540c\u540d\u3002"
      )
    ),
    shiny::conditionalPanel(
      "input.id_per_file", ns = ns,
      shiny::uiOutput(ns("per_file_ids")),
      shiny::tags$small(
        class = "kit-hint",
        # 原文：每個檔案選自己的 ID 直欄；比對前會改成第 1 個檔案的直欄名稱，結果的 ID 直欄也用這個名稱。
        "\u6bcf\u500b\u6a94\u6848\u9078\u81ea\u5df1\u7684 ID \u76f4\u6b04\uff1b\u6bd4\u5c0d\u524d\u6703\u6539\u6210\u7b2c 1 \u500b\u6a94\u6848\u7684\u76f4\u6b04\u540d\u7a31\uff0c\u7d50\u679c\u7684 ID \u76f4\u6b04\u4e5f\u7528\u9019\u500b\u540d\u7a31\u3002",
        # 原文：括號裡是「不重複的比例」。用多個 ID 直欄時，各檔請依相同順序選。
        "\u62ec\u865f\u88e1\u662f\u300c\u4e0d\u91cd\u8907\u7684\u6bd4\u4f8b\u300d\u3002\u7528\u591a\u500b ID \u76f4\u6b04\u6642\uff0c\u5404\u6a94\u8acb\u4f9d\u76f8\u540c\u9806\u5e8f\u9078\u3002"
      )
    ),
    shiny::uiOutput(ns("id_check")),
    shiny::radioButtons(
      # 原文：要保留哪些人？
      ns("method"), "\u8981\u4fdd\u7559\u54ea\u4e9b\u4eba\uff1f",
      # 選項只寫白話；left join 這類名稱寫在「用 R 怎麼做」的程式碼註解
      choiceNames = kit_join_method_plain(), choiceValues = unname(KIT_JOIN_METHODS),
      selected = "full_join", width = "100%"
    ),
    join_method_example(),
    kit_advanced(
      shiny::checkboxInput(
        ns("keys_as_text"),
        # 原文：ID 型別不一致時（例如一波是數字、一波是文字），自動轉成文字再比對
        "ID \u578b\u5225\u4e0d\u4e00\u81f4\u6642\uff08\u4f8b\u5982\u4e00\u6ce2\u662f\u6578\u5b57\u3001\u4e00\u6ce2\u662f\u6587\u5b57\uff09\uff0c\u81ea\u52d5\u8f49\u6210\u6587\u5b57\u518d\u6bd4\u5c0d",
        value = TRUE, width = "100%"
      ),
      id_normalize_input(ns),
      shiny::selectizeInput(
        # 原文：不分波次的直欄（性別、出生日期…）：只留一個直欄、不加後綴
        ns("constant_cols"), "\u4e0d\u5206\u6ce2\u6b21\u7684\u76f4\u6b04\uff08\u6027\u5225\u3001\u51fa\u751f\u65e5\u671f\u2026\uff09\uff1a\u53ea\u7559\u4e00\u500b\u76f4\u6b04\u3001\u4e0d\u52a0\u5f8c\u7db4",
        choices = NULL, multiple = TRUE, width = "100%",
        # 原文：不選就每一波都留，例如 gender_t1、gender_t2
        options = list(create = FALSE, placeholder = "\u4e0d\u9078\u5c31\u6bcf\u4e00\u6ce2\u90fd\u7559\uff0c\u4f8b\u5982 gender_t1\u3001gender_t2")
      ),
      shiny::tags$small(
        class = "kit-hint",
        # 原文：選了的直欄取最早有值的那一波；各波的值不一樣時，完成後會列出幾個人不一樣。
        "\u9078\u4e86\u7684\u76f4\u6b04\u53d6\u6700\u65e9\u6709\u503c\u7684\u90a3\u4e00\u6ce2\uff1b\u5404\u6ce2\u7684\u503c\u4e0d\u4e00\u6a23\u6642\uff0c\u5b8c\u6210\u5f8c\u6703\u5217\u51fa\u5e7e\u500b\u4eba\u4e0d\u4e00\u6a23\u3002"
      )
    ),
    result = TRUE
  )
}

# 橫向資料串接。files：mod_upload_server()；working：mod_missing_server()；goto(tab)：換分頁。
# 狀態流在 kit_run_tab_server()；這裡是 ID 的選擇、串接、結果太大時的確認視窗、預覽與下載
mod_join_server <- function(id, files, working, goto) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    watch_goto_links(input, goto)

    output$source_note <- shiny::renderUI({
      kit_source_note_ui(
        length(files$keys()),
        working$source(),
        working$code_cells(),
        ns,
        filter = kit_filter_state(working),
        processed = kit_processed_not_used(working)
      )
    })

    # 第一個檔案不是最早的一波（例如依序加入 w3、w2、w1）：執行前就提醒，附上到「檔案上傳」的連結
    # 同一個檔上傳兩次：也在這裡先說（執行時會停下來）
    output$order_note <- shiny::renderUI({
      method <- input$method %||% "left_join"
      text <- wave_order_text(wave_order_info(files$labels(), files$names()), method)
      shiny::tagList(
        dup_files_callout(ns, upload_duplicates(files)),
        if (!is.null(text)) {
          kit_callout(
            warn = TRUE, text,
            # 向後追蹤樣本：執行時會停下來（join_waves()）
            # 原文：選「向後追蹤樣本」時，執行會停下來。
            if (identical(method, "left_join")) "\u9078\u300c\u5411\u5f8c\u8ffd\u8e64\u6a23\u672c\u300d\u6642\uff0c\u57f7\u884c\u6703\u505c\u4e0b\u4f86\u3002",
            " ", wave_order_link(ns, "goto_upload_order")
          )
        }
      )
    })

    # 「要保留哪些人？」的說明寫出目前排在第一個的檔案（t3：emo_w3.sav）
    shiny::observeEvent(list(files$names(), files$labels()), {
      nm <- files$names()
      first <- if (length(nm) > 0) {
        lab <- trimws(files$labels()[1] %||% "")
        # 原文：：
        if (!is.na(lab) && nzchar(lab)) paste0(lab, "\uff1a", nm[1]) else nm[1]
      }
      shiny::updateRadioButtons(
        session, "method",
        choiceNames = kit_join_method_plain(first), choiceValues = unname(KIT_JOIN_METHODS),
        selected = input$method %||% "full_join"
      )
    }, ignoreInit = TRUE)

    common_cols <- shiny::reactive({
      dfs <- files$data()
      if (length(dfs) == 0) return(character(0))
      purrr::reduce(purrr::map(dfs, names), intersect)
    })
    # ID 下拉選單要算每一欄的不重複比例（600 欄 × 10 檔約 1–2 秒）：切到這一頁才算
    kit_when_visible(kit_tab_visible(session, "join"), common_cols, function() {
      common <- common_cols()
      choices <- id_choices(files$data(), common)
      selected <- intersect(input$by_vars %||% character(0), common)
      if (length(selected) == 0) selected <- default_id_choice(choices)
      shiny::updateSelectizeInput(
        session,
        "by_vars",
        choices = choices,
        selected = selected
      )
    })

    # 不分波次的欄位：任何一個檔案有的非 ID 欄
    shiny::observeEvent(list(files$data(), id_spec()$by_vars), {
      dfs <- files$data()
      cols <- setdiff(unique(unlist(purrr::map(dfs, names))), id_spec()$by_vars)
      shiny::updateSelectizeInput(
        session, "constant_cols", choices = cols,
        selected = intersect(input$constant_cols %||% character(0), cols)
      )
    }, ignoreNULL = FALSE)

    # 各檔的 ID 欄名不同（共同欄裡沒有像 ID 的欄，但每個檔都有）時，自動改成分別指定
    shiny::observeEvent(files$keys(), {
      dfs <- files$data()
      if (length(dfs) < 2) return()
      each_has_id <- all(purrr::map_lgl(dfs, function(df) {
        length(guess_id_cols(names(df))) > 0
      }))
      if (length(guess_id_cols(common_cols())) == 0 && each_has_id) {
        shiny::updateCheckboxInput(session, "id_per_file", value = TRUE)
      }
    })

    # 每個檔案各自的 ID 下拉選單（id_<檔案 key>）
    output$per_file_ids <- shiny::renderUI({
      dfs <- files$data()
      if (length(dfs) == 0) return(NULL)
      keys <- files$keys()
      names_shown <- file_display_name(files$labels(), files$names())
      shiny::tags$div(
        class = "kit-per-file-ids",
        purrr::map(seq_along(dfs), function(i) {
          id <- paste0("id_", keys[i])
          cols <- names(dfs[[i]])
          choices <- id_choices(dfs[i], cols)
          prev <- intersect(shiny::isolate(input[[id]]) %||% character(0), cols)
          # 寬度跟著內容（約 28rem）：不拉滿整頁；手機上由 CSS 的 max-width: 100% 收窄
          shiny::selectizeInput(
            # 原文：的 ID 直欄
            ns(id), paste0(names_shown[i], "\u7684 ID \u76f4\u6b04"),
            choices = choices,
            selected = if (length(prev) > 0) prev else default_id_choice(choices),
            multiple = TRUE, width = "28rem",
            # 原文：請選擇這個檔案的 ID 直欄
            options = list(create = FALSE, placeholder = "\u8acb\u9078\u64c7\u9019\u500b\u6a94\u6848\u7684 ID \u76f4\u6b04")
          )
        })
      )
    })

    # 目前的 ID 設定：by_vars 是結果中的 ID 欄名；id_cols 是各檔自己的 ID 欄（NULL = 同名）
    id_spec <- shiny::reactive({
      if (!isTRUE(input$id_per_file)) {
        return(list(by_vars = input$by_vars %||% character(0), id_cols = NULL))
      }
      cols <- purrr::map(files$keys(), function(k) input[[paste0("id_", k)]] %||% character(0))
      list(by_vars = if (length(cols) > 0) cols[[1]] else character(0), id_cols = cols)
    })

    # 選好 ID 後，先看各檔的 ID 有沒有重複、空白
    output$id_check <- shiny::renderUI({
      spec <- id_spec()
      by_vars <- spec$by_vars
      dfs <- files$data()
      if (length(dfs) < 2 || length(by_vars) == 0) return(NULL)
      id_cols <- spec$id_cols %||% rep(list(by_vars), length(dfs))
      ok <- purrr::map2_lgl(dfs, id_cols, function(df, cols) {
        length(cols) == length(by_vars) && all(cols %in% names(df))
      })
      if (!all(ok)) return(NULL)
      names_shown <- file_display_name(files$labels(), files$names())
      id_check_ui(dfs, names_shown, by_vars, id_cols, id_normalize = input$id_normalize %||% character(0))
    })

    tab <- kit_run_tab_server(
      # 原文：執行串接
      input, output, session, "\u57f7\u884c\u4e32\u63a5",
      # 主要按鈕：檔案不夠或還沒選 ID 時停用
      ready = shiny::reactive({
        n <- length(files$keys())
        need <- kit_need_files(n, 2L)
        if (!is.null(need)) return(need)
        spec <- id_spec()
        if (length(spec$by_vars) == 0) {
          # 原文：選第 1 個檔案的 ID 直欄 | 選 ID 直欄
          return(if (isTRUE(input$id_per_file)) "\u9078\u7b2c 1 \u500b\u6a94\u6848\u7684 ID \u76f4\u6b04" else "\u9078 ID \u76f4\u6b04")
        }
        if (!is.null(spec$id_cols) && any(lengths(spec$id_cols) != length(spec$by_vars))) {
          # 原文：每個檔案選一樣多個 ID 直欄
          return("\u6bcf\u500b\u6a94\u6848\u9078\u4e00\u6a23\u591a\u500b ID \u76f4\u6b04")
        }
        character(0)
      }),
      ready_link = function() {
        # 原文：到「檔案上傳」加入檔案 →
        if (length(files$keys()) < 2) shiny::actionLink(ns("goto_upload"), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848 \u2192")
      },
      # 設定摘要：「本次：5 個檔案 · ID：各檔各自 · 全勤樣本 · 原始資料」
      settings = function() {
        n <- length(files$keys())
        if (n < 2) return(NULL)
        spec <- id_spec()
        id_text <- if (isTRUE(input$id_per_file)) {
          # 原文：ID：各檔各自指定
          "ID\uff1a\u5404\u6a94\u5404\u81ea\u6307\u5b9a"
        } else if (length(spec$by_vars) > 0) {
          # 原文：ID： | ＋
          paste0("ID\uff1a", paste(spec$by_vars, collapse = "\uff0b"))
        } else {
          # 原文：ID：還沒選
          "ID\uff1a\u9084\u6c92\u9078"
        }
        c(
          # 原文： 個檔案
          paste0(kit_num(n), " \u500b\u6a94\u6848"), id_text, kit_join_method_short(input$method),
          kit_source_short(working$source(), kit_filter_state(working) == "on")
        )
      },
      stale_on = function() {
        list(working$data(), files$labels(), id_spec(), input$method, input$keys_as_text,
             input$id_normalize, input$constant_cols)
      },
      # 原文：正在串接資料…
      progress = "\u6b63\u5728\u4e32\u63a5\u8cc7\u6599\u2026",
      run = function(confirm_large = FALSE) {
        dup_files_stop(upload_duplicates(files))
        spec <- id_spec()
        out <- join_waves(
          working$data(), files$names(), files$labels(), spec$by_vars,
          method = input$method, keys_as_text = isTRUE(input$keys_as_text),
          confirm_large = confirm_large, id_cols = spec$id_cols,
          id_normalize = input$id_normalize %||% character(0),
          constant_cols = input$constant_cols %||% character(0)
        )
        out$by_vars <- spec$by_vars
        # codebook 用：資料做過遺漏值處理時，「有來但沒填」包含換成空白的代碼（codebook_table()）
        attr(out$result, "kit_na_processed") <- identical(working$source(), "na")
        # 結果寫進暫存檔，記憶體只留把手（前幾橫列、列數、欄數；kit_store_result()）
        out$result <- kit_store_result(session, "join", out$result)
        out
      },
      done = function(out) {
        # 原文：串接完成：結果共  | 。
        msg <- paste0("\u4e32\u63a5\u5b8c\u6210\uff1a\u7d50\u679c\u5171 ", kit_dims(out$result$nrow, out$result$ncol), "\u3002")
        # 沒按「執行轉換」就用了原始資料（還有像遺漏值代碼的格子）：黃色「完成，但請注意」
        raw_note <- raw_codes_status_note(shiny::isolate(leftover_code_cells(working)()))
        if (length(out$order_warning) > 0) {
          # 第一個檔案不是最早的一波：黃色，到「檔案上傳」的連結放在狀態框最後（附註之後）
          return(kit_status("warning", msg, warnings = out$warnings,
                            notes = c(as.list(out$notes), as.list(raw_note),
                                      list(wave_order_link(ns, "goto_upload_order_2"))),
                            points = out$summary))
        }
        if (length(raw_note) > 0) {
          return(kit_status("warning", msg, warnings = out$warnings,
                            notes = c(as.list(out$notes), as.list(raw_note)), points = out$summary))
        }
        kit_done_status(msg, warnings = out$warnings, notes = out$notes, points = out$summary)
      },
      # 原文：串接
      error = function(e) kit_error_status(e, "\u4e32\u63a5", kit_stop_link(e, ns, length(files$keys()), 2L)),
      # 結果會暴增：跳出確認視窗，使用者按「仍要執行」才繼續（tab$run(confirm_large = TRUE)）
      confirm = list(kit_join_too_large = function(e) {
        shiny::showModal(shiny::modalDialog(
          # 原文：串接結果會非常大
          title = "\u4e32\u63a5\u7d50\u679c\u6703\u975e\u5e38\u5927",
          conditionMessage(e),
          footer = shiny::tagList(
            # 原文：取消，回去改 ID
            shiny::modalButton("\u53d6\u6d88\uff0c\u56de\u53bb\u6539 ID"),
            # 原文：仍要執行
            kit_button(ns("run_confirm"), "\u4ecd\u8981\u57f7\u884c", "danger")
          ),
          easyClose = TRUE
        ))
        kit_status("error", conditionMessage(e))
      }),
      # 重點（狀態框下面）：各檔案的人數
      result_ui = function(res) {
        shiny::tagList(
          # 原文：各檔案的人數
          shiny::h5("\u5404\u6a94\u6848\u7684\u4eba\u6578"),
          shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("people")))
        )
      },
      # 預覽與詳細核對收在細節列
      details_ui = function(res) {
        shiny::tagList(
          kit_detail(
            # 原文：結果預覽
            "\u7d50\u679c\u9810\u89bd",
            shiny::tags$p(class = "kit-hint", shiny::textOutput(ns("preview_meta"), inline = TRUE)),
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("preview")))
          ),
          kit_audit_detail(
            shiny::tags$p(class = "kit-hint", res$audit$rule),
            # 原文：最終核對
            shiny::h6("\u6700\u7d42\u6838\u5c0d"),
            shiny::tableOutput(ns("audit_checks")),
            # 原文：各檔案的橫列數與 ID
            shiny::h6("\u5404\u6a94\u6848\u7684\u6a6b\u5217\u6578\u8207 ID"),
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("audit_files"))),
            # 原文：逐步合併
            shiny::h6("\u9010\u6b65\u5408\u4f75"),
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("audit_steps")))
          )
        )
      },
      # page_code：同一個函式也交給 app 的流程紀錄（pipeline_log_server()）
      code = page_code <- function() {
        spec <- id_spec()
        code_join(code_files_from(files, 2L), spec$by_vars, input$method, id_cols = spec$id_cols,
                  id_normalize = input$id_normalize %||% character(0),
                  constant_cols = input$constant_cols %||% character(0))
      },
      code_note = KIT_CODE_NOTE_JOIN
    )
    clear_error_on_new_files(tab, files)
    result <- tab$result
    kit_store_release(session, result, "join")
    shiny::observeEvent(input$run_confirm, {
      shiny::removeModal()
      tab$run(confirm_large = TRUE)
    })

    kit_download_server(
      session, output,
      data_fn = function() {
        res <- result()
        if (is.null(res)) return(NULL)
        by_vars <- res$by_vars
        kit_result_view(res$result, function(df) reorder_key_first(df, by_vars))
      },
      filename_fn = timestamped_name("joined"),
      # 原文：執行串接
      run_label = "\u57f7\u884c\u4e32\u63a5",
      code_cells = leftover_code_cells(working)
    )

    output$people <- shiny::renderTable(
      result()$people, digits = 0, format.args = list(big.mark = ",")
    )
    output$preview_meta <- shiny::renderText({
      h <- shiny::req(result())$result   # 結果被清掉（例如 ② 重新執行）時不顯示
      kit_rows_note(h$nrow, h$ncol, KIT_PREVIEW_ROWS, KIT_PREVIEW_COLS)
    })
    output$preview <- shiny::renderTable(
      kit_preview_table(kit_result_head(result()$result), priority_cols = result()$by_vars),
      striped = TRUE, spacing = "s"
    )
    output$audit_checks <- shiny::renderTable(
      result()$audit$checks,
      digits = 0,
      # 原文：—
      na = "\u2014",
      format.args = list(big.mark = ",")
    )
    output$audit_files <- shiny::renderTable(
      result()$audit$files, digits = 0, format.args = list(big.mark = ",")
    )
    output$audit_steps <- shiny::renderTable(
      result()$audit$steps, digits = 0, format.args = list(big.mark = ",")
    )

    # 這一頁的狀態（步驟分頁打 ✓ 用）
    list(state = tab$state, result = tab$result, code = page_code)
  })
}

# 執行前的 ID 檢查（串接、流失樣本共用）：各檔 ID 的橫列數、不重複數、重複、空白，
# 加上和執行時同一句的提醒：不像 ID（第 1 個檔案不重複的比例太低）、ID 多選了直欄、ID 重複
# dfs：各檔原本的資料；id_cols：各檔自己的 ID 直欄（依序對應 by_vars）；
# base_name：不像 ID 時怎麼稱呼第 1 個檔案（流失樣本用「前期」）
# id_normalize：已勾的 ID 標準化（勾了就不再提醒前導零、大小寫）
# pairwise：流失樣本用 TRUE：ID 多選了直欄的檢查是前期和每個後期兩兩比（和執行時一樣），
#   好幾個後期時句子前面寫出是哪個後期；ID 重複只看前期（結果的橫列就是前期的橫列），
#   後期重複只附一句「不影響結果」（和執行後同一個說法）
id_check_ui <- function(dfs, names_shown, by_vars,
                        id_cols = rep(list(by_vars), length(dfs)), base_name = names_shown[1],
                        id_normalize = character(0), pairwise = FALSE) {
  tbl <- id_check_table(dfs, names_shown, by_vars, id_cols)
  # 第 5 欄是重複的 ID 數（好幾個 ID 直欄時是 ID 組合數）
  has_dup <- if (pairwise) tbl[[5]][1] > 0 else any(tbl[[5]] > 0)
  follow_dup <- pairwise && any(tbl[[5]][-1] > 0)
  # 第 1 個檔案的 ID 不重複的比例太低（例如選到月齡）：執行時會停下來，這裡先說同一句
  not_id <- tryCatch(not_id_check(dfs[[1]], id_cols[[1]], base_name), error = function(e) NULL)
  # 只留 ID 直欄、改成共同的名稱（不複製整份資料）
  id_only <- tryCatch(clean_keys(purrr::map(seq_along(dfs), function(i) {
    d <- dfs[[i]][id_cols[[i]]]
    names(d) <- by_vars
    d
  }), by_vars), error = function(e) NULL)
  # ID 選了好幾欄（例如 id＋sex），但多加的欄在各波不一樣：執行前就提醒（和完成後、停下來的同一句）
  extra_text <- character(0)
  extra_stop <- FALSE
  if (length(by_vars) >= 2 && !is.null(id_only)) {
    groups <- if (pairwise) lapply(seq_along(dfs)[-1], function(i) c(1L, i)) else list(seq_along(dfs))
    for (g in groups) {
      info <- tryCatch(extra_key_info(id_only[g], by_vars), error = function(e) NULL)
      if (is.null(info)) next
      # 原文：：
      prefix <- if (pairwise && length(dfs) > 2) paste0(names_shown[g[2]], "\uff1a") else ""
      if (isTRUE(info$stop)) {
        # 執行時停在第一個停下來的後期：只說這一句
        extra_text <- paste0(prefix, extra_key_stop_text(info))
        extra_stop <- TRUE
        break
      }
      extra_text <- c(extra_text, paste0(prefix, extra_key_warning_text(info)))
    }
  }
  # ID 只差在前導零或大小寫（001 和 1）：和執行後同一句
  zeros_text <- if (length(id_normalize) == 0 && !is.null(id_only)) {
    tryCatch(id_normalize_warning(id_only, by_vars), error = function(e) NULL)
  }
  shiny::tags$details(
    class = "kit-example",
    open = if (has_dup || length(extra_text) > 0 || length(not_id) > 0 || length(zeros_text) > 0) NA,
    shiny::tags$summary(
      if (length(not_id) > 0) {
        # 原文：⚠ ID 檢查： | ＋ |  看起來不像 ID，執行時會停下來
        paste0("\u26a0 ID \u6aa2\u67e5\uff1a", paste(id_cols[[1]], collapse = "\uff0b"), " \u770b\u8d77\u4f86\u4e0d\u50cf ID\uff0c\u57f7\u884c\u6642\u6703\u505c\u4e0b\u4f86")
      } else if (extra_stop) {
        # 原文：⚠ ID 檢查：ID 多選了直欄，一半以上的人配不起來，執行時會停下來
        "\u26a0 ID \u6aa2\u67e5\uff1aID \u591a\u9078\u4e86\u76f4\u6b04\uff0c\u4e00\u534a\u4ee5\u4e0a\u7684\u4eba\u914d\u4e0d\u8d77\u4f86\uff0c\u57f7\u884c\u6642\u6703\u505c\u4e0b\u4f86"
      } else if (has_dup && pairwise) {
        # 原文：⚠ ID 檢查：前期的 ID 重複
        "\u26a0 ID \u6aa2\u67e5\uff1a\u524d\u671f\u7684 ID \u91cd\u8907"
      } else if (has_dup) {
        # 原文：⚠ ID 檢查：有檔案的 ID 重複
        "\u26a0 ID \u6aa2\u67e5\uff1a\u6709\u6a94\u6848\u7684 ID \u91cd\u8907"
      } else if (length(zeros_text) > 0) {
        # 原文：⚠ ID 檢查：有 ID 只差在前導零或大小寫
        "\u26a0 ID \u6aa2\u67e5\uff1a\u6709 ID \u53ea\u5dee\u5728\u524d\u5c0e\u96f6\u6216\u5927\u5c0f\u5beb"
      } else if (length(extra_text) > 0) {
        # 原文：⚠ ID 檢查：ID 多選了直欄，有人會配不起來
        "\u26a0 ID \u6aa2\u67e5\uff1aID \u591a\u9078\u4e86\u76f4\u6b04\uff0c\u6709\u4eba\u6703\u914d\u4e0d\u8d77\u4f86"
      } else if (follow_dup) {
        # 原文：ID 檢查：前期的 ID 不重複
        "ID \u6aa2\u67e5\uff1a\u524d\u671f\u7684 ID \u4e0d\u91cd\u8907"
      } else {
        # 原文：ID 檢查：各檔的 ID 都不重複
        "ID \u6aa2\u67e5\uff1a\u5404\u6a94\u7684 ID \u90fd\u4e0d\u91cd\u8907"
      }
    ),
    if (length(not_id) > 0) shiny::tags$p(class = "kit-hint", not_id),
    lapply(extra_text, function(x) shiny::tags$p(class = "kit-hint", x)),
    if (length(zeros_text) > 0) shiny::tags$p(class = "kit-hint", zeros_text),
    shiny::tags$div(class = "kit-table-scroll", kit_static_table(tbl)),
    if (has_dup && length(not_id) == 0 && pairwise) {
      shiny::tags$small(
        class = "kit-hint",
        # 原文：前期的 ID 重複時，同一個人在結果中會佔多橫列，「人數」其實是橫列數。
        "\u524d\u671f\u7684 ID \u91cd\u8907\u6642\uff0c\u540c\u4e00\u500b\u4eba\u5728\u7d50\u679c\u4e2d\u6703\u4f54\u591a\u6a6b\u5217\uff0c\u300c\u4eba\u6578\u300d\u5176\u5be6\u662f\u6a6b\u5217\u6578\u3002",
        # 原文：請確認選的是每個人都不同的編號。
        "\u8acb\u78ba\u8a8d\u9078\u7684\u662f\u6bcf\u500b\u4eba\u90fd\u4e0d\u540c\u7684\u7de8\u865f\u3002"
      )
    } else if (has_dup && length(not_id) == 0) {
      shiny::tags$small(
        class = "kit-hint",
        # 原文：ID 重複時，同一個人在結果中會佔多橫列；重複很多時結果會暴增。
        "ID \u91cd\u8907\u6642\uff0c\u540c\u4e00\u500b\u4eba\u5728\u7d50\u679c\u4e2d\u6703\u4f54\u591a\u6a6b\u5217\uff1b\u91cd\u8907\u5f88\u591a\u6642\u7d50\u679c\u6703\u66b4\u589e\u3002",
        # 原文：請確認選的是每個人都不同的編號。
        "\u8acb\u78ba\u8a8d\u9078\u7684\u662f\u6bcf\u500b\u4eba\u90fd\u4e0d\u540c\u7684\u7de8\u865f\u3002"
      )
    },
    if (follow_dup) {
      shiny::tags$small(
        class = "kit-hint",
        # 原文：後期的 ID 重複不影響結果：比對時只看有沒有出現。
        "\u5f8c\u671f\u7684 ID \u91cd\u8907\u4e0d\u5f71\u97ff\u7d50\u679c\uff1a\u6bd4\u5c0d\u6642\u53ea\u770b\u6709\u6c92\u6709\u51fa\u73fe\u3002"
      )
    }
  )
}

# 「詳細核對」：結果下面那一排細節的一個（預設收起）
kit_audit_detail <- function(...) {
  # 原文：詳細核對（進階）
  kit_detail("\u8a73\u7d30\u6838\u5c0d\uff08\u9032\u968e\uff09", ...)
}

# 串接方法給使用者看的說明，去掉括號裡的技術名稱：「全勤樣本：只保留每個波次都有出席的人」
# 向後追蹤樣本的「第一波次」其實是排在第一個的檔案：改成這樣說；first 給了（「t3：emo_w3.sav」）時寫出是哪個檔案
kit_join_method_plain <- function(first = NULL) {
  # 原文：\\s*（[a-z]+ join）$
  out <- sub("\\s*\uff08[a-z]+ join\uff09$", "", names(KIT_JOIN_METHODS))
  # 原文：排在第一個的檔案（目前是  | ） | 排在第一個的檔案
  which_file <- if (length(first) == 1 && !is.na(first) && nzchar(first)) paste0("\u6392\u5728\u7b2c\u4e00\u500b\u7684\u6a94\u6848\uff08\u76ee\u524d\u662f ", first, "\uff09") else "\u6392\u5728\u7b2c\u4e00\u500b\u7684\u6a94\u6848"
  # 原文：第一波次
  sub("\u7b2c\u4e00\u6ce2\u6b21", which_file, out, fixed = TRUE)
}

# 設定摘要用的串接方法簡稱：「全勤樣本」
kit_join_method_short <- function(method) {
  label <- names(KIT_JOIN_METHODS)[match(method %||% "", KIT_JOIN_METHODS)]
  if (is.na(label)) return(NULL)
  # 原文：：.*$
  sub("\uff1a.*$", "", label)
}

# 設定摘要用的資料來源：「原始資料」或「② 處理後的資料」
kit_source_short <- function(source, filtered = FALSE) {
  if (isTRUE(filtered)) {
    # 原文：遺漏值處理、篩選後的資料 | 篩選後的原始資料
    return(if (identical(source, "na")) "\u907a\u6f0f\u503c\u8655\u7406\u3001\u7be9\u9078\u5f8c\u7684\u8cc7\u6599" else "\u7be9\u9078\u5f8c\u7684\u539f\u59cb\u8cc7\u6599")
  }
  # 原文：遺漏值處理後的資料 | 原始資料
  if (identical(source, "na")) "\u907a\u6f0f\u503c\u8655\u7406\u5f8c\u7684\u8cc7\u6599" else "\u539f\u59cb\u8cc7\u6599"
}

# 各分頁的「到 檔案上傳」「到 遺漏值處理」連結
watch_goto_links <- function(input, goto) {
  shiny::observeEvent(input$goto_upload, goto("upload"))
  shiny::observeEvent(input$goto_upload_status, goto("upload"))
  shiny::observeEvent(input$goto_missing, goto("missing"))
  # 同一頁第二個「到遺漏值處理」連結（id 不能重複）
  shiny::observeEvent(input$goto_missing_2, goto("missing"))
  shiny::observeEvent(input$goto_filter, goto("filter"))
  # 第一個檔案不是最早的一波：執行前的提醒、完成後的狀態框各一個連結
  shiny::observeEvent(input$goto_upload_order, goto("upload"))
  shiny::observeEvent(input$goto_upload_order_2, goto("upload"))
  # 同一個檔上傳兩次：執行前的提醒
  shiny::observeEvent(input$goto_upload_dup, goto("upload"))
}

# 「ID 比對前先標準化」的選項（串接、疊加、流失樣本共用；放在「進階設定」裡）
id_normalize_input <- function(ns) {
  shiny::checkboxGroupInput(
    # 原文：ID 比對前先標準化（編號寫法不一致時）
    ns("id_normalize"), "ID \u6bd4\u5c0d\u524d\u5148\u6a19\u6e96\u5316\uff08\u7de8\u865f\u5beb\u6cd5\u4e0d\u4e00\u81f4\u6642\uff09",
    choices = c(
      # 原文：ID 比對時去掉前導零（001 和 1 當成同一人）
      "ID \u6bd4\u5c0d\u6642\u53bb\u6389\u524d\u5c0e\u96f6\uff08001 \u548c 1 \u7576\u6210\u540c\u4e00\u4eba\uff09" = "zeros",
      # 原文：ID 比對時不分大小寫（a01 和 A01 當成同一人）
      "ID \u6bd4\u5c0d\u6642\u4e0d\u5206\u5927\u5c0f\u5beb\uff08a01 \u548c A01 \u7576\u6210\u540c\u4e00\u4eba\uff09" = "case"
    ),
    width = "100%"
  )
}

# 【停下來】時狀態框裡的連結（串接、疊加、流失共用）：內容相同的檔案 → 到「檔案上傳」移除；
# 向後追蹤樣本、第一個檔案不是最早的一波 → 到「檔案上傳」調整順序；檔案不夠 → 加入檔案
kit_stop_link <- function(e, ns, n_files, need = 2L) {
  if (inherits(e, "kit_dup_files")) return(dup_files_link(ns, "goto_upload_status"))
  if (inherits(e, "kit_wave_order")) return(wave_order_link(ns, "goto_upload_order_2"))
  kit_upload_todo(ns, n_files, need)
}

# 內容完全相同的檔案（同一個檔加了兩次）：每一對一句「第 1 個 emo_w1.sav 和第 2 個 emo_w1.sav」；
# 沒有時 character(0)。重複只看內容：檔名相同、內容不同（w1/emo.sav、w2/emo.sav）不算，照常執行。
# 每一欄（含標籤）都一樣才算；資料框本身的屬性（例如 readr 的 spec）不比
upload_duplicates <- function(files) {
  if (!is.function(files$data) || !is.function(files$names)) return(character(0))
  dfs <- files$data()
  nm <- as.character(files$names())
  n <- length(dfs)
  if (n < 2 || length(nm) != n) return(character(0))
  same <- function(a, b) {
    identical(dim(a), dim(b)) && identical(names(a), names(b)) &&
      all(vapply(seq_along(a), function(k) identical(a[[k]], b[[k]]), logical(1)))
  }
  out <- character(0)
  for (i in seq_len(n - 1)) {
    for (j in (i + 1):n) {
      if (!same(dfs[[i]], dfs[[j]])) next
      # 原文：第  |  個  |  和第  |  個 
      out <- c(out, paste0("\u7b2c ", i, " \u500b ", nm[i], " \u548c\u7b2c ", j, " \u500b ", nm[j]))
    }
  }
  out
}

# 內容相同的檔案的說明：照上傳順序算波次，後面的波次名稱都會對錯
dup_files_text <- function(dups) {
  items <- sub("[\u3002.]\\s*$", "", trimws(dups))
  paste0(
    # 原文：有檔案的內容完全相同（ | ； | ）。
    "\u6709\u6a94\u6848\u7684\u5167\u5bb9\u5b8c\u5168\u76f8\u540c\uff08", paste(items, collapse = "\uff1b"), "\uff09\u3002",
    # 原文：重複的檔案會被當成另一波，串接、疊加、流失的波次會對錯（例如第一波的資料被標成 t2）。
    "\u91cd\u8907\u7684\u6a94\u6848\u6703\u88ab\u7576\u6210\u53e6\u4e00\u6ce2\uff0c\u4e32\u63a5\u3001\u758a\u52a0\u3001\u6d41\u5931\u7684\u6ce2\u6b21\u6703\u5c0d\u932f\uff08\u4f8b\u5982\u7b2c\u4e00\u6ce2\u7684\u8cc7\u6599\u88ab\u6a19\u6210 t2\uff09\u3002",
    # 原文：請到「檔案上傳」移除重複的那一個再執行。
    "\u8acb\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u79fb\u9664\u91cd\u8907\u7684\u90a3\u4e00\u500b\u518d\u57f7\u884c\u3002"
  )
}

# 執行時：有重複的檔案就停下來（class kit_dup_files：狀態框附上到「檔案上傳」的連結）
dup_files_stop <- function(dups) {
  if (length(dups) > 0) kit_abort(dup_files_text(dups), class = "kit_dup_files")
  invisible(TRUE)
}

# 執行前的提醒（黃色）；沒有重複時 NULL
dup_files_callout <- function(ns, dups) {
  if (length(dups) == 0) return(NULL)
  # 原文：執行時會停下來。
  kit_callout(warn = TRUE, dup_files_text(dups), "\u57f7\u884c\u6642\u6703\u505c\u4e0b\u4f86\u3002", " ", dup_files_link(ns, "goto_upload_dup"))
}

# 「到「檔案上傳」移除重複的檔案」連結
dup_files_link <- function(ns, id) {
  # 原文：到「檔案上傳」移除重複的檔案 →
  shiny::actionLink(ns(id), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u79fb\u9664\u91cd\u8907\u7684\u6a94\u6848 \u2192")
}

# 第一個檔案不是最早的一波時「到檔案上傳調整順序」的連結（串接、疊加共用）
wave_order_link <- function(ns, id) {
  # 原文：到「檔案上傳」調整順序 →
  shiny::actionLink(ns(id), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u8abf\u6574\u9806\u5e8f \u2192")
}

# 頁首的圖解：全樣本（預設，full join）、向後追蹤樣本（left join）、全勤樣本（inner join）怎麼左右接起來
join_diagram <- function() {
  kit_diagram(
    before = list(
      # 原文：第 1 波（t1）
      kit_dg_table(data.frame(id = c("s1", "s2"), score = c(5, 3)), "\u7b2c 1 \u6ce2\uff08t1\uff09"),
      # 原文：第 2 波（t2）
      kit_dg_table(data.frame(id = c("s1", "s3"), score = c(6, 4)), "\u7b2c 2 \u6ce2\uff08t2\uff09")
    ),
    after = shiny::tags$div(
      class = "kit-dg-before",
      # 原文：全樣本（full join，預設）
      kit_dg_table(
        data.frame(id = c("s1", "s2", "s3"), score_t1 = c(5, 3, NA), score_t2 = c(6, NA, 4)),
        "\u5168\u6a23\u672c\uff08full join\uff0c\u9810\u8a2d\uff09"
      ),
      # 原文：向後追蹤樣本（left join）
      kit_dg_table(
        data.frame(id = c("s1", "s2"), score_t1 = c(5, 3), score_t2 = c(6, NA)),
        "\u5411\u5f8c\u8ffd\u8e64\u6a23\u672c\uff08left join\uff09"
      ),
      # 原文：全勤樣本（inner join）
      kit_dg_table(
        data.frame(id = "s1", score_t1 = 5, score_t2 = 6),
        "\u5168\u52e4\u6a23\u672c\uff08inner join\uff09"
      )
    ),
    # 原文：依 id 左右接起來：每人一個橫列，各波的變項加上波次名稱；預設為全樣本（full join），任何一波有出現的人都會保留
    caption = "\u4f9d id \u5de6\u53f3\u63a5\u8d77\u4f86\uff1a\u6bcf\u4eba\u4e00\u500b\u6a6b\u5217\uff0c\u5404\u6ce2\u7684\u8b8a\u9805\u52a0\u4e0a\u6ce2\u6b21\u540d\u7a31\uff1b\u9810\u8a2d\u70ba\u5168\u6a23\u672c\uff08full join\uff09\uff0c\u4efb\u4f55\u4e00\u6ce2\u6709\u51fa\u73fe\u7684\u4eba\u90fd\u6703\u4fdd\u7559"
  )
}
