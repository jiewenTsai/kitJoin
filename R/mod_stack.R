# 直向波次疊加

# 直向波次疊加的頁面：骨架是 kitDesign::kit_run_tab_ui()，這一頁沒有自己的設定
mod_stack_ui <- function(id) {
  ns <- shiny::NS(id)
  kit_run_tab_ui(
    # 原文：執行疊加
    id, "\u57f7\u884c\u758a\u52a0",
    guide = kit_tab_guide(
      goal = paste0(
        # 原文：把各波資料上下疊起來：每個人在每一波各佔一個橫列，並用 wave 直欄標示是哪一波。
        "\u628a\u5404\u6ce2\u8cc7\u6599\u4e0a\u4e0b\u758a\u8d77\u4f86\uff1a\u6bcf\u500b\u4eba\u5728\u6bcf\u4e00\u6ce2\u5404\u4f54\u4e00\u500b\u6a6b\u5217\uff0c\u4e26\u7528 wave \u76f4\u6b04\u6a19\u793a\u662f\u54ea\u4e00\u6ce2\u3002",
        # 原文：長格式（每人每波一個橫列）適合成長模型、混合模型（HLM）。
        "\u9577\u683c\u5f0f\uff08\u6bcf\u4eba\u6bcf\u6ce2\u4e00\u500b\u6a6b\u5217\uff09\u9069\u5408\u6210\u9577\u6a21\u578b\u3001\u6df7\u5408\u6a21\u578b\uff08HLM\uff09\u3002"
      ),
      steps = kit_steps(
        # 原文：確認「檔案上傳」中每個檔案的波次名稱（會填進 wave 直欄）
        "\u78ba\u8a8d\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u4e2d\u6bcf\u500b\u6a94\u6848\u7684\u6ce2\u6b21\u540d\u7a31\uff08\u6703\u586b\u9032 wave \u76f4\u6b04\uff09",
        # 原文：按「執行疊加」，看結果與預覽
        "\u6309\u300c\u57f7\u884c\u758a\u52a0\u300d\uff0c\u770b\u7d50\u679c\u8207\u9810\u89bd",
        # 原文：下載 CSV 或 SAV
        "\u4e0b\u8f09 CSV \u6216 SAV"
      ),
      # 原文：長格式資料：橫列數等於各檔橫列數相加；直欄是各檔直欄的聯集，再加上 wave 直欄。
      output = "\u9577\u683c\u5f0f\u8cc7\u6599\uff1a\u6a6b\u5217\u6578\u7b49\u65bc\u5404\u6a94\u6a6b\u5217\u6578\u76f8\u52a0\uff1b\u76f4\u6b04\u662f\u5404\u6a94\u76f4\u6b04\u7684\u806f\u96c6\uff0c\u518d\u52a0\u4e0a wave \u76f4\u6b04\u3002",
      technical = paste0(
        # 原文：以 dplyr::bind_rows() 垂直合併：同名直欄對齊，只出現在部分檔案的直欄在其他波填 NA；
        "\u4ee5 dplyr::bind_rows() \u5782\u76f4\u5408\u4f75\uff1a\u540c\u540d\u76f4\u6b04\u5c0d\u9f4a\uff0c\u53ea\u51fa\u73fe\u5728\u90e8\u5206\u6a94\u6848\u7684\u76f4\u6b04\u5728\u5176\u4ed6\u6ce2\u586b NA\uff1b",
        # 原文：同名直欄型別不一致（例如一波數字、一波文字）時統一轉成文字。
        "\u540c\u540d\u76f4\u6b04\u578b\u5225\u4e0d\u4e00\u81f4\uff08\u4f8b\u5982\u4e00\u6ce2\u6578\u5b57\u3001\u4e00\u6ce2\u6587\u5b57\uff09\u6642\u7d71\u4e00\u8f49\u6210\u6587\u5b57\u3002"
      ),
      diagram = stack_diagram()
    ),
    shiny::uiOutput(ns("source_note")),
    # 第一個檔案不是最早的一波時，執行前就提醒（黃色）
    shiny::uiOutput(ns("order_note")),
    # 各檔的 ID 欄名不同（ID、id、編號）：和串接頁一樣分別指定，疊加前改成同一個名稱
    shiny::checkboxInput(
      ns("id_per_file"),
      # 原文：各檔的 ID 直欄名稱不同（例如 ID、id、編號），分別指定；疊加前改成同一個名稱
      "\u5404\u6a94\u7684 ID \u76f4\u6b04\u540d\u7a31\u4e0d\u540c\uff08\u4f8b\u5982 ID\u3001id\u3001\u7de8\u865f\uff09\uff0c\u5206\u5225\u6307\u5b9a\uff1b\u758a\u52a0\u524d\u6539\u6210\u540c\u4e00\u500b\u540d\u7a31",
      value = FALSE, width = "100%"
    ),
    shiny::conditionalPanel(
      "input.id_per_file", ns = ns,
      shiny::uiOutput(ns("per_file_ids")),
      shiny::tags$small(
        class = "kit-hint",
        # 原文：每個檔案選自己的 ID 直欄；疊加前會改成第 1 個檔案的直欄名稱。括號裡是「不重複的比例」。
        "\u6bcf\u500b\u6a94\u6848\u9078\u81ea\u5df1\u7684 ID \u76f4\u6b04\uff1b\u758a\u52a0\u524d\u6703\u6539\u6210\u7b2c 1 \u500b\u6a94\u6848\u7684\u76f4\u6b04\u540d\u7a31\u3002\u62ec\u865f\u88e1\u662f\u300c\u4e0d\u91cd\u8907\u7684\u6bd4\u4f8b\u300d\u3002"
      )
    ),
    # ID 寫法不一致（001 和 1、a02 和 A02）：和串接頁一樣的選項
    kit_advanced(id_normalize_input(ns))
  )
}

# 直向波次疊加：狀態流在 kit_run_tab_server()，這裡只有疊加、狀態框的句子、預覽與下載
mod_stack_server <- function(id, files, working, goto) {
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
      text <- wave_order_text(wave_order_info(files$labels(), files$names()), "stack")
      shiny::tagList(
        dup_files_callout(ns, upload_duplicates(files)),
        if (!is.null(text)) kit_callout(warn = TRUE, text, " ", wave_order_link(ns, "goto_upload_order"))
      )
    })

    # 各檔的 ID 欄名不同（共同直欄裡沒有像 ID 的，但每個檔都有）時，自動改成分別指定（和串接頁一樣）
    shiny::observeEvent(files$keys(), {
      dfs <- files$data()
      if (length(dfs) < 2) return()
      common <- Reduce(intersect, lapply(dfs, names))
      each_has_id <- all(vapply(dfs, function(df) length(guess_id_cols(names(df))) > 0, logical(1)))
      if (length(guess_id_cols(common)) == 0 && each_has_id) {
        shiny::updateCheckboxInput(session, "id_per_file", value = TRUE)
      }
    })

    # 每個檔案各自的 ID 下拉選單（id_<檔案 key>）：勾了才顯示，看不到時不算
    output$per_file_ids <- shiny::renderUI({
      dfs <- files$data()
      if (length(dfs) == 0) return(NULL)
      keys <- files$keys()
      names_shown <- file_display_name(files$labels(), files$names())
      shiny::tags$div(
        class = "kit-per-file-ids",
        lapply(seq_along(dfs), function(i) {
          id <- paste0("id_", keys[i])
          cols <- names(dfs[[i]])
          choices <- id_choices(dfs[i], cols)
          prev <- intersect(shiny::isolate(input[[id]]) %||% character(0), cols)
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

    # 各檔的 ID 直欄（list）；沒有勾「分別指定」時 NULL（各檔同名，自動找）
    id_spec <- shiny::reactive({
      if (!isTRUE(input$id_per_file)) return(NULL)
      lapply(files$keys(), function(k) input[[paste0("id_", k)]] %||% character(0))
    })

    tab <- kit_run_tab_server(
      # 原文：執行疊加
      input, output, session, "\u57f7\u884c\u758a\u52a0",
      # 主要按鈕：不到 2 個檔案、或分別指定 ID 但還沒選好時停用
      ready = shiny::reactive({
        need <- kit_need_files(length(files$keys()), 2L)
        if (!is.null(need)) return(need)
        spec <- id_spec()
        if (!is.null(spec) && (length(spec[[1]]) == 0 || any(lengths(spec) != length(spec[[1]])))) {
          # 原文：每個檔案選一樣多個 ID 直欄
          return("\u6bcf\u500b\u6a94\u6848\u9078\u4e00\u6a23\u591a\u500b ID \u76f4\u6b04")
        }
        character(0)
      }),
      # 原文：到「檔案上傳」加入檔案 →
      ready_link = function() shiny::actionLink(ns("goto_upload"), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848 \u2192"),
      # 設定摘要：「本次：5 個檔案 · wave 欄填 t1、t2… · 原始資料」
      settings = function() {
        n <- length(files$keys())
        if (n < 2) return(NULL)
        labels <- files$labels()
        c(
          # 原文： 個檔案
          paste0(kit_num(n), " \u500b\u6a94\u6848"),
          # 原文：wave 直欄填  | 、
          paste0("wave \u76f4\u6b04\u586b ", paste(utils::head(labels, 6), collapse = "\u3001"),
                 # 原文：…
                 if (length(labels) > 6) "\u2026"),
          # 原文：ID：各檔各自指定
          if (isTRUE(input$id_per_file)) "ID\uff1a\u5404\u6a94\u5404\u81ea\u6307\u5b9a",
          kit_source_short(working$source(), kit_filter_state(working) == "on")
        )
      },
      stale_on = function() list(working$data(), files$labels(), id_spec(), input$id_normalize),
      # 原文：正在疊加資料…
      progress = "\u6b63\u5728\u758a\u52a0\u8cc7\u6599\u2026",
      run = function() {
        # 同一個檔上傳兩次：wave 直欄會對錯，停下來
        dup_files_stop(upload_duplicates(files))
        out <- stack_waves(working$data(), files$names(), files$labels(), id_cols = id_spec(),
                           id_normalize = input$id_normalize %||% character(0))
        # 結果寫進暫存檔，記憶體只留把手（前幾橫列、列數、欄數；kit_store_result()）
        out$result <- kit_store_result(session, "stack", out$result)
        out
      },
      done = function(out) {
        # 原文：疊加完成：結果共  | 。
        msg <- paste0("\u758a\u52a0\u5b8c\u6210\uff1a\u7d50\u679c\u5171 ", kit_dims(out$result$nrow, out$result$ncol), "\u3002")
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
      # 原文：疊加
      error = function(e) kit_error_status(e, "\u758a\u52a0", kit_stop_link(e, ns, length(files$keys()), 2L)),
      # 重點都在狀態框裡（各檔列數、wave 欄、只在部分波次的欄）；預覽與詳細核對收在細節列
      details_ui = function(res) {
        shiny::tagList(
          kit_detail(
            # 原文：結果預覽
            "\u7d50\u679c\u9810\u89bd",
            shiny::tags$p(class = "kit-hint", shiny::textOutput(ns("preview_meta"), inline = TRUE)),
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("preview")))
          ),
          kit_audit_detail(
            # 原文：最終核對
            shiny::h6("\u6700\u7d42\u6838\u5c0d"),
            shiny::tableOutput(ns("audit_checks")),
            # 原文：各檔案的橫列數
            shiny::h6("\u5404\u6a94\u6848\u7684\u6a6b\u5217\u6578"),
            shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("audit_files")))
          )
        )
      },
      code = page_code <- function() {
        spec <- id_spec()
        dfs <- files$data()
        code_stack(
          code_files_from(files, 2L), id_cols = spec,
          id_vars = if (length(dfs) >= 2) stack_id_vars(dfs, spec),
          id_normalize = input$id_normalize %||% character(0)
        )
      },
      code_note = KIT_CODE_NOTE_JOIN
    )
    clear_error_on_new_files(tab, files)
    result <- tab$result
    kit_store_release(session, result, "stack")

    # 匯出時 ID 與波次欄放最前面
    export_cols <- function(res) {
      unique(c(res$id_vars, guess_id_cols(res$result$names), res$wave_col))
    }
    kit_download_server(
      session, output,
      data_fn = function() {
        res <- result()
        if (is.null(res)) return(NULL)
        cols <- export_cols(res)
        kit_result_view(res$result, function(df) reorder_key_first(df, cols))
      },
      filename_fn = timestamped_name("stacked"),
      # 原文：執行疊加
      run_label = "\u57f7\u884c\u758a\u52a0",
      code_cells = leftover_code_cells(working)
    )

    output$preview_meta <- shiny::renderText({
      h <- shiny::req(result())$result   # 結果被清掉（例如 ② 重新執行）時不顯示
      kit_rows_note(h$nrow, h$ncol, KIT_PREVIEW_ROWS, KIT_PREVIEW_COLS)
    })
    output$preview <- shiny::renderTable({
      res <- result()
      kit_preview_table(kit_result_head(res$result), priority_cols = export_cols(res))
    }, striped = TRUE, spacing = "s")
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

    # 這一頁的狀態（步驟分頁打 ✓ 用）
    list(state = tab$state, result = tab$result, code = page_code)
  })
}

# 頁首的圖解：各波上下疊起來，加上 wave 欄
stack_diagram <- function() {
  kit_diagram(
    before = list(
      # 原文：第 1 波（t1）
      kit_dg_table(data.frame(id = c(1, 2), score = c(5, 3)), "\u7b2c 1 \u6ce2\uff08t1\uff09"),
      # 原文：第 2 波（t2）
      kit_dg_table(data.frame(id = c(1, 3), score = c(6, 4)), "\u7b2c 2 \u6ce2\uff08t2\uff09")
    ),
    after = kit_dg_table(
      data.frame(wave = c("t1", "t1", "t2", "t2"), id = c(1, 2, 1, 3), score = c(5, 3, 6, 4)),
      # 原文：結果
      "\u7d50\u679c", added = "wave"
    ),
    # 原文：上下疊起來：每人每一波一個橫列，新的 wave 直欄標示是哪一波
    caption = "\u4e0a\u4e0b\u758a\u8d77\u4f86\uff1a\u6bcf\u4eba\u6bcf\u4e00\u6ce2\u4e00\u500b\u6a6b\u5217\uff0c\u65b0\u7684 wave \u76f4\u6b04\u6a19\u793a\u662f\u54ea\u4e00\u6ce2"
  )
}
