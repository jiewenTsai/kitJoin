# 流失樣本

# 流失樣本的頁面：骨架是 kitDesign::kit_run_tab_ui()，中間是前期、後期與 ID 的設定
mod_attrition_ui <- function(id) {
  ns <- shiny::NS(id)
  kit_run_tab_ui(
    # 原文：標記流失（加一個流失直欄）
    id, "\u6a19\u8a18\u6d41\u5931\uff08\u52a0\u4e00\u500b\u6d41\u5931\u76f4\u6b04\uff09",
    guide = kit_tab_guide(
      # 原文：以前期樣本為準，標記每個人在後期是否還有資料（有 = 留存，沒有 = 流失）。
      goal = "\u4ee5\u524d\u671f\u6a23\u672c\u70ba\u6e96\uff0c\u6a19\u8a18\u6bcf\u500b\u4eba\u5728\u5f8c\u671f\u662f\u5426\u9084\u6709\u8cc7\u6599\uff08\u6709 = \u7559\u5b58\uff0c\u6c92\u6709 = \u6d41\u5931\uff09\u3002",
      steps = kit_steps(
        # 原文：選擇前期樣本（基準）與後期樣本（比對）
        "\u9078\u64c7\u524d\u671f\u6a23\u672c\uff08\u57fa\u6e96\uff09\u8207\u5f8c\u671f\u6a23\u672c\uff08\u6bd4\u5c0d\uff09",
        # 原文：選擇用來辨識同一個人的 ID 直欄（前後期直欄名稱不同時，可以分別指定）
        "\u9078\u64c7\u7528\u4f86\u8fa8\u8b58\u540c\u4e00\u500b\u4eba\u7684 ID \u76f4\u6b04\uff08\u524d\u5f8c\u671f\u76f4\u6b04\u540d\u7a31\u4e0d\u540c\u6642\uff0c\u53ef\u4ee5\u5206\u5225\u6307\u5b9a\uff09",
        # 原文：按「標記流失（加一個流失直欄）」，看結果與預覽
        "\u6309\u300c\u6a19\u8a18\u6d41\u5931\uff08\u52a0\u4e00\u500b\u6d41\u5931\u76f4\u6b04\uff09\u300d\uff0c\u770b\u7d50\u679c\u8207\u9810\u89bd",
        # 原文：下載 CSV 或 SAV
        "\u4e0b\u8f09 CSV \u6216 SAV"
      ),
      # 原文：前期的全部資料，加上一個流失直欄：0 = 留存，1 = 流失。直欄名稱帶上後期的波次（例如後期是 t3 時叫 attrition_t3），三波跑兩次也分得出來。橫列數等於前期樣本橫列數。
      output = "\u524d\u671f\u7684\u5168\u90e8\u8cc7\u6599\uff0c\u52a0\u4e0a\u4e00\u500b\u6d41\u5931\u76f4\u6b04\uff1a0 = \u7559\u5b58\uff0c1 = \u6d41\u5931\u3002\u76f4\u6b04\u540d\u7a31\u5e36\u4e0a\u5f8c\u671f\u7684\u6ce2\u6b21\uff08\u4f8b\u5982\u5f8c\u671f\u662f t3 \u6642\u53eb attrition_t3\uff09\uff0c\u4e09\u6ce2\u8dd1\u5169\u6b21\u4e5f\u5206\u5f97\u51fa\u4f86\u3002\u6a6b\u5217\u6578\u7b49\u65bc\u524d\u671f\u6a23\u672c\u6a6b\u5217\u6578\u3002",
      note = paste0(
        # 原文：後期樣本只用來比對 ID，後期的其他變項不會出現在結果中。
        "\u5f8c\u671f\u6a23\u672c\u53ea\u7528\u4f86\u6bd4\u5c0d ID\uff0c\u5f8c\u671f\u7684\u5176\u4ed6\u8b8a\u9805\u4e0d\u6703\u51fa\u73fe\u5728\u7d50\u679c\u4e2d\u3002",
        # 原文：怎麼用：比較留存和流失的人在前期變項上有沒有差異（例如 t 檢定、卡方檢定），並報告流失率。t2 沒來、t3 又回來的人，在 t1 → t3 算留存。
        "\u600e\u9ebc\u7528\uff1a\u6bd4\u8f03\u7559\u5b58\u548c\u6d41\u5931\u7684\u4eba\u5728\u524d\u671f\u8b8a\u9805\u4e0a\u6709\u6c92\u6709\u5dee\u7570\uff08\u4f8b\u5982 t \u6aa2\u5b9a\u3001\u5361\u65b9\u6aa2\u5b9a\uff09\uff0c\u4e26\u5831\u544a\u6d41\u5931\u7387\u3002t2 \u6c92\u4f86\u3001t3 \u53c8\u56de\u4f86\u7684\u4eba\uff0c\u5728 t1 \u2192 t3 \u7b97\u7559\u5b58\u3002",
        # 原文：三波時一次只標一對：前期 t1、後期 t2 跑一次，前期 t1、後期 t3 再跑一次，得到 attrition_t2、attrition_t3 兩個檔，再到「橫向資料串接」用 ID 接起來；或直接用「全樣本」串接三波，某人在某一波的直欄全是空白，就是那一波沒來。
        "\u4e09\u6ce2\u6642\u4e00\u6b21\u53ea\u6a19\u4e00\u5c0d\uff1a\u524d\u671f t1\u3001\u5f8c\u671f t2 \u8dd1\u4e00\u6b21\uff0c\u524d\u671f t1\u3001\u5f8c\u671f t3 \u518d\u8dd1\u4e00\u6b21\uff0c\u5f97\u5230 attrition_t2\u3001attrition_t3 \u5169\u500b\u6a94\uff0c\u518d\u5230\u300c\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5\u300d\u7528 ID \u63a5\u8d77\u4f86\uff1b\u6216\u76f4\u63a5\u7528\u300c\u5168\u6a23\u672c\u300d\u4e32\u63a5\u4e09\u6ce2\uff0c\u67d0\u4eba\u5728\u67d0\u4e00\u6ce2\u7684\u76f4\u6b04\u5168\u662f\u7a7a\u767d\uff0c\u5c31\u662f\u90a3\u4e00\u6ce2\u6c92\u4f86\u3002"
      ),
      # 原文：前期的每一個橫列，若其 ID 出現在後期樣本中則為留存；ID 空白的橫列無法比對，流失直欄留空。
      technical = "\u524d\u671f\u7684\u6bcf\u4e00\u500b\u6a6b\u5217\uff0c\u82e5\u5176 ID \u51fa\u73fe\u5728\u5f8c\u671f\u6a23\u672c\u4e2d\u5247\u70ba\u7559\u5b58\uff1bID \u7a7a\u767d\u7684\u6a6b\u5217\u7121\u6cd5\u6bd4\u5c0d\uff0c\u6d41\u5931\u76f4\u6b04\u7559\u7a7a\u3002",
      diagram = attrition_diagram()
    ),
    shiny::uiOutput(ns("source_note")),
    shiny::fluidRow(
      shiny::column(
        5,
        # 原文：前期樣本（基準）
        shiny::selectInput(ns("baseline"), "\u524d\u671f\u6a23\u672c\uff08\u57fa\u6e96\uff09", choices = NULL)
      ),
      shiny::column(
        5,
        # 原文：後期樣本（比對）
        shiny::selectInput(ns("followup"), "\u5f8c\u671f\u6a23\u672c\uff08\u6bd4\u5c0d\uff09", choices = NULL)
      )
    ),
    # 前期、後期可能選反了：選的時候就提醒（不用等按執行）
    shiny::uiOutput(ns("order_check")),
    shiny::checkboxInput(
      ns("id_per_file"),
      # 原文：前期與後期的 ID 直欄名稱不同（例如 w1_id、w4id），分別指定
      "\u524d\u671f\u8207\u5f8c\u671f\u7684 ID \u76f4\u6b04\u540d\u7a31\u4e0d\u540c\uff08\u4f8b\u5982 w1_id\u3001w4id\uff09\uff0c\u5206\u5225\u6307\u5b9a",
      value = FALSE, width = "100%"
    ),
    shiny::fluidRow(
      shiny::column(
        5,
        shiny::selectizeInput(
          # 原文：用哪個直欄辨識同一個人？（ID，可多選）
          ns("id_vars"), "\u7528\u54ea\u500b\u76f4\u6b04\u8fa8\u8b58\u540c\u4e00\u500b\u4eba\uff1f\uff08ID\uff0c\u53ef\u591a\u9078\uff09",
          choices = NULL, multiple = TRUE,
          # 原文：請選擇 ID 直欄，例如 id
          options = list(create = FALSE, placeholder = "\u8acb\u9078\u64c7 ID \u76f4\u6b04\uff0c\u4f8b\u5982 id"),
          width = "100%"
        )
      ),
      shiny::column(
        5,
        shiny::conditionalPanel(
          "input.id_per_file", ns = ns,
          shiny::selectizeInput(
            # 原文：後期樣本的 ID 直欄
            ns("follow_id_vars"), "\u5f8c\u671f\u6a23\u672c\u7684 ID \u76f4\u6b04",
            choices = NULL, multiple = TRUE,
            # 原文：請選擇後期的 ID 直欄
            options = list(create = FALSE, placeholder = "\u8acb\u9078\u64c7\u5f8c\u671f\u7684 ID \u76f4\u6b04"),
            width = "100%"
          )
        )
      )
    ),
    shiny::tags$small(
      class = "kit-hint",
      # 原文：沒有勾選上面的選項時，只列出前期與後期樣本都有的直欄。
      "\u6c92\u6709\u52fe\u9078\u4e0a\u9762\u7684\u9078\u9805\u6642\uff0c\u53ea\u5217\u51fa\u524d\u671f\u8207\u5f8c\u671f\u6a23\u672c\u90fd\u6709\u7684\u76f4\u6b04\u3002",
      # 原文：括號裡是「不重複的比例」，ID 應該接近 100%。
      "\u62ec\u865f\u88e1\u662f\u300c\u4e0d\u91cd\u8907\u7684\u6bd4\u4f8b\u300d\uff0cID \u61c9\u8a72\u63a5\u8fd1 100%\u3002"
    ),
    shiny::uiOutput(ns("id_check")),
    result = TRUE
  )
}

# 流失樣本（參數同 mod_join_server()）。狀態流在 kit_run_tab_server()；這裡是前期、後期、ID 的選擇，
# 標記流失、人數表、預覽與下載
mod_attrition_server <- function(id, files, working, goto) {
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

    # 前期預設第一個檔案、後期預設第二個；保留使用者原本的選擇
    shiny::observeEvent(list(files$keys(), files$names(), files$labels()), {
      choices <- stats::setNames(
        files$keys(),
        file_display_name(files$labels(), files$names())
      )
      keep <- function(prev, fallback) {
        if (!is.null(prev) && prev %in% choices) prev else fallback
      }
      base <- keep(input$baseline, unname(choices[1]))
      follow <- keep(input$followup, unname(setdiff(choices, base)[1]))
      shiny::updateSelectInput(
        session,
        "baseline",
        choices = choices,
        selected = base
      )
      shiny::updateSelectInput(
        session,
        "followup",
        choices = choices,
        selected = follow
      )
    }, ignoreNULL = FALSE)

    picked <- shiny::reactive({
      pos <- match(
        c(input$baseline %||% "", input$followup %||% ""),
        files$keys()
      )
      dfs <- working$data()
      list(
        pos = pos,
        baseline = if (!is.na(pos[1])) dfs[[pos[1]]],
        followup = if (!is.na(pos[2])) dfs[[pos[2]]]
      )
    })

    # 前期與後期沒有同名的 ID 欄、但各自都有像 ID 的欄時，自動改成分別指定
    shiny::observeEvent(list(input$baseline, input$followup, files$data()), {
      p <- picked()
      if (is.null(p$baseline) || is.null(p$followup)) return()
      common <- intersect(names(p$baseline), names(p$followup))
      if (length(guess_id_cols(common)) == 0 &&
            length(guess_id_cols(names(p$baseline))) > 0 &&
            length(guess_id_cols(names(p$followup))) > 0) {
        shiny::updateCheckboxInput(session, "id_per_file", value = TRUE)
      }
    })

    shiny::observeEvent(
      list(input$baseline, input$followup, files$data(), input$id_per_file),
      {
        p <- picked()
        has_both <- !is.null(p$baseline) && !is.null(p$followup)
        per_file <- isTRUE(input$id_per_file)
        update_ids <- function(input_id, df, cols) {
          choices <- if (length(cols) > 0) id_choices(list(df), cols) else character(0)
          selected <- intersect(input[[input_id]] %||% character(0), cols)
          if (length(selected) == 0) selected <- default_id_choice(choices)
          shiny::updateSelectizeInput(session, input_id, choices = choices, selected = selected)
        }
        base_cols <- if (!has_both) {
          character(0)
        } else if (per_file) {
          names(p$baseline)
        } else {
          intersect(names(p$baseline), names(p$followup))
        }
        update_ids("id_vars", p$baseline, base_cols)
        if (per_file) {
          update_ids("follow_id_vars", p$followup, if (has_both) names(p$followup) else character(0))
        }
      },
      ignoreNULL = FALSE
    )

    # 後期用的 ID 欄：沒有分別指定時和前期相同
    follow_ids <- shiny::reactive({
      if (isTRUE(input$id_per_file)) input$follow_id_vars %||% character(0) else input$id_vars
    })

    # 前期、後期是不是選反了：波次名稱看得出先後（t1 < t2）時看名稱，不然看上傳順序
    reversed_reason <- shiny::reactive({
      attrition_reversed_reason(files$labels(), picked()$pos, files$names())
    })
    output$order_check <- shiny::renderUI({
      reason <- reversed_reason()
      if (is.null(reason)) return(NULL)
      kit_callout(warn = TRUE, attrition_reversed_text(
        reason,
        example = attrition_reversed_example(files$labels()[picked()$pos])
      ))
    })

    # 選好 ID 後，先看前期、後期的 ID（和串接同一張表）
    output$id_check <- shiny::renderUI({
      p <- picked()
      ids <- input$id_vars %||% character(0)
      follow <- follow_ids() %||% character(0)
      if (is.null(p$baseline) || is.null(p$followup) || p$pos[1] == p$pos[2]) return(NULL)
      if (length(ids) == 0 || length(follow) != length(ids)) return(NULL)
      if (!all(ids %in% names(p$baseline)) || !all(follow %in% names(p$followup))) return(NULL)
      shown <- file_display_name(files$labels(), files$names())[p$pos]
      # 原文：前期  | 後期  | 前期
      id_check_ui(list(p$baseline, p$followup), paste0(c("\u524d\u671f ", "\u5f8c\u671f "), shown), ids,
                  list(ids, follow), base_name = "\u524d\u671f")
    })

    tab <- kit_run_tab_server(
      # 原文：標記流失（加一個流失直欄）
      input, output, session, "\u6a19\u8a18\u6d41\u5931\uff08\u52a0\u4e00\u500b\u6d41\u5931\u76f4\u6b04\uff09",
      # 主要按鈕：檔案不夠、前後期同一個檔、還沒選 ID 時停用
      ready = shiny::reactive({
        need <- kit_need_files(length(files$keys()), 2L)
        if (!is.null(need)) return(need)
        pos <- picked()$pos
        # 原文：選前期與後期樣本
        if (anyNA(pos)) return("\u9078\u524d\u671f\u8207\u5f8c\u671f\u6a23\u672c")
        # 原文：前期與後期要選不同的檔案
        if (pos[1] == pos[2]) return("\u524d\u671f\u8207\u5f8c\u671f\u8981\u9078\u4e0d\u540c\u7684\u6a94\u6848")
        ids <- input$id_vars %||% character(0)
        # 原文：選 ID 直欄
        if (length(ids) == 0) return("\u9078 ID \u76f4\u6b04")
        if (length(follow_ids() %||% character(0)) != length(ids)) {
          # 原文：後期要選一樣多個 ID 直欄
          return("\u5f8c\u671f\u8981\u9078\u4e00\u6a23\u591a\u500b ID \u76f4\u6b04")
        }
        character(0)
      }),
      ready_link = function() {
        # 原文：到「檔案上傳」加入檔案 →
        if (length(files$keys()) < 2) shiny::actionLink(ns("goto_upload"), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848 \u2192")
      },
      # 設定摘要：「本次：前期 t1（w1.sav）→ 後期 t2（w2.sav） · ID：w1_id → w2_id」
      settings = function() {
        if (length(files$keys()) < 2) return(NULL)
        shown <- file_display_name(files$labels(), files$names())
        pos <- picked()$pos
        if (anyNA(pos)) return(NULL)
        ids <- input$id_vars %||% character(0)
        follow <- follow_ids() %||% character(0)
        id_text <- if (length(ids) == 0) {
          # 原文：ID：還沒選
          "ID\uff1a\u9084\u6c92\u9078"
        } else if (isTRUE(input$id_per_file) && !identical(ids, follow)) {
          # 原文：ID： | ＋ |  →  | ＋
          paste0("ID\uff1a", paste(ids, collapse = "\uff0b"), " \u2192 ", paste(follow, collapse = "\uff0b"))
        } else {
          # 原文：ID： | ＋
          paste0("ID\uff1a", paste(ids, collapse = "\uff0b"))
        }
        # 原文：前期  |  → 後期 
        c(paste0("\u524d\u671f ", shown[pos[1]], " \u2192 \u5f8c\u671f ", shown[pos[2]]), id_text,
          kit_source_short(working$source(), kit_filter_state(working) == "on"))
      },
      stale_on = function() {
        list(working$data(), input$baseline, input$followup, input$id_vars, follow_ids())
      },
      run = function() {
        if (length(files$keys()) < 2) {
          # 原文：需要至少 2 個檔案。請到「檔案上傳」再加入一個波次的檔案。
          kit_abort("\u9700\u8981\u81f3\u5c11 2 \u500b\u6a94\u6848\u3002\u8acb\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u518d\u52a0\u5165\u4e00\u500b\u6ce2\u6b21\u7684\u6a94\u6848\u3002")
        }
        p <- picked()
        # 原文：請選擇前期與後期樣本。
        if (anyNA(p$pos)) kit_abort("\u8acb\u9078\u64c7\u524d\u671f\u8207\u5f8c\u671f\u6a23\u672c\u3002")
        if (p$pos[1] == p$pos[2]) {
          # 原文：前期與後期選到同一個檔案了，請把後期樣本改成另一個波次。
          kit_abort("\u524d\u671f\u8207\u5f8c\u671f\u9078\u5230\u540c\u4e00\u500b\u6a94\u6848\u4e86\uff0c\u8acb\u628a\u5f8c\u671f\u6a23\u672c\u6539\u6210\u53e6\u4e00\u500b\u6ce2\u6b21\u3002")
        }
        out <- build_attrition(
          p$baseline, p$followup, input$id_vars,
          follow_id_vars = follow_ids() %||% character(0),
          flag_name = attrition_flag_name(files$labels()[p$pos[2]]),
          wave_labels = files$labels()[p$pos],
          # 後期的波次排在前期前面（例如前期選 t3、後期選 t1）：提醒可能選反了
          order_reversed = reversed_reason()
        )
        out$id_vars <- input$id_vars
        out
      },
      done = function(out) {
        flag <- out$result[[out$flag_col]]
        kit_done_status(
          paste0(
            # 原文：流失直欄加好了：前期  |  人中，留存 
            "\u6d41\u5931\u76f4\u6b04\u52a0\u597d\u4e86\uff1a\u524d\u671f ", kit_num(nrow(out$result)), " \u4eba\u4e2d\uff0c\u7559\u5b58 ",
            kit_num(sum(flag == 0L, na.rm = TRUE)),
            # 原文： 人、流失  |  人。
            " \u4eba\u3001\u6d41\u5931 ", kit_num(sum(flag == 1L, na.rm = TRUE)), " \u4eba\u3002",
            # ID 多選了直欄：流失的人裡有幾人只用第一欄就配得上
            out$id_only_text
          ),
          warnings = out$warnings, notes = out$notes
        )
      },
      error = function(e) {
        # 原文：標記流失（加一個流失直欄）
        kit_error_status(e, "\u6a19\u8a18\u6d41\u5931\uff08\u52a0\u4e00\u500b\u6d41\u5931\u76f4\u6b04\uff09", kit_upload_todo(ns, length(files$keys()), 2L))
      },
      # 重點：狀態框下面一張人數表；預覽收在細節列
      result_ui = function(res) {
        shiny::tagList(
          # 原文：各項人數
          shiny::h5("\u5404\u9805\u4eba\u6578"),
          shiny::tableOutput(ns("summary"))
        )
      },
      details_ui = function(res) {
        kit_detail(
          # 原文：結果預覽
          "\u7d50\u679c\u9810\u89bd",
          shiny::tags$p(
            class = "kit-hint",
            kit_rows_note(nrow(res$result), ncol(res$result), KIT_PREVIEW_ROWS, KIT_PREVIEW_COLS)
          ),
          shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("preview")))
        )
      },
      # page_code：同一個函式也交給 app 的流程紀錄（pipeline_log_server()）
      code = page_code <- function() {
        f <- code_files_from(files, 2L)
        uploaded <- length(files$keys()) >= 2
        pos <- picked()$pos
        code_attrition(
          f,
          if (uploaded) pos[1] else 1L,
          if (uploaded) pos[2] else 2L,
          input$id_vars,
          follow_ids() %||% input$id_vars,
          flag_name = attrition_flag_name(if (uploaded) files$labels()[pos[2]])
        )
      },
      code_note = KIT_CODE_NOTE_JOIN
    )
    clear_error_on_new_files(tab, files)
    result <- tab$result

    kit_download_server(
      session, output,
      data_fn = function() {
        res <- result()
        if (is.null(res)) NULL else reorder_key_first(res$result, res$id_vars)
      },
      filename_fn = timestamped_name("attrition"),
      # 原文：標記流失（加一個流失直欄）
      run_label = "\u6a19\u8a18\u6d41\u5931\uff08\u52a0\u4e00\u500b\u6d41\u5931\u76f4\u6b04\uff09",
      code_cells = leftover_code_cells(working)
    )

    output$summary <- shiny::renderTable(
      result()$summary, digits = 0, format.args = list(big.mark = ",")
    )
    output$preview <- shiny::renderTable({
      res <- result()
      kit_preview_table(
        res$result,
        priority_cols = c(res$id_vars, res$flag_col)
      )
    }, striped = TRUE, spacing = "s")

    # 這一頁的狀態（步驟分頁打 ✓ 用）
    list(state = tab$state, result = tab$result, code = page_code)
  })
}

# 頁首的圖解：前期的每個人，後期還有沒有資料
attrition_diagram <- function() {
  kit_diagram(
    before = list(
      # 原文：前期（t1）
      kit_dg_table(data.frame(id = c(1, 2, 3), score = c(5, 3, 4)), "\u524d\u671f\uff08t1\uff09"),
      # 原文：後期（t2）
      kit_dg_table(data.frame(id = c(1, 3), score = c(6, 2)), "\u5f8c\u671f\uff08t2\uff09")
    ),
    after = kit_dg_table(
      # 原文：0 留存 | 1 流失 | 0 留存
      data.frame(id = c(1, 2, 3), score = c(5, 3, 4), attrition = c("0 \u7559\u5b58", "1 \u6d41\u5931", "0 \u7559\u5b58")),
      # 原文：結果
      "\u7d50\u679c", added = "attrition"
    ),
    # 原文：以前期的人為準：後期還有資料的是留存（0），沒有的是流失（1）
    caption = "\u4ee5\u524d\u671f\u7684\u4eba\u70ba\u6e96\uff1a\u5f8c\u671f\u9084\u6709\u8cc7\u6599\u7684\u662f\u7559\u5b58\uff080\uff09\uff0c\u6c92\u6709\u7684\u662f\u6d41\u5931\uff081\uff09"
  )
}
