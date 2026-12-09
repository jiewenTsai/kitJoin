# 摘要與次數表（獨立只讀檢視分頁：單/雙變項 table() 次數分配 + 分組連續統計量）

#' @noRd
mod_summary_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    kit_tab_guide(
      # 原文：快速檢視變項的次數分配（table / 交叉表）或各組統計量（人數、平均數、標準差）。只用來看，不會改資料。
      goal = "\u5feb\u901f\u6aa2\u8996\u8b8a\u9805\u7684\u6b21\u6578\u5206\u914d\uff08table / \u4ea4\u53c9\u8868\uff09\u6216\u5404\u7d44\u7d71\u8a08\u91cf\uff08\u4eba\u6578\u3001\u5e73\u5747\u6578\u3001\u6a19\u6e96\u5dee\uff09\u3002\u53ea\u7528\u4f86\u770b\uff0c\u4e0d\u6703\u6539\u8cc7\u6599\u3002",
      steps = kit_steps(
        # 原文：選擇要檢視的檔案
        "\u9078\u64c7\u8981\u6aa2\u8996\u7684\u6a94\u6848",
        # 原文：選擇「次數分配表（table）」或「分組統計量」
        "\u9078\u64c7\u300c\u6b21\u6578\u5206\u914d\u8868\uff08table\uff09\u300d\u6216\u300c\u5206\u7d44\u7d71\u8a08\u91cf\u300d",
        # 原文：選好變項，按「執行檢視」查看結果或下載 CSV / Excel
        "\u9078\u597d\u8b8a\u9805\uff0c\u6309\u300c\u57f7\u884c\u6aa2\u8996\u300d\u67e5\u770b\u7d50\u679c\u6216\u4e0b\u8f09 CSV / Excel"
      ),
      # 原文：唯讀統計表（可下載 CSV / Excel），不會影響其他分頁的資料。
      output = "\u552f\u8b80\u7d71\u8a08\u8868\uff08\u53ef\u4e0b\u8f09 CSV / Excel\uff09\uff0c\u4e0d\u6703\u5f71\u97ff\u5176\u4ed6\u5206\u9801\u7684\u8cc7\u6599\u3002",
      # 原文：次數表使用 table(..., useNA = "ifany") 並自動帶入 SPSS 數值標籤；分組統計量使用 group_by() 與 summarise()。
      technical = "\u6b21\u6578\u8868\u4f7f\u7528 table(..., useNA = \"ifany\") \u4e26\u81ea\u52d5\u5e36\u5165 SPSS \u6578\u503c\u6a19\u7c64\uff1b\u5206\u7d44\u7d71\u8a08\u91cf\u4f7f\u7528 group_by() \u8207 summarise()\u3002"
    ),
    shiny::uiOutput(ns("file_pick_ui")),
    shiny::uiOutput(ns("source_note")),
    shiny::radioButtons(
      # 原文：檢視模式
      ns("mode"), "\u6aa2\u8996\u6a21\u5f0f",
      choices = c(
        # 原文：次數分配表（table / 交叉表）
        "\u6b21\u6578\u5206\u914d\u8868\uff08table / \u4ea4\u53c9\u8868\uff09" = "freq",
        # 原文：分組統計量（平均數 / 標準差 / 最大最小值）
        "\u5206\u7d44\u7d71\u8a08\u91cf\uff08\u5e73\u5747\u6578 / \u6a19\u6e96\u5dee / \u6700\u5927\u6700\u5c0f\u503c\uff09" = "stats"
      ),
      selected = "freq", inline = TRUE, width = "100%"
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] === 'freq'", ns("mode")),
      shiny::selectizeInput(
        # 原文：要看次數分配的變項（必選 1 欄）
        ns("freq_var"), "\u8981\u770b\u6b21\u6578\u5206\u914d\u7684\u8b8a\u9805\uff08\u5fc5\u9078 1 \u6b04\uff09",
        choices = NULL, multiple = FALSE, width = "100%",
        # 原文：點這裡選變項
        options = list(placeholder = "\u9ede\u9019\u88e1\u9078\u8b8a\u9805")
      ),
      shiny::selectizeInput(
        # 原文：交叉分組變項（選填，留空則顯示單變項次數表）
        ns("freq_by"), "\u4ea4\u53c9\u5206\u7d44\u8b8a\u9805\uff08\u9078\u586b\uff0c\u7559\u7a7a\u5247\u986f\u793a\u55ae\u8b8a\u9805\u6b21\u6578\u8868\uff09",
        choices = NULL, multiple = FALSE, width = "100%",
        # 原文：不交叉（單變項次數表）
        options = list(placeholder = "\u4e0d\u4ea4\u53c9\uff08\u55ae\u8b8a\u9805\u6b21\u6578\u8868\uff09", allowEmptyOption = TRUE)
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] && input['%s'].length > 0", ns("freq_by"), ns("freq_by")),
        shiny::radioButtons(
          # 原文：交叉表顯示方式
          ns("freq_pct"), "\u4ea4\u53c9\u8868\u986f\u793a\u65b9\u5f0f",
          choices = c(
            # 原文：次數 | 列百分比 (%) | 欄百分比 (%)
            "\u6b21\u6578" = "count",
            "\u5217\u767e\u5206\u6bd4 (%)" = "row",
            "\u6b04\u767e\u5206\u6bd4 (%)" = "col"
          ),
          selected = "count", inline = TRUE
        )
      )
    ),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] === 'stats'", ns("mode")),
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
      )
    ),
    # 原文：執行檢視
    shiny::actionButton(ns("run"), "\u57f7\u884c\u6aa2\u8996", class = "btn-primary"),
    shiny::uiOutput(ns("result_ui")),
    kit_code_panel(ns("code"))
  )
}

#' @noRd
mod_summary_server <- function(id, files, prepared, goto = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!is.null(goto)) watch_goto_links(input, goto)

    dfs <- shiny::reactive({
      ks <- files$keys()
      d <- prepared$data()
      if (length(d) != length(ks)) return(list())
      stats::setNames(d, ks)
    })
    shown_of <- function(key) {
      i <- match(key, files$keys())
      if (is.na(i)) return(key)
      file_display_name(files$labels(), files$names())[i]
    }

    output$file_pick_ui <- shiny::renderUI({
      ks <- files$keys()
      if (length(ks) <= 1L) return(NULL)
      labs <- file_display_name(files$labels(), files$names())
      cur_sel <- shiny::isolate(input$file_key)
      if (is.null(cur_sel) || !(cur_sel %in% ks)) cur_sel <- ks[1L]
      shiny::selectInput(
        # 原文：選擇要檢視的檔案
        ns("file_key"), "\u9078\u64c7\u8981\u6aa2\u8996\u7684\u6a94\u6848",
        choices = stats::setNames(ks, labs), selected = cur_sel, width = "100%"
      )
    })

    cur_key <- shiny::reactive({
      ks <- files$keys()
      if (length(ks) == 0L) return(NULL)
      sel <- input$file_key
      if (!is.null(sel) && sel %in% ks) sel else ks[1L]
    })

    cur_df <- shiny::reactive({
      k <- cur_key()
      if (is.null(k)) return(NULL)
      dfs()[[k]]
    })

    output$source_note <- shiny::renderUI({
      df <- cur_df()
      k <- cur_key()
      if (is.null(df) || is.null(k)) return(NULL)
      who <- shown_of(k)
      dims <- kit_dims(nrow(df), ncol(df))
      src_lbl <- if (isTRUE(prepared$filtered())) {
        # 原文：篩選後的資料
        "\u7be9\u9078\u5f8c\u7684\u8cc7\u6599"
      } else if (isTRUE(prepared$processed())) {
        # 原文：遺漏值處理後的資料
        "\u907a\u6f0f\u503c\u8655\u7406\u5f8c\u7684\u8cc7\u6599"
      } else {
        # 原文：原始上傳資料
        "\u539f\u59cb\u4e0a\u50b3\u8cc7\u6599"
      }
      n_codes <- leftover_code_cells(prepared)()
      shiny::tagList(
        # 原文：目前檢視： | （ | ， | ）
        shiny::tags$p(class = "kit-source-note", paste0("\u76ee\u524d\u6aa2\u8996\uff1a", who, "\uff08", src_lbl, "\uff0c", dims, "\uff09")),
        if (n_codes > 0L) {
          kit_callout(
            warn = TRUE,
            # 原文：資料裡仍有  |  格疑似遺漏值代碼未處理，可先到「遺漏值處理」轉成空白，或直接用下方次數表檢視代碼分布。
            "\u8cc7\u6599\u88e1\u4ecd\u6709 ", kit_num(n_codes), " \u683c\u7591\u4f3c\u907a\u6f0f\u503c\u4ee3\u78bc\u672a\u8655\u7406\uff0c\u53ef\u5148\u5230\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u8f49\u6210\u7a7a\u767d\uff0c\u6216\u76f4\u63a5\u7528\u4e0b\u65b9\u6b21\u6578\u8868\u6aa2\u8996\u4ee3\u78bc\u5206\u5e03\u3002"
          )
        }
      )
    })

    all_cols <- shiny::reactive(names(cur_df()) %||% character(0))
    num_cols <- shiny::reactive({
      df <- cur_df()
      if (is.null(df)) character(0) else summary_numeric_cols(df)
    })

    shiny::observeEvent(list(all_cols(), num_cols()), {
      ac <- all_cols()
      nc <- num_cols()
      cur_fv <- shiny::isolate(input$freq_var)
      sel_fv <- if (!is.null(cur_fv) && cur_fv %in% ac) cur_fv else if (length(ac) > 0L) ac[1L] else ""
      cur_fb <- shiny::isolate(input$freq_by)
      sel_fb <- if (!is.null(cur_fb) && cur_fb %in% ac) cur_fb else ""
      shiny::updateSelectizeInput(session, "freq_var", choices = ac, selected = sel_fv)
      shiny::updateSelectizeInput(session, "freq_by", choices = c("(\u4e0d\u4ea4\u53c9)" = "", ac), selected = sel_fb)
      shiny::updateSelectizeInput(session, "sum_groups", choices = ac, selected = intersect(shiny::isolate(input$sum_groups) %||% character(0), ac))
      shiny::updateSelectizeInput(session, "sum_vars", choices = nc, selected = intersect(shiny::isolate(input$sum_vars) %||% character(0), nc))
    }, ignoreNULL = FALSE)

    output$sum_quick <- shiny::renderUI({
      if (length(num_cols()) == 0L) return(NULL)
      pivot_quick_ui(ns("sum_pick"), pivot_name_groups(num_cols()))
    })
    shiny::observeEvent(input$sum_pick, {
      all <- num_cols()
      sel <- pivot_quick_pick(input$sum_pick, input$sum_vars, all, pivot_name_groups(all))
      shiny::updateSelectizeInput(session, "sum_vars", selected = sel)
    })

    res_val <- shiny::reactiveVal(NULL)
    err_val <- shiny::reactiveVal(NULL)
    state_val <- shiny::reactiveVal("idle")

    shiny::observeEvent(input$run, {
      df <- cur_df()
      k <- cur_key()
      md <- input$mode %||% "freq"
      out <- tryCatch({
        if (is.null(df)) kit_abort("\u8acb\u5148\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848\u3002")
        if (identical(md, "freq")) {
          v1 <- input$freq_var %||% ""
          if (!nzchar(v1)) kit_abort("\u8acb\u9078\u64c7\u8981\u770b\u6b21\u6578\u5206\u914d\u7684\u8b8a\u9805\u3002")
          v2 <- input$freq_by %||% ""
          if (!nzchar(v2)) {
            tbl <- freq_table_one(df, v1)
            list(mode = "freq_one", var = v1, table = tbl, truncated = isTRUE(attr(tbl, "truncated")), n_unique = attr(tbl, "n_unique"), key = k)
          } else {
            if (identical(v1, v2)) kit_abort("\u4ea4\u53c9\u5206\u7d44\u8b8a\u9805\u4e0d\u53ef\u8207\u4e3b\u8b8a\u9805\u76f8\u540c\u3002")
            pm <- input$freq_pct %||% "count"
            tbl <- freq_table_two(df, v1, v2, pct_mode = pm)
            list(mode = "freq_two", var = v1, by = v2, pct_mode = pm, table = tbl, truncated = isTRUE(attr(tbl, "truncated")), key = k)
          }
        } else {
          groups <- input$sum_groups %||% character(0)
          vars <- setdiff(input$sum_vars %||% character(0), groups)
          tbl <- summary_table(df, groups, vars, input$sum_stats %||% character(0))
          list(mode = "stats", table = tbl, skipped = attr(tbl, "skipped"), key = k)
        }
      }, error = function(e) e)

      if (inherits(out, "error")) {
        res_val(NULL)
        err_val(conditionMessage(out))
        state_val("error")
      } else {
        res_val(out)
        err_val(NULL)
        state_val("success")
      }
    })

    shiny::observeEvent(list(cur_df(), input$mode, input$freq_var, input$freq_by, input$freq_pct, input$sum_groups, input$sum_vars, input$sum_stats), {
      if (!is.null(res_val())) state_val("stale")
      res_val(NULL)
      err_val(NULL)
    }, ignoreInit = TRUE)

    output$result_ui <- shiny::renderUI({
      err <- err_val()
      if (!is.null(err)) return(shiny::tags$div(class = "mt-3", kit_callout(warn = TRUE, err)))
      r <- res_val()
      if (is.null(r)) {
        return(shiny::tags$p(class = "kit-hint mt-2", "\u9078\u597d\u8b8a\u9805\u5f8c\u6309\u300c\u57f7\u884c\u6aa2\u8996\u300d\u3002"))
      }
      trunc_note <- if (isTRUE(r$truncated)) {
        kit_callout(
          # 原文：此變項唯一值過多（共  |  種），畫面僅顯示前 20 名以保持流暢。
          paste0("\u6b64\u8b8a\u9805\u552f\u4e00\u503c\u904e\u591a\uff0c\u756b\u9762\u5df2\u81ea\u52d5\u5408\u4f75\u9918\u9805\u4ee5\u4fdd\u6301\u6d41\u66a2\u3002")
        )
      }
      shiny::tags$div(
        class = "mt-3",
        trunc_note,
        shiny::tags$div(class = "kit-table-scroll", shiny::tableOutput(ns("res_table"))),
        shiny::tags$div(
          class = "kit-downloads",
          kit_download_button(
            session, "dl_csv", "\u4e0b\u8f09\u7d50\u679c CSV", timestamped_name("summary")("csv"),
            function(file) write_kit_csv(r$table, file), kit_btn_class("secondary")
          ),
          if (requireNamespace("writexl", quietly = TRUE)) {
            kit_download_button(
              session, "dl_xlsx", "\u4e0b\u8f09\u7d50\u679c Excel", timestamped_name("summary")("xlsx"),
              function(file) writexl::write_xlsx(summary_plain(r$table), file),
              kit_btn_class("secondary")
            )
          }
        )
      )
    })

    output$res_table <- shiny::renderTable({
      r <- shiny::req(res_val())
      summary_plain(utils::head(r$table, SUMMARY_SHOW_ROWS)) |>
        summary_display_ints()
    }, striped = TRUE, spacing = "s", digits = 3, na = "\u2014")

    page_code <- shiny::reactive({
      k <- cur_key()
      if (is.null(k)) return(NULL)
      f <- code_files_from(files)
      pos <- match(k, files$keys())
      if (is.na(pos)) return(NULL)
      obj <- f$obj[pos]
      md <- input$mode %||% "freq"
      if (identical(md, "freq")) {
        v1 <- input$freq_var %||% ""
        if (!nzchar(v1)) return(NULL)
        code_freq(obj, v1, by_var = input$freq_by, pct_mode = input$freq_pct %||% "count", name = shown_of(k))
      } else {
        vars <- setdiff(input$sum_vars %||% character(0), input$sum_groups %||% character(0))
        if (length(vars) == 0L) return(NULL)
        df <- cur_df()
        groups <- input$sum_groups %||% character(0)
        labelled <- groups[purrr::map_lgl(groups, function(g) !is.null(df) && haven::is.labelled(df[[g]]))]
        summ <- code_summary(obj, sub("^data_", "summary_", obj), groups, vars, input$sum_stats %||% character(0), labelled, name = shown_of(k))
        list(tidy = code_lines("library(dplyr)", "library(tidyr)", "", summ), base = NULL)
      }
    })
    output$code <- shiny::renderUI({
      cd <- page_code()
      if (is.null(cd)) return(NULL)
      kit_code_blocks(cd, note = KIT_CODE_NOTE_JOIN)
    })

    list(
      result = res_val,
      code = page_code,
      state = state_val
    )
  })
}
