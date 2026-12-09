# kitJoin 自己的 UI 元件（共用的介面元件在 kitDesign：kit_status()、kit_button()、kit_callout()…）

#' 到 kitsUI：依本機版、雲端版給不同的東西（一個 tag）
#'
#' - 雲端版（kit_is_cloud()）：開新分頁連到 KITSUI_URL，後面一行小字說明開的是雲端版。
#' - 本機版：不放連結（連結會把人帶到雲端版，作答檔就上傳到雲端了），
#'   改成一行說明：在 R 執行 kitsUI::run_kitsui()。
#'
#' @param label 連結文字，例如「開啟 kitsUI」「開啟 kitsUI，上傳這個檔 →」
#' @param kind "link"（文字連結）或按鈕種類（kit_btn_class()：「secondary」、「primary」）
#' @param class 連結另外加的 class（例如 "btn-sm"、"kit-next-link"）
#' @param cloud 是不是雲端版（預設 kit_is_cloud()；測試用）
#' @return 雲端版：<span class="kit-app-link"><a …>label</a> <small>…</small></span>；
#'   本機版：<span class="kit-hint kit-kitsui-local">本機版：…</span>
#' @noRd
# 原文：開啟 kitsUI
kit_kitsui_link <- function(label = "\u958b\u555f kitsUI", kind = "link", class = NULL,
                            cloud = kit_is_cloud()) {
  if (!isTRUE(cloud)) {
    return(shiny::tags$span(
      class = "kit-hint kit-kitsui-local",
      # 原文：本機版：在 R 執行 
      "\u672c\u6a5f\u7248\uff1a\u5728 R \u57f7\u884c ", shiny::tags$code("kitsUI::run_kitsui()"),
      # 原文： 開啟 kitsUI，作答檔不會離開這台電腦。
      " \u958b\u555f kitsUI\uff0c\u4f5c\u7b54\u6a94\u4e0d\u6703\u96e2\u958b\u9019\u53f0\u96fb\u8166\u3002"
    ))
  }
  # 連結本身是 kitDesign 的 kit_app_link()（外層 <span class="kit-app-link">）
  kit_app_link(label, KITSUI_URL, kind = kind, class = class,
               # 原文：（開啟網路上的雲端版 kitsUI）
               note = "\uff08\u958b\u555f\u7db2\u8def\u4e0a\u7684\u96f2\u7aef\u7248 kitsUI\uff09")
}

#' 開啟 kitsUI 的按鈕（舊名，和 kit_kitsui_link(kind = "secondary") 一樣）
#' @param kind 按鈕種類（kit_btn_class()）
#' @noRd
# 原文：開啟 kitsUI
kit_kitsui_button <- function(label = "\u958b\u555f kitsUI", kind = "secondary") {
  kit_kitsui_link(label, kind = kind)
}

#' 單檔上傳上限（MB）
#' @noRd
kit_max_upload_mb <- function() {
  round(getOption("shiny.maxRequestSize", KIT_UPLOAD_MB * 1024^2) / 1024^2)
}

#' 串接方法的小比較：和頁首圖解同一個例子（排在第一個的檔案 1、2 號；第二個 1、3 號），三種方式各留下誰
#' @noRd
join_method_example <- function() {
  shiny::tags$div(
    class = "kit-dg-compare",
    kit_dg_table(
      data.frame(
        # 原文：方式 | 全樣本（預設） | 向後追蹤樣本（排在第一個的檔案有的人） | 全勤樣本
        "\u65b9\u5f0f" = c("\u5168\u6a23\u672c\uff08\u9810\u8a2d\uff09", "\u5411\u5f8c\u8ffd\u8e64\u6a23\u672c\uff08\u6392\u5728\u7b2c\u4e00\u500b\u7684\u6a94\u6848\u6709\u7684\u4eba\uff09", "\u5168\u52e4\u6a23\u672c"),
        # 原文：留下的人 | 1、2、3 號 | 1、2 號 | 1 號
        "\u7559\u4e0b\u7684\u4eba" = c("1\u30012\u30013 \u865f", "1\u30012 \u865f", "1 \u865f"),
        # 原文：空白的格子 | 2 號的 t2、3 號的 t1 | 2 號的 t2 | 沒有
        "\u7a7a\u767d\u7684\u683c\u5b50" = c("2 \u865f\u7684 t2\u30013 \u865f\u7684 t1", "2 \u865f\u7684 t2", "\u6c92\u6709"),
        check.names = FALSE
      ),
      # 原文：三種方式各留下誰（排在第一個的檔案 t1 有 1、2 號，第二個 t2 有 1、3 號）
      title = "\u4e09\u7a2e\u65b9\u5f0f\u5404\u7559\u4e0b\u8ab0\uff08\u6392\u5728\u7b2c\u4e00\u500b\u7684\u6a94\u6848 t1 \u6709 1\u30012 \u865f\uff0c\u7b2c\u4e8c\u500b t2 \u6709 1\u30013 \u865f\uff09",
      row_header = TRUE
    )
  )
}

#' 停下來時「怎麼辦」的連結：檔案不夠時到 ① 加入檔案（夠了就是 NULL）
#'
#' id 是 goto_upload_status（頁面上方的提示框已經用了 goto_upload，id 不能重複）。
#' @param need 這一頁至少要幾個檔案
#' @noRd
kit_upload_todo <- function(ns, n_files, need = 1L) {
  if (n_files >= need) return(NULL)
  # 原文：到「檔案上傳」加入檔案 →
  shiny::actionLink(ns("goto_upload_status"), "\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848 \u2192")
}

#' 這個分頁現在看得到嗎（reactive）
#'
#' kit_server() 把 input$tabs 放在 session$userData$kit_active_tab；模組單獨測試、
#' 或 testServer() 沒有設定分頁時一律當作看得到（行為和以前一樣）。
#' @noRd
kit_tab_visible <- function(session, tab) {
  active <- session$userData$kit_active_tab
  shiny::reactive({
    if (!is.function(active)) return(TRUE)
    a <- active()
    is.null(a) || identical(a, tab)
  })
}

#' trigger() 變了就執行 handler()，但分頁看不到時先記著，切到那一頁才執行
#'
#' 上傳大檔案時，還沒打開的分頁不用先算（例如 ID 下拉選單要算每一欄的不重複比例）。
#' handler 在 isolate() 裡執行（和 observeEvent() 一樣）。
#' @noRd
kit_when_visible <- function(visible, trigger, handler, ignoreNULL = FALSE) {
  pending <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(trigger(), pending(TRUE), ignoreNULL = ignoreNULL)
  shiny::observe({
    if (!pending() || !visible()) return()
    pending(FALSE)
    shiny::isolate(handler())
  })
}

#' 目前使用哪一份資料（原始 / 遺漏值處理後 / 再經過篩選），以及檔案數不足的提醒
#'
#' @param n_files 已上傳檔案數（不到 2 個時回傳 NULL：由主要按鈕上面的「還差」說）
#' @param source "raw"、"na" 或 "stale"（② 的結果已清除、等待重新執行）
#' @param code_cells 原始資料中等於遺漏值代碼的格數
#' @param ns 模組的 namespace 函式（連結按鈕用）
#' @param filter 「篩選與摘要」：「on」（用篩選後的資料）、「stale」（篩選結果已清除、
#'   等待重新執行）或「off」（kit_filter_state()）
#' @noRd
kit_source_note_ui <- function(n_files, source, code_cells, ns, filter = "off", processed = FALSE) {
  # 檔案不夠時不另開提示框：主要按鈕停用，上面一行「還差」（kit_run_gate()）已經說了
  if (n_files < 2) return(NULL)
  on <- identical(filter, "on")
  if (on && identical(source, "na")) {
    return(shiny::tags$p(
      class = "kit-source-note",
      # 原文：目前使用：「遺漏值處理」處理後、再經過「篩選與摘要」的資料。
      "\u76ee\u524d\u4f7f\u7528\uff1a\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u8655\u7406\u5f8c\u3001\u518d\u7d93\u904e\u300c\u7be9\u9078\u8207\u6458\u8981\u300d\u7684\u8cc7\u6599\u3002"
    ))
  }
  if (on && identical(source, "raw") && code_cells == 0) {
    return(shiny::tags$p(
      # 原文：目前使用：原始資料，再經過「篩選與摘要」的資料。
      class = "kit-source-note", "\u76ee\u524d\u4f7f\u7528\uff1a\u539f\u59cb\u8cc7\u6599\uff0c\u518d\u7d93\u904e\u300c\u7be9\u9078\u8207\u6458\u8981\u300d\u7684\u8cc7\u6599\u3002"
    ))
  }
  extra <- if (on) {
    # 原文：這份資料也經過「篩選與摘要」篩選。
    shiny::tags$p(class = "kit-source-note", "\u9019\u4efd\u8cc7\u6599\u4e5f\u7d93\u904e\u300c\u7be9\u9078\u8207\u6458\u8981\u300d\u7be9\u9078\u3002")
  } else if (identical(filter, "stale")) {
    kit_callout(
      warn = TRUE,
      # 原文：「篩選與摘要」的設定或資料改過了，舊的篩選結果已清除，
      "\u300c\u7be9\u9078\u8207\u6458\u8981\u300d\u7684\u8a2d\u5b9a\u6216\u8cc7\u6599\u6539\u904e\u4e86\uff0c\u820a\u7684\u7be9\u9078\u7d50\u679c\u5df2\u6e05\u9664\uff0c",
      # 原文：請回「篩選與摘要」重新按「執行篩選」
      shiny::actionLink(ns("goto_filter"), "\u8acb\u56de\u300c\u7be9\u9078\u8207\u6458\u8981\u300d\u91cd\u65b0\u6309\u300c\u57f7\u884c\u7be9\u9078\u300d"),
      # 原文：；在那之前，這裡用的是沒有篩選的資料。
      "\uff1b\u5728\u90a3\u4e4b\u524d\uff0c\u9019\u88e1\u7528\u7684\u662f\u6c92\u6709\u7be9\u9078\u7684\u8cc7\u6599\u3002"
    )
  }
  note <- kit_source_note_missing(source, code_cells, ns, processed = processed)
  if (is.null(extra)) note else shiny::tagList(note, extra)
}

# 「遺漏值處理」有處理好的結果，但沒有勾選往後傳（working 沒有 processed 時當成 FALSE）
kit_processed_not_used <- function(working) {
  is.function(working$processed) && isTRUE(working$processed()) &&
    !identical(working$source(), "na")
}

#' 目前使用哪一份資料：原始 / 遺漏值處理後（kit_source_note_ui() 用）
#' @noRd
kit_source_note_missing <- function(source, code_cells, ns, processed = FALSE) {
  if (identical(source, "na")) {
    return(shiny::tags$p(
      class = "kit-source-note",
      # 原文：目前使用：「遺漏值處理」處理後的資料。
      "\u76ee\u524d\u4f7f\u7528\uff1a\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u8655\u7406\u5f8c\u7684\u8cc7\u6599\u3002"
    ))
  }
  if (identical(source, "stale")) {
    return(kit_callout(
      warn = TRUE,
      # 原文：目前使用：原始資料。「遺漏值處理」的代碼、設定或檔案改過了，舊的轉換結果已清除，
      "\u76ee\u524d\u4f7f\u7528\uff1a\u539f\u59cb\u8cc7\u6599\u3002\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u7684\u4ee3\u78bc\u3001\u8a2d\u5b9a\u6216\u6a94\u6848\u6539\u904e\u4e86\uff0c\u820a\u7684\u8f49\u63db\u7d50\u679c\u5df2\u6e05\u9664\uff0c",
      # 原文：請回「遺漏值處理」重新按「執行轉換」
      shiny::actionLink(ns("goto_missing"), "\u8acb\u56de\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u91cd\u65b0\u6309\u300c\u57f7\u884c\u8f49\u63db\u300d"),
      # 原文：；在那之前，這裡用的是還沒轉換的原始資料。
      "\uff1b\u5728\u90a3\u4e4b\u524d\uff0c\u9019\u88e1\u7528\u7684\u662f\u9084\u6c92\u8f49\u63db\u7684\u539f\u59cb\u8cc7\u6599\u3002"
    ))
  }
  # 「遺漏值處理」已處理、但沒有勾選往後傳：不要說「請先處理」，說沒有勾選
  if (isTRUE(processed)) {
    return(kit_callout(
      warn = TRUE,
      # 原文：目前使用：原始資料。「遺漏值處理」已處理，但沒有勾選「後面的分頁使用處理後的資料」，所以這裡還是原始資料。要用處理後的資料，請
      "\u76ee\u524d\u4f7f\u7528\uff1a\u539f\u59cb\u8cc7\u6599\u3002\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u5df2\u8655\u7406\uff0c\u4f46\u6c92\u6709\u52fe\u9078\u300c\u5f8c\u9762\u7684\u5206\u9801\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\u300d\uff0c\u6240\u4ee5\u9019\u88e1\u9084\u662f\u539f\u59cb\u8cc7\u6599\u3002\u8981\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\uff0c\u8acb",
      # 原文：回「遺漏值處理」勾選那個選項
      shiny::actionLink(ns("goto_missing"), "\u56de\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u52fe\u9078\u90a3\u500b\u9078\u9805"),
      # 原文：（遺漏值不用重新執行；這一頁執行過的話，要再按一次執行）。
      "\uff08\u907a\u6f0f\u503c\u4e0d\u7528\u91cd\u65b0\u57f7\u884c\uff1b\u9019\u4e00\u9801\u57f7\u884c\u904e\u7684\u8a71\uff0c\u8981\u518d\u6309\u4e00\u6b21\u57f7\u884c\uff09\u3002"
    ))
  }
  if (code_cells > 0) {
    return(kit_callout(
      warn = TRUE,
      # 原文：目前使用：原始資料。資料中有  |  格看起來是遺漏值代碼
      "\u76ee\u524d\u4f7f\u7528\uff1a\u539f\u59cb\u8cc7\u6599\u3002\u8cc7\u6599\u4e2d\u6709 ", kit_num(code_cells), " \u683c\u770b\u8d77\u4f86\u662f\u907a\u6f0f\u503c\u4ee3\u78bc",
      kit_found_codes_paren(),
      # 原文：若它們代表遺漏，請先
      "\u82e5\u5b83\u5011\u4ee3\u8868\u907a\u6f0f\uff0c\u8acb\u5148",
      # 原文：到「遺漏值處理」處理
      shiny::actionLink(ns("goto_missing"), "\u5230\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u8655\u7406"),
      # 原文：，否則會被當成一般數值。
      "\uff0c\u5426\u5247\u6703\u88ab\u7576\u6210\u4e00\u822c\u6578\u503c\u3002"
    ))
  }
  # 原文：目前使用：原始資料。
  shiny::tags$p(class = "kit-source-note", "\u76ee\u524d\u4f7f\u7528\uff1a\u539f\u59cb\u8cc7\u6599\u3002")
}

#' 上傳的檔案裡真的出現的遺漏值代碼（kit_server() 放在 session$userData$kit_found_codes）
#'
#' @param what "text"（「8888 不適用、9999 未填答」）或 "numbers"（「8888、9999」）
#' @return 文字；沒有檔案、沒有找到或沒有登記（模組單獨測試）時 ""
#' @noRd
kit_found_codes <- function(what = c("text", "numbers"), session = shiny::getDefaultReactiveDomain()) {
  what <- match.arg(what)
  f <- if (!is.null(session)) session$userData$kit_found_codes
  if (!is.function(f)) return("")
  out <- tryCatch(f()[[what]], error = function(e) "")
  if (is.character(out) && length(out) == 1 && !is.na(out)) out else ""
}

#' 來源說明裡括號中的代碼：有找到就用檔案裡的代碼，找不到時用一般的說法
#' @noRd
kit_found_codes_paren <- function() {
  found <- kit_found_codes("text")
  if (nzchar(found)) {
    # 原文：（例如  | ），
    paste0("\uff08\u4f8b\u5982 ", found, "\uff09\uff0c")
  } else {
    # 原文：（例如 9999，或 SPSS 數值標籤寫著「遺漏值」「跳答」的值），
    "\uff08\u4f8b\u5982 9999\uff0c\u6216 SPSS \u6578\u503c\u6a19\u7c64\u5beb\u8457\u300c\u907a\u6f0f\u503c\u300d\u300c\u8df3\u7b54\u300d\u7684\u503c\uff09\uff0c"
  }
}

#' 2 個以上的檔案：「並排」與「疊起來」兩條路一樣重要，各一行說什麼時候選（下一步的文字用）
#'
#' 連結的 id 是 goto_join、goto_stack（模組要自己接 observeEvent）；
#' 最後一行說合成一個檔以後，SAV 和 codebook 在那一頁下載。
#' @noRd
kit_combine_choices <- function(ns) {
  shiny::tagList(
    shiny::tags$ul(
      class = "kit-combine-choices",
      shiny::tags$li(
        # 原文：並排（每人一橫列，各波變項並排，例如 score_t1、score_t2）→ 用
        "\u4e26\u6392\uff08\u6bcf\u4eba\u4e00\u6a6b\u5217\uff0c\u5404\u6ce2\u8b8a\u9805\u4e26\u6392\uff0c\u4f8b\u5982 score_t1\u3001score_t2\uff09\u2192 \u7528 ",
        # 原文：橫向資料串接
        shiny::actionLink(ns("goto_join"), "\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5"),
        # 原文：。要算前後差異、跨波相關時選這個。
        "\u3002\u8981\u7b97\u524d\u5f8c\u5dee\u7570\u3001\u8de8\u6ce2\u76f8\u95dc\u6642\u9078\u9019\u500b\u3002"
      ),
      shiny::tags$li(
        # 原文：疊起來（每人每波一橫列，多一個 wave 直欄記波次）→ 用
        "\u758a\u8d77\u4f86\uff08\u6bcf\u4eba\u6bcf\u6ce2\u4e00\u6a6b\u5217\uff0c\u591a\u4e00\u500b wave \u76f4\u6b04\u8a18\u6ce2\u6b21\uff09\u2192 \u7528 ",
        # 原文：直向波次疊加
        shiny::actionLink(ns("goto_stack"), "\u76f4\u5411\u6ce2\u6b21\u758a\u52a0"),
        # 原文：。要做重複量數、多層次或成長模型時選這個。
        "\u3002\u8981\u505a\u91cd\u8907\u91cf\u6578\u3001\u591a\u5c64\u6b21\u6216\u6210\u9577\u6a21\u578b\u6642\u9078\u9019\u500b\u3002"
      )
    ),
    shiny::tags$p(
      class = "kit-hint kit-codebook-hint",
      # 原文：合成一個檔以後，在那一頁下面下載 SAV 和 codebook（資料字典）。
      "\u5408\u6210\u4e00\u500b\u6a94\u4ee5\u5f8c\uff0c\u5728\u90a3\u4e00\u9801\u4e0b\u9762\u4e0b\u8f09 SAV \u548c codebook\uff08\u8cc7\u6599\u5b57\u5178\uff09\u3002"
    )
  )
}

#' 「並排」「疊起來」兩個一樣大的按鈕（id：go_join、go_stack），放在 kit_next_step(button =)
#' @noRd
kit_combine_buttons <- function(ns) {
  shiny::tagList(
    # 原文：並排：橫向資料串接
    kit_button(ns("go_join"), "\u4e26\u6392\uff1a\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5 \u2192", "primary"),
    # 原文：疊起來：直向波次疊加
    kit_button(ns("go_stack"), "\u758a\u8d77\u4f86\uff1a\u76f4\u5411\u6ce2\u6b21\u758a\u52a0 \u2192", "primary")
  )
}

#' 接上 kit_combine_choices() 與 kit_combine_buttons() 的連結和按鈕
#' @noRd
watch_combine_links <- function(input, goto) {
  if (is.null(goto)) return(invisible())
  shiny::observeEvent(input$go_join, goto("join"))
  shiny::observeEvent(input$go_stack, goto("stack"))
  shiny::observeEvent(input$goto_join, goto("join"))
  shiny::observeEvent(input$goto_stack, goto("stack"))
}


# ── 下載 ─────────────────────────────────────────────────────────────────────

#' 下載區（CSV + CSV.GZ + SAV），畫在 kit_run_tab_ui(downloads = TRUE) 的 output downloads
#'
#' 沒有結果時顯示停用的按鈕與「先執行」提示；有結果時顯示下載按鈕、
#' 檔名與 SAV 自動改名提醒。
#'
#' 按鈕用 kitDesign::kit_download_button()：檔名在畫出按鈕時決定，
#' 檔案內容就是畫面上這份結果（結果更新時按鈕會重畫、網址跟著換）。
#'
#' @param session,output 模組的 session 與 output
#' @param data_fn 回傳要匯出的資料框，或 kit_store_result() 的把手（按下載時才讀檔）；
#'   沒有結果時回傳 NULL
#' @param filename_fn function(ext) 回傳下載檔名
#' @param run_label 產生結果的按鈕名稱（給提示用）
#' @param code_cells 傳回結果裡還有幾格像遺漏值代碼的函式（沒經過「遺漏值處理」時用
#'   原始資料的格數，處理過時傳回 0）；NULL 時不提醒
#' @param state_fn 傳回這一頁狀態（"error" 是上次執行停下來了）的函式；NULL 時用
#'   kit_server() 登記在 session$userData$kit_tab_state_fns 的那一頁（模組 id）
#' @noRd
kit_download_server <- function(session, output, data_fn, filename_fn, run_label,
                                code_cells = NULL, state_fn = NULL) {
  tab_state <- function() {
    f <- state_fn
    if (is.null(f)) {
      fns <- session$userData$kit_tab_state_fns
      id <- tryCatch(session$ns(NULL), error = function(e) NULL)
      if (is.list(fns) && is.character(id) && length(id) == 1) f <- fns[[id]]
    }
    if (is.function(f)) tryCatch(f(), error = function(e) NULL)
  }
  output$downloads <- shiny::renderUI({
    df <- data_fn()
    if (is.null(df)) {
      stopped <- identical(tab_state(), "error")
      # 還沒有檔案：不說「停下來了」，說還沒有檔案（kit_server() 登記的 kit_n_files）
      n_files_fn <- session$userData$kit_n_files
      no_files <- is.function(n_files_fn) && identical(tryCatch(n_files_fn(), error = function(e) NULL), 0L)
      disabled <- function(label) {
        shiny::tags$button(
          type = "button",
          class = paste("btn", kit_btn_class("secondary")),
          disabled = NA,
          shiny::icon("download"),
          label
        )
      }
      return(shiny::tags$div(
        class = "kit-downloads",
        # 原文：下載 CSV | 下載 CSV.GZ | 下載 SAV
        disabled("\u4e0b\u8f09 CSV"), disabled("\u4e0b\u8f09 CSV.GZ"), disabled("\u4e0b\u8f09 SAV"),
        # 原文：下載 DTA（Stata） | 下載 codebook
        disabled("\u4e0b\u8f09 DTA\uff08Stata\uff09"), disabled("\u4e0b\u8f09 codebook"),
        shiny::tags$small(
          class = "kit-hint",
          if (no_files) {
            # 原文：還沒有檔案：先到「檔案上傳」加入檔案，再按「 | 」。
            paste0("\u9084\u6c92\u6709\u6a94\u6848\uff1a\u5148\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u52a0\u5165\u6a94\u6848\uff0c\u518d\u6309\u300c", run_label, "\u300d\u3002")
          } else if (stopped) {
            # 原文：上次執行停下來了，照上面的說明改好後再按「 | 」。
            paste0("\u4e0a\u6b21\u57f7\u884c\u505c\u4e0b\u4f86\u4e86\uff0c\u7167\u4e0a\u9762\u7684\u8aaa\u660e\u6539\u597d\u5f8c\u518d\u6309\u300c", run_label, "\u300d\u3002")
          } else {
            # 原文：先按上方「 | 」，才能下載結果。
            paste0("\u5148\u6309\u4e0a\u65b9\u300c", run_label, "\u300d\uff0c\u624d\u80fd\u4e0b\u8f09\u7d50\u679c\u3002")
          }
        )
      ))
    }
    # 把手只有直欄名稱與前幾橫列：畫按鈕不用讀檔
    cols <- kit_result_names(df)
    renamed <- kit_export_rename_note(sav_renamed_cols(cols), dta_renamed_cols(cols))
    rm(df)
    n_codes <- if (is.function(code_cells)) code_cells() else 0
    # The writers read the data when the button is pressed (kit_download_writer()), so the
    # registered downloads do not keep a copy of the result after it is cleared.
    # A stored result (kit_store_result()) is read from its file only then.
    read_data <- function() kit_read_result(data_fn())
    button <- function(id, label, ext, writer, class) {
      kit_download_button(
        session, id, label, filename_fn(ext), kit_download_writer(read_data, writer, empty = KIT_DOWNLOAD_CLEARED), class
      )
    }
    write_sav_notify <- sav_notify_writer(session)
    codes_warn <- if (n_codes > 0) {
      found_text <- kit_found_codes("text")
      found_numbers <- kit_found_codes("numbers")
      # 原文：例如 9999
      if (!nzchar(found_text)) found_text <- "\u4f8b\u5982 9999"
      if (!nzchar(found_numbers)) found_numbers <- "9999"
      kit_callout(
        warn = TRUE,
        # 原文：這份結果用的是沒處理過的原始資料；上傳的檔案裡有  |  格像遺漏值代碼（ | ）。下載的檔案會把它們當成一般數字：CSV 裡會是  |  這些數字（還沒換成空白），SAV 也不會標成遺漏值；要改成遺漏值，請先到「遺漏值處理」按「執行轉換」，再回來重新執行。
        paste0("\u9019\u4efd\u7d50\u679c\u7528\u7684\u662f\u6c92\u8655\u7406\u904e\u7684\u539f\u59cb\u8cc7\u6599\uff1b\u4e0a\u50b3\u7684\u6a94\u6848\u88e1\u6709 ", kit_num(n_codes), " \u683c\u50cf\u907a\u6f0f\u503c\u4ee3\u78bc\uff08",
          found_text, "\uff09\u3002\u4e0b\u8f09\u7684\u6a94\u6848\u6703\u628a\u5b83\u5011\u7576\u6210\u4e00\u822c\u6578\u5b57\uff1aCSV \u88e1\u6703\u662f ", found_numbers,
          " \u9019\u4e9b\u6578\u5b57\uff08\u9084\u6c92\u63db\u6210\u7a7a\u767d\uff09\uff0cSAV \u4e5f\u4e0d\u6703\u6a19\u6210\u907a\u6f0f\u503c\uff1b\u8981\u6539\u6210\u907a\u6f0f\u503c\uff0c\u8acb\u5148\u5230\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u6309\u300c\u57f7\u884c\u8f49\u63db\u300d\uff0c\u518d\u56de\u4f86\u91cd\u65b0\u57f7\u884c\u3002")
      )
    }
    shiny::tagList(codes_warn, shiny::tags$div(
      class = "kit-downloads",
      # 原文：下載 CSV
      button("download_csv", "\u4e0b\u8f09 CSV", "csv", write_kit_csv, kit_btn_class("secondary")),
      # 原文：下載 CSV.GZ
      button("download_csvgz", "\u4e0b\u8f09 CSV.GZ", "csv.gz", write_kit_csv_gz, kit_btn_class("secondary")),
      # 原文：下載 SAV（SPSS）
      button("download_sav", "\u4e0b\u8f09 SAV\uff08SPSS\uff09", "sav", write_sav_notify, kit_btn_class("secondary")),
      # 原文：下載 DTA（Stata）
      button("download_dta", "\u4e0b\u8f09 DTA\uff08Stata\uff09", "dta", write_kit_dta, kit_btn_class("secondary")),
      kit_download_button(
        # 原文：下載 codebook
        session, "download_codebook", "\u4e0b\u8f09 codebook",
        sub("\\.csv$", "_codebook.csv", filename_fn("csv")),
        kit_download_writer(read_data, function(df, file) write_kit_csv(codebook_table(df), file),
                            empty = KIT_DOWNLOAD_CLEARED),
        kit_btn_class("secondary")
      ),
      shiny::tags$small(
        class = "kit-hint",
        if (n_codes > 0) {
          # 原文：CSV 可直接用 Excel 開啟；上面說的代碼會照原樣留在格子裡，只有本來就沒有值的格子是空白。
          "CSV \u53ef\u76f4\u63a5\u7528 Excel \u958b\u555f\uff1b\u4e0a\u9762\u8aaa\u7684\u4ee3\u78bc\u6703\u7167\u539f\u6a23\u7559\u5728\u683c\u5b50\u88e1\uff0c\u53ea\u6709\u672c\u4f86\u5c31\u6c92\u6709\u503c\u7684\u683c\u5b50\u662f\u7a7a\u767d\u3002"
        } else {
          # 原文：CSV 的遺漏值為空白儲存格，可直接用 Excel 開啟。
          "CSV \u7684\u907a\u6f0f\u503c\u70ba\u7a7a\u767d\u5132\u5b58\u683c\uff0c\u53ef\u76f4\u63a5\u7528 Excel \u958b\u555f\u3002"
        },
        # 原文：CSV.GZ 是壓縮過的 CSV，檔案較小，可直接上傳 kitsUI；Excel 不能直接開。
        "CSV.GZ \u662f\u58d3\u7e2e\u904e\u7684 CSV\uff0c\u6a94\u6848\u8f03\u5c0f\uff0c\u53ef\u76f4\u63a5\u4e0a\u50b3 kitsUI\uff1bExcel \u4e0d\u80fd\u76f4\u63a5\u958b\u3002",
        # 原文：codebook 是資料字典：每個直欄一個橫列，有變項標籤、數值標籤、遺漏值設定與有效筆數（CSV，Excel 可以開）。
        "codebook \u662f\u8cc7\u6599\u5b57\u5178\uff1a\u6bcf\u500b\u76f4\u6b04\u4e00\u500b\u6a6b\u5217\uff0c\u6709\u8b8a\u9805\u6a19\u7c64\u3001\u6578\u503c\u6a19\u7c64\u3001\u907a\u6f0f\u503c\u8a2d\u5b9a\u8207\u6709\u6548\u7b46\u6578\uff08CSV\uff0cExcel \u53ef\u4ee5\u958b\uff09\u3002",
        renamed
      )
    ))
  })
}

#' 下載區的提醒：匯出 SAV、DTA 時哪些直欄會改名
#'
#' 兩種改法一樣時說一句（「匯出 SAV、DTA 時……」），不一樣時各說一句（接成一個字串），各列前 5 個。
#' @param sav,dta sav_renamed_cols()、dta_renamed_cols() 的結果
#' @return 一個字串；都不用改名時 character(0)
#' @noRd
kit_export_rename_note <- function(sav, dta) {
  one <- function(what, rules, renamed) {
    paste0(
      # 原文：匯出  |  時，有  |  個直欄名稱不符合  |  規則，會自動改名：
      "\u532f\u51fa ", what, " \u6642\uff0c\u6709 ", kit_num(length(renamed)), " \u500b\u76f4\u6b04\u540d\u7a31\u4e0d\u7b26\u5408 ", rules, " \u898f\u5247\uff0c\u6703\u81ea\u52d5\u6539\u540d\uff1a",
      # 原文：→ | 、
      paste(utils::head(paste(names(renamed), "\u2192", renamed), 5), collapse = "\u3001"),
      # 原文： … | 。
      if (length(renamed) > 5) " \u2026" else "", "\u3002"
    )
  }
  if (length(sav) > 0 && identical(sav, dta)) {
    # 原文：SAV、DTA | SPSS、Stata
    return(one("SAV\u3001DTA", "SPSS\u3001Stata", sav))
  }
  # 一定是一個字串（放進 tags$small；長度 2 的文字向量會讓 renderUI 出錯）
  out <- c(
    if (length(sav) > 0) one("SAV", "SPSS", sav),
    if (length(dta) > 0) one("DTA", "Stata", dta)
  )
  if (length(out) == 0) character(0) else paste(out, collapse = " ")
}

#' kit_download_server(code_cells =)：working 沒經過「遺漏值處理」時，原始資料裡像遺漏值代碼的格數
#' @noRd
leftover_code_cells <- function(working) {
  force(working)
  function() if (identical(working$source(), "na")) 0 else working$code_cells()
}

#' 疊加、串接用了沒處理過的原始資料時，狀態框的附註（指向下載區上方的黃色提醒）
#'
#' 有附註時，狀態框用黃色的「完成，但請注意」，不用綠色的「完成」。
#' @param n_codes leftover_code_cells(working)() 的格數
#' @return 一句附註；沒有像遺漏值代碼的格子時 character(0)
#' @noRd
raw_codes_status_note <- function(n_codes) {
  if (!isTRUE(n_codes > 0)) return(character(0))
  # 原文：這份結果用的是沒處理過的原始資料（有  |  格像遺漏值代碼），請看下面的黃色提醒。
  paste0("\u9019\u4efd\u7d50\u679c\u7528\u7684\u662f\u6c92\u8655\u7406\u904e\u7684\u539f\u59cb\u8cc7\u6599\uff08\u6709 ", kit_num(n_codes),
         " \u683c\u50cf\u907a\u6f0f\u503c\u4ee3\u78bc\uff09\uff0c\u8acb\u770b\u4e0b\u9762\u7684\u9ec3\u8272\u63d0\u9192\u3002")
}

# 下載時結果已經清掉（kit_download_writer(empty =)）
# 原文：結果已經清除，請重新執行後再下載。
KIT_DOWNLOAD_CLEARED <- "\u7d50\u679c\u5df2\u7d93\u6e05\u9664\uff0c\u8acb\u91cd\u65b0\u57f7\u884c\u5f8c\u518d\u4e0b\u8f09\u3002"

#' SAV writer that shows a notification when value labels had to be changed
#' @noRd
sav_notify_writer <- function(session) {
  force(session)
  function(df, file) {
    written <- write_kit_sav(df, file)
    msg <- sav_fix_message(written)
    if (!is.null(msg)) {
      try(shiny::showNotification(
        msg, type = "warning", duration = KIT_NOTIFY_ERROR_SECONDS, session = session
      ), silent = TRUE)
    }
    invisible(written)
  }
}

#' 「篩選與摘要」的狀態："on"、"stale"、"off"（working 沒有這一項時是 "off"）
#' @param working mod_filter_server() 或 mod_missing_server() 的回傳
#' @noRd
kit_filter_state <- function(working) {
  if (is.function(working$filter_state)) working$filter_state() else "off"
}

#' 結果檔名：joined_20261022_153000.csv
#'
#' 一律用臺灣時間（雲端主機是 UTC）。
#' @noRd
timestamped_name <- function(prefix) {
  function(ext) {
    paste0(prefix, "_", format(Sys.time(), "%Y%m%d_%H%M%S", tz = "Asia/Taipei"), ".", ext)
  }
}

#' 「檔案上傳」的檔案變了：這一頁還停在【停下來】（例如沒有檔案就按了執行）時清掉，
#' 免得上傳之後還看到「請先到「檔案上傳」加入檔案」，以為上傳失敗
#' @param tab kit_run_tab_server() 的回傳值
#' @param files mod_upload_server() 的回傳值
#' @noRd
clear_error_on_new_files <- function(tab, files) {
  shiny::observeEvent(files$keys(), {
    if (identical(shiny::isolate(tab$status())$state, "error")) tab$status(kit_status())
  }, ignoreInit = TRUE, ignoreNULL = FALSE)
}
