# 組裝整個 app：雲端版（根目錄 app.R）、本機 run.bat、套件 run_kitjoin() 共用

#' 建立 kitJoin Shiny app 物件
#'
#' 三種啟動方式都呼叫這個函式，所以看到的畫面一致；
#' 雲端版會在上方與頁尾多顯示雲端使用須知。
#'
#' @return [shiny::shinyApp()] 物件
#' @export
kit_app <- function() {
  kit_set_options()
  shiny::shinyApp(ui = kit_ui, server = kit_server)
}

# 下載的 log 與 ASCII 備用檔名用的 app 名稱（kitDesign::kit_download_button()）
.onLoad <- function(libname, pkgname) {
  if (is.null(getOption("kitDesign.app"))) options(kitDesign.app = "kitJoin")
}

#' 啟動前的 Shiny 設定（上傳上限）
#' @noRd
kit_set_options <- function() {
  options(
    shiny.maxRequestSize = KIT_UPLOAD_MB * 1024^2,
    shiny.autoload.r = FALSE
  )
}

#' 頁面（每次連線時產生，雲端判斷才會反映目前環境）
#'
#' 主題、樣式、頁首、瀏覽器端的小程式都由 kitDesign::kit_page() 放好；
#' 這裡只加 kitJoin 自己的東西：雲端版提醒、分頁。
#' @noRd
kit_ui <- function(request) {
  meta <- kit_app_description("kitJoin")
  kit_page(
    # 原文：KIT 資料處理工具 | 臺灣幼兒發展調查資料庫
    "KIT \u8cc7\u6599\u8655\u7406\u5de5\u5177", "\u81fa\u7063\u5e7c\u5152\u767c\u5c55\u8abf\u67e5\u8cc7\u6599\u5eab",
    # 原文：跨波次資料處理
    tagline = "\u8de8\u6ce2\u6b21\u8cc7\u6599\u8655\u7406",
    version = meta$version, date = meta$date, package = "kitJoin", validation = TRUE,
    if (kit_is_cloud()) kit_cloud_banner(kit_cloud_banner_text()),
    # 分頁列：三組、不編號（kit_navgroups()）；下面是真的 Shiny 分頁，只是把它自己的分頁列藏起來，
    # 所以 input$tabs 與 updateTabsetPanel() 照常可以用
    kit_navgroups(KIT_TAB_GROUPS, "tabs", selected = "upload"),
    shiny::tabsetPanel(
      id = "tabs",
      type = "hidden",
      # 原文：檔案上傳
      shiny::tabPanel("\u6a94\u6848\u4e0a\u50b3", value = "upload", mod_upload_ui("upload")),
      # 原文：遺漏值處理
      shiny::tabPanel("\u907a\u6f0f\u503c\u8655\u7406", value = "missing", mod_missing_ui("missing")),
      # 原文：資料篩選
      shiny::tabPanel("\u8cc7\u6599\u7be9\u9078", value = "filter", mod_filter_ui("filter")),
      # 原文：橫向資料串接
      shiny::tabPanel("\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5", value = "join", mod_join_ui("join")),
      # 原文：直向波次疊加
      shiny::tabPanel("\u76f4\u5411\u6ce2\u6b21\u758a\u52a0", value = "stack", mod_stack_ui("stack")),
      # 原文：流失樣本
      shiny::tabPanel("\u6d41\u5931\u6a23\u672c", value = "attrition", mod_attrition_ui("attrition")),
      # 原文：kits 作答檔
      shiny::tabPanel("kits \u4f5c\u7b54\u6a94", value = "kitsdata", mod_kitsdata_ui("kitsdata")),
      # 原文：摘要與次數表
      shiny::tabPanel("\u6458\u8981\u8207\u6b21\u6578\u8868", value = "summary", mod_summary_ui("summary")),
      # 原文：長/寬格式轉換
      shiny::tabPanel("\u9577/\u5bec\u683c\u5f0f\u8f49\u63db", value = "reshape", mod_reshape_ui("reshape")),
      # 原文：檔案格式轉換
      shiny::tabPanel("\u6a94\u6848\u683c\u5f0f\u8f49\u63db", value = "convert", mod_convert_ui("convert"))
    ),
    # 流程紀錄：所有分頁下面，有步驟執行過才出現
    pipeline_log_ui("log"),
    if (kit_is_cloud()) kitjoin_cloud_footer()
  )
}

#' 伺服器邏輯：各分頁模組之間只透過 files / working / prepared 三組 reactive 傳資料
#'
#' 每個模組回傳自己的狀態（state）：步驟分頁依它打 ✓、變灰（kitjoin_tab_states()）。
#' @noRd
kit_server <- function(input, output, session) {
  goto <- function(tab) {
    shiny::updateTabsetPanel(session, "tabs", selected = tab)
  }
  # 目前的分頁：還沒打開的分頁不用在上傳時就先算（kit_tab_visible()）
  session$userData$kit_active_tab <- shiny::reactive(input$tabs)
  files <- mod_upload_server("upload", goto)
  # 已上傳幾個檔案：下載區沒有結果時，沒有檔案要說「還沒有檔案」（kit_download_server()）
  session$userData$kit_n_files <- shiny::reactive(length(files$keys()))
  # 上傳的檔案裡真的出現的遺漏值代碼：各頁提醒用它，不用 7777、9999 這種固定的例子（kit_found_codes()）
  session$userData$kit_found_codes <- shiny::reactive({
    dfs <- files$data()
    if (length(dfs) == 0) return(list(text = "", numbers = ""))
    hits <- upload_code_hits(files)
    list(
      text = na_codes_found_text(dfs, hits = hits),
      numbers = na_codes_found_text(dfs, hits = hits, labels = FALSE)
    )
  })
  working <- mod_missing_server("missing", files, goto)
  # 篩選與摘要：介面和 working 一樣，後面的分頁拿它（勾選時是篩選後的資料）
  prepared <- mod_filter_server("filter", files, working, goto)
  join <- mod_join_server("join", files, prepared, goto)
  stack <- mod_stack_server("stack", files, prepared, goto)
  attrition <- mod_attrition_server("attrition", files, prepared, goto)
  # ⑥ 也用 ② 的代碼清單找疑似遺漏值代碼（只提醒、不改資料；不必先按 ② 的執行）
  kitsdata <- mod_kitsdata_server(
    "kitsdata", files, prepared, goto,
    # 打字時不要每個字都重算（約 1 秒）：停 0.8 秒再更新
    na_codes = shiny::debounce(shiny::reactive(
      parse_na_codes(input[["missing-codes"]] %||% kit_na_codes_default())$codes
    ), 800),
    stack = stack
  )
  summary_tab <- mod_summary_server("summary", files, prepared, goto)
  reshape <- mod_reshape_server("reshape", files, prepared, goto)
  # ⑧ 和其他分頁無關：不收 files / working
  convert <- mod_convert_server("convert")

  pipeline_log_server("log", files, list(
    # 原文：遺漏值處理 | 篩選與摘要
    "\u907a\u6f0f\u503c\u8655\u7406" = working, "\u7be9\u9078\u8207\u6458\u8981" = prepared,
    # 原文：橫向資料串接 | 直向波次疊加
    "\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5" = join, "\u76f4\u5411\u6ce2\u6b21\u758a\u52a0" = stack,
    # 原文：流失樣本 | kits 作答檔 | 長/寬格式轉換
    "\u6d41\u5931\u6a23\u672c" = attrition, "kits \u4f5c\u7b54\u6a94" = kitsdata, "\u9577/\u5bec\u683c\u5f0f\u8f49\u63db" = reshape
  ))

  # 各頁的狀態：下載區沒有結果時，上次執行停下來了要說「停下來了」（kit_download_server()）
  session$userData$kit_tab_state_fns <- list(
    missing = working$state, filter = prepared$state, join = join$state,
    stack = stack$state, attrition = attrition$state, kitsdata = kitsdata$state,
    summary = summary_tab$state, reshape = reshape$state, convert = convert$state
  )

  tab_states <- shiny::reactive(kitjoin_tab_states(
    n_files = length(files$keys()),
    states = list(
      upload = files$state(), missing = working$state(), filter = prepared$state(),
      join = join$state(),
      stack = stack$state(), attrition = attrition$state(), kitsdata = kitsdata$state(),
      summary = summary_tab$state(), reshape = reshape$state(), convert = convert$state()
    )
  ))
  kit_watch_tab_states(session, tab_states)
}
