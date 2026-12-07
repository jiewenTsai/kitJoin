# 檔案上傳：加入、排序、命名波次、預覽

#' @noRd
mod_upload_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    kit_tab_guide(
      # 原文：加入各波次的資料檔，替每個檔案取一個波次名稱，並確認資料讀得正確。
      goal = "\u52a0\u5165\u5404\u6ce2\u6b21\u7684\u8cc7\u6599\u6a94\uff0c\u66ff\u6bcf\u500b\u6a94\u6848\u53d6\u4e00\u500b\u6ce2\u6b21\u540d\u7a31\uff0c\u4e26\u78ba\u8a8d\u8cc7\u6599\u8b80\u5f97\u6b63\u78ba\u3002",
      steps = kit_steps(
        # 原文：按「選擇檔案…」加入各波次的 CSV 或 SAV 檔（可一次選多個，之後也可以再加）
        "\u6309\u300c\u9078\u64c7\u6a94\u6848\u2026\u300d\u52a0\u5165\u5404\u6ce2\u6b21\u7684 CSV \u6216 SAV \u6a94\uff08\u53ef\u4e00\u6b21\u9078\u591a\u500b\uff0c\u4e4b\u5f8c\u4e5f\u53ef\u4ee5\u518d\u52a0\uff09",
        # 原文：在清單中替每個檔案填波次名稱，例如 t1、t2、t3
        "\u5728\u6e05\u55ae\u4e2d\u66ff\u6bcf\u500b\u6a94\u6848\u586b\u6ce2\u6b21\u540d\u7a31\uff0c\u4f8b\u5982 t1\u3001t2\u3001t3",
        # 原文：用 ↑ ↓ 調整順序（第一個檔案是橫向資料串接與流失樣本的基準）
        "\u7528 \u2191 \u2193 \u8abf\u6574\u9806\u5e8f\uff08\u7b2c\u4e00\u500b\u6a94\u6848\u662f\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5\u8207\u6d41\u5931\u6a23\u672c\u7684\u57fa\u6e96\uff09",
        # 原文：在下方預覽確認中文、數字顯示正常
        "\u5728\u4e0b\u65b9\u9810\u89bd\u78ba\u8a8d\u4e2d\u6587\u3001\u6578\u5b57\u986f\u793a\u6b63\u5e38"
      ),
      output = paste0(
        # 原文：檔案只是載入，還沒有合併。1 個檔案可以用遺漏值處理、kits 作答檔、長/寬格式轉換；
        "\u6a94\u6848\u53ea\u662f\u8f09\u5165\uff0c\u9084\u6c92\u6709\u5408\u4f75\u30021 \u500b\u6a94\u6848\u53ef\u4ee5\u7528\u907a\u6f0f\u503c\u8655\u7406\u3001kits \u4f5c\u7b54\u6a94\u3001\u9577/\u5bec\u683c\u5f0f\u8f49\u63db\uff1b",
        # 原文：橫向資料串接、直向波次疊加、流失樣本需要 2 個以上。
        "\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5\u3001\u76f4\u5411\u6ce2\u6b21\u758a\u52a0\u3001\u6d41\u5931\u6a23\u672c\u9700\u8981 2 \u500b\u4ee5\u4e0a\u3002"
      ),
      technical = paste0(
        # 原文：CSV 會依序嘗試 UTF-8 與 BIG5（CP950）編碼；都不符合時以 Latin1 讀入並提醒可能是亂碼。
        "CSV \u6703\u4f9d\u5e8f\u5617\u8a66 UTF-8 \u8207 BIG5\uff08CP950\uff09\u7de8\u78bc\uff1b\u90fd\u4e0d\u7b26\u5408\u6642\u4ee5 Latin1 \u8b80\u5165\u4e26\u63d0\u9192\u53ef\u80fd\u662f\u4e82\u78bc\u3002",
        # 原文：直欄型別以整個檔案判斷，SAV 檔保留變項標籤與數值標籤。
        "\u76f4\u6b04\u578b\u5225\u4ee5\u6574\u500b\u6a94\u6848\u5224\u65b7\uff0cSAV \u6a94\u4fdd\u7559\u8b8a\u9805\u6a19\u7c64\u8207\u6578\u503c\u6a19\u7c64\u3002"
      )
    ),
    # 這一頁的主要動作是「選擇檔案…」：用 kit-file-primary 畫成主要按鈕
    shiny::tags$div(
      class = "kit-file-primary",
      shiny::fileInput(
        ns("files"),
        # 原文：加入檔案（可一次選多個）
        "\u52a0\u5165\u6a94\u6848\uff08\u53ef\u4e00\u6b21\u9078\u591a\u500b\uff09",
        multiple = TRUE,
        accept = c(".csv", ".sav", ".zsav", ".xlsx", ".xls", ".dta"),
        # 原文：選擇檔案…
        buttonLabel = "\u9078\u64c7\u6a94\u6848\u2026",
        # 原文：尚未選擇檔案
        placeholder = "\u5c1a\u672a\u9078\u64c7\u6a94\u6848",
        width = "34rem"
      )
    ),
    shiny::tags$small(
      class = "kit-hint",
      sprintf(
        # 原文：支援 CSV、Excel（.xlsx，讀第 1 個工作表）、SPSS（.sav）與 Stata（.dta）。單檔上限 %d MB。
        "\u652f\u63f4 CSV\u3001Excel\uff08.xlsx\uff0c\u8b80\u7b2c 1 \u500b\u5de5\u4f5c\u8868\uff09\u3001SPSS\uff08.sav\uff09\u8207 Stata\uff08.dta\uff09\u3002\u55ae\u6a94\u4e0a\u9650 %d MB\u3002",
        kit_max_upload_mb()
      )
    ),
    kit_advanced(
      # 原文：進階設定：SPSS 檔的中文編碼
      title = "\u9032\u968e\u8a2d\u5b9a\uff1aSPSS \u6a94\u7684\u4e2d\u6587\u7de8\u78bc",
      shiny::radioButtons(
        ns("sav_encoding"), NULL,
        choices = c(
          # 原文：自動判斷（建議）：依檔案標示；中文變成亂碼時改用 BIG5 重讀
          "\u81ea\u52d5\u5224\u65b7\uff08\u5efa\u8b70\uff09\uff1a\u4f9d\u6a94\u6848\u6a19\u793a\uff1b\u4e2d\u6587\u8b8a\u6210\u4e82\u78bc\u6642\u6539\u7528 BIG5 \u91cd\u8b80" = "auto",
          # 原文：只依檔案標示
          "\u53ea\u4f9d\u6a94\u6848\u6a19\u793a" = "file",
          # 原文：一律用 BIG5（CP950）：舊版 SPSS 在繁體中文 Windows 存的檔
          "\u4e00\u5f8b\u7528 BIG5\uff08CP950\uff09\uff1a\u820a\u7248 SPSS \u5728\u7e41\u9ad4\u4e2d\u6587 Windows \u5b58\u7684\u6a94" = "CP950"
        ),
        selected = "auto", width = "100%"
      ),
      shiny::tags$small(
        class = "kit-hint",
        # 原文：只影響 SAV 檔。改了以後，請把檔案移除再重新加入才會套用。
        "\u53ea\u5f71\u97ff SAV \u6a94\u3002\u6539\u4e86\u4ee5\u5f8c\uff0c\u8acb\u628a\u6a94\u6848\u79fb\u9664\u518d\u91cd\u65b0\u52a0\u5165\u624d\u6703\u5957\u7528\u3002"
      ),
      shiny::checkboxInput(
        ns("user_na"),
        # 原文：保留 SPSS／Stata 的使用者自訂遺漏值（例如 99 = 拒答）：讀進來時不先變成空白
        "\u4fdd\u7559 SPSS\uff0fStata \u7684\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c\uff08\u4f8b\u5982 99 = \u62d2\u7b54\uff09\uff1a\u8b80\u9032\u4f86\u6642\u4e0d\u5148\u8b8a\u6210\u7a7a\u767d",
        value = FALSE, width = "100%"
      ),
      shiny::tags$small(
        class = "kit-hint",
        # 原文：勾了以後原來的代碼和遺漏值設定都留著：到「遺漏值處理」再決定要不要轉成空白；
        "\u52fe\u4e86\u4ee5\u5f8c\u539f\u4f86\u7684\u4ee3\u78bc\u548c\u907a\u6f0f\u503c\u8a2d\u5b9a\u90fd\u7559\u8457\uff1a\u5230\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u518d\u6c7a\u5b9a\u8981\u4e0d\u8981\u8f49\u6210\u7a7a\u767d\uff1b",
        # 原文：直接下載 SAV 時，SPSS 裡也還是使用者自訂遺漏值。改了以後，請把檔案移除再重新加入。
        "\u76f4\u63a5\u4e0b\u8f09 SAV \u6642\uff0cSPSS \u88e1\u4e5f\u9084\u662f\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c\u3002\u6539\u4e86\u4ee5\u5f8c\uff0c\u8acb\u628a\u6a94\u6848\u79fb\u9664\u518d\u91cd\u65b0\u52a0\u5165\u3002"
      )
    ),
    shiny::uiOutput(ns("status")),
    shiny::uiOutput(ns("file_list")),
    kit_details_row(
      # 原文：預覽檔案內容（確認中文、數字顯示正常）
      kit_detail("\u9810\u89bd\u6a94\u6848\u5167\u5bb9\uff08\u78ba\u8a8d\u4e2d\u6587\u3001\u6578\u5b57\u986f\u793a\u6b63\u5e38\uff09", shiny::uiOutput(ns("preview"))),
      kit_code_panel(ns("code"))
    ),
    shiny::uiOutput(ns("next_step"))
  )
}

#' @param goto function(tab) 切換分頁
#' @return list of reactives：keys、names、labels、labels_auto、data、encodings
#' @noRd
mod_upload_server <- function(id, goto) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # 依使用者排序的檔案：每個元素 list(key, name, data, encoding, n_problems)
    records <- shiny::reactiveVal(list())
    # 波次名稱另外存，打字時才不會讓檔案清單重畫
    labels <- shiny::reactiveValues()
    # 波次名稱是不是照上傳順序自動取的（TRUE）；照檔名取的、使用者改過的是 FALSE
    auto <- shiny::reactiveValues()
    # 波次名稱是使用者自己打的（TRUE）：「照檔名排順序」一律不改，可能是特意的
    typed_name <- shiny::reactiveValues()
    n_added <- 0L
    # 最近一次加入時讀不了的檔案（狀態框列出來；下次加入時清掉）
    failed <- shiny::reactiveVal(character(0))

    keys <- shiny::reactive(purrr::map_chr(records(), "key"))
    current_labels <- shiny::reactive({
      purrr::map_chr(keys(), function(k) labels[[k]] %||% "")
    })
    # 給其他分頁的波次名稱：在名稱框打字時等停下來 0.4 秒才更新（每打一個字，串接、疊加、
    # 「用 R 怎麼做」等都會重算）；加入、移除、排序、照檔名改名時馬上更新
    typed <- shiny::reactiveVal(0L)
    renamed <- shiny::reactiveVal(0L)
    typed_slow <- shiny::debounce(shiny::reactive(typed()), KIT_LABEL_DEBOUNCE_MS)
    shared_labels <- shiny::reactive({
      typed_slow()
      renamed()
      keys()
      shiny::isolate(current_labels())
    })

    next_label <- function(taken, k = length(records()) + 1L) {
      while (paste0("t", k) %in% taken) k <- k + 1L
      paste0("t", k)
    }
    # 重複加入的檔案：原來的名稱加 _2（t1_2），不佔別的檔案的編號
    copy_label <- function(base, taken) {
      k <- 2L
      while (paste0(base, "_", k) %in% taken) k <- k + 1L
      paste0(base, "_", k)
    }

    move <- function(key, step) {
      recs <- records()
      pos <- match(key, purrr::map_chr(recs, "key"))
      to <- pos + step
      if (is.na(pos) || to < 1 || to > length(recs)) return()
      recs[c(pos, to)] <- recs[c(to, pos)]
      records(recs)
    }

    watch_row <- function(key) {
      # 一定要先 force：observer 晚一點才求值，否則同一批上傳的列
      # 都會讀到 for 迴圈最後的 key（只有最後一個檔案能改名、排序、移除）
      force(key)
      shiny::observeEvent(input[[paste0("label_", key)]], {
        value <- trimws(input[[paste0("label_", key)]])
        if (!identical(shiny::isolate(labels[[key]]), value)) {
          labels[[key]] <- value
          auto[[key]] <- FALSE
          typed_name[[key]] <- TRUE
          typed(shiny::isolate(typed()) + 1L)
        }
      }, ignoreInit = TRUE)
      shiny::observeEvent(input[[paste0("up_", key)]], move(key, -1L))
      shiny::observeEvent(input[[paste0("down_", key)]], move(key, 1L))
      shiny::observeEvent(input[[paste0("remove_", key)]], {
        recs <- purrr::discard(records(), function(r) r$key == key)
        # 移除了原來的那一個：複本的名稱（t1_2）改回 t1
        now <- purrr::map_chr(recs, function(r) labels[[r$key]] %||% "")
        for (i in seq_along(recs)) {
          base <- sub("_[0-9]+$", "", now[i])
          if (grepl("^[tT][0-9]+_[0-9]+$", now[i]) && !base %in% now) {
            labels[[recs[[i]]$key]] <- base
            renamed(shiny::isolate(renamed()) + 1L)
            now[i] <- base
            shiny::updateTextInput(session, paste0("label_", recs[[i]]$key), value = base)
          }
        }
        records(recs)
      })
    }

    # 上傳：逐檔讀取，讀不了的檔案只顯示錯誤，不影響其他檔案
    shiny::observeEvent(input$files, {
      uploads <- input$files
      recs <- records()
      bad <- character(0)
      n_up <- nrow(uploads)
      # 大檔案一次加好幾個要等一陣子：進度條顯示讀到第幾個檔
      # 原文：讀取檔案中…
      shiny::withProgress(message = "\u8b80\u53d6\u6a94\u6848\u4e2d\u2026", value = 0, {
      for (i in seq_len(n_up)) {
        name <- uploads$name[i]
        shiny::setProgress(
          value = (i - 1) / n_up,
          # 原文：第  |  /  |  個：
          detail = paste0("\u7b2c ", i, " / ", n_up, " \u500b\uff1a", name)
        )
        read <- tryCatch({
          out <- read_data_file(
            uploads$datapath[i], name,
            sav_encoding = input$sav_encoding %||% "auto",
            user_na = isTRUE(input$user_na)
          )
          check_not_empty(out$data, name)
          out
        }, error = function(e) e)
        if (inherits(read, "error")) {
          msg <- conditionMessage(read)
          if (!inherits(read, "kit_user_error")) {
            # 原文：無法讀取  | ：
            msg <- paste0("\u7121\u6cd5\u8b80\u53d6 ", name, "\uff1a", msg)
          }
          shiny::showNotification(
            msg,
            type = "error",
            duration = KIT_NOTIFY_ERROR_SECONDS
          )
          bad <- c(bad, msg)
          next
        }
        # 同一個檔案加兩次通常是不小心：照樣加入，但提醒。重複只看內容：
        # 檔名相同、內容不同（w1/emo.sav 和 w2/emo.sav）是不同的波次，只提醒改檔名
        same <- purrr::detect(recs, function(r) identical(r$data, read$data))
        if (is.null(same) && any(purrr::map_chr(recs, "name") == name)) {
          shiny::showNotification(
            # 原文：：檔名相同但內容不同，已當成不同波次；建議改檔名以免搞混。
            paste0(name, "\uff1a\u6a94\u540d\u76f8\u540c\u4f46\u5167\u5bb9\u4e0d\u540c\uff0c\u5df2\u7576\u6210\u4e0d\u540c\u6ce2\u6b21\uff1b\u5efa\u8b70\u6539\u6a94\u540d\u4ee5\u514d\u641e\u6df7\u3002"),
            type = "message",
            duration = KIT_NOTIFY_ERROR_SECONDS
          )
        }
        if (!is.null(same)) {
          shiny::showNotification(
            paste0(
              # 原文： 已經加入過了（檔名、內容都相同） |  的內容和已加入的  |  完全相同
              name, if (same$name == name) " \u5df2\u7d93\u52a0\u5165\u904e\u4e86\uff08\u6a94\u540d\u3001\u5167\u5bb9\u90fd\u76f8\u540c\uff09" else paste0(" \u7684\u5167\u5bb9\u548c\u5df2\u52a0\u5165\u7684 ", same$name, " \u5b8c\u5168\u76f8\u540c"),
              # 原文：。如果是不小心重複加入，請在清單中按「移除」。
              "\u3002\u5982\u679c\u662f\u4e0d\u5c0f\u5fc3\u91cd\u8907\u52a0\u5165\uff0c\u8acb\u5728\u6e05\u55ae\u4e2d\u6309\u300c\u79fb\u9664\u300d\u3002"
            ),
            type = "warning",
            duration = KIT_NOTIFY_ERROR_SECONDS
          )
        }
        if (length(read$sheets) > 1) {
          shiny::showNotification(
            # 原文： 有  |  個工作表，只讀了第 1 個（
            paste0(name, " \u6709 ", length(read$sheets), " \u500b\u5de5\u4f5c\u8868\uff0c\u53ea\u8b80\u4e86\u7b2c 1 \u500b\uff08", read$sheets[1],
                   # 原文：）。要用其他工作表，請在 Excel 把它移到最前面再加入。
                   "\uff09\u3002\u8981\u7528\u5176\u4ed6\u5de5\u4f5c\u8868\uff0c\u8acb\u5728 Excel \u628a\u5b83\u79fb\u5230\u6700\u524d\u9762\u518d\u52a0\u5165\u3002"),
            type = "warning", duration = KIT_NOTIFY_ERROR_SECONDS
          )
        }
        n_added <<- n_added + 1L
        key <- paste0("f", n_added)
        taken <- purrr::map_chr(recs, function(r) {
          shiny::isolate(labels[[r$key]]) %||% ""
        })
        # 檔名有波次編號（emo_w3.sav）時照檔名取名（t3），不照上傳的順序。
        # 同一個檔案（內容完全相同）又加一次：名稱是原來的加 _2（t1_2），不佔別的檔案的編號（emo_w2 還是 t2）；
        # 檔名相同、內容不同的檔案是另一波，照一般的規則取名。
        # 沒有編號的檔案也不先拿走這一批後面的檔案檔名裡的編號
        num <- wave_number_from_name(name)
        later <- wave_number_from_name(uploads$name[-seq_len(i)])
        reserved <- paste0("t", later[!is.na(later)])
        same_label <- if (!is.null(same)) shiny::isolate(labels[[same$key]]) %||% "" else ""
        from_name <- !is.na(num) && !paste0("t", num) %in% taken
        auto[[key]] <- !from_name
        labels[[key]] <- if (from_name) {
          paste0("t", num)
        } else if (nzchar(same_label)) {
          copy_label(same_label, taken)
        } else {
          next_label(c(taken, reserved), length(recs) + 1L)
        }
        # 預設遺漏值代碼的格數：上傳頁、② 都要用，讀檔時算一次（count_code_cells(hits =)）
        read$code_hits <- code_hits_by_col(read$data)
        recs[[length(recs) + 1L]] <- c(list(key = key, name = name), read)
        watch_row(key)
      }
      shiny::setProgress(value = 1)
      })
      failed(bad)
      records(recs)
    })

    output$file_list <- shiny::renderUI({
      recs <- records()
      if (length(recs) == 0) return(NULL)
      n <- length(recs)
      rows <- purrr::imap(recs, function(r, pos) {
        # 每一列固定兩格（上移、下移）：用不到的那一格放看不見的佔位，按鈕才不會左右跳
        btn <- function(prefix, label, show) {
          if (show) return(kit_button(ns(paste0(prefix, r$key)), label))
          shiny::tags$button(
            type = "button", class = paste("btn invisible", kit_btn_class("secondary")),
            disabled = NA, tabindex = "-1", `aria-hidden` = "true", label
          )
        }
        shiny::tags$tr(
          # 原文：順序
          shiny::tags$td(`data-label` = "\u9806\u5e8f", pos),
          shiny::tags$td(
            # 原文：檔案
            `data-label` = "\u6a94\u6848",
            # 檔名太長時在格子裡換行（表格預設不換行）：800px 寬時「下移」「移除」才不會被擠到看不見的地方
            style = "white-space: normal; overflow-wrap: anywhere; min-width: 8rem;",
            shiny::tags$strong(r$name), shiny::tags$br(),
            shiny::tags$small(
              class = "text-muted",
              kit_dims(nrow(r$data), ncol(r$data))
            ),
            file_read_notes(r)
          ),
          shiny::tags$td(
            # 原文：波次名稱
            `data-label` = "\u6ce2\u6b21\u540d\u7a31",
            shiny::textInput(
              ns(paste0("label_", r$key)), NULL,
              value = shiny::isolate(labels[[r$key]]), width = "8rem"
            )
          ),
          shiny::tags$td(
            # 原文：調整順序
            class = "kit-row-buttons", `data-label` = "\u8abf\u6574\u9806\u5e8f",
            # 原文：↑ 上移
            btn("up_", "\u2191 \u4e0a\u79fb", pos > 1),
            # 原文：↓ 下移
            btn("down_", "\u2193 \u4e0b\u79fb", pos < n)
          ),
          shiny::tags$td(
            # 原文：移除
            kit_button(ns(paste0("remove_", r$key)), "\u79fb\u9664", "danger")
          )
        )
      })
      shiny::tagList(
        # 原文：已加入的檔案
        shiny::h4("\u5df2\u52a0\u5165\u7684\u6a94\u6848"),
        shiny::tags$div(
          class = "kit-table-scroll",
          shiny::tags$table(
            class = "table table-sm align-middle kit-file-table",
            shiny::tags$thead(shiny::tags$tr(
              # 原文：順序 | 檔案
              shiny::tags$th("\u9806\u5e8f"), shiny::tags$th("\u6a94\u6848"),
              # 原文：波次名稱 | 調整順序
              shiny::tags$th("\u6ce2\u6b21\u540d\u7a31"), shiny::tags$th("\u8abf\u6574\u9806\u5e8f"), shiny::tags$th("")
            )),
            shiny::tags$tbody(rows)
          )
        ),
        shiny::tags$small(
          class = "kit-hint",
          # 原文：波次名稱：橫向資料串接時加在直欄名稱後面（score → score_t1）；
          "\u6ce2\u6b21\u540d\u7a31\uff1a\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5\u6642\u52a0\u5728\u76f4\u6b04\u540d\u7a31\u5f8c\u9762\uff08score \u2192 score_t1\uff09\uff1b",
          # 原文：直向波次疊加時填進 wave 直欄。每個檔案要不同。
          "\u76f4\u5411\u6ce2\u6b21\u758a\u52a0\u6642\u586b\u9032 wave \u76f4\u6b04\u3002\u6bcf\u500b\u6a94\u6848\u8981\u4e0d\u540c\u3002"
        )
      )
    })

    # 檔名的波次編號和順序、波次名稱對不上（例如依序加入 w3、w2、w1）：一鍵照檔名排好
    order_warns <- shiny::reactive({
      wave_order_problems(purrr::map_chr(records(), "name"), current_labels(),
                          purrr::map_lgl(keys(), function(k) isTRUE(typed_name[[k]])))
    })
    sort_button <- function() {
      # 原文：照檔名排順序
      kit_button(ns("sort_by_name"), "\u7167\u6a94\u540d\u6392\u9806\u5e8f", class = "btn-sm")
    }
    shiny::observeEvent(input$sort_by_name, {
      recs <- records()
      if (length(recs) == 0) {
        # 原文：還沒有檔案：先按「選擇檔案…」加入檔案。
        shiny::showNotification("\u9084\u6c92\u6709\u6a94\u6848\uff1a\u5148\u6309\u300c\u9078\u64c7\u6a94\u6848\u2026\u300d\u52a0\u5165\u6a94\u6848\u3002", type = "warning")
        return()
      }
      if (length(recs) < 2) return()
      rec_names <- purrr::map_chr(recs, "name")
      # 編號一樣的檔（emo_followup_1、emo_followup_2 都是 3）再看檔名結尾的數字
      recs <- recs[order(wave_number_from_name(rec_names), wave_sub_number_from_name(rec_names), na.last = TRUE)]
      nums <- wave_number_from_name(purrr::map_chr(recs, "name"))
      ks <- purrr::map_chr(recs, "key")
      now <- purrr::map_chr(ks, function(k) labels[[k]] %||% "")
      # 「t + 數字」的名稱照檔名的編號改；使用者自己打的名稱不改；改了會重複時就不改名稱，只排順序
      # 好幾個檔名是同一個編號（emo_followup_1、emo_followup_2 都是 3）：照排好的順序往後編
      # （pre t1、post t2、followup_1 t3、followup_2 t4）
      typed_now <- purrr::map_lgl(ks, function(k) isTRUE(typed_name[[k]]))
      fix <- !is.na(nums) & grepl("^[tT][0-9]+$", now) & !typed_now
      target <- sorted_wave_targets(nums)
      new <- now
      new[fix] <- paste0("t", target[fix])
      if (!anyDuplicated(new[nzchar(new)])) {
        for (i in which(new != now)) {
          labels[[ks[i]]] <- new[i]
          renamed(shiny::isolate(renamed()) + 1L)
          shiny::updateTextInput(session, paste0("label_", ks[i]), value = new[i])
        }
        # 照檔名的編號改好的名稱：不是照上傳順序取的
        for (i in which(fix)) auto[[ks[i]]] <- FALSE
      }
      if (identical(purrr::map_chr(recs, "key"), purrr::map_chr(records(), "key")) && identical(new, now)) {
        # 原文：已經照檔名排好了，順序沒有改。
        shiny::showNotification("\u5df2\u7d93\u7167\u6a94\u540d\u6392\u597d\u4e86\uff0c\u9806\u5e8f\u6c92\u6709\u6539\u3002", type = "message")
      }
      records(recs)
    })

    # 狀態框：加入了幾個檔案；讀不了的檔案、亂碼、格式異常要注意；波次名稱有問題時停下來
    status <- shiny::reactive({
      recs <- records()
      bad <- failed()
      if (length(recs) == 0) {
        if (length(bad) == 0) return(kit_status())
        # 原文：沒有加入任何檔案：檔案讀不了。
        return(kit_status("error", "\u6c92\u6709\u52a0\u5165\u4efb\u4f55\u6a94\u6848\uff1a\u6a94\u6848\u8b80\u4e0d\u4e86\u3002", warnings = bad))
      }
      # 同一個檔案加了兩次：先問要不要移除一個；不放「照檔名排順序」（排了也沒用）
      dups <- duplicate_file_problems(recs)
      if (length(dups) > 0) {
        return(kit_status(
          "warning", shiny::tags$strong(class = "kit-order-alert", dups[1]),
          warnings = c(dups[-1], bad)
        ))
      }
      # 檔名相同、內容不同：當成不同波次，只提醒改檔名（不擋）
      same_name <- same_name_notes(recs)
      order_problem <- order_warns()
      # 按鈕只在按了有用時出現（順序不對，或自動取的名稱和檔名對不上）
      action <- if (isTRUE(attr(order_problem, "sort"))) sort_button()
      problem <- check_wave_labels(current_labels(), purrr::map_chr(recs, "name"))
      if (!is.null(problem)) {
        # 這一頁就是「檔案上傳」：不說「請到「檔案上傳」」，說在下面的表格改
        # 原文：請到「檔案上傳」 | 請在下面的表格
        problem <- gsub("\u8acb\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d", "\u8acb\u5728\u4e0b\u9762\u7684\u8868\u683c", problem, fixed = TRUE)
        # 原文：波次名稱要修改，改好以後才能串接或疊加。
        return(kit_status("error", "\u6ce2\u6b21\u540d\u7a31\u8981\u4fee\u6539\uff0c\u6539\u597d\u4ee5\u5f8c\u624d\u80fd\u4e32\u63a5\u6216\u758a\u52a0\u3002", warnings = c(problem, order_problem), action = action))
      }
      n_rows <- sum(purrr::map_int(recs, function(r) nrow(r$data)))
      warns <- c(
        bad,
        purrr::map_chr(purrr::keep(recs, function(r) identical(r$encoding, "Latin1")), function(r) {
          # 原文：：中文可能是亂碼，請用 Excel 另存為「CSV UTF-8」後重新加入。
          paste0(r$name, "\uff1a\u4e2d\u6587\u53ef\u80fd\u662f\u4e82\u78bc\uff0c\u8acb\u7528 Excel \u53e6\u5b58\u70ba\u300cCSV UTF-8\u300d\u5f8c\u91cd\u65b0\u52a0\u5165\u3002")
        }),
        purrr::map_chr(purrr::keep(recs, function(r) r$n_problems > 0), function(r) {
          # 原文：：有  |  處資料格式異常（例如直欄數不對）。
          paste0(r$name, "\uff1a\u6709 ", kit_num(r$n_problems), " \u8655\u8cc7\u6599\u683c\u5f0f\u7570\u5e38\uff08\u4f8b\u5982\u76f4\u6b04\u6578\u4e0d\u5c0d\uff09\u3002")
        })
      )
      # 原文：已加入  |  個檔案，共  |  橫列（各檔相加，不是人數）。
      msg <- paste0("\u5df2\u52a0\u5165 ", length(recs), " \u500b\u6a94\u6848\uff0c\u5171 ", kit_num(n_rows), " \u6a6b\u5217\uff08\u5404\u6a94\u76f8\u52a0\uff0c\u4e0d\u662f\u4eba\u6578\uff09\u3002")
      if (length(order_problem) > 0) {
        # 趕時間的人只看第一行：先用粗體說順序或名稱可能錯了，再說加入了幾個檔案
        head <- if (is.unsorted(stats::na.omit(wave_number_from_name(purrr::map_chr(recs, "name"))))) {
          # 原文：順序可能錯了，請看下面再往下做。
          "\u9806\u5e8f\u53ef\u80fd\u932f\u4e86\uff0c\u8acb\u770b\u4e0b\u9762\u518d\u5f80\u4e0b\u505a\u3002"
        } else {
          # 原文：波次名稱可能填錯了，請看下面再往下做。
          "\u6ce2\u6b21\u540d\u7a31\u53ef\u80fd\u586b\u932f\u4e86\uff0c\u8acb\u770b\u4e0b\u9762\u518d\u5f80\u4e0b\u505a\u3002"
        }
        return(kit_status(
          "warning", shiny::tagList(shiny::tags$strong(class = "kit-order-alert", head), " ", msg),
          warnings = c(order_problem, warns), notes = same_name, action = action
        ))
      }
      kit_done_status(msg, warnings = warns, notes = same_name)
    })
    output$status <- shiny::renderUI(kit_status_ui(status()))

    # 最下面的「下一步」：資料裡有遺漏值代碼、還沒處理時建議先到 ②；2 個以上的檔案時
    # 「並排」（橫向資料串接）和「疊起來」（直向波次疊加）一樣列出來。其他的收在「其他用途」裡
    has_codes <- shiny::reactive({
      count_code_cells(
        purrr::map(records(), "data"),
        keywords = parse_na_keywords(kit_na_label_keywords_default()),
        hits = purrr::map(records(), "code_hits")
      ) > 0
    })
    # ② 已處理、後面的分頁用處理後的資料：② 比這一頁晚建立，放在 session$userData（mod_missing_server()）
    missing_done <- shiny::reactive({
      src <- session$userData$kit_missing_source
      is.function(src) && identical(src(), "na")
    })
    # ② 已處理、但沒有勾選「後面的分頁使用處理後的資料」：不要再說「建議先到」，說沒有勾選
    missing_unticked <- shiny::reactive({
      p <- session$userData$kit_missing_processed
      !missing_done() && is.function(p) && isTRUE(p())
    })
    need_missing <- shiny::reactive(has_codes() && !missing_done() && !missing_unticked())
    # 主要按鈕：要先處理遺漏值時到 ②；2 個以上的檔案時是「並排」「疊起來」兩個按鈕
    # 同一個檔案加了兩次（duplicate_file_problems()）：串接、疊加、流失樣本用它停下來
    duplicates <- shiny::reactive(duplicate_file_problems(records(), short = TRUE))
    next_target <- shiny::reactive({
      n <- length(records())
      if (n == 0 || length(duplicates()) > 0) NULL else if (need_missing()) "missing" else if (n >= 2) "combine"
    })
    output$next_step <- shiny::renderUI({
      n <- length(records())
      if (n == 0) return(NULL)
      # 重複的檔案還在：先移除，不放「下一步」的按鈕
      if (length(duplicates()) > 0) {
        return(kit_next_step(text = shiny::tagList(
          # 原文：先移除重複的檔案
          shiny::tags$strong("\u5148\u79fb\u9664\u91cd\u8907\u7684\u6a94\u6848"),
          # 原文：：在上面的清單按「移除」，留下一個就好，再往下做。
          "\uff1a\u5728\u4e0a\u9762\u7684\u6e05\u55ae\u6309\u300c\u79fb\u9664\u300d\uff0c\u7559\u4e0b\u4e00\u500b\u5c31\u597d\uff0c\u518d\u5f80\u4e0b\u505a\u3002"
        )))
      }
      link <- function(id, text) shiny::actionLink(ns(id), text)
      item <- list(
        missing = if (need_missing()) shiny::tags$li(
          # 原文：資料中有遺漏值代碼（ | ）→ 建議先到 
          "\u8cc7\u6599\u4e2d\u6709\u907a\u6f0f\u503c\u4ee3\u78bc\uff08", found_codes_text(), "\uff09\u2192 \u5efa\u8b70\u5148\u5230 ",
          # 原文：遺漏值處理 | ，不處理的話它們會被當成一般數字，算進平均數和下載的檔案
          link("goto_missing", "\u907a\u6f0f\u503c\u8655\u7406"), "\uff0c\u4e0d\u8655\u7406\u7684\u8a71\u5b83\u5011\u6703\u88ab\u7576\u6210\u4e00\u822c\u6578\u5b57\uff0c\u7b97\u9032\u5e73\u5747\u6578\u548c\u4e0b\u8f09\u7684\u6a94\u6848"
        ),
        missing_done = shiny::tags$li(
          # 原文：遺漏值代碼已在  | 遺漏值處理 |  處理好，後面的分頁會用處理後的資料
          "\u907a\u6f0f\u503c\u4ee3\u78bc\u5df2\u5728 ", link("goto_missing", "\u907a\u6f0f\u503c\u8655\u7406"), " \u8655\u7406\u597d\uff0c\u5f8c\u9762\u7684\u5206\u9801\u6703\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599"
        ),
        missing_unticked = shiny::tags$li(
          # 原文：「遺漏值處理」已處理，但沒有勾選「後面的分頁使用處理後的資料」，後面的分頁還是用原始資料 → 
          "\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u5df2\u8655\u7406\uff0c\u4f46\u6c92\u6709\u52fe\u9078\u300c\u5f8c\u9762\u7684\u5206\u9801\u4f7f\u7528\u8655\u7406\u5f8c\u7684\u8cc7\u6599\u300d\uff0c\u5f8c\u9762\u7684\u5206\u9801\u9084\u662f\u7528\u539f\u59cb\u8cc7\u6599 \u2192 ",
          # 原文：回「遺漏值處理」勾選 | （遺漏值不用重新執行；篩選過的話，篩選要再按一次執行）
          link("goto_missing", "\u56de\u300c\u907a\u6f0f\u503c\u8655\u7406\u300d\u52fe\u9078"), "\uff08\u907a\u6f0f\u503c\u4e0d\u7528\u91cd\u65b0\u57f7\u884c\uff1b\u7be9\u9078\u904e\u7684\u8a71\uff0c\u7be9\u9078\u8981\u518d\u6309\u4e00\u6b21\u57f7\u884c\uff09"
        ),
        missing_one = shiny::tags$li(
          # 原文：只改遺漏值代碼 → 到  | 遺漏值處理 | ，處理後直接下載
          "\u53ea\u6539\u907a\u6f0f\u503c\u4ee3\u78bc \u2192 \u5230 ", link("goto_missing", "\u907a\u6f0f\u503c\u8655\u7406"), "\uff0c\u8655\u7406\u5f8c\u76f4\u63a5\u4e0b\u8f09"
        ),
        # 原文：只要部分橫列或直欄、看各組平均數 → 到  | 篩選與摘要
        filter = shiny::tags$li("\u53ea\u8981\u90e8\u5206\u6a6b\u5217\u6216\u76f4\u6b04\u3001\u770b\u5404\u7d44\u5e73\u5747\u6578 \u2192 \u5230 ", link("goto_filter", "\u7be9\u9078\u8207\u6458\u8981")),
        # 原文：要標記誰在後期沒有繼續參加 → 到  | 流失樣本
        attrition = shiny::tags$li("\u8981\u6a19\u8a18\u8ab0\u5728\u5f8c\u671f\u6c92\u6709\u7e7c\u7e8c\u53c3\u52a0 \u2192 \u5230 ", link("goto_attrition", "\u6d41\u5931\u6a23\u672c")),
        # 原文：要做 kits 或 kitsUI 的作答檔 → 到  | kits 作答檔
        kitsdata = shiny::tags$li("\u8981\u505a kits \u6216 kitsUI \u7684\u4f5c\u7b54\u6a94 \u2192 \u5230 ", link("goto_kitsdata", "kits \u4f5c\u7b54\u6a94")),
        # 原文：要長轉寬或寬轉長 → 到  | 長/寬格式轉換
        reshape = shiny::tags$li("\u8981\u9577\u8f49\u5bec\u6216\u5bec\u8f49\u9577 \u2192 \u5230 ", link("goto_reshape", "\u9577/\u5bec\u683c\u5f0f\u8f49\u63db"))
      )
      missing_item <- if (need_missing()) {
        "missing"
      } else if (missing_unticked()) {
        "missing_unticked"
      } else if (missing_done()) {
        "missing_done"
      }
      main <- if (n == 1) {
        c(missing_item %||% "missing_one", "kitsdata")
      } else {
        missing_item
      }
      others <- if (n == 1) {
        c("reshape", "filter")
      } else {
        c("filter", "attrition", "kitsdata", "reshape")
      }
      uses <- shiny::tagList(
        # 原文：已加入 1 個檔案。可以用： | 接下來可以：
        shiny::tags$strong(if (n == 1) "\u5df2\u52a0\u5165 1 \u500b\u6a94\u6848\u3002\u53ef\u4ee5\u7528\uff1a" else "\u63a5\u4e0b\u4f86\u53ef\u4ee5\uff1a"),
        if (length(main) > 0) shiny::tags$ul(unname(item[main])),
        # 2 個以上的檔案：並排、疊起來兩條路一樣列出來（ui_helpers.R）
        if (n >= 2) kit_combine_choices(ns),
        shiny::tags$details(
          class = "kit-example",
          # 原文：其他用途
          shiny::tags$summary("\u5176\u4ed6\u7528\u9014"),
          shiny::tags$ul(unname(item[others]))
        ),
        # 原文：橫向資料串接、直向波次疊加與流失樣本需要至少 2 個波次的檔案。
        if (n == 1) "\u6a6b\u5411\u8cc7\u6599\u4e32\u63a5\u3001\u76f4\u5411\u6ce2\u6b21\u758a\u52a0\u8207\u6d41\u5931\u6a23\u672c\u9700\u8981\u81f3\u5c11 2 \u500b\u6ce2\u6b21\u7684\u6a94\u6848\u3002"
      )
      target <- next_target()
      kit_next_step(
        text = uses,
        button_id = if (identical(target, "missing")) ns("go_next"),
        # 原文：下一步：遺漏值處理
        label = "\u4e0b\u4e00\u6b65\uff1a\u907a\u6f0f\u503c\u8655\u7406",
        button = if (identical(target, "combine")) kit_combine_buttons(ns)
      )
    })
    # 資料裡找到的遺漏值代碼（「8888 不適用、9999 未填答」）；找不到時用 9999 當例子
    found_codes_text <- function() {
      found <- na_codes_found_text(
        purrr::map(records(), "data"),
        hits = purrr::map(records(), "code_hits")
      )
      # 原文：例如  | 例如 9999，或數值標籤寫著「遺漏值」的值
      if (nzchar(found)) paste0("\u4f8b\u5982 ", found) else "\u4f8b\u5982 9999\uff0c\u6216\u6578\u503c\u6a19\u7c64\u5beb\u8457\u300c\u907a\u6f0f\u503c\u300d\u7684\u503c"
    }
    shiny::observeEvent(input$go_next, {
      if (identical(next_target(), "missing")) goto("missing")
    })
    shiny::observeEvent(input$go_join, goto("join"))
    shiny::observeEvent(input$go_stack, goto("stack"))
    for (tab in c("missing", "filter", "join", "stack", "attrition", "kitsdata", "reshape")) {
      local({
        target <- tab
        shiny::observeEvent(input[[paste0("goto_", target)]], goto(target))
      })
    }

    output$preview <- shiny::renderUI({
      recs <- records()
      # 原文：還沒有加入檔案。
      if (length(recs) == 0) return(shiny::tags$p(class = "kit-hint", "\u9084\u6c92\u6709\u52a0\u5165\u6a94\u6848\u3002"))
      choices <- stats::setNames(
        purrr::map_chr(recs, "key"),
        purrr::map_chr(recs, "name")
      )
      selected <- shiny::isolate(input$preview_key)
      if (is.null(selected) || !selected %in% choices) selected <- choices[[1]]
      shiny::tagList(
        shiny::selectInput(
          ns("preview_key"),
          # 原文：要預覽的檔案
          "\u8981\u9810\u89bd\u7684\u6a94\u6848",
          choices = choices,
          selected = selected
        ),
        shiny::tags$p(class = "kit-hint", shiny::textOutput(ns("preview_meta"), inline = TRUE)),
        shiny::tags$div(
          class = "kit-table-scroll",
          shiny::tableOutput(ns("preview_table"))
        )
      )
    })

    preview_record <- shiny::reactive({
      recs <- records()
      shiny::req(length(recs) > 0, input$preview_key)
      rec <- purrr::detect(recs, function(r) r$key == input$preview_key)
      shiny::req(rec)
      rec
    })
    output$preview_meta <- shiny::renderText({
      df <- preview_record()$data
      kit_rows_note(nrow(df), ncol(df), KIT_PREVIEW_ROWS, KIT_PREVIEW_COLS)
    })
    output$preview_table <- shiny::renderTable(
      kit_preview_table(preview_record()$data),
      striped = TRUE, spacing = "s"
    )

    files <- list(
      keys = keys,
      names = shiny::reactive(purrr::map_chr(records(), "name")),
      labels = shared_labels,
      # 各檔的波次名稱是不是照上傳順序自動取的（t1、t2…）：TRUE 時名稱看不出真正的先後；
      # 照檔名取的（emo_w3.sav → t3）、使用者改過的是 FALSE。順序和 labels() 一樣
      labels_auto = shiny::reactive(purrr::map_lgl(keys(), function(k) isTRUE(auto[[k]]))),
      data = shiny::reactive(purrr::map(records(), "data")),
      # 各檔各欄等於預設遺漏值代碼的格數（code_hits_by_col()）
      code_hits = shiny::reactive(purrr::map(records(), "code_hits")),
      encodings = shiny::reactive(purrr::map_chr(records(), "encoding")),
      # 各檔 SPSS 自訂遺漏值讀進來時已變成空白的直欄數（read_data_file()；不是 SAV 或保留時 0）
      user_na_cols = shiny::reactive(purrr::map_int(records(), ~ as.integer(.x$user_na_cols %||% 0L))),
      # CSV 的分隔符號與小數點（「用 R 怎麼做」的讀檔程式碼跟著寫）；SAV 等是 NA
      delims = shiny::reactive(purrr::map_chr(records(), ~ .x$delim %||% NA_character_)),
      decimals = shiny::reactive(purrr::map_chr(records(), ~ .x$decimal %||% NA_character_)),
      # 讀檔時保留了 SPSS／Stata 的使用者自訂遺漏值（「用 R 怎麼做」的讀檔程式碼跟著寫）
      user_na = shiny::reactive(isTRUE(input$user_na)),
      # 同一個檔案（內容完全相同）加了兩次：每一對一句（「第 1 個 emo_w1.sav 和第 2 個 emo_w1.sav 是同一個檔案」）；
      # 檔名相同、內容不同的不算（是不同的波次）。
      # 沒有時 character(0)
      duplicates = duplicates
    )

    output$code <- shiny::renderUI(
      kit_code_blocks(code_read(code_files_from(files)), note = KIT_CODE_NOTE_JOIN)
    )

    # 這一頁的狀態（步驟分頁打 ✓ 用）
    files$state <- shiny::reactive(status()$state)
    files
  })
}

#' 檔案清單中的讀檔提醒：編碼、格式異常的列
#' @noRd
file_read_notes <- function(record) {
  enc <- record$encoding
  is_sav <- tolower(tools::file_ext(record$name)) %in% c("sav", "zsav")
  shiny::tagList(
    if (is_sav && identical(enc, "BIG5")) {
      shiny::tags$div(
        class = "text-muted small",
        # 原文：　編碼：BIG5。這個 SPSS 檔沒有標明正確的編碼，中文原本會變成亂碼，
        "\u3000\u7de8\u78bc\uff1aBIG5\u3002\u9019\u500b SPSS \u6a94\u6c92\u6709\u6a19\u660e\u6b63\u78ba\u7684\u7de8\u78bc\uff0c\u4e2d\u6587\u539f\u672c\u6703\u8b8a\u6210\u4e82\u78bc\uff0c",
        # 原文：已改用 BIG5（CP950）讀取。請在下方預覽確認中文正常。
        "\u5df2\u6539\u7528 BIG5\uff08CP950\uff09\u8b80\u53d6\u3002\u8acb\u5728\u4e0b\u65b9\u9810\u89bd\u78ba\u8a8d\u4e2d\u6587\u6b63\u5e38\u3002"
      )
    } else if (!is.na(enc) && enc == "Latin1") {
      shiny::tags$div(
        class = "text-danger small",
        # 原文：⚠ 中文可能是亂碼：請用 Excel 另存為「CSV UTF-8」後重新上傳。
        "\u26a0 \u4e2d\u6587\u53ef\u80fd\u662f\u4e82\u78bc\uff1a\u8acb\u7528 Excel \u53e6\u5b58\u70ba\u300cCSV UTF-8\u300d\u5f8c\u91cd\u65b0\u4e0a\u50b3\u3002"
      )
    } else if (!is.na(enc)) {
      # 原文：　編碼：
      shiny::tags$small(class = "text-muted", paste0("\u3000\u7de8\u78bc\uff1a", enc))
    },
    if (!is.null(record$delim) && record$delim != ",") {
      shiny::tags$div(
        class = "text-muted small",
        paste0(
          # 原文：　分隔符號： | 分號（;）
          "\u3000\u5206\u9694\u7b26\u865f\uff1a", if (record$delim == ";") "\u5206\u865f\uff08;\uff09" else "Tab",
          # 原文：。這個檔案的直欄不是用逗號分隔，已自動改用 | 分號 | 讀取。
          "\u3002\u9019\u500b\u6a94\u6848\u7684\u76f4\u6b04\u4e0d\u662f\u7528\u9017\u865f\u5206\u9694\uff0c\u5df2\u81ea\u52d5\u6539\u7528", if (record$delim == ";") "\u5206\u865f" else " Tab", "\u8b80\u53d6\u3002",
          # 原文：小數點是逗號（4,5 是 4.5），也照這樣讀取。
          if (identical(record$decimal, ",")) "\u5c0f\u6578\u9ede\u662f\u9017\u865f\uff084,5 \u662f 4.5\uff09\uff0c\u4e5f\u7167\u9019\u6a23\u8b80\u53d6\u3002"
        )
      )
    },
    # 逗號分隔的檔裡有 "4,5"：readr 讀成 45（csv_quoted_decimal_comma()）
    if (length(record$comma_decimals) > 0) {
      cols <- names(record$comma_decimals)
      ex <- unname(record$comma_decimals[1])
      shiny::tags$div(
        class = "text-danger small",
        paste0(
          # 原文：⚠
          "\u26a0 ", paste(utils::head(cols, 5), collapse = "\u3001"), if (length(cols) > 5) "\u2026",
          # 原文： 有像 " | " 這樣用逗號當小數點的值，讀成了
          " \u6709\u50cf \"", ex, "\" \u9019\u6a23\u7528\u9017\u865f\u7576\u5c0f\u6578\u9ede\u7684\u503c\uff0c\u8b80\u6210\u4e86 ",
          sub("^\\+", "", gsub(",", "", ex, fixed = TRUE)),
          # 原文：。如果它是 | ，請在 Excel 把小數點改成句點後再加入。
          "\u3002\u5982\u679c\u5b83\u662f ", sub("^\\+", "", sub(",", ".", ex, fixed = TRUE)),
          "\uff0c\u8acb\u5728 Excel \u628a\u5c0f\u6578\u9ede\u6539\u6210\u53e5\u9ede\u5f8c\u518d\u52a0\u5165\u3002"
        )
      )
    },
    # 重複或空白的欄名（q1、q1、空白）讀檔時改了名稱：列出改成什麼（fix_blank_names()）
    if (length(record$renamed) > 0) {
      old <- names(record$renamed)
      # 原文：（空白）
      old[!nzchar(trimws(old))] <- "\uff08\u7a7a\u767d\uff09"
      pairs <- paste(old, "\u2192", unname(record$renamed))
      shiny::tags$div(
        class = "text-muted small",
        paste0(
          # 原文：　直欄名稱重複或空白，已改名：
          "\u3000\u76f4\u6b04\u540d\u7a31\u91cd\u8907\u6216\u7a7a\u767d\uff0c\u5df2\u6539\u540d\uff1a",
          # 原文：、 | …
          paste(utils::head(pairs, 10), collapse = "\u3001"), if (length(pairs) > 10) "\u2026",
          # 原文：。要用別的名稱，請在原檔改好再重新加入。
          "\u3002\u8981\u7528\u5225\u7684\u540d\u7a31\uff0c\u8acb\u5728\u539f\u6a94\u6539\u597d\u518d\u91cd\u65b0\u52a0\u5165\u3002"
        )
      )
    },
    # SPSS 自訂遺漏值讀進來時已變成空白（read_data_file() 的 user_na_cols）：② 換的格數少，不是沒處理
    if (isTRUE(record$user_na_cols > 0)) {
      shiny::tags$div(
        class = "text-muted small",
        # 原文：　 |  個直欄的 SPSS 自訂遺漏值，讀進來時已變成空白。
        paste0("\u3000", kit_num(record$user_na_cols), " \u500b\u76f4\u6b04\u7684 SPSS \u81ea\u8a02\u907a\u6f0f\u503c\uff0c\u8b80\u9032\u4f86\u6642\u5df2\u8b8a\u6210\u7a7a\u767d\u3002")
      )
    },
    if (isTRUE(record$dropped_cols > 0)) {
      shiny::tags$div(
        class = "text-muted small",
        # 原文：　已拿掉  |  個沒有名稱、也沒有任何資料的直欄（Excel 常在最後多存一欄）。
        paste0("\u3000\u5df2\u62ff\u6389 ", kit_num(record$dropped_cols), " \u500b\u6c92\u6709\u540d\u7a31\u3001\u4e5f\u6c92\u6709\u4efb\u4f55\u8cc7\u6599\u7684\u76f4\u6b04\uff08Excel \u5e38\u5728\u6700\u5f8c\u591a\u5b58\u4e00\u6b04\uff09\u3002")
      )
    },
    if (record$n_problems > 0) {
      shiny::tags$div(
        class = "text-danger small",
        # 原文：⚠ 有  |  處資料格式異常（例如直欄數不對），請用 Excel 檢查原檔。
        paste0("\u26a0 \u6709 ", kit_num(record$n_problems), " \u8655\u8cc7\u6599\u683c\u5f0f\u7570\u5e38\uff08\u4f8b\u5982\u76f4\u6b04\u6578\u4e0d\u5c0d\uff09\uff0c\u8acb\u7528 Excel \u6aa2\u67e5\u539f\u6a94\u3002")
      )
    }
  )
}

#' 檔名裡的波次編號：emo_w1.sav → 1、wave2 → 2、T3 → 3、第2波 → 2、data_2.csv → 2
#'
#' 只認 1–2 位數，年份（2023）不算。
#' 沒有編號時看前測、後測、追蹤：pre／pretest／前測 → 1、post／posttest／後測 → 2、
#' follow／followup／follow-up／追蹤 → 3（emo_pre.sav、pre_emo.csv、情緒前測.sav）。
#' 有這些字時不看結尾的數字：emo_followup_1、emo_followup_2 都是 3（不是 1、2）。
#' @param name 檔名（可以是好幾個）
#' @return 整數；找不到時 NA
#' @noRd
wave_number_from_name <- function(name) {
  pats <- c(
    # 原文：第 2 波
    "\u7b2c\\s*([0-9]{1,2})\\s*\u6ce2",
    "(?:^|[^a-z])(?:wave|time|w|t)[ _.-]?([0-9]{1,2})(?![0-9])",
    "[_ .-]([0-9]{1,2})$"
  )
  # 沒有編號時看前測、後測、追蹤的字（英文字前後不能接字母、數字：prepare、posture 不算）
  words <- c(
    "(?<![a-z0-9])(?:pre|pretest)(?![a-z0-9])",
    "(?<![a-z0-9])(?:post|posttest)(?![a-z0-9])",
    "(?<![a-z0-9])follow(?:[ _.-]?up)?(?![a-z0-9])"
  )
  # 原文：前測 | 後測 | 追蹤
  zh_words <- c("\u524d\u6e2c", "\u5f8c\u6e2c", "\u8ffd\u8e64")
  one <- function(x) {
    if (is.na(x)) return(NA_integer_)
    base <- tolower(tools::file_path_sans_ext(sub("\\.gz$", "", basename(x), ignore.case = TRUE)))
    hit <- which(vapply(words, grepl, logical(1), x = base, perl = TRUE) |
                   vapply(zh_words, grepl, logical(1), x = base, fixed = TRUE))
    # 有前測、後測、追蹤的字時，不看結尾的數字（emo_followup_2 是第 2 次追蹤，不是第 2 波）
    use <- if (length(hit) > 0) pats[-3] else pats
    for (p in use) {
      m <- regmatches(base, regexec(p, base, perl = TRUE))[[1]]
      if (length(m) >= 2) {
        n <- suppressWarnings(as.integer(m[2]))
        if (!is.na(n) && n >= 1) return(n)
      }
    }
    # 同一個檔名有兩種字（pre_post.csv）：看不出是哪一波
    if (length(hit) == 1) hit else NA_integer_
  }
  # Windows 上的檔名可能是系統編碼（CP950）：先轉成 UTF-8 再比對中文
  vapply(enc2utf8(as.character(name)), one, integer(1), USE.NAMES = FALSE)
}

#' 檔名結尾的數字（emo_followup_2 → 2）；沒有時 0
#'
#' 只給「照檔名排順序」排同一個波次編號的檔用（emo_followup_1、emo_followup_2 都是第 3 波），
#' 不改波次編號。
#' @noRd
wave_sub_number_from_name <- function(name) {
  base <- tolower(tools::file_path_sans_ext(sub("\\.gz$", "", basename(enc2utf8(as.character(name))), ignore.case = TRUE)))
  m <- regmatches(base, regexec("[_ .-]([0-9]{1,2})$", base, perl = TRUE))
  vapply(m, function(x) if (length(x) >= 2) as.integer(x[2]) else 0L, integer(1))
}

#' 波次名稱裡的編號：t3 → 3、第三波 → 3、第 2 波 → 2、第十二次 → 12；其他的名稱 NA
#'
#' 中文數字用 chinese_numerals_to_digits()（R/attrition_pipeline.R）換成阿拉伯數字。
#' @noRd
wave_number_from_label <- function(labels) {
  if (length(labels) == 0) return(integer(0))
  x <- trimws(chinese_numerals_to_digits(as.character(labels)))
  x[is.na(x)] <- ""
  # 原文：^第\s*([0-9]{1,2})\s*[波次期年]$
  zh <- "^\u7b2c\\s*([0-9]{1,2})\\s*[\u6ce2\u6b21\u671f\u5e74]$"
  out <- rep(NA_integer_, length(x))
  t_like <- grepl("^[tT][0-9]+$", x)
  out[t_like] <- suppressWarnings(as.integer(sub("^[tT]", "", x[t_like])))
  zh_like <- grepl(zh, x, perl = TRUE)
  out[zh_like] <- suppressWarnings(as.integer(sub(zh, "\\1", x[zh_like], perl = TRUE)))
  out
}

#' 檔名的波次編號和順序、波次名稱對不上的地方
#'
#' 有 2 個以上的檔名有編號、但編號沒有由小到大：順序可能顛倒了。
#' 波次名稱是「t + 數字」、但數字和檔名的編號不同：名稱可能填錯了。
#' 檔名都沒有編號時回傳 character(0)（不提醒）。
#' @param names 依目前順序的檔名
#' @param labels 依目前順序的波次名稱
#' @return 要提醒的句子
#' @noRd
#' 照檔名排好之後，每個檔要用的波次編號
#'
#' 檔名的編號不重複時就是檔名的編號；好幾個檔是同一個編號（emo_followup_1、
#' emo_followup_2 都是 3）時，照排好的順序往後編，不會和前一個檔一樣：
#' c(1, 2, 3, 3) 變成 c(1, 2, 3, 4)。看不出編號的檔（NA）不算。
#' @param nums 排好順序的檔名編號（wave_number_from_name() 的結果）
#' @return 和 nums 一樣長的整數；NA 的位置還是 NA
#' @noRd
sorted_wave_targets <- function(nums) {
  out <- nums
  prev <- -Inf
  for (i in seq_along(nums)) {
    if (is.na(nums[i])) next
    out[i] <- max(nums[i], prev + 1)
    prev <- out[i]
  }
  out
}

wave_order_problems <- function(names, labels, typed = NULL) {
  if (length(names) == 0) return(character(0))
  nums <- wave_number_from_name(names)
  has <- !is.na(nums)
  out <- character(0)
  if (sum(has) >= 2 && is.unsorted(nums[has])) {
    out <- c(out, paste0(
      # 原文：檔名的波次和順序不一樣：目前的順序是  | 、 | 。第一個檔案是串接與流失樣本的基準，請按「照檔名排順序」或用 ↑ ↓ 調整。
      "\u6a94\u540d\u7684\u6ce2\u6b21\u548c\u9806\u5e8f\u4e0d\u4e00\u6a23\uff1a\u76ee\u524d\u7684\u9806\u5e8f\u662f ", paste(names, collapse = "\u3001"),
      "\u3002\u7b2c\u4e00\u500b\u6a94\u6848\u662f\u4e32\u63a5\u8207\u6d41\u5931\u6a23\u672c\u7684\u57fa\u6e96\uff0c\u8acb\u6309\u300c\u7167\u6a94\u540d\u6392\u9806\u5e8f\u300d\u6216\u7528 \u2191 \u2193 \u8abf\u6574\u3002"
    ))
  }
  labels <- labels %||% rep("", length(names))
  lab_num <- wave_number_from_label(labels)
  # 好幾個檔名是同一個編號（emo_followup_1、emo_followup_2 都是 3）時，名稱不一樣是對的
  bad <- has & !is.na(lab_num) & lab_num != nums & !nums %in% nums[duplicated(nums)]
  # 使用者自己打的名稱：「照檔名排順序」不會改它，只提醒
  typed <- if (length(typed) == length(names)) typed else rep(FALSE, length(names))
  for (i in which(bad)) {
    out <- c(out, paste0(
      # 原文： 的波次名稱是  | ，但檔名是第  |  波。
      names[i], " \u7684\u6ce2\u6b21\u540d\u7a31\u662f ", labels[i], "\uff0c\u4f46\u6a94\u540d\u662f\u7b2c ", nums[i], " \u6ce2\u3002",
      # 原文：是特意的就不用改；不是的話請在下面的表格改。
      if (typed[i]) "\u662f\u7279\u610f\u7684\u5c31\u4e0d\u7528\u6539\uff1b\u4e0d\u662f\u7684\u8a71\u8acb\u5728\u4e0b\u9762\u7684\u8868\u683c\u6539\u3002" else ""
    ))
  }
  attr(out, "sort") <- (sum(has) >= 2 && is.unsorted(nums[has])) || any(bad & !typed)
  out
}

#' 同一個檔案加了兩次：內容完全相同（直欄名稱、橫列數、每一格都一樣）
#'
#' 只看內容，不看檔名：檔名相同、內容不同的檔案（w1/emo.sav、w2/emo.sav）是不同的波次，
#' 不算重複（same_name_notes() 另外提醒改檔名）。
#' @param recs 上傳頁的檔案清單（每個元素有 name、data）
#' @param short TRUE 時是短的說法（給別的分頁）：「第 1 個 a.sav 和第 2 個 a.sav 是同一個檔案」
#' @return 每一對一句：「這兩個檔案一樣（a.sav 和 b.sav：內容完全相同），要移除一個嗎？……」
#' @noRd
duplicate_file_problems <- function(recs, short = FALSE) {
  n <- length(recs)
  if (n < 2) return(character(0))
  out <- character(0)
  for (i in seq_len(n - 1)) {
    for (j in (i + 1):n) {
      a <- recs[[i]]
      b <- recs[[j]]
      why <- if (identical(dim(a$data), dim(b$data)) && identical(names(a$data), names(b$data)) &&
                   identical(a$data, b$data)) {
        # 原文：內容完全相同
        "\u5167\u5bb9\u5b8c\u5168\u76f8\u540c"
      }
      if (is.null(why)) next
      if (isTRUE(short)) {
        out <- c(out, paste0(
          # 原文：第  |  個  |  和第  |  個  |  是同一個檔案
          "\u7b2c ", i, " \u500b ", a$name, " \u548c\u7b2c ", j, " \u500b ", b$name, " \u662f\u540c\u4e00\u500b\u6a94\u6848",
          # 原文：（內容完全相同）
          if (!identical(a$name, b$name)) "\uff08\u5167\u5bb9\u5b8c\u5168\u76f8\u540c\uff09"
        ))
        next
      }
      out <- c(out, paste0(
        # 原文：這兩個檔案一樣（第  |  個  |  和第  |  個  | ：
        "\u9019\u5169\u500b\u6a94\u6848\u4e00\u6a23\uff08\u7b2c ", i, " \u500b ", a$name, " \u548c\u7b2c ", j, " \u500b ", b$name, "\uff1a", why,
        # 原文：），要移除一個嗎？請在下面的清單按「移除」。
        "\uff09\uff0c\u8981\u79fb\u9664\u4e00\u500b\u55ce\uff1f\u8acb\u5728\u4e0b\u9762\u7684\u6e05\u55ae\u6309\u300c\u79fb\u9664\u300d\u3002"
      ))
    }
  }
  out
}

#' 檔名相同、內容不同的檔案：已當成不同波次，提醒改檔名（不擋）
#'
#' @param recs 上傳頁的檔案清單（每個元素有 name、data）
#' @return 每個重複的檔名一句：「emo.sav（第 1、2 個）：檔名相同但內容不同，……」；沒有時 character(0)
#' @noRd
same_name_notes <- function(recs) {
  if (length(recs) < 2) return(character(0))
  nm <- purrr::map_chr(recs, "name")
  out <- character(0)
  for (name in unique(nm[duplicated(nm)])) {
    pos <- which(nm == name)
    # 內容完全相同的那幾個是重複（duplicate_file_problems()），這裡不再說
    first <- pos[!duplicated(lapply(recs[pos], function(r) r$data))]
    if (length(first) < 2) next
    out <- c(out, paste0(
      # 原文：（第  | 、 |  個）：檔名相同但內容不同，已當成不同波次；建議改檔名以免搞混。
      name, "\uff08\u7b2c ", paste(first, collapse = "\u3001"), " \u500b\uff09",
      "\uff1a\u6a94\u540d\u76f8\u540c\u4f46\u5167\u5bb9\u4e0d\u540c\uff0c\u5df2\u7576\u6210\u4e0d\u540c\u6ce2\u6b21\uff1b\u5efa\u8b70\u6539\u6a94\u540d\u4ee5\u514d\u641e\u6df7\u3002"
    ))
  }
  out
}
