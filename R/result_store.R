# 各頁的結果存成暫存檔：記憶體只留畫面要用的（前幾橫列、列數、欄數、直欄名稱）
#
# 雲端主機上每個連線共用記憶體。串接、疊加、流失、kits 作答檔、長/寬轉換的結果
# 做好就寫進這個連線自己的暫存資料夾（tempdir() 底下），換到別頁後不再佔記憶體；
# 下載、codebook 在按下按鈕時才讀檔（kit_download_writer()）。
# 上傳的資料、遺漏值處理後、篩選後的資料好幾頁都要用，仍留在記憶體。

# 文字直欄至少幾橫列才壓成「不重複的值 + 編號」再存（kit_pack_df()）
KIT_STORE_PACK_MIN <- 10000L
KIT_STORE_PACK_CHUNK <- 1000000L

# 暫存結果留幾橫列給畫面預覽（kit_preview_table()：一般 10 橫列、長/寬轉換 20 橫列、kits 20 橫列）
KIT_STORE_HEAD_ROWS <- max(KIT_PREVIEW_ROWS * 2L, KIT_RESHAPE_PREVIEW_ROWS)

#' 這個連線的暫存資料夾（第一次用時建立；連線結束時整個刪掉）
#' @noRd
kit_store_dir <- function(session) {
  ud <- session$userData
  dir <- ud$kit_store_dir
  if (is.null(dir)) {
    dir <- tempfile("kitjoin_results_")
    ud$kit_store_dir <- dir
    session$onSessionEnded(function() unlink(dir, recursive = TRUE))
  }
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  dir
}

#' 結果寫進暫存檔，回傳小小的把手
#'
#' 同一個 key 再執行一次就覆寫同一個檔。saveRDS() 會留下 haven 的標籤與所有屬性
#' （label、labels、na_values、format.spss、kit_na_processed…），讀回來和原本一樣。
#' @param session 模組的 session
#' @param key 檔名（每一頁一個，例如 "join"）
#' @param x 結果（資料框，或 kits 的 prep 之類的 list）
#' @return class "kit_result"：path、key；資料框另有 nrow、ncol、names、head（前幾橫列）
#' @noRd
kit_store_result <- function(session, key, x, head_rows = KIT_STORE_HEAD_ROWS) {
  path <- file.path(kit_store_dir(session), paste0(key, ".rds"))
  saveRDS(if (is.data.frame(x)) kit_pack_df(x) else x, path, compress = FALSE)
  out <- list(path = path, key = key)
  if (is.data.frame(x)) {
    out$nrow <- nrow(x)
    out$ncol <- ncol(x)
    out$names <- names(x)
    out$head <- x[seq_len(min(head_rows, nrow(x))), , drop = FALSE]
  }
  structure(out, class = "kit_result")
}

#' 存檔前把重複很多的文字直欄改成「不重複的值 + 編號」
#'
#' 寬轉長的結果常有上千萬格、只有幾百種的文字（原來的直欄名稱）；saveRDS()、readRDS()
#' 一格一格寫、讀文字很慢（1,800 萬格約各 1.7 秒），改成編號後不到 0.5 秒。
#' 讀回時 kit_unpack_df() 還原：值、屬性（label、labels…）、資料框的屬性都和原本一樣。
#' @noRd
kit_pack_df <- function(x) {
  attrs <- attributes(x)
  cols <- unclass(x)
  attributes(cols) <- NULL
  dict <- list()
  for (j in seq_along(cols)) {
    v <- cols[[j]]
    if (typeof(v) != "character" || length(v) < KIT_STORE_PACK_MIN) next
    codes <- kit_string_codes(v)
    if (is.null(codes)) next
    cols[[j]] <- codes$codes
    dict[[as.character(j)]] <- list(values = codes$values, attrs = attributes(v))
  }
  if (length(dict) == 0) return(x)
  # 列名是 1..n 時（一般都是）只記一個數，讀回時照樣用精簡的寫法
  compact <- .row_names_info(x) < 0
  if (compact) attrs$row.names <- NULL
  structure(list(cols = cols, attrs = attrs, dict = dict, compact_n = if (compact) nrow(x)),
            class = "kit_store_packed")
}

#' 文字直欄的不重複值與編號；不重複的值超過一半時 NULL（不值得壓）
#'
#' 一段一段（每段 KIT_STORE_PACK_CHUNK 格）找：一次對上千萬格做 unique()、match()
#' 要多用好幾百 MB 的暫存表。unique.default() 傳回沒有屬性的值。
#' @noRd
kit_string_codes <- function(v) {
  n <- length(v)
  starts <- seq.int(1L, n, by = KIT_STORE_PACK_CHUNK)
  values <- character(0)
  for (s in starts) {
    part <- v[s:min(n, s + KIT_STORE_PACK_CHUNK - 1L)]
    attributes(part) <- NULL
    values <- unique.default(c(values, unique.default(part)))
    # 看過的格子裡不重複的超過一半：整欄也不值得壓，早點停
    if (length(values) > (s + length(part) - 1L) %/% 2) return(NULL)
  }
  codes <- integer(n)
  for (s in starts) {
    idx <- s:min(n, s + KIT_STORE_PACK_CHUNK - 1L)
    part <- v[idx]
    attributes(part) <- NULL
    codes[idx] <- match(part, values)
  }
  list(values = values, codes = codes)
}

#' kit_pack_df() 的還原
#' @noRd
kit_unpack_df <- function(p) {
  cols <- p$cols
  for (k in names(p$dict)) {
    d <- p$dict[[k]]
    j <- as.integer(k)
    v <- d$values[cols[[j]]]
    attributes(v) <- d$attrs
    cols[[j]] <- v
  }
  attributes(cols) <- p$attrs
  if (!is.null(p$compact_n)) attr(cols, "row.names") <- .set_row_names(p$compact_n)
  cols
}

#' 讀回結果；資料框原樣傳回；NULL 或暫存檔已刪掉時傳回 NULL（下載時說「結果已經清除」）
#' @noRd
kit_read_result <- function(x) {
  if (!inherits(x, "kit_result")) return(x)
  if (!file.exists(x$path)) return(NULL)
  out <- readRDS(x$path)
  if (inherits(out, "kit_store_packed")) out <- kit_unpack_df(out)
  if (is.function(x$view)) out <- x$view(out)
  out
}

#' 畫面用的前幾橫列（資料框原樣傳回）
#' @noRd
kit_result_head <- function(x) {
  if (!inherits(x, "kit_result")) return(x)
  out <- x$head
  if (is.function(x$view) && !is.null(out)) out <- x$view(out)
  out
}

#' 結果的直欄名稱（套用 view 之後的順序）
#' @noRd
kit_result_names <- function(x) names(kit_result_head(x))

#' 結果的列數、欄數：c(nrow, ncol)；不是資料框也不是把手時 NA
#' @noRd
kit_result_dims <- function(x) {
  if (inherits(x, "kit_result") && !is.null(x$nrow)) return(c(x$nrow, x$ncol))
  if (is.data.frame(x)) return(c(nrow(x), ncol(x)))
  c(NA_integer_, NA_integer_)
}

#' 讀回時再做一步（例如把 ID 直欄放最前面）：讀檔、預覽、直欄名稱都套用
#' @noRd
kit_result_view <- function(x, fun) {
  if (!inherits(x, "kit_result")) return(fun(x))
  prev <- x$view
  x$view <- if (is.function(prev)) function(df) fun(prev(df)) else fun
  x
}

#' 結果清掉（設定改了、重新執行失敗、檔案移除）時刪掉這一頁的暫存檔
#'
#' 下載鈕按下時讀不到檔，kit_read_result() 傳回 NULL，照舊說「結果已經清除」。
#' @param result 存著結果的 reactiveVal（kit_run_tab_server() 的 result）
#' @param key kit_store_result() 用的 key
#' @noRd
kit_store_release <- function(session, result, key) {
  force(key)
  shiny::observe({
    if (!is.null(result())) return()
    dir <- session$userData$kit_store_dir
    if (!is.null(dir)) unlink(file.path(dir, paste0(key, ".rds")))
  })
  invisible(NULL)
}
