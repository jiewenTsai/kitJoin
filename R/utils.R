# 共用小工具

# 給使用者看的錯誤是 kitDesign::kit_abort(..., class = , data = )：白話中文、說明原因與怎麼修，
# 狀態框原文顯示（kit_error_status()）；其他未預期的錯誤包成「沒有預期到的問題」。

#' x 為 NULL 時改用 y（R 4.4 起 base 也有，這裡為了支援較舊的 R）
#' @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x

#' 轉成文字，數字不用科學記號：100000 → "100000"（as.character() 會變成 "1e+05"）
#'
#' 各元素分開排版，1 和 1.5 會是 "1"、"1.5"；NA 保持 NA。
#' @noRd
num_to_text <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  v <- as.vector(unclass(x))
  out <- trimws(formatC(v, format = "fg", digits = 15))
  out[is.na(v)] <- NA_character_
  out
}

#' 每列的 ID 合成一個比對用字串；任一 ID 欄缺漏的列回傳 NA
#' @noRd
key_strings <- function(df, by_vars) {
  keys <- lapply(df[by_vars], function(x) num_to_text(unclass(x)))
  out <- do.call(paste, c(keys, sep = "\r"))
  has_na <- Reduce(`|`, lapply(keys, is.na))
  out[has_na] <- NA_character_
  out
}

#' 「t1（wave1.csv）」這種給使用者看的檔案稱呼
#' @noRd
file_display_name <- function(wave_label, file_name) {
  # 原文：（ | ）
  ifelse(nzchar(wave_label), paste0(wave_label, "\uff08", file_name, "\uff09"), file_name)
}

#' 給使用者看的「例如 …」：資料裡真的有的遺漏值代碼，最多 n 個（給遺漏值頁、格式轉換頁的例子用）
#'
#' 候選：數值標籤寫著遺漏值關鍵字的代碼（label_na_codes_of()，例如 97 跳答）、常用代碼
#' （kit_na_codes_default()）、和一串 9 結尾的值（95–99、997、9999；負數是 -9、-99），
#' 後者要在這一欄其他值的範圍外（1–5 分的 99 算，0–100 分的 98 不算）。
#' 只看數值直欄、不看 ID 欄；格數最多的 n 個由小到大排。資料裡沒有的值不算；有 1–9 以外的代碼時不用 1–9 的。
#' @param df 一個資料框，或資料框的 list（好幾個檔案）
#' @param n 最多幾個
#' @param fallback 資料裡沒有候選時回傳的值（給 character(0) 就是沒有時回傳空的）
#' @return 文字向量（"97"、"98"）
#' @noRd
kit_example_missing_codes <- function(df, n = 2, fallback = "9999") {
  dfs <- if (is.data.frame(df)) list(df) else df
  keywords <- parse_na_keywords(kit_na_label_keywords_default())
  kit_codes <- parse_na_codes(kit_na_codes_default())$codes
  counts <- list()
  # 很多直欄的數值標籤一模一樣（同一個量表）：同樣的標籤只判斷一次
  memo <- new.env(parent = emptyenv())
  label_codes <- function(x) {
    lab <- attr(x, "labels", exact = TRUE)
    if (length(lab) == 0 || !is.numeric(lab)) return(numeric(0))
    key <- paste(c(names(lab), format(unclass(lab), digits = 15)), collapse = "\r")
    if (!exists(key, envir = memo, inherits = FALSE)) {
      assign(key, as.numeric(unname(label_na_codes_of(x, keywords))), envir = memo)
    }
    get(key, envir = memo, inherits = FALSE)
  }
  for (d in dfs) {
    if (!is.data.frame(d)) next
    for (col in setdiff(names(d), guess_id_cols(names(d)))) {
      x <- d[[col]]
      if (!is.numeric(x)) next
      v <- as.numeric(unclass(x))
      v <- v[!is.na(v)]
      if (length(v) == 0) next
      u <- unique(v)
      known <- c(kit_codes, label_codes(x))
      # 只有整數、95 以上或 -9 以下的值才可能是一串 9（先用數字篩，少排版很多值）
      whole <- (u >= 95 | u <= -9) & u == round(u)
      pos_run <- neg_run <- rep(FALSE, length(u))
      if (any(whole)) {
        text <- sprintf("%.0f", u[whole])
        pos_run[whole] <- u[whole] > 0 & grepl("^9+[5-9]$", text)
        neg_run[whole] <- u[whole] < 0 & grepl("^-9+$", text)
      }
      others <- u[!(u %in% known) & !pos_run & !neg_run]
      runs <- u[(pos_run & u > max(c(-Inf, others))) | (neg_run & u < min(c(Inf, others)))]
      cand <- u[u %in% c(known, runs)]
      if (length(cand) == 0) next
      hits <- tabulate(match(v, cand), length(cand))
      keys <- num_to_text(cand)
      for (j in seq_along(cand)) counts[[keys[j]]] <- (counts[[keys[j]]] %||% 0) + hits[j]
    }
  }
  counts <- unlist(counts)
  # 只算資料裡真的有的值（標籤有、值已經是空白的代碼不算）
  counts <- counts[counts > 0]
  if (length(counts) == 0) return(fallback)
  # 1–9 的代碼（「7 沒有上網過_跳答」）可能是一般選項：有其他代碼時不拿來當例子
  num <- as.numeric(names(counts))
  if (any(!(num >= 1 & num <= 9))) counts <- counts[!(num >= 1 & num <= 9)]
  top <- names(sort(counts, decreasing = TRUE))[seq_len(min(n, length(counts)))]
  top[order(as.numeric(top))]
}
