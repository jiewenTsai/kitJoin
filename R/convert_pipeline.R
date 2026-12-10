# 檔案格式轉換：CSV、CSV.GZ、SAV、DTA 互轉（不碰 Shiny）
#
# CSV 與 CSV.GZ 之間不解析成資料框：逐段複製位元組（BIG5 則逐段轉成 UTF-8），
# 大檔也只佔一小段記憶體。只有輸入或輸出是 SAV 時才把整個檔案讀成資料框。

# 四種格式：值為副檔名，名稱為給使用者看的說明
KIT_CONVERT_FORMATS <- c(
  # 原文：CSV（.csv，可用 Excel 開啟）
  "CSV\uff08.csv\uff0c\u53ef\u7528 Excel \u958b\u555f\uff09" = "csv",
  # 原文：CSV.GZ（.csv.gz，檔案較小，可上傳 kitsUI）
  "CSV.GZ\uff08.csv.gz\uff0c\u6a94\u6848\u8f03\u5c0f\uff0c\u53ef\u4e0a\u50b3 kitsUI\uff09" = "csv.gz",
  # 原文：SPSS（.sav）
  "SPSS\uff08.sav\uff09" = "sav",
  # 寫 DTA 和長/寬等分頁的下載一樣用 write_kit_dta()；讀 DTA 用 read_data_file()
  # 原文：Stata（.dta）
  "Stata\uff08.dta\uff09" = "dta"
)

# 逐段處理時每次讀多少：位元組數（直接複製）與列數（轉編碼、判斷編碼）
KIT_CONVERT_CHUNK_BYTES <- 1024^2
KIT_CONVERT_CHUNK_LINES <- 20000L

# UTF-8 的 BOM：輸出 .csv 時寫在開頭，Excel 才會用 UTF-8 開
KIT_UTF8_BOM <- as.raw(c(0xef, 0xbb, 0xbf))
# UTF-16 BOMs
KIT_UTF16LE_BOM <- as.raw(c(0xff, 0xfe))
KIT_UTF16BE_BOM <- as.raw(c(0xfe, 0xff))

# 手動指定來源編碼的選項（CSV → CSV UTF-8 時使用）
KIT_CONVERT_ENCODINGS <- c(
  # 原文：自動判斷（建議）
  "\u81ea\u52d5\u5224\u65b7\uff08\u5efa\u8b70\uff09" = "auto",
  # 原文：BIG5 / CP950（台灣 Excel / 舊系統）
  "BIG5 / CP950\uff08\u53f0\u7063 Excel / \u820a\u7cfb\u7d71\uff09" = "CP950",
  # 原文：BIG5-HKSCS（含罕見字）
  "BIG5-HKSCS\uff08\u542b\u7f55\u898b\u5b57\uff09" = "BIG5-HKSCS",
  # 原文：UTF-8（補 BOM 給 Excel 開）
  "UTF-8\uff08\u88dc BOM \u7d66 Excel \u958b\uff09" = "UTF-8",
  # 原文：UTF-16（Excel Unicode 文字）
  "UTF-16\uff08Excel Unicode \u6587\u5b57\uff09" = "UTF-16LE",
  # 原文：GB18030 / GBK（簡體中文）
  "GB18030 / GBK\uff08\u7c21\u9ad4\u4e2d\u6587\uff09" = "GB18030"
)

#' 檔案格式：依檔名判斷 "csv"、"csv.gz"、"sav"、"dta"；不支援的格式為 NA
#'
#' .gz 一律當成 CSV.GZ。
#' @noRd
convert_kind <- function(name) {
  n <- tolower(name)
  dplyr::case_when(
    grepl("[.]csv$", n) ~ "csv",
    grepl("[.]gz$", n) ~ "csv.gz",
    grepl("[.]z?sav$", n) ~ "sav",
    grepl("[.]dta$", n) ~ "dta",
    .default = NA_character_
  )
}

# CSV 修正中文亂碼用：只在輸入為 .csv 時列出
KIT_CONVERT_CSV_UTF8 <- c(
  # 原文：CSV UTF-8（.csv，修正中文亂碼／Excel 可直接開）
  "CSV UTF-8\uff08.csv\uff0c\u4fee\u6b63\u4e2d\u6587\u4e82\u78bc\uff0fExcel \u53ef\u76f4\u63a5\u958b\uff09" = "csv_utf8"
)

#' 可以轉成的格式：原檔以外的格式（輸入為 CSV 時加上「CSV UTF-8」修正亂碼）
#' @noRd
convert_targets <- function(kind) {
  if (length(kind) == 0 || is.na(kind)) return(KIT_CONVERT_FORMATS)
  other <- KIT_CONVERT_FORMATS[KIT_CONVERT_FORMATS != kind]
  if (identical(kind, "csv")) c(KIT_CONVERT_CSV_UTF8, other) else other
}

#' 輸出檔名：去掉原本的副檔名，換成新的（wave1.csv.gz → wave1.sav；wave1.csv → wave1_utf8.csv）
#' @noRd
convert_out_name <- function(name, target) {
  base <- sub("[.](csv[.]gz|csv|gz|zsav|sav|dta)$", "", basename(name), ignore.case = TRUE)
  if (!nzchar(base)) base <- "data"
  if (identical(target, "csv_utf8")) return(paste0(base, "_utf8.csv"))
  paste0(base, ".", target)
}

#' 檔案大小的白話寫法：850 B、12.3 KB、4.5 MB
#' @noRd
format_bytes <- function(bytes) {
  vapply(bytes, function(b) {
    # 原文：—
    if (is.na(b)) return("\u2014")
    units <- c("B", "KB", "MB", "GB")
    i <- min(max(floor(log(max(b, 1), 1024)), 0), length(units) - 1)
    digits <- if (i == 0) 0 else 1
    paste(formatC(b / 1024^i, format = "f", digits = digits), units[i + 1])
  }, character(1), USE.NAMES = FALSE)
}


# ── CSV ↔ CSV.GZ：逐段處理，不解析 ──────────────────────────────────────────

#' 開啟輸入檔：CSV.GZ 用 gzfile() 邊讀邊解壓縮
#' @noRd
convert_open_in <- function(path, kind, mode = "rb") {
  if (kind == "csv.gz") gzfile(path, mode) else file(path, mode)
}

#' 開啟輸出檔：CSV.GZ 用 gzfile() 邊寫邊壓縮
#' @noRd
convert_open_out <- function(path, target) {
  if (target == "csv.gz") gzfile(path, "wb") else file(path, "wb")
}

#' 檢查 CSV 開頭的 UTF-16 BOM
#' @noRd
csv_bom_encoding <- function(path, kind) {
  con <- convert_open_in(path, kind, "rb")
  on.exit(close(con))
  head2 <- readBin(con, "raw", 2L)
  if (length(head2) == 2L && identical(head2, KIT_UTF16LE_BOM)) return("UTF-16LE")
  if (length(head2) == 2L && identical(head2, KIT_UTF16BE_BOM)) return("UTF-16BE")
  NA_character_
}

#' 判斷 CSV 編碼（逐段讀，不整個放進記憶體）
#'
#' 依序檢查：UTF-16 BOM → 100% 合法 UTF-8 → 100% 合法 CP950（BIG5）→
#' 100% 合法 BIG5-HKSCS → 100% 合法 GB18030 → 多列容錯判斷（>= 95% 列可解讀，
#' 避免 1–2 個罕見字或壞位元組讓整檔判斷失敗）→ readr::guess_encoding()。
#' 兩者都不是且無法容錯 → NA。只有英數字的檔案算 UTF-8。
#' @noRd
detect_csv_encoding <- function(path, kind) {
  bom_enc <- csv_bom_encoding(path, kind)
  if (!is.na(bom_enc)) return(bom_enc)

  con <- convert_open_in(path, kind, "rb")
  on.exit(close(con))
  n_total <- 0L
  n_non_ascii <- 0L
  n_utf8_ok <- 0L
  n_utf8_na_ok <- 0L
  n_cp950_na_ok <- 0L
  n_hkscs_na_ok <- 0L
  n_gb_na_ok <- 0L
  repeat {
    lines <- readLines(con, n = KIT_CONVERT_CHUNK_LINES, warn = FALSE)
    if (length(lines) == 0) break
    n_total <- n_total + length(lines)
    is_non_ascii <- grepl("[^\x01-\x7f]", lines, useBytes = TRUE)
    u_ok <- validUTF8(lines)
    n_utf8_ok <- n_utf8_ok + sum(u_ok)
    if (any(is_non_ascii)) {
      na_lines <- lines[is_non_ascii]
      n_non_ascii <- n_non_ascii + length(na_lines)
      n_utf8_na_ok <- n_utf8_na_ok + sum(u_ok[is_non_ascii])
      # 只對含非 ASCII 的列做編碼測試，大幅降低大檔記憶體與時間
      n_cp950_na_ok <- n_cp950_na_ok + sum(!is.na(iconv(na_lines, "CP950", "UTF-8")))
      n_hkscs_na_ok <- n_hkscs_na_ok + sum(!is.na(iconv(na_lines, "BIG5-HKSCS", "UTF-8")))
      n_gb_na_ok <- n_gb_na_ok + sum(!is.na(iconv(na_lines, "GB18030", "UTF-8")))
    }
  }
  if (n_total == 0L || n_utf8_ok == n_total) return("UTF-8")
  # 當 CP950 與 GB18030 同時合法（兩者位元組區間重疊），用 ICU 統計判斷是否明顯為 GB18030
  if (n_cp950_na_ok == n_non_ascii || n_hkscs_na_ok == n_non_ascii) {
    if (n_gb_na_ok == n_non_ascii && n_non_ascii >= 1L) {
      guess <- tryCatch({
        gcon <- convert_open_in(path, kind, "rb")
        raw_s <- readBin(gcon, "raw", 65536L)
        close(gcon)
        readr::guess_encoding(raw_s)
      }, error = function(e) NULL)
      if (!is.null(guess) && nrow(guess) > 0 && grepl("^GB", toupper(guess$encoding[1])) &&
          isTRUE(guess$confidence[1] >= 0.7)) {
        return("GB18030")
      }
    }
    return(if (n_cp950_na_ok == n_non_ascii) "BIG5" else "BIG5-HKSCS")
  }
  if (n_gb_na_ok == n_non_ascii) return("GB18030")

  # 多列容錯：真實資料常因 1–2 個罕見字或壞位元組讓嚴格檢查失敗
  if (n_non_ascii >= 2L) {
    n_ascii <- n_total - n_non_ascii
    if ((n_ascii + n_utf8_na_ok) / n_total >= 0.95 && n_utf8_na_ok / n_non_ascii >= 0.8) return("UTF-8")
    if ((n_ascii + n_hkscs_na_ok) / n_total >= 0.95 && n_hkscs_na_ok / n_non_ascii >= 0.8) return("BIG5-HKSCS")
    if ((n_ascii + n_gb_na_ok) / n_total >= 0.95 && n_gb_na_ok / n_non_ascii >= 0.8) return("GB18030")
    guess <- tryCatch({
      gcon <- convert_open_in(path, kind, "rb")
      raw_sample <- readBin(gcon, "raw", 65536L)
      close(gcon)
      readr::guess_encoding(raw_sample)
    }, error = function(e) NULL)
    if (!is.null(guess) && nrow(guess) > 0 && isTRUE(guess$confidence[1] >= 0.6)) {
      enc_g <- toupper(guess$encoding[1])
      if (grepl("BIG5", enc_g)) return("BIG5-HKSCS")
      if (grepl("GB", enc_g)) return("GB18030")
      if (grepl("UTF-16LE", enc_g)) return("UTF-16LE")
      if (grepl("UTF-16BE", enc_g)) return("UTF-16BE")
      if (grepl("SHIFT_JIS", enc_g)) return("Shift_JIS")
    }
  }
  NA_character_
}

#' 逐段複製位元組：CSV ↔ CSV.GZ 只差在壓縮與否，內容一個位元組都不變
#'
#' @param bom 原檔開頭沒有 BOM 時是否補上（UTF-8 檔輸出 .csv 時補，Excel 開中文才不會亂碼）
#' @return 檔案的列數（換行字元數；最後一列沒有換行也算一列）
#' @noRd
stream_copy <- function(path, kind, out, target, bom = FALSE) {
  in_con <- convert_open_in(path, kind)
  on.exit(close(in_con))
  out_con <- convert_open_out(out, target)
  on.exit(close(out_con), add = TRUE)
  n_lines <- 0
  last <- NULL
  first <- TRUE
  repeat {
    chunk <- readBin(in_con, "raw", KIT_CONVERT_CHUNK_BYTES)
    if (length(chunk) == 0) break
    if (first) {
      first <- FALSE
      has_bom <- length(chunk) >= 3 && identical(chunk[1:3], KIT_UTF8_BOM)
      if (bom && !has_bom) writeBin(KIT_UTF8_BOM, out_con)
    }
    n_lines <- n_lines + sum(chunk == as.raw(10L))
    last <- chunk[length(chunk)]
    writeBin(chunk, out_con)
  }
  n_lines + (!is.null(last) && last != as.raw(10L))
}

#' 逐段把指定編碼轉成 UTF-8（支援 CP950 / BIG5-HKSCS / GB18030 / UTF-8 容錯 / UTF-16）
#'
#' @param from_enc 來源編碼（"BIG5" 視為 "CP950"）
#' @param bom 是否在開頭加 BOM（輸出 .csv 時加，Excel 開中文才不會亂碼）
#' @return list(n_lines, n_replaced)
#' @noRd
stream_to_utf8 <- function(path, kind, out, target, from_enc = "CP950", bom = FALSE) {
  iconv_from <- if (identical(from_enc, "BIG5")) "CP950" else from_enc
  out_con <- convert_open_out(out, target)
  on.exit(close(out_con))
  if (bom) writeBin(KIT_UTF8_BOM, out_con)

  if (iconv_from %in% c("UTF-16LE", "UTF-16BE", "UTF-16")) {
    in_con <- convert_open_in(path, kind, "rb")
    on.exit(close(in_con), add = TRUE)
    raw_all <- raw(0)
    repeat {
      chunk <- readBin(in_con, "raw", KIT_CONVERT_CHUNK_BYTES)
      if (length(chunk) == 0) break
      raw_all <- c(raw_all, chunk)
    }
    if (length(raw_all) >= 2L && (identical(raw_all[1:2], KIT_UTF16LE_BOM) || identical(raw_all[1:2], KIT_UTF16BE_BOM))) {
      raw_all <- raw_all[-(1:2)]
    }
    txt <- iconv(list(raw_all), from = iconv_from, to = "UTF-8", sub = "?")
    txt <- gsub("\r\n", "\n", txt, fixed = TRUE)
    txt <- sub("^\ufeff", "", txt, useBytes = TRUE)
    writeBin(charToRaw(txt), out_con)
    n_lines <- length(strsplit(txt, "\n", fixed = TRUE)[[1]])
    return(list(n_lines = n_lines, n_replaced = 0L))
  }

  in_con <- convert_open_in(path, kind, "rb")
  on.exit(close(in_con), add = TRUE)
  n_lines <- 0L
  n_replaced <- 0L
  first <- TRUE
  repeat {
    lines <- readLines(in_con, n = KIT_CONVERT_CHUNK_LINES, warn = FALSE)
    if (length(lines) == 0) break
    if (first) {
      first <- FALSE
      lines[1] <- sub("^\xef\xbb\xbf", "", lines[1], useBytes = TRUE)
    }
    lines <- sub("\r$", "", lines, useBytes = TRUE)
    strict <- iconv(lines, iconv_from, "UTF-8")
    bad <- is.na(strict)
    if (any(bad)) {
      n_replaced <- n_replaced + sum(bad)
      utf8 <- strict
      utf8[bad] <- iconv(lines[bad], iconv_from, "UTF-8", sub = "?")
    } else {
      utf8 <- strict
    }
    writeBin(charToRaw(paste0(utf8, "\n", collapse = "")), out_con)
    n_lines <- n_lines + length(lines)
  }
  list(n_lines = n_lines, n_replaced = n_replaced)
}

#' 逐段把 BIG5 轉成 UTF-8（一次處理一段列，不解析欄位）
#'
#' @param bom 是否在開頭加 BOM（輸出 .csv 時加，Excel 開中文才不會亂碼）
#' @return 檔案的列數
#' @noRd
stream_big5_to_utf8 <- function(path, kind, out, target, bom = FALSE) {
  stream_to_utf8(path, kind, out, target, from_enc = "CP950", bom = bom)$n_lines
}

#' 讀 CSV 的第一列（欄名）算欄數；不讀其他列
#' @noRd
csv_header_ncol <- function(path, kind, encoding) {
  length(csv_header_names(path, kind, encoding))
}

#' 讀 CSV 的第一列（欄名）；支援欄名內含換行的多行引號表頭，不讀其他資料列
#'
#' @param encoding 編碼名稱；NULL 時看表頭是不是合法 UTF-8，不是就當 BIG5-HKSCS
#' @noRd
csv_header_names <- function(path, kind, encoding = NULL) {
  if (identical(encoding, "UTF-16LE") || identical(encoding, "UTF-16BE")) {
    con <- convert_open_in(path, kind, "rb")
    on.exit(close(con))
    raw_head <- readBin(con, "raw", 65536L)
    if (length(raw_head) >= 2L && (identical(raw_head[1:2], KIT_UTF16LE_BOM) || identical(raw_head[1:2], KIT_UTF16BE_BOM))) {
      raw_head <- raw_head[-(1:2)]
    }
    txt <- iconv(list(raw_head), from = encoding, to = "UTF-8", sub = "?")
    raw_lines <- strsplit(gsub("\r\n", "\n", txt, fixed = TRUE), "\n", fixed = TRUE)[[1]]
    header_lines <- character(0)
    n_quotes <- 0L
    for (ln in raw_lines) {
      header_lines <- c(header_lines, ln)
      n_quotes <- n_quotes + lengths(regmatches(ln, gregexpr('"', ln, fixed = TRUE)))
      if (n_quotes %% 2L == 0L || length(header_lines) >= 500L) break
    }
    first <- paste(header_lines, collapse = "\n")
  } else {
    con <- convert_open_in(path, kind, "rb")
    on.exit(close(con))
    header_lines <- character(0)
    n_quotes <- 0L
    repeat {
      ln <- readLines(con, n = 1, warn = FALSE)
      if (length(ln) == 0) break
      ln <- sub("\r$", "", ln, useBytes = TRUE)
      header_lines <- c(header_lines, ln)
      n_quotes <- n_quotes + lengths(regmatches(ln, gregexpr('"', ln, fixed = TRUE, useBytes = TRUE)))
      if (n_quotes %% 2L == 0L || length(header_lines) >= 500L) break
    }
    if (length(header_lines) == 0) return(character(0))
    first <- paste(header_lines, collapse = "\n")
    if (is.null(encoding)) encoding <- if (validUTF8(first)) "UTF-8" else "BIG5-HKSCS"
    if (!is.na(encoding) && !identical(encoding, "UTF-8")) {
      iconv_from <- if (identical(encoding, "BIG5")) "CP950" else encoding
      first <- iconv(first, iconv_from, "UTF-8", sub = "?")
    }
  }
  if (length(first) == 0 || is.na(first)) return(character(0))
  first <- iconv(first, "UTF-8", "UTF-8", sub = "?")
  first <- sub("^\ufeff", "", first, useBytes = TRUE)
  # 用 base::read.csv 解析表頭：避免 vroom/readr 在未閉合引號時觸發 C++ segfault
  tryCatch(
    names(utils::read.csv(text = paste0(first, "\n"), nrows = 0, check.names = FALSE,
                          stringsAsFactors = FALSE)),
    error = function(e) strsplit(strsplit(first, "\n", fixed = TRUE)[[1]][1], ",", fixed = TRUE)[[1]]
  )
}

#' 檢查 CSV 開頭是否已有 UTF-8 BOM
#' @noRd
csv_has_bom <- function(path, kind) {
  con <- convert_open_in(path, kind, "rb")
  on.exit(close(con))
  head3 <- readBin(con, "raw", 3L)
  length(head3) == 3L && identical(head3, KIT_UTF8_BOM)
}

#' CSV ↔ CSV.GZ 與 CSV 修正編碼（轉 UTF-8 含 BOM）
#'
#' UTF-8 檔逐段複製位元組；BIG5 / BIG5-HKSCS / GB18030 / UTF-16 檔轉成 UTF-8。
#' 輸出 .csv / csv_utf8 時開頭補 BOM（原檔已有就不重複加）；編碼無法判斷時照原樣複製（不加 BOM）並提醒。
#' @param source_encoding "auto"（預設自動判斷）或手動指定編碼（如 "CP950"、"BIG5-HKSCS"、"GB18030"、"UTF-8"、"UTF-16LE"）
#' @return list(nrow, ncol, notes, detected_encoding)
#' @noRd
convert_csv_stream <- function(path, kind, out, target, source_encoding = "auto") {
  manual <- !is.null(source_encoding) && nzchar(source_encoding) && !identical(source_encoding, "auto")
  enc <- if (manual) source_encoding else detect_csv_encoding(path, kind)
  want_bom <- target %in% c("csv", "csv_utf8")
  notes <- character(0)
  enc_label <- if (identical(enc, "CP950")) "BIG5" else enc
  non_utf8 <- !is.na(enc) && !identical(enc, "UTF-8")

  if (non_utf8) {
    res <- stream_to_utf8(path, kind, out, target, from_enc = enc, bom = want_bom)
    n_lines <- res$n_lines
    rep_note <- if (res$n_replaced > 0L) {
      # 原文：其中 %s 列有無法辨識的字元，已以「?」取代。
      sprintf("\u5176\u4e2d %s \u5217\u6709\u7121\u6cd5\u8fa8\u8b58\u7684\u5b57\u5143\uff0c\u5df2\u4ee5\u300c?\u300d\u53d6\u4ee3\u3002", kit_num(res$n_replaced))
    } else ""
    notes <- if (identical(target, "csv_utf8")) {
      # 原文：原檔以 %s 編碼解讀，已轉成 UTF-8（含 BOM），Excel 與 R／JASP 開中文都不會亂碼。%s
      sprintf("\u539f\u6a94\u4ee5 %s \u7de8\u78bc\u89e3\u8b80\uff0c\u5df2\u8f49\u6210 UTF-8\uff08\u542b BOM\uff09\uff0cExcel \u8207 R\uff0fJASP \u958b\u4e2d\u6587\u90fd\u4e0d\u6703\u4e82\u78bc\u3002%s",
              enc_label, rep_note)
    } else {
      # 原文：原檔是 %s 編碼，已轉成 UTF-8。%s
      sprintf("\u539f\u6a94\u662f %s \u7de8\u78bc\uff0c\u5df2\u8f49\u6210 UTF-8\u3002%s", enc_label, rep_note)
    }
  } else if (identical(enc, "UTF-8")) {
    had_bom <- if (identical(target, "csv_utf8")) csv_has_bom(path, kind) else FALSE
    # 檢查是否為 100% 合法 UTF-8；若含零星壞位元組則用容錯轉碼清理
    clean_utf8 <- tryCatch({
      ccon <- convert_open_in(path, kind, "rb")
      on.exit(close(ccon), add = TRUE)
      ok <- TRUE
      repeat {
        ls <- readLines(ccon, n = KIT_CONVERT_CHUNK_LINES, warn = FALSE)
        if (length(ls) == 0) break
        if (!all(validUTF8(ls))) { ok <- FALSE; break }
      }
      ok
    }, error = function(e) TRUE)
    if (clean_utf8) {
      n_lines <- stream_copy(path, kind, out, target, bom = want_bom)
      if (identical(target, "csv_utf8")) {
        notes <- if (had_bom) {
          # 原文：原檔已是 UTF-8（含 BOM），Excel 與 R／JASP 開中文都不會亂碼（內容原樣保留）。
          "\u539f\u6a94\u5df2\u662f UTF-8\uff08\u542b BOM\uff09\uff0cExcel \u8207 R\uff0fJASP \u958b\u4e2d\u6587\u90fd\u4e0d\u6703\u4e82\u78bc\uff08\u5167\u5bb9\u539f\u6a23\u4fdd\u7559\uff09\u3002"
        } else {
          # 原文：原檔是 UTF-8（無 BOM），已在開頭補上 BOM，Excel 直接開啟中文不會亂碼。
          "\u539f\u6a94\u662f UTF-8\uff08\u7121 BOM\uff09\uff0c\u5df2\u5728\u958b\u982d\u88dc\u4e0a BOM\uff0cExcel \u76f4\u63a5\u958b\u555f\u4e2d\u6587\u4e0d\u6703\u4e82\u78bc\u3002"
        }
      }
    } else {
      res <- stream_to_utf8(path, kind, out, target, from_enc = "UTF-8", bom = want_bom)
      n_lines <- res$n_lines
      # 原文：原檔為 UTF-8 但含 %s 列無法辨識的位元組，已以「?」取代並輸出含 BOM 的 UTF-8。
      notes <- sprintf("\u539f\u6a94\u70ba UTF-8 \u4f46\u542b %s \u5217\u7121\u6cd5\u8fa8\u8b58\u7684\u4f4d\u5143\u7d44\uff0c\u5df2\u4ee5\u300c?\u300d\u53d6\u4ee3\u4e26\u8f38\u51fa\u542b BOM \u7684 UTF-8\u3002",
                       kit_num(res$n_replaced))
    }
  } else {
    n_lines <- stream_copy(path, kind, out, target, bom = FALSE)
    # 原文：無法判斷編碼（不是 UTF-8 也不是 BIG5），內容照原樣保留，中文可能是亂碼。可改在上方「原檔編碼」手動指定（例如 BIG5-HKSCS 或 GB18030）再試。
    notes <- "\u7121\u6cd5\u5224\u65b7\u7de8\u78bc\uff08\u4e0d\u662f UTF-8 \u4e5f\u4e0d\u662f BIG5\uff09\uff0c\u5167\u5bb9\u7167\u539f\u6a23\u4fdd\u7559\uff0c\u4e2d\u6587\u53ef\u80fd\u662f\u4e82\u78bc\u3002\u53ef\u6539\u5728\u4e0a\u65b9\u300c\u539f\u6a94\u7de8\u78bc\u300d\u624b\u52d5\u6307\u5b9a\uff08\u4f8b\u5982 BIG5-HKSCS \u6216 GB18030\uff09\u518d\u8a66\u3002"
  }
  list(
    nrow = max(n_lines - 1, 0),
    ncol = csv_header_ncol(path, kind, enc),
    notes = notes,
    detected_encoding = enc
  )
}


# ── 與 SAV 有關的轉換：要讀成資料框 ─────────────────────────────────────────

#' 讀成資料框再寫出（輸入或輸出是 SAV、DTA 時）
#'
#' CSV 與 CSV.GZ 用 ① 的讀法（UTF-8／BIG5 自動判斷，以 0 開頭的 ID 保留為文字）；
#' SAV 的 SPSS 自訂遺漏值讀成 NA。DTA 和 SAV 一樣有標籤，轉 CSV 時也寫變項檔。
#' @return list(nrow, ncol, notes, warnings, dict_path, code_cells, code_examples, user_na_cols)
#' @noRd
convert_df <- function(path, name, kind, out, target, labels_as_text = FALSE, dict = NULL) {
  read <- if (kind == "csv.gz") {
    gz_p <- kit_gz_path(path)
    if (!identical(gz_p, path)) on.exit(unlink(gz_p), add = TRUE)
    read_csv_auto(gz_p)
  } else {
    read_data_file(path, name, user_na = kind %in% c("sav", "dta"))
  }
  # 有標籤的檔案（SAV、DTA）
  labelled_in <- kind %in% c("sav", "dta")
  data <- read$data
  # 空檔（沒有任何直欄）：說檔案是空的，不要寫出去之後才說讀不回來
  if (ncol(data) == 0) check_not_empty(data, name)
  notes <- character(0)
  warnings <- character(0)
  dict_out <- NULL
  # SAV 轉 DTA、DTA 轉 SAV：標籤留在轉出來的檔裡，不另外寫變項檔
  keep_labels <- target %in% c("dta", "sav")
  if (labelled_in && !keep_labels) {
    # 變項檔要在自訂遺漏值變成空白之前做，才留得住 na_values
    dict_out <- file.path(dirname(out), convert_dict_name(basename(out)))
    write_kit_csv(sav_dictionary(data), dict_out)
  }
  # 有 SPSS 自訂遺漏值（na_values、na_range）落在資料裡的直欄數：有才說「已變成空白」
  user_na_cols <- if (kind == "sav") convert_user_na_cols(data) else 0L
  if (labelled_in) data <- haven::zap_missing(data)
  # 像遺漏值代碼的格數（9999 這類，或數值標籤寫著「未填答」的值）：這一頁不改它們，只提醒
  code_cells <- count_code_cells(list(data), keywords = parse_na_keywords(kit_na_label_keywords_default()))
  # 提醒裡的「例如 …」用這個檔案裡真的有的代碼（最多 2 個；找不到時 9999）
  code_examples <- if (code_cells > 0) kit_example_missing_codes(data, n = 2) else character(0)
  if (!is.null(dict) && target == "sav") {
    applied <- apply_variables(data, read_variables_file(dict$path, dict$name), dict$name)
    data <- applied$data
    notes <- c(notes, applied$notes)
  }
  # 原文：原檔是 BIG5 編碼，已轉成 UTF-8。
  if (identical(read$encoding, "BIG5")) notes <- "\u539f\u6a94\u662f BIG5 \u7de8\u78bc\uff0c\u5df2\u8f49\u6210 UTF-8\u3002"
  if (identical(read$encoding, "Latin1")) {
    # 原文：無法判斷編碼（不是 UTF-8 也不是 BIG5），中文可能是亂碼。
    notes <- "\u7121\u6cd5\u5224\u65b7\u7de8\u78bc\uff08\u4e0d\u662f UTF-8 \u4e5f\u4e0d\u662f BIG5\uff09\uff0c\u4e2d\u6587\u53ef\u80fd\u662f\u4e82\u78bc\u3002"
  }
  if (labelled_in && !keep_labels) {
    data <- if (labels_as_text) {
      haven::as_factor(data, levels = "default")
    } else {
      haven::zap_labels(data)
    }
    notes <- c(notes, paste0(
      # 原文：標籤存在變項檔  | ，轉回 SAV 時和資料檔一起上傳就能貼回去。
      "\u6a19\u7c64\u5b58\u5728\u8b8a\u9805\u6a94 ", basename(dict_out), "\uff0c\u8f49\u56de SAV \u6642\u548c\u8cc7\u6599\u6a94\u4e00\u8d77\u4e0a\u50b3\u5c31\u80fd\u8cbc\u56de\u53bb\u3002",
      # 和轉 DTA 同一句：有 SPSS 自訂遺漏值落在資料裡才說
      if (user_na_cols > 0) {
        # 原文： 個直欄的 SPSS 自訂遺漏值已變成空白。
        paste0(kit_num(user_na_cols), " \u500b\u76f4\u6b04\u7684 SPSS \u81ea\u8a02\u907a\u6f0f\u503c\u5df2\u8b8a\u6210\u7a7a\u767d\u3002")
      }
    ))
  }
  # CSV 轉 SAV、沒有附變項檔：寫出的 SAV 沒有標籤，說一聲
  if (target == "sav" && !labelled_in && is.null(dict)) {
    # 原文：這個 SAV 沒有標籤（變項標籤、數值標籤）。要標籤的話，把 _variables.csv 或 codebook 和 CSV 一起上傳，再轉一次。
    notes <- c(notes, "\u9019\u500b SAV \u6c92\u6709\u6a19\u7c64\uff08\u8b8a\u9805\u6a19\u7c64\u3001\u6578\u503c\u6a19\u7c64\uff09\u3002\u8981\u6a19\u7c64\u7684\u8a71\uff0c\u628a _variables.csv \u6216 codebook \u548c CSV \u4e00\u8d77\u4e0a\u50b3\uff0c\u518d\u8f49\u4e00\u6b21\u3002")
  }
  if (target == "sav" && kind == "dta") {
    # 原文：變項標籤與數值標籤都留在 SAV 裡。
    notes <- c(notes, "\u8b8a\u9805\u6a19\u7c64\u8207\u6578\u503c\u6a19\u7c64\u90fd\u7559\u5728 SAV \u88e1\u3002")
  }
  if (target == "sav") {
    renamed <- sav_renamed_cols(names(data))
    if (length(renamed) > 0) {
      notes <- c(notes, paste0(
        # 原文：有  |  個直欄名稱不符合 SPSS 規則，已改名：
        "\u6709 ", kit_num(length(renamed)), " \u500b\u76f4\u6b04\u540d\u7a31\u4e0d\u7b26\u5408 SPSS \u898f\u5247\uff0c\u5df2\u6539\u540d\uff1a",
        # 原文：→ | 、 | 。
        paste(paste(names(renamed), "\u2192", renamed), collapse = "\u3001"), "\u3002"
      ))
    }
  }
  if (target == "dta") {
    renamed <- names(data)[dta_safe_names(names(data)) != names(data)]
    if (length(renamed) > 0) {
      notes <- c(notes, paste0(
        # 原文：有  |  個直欄名稱不符合 Stata 規則，已改名：
        "\u6709 ", kit_num(length(renamed)), " \u500b\u76f4\u6b04\u540d\u7a31\u4e0d\u7b26\u5408 Stata \u898f\u5247\uff0c\u5df2\u6539\u540d\uff1a",
        # 原文：→ | 、 | 。
        paste(paste(renamed, "\u2192", dta_safe_names(names(data))[names(data) %in% renamed]), collapse = "\u3001"), "\u3002"
      ))
    }
    if (kind == "sav") {
      # Stata 的數值標籤只能放在數字直欄：文字直欄的數值標籤寫不進去（黃色「完成，但請注意」）
      str_lab <- names(data)[vapply(data, function(x) is.character(x) && !is.null(attr(x, "labels", exact = TRUE)), logical(1))]
      notes <- c(notes, paste0(
        if (length(str_lab) > 0) {
          # 原文：其餘的變項標籤與數值標籤都留在 DTA 裡。
          "\u5176\u9918\u7684\u8b8a\u9805\u6a19\u7c64\u8207\u6578\u503c\u6a19\u7c64\u90fd\u7559\u5728 DTA \u88e1\u3002"
        } else {
          # 原文：變項標籤與數值標籤都留在 DTA 裡。
          "\u8b8a\u9805\u6a19\u7c64\u8207\u6578\u503c\u6a19\u7c64\u90fd\u7559\u5728 DTA \u88e1\u3002"
        },
        if (user_na_cols > 0) {
          # 原文： 個直欄的 SPSS 自訂遺漏值已變成空白。
          paste0(kit_num(user_na_cols), " \u500b\u76f4\u6b04\u7684 SPSS \u81ea\u8a02\u907a\u6f0f\u503c\u5df2\u8b8a\u6210\u7a7a\u767d\u3002")
        }
      ))
      if (length(str_lab) > 0) {
        warnings <- c(warnings, paste0(
          # 原文：文字直欄的數值標籤 Stata 不支援，沒有留下（ | 、 | ）。
          "\u6587\u5b57\u76f4\u6b04\u7684\u6578\u503c\u6a19\u7c64 Stata \u4e0d\u652f\u63f4\uff0c\u6c92\u6709\u7559\u4e0b\uff08", paste(utils::head(str_lab, 5), collapse = "\u3001"),
          if (length(str_lab) > 5) "\u2026", "\uff09\u3002"
        ))
      }
    }
  }
  written <- switch(target,
    csv = write_kit_csv(data, out),
    csv.gz = write_kit_csv_gz(data, out),
    sav = write_kit_sav(data, out),
    dta = write_kit_dta(data, out)
  )
  # SAV 寫完讀不回來而修改了數值標籤時，寫進說明
  if (target == "sav") notes <- c(notes, sav_fix_message(written))
  list(nrow = nrow(data), ncol = ncol(data), notes = notes, warnings = warnings, dict_path = dict_out,
       code_cells = code_cells, code_examples = code_examples, user_na_cols = user_na_cols)
}

#' 有 SPSS 自訂遺漏值（na_values、na_range）落在資料裡的直欄數（讀檔時 user_na = TRUE）
#'
#' 自訂遺漏值的格子 is.na() 是 TRUE、底下的值不是 NA；只設了 na_values 而沒有這種值的直欄不算。
#' @noRd
convert_user_na_cols <- function(data) {
  sum(vapply(data, function(x) {
    if (!inherits(x, "haven_labelled_spss")) return(FALSE)
    any(is.na(x) & !is.na(unclass(x)))
  }, logical(1)))
}


# ── 主函式 ───────────────────────────────────────────────────────────────────

#' 轉換一個檔案
#'
#' CSV ↔ CSV.GZ 逐段處理不解析；有 SAV 的轉換讀成資料框。
#'
#' @param path 上傳檔的暫存路徑
#' @param name 原始檔名
#' @param target 輸出格式："csv"、"csv.gz"、"sav" 或 "dta"（須與原檔格式不同）
#' @param out_dir 輸出資料夾
#' @param labels_as_text SAV 轉 CSV 時，數值標籤是否轉成文字（haven::as_factor()）；
#'   預設保留代碼
#' @param dict CSV 轉 SAV 時的變項檔：list(path, name)；NULL 表示不貼標籤
#' @return list(name, out_name, warnings, out_path, nrow, ncol, size_before, size_after, notes,
#'   code_cells, code_examples, user_na_cols, dict_name, dict_path, in_path, kind, target)；user_na_cols 是 SPSS 自訂遺漏值變成空白的直欄數；code_cells 是像遺漏值代碼的格數（CSV 與 CSV.GZ 互轉時 0）；dict_* 是 SAV 轉 CSV 時一起輸出的變項檔（其他轉換為 NULL）
#' @noRd
convert_file <- function(path, name, target, out_dir, labels_as_text = FALSE, dict = NULL,
                         source_encoding = "auto") {
  kind <- convert_kind(name)
  if (is.na(kind)) {
    kit_abort(
      # 原文：無法轉換  | ：只支援 CSV（.csv）、CSV.GZ（.csv.gz、.gz）、SPSS（.sav）與 Stata（.dta）檔。
      "\u7121\u6cd5\u8f49\u63db ", name, "\uff1a\u53ea\u652f\u63f4 CSV\uff08.csv\uff09\u3001CSV.GZ\uff08.csv.gz\u3001.gz\uff09\u3001SPSS\uff08.sav\uff09\u8207 Stata\uff08.dta\uff09\u6a94\u3002",
      if (grepl("[.]xlsx?$", tolower(name))) {
        # 原文：Excel 檔請先在 Excel 用「另存新檔 → CSV UTF-8（逗號分隔）」存成 CSV。
        "Excel \u6a94\u8acb\u5148\u5728 Excel \u7528\u300c\u53e6\u5b58\u65b0\u6a94 \u2192 CSV UTF-8\uff08\u9017\u865f\u5206\u9694\uff09\u300d\u5b58\u6210 CSV\u3002"
      }
    )
  }
  if (!target %in% convert_targets(kind)) {
    # 原文：請選擇和原檔不同的格式。
    kit_abort("\u8acb\u9078\u64c7\u548c\u539f\u6a94\u4e0d\u540c\u7684\u683c\u5f0f\u3002")
  }
  out_name <- convert_out_name(name, target)
  out <- file.path(out_dir, out_name)
  info <- if (kind %in% c("csv", "csv.gz") && !target %in% c("sav", "dta")) {
    convert_csv_stream(path, kind, out, target, source_encoding = source_encoding)
  } else {
    convert_df(path, name, kind, out, target, labels_as_text, dict)
  }
  list(
    name = name,
    out_name = out_name,
    warnings = c(convert_shape_warnings(info$nrow, info$ncol), info$warnings),
    out_path = out,
    nrow = info$nrow,
    ncol = info$ncol,
    size_before = file.size(path),
    size_after = file.size(out),
    notes = info$notes,
    code_cells = info$code_cells %||% 0L,
    code_examples = info$code_examples %||% character(0),
    user_na_cols = info$user_na_cols %||% 0L,
    dict_name = if (!is.null(info$dict_path)) basename(info$dict_path),
    dict_path = info$dict_path,
    in_path = path,
    kind = kind,
    target = target
  )
}

#' codebook 的檔名：w1.sav → w1_codebook.csv
#' @noRd
convert_codebook_name <- function(out_name) {
  paste0(sub("[.](csv[.]gz|csv|gz|zsav|sav|dta)$", "", out_name, ignore.case = TRUE), "_codebook.csv")
}

#' 寫出這次轉換的 codebook（資料字典，codebook_table()）
#'
#' 有標籤的那一份檔案：轉成 SAV、DTA 時讀轉出來的檔；其他讀上傳的檔（SAV 用 user_na = TRUE，
#' 自訂遺漏值才看得到）。
#' @param res convert_file() 的結果
#' @param file 寫到哪裡
#' @noRd
convert_write_codebook <- function(res, file) {
  data <- if (identical(res$target, "dta")) {
    haven::read_dta(res$out_path)
  } else if (identical(res$target, "sav")) {
    read_data_file(res$out_path, res$out_name, user_na = TRUE)$data
  } else if (identical(res$kind, "csv.gz")) {
    gz_p <- kit_gz_path(res$in_path)
    if (!identical(gz_p, res$in_path)) on.exit(unlink(gz_p), add = TRUE)
    read_csv_auto(gz_p)$data
  } else {
    read_data_file(res$in_path, res$name, user_na = TRUE)$data
  }
  write_kit_csv(codebook_table(data), file)
}

#' 上傳的檔案直接寫 codebook（不用轉換）
#' @param path 上傳檔的暫存路徑
#' @param name 原始檔名
#' @param file 寫到哪裡
#' @noRd
convert_upload_codebook <- function(path, name, file) {
  convert_write_codebook(list(target = NA_character_, kind = convert_kind(name), in_path = path, name = name), file)
}

#' 檔案看起來不像資料檔：沒有資料橫列，或只有 1 個直欄（例如只寫了一行字的 CSV）
#' @return 一句提醒（沒有問題時 character(0)）
#' @noRd
convert_shape_warnings <- function(nrow, ncol) {
  no_rows <- isTRUE(nrow == 0)
  one_col <- isTRUE(ncol <= 1)
  if (!no_rows && !one_col) return(character(0))
  paste0(
    # 原文：這個檔案
    "\u9019\u500b\u6a94\u6848",
    # 原文：只有  |  個直欄
    if (one_col) paste0("\u53ea\u6709 ", kit_num(ncol), " \u500b\u76f4\u6b04"),
    # 原文：、
    if (one_col && no_rows) "\u3001",
    # 原文：沒有資料橫列（只有直欄名稱那一列）
    if (no_rows) "\u6c92\u6709\u8cc7\u6599\u6a6b\u5217\uff08\u53ea\u6709\u76f4\u6b04\u540d\u7a31\u90a3\u4e00\u5217\uff09",
    # 原文：，看起來不像資料檔。請確認選對了檔案；CSV 的第一個橫列要是直欄名稱，直欄之間用逗號分開。
    "\uff0c\u770b\u8d77\u4f86\u4e0d\u50cf\u8cc7\u6599\u6a94\u3002\u8acb\u78ba\u8a8d\u9078\u5c0d\u4e86\u6a94\u6848\uff1bCSV \u7684\u7b2c\u4e00\u500b\u6a6b\u5217\u8981\u662f\u76f4\u6b04\u540d\u7a31\uff0c\u76f4\u6b04\u4e4b\u9593\u7528\u9017\u865f\u5206\u958b\u3002"
  )
}

#' 結果表：檔案、轉成、列 × 欄、原始大小、轉換後大小（提醒另外顯示在狀態訊息）
#' @noRd
convert_summary_table <- function(res) {
  tibble::tibble(
    # 原文：檔案
    "\u6a94\u6848" = res$name,
    # 原文：轉成
    "\u8f49\u6210" = res$out_name,
    # 原文：橫列 × 直欄
    "\u6a6b\u5217 \u00d7 \u76f4\u6b04" = kit_dims(res$nrow, res$ncol),
    # 原文：原始大小
    "\u539f\u59cb\u5927\u5c0f" = format_bytes(res$size_before),
    # 原文：轉換後大小
    "\u8f49\u63db\u5f8c\u5927\u5c0f" = format_bytes(res$size_after)
  )
}

#' 轉換後前幾列預覽（讓使用者立刻確認中文已無亂碼；一律轉合法 UTF-8 避免 xtable 崩潰）
#' @noRd
convert_preview_table <- function(path, n = 3L, max_cols = 8L) {
  tryCatch({
    df <- suppressWarnings(readr::read_csv(
      path, n_max = n, show_col_types = FALSE,
      col_types = readr::cols(.default = readr::col_character()),
      name_repair = "unique", num_threads = 1
    ))
    if (ncol(df) > max_cols) df <- df[, seq_len(max_cols), drop = FALSE]
    names(df) <- iconv(names(df), from = "UTF-8", to = "UTF-8", sub = "?")
    for (i in seq_along(df)) {
      df[[i]] <- iconv(as.character(df[[i]]), from = "UTF-8", to = "UTF-8", sub = "?")
    }
    df
  }, error = function(e) NULL)
}
