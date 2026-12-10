# 讀檔、預覽與匯出

#' 讀取 CSV 或 SAV
#'
#' CSV 自動判斷編碼（UTF-8 → CP950/BIG5 → Latin1）；SAV 保留變項與數值標籤。
#' SAV 沒有標明編碼、中文讀成亂碼時（舊版 SPSS 存的 BIG5 檔），自動改用 CP950 重讀。
#' 讀不了的檔案會以白話中文錯誤訊息 kit_abort()，由呼叫端顯示給使用者。
#'
#' @param path 檔案路徑
#' @param name 原始檔名（用來判斷副檔名）
#' @param sav_encoding SAV 的編碼："auto"（依檔案標示，亂碼時改用 BIG5）、
#'   "file"（只依檔案標示）或 "CP950"（一律用 BIG5）
#' @param user_na SAV／DTA 的使用者自訂遺漏值（例如 99 = 拒答）：FALSE（預設）讀進來就是空白（NA）；
#'   TRUE 保留原來的值與遺漏值設定（haven 的 labelled_spss），到「遺漏值處理」再決定要不要轉成空白，
#'   匯出 SAV 時也會留著
#' @return list(data, encoding, n_problems)（SAV 另有 user_na_cols：自訂遺漏值讀進來時已變成空白的直欄數）；encoding 為 "UTF-8"、"BIG5"、
#'   "Latin1"（可能是亂碼）或 NA（SAV、Excel、Stata 依檔案標示讀取）
#' @noRd
read_data_file <- function(path, name, sav_encoding = "auto", user_na = FALSE) {
  ext <- tolower(tools::file_ext(name))
  if (ext == "csv") {
    return(read_csv_auto(path))
  }
  if (ext %in% c("xlsx", "xls")) {
    return(read_excel_first(path, name))
  }
  if (ext == "dta") {
    data <- tryCatch(
      haven::read_dta(path),
      error = function(e) {
        # 原文：無法讀取  | ：檔案可能已損壞，或不是 Stata 檔。請用 Stata 開啟確認後重新存檔再上傳。
        kit_abort("\u7121\u6cd5\u8b80\u53d6 ", name, "\uff1a\u6a94\u6848\u53ef\u80fd\u5df2\u640d\u58de\uff0c\u6216\u4e0d\u662f Stata \u6a94\u3002\u8acb\u7528 Stata \u958b\u555f\u78ba\u8a8d\u5f8c\u91cd\u65b0\u5b58\u6a94\u518d\u4e0a\u50b3\u3002")
      }
    )
    if (!isTRUE(user_na)) data <- haven::zap_missing(data)
    return(list(data = kit_fix_utf8_df(data), encoding = NA_character_, n_problems = 0L))
  }
  if (ext %in% c("sav", "zsav")) {
    # 不保留自訂遺漏值時，先用 user_na = TRUE 讀，數一數有幾個直欄的自訂遺漏值落在資料裡
    # （convert_user_na_cols()），畫面上才說得出「讀進來時已變成空白」；有自訂遺漏值設定時
    # 再用 user_na = FALSE 讀一次（zap_missing() 留下的欄 class 和直接讀的不一樣）
    read_sav_raw <- function(encoding) {
      if (isTRUE(user_na)) return(haven::read_sav(path, encoding = encoding, user_na = TRUE))
      d <- haven::read_sav(path, encoding = encoding, user_na = TRUE)
      if (!any(vapply(d, inherits, logical(1), what = "haven_labelled_spss"))) {
        attr(d, "kit_user_na_cols") <- 0L
        return(d)
      }
      n <- convert_user_na_cols(d)
      rm(d)
      gc(FALSE)
      d <- haven::read_sav(path, encoding = encoding, user_na = FALSE)
      attr(d, "kit_user_na_cols") <- as.integer(n)
      d
    }
    read_sav_as <- function(encoding) {
      tryCatch(
        read_sav_raw(encoding),
        error = function(e) {
          kit_abort(
            # 原文：無法讀取  | ：檔案可能已損壞，或不是 SPSS 檔。
            "\u7121\u6cd5\u8b80\u53d6 ", name, "\uff1a\u6a94\u6848\u53ef\u80fd\u5df2\u640d\u58de\uff0c\u6216\u4e0d\u662f SPSS \u6a94\u3002",
            # 原文：請用 SPSS 開啟確認後重新存檔再上傳。
            "\u8acb\u7528 SPSS \u958b\u555f\u78ba\u8a8d\u5f8c\u91cd\u65b0\u5b58\u6a94\u518d\u4e0a\u50b3\u3002"
          )
        }
      )
    }
    encoding <- NA_character_
    if (identical(sav_encoding, "CP950")) {
      data <- read_sav_as("CP950")
      encoding <- "BIG5"
    } else {
      data <- read_sav_as(NULL)
      if (!identical(sav_encoding, "file") &&
            looks_like_big5_mojibake(sav_text_sample(data))) {
        alt <- tryCatch(read_sav_raw("CP950"), error = function(e) NULL)
        if (!is.null(alt) && looks_like_chinese(sav_text_sample(alt))) {
          data <- alt
          encoding <- "BIG5"
        }
      }
    }
    user_na_cols <- as.integer(attr(data, "kit_user_na_cols") %||% 0L)
    attr(data, "kit_user_na_cols") <- NULL
    return(list(
      # haven 不讀測量水準（名義、次序、尺度）：自己從表頭讀，掛在每一欄（R/sav_measure.R）
      data = sav_attach_measures(kit_fix_utf8_df(data), path),
      encoding = encoding,
      n_problems = 0L,
      # 自訂遺漏值落在資料裡、讀進來時已變成空白的直欄數（保留自訂遺漏值時 0）
      user_na_cols = user_na_cols
    ))
  }
  kit_abort(
    # 原文：無法讀取  | ：目前只支援 CSV、Excel（.xlsx）、SPSS（.sav）與 Stata（.dta）檔。
    "\u7121\u6cd5\u8b80\u53d6 ", name, "\uff1a\u76ee\u524d\u53ea\u652f\u63f4 CSV\u3001Excel\uff08.xlsx\uff09\u3001SPSS\uff08.sav\uff09\u8207 Stata\uff08.dta\uff09\u6a94\u3002",
    if (ext == "gz") {
      # 原文：壓縮過的 CSV（.csv.gz）請先到「檔案格式轉換」解壓縮成 .csv 再上傳。
      "\u58d3\u7e2e\u904e\u7684 CSV\uff08.csv.gz\uff09\u8acb\u5148\u5230\u300c\u6a94\u6848\u683c\u5f0f\u8f49\u63db\u300d\u89e3\u58d3\u7e2e\u6210 .csv \u518d\u4e0a\u50b3\u3002"
    }
  )
}

#' 讀 Excel 的第 1 個工作表（欄位型別以全部列判斷）
#'
#' 有好幾個工作表時只讀第 1 個，提醒使用者；第 1 列當欄名。
#' @noRd
read_excel_first <- function(path, name) {
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) {
    # 原文：無法讀取  | ：檔案可能已損壞，或不是 Excel 檔。請用 Excel 開啟確認後重新存檔再上傳。
    kit_abort("\u7121\u6cd5\u8b80\u53d6 ", name, "\uff1a\u6a94\u6848\u53ef\u80fd\u5df2\u640d\u58de\uff0c\u6216\u4e0d\u662f Excel \u6a94\u3002\u8acb\u7528 Excel \u958b\u555f\u78ba\u8a8d\u5f8c\u91cd\u65b0\u5b58\u6a94\u518d\u4e0a\u50b3\u3002")
  })
  orig <- NULL
  data <- readxl::read_excel(path, sheet = 1, guess_max = 1e6, .name_repair = function(nms) {
    orig <<- nms
    vctrs::vec_as_names(nms, repair = "unique", quiet = TRUE)
  })
  # 沒有名稱的空欄拿掉、重複或空白的欄名記下改成什麼（fix_blank_names()）
  fixed <- fix_blank_names(kit_fix_utf8_df(data), orig)
  list(
    data = fixed$data,
    encoding = NA_character_,
    n_problems = 0L,
    sheets = sheets,
    renamed = fixed$renamed,
    dropped_cols = fixed$dropped
  )
}

#' 匯出 Stata（.dta）：變項標籤、數值標籤、使用者自訂遺漏值都留著
#'
#' Stata 的欄名只能有字母（中文也可以）、數字、底線，最多 32 個字元；不合的自動改名（dta_safe_names()）。
#' 寫 Stata 15 格式（version = 15）：欄名、標籤都是 UTF-8，中文欄名讀回來不變。
#' @noRd
write_kit_dta <- function(df, file) {
  df <- kit_fix_utf8_df(df)
  names(df) <- dta_safe_names(names(df))
  # Stata 的數值標籤只能掛在整數上；文字欄的數值標籤拿掉
  for (col in names(df)) {
    x <- df[[col]]
    if (is.character(x) && !is.null(attr(x, "labels", exact = TRUE))) df[[col]] <- haven::zap_labels(x)
  }
  haven::write_dta(df, file, version = 15)
  invisible(file)
}

#' Codebook（資料字典）：每個欄位一列
#'
#' 欄位、變項標籤、型別、數值標籤（「1 = 是；2 = 否」）、使用者自訂遺漏值、有效筆數、遺漏筆數、
#' 不同的值有幾個、最小值、最大值。串接、疊加後的標籤都留著，所以可以拿來核對各波的設定。
#' 最後一欄「疑似遺漏值代碼」：還沒做遺漏值處理時，資料裡等於預設代碼（8888、9999…）或
#' 數值標籤標成遺漏（「9999 未填答」）的值，目前算在有效筆數、最小值、最大值裡（ID 直欄不看）。
#' @param codes 預設的遺漏值代碼；keywords 數值標籤裡表示遺漏的字（kit_na_label_keywords_default()）
#' @noRd
codebook_table <- function(df,
                           codes = parse_na_codes(kit_na_codes_default())$codes,
                           keywords = parse_na_keywords(kit_na_label_keywords_default())) {
  id_cols <- guess_id_cols(names(df))
  # 串接的結果：各直欄有幾個橫列是「這一波沒來」（wave_absent_counts()）；
  # 不是串接的結果時沒有這個屬性，codebook 照舊
  absent_n <- attr(df, "kit_absent_n", exact = TRUE)
  if (length(absent_n) == 0 || is.null(names(absent_n))) absent_n <- NULL
  # 「有來但沒填」怎麼算，要看資料做過遺漏值處理沒有：
  # 做過（mod_join_server() 標上 kit_na_processed）：換成空白的代碼（含 8888 不適用）都算「沒填」；
  # 沒做過、資料裡還有像遺漏值代碼的值：代碼算成有效值，另外一欄數有來、填代碼的格數
  processed <- isTRUE(attr(df, "kit_na_processed", exact = TRUE))
  code_n <- if (!is.null(absent_n) && !processed) {
    vapply(names(df), function(col) {
      if (col %in% id_cols || !col %in% names(absent_n)) return(0)
      x <- df[[col]]
      raw <- if (haven::is.labelled(x)) as.vector(unclass(x)) else x
      sum(codebook_na_like_counts(x, raw, is.na(x), codes, keywords)$n)
    }, numeric(1))
  }
  has_codes <- any(code_n > 0)
  blank_col <- if (processed) {
    # 原文：其中有來但沒填（含換成空白的代碼，例如不適用）
    "\u5176\u4e2d\u6709\u4f86\u4f46\u6c92\u586b\uff08\u542b\u63db\u6210\u7a7a\u767d\u7684\u4ee3\u78bc\uff0c\u4f8b\u5982\u4e0d\u9069\u7528\uff09"
  } else if (has_codes) {
    # 原文：其中有來但沒填（不含代碼）
    "\u5176\u4e2d\u6709\u4f86\u4f46\u6c92\u586b\uff08\u4e0d\u542b\u4ee3\u78bc\uff09"
  } else {
    # 原文：其中有來但沒填
    "\u5176\u4e2d\u6709\u4f86\u4f46\u6c92\u586b"
  }
  # 每一欄的值先各自算成向量，最後組成一個 tibble（一欄一個 tibble 再 bind_rows：300 欄要 1–2 秒）
  cols <- names(df)
  per_col <- function(f, type) vapply(df, f, type, USE.NAMES = FALSE)
  raw_of <- function(x) if (haven::is.labelled(x)) as.vector(unclass(x)) else x
  is_date <- function(x) inherits(x, c("Date", "POSIXt"))
  n_missing <- per_col(function(x) sum(is.na(x)), integer(1))
  num <- per_col(function(x) is.numeric(raw_of(x)) && !is_date(x), logical(1))
  logi <- per_col(function(x) is.logical(raw_of(x)), logical(1))
  out <- tibble::tibble(
    # 原文：欄位
    "\u6b04\u4f4d" = cols,
    # 原文：變項標籤
    "\u8b8a\u9805\u6a19\u7c64" = per_col(function(x) as.character(attr(x, "label", exact = TRUE) %||% "")[1], character(1)),
    # 原文：日期 | 數字 | 是非 | 文字
    "\u578b\u5225" = ifelse(per_col(is_date, logical(1)), "\u65e5\u671f",
                         ifelse(num, "\u6578\u5b57", ifelse(logi, "\u662f\u975e", "\u6587\u5b57"))),
    # SPSS 的測量水準（讀 SAV 時記下的；其他檔案是空白）
    # 原文：測量水準
    "\u6e2c\u91cf\u6c34\u6e96" = per_col(function(x) {
      m <- col_measure_out(x)
      if (is.na(m)) "" else SAV_MEASURE_ZH[[m]]
    }, character(1)),
    # 原文：數值標籤
    "\u6578\u503c\u6a19\u7c64" = per_col(function(x) {
      labels <- attr(x, "labels", exact = TRUE)
      if (length(labels) == 0) return("")
      # 原文：；
      paste(paste(num_to_text(unclass(labels)), "=", names(labels)), collapse = "\uff1b")
    }, character(1)),
    # 原文：使用者自訂遺漏值
    "\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c" = per_col(function(x) {
      na_values <- attr(x, "na_values", exact = TRUE)
      na_range <- attr(x, "na_range", exact = TRUE)
      paste(c(
        # 原文：、
        if (length(na_values) > 0) paste(num_to_text(na_values), collapse = "\u3001"),
        # 原文：～
        if (length(na_range) == 2) paste0(num_to_text(na_range[1]), "\uff5e", num_to_text(na_range[2]))
      # 原文：、
      ), collapse = "\u3001")
    }, character(1)),
    # 原文：有效筆數
    "\u6709\u6548\u7b46\u6578" = nrow(df) - n_missing,
    # 原文：遺漏筆數
    "\u907a\u6f0f\u7b46\u6578" = n_missing
  )
  # 串接的結果：遺漏筆數拆成「這一波沒來」和「有來但沒填」（學生常把沒來的人當成沒填答）；
  # 不屬於某一波的直欄（ID、合成一欄的性別）兩欄都空白
  if (!is.null(absent_n)) {
    in_wave <- cols %in% names(absent_n)
    n_absent <- rep(NA_integer_, length(cols))
    n_absent[in_wave] <- as.integer(pmin(as.numeric(absent_n[cols[in_wave]]), n_missing[in_wave]))
    # 原文：其中這一波沒來
    out[["\u5176\u4e2d\u9019\u4e00\u6ce2\u6c92\u4f86"]] <- n_absent
    out[[blank_col]] <- as.integer(n_missing - n_absent)
    # 還沒做遺漏值處理：有來、填的是遺漏值代碼（9999 未填答…）的格數，和「疑似遺漏值代碼」同一套算法
    if (has_codes) {
      # 原文：有來但填遺漏值代碼（目前算成有效值）
      out[["\u6709\u4f86\u4f46\u586b\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u76ee\u524d\u7b97\u6210\u6709\u6548\u503c\uff09"]] <-
        ifelse(is.na(n_absent), NA_integer_, as.integer(unname(code_n)))
    }
  }
  # 原文：不同的值
  out[["\u4e0d\u540c\u7684\u503c"]] <- per_col(function(x) {
    raw <- raw_of(x)
    length(unique(raw[!is.na(x)]))
  }, integer(1))
  min_max <- function(f) function(x) {
    raw <- raw_of(x)
    if (!is.numeric(raw) || is_date(x)) return("")
    v <- raw[!is.na(x)]
    if (length(v) == 0) "" else num_to_text(f(v))
  }
  # 原文：最小值
  out[["\u6700\u5c0f\u503c"]] <- per_col(min_max(min), character(1))
  # 原文：最大值
  out[["\u6700\u5927\u503c"]] <- per_col(min_max(max), character(1))
  # 原文：疑似遺漏值代碼
  out[["\u7591\u4f3c\u907a\u6f0f\u503c\u4ee3\u78bc"]] <- vapply(seq_along(cols), function(i) {
    if (cols[i] %in% id_cols) return("")
    x <- df[[i]]
    codebook_na_like(x, raw_of(x), is.na(x), codes, keywords)
  }, character(1))
  out
}

#' Codebook 的「疑似遺漏值代碼」：還算在有效值裡、像遺漏值代碼的值和格數
#'
#' 數字直欄等於預設代碼的值，加上數值標籤標成遺漏的值（label_na_codes_of()）。
#' 已經是 NA 或 SPSS 使用者自訂遺漏值的不算。
#' @return 「8888 不適用（3 格）、9999（5 格）：目前算成有效值」；沒有時 ""
#' @noRd
codebook_na_like <- function(x, raw, missing, codes, keywords) {
  found <- codebook_na_like_counts(x, raw, missing, codes, keywords)
  cand <- found$cand
  n <- found$n
  by_label <- found$by_label
  if (length(cand) == 0) return("")
  ord <- order(cand)
  cand <- cand[ord]
  n <- n[ord]
  label_of <- if (length(by_label) > 0) {
    names(by_label)[match(as.character(cand), as.character(unname(by_label)))]
  } else {
    rep(NA_character_, length(cand))
  }
  all_labels <- attr(x, "labels", exact = TRUE)
  if (length(all_labels) > 0) {
    other <- names(all_labels)[match(as.character(cand), as.character(unname(unclass(all_labels))))]
    label_of <- ifelse(is.na(label_of), other, label_of)
  }
  value <- if (is.numeric(cand)) num_to_text(cand) else cand
  text <- ifelse(is.na(label_of) | !nzchar(trimws(label_of %||% "")), value, paste(value, trimws(label_of)))
  # 原文：（ |  格） | 、 | ：目前算成有效值
  paste0(paste0(text, "\uff08", kit_num(n), " \u683c\uff09", collapse = "\u3001"), "\uff1a\u76ee\u524d\u7b97\u6210\u6709\u6548\u503c")
}

#' 還算在有效值裡、像遺漏值代碼的值和各自的格數（codebook_na_like() 和「有來但填遺漏值代碼」共用）
#' @return list(cand, n, by_label)：沒有時 cand、n 是空的
#' @noRd
codebook_na_like_counts <- function(x, raw, missing, codes, keywords) {
  by_label <- tryCatch(label_na_codes_of(x, keywords), error = function(e) NULL)
  none <- list(cand = numeric(0), n = numeric(0), by_label = by_label)
  valid <- raw[!missing]
  if (length(valid) == 0) return(none)
  if (is.numeric(valid)) {
    cand <- unique(c(if (inherits(x, c("Date", "POSIXt"))) numeric(0) else codes,
                     if (is.numeric(by_label)) by_label))
    valid <- as.numeric(valid)
  } else if (is.character(valid) && length(by_label) > 0 && !is.numeric(by_label)) {
    cand <- unique(trimws(as.character(by_label)))
    valid <- trimws(valid)
  } else {
    return(none)
  }
  n <- vapply(cand, function(v) sum(valid == v, na.rm = TRUE), numeric(1))
  list(cand = cand[n > 0], n = unname(n[n > 0]), by_label = by_label)
}

#' Stata 合法的欄名：字母（任何文字，例如中文）或底線開頭，只有字母、0–9 與底線，最多 32 字元，不重複
#'
#' Stata 14 以後的檔案用 UTF-8 存欄名，中文欄名可以照原樣留著（write_kit_dta() 寫 version = 15）；
#' 空白、標點、全形數字換成底線。
#' @noRd
dta_safe_names <- function(cols) {
  cols <- enc2utf8(as.character(cols))
  new <- gsub("[^\\p{L}0-9_]", "_", cols, perl = TRUE)
  new <- ifelse(grepl("^[\\p{L}_]", new, perl = TRUE), new, paste0("v_", new))
  new <- substr(new, 1, 32)
  make.unique(new, sep = "_")
}

#' 空檔、只有表頭的檔給白話錯誤（① 上傳用；不要默默變成 0 列的資料）
#' @noRd
check_not_empty <- function(df, name) {
  if (ncol(df) == 0) {
    # 原文：無法讀取  | ：檔案是空的（沒有任何直欄）。請確認選對檔案。
    kit_abort("\u7121\u6cd5\u8b80\u53d6 ", name, "\uff1a\u6a94\u6848\u662f\u7a7a\u7684\uff08\u6c92\u6709\u4efb\u4f55\u76f4\u6b04\uff09\u3002\u8acb\u78ba\u8a8d\u9078\u5c0d\u6a94\u6848\u3002")
  }
  if (nrow(df) == 0) {
    kit_abort(
      # 原文：無法讀取  | ：檔案只有直欄名稱，沒有任何資料橫列（0 橫列）。
      "\u7121\u6cd5\u8b80\u53d6 ", name, "\uff1a\u6a94\u6848\u53ea\u6709\u76f4\u6b04\u540d\u7a31\uff0c\u6c92\u6709\u4efb\u4f55\u8cc7\u6599\u6a6b\u5217\uff080 \u6a6b\u5217\uff09\u3002",
      # 原文：請確認匯出時有包含資料。
      "\u8acb\u78ba\u8a8d\u532f\u51fa\u6642\u6709\u5305\u542b\u8cc7\u6599\u3002"
    )
  }
  invisible(TRUE)
}

#' SAV 中用來判斷編碼的文字：欄名、變項標籤、數值標籤、文字欄前 200 個值
#' @noRd
sav_text_sample <- function(df, n = 200L) {
  text <- c(names(df), unlist(lapply(df, function(x) {
    c(
      attr(x, "label", exact = TRUE),
      names(attr(x, "labels", exact = TRUE)),
      if (is.character(x)) utils::head(x[!is.na(x)], n)
    )
  }), use.names = FALSE))
  text[!is.na(text)]
}

count_matches <- function(text, pattern) {
  # (*UTF)：文字全是 ASCII 時 PCRE 不會自動切到 UTF-8 模式，\\x{9FFF} 會變成不合法
  hits <- gregexpr(paste0("(*UTF)", pattern), text, perl = TRUE)
  sum(vapply(hits, function(h) sum(h > 0), integer(1)))
}

#' 看起來是被當成 Latin1 解讀的 BIG5（例如「¼Ë¥»¬y¤ô¥N½X」）
#'
#' BIG5 每個中文字是 2 個位元組，被當成 Latin1 時會變成成串的 U+0080–U+00FF 字元；
#' 歐洲語言的 ä、é 則是零星夾在英文字母中間。不是合法 UTF-8 的文字也算可疑。
#' @noRd
looks_like_big5_mojibake <- function(text) {
  if (length(text) == 0) return(FALSE)
  if (any(!validUTF8(text))) return(TRUE)
  if (count_matches(text, "[\\x{3400}-\\x{9FFF}]") > 0) return(FALSE)
  high <- count_matches(text, "[\\x{80}-\\x{FF}]")
  if (high < 4) return(FALSE)
  paired <- 2 * count_matches(text, "[\\x{80}-\\x{FF}]{2}")
  letters <- count_matches(text, "[A-Za-z]")
  paired / high >= 0.3 && high / (high + letters) >= 0.3
}

#' 非 ASCII 的字大多是中文字或全形標點
#' @noRd
looks_like_chinese <- function(text) {
  text <- text[validUTF8(text)]
  non_ascii <- count_matches(text, "[^\\x{00}-\\x{7F}]")
  cjk <- count_matches(
    text, "[\\x{3000}-\\x{303F}\\x{3400}-\\x{9FFF}\\x{FF00}-\\x{FFEF}]"
  )
  cjk >= 2 && cjk / non_ascii >= 0.8
}

#' 預覽用：轉成方便閱讀的文字
#'
#' 整數不顯示小數點、標籤欄顯示「值 標籤」、日期顯示 yyyy-mm-dd。
#' @noRd
df_for_display <- function(df, n = NULL) {
  if (!is.null(n)) df <- utils::head(df, n)
  out <- lapply(df, function(x) {
    if (haven::is.labelled(x) && length(attr(x, "labels", exact = TRUE)) > 0) {
      return(as.character(haven::as_factor(x, levels = "both")))
    }
    if (haven::is.labelled(x)) x <- as.vector(unclass(x))
    if (inherits(x, c("Date", "POSIXt", "hms"))) return(format(x))
    if (is.numeric(x)) return(as.character(round(x, 4)))
    as.character(x)
  })
  tibble::as_tibble(out)
}

#' 匯出用：將 key 欄位移到最前
#' @noRd
reorder_key_first <- function(df, key_cols) {
  key_cols <- intersect(key_cols, names(df))
  if (length(key_cols) == 0) return(df)
  df[, c(key_cols, setdiff(names(df), key_cols)), drop = FALSE]
}

#' 匯出 CSV：遺漏值一律寫成空白儲存格（SPSS／Excel 才不會把數值欄當成文字）
#' @noRd
write_kit_csv <- function(df, file) {
  readr::write_excel_csv(kit_fix_utf8_df(df), file, na = "")
}

#' 匯出壓縮過的 CSV（.csv.gz）：遺漏值寫成空白；kitsUI 等工具可直接讀
#'
#' readr 看路徑結尾決定要不要壓縮，所以先寫到 .csv.gz 結尾的暫存檔再複製。
#' @noRd
write_kit_csv_gz <- function(df, file) {
  tmp <- tempfile(fileext = ".csv.gz")
  on.exit(unlink(tmp), add = TRUE)
  readr::write_csv(kit_fix_utf8_df(df), tmp, na = "")
  file.copy(tmp, file, overwrite = TRUE)
  invisible(file)
}

#' 匯出 SAV：不合法的 SPSS 變項名稱自動改名；寫完讀回來驗證
#'
#' 文字欄的數值標籤先去掉控制字元與前後空白（例如值是「99 + 78 個空白 + 控制字元」），
#' 再寫出。haven 2.5 寫這種標籤時，寫出的檔自己讀不回來；haven 2.6 寫得出來，
#' 但兩版寫出的檔要一樣，所以一律先清理。寫完先用 read_sav() 讀表頭；讀不回來就依序：
#' - 移除文字欄的數值標籤（step 2）；
#' - 移除所有數值標籤（step 3）；
#' 每一步重寫一次，讀得回來就停。
#'
#' @return invisible(list(fixed = 被修改數值標籤的欄（原欄名）, step = 0–3))；
#'   step 1 是只做了第一步的清理
#' @noRd
write_kit_sav <- function(df, file) {
  df <- kit_fix_utf8_df(df)
  original <- names(df)
  names(df) <- kit_sav_safe_names(names(df))
  # 測量水準：haven 寫完後再寫回去（讀進來時掛在欄上的 attr "measure"）
  # 文字欄在 SPSS 不能是尺度（例如疊加時數字和文字混在一起、統一成文字的欄）；
  # 有數值標籤的二分代碼（1 男 2 女）寫成名義（col_measure_out()）
  measures <- purrr::map_chr(df, col_measure_out)
  cleaned <- clean_string_value_labels(df)
  df <- cleaned$df
  haven::write_sav(df, file)
  if (sav_readable(file)) {
    sav_write_measures(file, measures)
    step <- if (length(cleaned$cols) > 0) 1L else 0L
    return(invisible(list(fixed = original[match(cleaned$cols, names(df))], step = step)))
  }

  fixes <- list(drop_string_value_labels, drop_all_value_labels)
  for (i in seq_along(fixes)) {
    fixed <- fixes[[i]](df)
    haven::write_sav(fixed$df, file)
    if (sav_readable(file)) {
      sav_write_measures(file, measures)
      cols <- union(cleaned$cols, fixed$cols)
      return(invisible(list(fixed = original[match(cols, names(df))], step = i + 1L)))
    }
  }
  # 原文：SAV 檔寫出後無法讀回，可能是資料中有 SPSS 不支援的內容。請改下載 CSV。
  kit_abort("SAV \u6a94\u5beb\u51fa\u5f8c\u7121\u6cd5\u8b80\u56de\uff0c\u53ef\u80fd\u662f\u8cc7\u6599\u4e2d\u6709 SPSS \u4e0d\u652f\u63f4\u7684\u5167\u5bb9\u3002\u8acb\u6539\u4e0b\u8f09 CSV\u3002")
}

#' 寫出的 SAV 讀得回來嗎（只讀表頭與第 1 列；數值標籤在表頭）
#' @noRd
sav_readable <- function(file) {
  tryCatch({
    haven::read_sav(file, n_max = 1)
    TRUE
  }, error = function(e) FALSE)
}

#' 文字欄的數值標籤：值去掉控制字元與前後空白；去掉後重複或變空白的就移除
#' @return list(df, cols = 有改到的欄)
#' @noRd
clean_string_value_labels <- function(df) {
  cols <- character(0)
  for (col in names(df)) {
    x <- df[[col]]
    labels <- attr(x, "labels", exact = TRUE)
    if (!is.character(x) || is.null(labels)) next
    new <- trimws(gsub("[[:cntrl:]]", "", unclass(labels)))
    keep <- nzchar(new) & !duplicated(new)
    cleaned <- stats::setNames(new[keep], names(labels)[keep])
    if (identical(unname(cleaned), unname(unclass(labels))) &&
          identical(names(cleaned), names(labels))) next
    attr(x, "labels") <- if (length(cleaned) > 0) cleaned
    df[[col]] <- if (length(cleaned) > 0) x else haven::zap_labels(x)
    cols <- c(cols, col)
  }
  list(df = df, cols = cols)
}

#' 移除文字欄的數值標籤（保留變項標籤）
#' @noRd
drop_string_value_labels <- function(df) {
  cols <- names(df)[vapply(df, function(x) {
    is.character(x) && !is.null(attr(x, "labels", exact = TRUE))
  }, logical(1))]
  for (col in cols) df[[col]] <- haven::zap_labels(df[[col]])
  list(df = df, cols = cols)
}

#' 移除所有數值標籤（保留變項標籤）
#' @noRd
drop_all_value_labels <- function(df) {
  cols <- names(df)[vapply(df, function(x) {
    !is.null(attr(x, "labels", exact = TRUE))
  }, logical(1))]
  for (col in cols) df[[col]] <- haven::zap_labels(df[[col]])
  list(df = df, cols = cols)
}

#' SAV 修改了數值標籤時，給使用者看的說明；沒有修改時為 NULL
#' @noRd
sav_fix_message <- function(written) {
  cols <- written$fixed
  if (is.null(cols) || length(cols) == 0) return(NULL)
  what <- switch(as.character(written$step),
    # 原文：去掉了這些文字直欄數值標籤裡的控制字元與多餘空白
    "1" = "\u53bb\u6389\u4e86\u9019\u4e9b\u6587\u5b57\u76f4\u6b04\u6578\u503c\u6a19\u7c64\u88e1\u7684\u63a7\u5236\u5b57\u5143\u8207\u591a\u9918\u7a7a\u767d",
    # 原文：移除了這些文字直欄的數值標籤
    "2" = "\u79fb\u9664\u4e86\u9019\u4e9b\u6587\u5b57\u76f4\u6b04\u7684\u6578\u503c\u6a19\u7c64",
    # 原文：移除了這些直欄的數值標籤
    "\u79fb\u9664\u4e86\u9019\u4e9b\u76f4\u6b04\u7684\u6578\u503c\u6a19\u7c64"
  )
  first <- identical(as.character(written$step), "1")
  paste0(
    if (first) {
      # 原文：SAV 檔的數值標籤有 SPSS 存不了的內容（控制字元、多餘空白），
      "SAV \u6a94\u7684\u6578\u503c\u6a19\u7c64\u6709 SPSS \u5b58\u4e0d\u4e86\u7684\u5167\u5bb9\uff08\u63a7\u5236\u5b57\u5143\u3001\u591a\u9918\u7a7a\u767d\uff09\uff0c"
    } else {
      # 原文：SAV 檔照原樣寫出後讀不回來（原檔的數值標籤有 SPSS 存不了的內容），
      "SAV \u6a94\u7167\u539f\u6a23\u5beb\u51fa\u5f8c\u8b80\u4e0d\u56de\u4f86\uff08\u539f\u6a94\u7684\u6578\u503c\u6a19\u7c64\u6709 SPSS \u5b58\u4e0d\u4e86\u7684\u5167\u5bb9\uff09\uff0c"
    },
    # 原文：所以 | 再寫出： | 再重新寫出：
    "\u6240\u4ee5", what,
    if (first) "\u518d\u5beb\u51fa\uff1a" else "\u518d\u91cd\u65b0\u5beb\u51fa\uff1a",
    # 原文：、
    paste(utils::head(cols, 10), collapse = "\u3001"),
    # 原文： 等  |  直欄
    if (length(cols) > 10) paste0(" \u7b49 ", kit_num(length(cols)), " \u76f4\u6b04") else "",
    # 原文：。資料值與變項標籤都沒有改。
    "\u3002\u8cc7\u6599\u503c\u8207\u8b8a\u9805\u6a19\u7c64\u90fd\u6c92\u6709\u6539\u3002"
  )
}

#' 匯出 SAV 時會被改名的欄位（給 UI 事先提醒）
#' @return 具名字元向量：名稱為原欄名、值為新欄名；沒有要改的時候長度 0
#' @noRd
sav_renamed_cols <- function(cols) {
  new <- kit_sav_safe_names(cols)
  changed <- new != cols
  stats::setNames(new[changed], cols[changed])
}

#' 匯出 DTA 時會被改名的欄位（dta_safe_names()：my.var → my_var、...4 → ___4）
#' @return 和 sav_renamed_cols() 一樣
#' @noRd
dta_renamed_cols <- function(cols) {
  new <- dta_safe_names(cols)
  changed <- new != cols
  stats::setNames(new[changed], cols[changed])
}


# ── 內部工具 ─────────────────────────────────────────────────────────────────

#' 依序嘗試 UTF-8、CP950（BIG5）；都不是合法中文時退回 Latin1 並標記
#' @noRd
read_csv_auto <- function(path) {
  delim <- guess_csv_delim(path)
  # 分號分隔的檔（歐洲版 Excel）常用逗號當小數點（4,5）：照讀會變成 45
  decimal <- if (delim == ";" && csv_decimal_comma(path, delim)) "," else "."
  # 原來的欄名（重複、空白的欄名改名前）：csv_result() 用來拿掉空白欄、列出改了哪些名稱
  orig <- new.env(parent = emptyenv())
  try_enc <- function(enc) {
    orig$names <- NULL
    # guess_max = Inf：用全部列判斷欄位型別，避免後段的文字值被默默變成 NA
    readr::read_delim(
      path,
      delim = delim,
      trim_ws = TRUE,   # 和 read_csv() 相同（read_delim() 預設不去空白）
      show_col_types = FALSE,
      guess_max = Inf,
      locale = readr::locale(encoding = enc, decimal_mark = decimal),
      progress = FALSE,
      name_repair = function(nms) {
        orig$names <- nms
        vctrs::vec_as_names(nms, repair = "unique", quiet = TRUE)
      },
      # 多執行緒在 Windows 反而比較慢（6,000 列 × 600 欄：約 1.8 秒 → 1 秒）
      num_threads = 1
    )
  }
  csv_result <- function(df, encoding, delim) {
    out <- csv_result_base(df, encoding, delim)
    fixed <- fix_blank_names(out$data, orig$names)
    out$data <- fixed$data
    out$renamed <- fixed$renamed
    out$dropped_cols <- fixed$dropped
    out$decimal <- decimal
    # 逗號分隔的檔裡加了引號的「"4,5"」：readr 把逗號當千分位，讀成 45（file_read_notes() 提醒）
    if (delim == ",") {
      enc <- c("UTF-8" = "UTF-8", BIG5 = "CP950", Latin1 = "Latin1")[[encoding]]
      out$comma_decimals <- csv_quoted_decimal_comma(path, out$data, enc)
    }
    out
  }
  # readr 以 UTF-8 讀非 UTF-8 檔不會報錯，需檢查結果是否為合法 UTF-8；
  # CP950 為 BIG5 超集（Windows 繁中 Excel 另存的 CSV）
  encodings <- c("UTF-8" = "UTF-8", BIG5 = "CP950")
  # 先看位元組是不是合法 UTF-8：不是的話不用先用 UTF-8 整個解析一次（BIG5 檔原本要讀兩次）
  if (identical(file_is_utf8(path), FALSE)) encodings <- encodings["BIG5"]
  for (label in names(encodings)) {
    df <- tryCatch(try_enc(encodings[[label]]), error = function(e) NULL)
    if (!is.null(df) && kit_is_valid_utf8_df(df)) {
      return(csv_result(df, label, delim))
    }
  }
  df <- tryCatch(
    try_enc("Latin1"),
    error = function(e) {
      kit_abort(
        # 原文：無法讀取這個 CSV 檔，檔案可能不是文字格式的 CSV。
        "\u7121\u6cd5\u8b80\u53d6\u9019\u500b CSV \u6a94\uff0c\u6a94\u6848\u53ef\u80fd\u4e0d\u662f\u6587\u5b57\u683c\u5f0f\u7684 CSV\u3002",
        # 原文：請用 Excel 開啟確認後另存為「CSV UTF-8」再上傳。
        "\u8acb\u7528 Excel \u958b\u555f\u78ba\u8a8d\u5f8c\u53e6\u5b58\u70ba\u300cCSV UTF-8\u300d\u518d\u4e0a\u50b3\u3002"
      )
    }
  )
  csv_result(df, "Latin1", delim)
}

#' 檔案的位元組是不是合法 UTF-8
#'
#' 分段讀（每段 32 MB），段尾可能切在多位元組字的中間：段尾 4 個位元組內最後一個字首（0xC0 以上）
#' 起的位元組留到下一段一起檢查。
#' @return TRUE / FALSE；判斷不了（例如檔案裡有 NUL 位元組）時 NA
#' @noRd
file_is_utf8 <- function(path, chunk = 32L * 1024L^2) {
  con <- tryCatch(file(path, "rb"), error = function(e) NULL)
  if (is.null(con)) return(NA)
  on.exit(close(con))
  carry <- raw(0)
  repeat {
    bytes <- readBin(con, "raw", chunk)
    last <- length(bytes) == 0
    bytes <- c(carry, bytes)
    carry <- raw(0)
    if (!last) {
      n <- length(bytes)
      tail_bytes <- as.integer(bytes[max(1L, n - 3L):n])
      lead <- which(tail_bytes >= 0xC0L)
      ascii <- which(tail_bytes < 0x80L)
      if (length(lead) > 0 && (length(ascii) == 0 || max(lead) > max(ascii))) {
        from <- max(1L, n - 3L) + max(lead) - 1L
        carry <- bytes[from:n]
        bytes <- bytes[seq_len(from - 1L)]
      }
    }
    if (length(bytes) > 0) {
      ok <- tryCatch(validUTF8(rawToChar(bytes)), error = function(e) NA)
      if (!isTRUE(ok)) return(ok)
    }
    if (last) return(TRUE)
  }
}

csv_result_base <- function(df, encoding, delim = ",") {
  n_problems <- nrow(readr::problems(df))
  list(
    data = kit_fix_utf8_df(df),
    encoding = encoding,
    n_problems = as.integer(n_problems),
    delim = delim
  )
}

#' CSV 的分隔符號：第一列（欄名）沒有逗號、但有分號或 Tab 時，改用那個符號
#'
#' 歐洲版 Excel 存的 CSV 用分號；從其他軟體複製的常是 Tab。
#' @noRd
guess_csv_delim <- function(path) {
  first <- tryCatch({
    con <- file(path, "rb")
    on.exit(close(con))
    line <- readLines(con, n = 1, warn = FALSE)
    if (length(line) == 0) "" else line
  }, error = function(e) "")
  count <- function(ch) lengths(regmatches(first, gregexpr(ch, first, fixed = TRUE, useBytes = TRUE)))
  if (count(",") > 0) return(",")
  others <- c(";" = count(";"), "\t" = count("\t"))
  if (max(others) == 0) return(",")
  names(others)[which.max(others)]
}


#' 分號分隔的 CSV 是不是用逗號當小數點（「4,5」）
#'
#' 看前 1,000 列：像數字的欄位裡有「數字,數字」、而且沒有「數字.數字」時才算。
#' 逗號分隔的檔不會叫到這裡（逗號已經是分隔符號）。
#' @noRd
csv_decimal_comma <- function(path, delim = ";", n = 1000L) {
  lines <- tryCatch({
    con <- file(path, "rb")
    on.exit(close(con))
    readLines(con, n = n + 1L, warn = FALSE, encoding = "bytes")
  }, error = function(e) character(0))
  if (length(lines) < 2) return(FALSE)
  fields <- unlist(strsplit(lines[-1], delim, fixed = TRUE, useBytes = TRUE), use.names = FALSE)
  fields <- trimws(gsub("\"", "", fields, fixed = TRUE, useBytes = TRUE))
  comma <- any(grepl("^[-+]?[0-9]*,[0-9]+$", fields, useBytes = TRUE))
  dot <- any(grepl("^[-+]?[0-9]*\\.[0-9]+$", fields, useBytes = TRUE))
  comma && !dot
}

#' 逗號分隔的 CSV 裡，加了引號、像用逗號當小數點的值（"4,5"、"-3,25"）
#'
#' readr 把逗號當千分位，"4,5" 讀成 45。只看前 n 列：先在原始文字找「"數字,1–2 位數字"」，
#' 找到了才把這幾列當文字再讀一次，看是哪些直欄（讀成數字的直欄才算；"1,234" 這種千分位不算）。
#' @param df 讀進來的資料（欄名已經改過）
#' @param encoding readr 的編碼（"UTF-8"、"CP950"、"Latin1"）
#' @return 具名字元向量：名稱是直欄、值是第一個例子（"4,5"）；沒有時長度 0
#' @noRd
csv_quoted_decimal_comma <- function(path, df, encoding = "UTF-8", n = 5000L) {
  none <- stats::setNames(character(0), character(0))
  num_cols <- names(df)[vapply(df, is.numeric, logical(1), USE.NAMES = FALSE)]
  if (length(num_cols) == 0) return(none)
  lines <- tryCatch({
    con <- file(path, "rb")
    on.exit(close(con))
    readLines(con, n = n + 1L, warn = FALSE, encoding = "bytes")
  }, error = function(e) character(0))
  if (length(lines) < 2) return(none)
  if (!any(grepl("\"[-+]?[0-9]+,[0-9]{1,2}\"", lines[-1], useBytes = TRUE))) return(none)
  raw <- tryCatch(
    readr::read_delim(
      path, delim = ",", n_max = n, trim_ws = TRUE, progress = FALSE, show_col_types = FALSE,
      col_types = readr::cols(.default = readr::col_character()),
      locale = readr::locale(encoding = encoding), num_threads = 1,
      name_repair = function(nms) vctrs::vec_as_names(nms, repair = "unique", quiet = TRUE)
    ),
    error = function(e) NULL
  )
  if (is.null(raw)) return(none)
  out <- none
  for (col in intersect(num_cols, names(raw))) {
    v <- raw[[col]]
    hit <- !is.na(v) & grepl("^[-+]?[0-9]+,[0-9]{1,2}$", v)
    if (any(hit)) out[[col]] <- v[hit][1]
  }
  out
}

#' 重複或空白的欄名：沒有名稱、也沒有任何資料的直欄拿掉（Excel 常在最後多存一個空欄），
#' 其他的照 readr 的規則改名（q1 → q1...2），並記下改了哪些
#'
#' @param df 讀進來的資料（欄名已經改過）
#' @param orig 改名前的欄名（readr／readxl 的 name_repair 收到的）；NULL 時不處理
#' @return list(data, renamed = 具名字元向量（名稱是原欄名、值是新欄名；空白的原欄名是 ""），
#'   dropped = 拿掉了幾個直欄)
#' @noRd
fix_blank_names <- function(df, orig) {
  none <- list(data = df, renamed = character(0), dropped = 0L)
  if (is.null(orig) || length(orig) != ncol(df)) return(none)
  orig <- as.character(orig)
  orig[is.na(orig)] <- ""
  blank <- !nzchar(trimws(orig))
  empty <- vapply(df, function(x) {
    all(is.na(x) | (is.character(x) & !nzchar(trimws(x))))
  }, logical(1), USE.NAMES = FALSE)
  drop <- blank & empty
  # 全部都是沒有名稱的空欄：留著，讓 check_not_empty() 等後面的檢查說話
  if (all(drop)) drop[] <- FALSE
  if (any(drop)) {
    df <- df[!drop]
    orig <- orig[!drop]
    names(df) <- vctrs::vec_as_names(orig, repair = "unique", quiet = TRUE)
  }
  changed <- names(df) != orig
  list(
    data = df,
    renamed = stats::setNames(names(df)[changed], orig[changed]),
    dropped = sum(drop)
  )
}
