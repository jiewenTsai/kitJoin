# 教學用程式碼產生器（tidyverse 版與 base R 版）
#
# 給初學者看：每個檔案一個物件（data_1、data_2…），逐行寫出，
# 盡量少用進階觀念（不用 map()、自訂函式等）。
# 物件名稱不從波次名稱推導：波次名稱可能是 2019、第一波或含引號，當不了物件名稱。
# 程式碼依使用者在各分頁的設定產生；尚未上傳檔案時以範例值代入。
# 每個 code_*() 回傳 list(tidy = 字串, base = 字串)；
# 範本以「一行一個元素」的字元向量撰寫，最後用 code_lines() 接起來。
# 產生的程式碼要能直接執行，結果和 app 相同（tests/testthat/test-code_snippets.R 實際執行比對）。

#' 把多行（可含 NULL 或多元素向量）接成一段程式碼
#' @noRd
code_lines <- function(...) paste(unlist(list(...)), collapse = "\n")

#' 字串向量轉成 R 程式碼：c("a", "b")；單一值不加 c()
#'
#' 引號、反斜線、換行等會正確跳脫（encodeString）。
#' @noRd
r_str <- function(x) {
  q <- encodeString(enc2utf8(as.character(x)), quote = '"')
  if (length(q) == 1) q else paste0("c(", paste(q, collapse = ", "), ")")
}

#' 數值向量轉成 R 程式碼：c(7777, 8888)
#' @noRd
r_num <- function(x) {
  nums <- format(x, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
  paste0("c(", paste(nums, collapse = ", "), ")")
}

#' 欄位名稱在程式碼中的寫法（不是合法名稱就加反引號，反引號與反斜線先跳脫）
#' @noRd
r_col <- function(x) {
  ifelse(
    make.names(x) == x,
    x,
    paste0("`", gsub("([`\\\\])", "\\\\\\1", x), "`")
  )
}

#' 排除欄位的 tidyselect 寫法：-id 或 -c(id, idno)
#' @noRd
r_minus_cols <- function(x) {
  if (length(x) == 1) {
    paste0("-", r_col(x))
  } else {
    paste0("-c(", paste(r_col(x), collapse = ", "), ")")
  }
}

#' 取某一欄：data_1$id 或 data_1$`學 號`
#' @noRd
r_dollar <- function(obj, col) paste0(obj, "$", r_col(col))

#' 數字轉文字的程式碼（和 app 相同：100000 不會變成 1e+05；NA 保持 NA）
#' @noRd
r_num_to_text <- function(expr) {
  paste0(
    "ifelse(is.na(", expr, "), NA, trimws(formatC(as.numeric(", expr,
    "), format = \"fg\", digits = 15)))"
  )
}

#' 範例程式中的檔案資訊：檔名、波次、物件名稱、欄位、編碼、欄位型別
#'
#' @param file_names 上傳檔名（未上傳時為空）
#' @param waves 各檔波次名稱
#' @param cols 各檔欄位名稱（list；未知時為 NULL）
#' @param min_files 檔案數少於此數時改用範例檔（串接、疊加、流失需 2 個）
#' @param encodings 各檔編碼（CSV 為 "UTF-8"、"BIG5"…；SAV 為 NA 或 "BIG5"）
#' @param types 各檔欄位型別（list，code_col_types() 的結果；未知時為 NULL）
#' @param delims 各檔 CSV 的分隔符號（","、";"、"\t"；不是 CSV 或不知道時 NA）
#' @param decimals 各檔 CSV 的小數點（"." 或 ","；分號分隔的歐洲版 Excel 常用逗號）
#' @noRd
code_files <- function(
    file_names = character(0),
    waves = character(0),
    cols = NULL,
    min_files = 1L,
    encodings = NULL,
    types = NULL,
    user_na = FALSE,
    delims = NULL,
    decimals = NULL) {
  if (length(file_names) < min_files) {
    file_names <- c("wave1.csv", "wave2.sav")
    waves <- c("t1", "t2")
    cols <- NULL
    encodings <- NULL
    types <- NULL
    delims <- NULL
    decimals <- NULL
  }
  if (is.null(encodings)) encodings <- rep(NA_character_, length(file_names))
  fill <- function(x) {
    x <- as.character(x %||% character(0))
    if (length(x) != length(file_names)) x <- rep(NA_character_, length(file_names))
    x
  }
  waves <- ifelse(
    is.na(waves) | !nzchar(waves),
    paste0("t", seq_along(file_names)),
    waves
  )
  list(
    file = file_names,
    wave = waves,
    obj = paste0("data_", seq_along(file_names)),
    cols = cols,
    encoding = encodings,
    types = types,
    user_na = isTRUE(user_na),
    delim = fill(delims),
    decimal = fill(decimals)
  )
}

#' 由 mod_upload_server() 的回傳值產生 code_files()
#' @noRd
code_files_from <- function(files, min_files = 1L) {
  code_files(
    files$names(), files$labels(), purrr::map(files$data(), names),
    min_files = min_files, encodings = files$encodings(),
    types = purrr::map(files$data(), code_col_types),
    user_na = if (is.function(files$user_na)) isTRUE(files$user_na()) else FALSE,
    # 檔案上傳有給各檔的分隔符號、小數點時才用（分號分隔、逗號當小數點的 CSV）
    delims = if (is.function(files$delims)) files$delims(),
    decimals = if (is.function(files$decimals)) files$decimals()
  )
}

#' 各欄的型別（給程式碼決定要不要先統一型別）
#'
#' "numeric"、"character"、"logical"、"Date"；有數值標籤的加上 "+labels"；全空的欄是 "empty"。
#' @noRd
code_col_types <- function(df) {
  vapply(df, function(x) {
    sig <- col_bind_signature(x)
    if (is.na(sig)) return("empty")
    if (haven::is.labelled(x)) paste0(sig, "+labels") else sig
  }, character(1))
}

#' 某檔某欄的型別；不知道時為 NA
#' @noRd
code_type_of <- function(f, i, col) {
  if (is.null(f$types)) return(NA_character_)
  unname(f$types[[i]][col])
}

#' 「data_1 = t1（w1.csv）」對照說明
#' @noRd
code_obj_notes <- function(f) {
  # 原文：（ | ）
  paste0("#   ", f$obj, " = ", f$wave, "\uff08", f$file, "\uff09")
}

code_read <- function(f) {
  ext <- tolower(tools::file_ext(f$file))
  is_csv <- ext == "csv"
  is_big5 <- !is.na(f$encoding) & f$encoding == "BIG5"
  files <- vapply(f$file, r_str, character(1), USE.NAMES = FALSE)
  user_na <- if (isTRUE(f$user_na)) ", user_na = TRUE" else ""
  # 原文：   # user_na = TRUE：保留使用者自訂遺漏值
  user_na_note <- if (isTRUE(f$user_na)) "   # user_na = TRUE\uff1a\u4fdd\u7559\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c" else ""
  sav_tidy <- paste0(
    f$obj, " <- read_sav(", files,
    ifelse(is_big5, ', encoding = "CP950"', ""), user_na, ")",
    # 原文：   # 檔案沒有標明編碼，用 BIG5 讀
    ifelse(is_big5, "   # \u6a94\u6848\u6c92\u6709\u6a19\u660e\u7de8\u78bc\uff0c\u7528 BIG5 \u8b80", user_na_note)
  )
  # 分號（或 Tab）分隔、逗號當小數點的 CSV：和 app 一樣用 read_delim() 讀
  # f 可能是別的頁面挑過檔案的（長度不同）：對不上時當作不知道
  same_len <- function(x) if (length(x) == length(f$file)) as.character(x) else rep(NA_character_, length(f$file))
  delim <- same_len(f$delim)
  decimal <- same_len(f$decimal)
  odd_delim <- is_csv & !is.na(delim) & delim != ","
  comma_dec <- is_csv & !is.na(decimal) & decimal == ","
  delim_arg <- ifelse(odd_delim, paste0(", delim = ", vapply(delim, r_str, character(1), USE.NAMES = FALSE)), "")
  locale_args <- paste0(
    ifelse(comma_dec, 'decimal_mark = ","', ""),
    ifelse(comma_dec & is_big5, ", ", ""),
    ifelse(is_big5, 'encoding = "CP950"', "")
  )
  tidy_lines <- ifelse(
    is_csv,
    paste0(
      f$obj, ifelse(odd_delim, " <- read_delim(", " <- read_csv("), files, delim_arg,
      ifelse(nzchar(locale_args), paste0(", locale = locale(", locale_args, ")"), ""),
      ")",
      ifelse(
        comma_dec,
        # 原文：   # 小數點是逗號（4,5 是 4.5）
        "   # \u5c0f\u6578\u9ede\u662f\u9017\u865f\uff084,5 \u662f 4.5\uff09",
        # 原文：   # BIG5 編碼
        ifelse(is_big5, "   # BIG5 \u7de8\u78bc", "")
      )
    ),
    ifelse(
      ext %in% c("xlsx", "xls"),
      paste0(f$obj, " <- readxl::read_excel(", files, ", sheet = 1, guess_max = 1e6)"),
      ifelse(ext == "dta", paste0(f$obj, " <- read_dta(", files, ")",
                                  if (isTRUE(f$user_na)) "" else " |> zap_missing()"),
             sav_tidy)
    )
  )
  base_lines <- ifelse(
    is_csv,
    paste0(
      f$obj, " <- read.csv(", files,
      ifelse(odd_delim, paste0(", sep = ", vapply(delim, r_str, character(1), USE.NAMES = FALSE)), ""),
      ifelse(comma_dec, ', dec = ","', ""),
      ifelse(is_big5, ', fileEncoding = "CP950"', ', fileEncoding = "UTF-8-BOM"'),
      ", check.names = FALSE, na.strings = c(\"\", \"NA\"), strip.white = TRUE)"
    ),
    ifelse(
      ext %in% c("xlsx", "xls"),
      paste0(f$obj, " <- as.data.frame(readxl::read_excel(", files, ", sheet = 1, guess_max = 1e6))",
             # 原文：   # base R 不能讀 Excel，借用 readxl
             "   # base R \u4e0d\u80fd\u8b80 Excel\uff0c\u501f\u7528 readxl"),
      ifelse(
        ext == "dta",
        paste0(f$obj, " <- ", if (isTRUE(f$user_na)) "" else "haven::zap_missing(",
               "haven::read_dta(", files, ")", if (isTRUE(f$user_na)) "" else ")",
               # 原文：   # base R 不能讀 Stata，借用 haven
               "   # base R \u4e0d\u80fd\u8b80 Stata\uff0c\u501f\u7528 haven"),
        paste0(
          f$obj, " <- haven::read_sav(", files,
          ifelse(is_big5, ', encoding = "CP950"', ""), user_na,
          # 原文：)   # base R 不能讀 SAV，借用 haven
          ")   # base R \u4e0d\u80fd\u8b80 SAV\uff0c\u501f\u7528 haven"
        )
      )
    )
  )
  setwd_note <- c(
    # 原文：# 先把資料檔放在與這個 R 檔相同的資料夾，
    "# \u5148\u628a\u8cc7\u6599\u6a94\u653e\u5728\u8207\u9019\u500b R \u6a94\u76f8\u540c\u7684\u8cc7\u6599\u593e\uff0c",
    # 原文：# 或在 RStudio 選 Session → Set Working Directory → To Source File Location
    "# \u6216\u5728 RStudio \u9078 Session \u2192 Set Working Directory \u2192 To Source File Location"
  )
  # 原文：# 每個檔案一個物件：
  obj_note <- c("# \u6bcf\u500b\u6a94\u6848\u4e00\u500b\u7269\u4ef6\uff1a", code_obj_notes(f))
  csv_note <- if (any(is_csv)) {
    c(
      # 原文：# read.csv() 的設定和 read_csv() 一致：check.names = FALSE 直欄名稱保持原樣（空白不改成點）；
      "# read.csv() \u7684\u8a2d\u5b9a\u548c read_csv() \u4e00\u81f4\uff1acheck.names = FALSE \u76f4\u6b04\u540d\u7a31\u4fdd\u6301\u539f\u6a23\uff08\u7a7a\u767d\u4e0d\u6539\u6210\u9ede\uff09\uff1b",
      # 原文：# 空白格當成 NA；去掉前後空白
      "# \u7a7a\u767d\u683c\u7576\u6210 NA\uff1b\u53bb\u6389\u524d\u5f8c\u7a7a\u767d"
    )
  }
  list(
    tidy = code_lines(
      # 原文：library(readr)   # 讀 CSV
      "library(readr)   # \u8b80 CSV",
      # 原文：library(haven)   # 讀 SAV、Stata
      "library(haven)   # \u8b80 SAV\u3001Stata",
      "",
      setwd_note,
      obj_note,
      tidy_lines,
      "",
      # 原文：)   # 看前 6 橫列
      paste0("head(", f$obj[1], ")   # \u770b\u524d 6 \u6a6b\u5217")
    ),
    base = code_lines(
      setwd_note,
      obj_note,
      csv_note,
      base_lines,
      "",
      # 原文：)   # 看前 6 橫列
      paste0("head(", f$obj[1], ")   # \u770b\u524d 6 \u6a6b\u5217")
    )
  )
}

code_missing <- function(f, codes, exclude = character(0), match_text = TRUE,
                         mode = "codes", keywords = character(0),
                         codes_by_col = list(), user_na = FALSE) {
  if (is.null(exclude)) exclude <- character(0)
  user_lines <- code_user_na(f, exclude, user_na)
  if (identical(mode, "labels")) {
    out <- code_missing_labels(f, keywords, exclude)
    return(list(tidy = code_lines(user_lines$tidy, out$tidy),
                base = code_lines(user_lines$base, out$base)))
  }
  if (length(codes) == 0 && length(codes_by_col) == 0 && !isTRUE(user_na)) {
    codes <- parse_na_codes(kit_na_codes_default())$codes
  }
  by_col_lines <- code_by_col_codes(f, codes_by_col, exclude)
  # 各欄自己的代碼另外處理：全域代碼不碰這些欄
  global_exclude <- union(exclude, names(codes_by_col))
  # 各檔實際存在的排除欄位（欄位未知時直接使用）
  excl_of <- function(i) {
    if (is.null(f$cols)) global_exclude else intersect(global_exclude, f$cols[[i]])
  }

  tidy_one <- function(i) {
    ex <- excl_of(i)
    target <- function(type) {
      if (length(ex) == 0) {
        paste0("where(", type, ")")
      } else {
        paste0("where(", type, ") & !", sub("^-", "", r_minus_cols(ex)))
      }
    }
    code_lines(
      paste0(f$obj[i], " <- ", f$obj[i], " |>"),
      paste0(
        "  mutate(across(", target("is.numeric"),
        ", ~ replace(.x, .x %in% na_codes, NA)))",
        if (match_text) " |>"
      ),
      if (match_text) {
        paste0(
          "  mutate(across(", target("is.character"),
          ", ~ replace(.x, trimws(.x) %in% na_codes, NA)))"
        )
      }
    )
  }
  base_one <- function(i) {
    ex <- excl_of(i)
    obj <- f$obj[i]
    code_lines(
      if (length(ex) == 0) {
        paste0("for (col in names(", obj, ")) {")
      } else {
        paste0("for (col in setdiff(names(", obj, "), ", r_str(ex), ")) {")
      },
      paste0("  x <- ", obj, "[[col]]"),
      paste0("  if (is.numeric(x)) ", obj, "[[col]][x %in% na_codes] <- NA"),
      if (match_text) {
        paste0("  if (is.character(x)) ", obj, "[[col]][trimws(x) %in% na_codes] <- NA")
      },
      "}"
    )
  }

  idx <- seq_along(f$obj)
  header <- c(
    paste0("na_codes <- ", r_num(codes)),
    "",
    if (match_text) {
      # 原文：# 文字直欄（例如被讀成文字的 "9999"）去掉前後空白後也比對
      '# \u6587\u5b57\u76f4\u6b04\uff08\u4f8b\u5982\u88ab\u8b80\u6210\u6587\u5b57\u7684 "9999"\uff09\u53bb\u6389\u524d\u5f8c\u7a7a\u767d\u5f8c\u4e5f\u6bd4\u5c0d'
    } else {
      # 原文：# 只處理數值直欄
      "# \u53ea\u8655\u7406\u6578\u503c\u76f4\u6b04"
    },
    if (length(exclude) > 0) {
      # 原文：# 不處理： | 、 | （如 ID 直欄）
      paste0("# \u4e0d\u8655\u7406\uff1a", paste(exclude, collapse = "\u3001"), "\uff08\u5982 ID \u76f4\u6b04\uff09")
    }
  )
  # 原文：))   # 檢查：各直欄 NA 數
  # 原文：))   # 檢查：各直欄 NA 數
  check <- paste0("colSums(is.na(", f$obj[1], "))   # \u6aa2\u67e5\uff1a\u5404\u76f4\u6b04 NA \u6578")
  has_global <- length(codes) > 0

  list(
    tidy = code_lines(
      "library(dplyr)", "",
      user_lines$tidy,
      if (has_global) c(header, "", paste(vapply(idx, tidy_one, character(1)), collapse = "\n\n"), ""),
      by_col_lines$tidy,
      check
    ),
    base = code_lines(
      user_lines$base,
      if (has_global) c(header, "", paste(vapply(idx, base_one, character(1)), collapse = "\n\n"), ""),
      by_col_lines$base,
      check
    )
  )
}

#' ② SPSS／Stata 的使用者自訂遺漏值改成 NA（haven::zap_missing()）
#' @noRd
code_user_na <- function(f, exclude, user_na) {
  if (!isTRUE(user_na)) return(list(tidy = NULL, base = NULL))
  # 原文：# SPSS／Stata 檔裡設成使用者自訂遺漏值的值（例如 99 = 拒答）改成 NA
  note <- "# SPSS\uff0fStata \u6a94\u88e1\u8a2d\u6210\u4f7f\u7528\u8005\u81ea\u8a02\u907a\u6f0f\u503c\u7684\u503c\uff08\u4f8b\u5982 99 = \u62d2\u7b54\uff09\u6539\u6210 NA"
  cols <- if (length(exclude) > 0) paste0(r_minus_cols(exclude)) else "everything()"
  list(
    tidy = c(note, paste0(f$obj, " <- mutate(", f$obj, ", across(", cols, ", haven::zap_missing))"), ""),
    base = c(note, if (length(exclude) > 0) {
      paste0("cols <- setdiff(names(", f$obj, "), ", r_str(exclude), ")\n",
             f$obj, "[cols] <- lapply(", f$obj, "[cols], haven::zap_missing)")
    } else {
      paste0(f$obj, "[] <- lapply(", f$obj, ", haven::zap_missing)")
    }, "")
  )
}

#' ② 各欄自己的遺漏值代碼
#' @noRd
code_by_col_codes <- function(f, codes_by_col, exclude) {
  codes_by_col <- codes_by_col[setdiff(names(codes_by_col), exclude)]
  codes_by_col <- codes_by_col[lengths(codes_by_col) > 0]
  if (length(codes_by_col) == 0) return(list(tidy = NULL, base = NULL))
  # 原文：# 各直欄自己的遺漏值代碼（這些直欄不套用上面的 na_codes）
  note <- "# \u5404\u76f4\u6b04\u81ea\u5df1\u7684\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u9019\u4e9b\u76f4\u6b04\u4e0d\u5957\u7528\u4e0a\u9762\u7684 na_codes\uff09"
  has <- function(i, col) is.null(f$cols) || col %in% f$cols[[i]]
  tidy <- unlist(lapply(seq_along(f$obj), function(i) {
    cols <- Filter(function(col) has(i, col), names(codes_by_col))
    if (length(cols) == 0) return(NULL)
    paste0(f$obj[i], " <- mutate(", f$obj[i], ", ", paste(vapply(cols, function(col) {
      paste0(r_col(col), " = replace(", r_col(col), ", ", r_col(col), " %in% ", r_num(codes_by_col[[col]]), ", NA)")
    }, character(1)), collapse = ", "), ")")
  }))
  base <- unlist(lapply(seq_along(f$obj), function(i) {
    cols <- Filter(function(col) has(i, col), names(codes_by_col))
    vapply(cols, function(col) {
      paste0(f$obj[i], "[[", r_str(col), "]][", f$obj[i], "[[", r_str(col), "]] %in% ",
             r_num(codes_by_col[[col]]), "] <- NA")
    }, character(1))
  }))
  list(tidy = c(note, tidy, ""), base = c(note, base, ""))
}

#' ② 依數值標籤：每一欄找出標籤含關鍵字、而且在選項範圍外的代碼，改成 NA
#' @noRd
code_missing_labels <- function(f, keywords, exclude) {
  if (length(keywords) == 0) keywords <- parse_na_keywords(kit_na_label_keywords_default())
  excl_of <- function(i) {
    if (is.null(f$cols)) exclude else intersect(exclude, f$cols[[i]])
  }
  one <- function(i) {
    ex <- excl_of(i)
    obj <- f$obj[i]
    cols <- if (length(ex) == 0) {
      paste0("names(", obj, ")")
    } else {
      paste0("setdiff(names(", obj, "), ", r_str(ex), ")")
    }
    code_lines(
      paste0("for (col in ", cols, ") {"),
      paste0("  labs <- attr(", obj, "[[col]], \"labels\")"),
      "  if (is.null(labs)) next",
      "  is_na <- grepl(na_words, names(labs), ignore.case = TRUE)",
      "  if (is.numeric(labs)) {",
      # 原文：    # 代碼要在選項範圍外：負數，或大於其他選項的值
      "    # \u4ee3\u78bc\u8981\u5728\u9078\u9805\u7bc4\u570d\u5916\uff1a\u8ca0\u6578\uff0c\u6216\u5927\u65bc\u5176\u4ed6\u9078\u9805\u7684\u503c",
      "    is_na <- is_na & (labs < 0 | labs > max(c(-Inf, labs[!is_na])))",
      "  }",
      paste0("  x <- ", obj, "[[col]]"),
      "  hit <- if (is.numeric(x)) {",
      "    x %in% labs[is_na]",
      "  } else {",
      "    trimws(x) %in% trimws(labs[is_na])",
      "  }",
      paste0("  ", obj, "[[col]][hit] <- NA"),
      "}"
    )
  }
  # 關鍵字裡的特殊字元（括號、點）要先跳脫才能放進正規表示式
  words <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", keywords)
  header <- c(
    # 原文：# 數值標籤含這些字的值，視為遺漏值代碼（用 | 接起來，表示「或」）
    "# \u6578\u503c\u6a19\u7c64\u542b\u9019\u4e9b\u5b57\u7684\u503c\uff0c\u8996\u70ba\u907a\u6f0f\u503c\u4ee3\u78bc\uff08\u7528 | \u63a5\u8d77\u4f86\uff0c\u8868\u793a\u300c\u6216\u300d\uff09",
    paste0("na_words <- paste(", r_str(words), ", collapse = \"|\")"),
    if (length(exclude) > 0) {
      # 原文：# 不處理： | 、 | （如 ID 直欄）
      paste0("# \u4e0d\u8655\u7406\uff1a", paste(exclude, collapse = "\u3001"), "\uff08\u5982 ID \u76f4\u6b04\uff09")
    }
  )
  body <- paste(vapply(seq_along(f$obj), one, character(1)), collapse = "\n\n")
  # 原文：))   # 檢查：各直欄 NA 數
  check <- paste0("colSums(is.na(", f$obj[1], "))   # \u6aa2\u67e5\uff1a\u5404\u76f4\u6b04 NA \u6578")
  list(
    tidy = code_lines("library(haven)", "", header, "", body, "", check),
    base = code_lines(header, "", body, "", check)
  )
}

#' 各檔 ID 欄名不同時，先把 ID 改成共同名稱的程式碼（同名時回傳 NULL）
#' @noRd
code_rename_ids <- function(f, by_vars, id_cols) {
  if (is.null(id_cols) || length(id_cols) != length(f$obj)) return(NULL)
  differs <- which(!purrr::map_lgl(id_cols, identical, by_vars))
  if (length(differs) == 0) return(NULL)
  tidy <- vapply(differs, function(i) {
    pairs <- paste(r_col(by_vars), "=", r_col(id_cols[[i]]), collapse = ", ")
    paste0(f$obj[i], " <- rename(", f$obj[i], ", ", pairs, ")")
  }, character(1))
  base <- vapply(differs, function(i) {
    obj <- f$obj[i]
    paste0(
      "names(", obj, ")[match(", r_str(id_cols[[i]]), ", names(", obj, "))] <- ",
      r_str(by_vars)
    )
  }, character(1))
  # 原文：# 0. 各檔的 ID 直欄名稱不同：先改成相同的名稱（ | 、 | ）
  note <- paste0("# 0. \u5404\u6a94\u7684 ID \u76f4\u6b04\u540d\u7a31\u4e0d\u540c\uff1a\u5148\u6539\u6210\u76f8\u540c\u7684\u540d\u7a31\uff08", paste(by_vars, collapse = "\u3001"), "\uff09")
  list(tidy = c(note, tidy, ""), base = c(note, base, ""))
}

#' ID 型別不一致（一波是數字、一波是文字）時，先都轉成文字的程式碼
#'
#' 和 app 相同：只有型別不一致時才轉；數字不用科學記號、文字去掉前後空白。
#' 型別未知（沒有上傳檔案）時回傳 NULL。
#' @param idx 檔案在 f 中的位置
#' @param cols_by_file 各檔原本的 ID 欄名（list，查型別用）
#' @param out_cols 改名後的 ID 欄名（程式碼中用這個名稱）
#' @noRd
code_ids_to_text <- function(f, idx, cols_by_file, out_cols) {
  if (is.null(f$types)) return(NULL)
  lines <- character(0)
  for (k in seq_along(out_cols)) {
    kinds <- vapply(seq_along(idx), function(j) {
      type <- code_type_of(f, idx[j], cols_by_file[[j]][k])
      if (is.na(type)) NA_character_ else sub("\\+labels$", "", type)
    }, character(1))
    if (anyNA(kinds) || length(unique(kinds)) <= 1) next
    for (j in seq_along(idx)) {
      target <- r_dollar(f$obj[idx[j]], out_cols[k])
      lines <- c(lines, if (kinds[j] == "numeric") {
        paste0(target, " <- ", r_num_to_text(target))
      } else {
        paste0(target, " <- trimws(", target, ")")
      })
    }
  }
  if (length(lines) == 0) return(NULL)
  c(
    # 原文：# ID 一波是數字、一波是文字：先都轉成文字再比對
    "# ID \u4e00\u6ce2\u662f\u6578\u5b57\u3001\u4e00\u6ce2\u662f\u6587\u5b57\uff1a\u5148\u90fd\u8f49\u6210\u6587\u5b57\u518d\u6bd4\u5c0d",
    # 原文：# （formatC() 讓 100000 不會變成 1e+05）
    "# \uff08formatC() \u8b93 100000 \u4e0d\u6703\u8b8a\u6210 1e+05\uff09",
    lines,
    ""
  )
}

#' ID 一波是數字、一波是文字，比對時轉成了文字：結果裡的 ID 改回第一個檔案的型別（數字）
#'
#' 和 app 一樣（keys_restorable()）：第一個檔案是數字、結果裡每個值都能原樣轉回數字時才改。
#' 不用轉（型別相同、型別未知、第一個檔案是文字）時 NULL。
#' @noRd
code_ids_restore <- function(f, cols_by_file, out_cols) {
  if (is.null(f$types)) return(NULL)
  lines <- character(0)
  for (k in seq_along(out_cols)) {
    kinds <- vapply(seq_along(f$obj), function(j) {
      type <- code_type_of(f, j, cols_by_file[[j]][k])
      if (is.na(type)) NA_character_ else sub("\\+labels$", "", type)
    }, character(1))
    if (anyNA(kinds) || length(unique(kinds)) <= 1 || kinds[1] != "numeric") next
    target <- r_dollar("joined", out_cols[k])
    lines <- c(
      lines,
      paste0("id_num <- suppressWarnings(as.numeric(", target, "))"),
      paste0("same <- trimws(formatC(id_num, format = \"fg\", digits = 15)) == ", target),
      paste0("if (all(is.na(", target, ") | same, na.rm = TRUE)) ", target, " <- id_num")
    )
  }
  if (length(lines) == 0) return(NULL)
  c(
    # 原文：# 結果裡的 ID 照第一個檔案用數字（和 app 一樣；有 007、A03 這種值時留文字）
    "# \u7d50\u679c\u88e1\u7684 ID \u7167\u7b2c\u4e00\u500b\u6a94\u6848\u7528\u6578\u5b57\uff08\u548c app \u4e00\u6a23\uff1b\u6709 007\u3001A03 \u9019\u7a2e\u503c\u6642\u7559\u6587\u5b57\uff09",
    lines,
    ""
  )
}

code_join <- function(f, by_vars, join_method, id_cols = NULL,
                      id_normalize = character(0), constant_cols = character(0)) {
  if (length(by_vars) == 0) by_vars <- "id"
  if (length(join_method) == 0 || !join_method %in% KIT_JOIN_METHODS) {
    join_method <- "left_join"
  }
  if (is.null(id_cols) || length(id_cols) != length(f$obj)) {
    id_cols <- rep(list(by_vars), length(f$obj))
  }
  renames <- code_rename_ids(f, by_vars, id_cols)
  to_text <- code_ids_to_text(f, seq_along(f$obj), id_cols, by_vars)
  normalize <- code_normalize_ids(f, by_vars, id_normalize)
  if (!is.null(normalize)) to_text <- c(to_text, normalize)
  restore <- if (is.null(normalize)) code_ids_restore(f, id_cols, by_vars)
  # base R：merge() 照文字排序（1、10、2…）；上面的 if 不一定會把 ID 轉回數字，註解兩種都說
  restore_base <- if (!is.null(restore)) {
    c(
      utils::head(restore, -1),
      # 原文：# 再照 ID 排一次：上面轉回數字時照數字排（1、2…10）；留文字時照文字排（1、10、2…）
      "# \u518d\u7167 ID \u6392\u4e00\u6b21\uff1a\u4e0a\u9762\u8f49\u56de\u6578\u5b57\u6642\u7167\u6578\u5b57\u6392\uff081\u30012\u202610\uff09\uff1b\u7559\u6587\u5b57\u6642\u7167\u6587\u5b57\u6392\uff081\u300110\u30012\u2026\uff09",
      paste0("joined <- joined[order(", paste(vapply(by_vars, r_dollar, character(1), obj = "joined", USE.NAMES = FALSE), collapse = ", "), "), ]"),
      "rownames(joined) <- NULL",
      ""
    )
  }
  # ID 一開始就是文字（某個檔案的 ID 是文字，或去前導 0 時先轉成文字），上面也不轉回數字：
  # merge() 照文字排，註解也說「1、10、2…」
  id_text <- is.null(restore) && (!is.null(normalize) || any(vapply(seq_along(f$obj), function(j) {
    types <- vapply(id_cols[[j]], function(col) code_type_of(f, j, col), character(1))
    any(!is.na(types) & sub("\\+labels$", "", types) == "character")
  }, logical(1))))
  wide <- paste0("wide_", seq_along(f$obj))
  suffix <- join_suffix(f$wave)
  constant <- code_constant_cols(setdiff(constant_cols, by_vars), suffix)

  tidy_rename <- paste0(
    wide, " <- rename_with(", f$obj, ", ~ paste0(.x, ", vapply(suffix, r_str, ""), "), ",
    r_minus_cols(by_vars), ")"
  )
  tidy_join <- c(
    paste0("joined <- ", wide[1], " |>"),
    paste0(
      "  ", join_method, "(", wide[-1], ", by = ", r_str(by_vars),
      ", na_matches = \"never\")",
      c(rep(" |>", length(wide) - 2), "")
    )
  )

  keep_test <- if (length(by_vars) == 1) {
    function(w) paste0("names(", w, ") != ", r_str(by_vars))
  } else {
    function(w) paste0("!names(", w, ") %in% ", r_str(by_vars))
  }
  base_rename <- vapply(seq_along(wide), function(i) {
    code_lines(
      paste0(wide[i], " <- ", f$obj[i]),
      paste0("to_rename <- ", keep_test(wide[i])),
      paste0(
        "names(", wide[i], ")[to_rename] <- paste0(names(", wide[i],
        ")[to_rename], ", r_str(suffix[i]), ")"
      )
    )
  }, character(1))
  # 「要保留哪些人」的選項只寫白話，dplyr 的函式名稱寫在這裡
  # 原文：#    「 | 」就是 
  method_note <- paste0("#    \u300c", kit_join_method_short(join_method), "\u300d\u5c31\u662f ", join_method, "()")
  merge_arg <- paste0(
    switch(join_method,
      left_join = ", all.x = TRUE",
      full_join = ", all = TRUE",
      ""
    ),
    # incomparables 只能用在單一 ID 欄
    if (length(by_vars) == 1) ", incomparables = NA"
  )
  base_join <- c(
    paste0(
      "joined <- merge(", wide[1], ", ", wide[2],
      ", by = ", r_str(by_vars), merge_arg, ")"
    ),
    if (length(wide) > 2) {
      paste0(
        "joined <- merge(joined, ", wide[-(1:2)],
        ", by = ", r_str(by_vars), merge_arg, ")"
      )
    }
  )
  merge_note <- c(
    switch(join_method,
      # 原文：# all.x = TRUE 相當於 left_join；merge() 會依 key 重新排序
      left_join = "# all.x = TRUE \u76f8\u7576\u65bc left_join\uff1bmerge() \u6703\u4f9d key \u91cd\u65b0\u6392\u5e8f",
      # 原文：# all = TRUE 相當於 full_join；merge() 會依 key 重新排序
      full_join = "# all = TRUE \u76f8\u7576\u65bc full_join\uff1bmerge() \u6703\u4f9d key \u91cd\u65b0\u6392\u5e8f",
      # 原文：# 不加 all 參數相當於 inner_join；merge() 會依 key 重新排序
      "# \u4e0d\u52a0 all \u53c3\u6578\u76f8\u7576\u65bc inner_join\uff1bmerge() \u6703\u4f9d key \u91cd\u65b0\u6392\u5e8f"
    ),
    if (length(by_vars) == 1) {
      # 原文：# incomparables = NA：ID 空白的橫列不互相配對（和 app 一樣）
      "# incomparables = NA\uff1aID \u7a7a\u767d\u7684\u6a6b\u5217\u4e0d\u4e92\u76f8\u914d\u5c0d\uff08\u548c app \u4e00\u6a23\uff09"
    } else {
      # 原文：# 注意：多個 ID 直欄時 merge() 會把 ID 空白的橫列互相配對；請先刪掉 ID 空白的橫列
      "# \u6ce8\u610f\uff1a\u591a\u500b ID \u76f4\u6b04\u6642 merge() \u6703\u628a ID \u7a7a\u767d\u7684\u6a6b\u5217\u4e92\u76f8\u914d\u5c0d\uff1b\u8acb\u5148\u522a\u6389 ID \u7a7a\u767d\u7684\u6a6b\u5217"
    },
    # 原文：# ID 是文字：merge() 照文字排（1、10、2…）
    if (id_text) "# ID \u662f\u6587\u5b57\uff1amerge() \u7167\u6587\u5b57\u6392\uff081\u300110\u30012\u2026\uff09",
    # 原文：# 橫列順序可能和 app 的下載不同：app 照第一個檔案的順序，後面檔案才有的人接在後面
    "# \u6a6b\u5217\u9806\u5e8f\u53ef\u80fd\u548c app \u7684\u4e0b\u8f09\u4e0d\u540c\uff1aapp \u7167\u7b2c\u4e00\u500b\u6a94\u6848\u7684\u9806\u5e8f\uff0c\u5f8c\u9762\u6a94\u6848\u624d\u6709\u7684\u4eba\u63a5\u5728\u5f8c\u9762"
  )

  list(
    tidy = code_lines(
      "library(dplyr)", "",
      renames$tidy,
      to_text,
      # 原文：# 1. 非 ID 直欄加上波次後綴，避免同名直欄衝突
      "# 1. \u975e ID \u76f4\u6b04\u52a0\u4e0a\u6ce2\u6b21\u5f8c\u7db4\uff0c\u907f\u514d\u540c\u540d\u76f4\u6b04\u885d\u7a81",
      tidy_rename, "",
      # 原文：# 2. 依序合併；na_matches = \"never\"：ID 空白的橫列不互相配對（和 app 一樣）
      "# 2. \u4f9d\u5e8f\u5408\u4f75\uff1bna_matches = \"never\"\uff1aID \u7a7a\u767d\u7684\u6a6b\u5217\u4e0d\u4e92\u76f8\u914d\u5c0d\uff08\u548c app \u4e00\u6a23\uff09",
      method_note,
      tidy_join, "",
      restore,
      constant$tidy,
      # 原文：dim(joined)   # 橫列數、直欄數
      "dim(joined)   # \u6a6b\u5217\u6578\u3001\u76f4\u6b04\u6578"
    ),
    base = code_lines(
      renames$base,
      to_text,
      # 原文：# 1. 非 ID 直欄加上波次後綴，避免同名直欄衝突
      "# 1. \u975e ID \u76f4\u6b04\u52a0\u4e0a\u6ce2\u6b21\u5f8c\u7db4\uff0c\u907f\u514d\u540c\u540d\u76f4\u6b04\u885d\u7a81",
      paste(base_rename, collapse = "\n\n"), "",
      # 原文：# 2. 依序合併
      "# 2. \u4f9d\u5e8f\u5408\u4f75",
      merge_note,
      base_join, "",
      restore_base,
      constant$base,
      # 原文：dim(joined)   # 橫列數、直欄數
      "dim(joined)   # \u6a6b\u5217\u6578\u3001\u76f4\u6b04\u6578"
    )
  )
}

#' ID 比對前的標準化（去掉前導零、不分大小寫）；ID 先轉成文字
#' @noRd
code_normalize_ids <- function(f, by_vars, how) {
  how <- intersect(how, c("zeros", "case"))
  if (length(how) == 0) return(NULL)
  norm <- function(v) {
    if ("zeros" %in% how) v <- paste0("sub(\"^0+(?=[0-9A-Za-z])\", \"\", ", v, ", perl = TRUE)")
    if ("case" %in% how) v <- paste0("toupper(", v, ")")
    v
  }
  # 和 app 一樣：標準化只用來認出同一個 ID，寫出來的是最先出現的寫法（照檔案順序）
  lines <- unlist(lapply(by_vars, function(col) {
    raw <- paste0("as.character(", vapply(f$obj, r_dollar, character(1), col = col, USE.NAMES = FALSE), ")")
    c(
      paste0("id_raw <- c(", paste(raw, collapse = ", "), ")"),
      paste0("id_key <- ", norm("id_raw")),
      paste0(vapply(f$obj, r_dollar, character(1), col = col, USE.NAMES = FALSE),
             " <- id_raw[match(", vapply(raw, norm, character(1), USE.NAMES = FALSE), ", id_key)]")
    )
  }))
  # 原文：去掉前導零 | 不分大小寫
  what <- c(zeros = "\u53bb\u6389\u524d\u5c0e\u96f6", case = "\u4e0d\u5206\u5927\u5c0f\u5beb")
  c(
    # 原文：# ID 比對前標準化： | 、
    paste0("# ID \u6bd4\u5c0d\u524d\u6a19\u6e96\u5316\uff1a", paste(what[how], collapse = "\u3001")),
    # 原文：# 結果裡的 ID 照最先出現的寫法（照檔案順序；例如第一個檔案寫 001，結果也寫 001）
    "# \u7d50\u679c\u88e1\u7684 ID \u7167\u6700\u5148\u51fa\u73fe\u7684\u5beb\u6cd5\uff08\u7167\u6a94\u6848\u9806\u5e8f\uff1b\u4f8b\u5982\u7b2c\u4e00\u500b\u6a94\u6848\u5beb 001\uff0c\u7d50\u679c\u4e5f\u5beb 001\uff09",
    lines, ""
  )
}

#' 不分波次的欄位：合成一欄，取最早有值的那一波
#' @noRd
code_constant_cols <- function(cols, suffix) {
  if (length(cols) == 0) return(list(tidy = NULL, base = NULL))
  # 原文：# 3. 不分波次的直欄只留一個直欄：取最早有值的那一波（app 另外會列出各波值不一樣的人數）
  note <- "# 3. \u4e0d\u5206\u6ce2\u6b21\u7684\u76f4\u6b04\u53ea\u7559\u4e00\u500b\u76f4\u6b04\uff1a\u53d6\u6700\u65e9\u6709\u503c\u7684\u90a3\u4e00\u6ce2\uff08app \u53e6\u5916\u6703\u5217\u51fa\u5404\u6ce2\u503c\u4e0d\u4e00\u6a23\u7684\u4eba\u6578\uff09"
  tidy <- unlist(lapply(cols, function(col) {
    wide <- paste0(col, suffix)
    c(
      paste0("joined <- mutate(joined, ", r_col(col), " = coalesce(",
             paste(vapply(wide, r_col, ""), collapse = ", "), "), .keep = \"unused\")")
    )
  }))
  base <- unlist(lapply(cols, function(col) {
    wide <- paste0(col, suffix)
    c(
      paste0("joined[[", r_str(col), "]] <- joined[[", r_str(wide[1]), "]]"),
      paste0("for (w in ", r_str(wide[-1]), ") {"),
      paste0("  fill <- is.na(joined[[", r_str(col), "]])"),
      paste0("  joined[[", r_str(col), "]][fill] <- joined[[w]][fill]"),
      "}",
      paste0("joined <- joined[, setdiff(names(joined), ", r_str(wide), ")]")
    )
  }))
  list(tidy = c(note, tidy, ""), base = c(note, base, ""))
}

#' ④ 各波型別不同的同名欄：先都轉成文字（和 app 相同；有數值標籤的用標籤文字）
#' @noRd
code_stack_to_text <- function(f) {
  if (is.null(f$types) || is.null(f$cols)) return(NULL)
  all_cols <- unique(unlist(f$cols))
  lines <- character(0)
  for (col in all_cols) {
    types <- vapply(seq_along(f$obj), function(i) {
      if (col %in% f$cols[[i]]) code_type_of(f, i, col) else NA_character_
    }, character(1))
    sigs <- sub("\\+labels$", "", types)
    if (length(unique(stats::na.omit(sigs[sigs != "empty"]))) <= 1) next
    for (i in which(!is.na(types))) {
      target <- r_dollar(f$obj[i], col)
      lines <- c(lines, if (grepl("\\+labels$", types[i])) {
        paste0(target, " <- as.character(haven::as_factor(", target, "))")
      } else if (sigs[i] == "numeric") {
        paste0(target, " <- ", r_num_to_text(target))
      } else {
        paste0(target, " <- as.character(", target, ")")
      })
    }
  }
  if (length(lines) == 0) return(NULL)
  # 原文：# 這些直欄在各波的型別不同（一波數字、一波文字）：先都轉成文字
  c("# \u9019\u4e9b\u76f4\u6b04\u5728\u5404\u6ce2\u7684\u578b\u5225\u4e0d\u540c\uff08\u4e00\u6ce2\u6578\u5b57\u3001\u4e00\u6ce2\u6587\u5b57\uff09\uff1a\u5148\u90fd\u8f49\u6210\u6587\u5b57", lines, "")
}

#' 疊加的程式碼
#' @param id_cols 各檔的 ID 直欄（list；各檔欄名不同時先改成第 1 個檔案的名稱）；NULL = 同名
#' @param id_vars 疊加時的 ID 直欄（stack_id_vars()；ID 標準化用）
#' @param id_normalize ID 標準化（"zeros"、"case"）
#' @noRd
code_stack <- function(f, id_cols = NULL, id_vars = NULL, id_normalize = character(0)) {
  renames <- NULL
  if (!is.null(id_cols) && length(id_cols) == length(f$obj) && length(id_cols[[1]]) > 0) {
    by_vars <- id_cols[[1]]
    renames <- code_rename_ids(f, by_vars, id_cols)
    # 改名以後的欄名、型別（後面判斷型別要不要統一用）
    for (i in seq_along(f$obj)) {
      if (!is.null(f$cols) && length(id_cols[[i]]) == length(by_vars)) {
        f$cols[[i]][match(id_cols[[i]], f$cols[[i]])] <- by_vars
      }
      if (!is.null(f$types) && length(id_cols[[i]]) == length(by_vars)) {
        names(f$types[[i]])[match(id_cols[[i]], names(f$types[[i]]))] <- by_vars
      }
    }
    id_vars <- by_vars
  }
  normalize <- if (length(id_vars) > 0) code_normalize_ids(f, id_vars, id_normalize)
  if (!is.null(normalize) && !is.null(f$types)) {
    # 標準化以後 ID 都是文字：不用再統一型別
    for (i in seq_along(f$types)) {
      hit <- intersect(id_vars, names(f$types[[i]]))
      f$types[[i]][hit] <- "character"
    }
  }
  wave_col <- if (is.null(f$cols)) "wave" else unused_name("wave", unlist(f$cols))
  wave_str <- r_str(wave_col)
  long <- paste0("long_", seq_along(f$obj))
  to_text <- c(renames$tidy, normalize, code_stack_to_text(f))
  to_text_base <- c(renames$base, normalize, code_stack_to_text(f))
  waves <- vapply(f$wave, r_str, character(1), USE.NAMES = FALSE)
  # 直欄順序和 app 的下載一樣（mod_stack.R 的 export_cols()）：ID 直欄放最前面，接著是波次直欄
  all_names <- c(wave_col, unique(unlist(f$cols)))
  key_cols <- intersect(unique(c(id_vars, guess_id_cols(all_names), wave_col)), all_names)
  if (is.null(f$cols)) key_cols <- unique(c(id_vars, wave_col))
  key_str <- r_str(key_cols)
  list(
    tidy = code_lines(
      "library(dplyr)", "",
      to_text,
      # 原文：：用 list() 裡的名稱（波次）建立  |  直欄
      paste0("# .id = ", wave_str, "\uff1a\u7528 list() \u88e1\u7684\u540d\u7a31\uff08\u6ce2\u6b21\uff09\u5efa\u7acb ", wave_col, " \u76f4\u6b04"),
      "stacked <- bind_rows(",
      "  list(",
      paste0("    ", waves, " = ", f$obj, c(rep(",", length(f$obj) - 1), "")),
      "  ),",
      paste0("  .id = ", wave_str),
      ")",
      # 原文：# 直欄順序和 app 的下載一樣：ID 直欄放最前面，接著是  | 
      paste0("# \u76f4\u6b04\u9806\u5e8f\u548c app \u7684\u4e0b\u8f09\u4e00\u6a23\uff1aID \u76f4\u6b04\u653e\u6700\u524d\u9762\uff0c\u63a5\u8457\u662f ", wave_col),
      paste0("stacked <- relocate(stacked, all_of(", key_str, "))"),
      "",
      # 原文：)   # 各波次橫列數
      paste0("count(stacked, ", r_col(wave_col), ")   # \u5404\u6ce2\u6b21\u6a6b\u5217\u6578")
    ),
    base = code_lines(
      to_text_base,
      # 原文：# 1. 每個檔案加上  |  直欄
      paste0("# 1. \u6bcf\u500b\u6a94\u6848\u52a0\u4e0a ", wave_col, " \u76f4\u6b04"),
      paste0(long, " <- ", f$obj, "\n", long, "[[", wave_str, "]] <- ", waves),
      "",
      # 原文：# 2. rbind() 需要直欄相同：先補上缺少的直欄（填 NA）
      "# 2. rbind() \u9700\u8981\u76f4\u6b04\u76f8\u540c\uff1a\u5148\u88dc\u4e0a\u7f3a\u5c11\u7684\u76f4\u6b04\uff08\u586b NA\uff09",
      paste0(
        "all_cols <- unique(c(",
        paste0("names(", long, ")", collapse = ", "),
        "))"
      ),
      paste0(long, "[setdiff(all_cols, names(", long, "))] <- NA"),
      "",
      # 原文：# 3. 上下疊起來；直欄順序和 app 的下載一樣：ID 直欄放最前面，接著是  | 
      paste0("# 3. \u4e0a\u4e0b\u758a\u8d77\u4f86\uff1b\u76f4\u6b04\u9806\u5e8f\u548c app \u7684\u4e0b\u8f09\u4e00\u6a23\uff1aID \u76f4\u6b04\u653e\u6700\u524d\u9762\uff0c\u63a5\u8457\u662f ", wave_col),
      paste0("stacked <- rbind(", paste(long, collapse = ", "), ")"),
      paste0("key_cols <- ", key_str),
      "stacked <- stacked[c(key_cols, setdiff(names(stacked), key_cols))]",
      "",
      # 原文：]])   # 各波次橫列數
      paste0("table(stacked[[", wave_str, "]])   # \u5404\u6ce2\u6b21\u6a6b\u5217\u6578")
    )
  )
}

#' 流失樣本的程式碼
#'
#' @param follow_i 後期是第幾個檔案；可以好幾個（三波時 t2、t3），每個後期加一個流失直欄
#' @param flag_name 各後期的流失直欄名稱（和 follow_i 一樣長；只給一個時共用）
#' @param follow_id_vars 後期的 ID 直欄：各後期同名時給一個字串向量；各後期的名稱不同
#'   （w2id、w3_id）時給 list，每個後期一組（依序對應 follow_i）
#' @noRd
code_attrition <- function(f, base_i, follow_i, id_vars, follow_id_vars = id_vars,
                           flag_name = "attrition", id_normalize = character(0)) {
  id_normalize <- intersect(id_normalize, c("zeros", "case"))
  norm_fn <- code_norm_id_fn(id_normalize)
  if (length(id_vars) == 0) id_vars <- "id"
  if (length(base_i) == 0 || is.na(base_i)) base_i <- 1L
  follow_i <- follow_i[!is.na(follow_i)]
  if (length(follow_i) == 0) {
    follow_i <- min(2L, length(f$obj))
  }
  # 每個後期一組 ID 直欄；個數和前期不一樣（還沒選）時用前期的
  follow_list <- if (is.list(follow_id_vars)) follow_id_vars else list(follow_id_vars)
  if (length(follow_list) == 0) follow_list <- list(id_vars)
  follow_list <- lapply(rep_len(follow_list, length(follow_i)), function(v) {
    if (length(v) != length(id_vars)) id_vars else v
  })
  flag_name <- rep_len(flag_name %||% "attrition", length(follow_i))
  if (length(follow_i) == 1) {
    one <- code_attrition_one(f, base_i, follow_i, id_vars, follow_list[[1]], flag_name, used = character(0),
                              norm = length(id_normalize) > 0)
    to_text <- if (isTRUE(one$text)) code_id_text_fn()
    return(list(
      tidy = code_lines(
        "library(dplyr)", "",
        to_text, norm_fn, one$rule, one$lead, one$tidy_body, "",
        paste0("count(attrition_df, ", one$flag_col, ")")
      ),
      base = code_lines(
        to_text, norm_fn, one$rule, one$lead, one$base_body, "",
        paste0("table(attrition_df[[", r_str(one$flag), "]], useNA = \"ifany\")")
      )
    ))
  }
  # 好幾個後期：前期一路加上 attrition_t2、attrition_t3
  used <- character(0)
  parts <- vector("list", length(follow_i))
  for (j in seq_along(follow_i)) {
    parts[[j]] <- code_attrition_one(f, base_i, follow_i[j], id_vars, follow_list[[j]], flag_name[j],
                                     used = used, first = j == 1, norm = length(id_normalize) > 0)
    used <- c(used, parts[[j]]$flag)
  }
  # 比對時把 ID 轉成文字的 id_text()：有後期要用時寫一次
  to_text <- c(if (any(vapply(parts, function(x) isTRUE(x$text), logical(1)))) code_id_text_fn(), norm_fn)
  block <- function(body) unlist(lapply(parts, function(x) c(x$rule, x$lead, x[[body]], "")))
  list(
    tidy = code_lines(
      "library(dplyr)", "",
      to_text, block("tidy_body"),
      vapply(parts, function(x) paste0("count(attrition_df, ", x$flag_col, ")"), character(1))
    ),
    base = code_lines(
      to_text, block("base_body"),
      vapply(parts, function(x) {
        paste0("table(attrition_df[[", r_str(x$flag), "]], useNA = \"ifany\")")
      }, character(1))
    )
  )
}

#' 一個後期的流失程式碼片段（code_attrition() 組起來）
#' @param used 前面的後期已經用掉的流失直欄名稱
#' @param first 是不是第一段：第一段從前期的資料開始，後面的接著 attrition_df 加直欄
#' @noRd
code_attrition_one <- function(f, base_i, follow_i, id_vars, follow_id_vars, flag_name,
                               used = character(0), first = TRUE, norm = FALSE) {
  # 前後期的 ID 型別不同（w1_id 是數字、w4id 是文字）：比對時套上 id_text()（code_id_text_fn()）
  # 轉成文字；勾了 ID 標準化時套上 norm_id()（code_norm_id_fn()，也會轉成文字）。前期資料裡的 ID 不改
  differ <- code_id_kinds_differ(f, base_i, follow_i, id_vars, follow_id_vars)
  nid <- function(expr, k = 1L) {
    if (isTRUE(norm)) {
      paste0("norm_id(", expr, ")")
    } else if (isTRUE(differ[k])) {
      paste0("id_text(", expr, ")")
    } else {
      expr
    }
  }
  base_obj <- f$obj[base_i]
  follow_obj <- f$obj[follow_i]
  flag <- if (is.null(f$cols)) {
    unused_name(flag_name, used)
  } else {
    unused_name(flag_name, c(f$cols[[base_i]], used))
  }
  flag_col <- r_col(flag)
  from <- if (first) base_obj else "attrition_df"
  rule <- paste0(
    # 原文：# 前期（ | ）的 ID 有出現在後期（ | ）→ 0 留存，否則 1 流失；
    "# \u524d\u671f\uff08", base_obj, "\uff09\u7684 ID \u6709\u51fa\u73fe\u5728\u5f8c\u671f\uff08", follow_obj, "\uff09\u2192 0 \u7559\u5b58\uff0c\u5426\u5247 1 \u6d41\u5931\uff1b",
    # 原文：ID 空白 → NA
    "ID \u7a7a\u767d \u2192 NA"
  )
  if (length(id_vars) == 1) {
    id <- r_col(id_vars)
    lead <- c(
      paste0(
        "followup_ids <- ", nid(r_dollar(follow_obj, follow_id_vars)),
        "[!is.na(", r_dollar(follow_obj, follow_id_vars), ")]"
      ),
      ""
    )
    tidy_body <- c(
      paste0("attrition_df <- ", from, " |>"),
      if (identical(nid(id), id)) {
        paste0(
          "  mutate(", flag_col, " = if_else(is.na(", id, "), NA, if_else(",
          nid(id), " %in% followup_ids, 0, 1)))"
        )
      } else {
        # 套上 id_text()、norm_id() 時一行太長：分兩行
        c(
          paste0("  mutate(", flag_col, " = if_else(is.na(", id, "), NA,"),
          paste0("    if_else(", nid(id), " %in% followup_ids, 0, 1)))")
        )
      }
    )
    # 分成幾行寫，每行不超過 70 欄（「用 R 怎麼做」的寬度）
    base_body <- c(
      if (first) paste0("attrition_df <- ", base_obj),
      paste0("ids <- ", nid(r_dollar("attrition_df", id_vars))),
      "flag <- ifelse(ids %in% followup_ids, 0, 1)",
      "flag[is.na(ids)] <- NA",
      paste0("attrition_df[[", r_str(flag), "]] <- flag")
    )
  } else {
    key_of <- function(obj, cols) {
      exprs <- vapply(seq_along(cols), function(k) nid(r_dollar(obj, cols[k]), k), character(1))
      paste0("paste(", paste(exprs, collapse = ", "), ")")
    }
    any_na <- function(obj, cols) {
      paste(paste0("is.na(", r_dollar(obj, cols), ")"), collapse = " | ")
    }
    lead <- c(
      # 原文：# 多個 ID 直欄：先用 paste() 黏成一個比對用的鍵；ID 有空白的橫列不算
      "# \u591a\u500b ID \u76f4\u6b04\uff1a\u5148\u7528 paste() \u9ecf\u6210\u4e00\u500b\u6bd4\u5c0d\u7528\u7684\u9375\uff1bID \u6709\u7a7a\u767d\u7684\u6a6b\u5217\u4e0d\u7b97",
      paste0("followup_key <- ", key_of(follow_obj, follow_id_vars)),
      paste0("followup_na <- ", any_na(follow_obj, follow_id_vars)),
      "followup_key <- followup_key[!followup_na]",
      ""
    )
    tidy_body <- c(
      paste0("attrition_df <- ", from, " |>"),
      paste0(
        "  mutate(", flag_col, " = if_else(",
        paste(paste0("is.na(", r_col(id_vars), ")"), collapse = " | "),
        ", NA, if_else(paste(",
        paste(vapply(seq_along(id_vars), function(k) nid(r_col(id_vars[k]), k), character(1)), collapse = ", "),
        ") %in% followup_key, 0, 1)))"
      )
    )
    base_body <- c(
      if (first) paste0("attrition_df <- ", base_obj),
      paste0("key <- ", key_of("attrition_df", id_vars)),
      "flag <- ifelse(key %in% followup_key, 0, 1)",
      paste0("flag[", any_na("attrition_df", id_vars), "] <- NA"),
      paste0("attrition_df[[", r_str(flag), "]] <- flag")
    )
  }

  list(text = !isTRUE(norm) && any(differ), rule = rule, lead = lead, tidy_body = tidy_body,
       base_body = base_body, flag = flag, flag_col = flag_col)
}

#' 流失樣本前後期的 ID 型別不同時，比對用的 id_text()：轉成文字（數字不用科學記號、
#' 文字去掉前後空白），只用在比對，前期資料裡的 ID 不改（和 app 一樣）
#' @noRd
code_id_text_fn <- function() {
  c(
    # 原文：# ID 一波是數字、一波是文字：比對時先都轉成文字（formatC() 讓 100000
    "# ID \u4e00\u6ce2\u662f\u6578\u5b57\u3001\u4e00\u6ce2\u662f\u6587\u5b57\uff1a\u6bd4\u5c0d\u6642\u5148\u90fd\u8f49\u6210\u6587\u5b57\uff08formatC() \u8b93 100000",
    # 原文：# 不會變成 1e+05）；只用在比對，前期資料裡的 ID 不改
    "# \u4e0d\u6703\u8b8a\u6210 1e+05\uff09\uff1b\u53ea\u7528\u5728\u6bd4\u5c0d\uff0c\u524d\u671f\u8cc7\u6599\u88e1\u7684 ID \u4e0d\u6539",
    "id_text <- function(x) {",
    "  if (is.numeric(x)) {",
    "    x <- ifelse(is.na(x), NA,",
    "                formatC(as.numeric(x), format = \"fg\", digits = 15))",
    "  }",
    "  trimws(as.character(x))",
    "}",
    ""
  )
}

#' 流失樣本前期、後期的每個 ID 欄型別是否不同（一邊數字、一邊文字）；型別未知時 FALSE
#' @noRd
code_id_kinds_differ <- function(f, base_i, follow_i, id_vars, follow_id_vars) {
  if (is.null(f$types)) return(rep(FALSE, length(id_vars)))
  vapply(seq_along(id_vars), function(k) {
    kinds <- vapply(list(c(base_i, id_vars[k]), c(follow_i, follow_id_vars[k])), function(s) {
      type <- code_type_of(f, as.integer(s[1]), s[2])
      if (is.na(type)) NA_character_ else sub("\\+labels$", "", type)
    }, character(1))
    !anyNA(kinds) && length(unique(kinds)) > 1
  }, logical(1))
}

#' 流失樣本勾了 ID 標準化時的 norm_id() 函式（只用在比對，前期資料裡的 ID 不改）
#' @noRd
code_norm_id_fn <- function(how) {
  if (length(how) == 0) return(NULL)
  # 原文：去掉前導零 | 不分大小寫（一律大寫）
  what <- c(zeros = "\u53bb\u6389\u524d\u5c0e\u96f6", case = "\u4e0d\u5206\u5927\u5c0f\u5beb\uff08\u4e00\u5f8b\u5927\u5beb\uff09")
  c(
    # 原文：# ID 比對前標準化： | 、 | ；只用在比對，前期資料裡的 ID 不改
    paste0("# ID \u6bd4\u5c0d\u524d\u6a19\u6e96\u5316\uff1a", paste(what[how], collapse = "\u3001"), "\uff1b\u53ea\u7528\u5728\u6bd4\u5c0d\uff0c\u524d\u671f\u8cc7\u6599\u88e1\u7684 ID \u4e0d\u6539"),
    "norm_id <- function(x) {",
    "  if (is.numeric(x)) x <- ifelse(is.na(x), NA, trimws(formatC(as.numeric(x), format = \"fg\", digits = 15)))",
    "  x <- trimws(as.character(x))",
    if ("zeros" %in% how) "  x <- sub(\"^0+(?=[0-9A-Za-z])\", \"\", x, perl = TRUE)",
    if ("case" %in% how) "  x <- toupper(x)",
    "  x",
    "}",
    ""
  )
}
