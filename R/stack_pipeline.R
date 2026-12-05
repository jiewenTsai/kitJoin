# 直向波次疊加：每人每波一列，以 wave 欄標記波次

#' 直向波次疊加（含檢查、核對與白話摘要）
#'
#' 同名欄對齊，不同欄新增並填 NA；同名欄型別不一致時轉成文字。
#' 原檔已有 wave 欄時，波次標記欄改名為 kit_wave（不覆蓋原資料）。
#'
#' @param dfs 各波資料框
#' @param file_names 各檔檔名
#' @param wave_labels 各檔波次名稱（填入波次標記欄）
#' @param id_cols 各檔的 ID 直欄（list，每個檔案一個，依序對應；和串接頁的「各檔的 ID 直欄名稱不同」一樣）：
#'   疊加前都改成第 1 個檔案的名稱。NULL 表示各檔同名（自動找像 ID 的共同直欄，stack_id_vars()）
#' @param id_normalize ID 標準化（"zeros" 去掉前導零、"case" 不分大小寫），和串接頁一樣；
#'   不選時，ID 只差在前導零或大小寫就提醒（同一個人會有兩種 ID）
#' @return list(result, wave_col, id_vars, audit, summary, order_warning, warnings, notes)
#' @noRd
stack_waves <- function(dfs, file_names, wave_labels, id_cols = NULL,
                        id_normalize = character(0)) {
  if (length(dfs) < 2) {
    # 原文：需要至少 2 個檔案才能疊加。請到「檔案上傳」再加入一個波次的檔案。
    kit_abort("\u9700\u8981\u81f3\u5c11 2 \u500b\u6a94\u6848\u624d\u80fd\u758a\u52a0\u3002\u8acb\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u518d\u52a0\u5165\u4e00\u500b\u6ce2\u6b21\u7684\u6a94\u6848\u3002")
  }
  problem <- check_wave_labels(wave_labels, file_names, purpose = "stack")
  if (!is.null(problem)) kit_abort(problem)
  names_shown <- file_display_name(wave_labels, file_names)

  # ID：各檔欄名不同時先改成同一個名稱；只差在前導零或大小寫時提醒，或照勾的選項標準化
  id_normalize <- intersect(id_normalize, c("zeros", "case"))
  notes <- character(0)
  id_warnings <- character(0)
  if (!is.null(id_cols)) {
    check_stack_id_cols(dfs, id_cols, file_names)
    notes <- id_rename_note(id_cols, id_cols[[1]], names_shown)
    dfs <- unify_id_names(dfs, id_cols, id_cols[[1]], names_shown)
  }
  id_vars <- stack_id_vars(dfs, id_cols)
  if (length(id_vars) == 0 && is.null(id_cols)) {
    id_warnings <- stack_partial_id_text(dfs, names_shown)
  }
  # 第 1 個檔案轉成文字前的 ID：疊加後照它的型別改回數字（和串接頁一樣，keys_restorable()）
  first_ids <- if (length(id_vars) > 0) dfs[[1]][id_vars]
  if (length(id_vars) > 0) {
    if (length(id_normalize) > 0) {
      dfs <- normalize_keys(dfs, id_vars, id_normalize, keep_first = TRUE)
      notes <- c(notes, id_normalize_note(id_normalize))
      norm_note_at <- length(notes)
    } else {
      id_warnings <- c(id_warnings, id_format_mismatch(dfs, id_vars))
    }
  }

  # 各波的題目直欄名稱都不同（w1a2、w2a2）：疊出來是「階梯檔」，放在狀態框第一句
  ladder <- stack_ladder_text(dfs, id_vars)
  wave_col <- unused_name("wave", unlist(purrr::map(dfs, names)))
  harmonized <- harmonize_for_bind_rows(dfs)
  # 轉成文字的直欄：值都是數字（只是有的檔存成文字，例如 w4id）的只說明；真的有非數字的值才請人檢查
  text_cols <- names(harmonized$non_numeric)[lengths(harmonized$non_numeric) > 0]
  num_cols <- setdiff(harmonized$cols, text_cols)
  label_conflicts <- value_label_conflicts(harmonized$dfs)

  # 波次名稱用 .env（檔案最下面宣告給 R CMD check）取函式內的值：資料裡剛好有名為 label、w 的欄（例如權數 w）時，
  # data masking 會改拿那一欄的值
  tagged <- purrr::map2(harmonized$dfs, wave_labels, function(df, label) {
    df <- dplyr::mutate(df, .kit_wave = .env$label, .before = 1)
    names(df)[1] <- wave_col
    df
  })
  # 數值標籤衝突已自行偵測並提醒，不再讓 haven 的英文警告跑到 console
  result <- withCallingHandlers(
    dplyr::bind_rows(tagged),
    warning = function(w) {
      if (grepl("conflicting value labels", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
  # ID 在比對、疊加時轉成了文字（型別不一致、標準化）：值都能原樣轉回數字時，照第 1 個檔案用數字
  restore_cols <- if (length(id_vars) > 0) keys_restorable(result, first_ids, id_vars) else character(0)
  result <- keys_restore_type(result, first_ids, restore_cols)
  if (length(id_normalize) > 0 && length(restore_cols) > 0) {
    # 原文：結果裡照第一個檔案用數字。
    notes[norm_note_at] <- paste0(notes[norm_note_at], "\u7d50\u679c\u88e1\u7167\u7b2c\u4e00\u500b\u6a94\u6848\u7528\u6578\u5b57\u3002")
  }
  result <- restore_var_labels(result, dfs)
  # 波次直欄的變項標籤（SPSS、codebook 看得到）
  # 原文：波次
  attr(result[[wave_col]], "label") <- "\u6ce2\u6b21"
  # 測量水準（SPSS 的名義、次序、尺度）：bind_rows 會丟掉，依欄名補回；各波不同時用第一個檔案的
  measures <- restore_measures(result, dfs, setdiff(names(result), wave_col))
  result <- measures$df
  # 型別不同、app 自己轉成文字的直欄（數字的 id 和文字的 id）：測量水準本來就會不同（尺度、名義），不提醒
  measure_conflicts <- measures$conflicts[!measures$conflicts[["column"]] %in% harmonized$cols, , drop = FALSE]
  # 波次直欄（t1、t2、t3）有先後：SPSS 的測量水準設成次序
  attr(result[[wave_col]], "measure") <- "ordinal"

  stats <- stack_stats(dfs, wave_labels, result, wave_col)
  audit_ok <- stats$nrow_out == stats$nrow_expected &&
    stats$ncol_out == stats$ncol_expected && stats$wave_ok
  # 第一個檔案不是最早的一波（例如依序加入 w3、w2、w1）：橫列順序、標籤以 t3 為準
  order_warning <- wave_order_text(wave_order_info(wave_labels, file_names), "stack")
  list(
    result = result,
    wave_col = wave_col,
    id_vars = id_vars,
    audit = stack_audit_tables(stats, names_shown),
    summary = stack_plain_summary(stats, names_shown, wave_col),
    order_warning = order_warning,
    notes = c(
      notes,
      # 改回數字的 ID 和串接頁用同一句；其他直欄結果裡用文字
      # 原文：第一個檔案
      if (length(intersect(num_cols, restore_cols)) > 0) text_number_note(intersect(num_cols, restore_cols), kept = "\u7b2c\u4e00\u500b\u6a94\u6848"),
      if (length(setdiff(num_cols, restore_cols)) > 0) text_number_note(setdiff(num_cols, restore_cols))
    ),
    warnings = c(
      ladder,
      order_warning,
      id_warnings,
      if (!audit_ok) {
        paste0(
          # 原文：核對結果不符（見下方「詳細核對」）：橫列數、直欄數或各波橫列數和預期不同。
          "\u6838\u5c0d\u7d50\u679c\u4e0d\u7b26\uff08\u898b\u4e0b\u65b9\u300c\u8a73\u7d30\u6838\u5c0d\u300d\uff09\uff1a\u6a6b\u5217\u6578\u3001\u76f4\u6b04\u6578\u6216\u5404\u6ce2\u6a6b\u5217\u6578\u548c\u9810\u671f\u4e0d\u540c\u3002",
          # 原文：請先確認結果再使用，並把這個情況回報給開發者。
          "\u8acb\u5148\u78ba\u8a8d\u7d50\u679c\u518d\u4f7f\u7528\uff0c\u4e26\u628a\u9019\u500b\u60c5\u6cc1\u56de\u5831\u7d66\u958b\u767c\u8005\u3002"
        )
      },
      if (wave_col != "wave") {
        paste0(
          # 原文：原始檔案已經有 wave 直欄，為了不覆蓋原資料，
          "\u539f\u59cb\u6a94\u6848\u5df2\u7d93\u6709 wave \u76f4\u6b04\uff0c\u70ba\u4e86\u4e0d\u8986\u84cb\u539f\u8cc7\u6599\uff0c",
          # 原文：波次標記放在新的  |  直欄。
          "\u6ce2\u6b21\u6a19\u8a18\u653e\u5728\u65b0\u7684 ", wave_col, " \u76f4\u6b04\u3002"
        )
      },
      if (length(text_cols) > 0) {
        # 舉一兩個非數字的值（例如 id 的「A03」、「x7」：同一個直欄只寫一次欄名）
        examples <- non_number_examples(harmonized$non_numeric[text_cols])
        paste0(
          # 原文：這些直欄在各波的型別不同（有的是數字、有的是文字），已統一轉成文字：
          "\u9019\u4e9b\u76f4\u6b04\u5728\u5404\u6ce2\u7684\u578b\u5225\u4e0d\u540c\uff08\u6709\u7684\u662f\u6578\u5b57\u3001\u6709\u7684\u662f\u6587\u5b57\uff09\uff0c\u5df2\u7d71\u4e00\u8f49\u6210\u6587\u5b57\uff1a",
          # 原文：、 | 。若應該是數字，請回原檔檢查非數字的值（例如 | ）。
          paste(text_cols, collapse = "\u3001"), "\u3002\u82e5\u61c9\u8a72\u662f\u6578\u5b57\uff0c\u8acb\u56de\u539f\u6a94\u6aa2\u67e5\u975e\u6578\u5b57\u7684\u503c\uff08\u4f8b\u5982 ",
          # 原文：、 | ）。
          examples, "\uff09\u3002"
        )
      },
      if (nrow(measure_conflicts) > 0) {
        paste0(
          # 原文：這些直欄在各波的測量水準不同（SPSS 的名義、次序、尺度），結果用第一個檔案的：
          "\u9019\u4e9b\u76f4\u6b04\u5728\u5404\u6ce2\u7684\u6e2c\u91cf\u6c34\u6e96\u4e0d\u540c\uff08SPSS \u7684\u540d\u7fa9\u3001\u6b21\u5e8f\u3001\u5c3a\u5ea6\uff09\uff0c\u7d50\u679c\u7528\u7b2c\u4e00\u500b\u6a94\u6848\u7684\uff1a",
          # 原文：（ | ） | 、
          paste0(measure_conflicts$column, "\uff08", measure_conflicts$measures, "\uff09", collapse = "\u3001"),
          # 原文：。
          "\u3002"
        )
      },
      if (length(label_conflicts) > 0) {
        paste0(
          # 原文：這些直欄在各波的數值標籤不同（例如 1 在一波是「是」、在另一波是「同意」），
          "\u9019\u4e9b\u76f4\u6b04\u5728\u5404\u6ce2\u7684\u6578\u503c\u6a19\u7c64\u4e0d\u540c\uff08\u4f8b\u5982 1 \u5728\u4e00\u6ce2\u662f\u300c\u662f\u300d\u3001\u5728\u53e6\u4e00\u6ce2\u662f\u300c\u540c\u610f\u300d\uff09\uff0c",
          # 原文：結果只保留第一個檔案的標籤： | 、 | 。
          "\u7d50\u679c\u53ea\u4fdd\u7559\u7b2c\u4e00\u500b\u6a94\u6848\u7684\u6a19\u7c64\uff1a", paste(label_conflicts, collapse = "\u3001"), "\u3002"
        )
      }
    )
  )
}

#' 疊加時用哪個直欄當 ID（檢查前導零、大小寫用）
#'
#' 各檔分別指定時用第 1 個檔案的名稱（已改名）；不然在各檔都有的直欄裡找像 ID 的，
#' 取不重複比例最高的一個（和串接頁 ID 選單的預設一樣）；找不到時 character(0)。
#' @param dfs 各檔案（ID 已改成同一個名稱）
#' @noRd
stack_id_vars <- function(dfs, id_cols = NULL) {
  if (!is.null(id_cols)) return(as.character(id_cols[[1]]))
  if (length(dfs) == 0) return(character(0))
  guessed <- guess_id_cols(Reduce(intersect, lapply(dfs, names)))
  if (length(guessed) == 0) return(character(0))
  default_id_choice(id_choices(dfs, guessed))
}

#' 各檔分別指定的 ID 直欄要齊全：每個檔案一樣多個、而且都在檔案裡
#' @noRd
check_stack_id_cols <- function(dfs, id_cols, file_names) {
  n <- length(id_cols[[1]])
  if (length(id_cols) != length(dfs) || n == 0) {
    # 原文：請選每個檔案的 ID 直欄。
    kit_abort("\u8acb\u9078\u6bcf\u500b\u6a94\u6848\u7684 ID \u76f4\u6b04\u3002")
  }
  for (i in seq_along(dfs)) {
    if (length(id_cols[[i]]) != n) {
      kit_abort(
        # 原文：每個檔案要選一樣多個 ID 直欄：第 1 個檔案選了  |  個，
        "\u6bcf\u500b\u6a94\u6848\u8981\u9078\u4e00\u6a23\u591a\u500b ID \u76f4\u6b04\uff1a\u7b2c 1 \u500b\u6a94\u6848\u9078\u4e86 ", n, " \u500b\uff0c",
        # 原文： 選了  |  個。
        file_names[i], " \u9078\u4e86 ", length(id_cols[[i]]), " \u500b\u3002"
      )
    }
    missing_by <- setdiff(id_cols[[i]], names(dfs[[i]]))
    if (length(missing_by) > 0) {
      kit_abort(
        # 原文： 沒有  | 、 |  直欄。請重新選這個檔案的 ID 直欄。
        file_names[i], " \u6c92\u6709 ", paste(missing_by, collapse = "\u3001"), " \u76f4\u6b04\u3002\u8acb\u91cd\u65b0\u9078\u9019\u500b\u6a94\u6848\u7684 ID \u76f4\u6b04\u3002"
      )
    }
  }
  invisible(TRUE)
}

#' 像 ID 的直欄只出現在部分波次（ID、id、編號）時的提醒：疊加後同一個人的 ID 分在不同直欄
#' @return 一句話，或 character(0)
#' @noRd
stack_partial_id_text <- function(dfs, names_shown) {
  per_file <- lapply(dfs, function(df) guess_id_cols(names(df)))
  has <- lengths(per_file) > 0
  if (!any(has)) return(character(0))
  # 原文：的  | 、
  where <- paste0(names_shown[has], "\u7684 ", vapply(per_file[has], paste, character(1), collapse = "\u3001"))
  paste0(
    # 原文：像 ID 的直欄只出現在部分波次： | 、 | 。
    "\u50cf ID \u7684\u76f4\u6b04\u53ea\u51fa\u73fe\u5728\u90e8\u5206\u6ce2\u6b21\uff1a", paste(where, collapse = "\u3001"), "\u3002",
    # 原文：疊加後同一個人的 ID 會分在不同直欄。如果它們是同一個 ID，請勾「各檔的 ID 直欄名稱不同」，選好每個檔案的 ID 直欄再執行。
    "\u758a\u52a0\u5f8c\u540c\u4e00\u500b\u4eba\u7684 ID \u6703\u5206\u5728\u4e0d\u540c\u76f4\u6b04\u3002\u5982\u679c\u5b83\u5011\u662f\u540c\u4e00\u500b ID\uff0c\u8acb\u52fe\u300c\u5404\u6a94\u7684 ID \u76f4\u6b04\u540d\u7a31\u4e0d\u540c\u300d\uff0c\u9078\u597d\u6bcf\u500b\u6a94\u6848\u7684 ID \u76f4\u6b04\u518d\u57f7\u884c\u3002"
  )
}

#' 不和既有欄名衝突的新欄名：wave → kit_wave → kit_wave_2 …
#' @noRd
unused_name <- function(name, existing) {
  if (!name %in% existing) return(name)
  candidate <- paste0("kit_", name)
  k <- 2L
  while (candidate %in% existing) {
    candidate <- paste0("kit_", name, "_", k)
    k <- k + 1L
  }
  candidate
}

#' 疊加時的型別類別；全空的欄（readr 讀成 logical）不參與比較
#' @noRd
col_bind_signature <- function(x) {
  if (is.logical(x) && all(is.na(x))) return(NA_character_)
  if (is.numeric(x)) return("numeric")
  if (is.logical(x)) return("logical")
  if (inherits(x, "Date")) return("Date")
  "character"
}

#' 同名欄型別不一致時，各檔該欄都轉成文字
#' @return list(dfs, cols = 被轉換的欄名, non_numeric = 每個轉換的欄最多兩個不是數字的值
#'   （list，依 cols 命名；值都是數字、只是有的檔存成文字時是 character(0)）)
#' @noRd
harmonize_for_bind_rows <- function(dfs) {
  all_cols <- unique(unlist(purrr::map(dfs, names)))
  converted <- character(0)
  non_numeric <- list()
  for (col in all_cols) {
    sigs <- purrr::map_chr(dfs, function(df) {
      if (col %in% names(df)) col_bind_signature(df[[col]]) else NA_character_
    })
    if (length(unique(stats::na.omit(sigs))) <= 1) next
    converted <- c(converted, col)
    odd <- character(0)
    dfs <- purrr::map(dfs, function(df) {
      if (col %in% names(df)) {
        df[[col]] <- to_text_keep_label(df[[col]])
        if (length(odd) < 2) odd <<- utils::head(unique(c(odd, text_not_number(df[[col]]))), 2)
      }
      df
    })
    non_numeric[[col]] <- odd
  }
  list(dfs = dfs, cols = converted, non_numeric = non_numeric)
}

#' 有的檔案把數字存成文字（值都是數字）時的說明；疊加、串接頁用同一句
#' @param cols 這些直欄
#' @param kept 結果照哪個檔案的型別用數字（串接頁：「第一個檔案」）；NULL 時結果用文字（疊加頁）
#' @noRd
text_number_note <- function(cols, kept = NULL) {
  paste0(
    # 原文：、 | 在有的檔案存成文字（值都是數字）；
    paste(cols, collapse = "\u3001"), " \u5728\u6709\u7684\u6a94\u6848\u5b58\u6210\u6587\u5b57\uff08\u503c\u90fd\u662f\u6578\u5b57\uff09\uff1b",
    if (is.null(kept)) {
      # 原文：為了讓各檔對得上，結果裡用文字。
      "\u70ba\u4e86\u8b93\u5404\u6a94\u5c0d\u5f97\u4e0a\uff0c\u7d50\u679c\u88e1\u7528\u6587\u5b57\u3002"
    } else {
      # 原文：比對時用文字，結果裡照 | 用數字。
      paste0("\u6bd4\u5c0d\u6642\u7528\u6587\u5b57\uff0c\u7d50\u679c\u88e1\u7167", kept, "\u7528\u6578\u5b57\u3002")
    }
  )
}

#' 不是數字的值的例子，最多兩個：「id 的「A03」、「x7」」（同一個直欄只寫一次欄名）
#' @param odd 具名 list：每個直欄不是數字的值
#' @noRd
non_number_examples <- function(odd) {
  odd <- odd[lengths(odd) > 0]
  if (length(odd) == 0) return("")
  col <- rep(names(odd), lengths(odd))
  val <- unlist(odd, use.names = FALSE)
  keep <- seq_len(min(2, length(val)))
  col <- col[keep]
  val <- val[keep]
  parts <- vapply(unique(col), function(cc) {
    # 原文：的 | 「 | 」 | 、
    paste0(cc, " \u7684", paste0("\u300c", val[col == cc], "\u300d", collapse = "\u3001"))
  }, character(1), USE.NAMES = FALSE)
  # 原文：、
  paste(parts, collapse = "\u3001")
}

#' 文字直欄裡不是數字的值（不算空白），最多兩個；全部都是數字時 character(0)
#' @noRd
text_not_number <- function(x) {
  v <- trimws(as.vector(unclass(x)))
  v <- unique(v[!is.na(v) & nzchar(v)])
  if (length(v) == 0) return(character(0))
  bad <- v[is.na(suppressWarnings(as.numeric(v)))]
  utils::head(bad, 2)
}

#' 各波的直欄名稱大多不同（w1a2、w2a2）：各波都有的直欄（不算 ID）不到全部直欄（不算 ID）的 20%
#'
#' emo_w1..3、ord_w1..3 這種同名的題目不算，各波多幾個自己的直欄也不算。
#' 疊加的「階梯檔」提醒（stack_ladder_text()）和串接的後綴說明（join_waves()）共用。
#' @param dfs 各檔案（ID 已改成同一個名稱）
#' @param id_vars ID 直欄
#' @return 不是這樣時 NULL；是的話 list(pair = 一組例子 c("w1a2", "w2a2")（找不到時 NULL）,
#'   only_first = 只在第 1 個檔案、不像 ID 的直欄)
#' @noRd
wave_named_cols <- function(dfs, id_vars = character(0)) {
  if (length(dfs) < 2) return(NULL)
  cols <- lapply(dfs, function(df) setdiff(names(df), id_vars))
  all_cols <- unique(unlist(cols))
  shared <- Reduce(intersect, cols)
  if (length(all_cols) == 0 || length(shared) >= 0.2 * length(all_cols)) return(NULL)
  first <- setdiff(cols[[1]], c(shared, guess_id_cols(cols[[1]])))
  list(pair = stack_ladder_pair(cols, shared), only_first = first)
}

#' 疊出「階梯檔」時（各波的題目直欄名稱都不同，例如 w1a2、w2a2）的提醒；不是這樣時 character(0)
#' @param dfs 各檔案（ID 已改成同一個名稱）
#' @param id_vars ID 直欄（stack_id_vars()）
#' @noRd
stack_ladder_text <- function(dfs, id_vars = character(0)) {
  info <- wave_named_cols(dfs, id_vars)
  if (is.null(info)) return(character(0))
  pair <- info$pair
  paste0(
    if (!is.null(pair)) {
      # 原文：各波的直欄名稱大多不同： |  和  |  被當成不同直欄。
      paste0("\u5404\u6ce2\u7684\u76f4\u6b04\u540d\u7a31\u5927\u591a\u4e0d\u540c\uff1a", pair[1], " \u548c ", pair[2], " \u88ab\u7576\u6210\u4e0d\u540c\u76f4\u6b04\u3002")
    } else {
      # 原文：各波的直欄名稱大多不同，被當成不同直欄。
      "\u5404\u6ce2\u7684\u76f4\u6b04\u540d\u7a31\u5927\u591a\u4e0d\u540c\uff0c\u88ab\u7576\u6210\u4e0d\u540c\u76f4\u6b04\u3002"
    },
    # 原文：這不是同一題上下疊在一起的長格式，大部分格子會是空白。
    "\u9019\u4e0d\u662f\u540c\u4e00\u984c\u4e0a\u4e0b\u758a\u5728\u4e00\u8d77\u7684\u9577\u683c\u5f0f\uff0c\u5927\u90e8\u5206\u683c\u5b50\u6703\u662f\u7a7a\u767d\u3002",
    # 原文：量表題目請到「kits 作答檔」合成同一組題號；其他直欄請先改成各波相同的名稱再疊加。
    "\u91cf\u8868\u984c\u76ee\u8acb\u5230\u300ckits \u4f5c\u7b54\u6a94\u300d\u5408\u6210\u540c\u4e00\u7d44\u984c\u865f\uff1b\u5176\u4ed6\u76f4\u6b04\u8acb\u5148\u6539\u6210\u5404\u6ce2\u76f8\u540c\u7684\u540d\u7a31\u518d\u758a\u52a0\u3002"
  )
}

#' 階梯檔提醒的例子：第 1 個檔案和另一個檔案裡，只差一段數字的兩個直欄（w1a2 和 w2a2）；找不到時 NULL
#' @param cols 各檔的直欄（不算 ID）
#' @param shared 各檔都有的直欄
#' @noRd
stack_ladder_pair <- function(cols, shared) {
  # 第 k 段數字換成 #：w1a2 → w#a2（k = 1）；沒有第 k 段時 NA
  key_of <- function(x, k) {
    m <- gregexpr("[0-9]+", x)
    vapply(seq_along(x), function(i) {
      at <- m[[i]]
      if (at[1] == -1 || length(at) < k) return(NA_character_)
      len <- attr(at, "match.length")[k]
      paste0(substr(x[i], 1, at[k] - 1), "#", substring(x[i], at[k] + len))
    }, character(1))
  }
  for (j in seq_along(cols)[-1]) {
    # 不拿像 ID 的直欄當例子（w1_id 和 w2_id 另有提醒）
    a <- setdiff(cols[[1]], c(shared, cols[[j]], guess_id_cols(cols[[1]])))
    b <- setdiff(cols[[j]], c(shared, cols[[1]], guess_id_cols(cols[[j]])))
    if (length(a) == 0 || length(b) == 0) next
    hits <- lapply(1:3, function(k) {
      ka <- key_of(a, k)
      kb <- key_of(b, k)
      hit <- which(!is.na(ka) & ka %in% kb)
      data.frame(a = a[hit], b = b[match(ka[hit], kb)], key = ka[hit], stringsAsFactors = FALSE)
    })
    hits <- do.call(rbind, hits)
    if (nrow(hits) == 0) next
    # 像題目的優先：換掉的數字後面還有題號（w#a2），名稱短的優先（w1st_month 排後面）
    best <- order(!grepl("#.*[0-9]", hits$key), nchar(hits$a))[1]
    return(c(hits$a[best], hits$b[best]))
  }
  NULL
}

#' 轉成文字，保留變項標籤；標籤欄用「標籤文字」而非代碼
#' @noRd
to_text_keep_label <- function(x) {
  label <- attr(x, "label", exact = TRUE)
  out <- if (haven::is.labelled(x)) {
    as.character(haven::as_factor(x))
  } else {
    num_to_text(x)
  }
  out <- kit_fix_utf8_chr(out)
  attr(out, "label") <- label
  out
}

#' 各波數值標籤不一致的欄位（同一個值對到不同標籤文字）
#' @noRd
value_label_conflicts <- function(dfs) {
  all_cols <- unique(unlist(purrr::map(dfs, names)))
  conflict <- vapply(all_cols, function(col) {
    labs <- purrr::compact(purrr::map(dfs, function(df) {
      if (col %in% names(df)) attr(df[[col]], "labels", exact = TRUE)
    }))
    if (length(labs) < 2) return(FALSE)
    pairs <- unlist(purrr::map(labs, function(l) {
      paste(unclass(l), names(l), sep = "\r")
    }))
    values <- sub("\r.*$", "", unique(pairs))
    anyDuplicated(values) > 0
  }, logical(1))
  all_cols[conflict]
}

#' bind_rows 合併一般文字欄時會丟掉屬性：依檔案順序補回第一個找到的變項標籤
#' @noRd
restore_var_labels <- function(result, dfs) {
  for (col in names(result)) {
    if (!is.null(attr(result[[col]], "label", exact = TRUE))) next
    for (df in dfs) {
      label <- if (col %in% names(df)) attr(df[[col]], "label", exact = TRUE)
      if (!is.null(label)) {
        attr(result[[col]], "label") <- label
        break
      }
    }
  }
  result
}


# ── 核對 ─────────────────────────────────────────────────────────────────────

#' @noRd
stack_stats <- function(dfs, wave_labels, result, wave_col) {
  union_cols <- unique(unlist(purrr::map(dfs, names)))
  partial_cols <- union_cols[!purrr::map_lgl(union_cols, function(col) {
    all(purrr::map_lgl(dfs, function(df) col %in% names(df)))
  })]
  n_rows <- purrr::map_int(dfs, nrow)
  n_by_wave <- purrr::map_int(wave_labels, function(w) {
    sum(result[[wave_col]] == w, na.rm = TRUE)
  })
  list(
    n_rows = n_rows,
    n_cols = purrr::map_int(dfs, ncol),
    n_by_wave = n_by_wave,
    partial_cols = partial_cols,
    nrow_out = nrow(result),
    nrow_expected = sum(n_rows),
    ncol_out = ncol(result),
    ncol_expected = length(union_cols) + 1L,
    wave_ok = all(n_by_wave == n_rows)
  )
}

#' 狀態框裡的重點（最多 3 句）
#' @noRd
stack_plain_summary <- function(stats, names_shown, wave_col) {
  c(
    paste0(
      # 原文：共疊加  |  個檔案：
      "\u5171\u758a\u52a0 ", length(names_shown), " \u500b\u6a94\u6848\uff1a",
      # 原文： 橫列 | 、 | 。
      paste0(names_shown, " ", kit_num(stats$n_rows), " \u6a6b\u5217", collapse = "\u3001"), "\u3002"
    ),
    # 原文：每一個橫列的  |  直欄標示它來自哪一波。
    paste0("\u6bcf\u4e00\u500b\u6a6b\u5217\u7684 ", wave_col, " \u76f4\u6b04\u6a19\u793a\u5b83\u4f86\u81ea\u54ea\u4e00\u6ce2\u3002"),
    if (length(stats$partial_cols) > 0) {
      paste0(
        # 原文：有  |  個直欄只出現在部分波次（例如 
        "\u6709 ", kit_num(length(stats$partial_cols)), " \u500b\u76f4\u6b04\u53ea\u51fa\u73fe\u5728\u90e8\u5206\u6ce2\u6b21\uff08\u4f8b\u5982 ",
        # 原文：、
        paste(utils::head(stats$partial_cols, 3), collapse = "\u3001"),
        # 原文：），沒有這些直欄的波次會是空白。
        "\uff09\uff0c\u6c92\u6709\u9019\u4e9b\u76f4\u6b04\u7684\u6ce2\u6b21\u6703\u662f\u7a7a\u767d\u3002"
      )
    }
  )
}

#' @noRd
stack_audit_tables <- function(stats, names_shown) {
  # 原文：符合 | 不符
  yes_no <- function(ok) ifelse(ok, "\u7b26\u5408", "\u4e0d\u7b26")
  files <- tibble::tibble(
    # 原文：順序
    "\u9806\u5e8f" = seq_along(names_shown),
    # 原文：檔案
    "\u6a94\u6848" = names_shown,
    # 原文：橫列數
    "\u6a6b\u5217\u6578" = stats$n_rows,
    # 原文：直欄數
    "\u76f4\u6b04\u6578" = stats$n_cols,
    # 原文：結果中該波橫列數
    "\u7d50\u679c\u4e2d\u8a72\u6ce2\u6a6b\u5217\u6578" = stats$n_by_wave
  )
  # 原文：、
  per_wave <- function(n) paste(kit_num(n), collapse = "\u3001")
  checks <- tibble::tibble(
    # 原文：檢查項目 | 橫列數（各檔橫列數相加） | 直欄數（各檔直欄聯集 + 波次直欄） | 各波橫列數（依檔案順序）
    "\u6aa2\u67e5\u9805\u76ee" = c("\u6a6b\u5217\u6578\uff08\u5404\u6a94\u6a6b\u5217\u6578\u76f8\u52a0\uff09", "\u76f4\u6b04\u6578\uff08\u5404\u6a94\u76f4\u6b04\u806f\u96c6 + \u6ce2\u6b21\u76f4\u6b04\uff09", "\u5404\u6ce2\u6a6b\u5217\u6578\uff08\u4f9d\u6a94\u6848\u9806\u5e8f\uff09"),
    # 原文：結果
    # 各波橫列數列出每一波的數字（例如 200、169、150），整欄改成文字
    "\u7d50\u679c" = c(kit_num(stats$nrow_out), kit_num(stats$ncol_out), per_wave(stats$n_by_wave)),
    # 原文：預期
    "\u9810\u671f" = c(kit_num(stats$nrow_expected), kit_num(stats$ncol_expected), per_wave(stats$n_rows)),
    # 原文：核對
    "\u6838\u5c0d" = yes_no(c(
      stats$nrow_out == stats$nrow_expected,
      stats$ncol_out == stats$ncol_expected,
      stats$wave_ok
    ))
  )
  list(files = files, checks = checks)
}

# dplyr 的 .env 代名詞（stack_waves()）：R CMD check 不認得，宣告一下
utils::globalVariables(".env")
