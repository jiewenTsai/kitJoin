# 流失樣本：以前期樣本為準，標記後期是否還在

# 前期 ID 的不重複比例低於這個值就停下（多半是選錯欄，例如出生年）
KIT_ID_MIN_UNIQUE <- 0.5

#' 標記前期樣本的流失（attrition）
#'
#' 前期的 ID 在後期出現 → 0（留存），沒出現 → 1（流失），
#' ID 空白無法比對 → NA。原檔已有 attrition 欄時，新欄改名為 kit_attrition。
#'
#' @param baseline_df 前期完整資料框
#' @param followup_df 後期資料框（只用 id_vars）
#' @param id_vars 前期用於比對的 ID 欄位
#' @param follow_id_vars 後期對應的 ID 欄位（依序對應 id_vars）；欄名相同時不用給
#' @param flag_name 流失欄的名稱（attrition_flag_name()：帶上後期的波次，例如 attrition_t3，
#'   三波跑兩次時才分得出是哪一波）；原檔已有同名欄時前面加 kit_
#' @param wave_labels 前期、後期的波次名稱（例如 c("t1", "t2")），用在流失欄的變項標籤
#'   「t1 到 t2 是否流失」；沒有時用「前期到後期是否流失」
#' @param order_reversed 前期、後期可能選反了：TRUE（後期的檔案在上傳順序裡排在前面），
#'   或 attrition_reversed_reason() 的一句理由；FALSE / NULL 表示順序沒問題。理由是看波次名稱或檔名
#'   得出的（attrition_reversed_sure()）時一律停下來：算到的不是流失
#' @param id_normalize 比對前的 ID 標準化（和串接頁一樣："zeros" 去掉前導零、"case" 不分大小寫）；
#'   只用在比對，前期資料裡的 ID 照原樣。不選時，標準化後能多配到人就提醒（id_normalize_warning()）
#' @param who 好幾個後期時，停下來的句子前面加的稱呼（「後期 t3（emo_w3.sav）：」）
#' @param pair_shown 前期、後期給使用者看的稱呼 c("t3（a.sav）", "t1（c.sav）")：看名稱或檔名選反
#'   停下來時說要怎麼對調；可不給
#' @return list(result, flag_col, summary, warnings, notes)。流失欄是 haven 的 labelled
#'   數字（0、1）：有變項標籤，數值標籤 0 = 留存、1 = 流失（匯出 SAV 與 codebook 都看得到）
#' @noRd
build_attrition <- function(baseline_df, followup_df, id_vars,
                            follow_id_vars = id_vars, flag_name = "attrition",
                            wave_labels = NULL, order_reversed = FALSE,
                            id_normalize = character(0), who = NULL, pair_shown = NULL) {
  id_normalize <- intersect(id_normalize, c("zeros", "case"))
  if (length(id_vars) == 0) {
    # 原文：請先選擇用來辨識同一個人的 ID 直欄。
    kit_abort("\u8acb\u5148\u9078\u64c7\u7528\u4f86\u8fa8\u8b58\u540c\u4e00\u500b\u4eba\u7684 ID \u76f4\u6b04\u3002")
  }
  if (length(follow_id_vars) != length(id_vars)) {
    kit_abort(
      # 原文：前期與後期要選一樣多個 ID 直欄：前期選了  |  個，
      "\u524d\u671f\u8207\u5f8c\u671f\u8981\u9078\u4e00\u6a23\u591a\u500b ID \u76f4\u6b04\uff1a\u524d\u671f\u9078\u4e86 ", length(id_vars), " \u500b\uff0c",
      # 原文：後期選了  |  個。
      "\u5f8c\u671f\u9078\u4e86 ", length(follow_id_vars), " \u500b\u3002"
    )
  }
  # 原文：前期 | 後期
  for (side in list(list("\u524d\u671f", baseline_df, id_vars), list("\u5f8c\u671f", followup_df, follow_id_vars))) {
    missing_by <- setdiff(side[[3]], names(side[[2]]))
    if (length(missing_by) > 0) {
      # 原文：樣本沒有  | 、 |  直欄。請重新選 ID 直欄。
      kit_abort(side[[1]], "\u6a23\u672c\u6c92\u6709 ", paste(missing_by, collapse = "\u3001"), " \u76f4\u6b04\u3002\u8acb\u91cd\u65b0\u9078 ID \u76f4\u6b04\u3002")
    }
  }
  # 後期只用來比對 ID：只留 ID 欄並改成前期的欄名
  followup_df <- followup_df[follow_id_vars]
  names(followup_df) <- id_vars
  notes <- if (!identical(follow_id_vars, id_vars)) {
    paste0(
      # 原文：後期的  | ＋ |  對應到前期的 
      "\u5f8c\u671f\u7684 ", paste(follow_id_vars, collapse = "\uff0b"), " \u5c0d\u61c9\u5230\u524d\u671f\u7684 ",
      # 原文：＋ | 。
      paste(id_vars, collapse = "\uff0b"), "\u3002"
    )
  } else {
    character(0)
  }
  cleaned <- clean_keys(list(baseline_df, followup_df), id_vars)
  baseline_df <- cleaned[[1]]
  followup_df <- cleaned[[2]]
  conflict <- key_type_conflict(
    list(baseline_df, followup_df),
    id_vars,
    # 原文：前期 | 後期
    c("\u524d\u671f", "\u5f8c\u671f"),
    list(id_vars, follow_id_vars)
  )
  if (!is.null(conflict)) {
    converted <- keys_to_text(list(baseline_df, followup_df), id_vars)
    baseline_df <- converted[[1]]
    followup_df <- converted[[2]]
    # 原文：已自動把 ID 轉成文字再比對。
    notes <- c(notes, paste0(conflict, "\u5df2\u81ea\u52d5\u628a ID \u8f49\u6210\u6587\u5b57\u518d\u6bd4\u5c0d\u3002"))
  }

  # 比對用的 ID（只有 ID 直欄）：勾了標準化時去掉前導零、不分大小寫；前期資料裡的 ID 不改
  match_dfs <- list(baseline_df[id_vars], followup_df)
  zeros_text <- NULL
  if (length(id_normalize) > 0) {
    match_dfs <- normalize_keys(match_dfs, id_vars, id_normalize)
    notes <- c(notes, id_normalize_note(id_normalize, kept = TRUE))
  } else {
    # ID 只差在前導零或大小寫（001 和 1）：照現在的設定算成流失，和串接頁同一句
    zeros_text <- tryCatch(id_normalize_warning(match_dfs, id_vars), error = function(e) NULL)
  }
  base_keys <- key_strings(match_dfs[[1]], id_vars)
  follow_keys <- key_strings(match_dfs[[2]], id_vars)
  # 後期 ID 空白的橫列：比對不到，前期的這些人會被算成流失
  n_follow_na <- sum(is.na(follow_keys))
  follow_keys <- follow_keys[!is.na(follow_keys)]
  # 原文：＋
  id_text <- paste(id_vars, collapse = "\uff0b")
  multi_id <- length(id_vars) > 1

  # 前期 ID 要能辨識每一個人：大多數列重複時（例如選到出生年）結果沒有意義
  base_ok <- base_keys[!is.na(base_keys)]
  n_base_unique <- length(unique(base_ok))
  if (length(base_ok) > 0 && n_base_unique / length(base_ok) < KIT_ID_MIN_UNIQUE) {
    # 原文：前期
    kit_abort(not_id_message("\u524d\u671f", id_vars, length(base_ok), n_base_unique))
  }
  # ID 多選了直欄（例如 id＋sex）、配得起來的人少了一半以上：停下來，請只選第一欄
  # 執行前的 ID 檢查（id_check_ui(pairwise = TRUE)）也是前期和這個後期兩兩比，數字一樣
  extra <- extra_key_info(match_dfs, id_vars)
  if (isTRUE(extra$stop)) kit_abort(who, extra_key_stop_text(extra))
  n_base_dup <- sum(table(base_ok) > 1)

  flag_col <- unused_name(flag_name, names(baseline_df))
  flag <- ifelse(
    is.na(base_keys),
    NA_integer_,
    ifelse(base_keys %in% follow_keys, 0L, 1L)
  )
  result <- baseline_df
  # 用 double：labelled 整數欄寫 CSV 時 readr 會加上引號（"0"），Excel、SPSS 會當成文字
  result[[flag_col]] <- haven::labelled(
    as.numeric(flag),
    # 原文：留存 | 流失
    labels = stats::setNames(c(0, 1), c("\u7559\u5b58", "\u6d41\u5931")),
    label = attrition_var_label(wave_labels)
  )
  # SPSS 的測量水準：0 留存、1 流失是類別
  attr(result[[flag_col]], "measure") <- "nominal"
  n_lost <- sum(flag == 1L, na.rm = TRUE)
  n_follow_unique <- length(unique(follow_keys))
  # 後期比前期多出不少人、卻沒有人流失：多半是前期、後期選反了
  more_later <- length(base_ok) > 0 && n_lost == 0 &&
    n_follow_unique - n_base_unique >= max(1, 0.05 * n_base_unique)

  reversed <- is.character(order_reversed) || isTRUE(order_reversed)
  reversed_text <- if (reversed || more_later) {
    attrition_reversed_text(
      if (is.character(order_reversed)) {
        order_reversed
      } else if (isTRUE(order_reversed)) {
        attrition_reversed_reason(c("", ""), c(2L, 1L))
      },
      if (more_later) {
        paste0(
          # 原文：後期有  |  個不重複 ID，比前期的 
          "\u5f8c\u671f\u6709 ", kit_num(n_follow_unique), " \u500b\u4e0d\u91cd\u8907 ID\uff0c\u6bd4\u524d\u671f\u7684 ",
          # 原文： 個多，卻沒有人流失。
          kit_num(n_base_unique), " \u500b\u591a\uff0c\u537b\u6c92\u6709\u4eba\u6d41\u5931\u3002"
        )
      },
      example = attrition_reversed_example(wave_labels)
    )
  }
  # 順序看起來反了、後期比較多人、又沒有人流失：結果幾乎一定不對，停下來（不給下載）
  if (reversed && more_later) {
    # 原文：照這樣標記，每個人都算留存，結果不對。請把前期、後期對調再執行。
    kit_abort(reversed_text, "\u7167\u9019\u6a23\u6a19\u8a18\uff0c\u6bcf\u500b\u4eba\u90fd\u7b97\u7559\u5b58\uff0c\u7d50\u679c\u4e0d\u5c0d\u3002\u8acb\u628a\u524d\u671f\u3001\u5f8c\u671f\u5c0d\u8abf\u518d\u57f7\u884c\u3002")
  }
  # 波次名稱或檔名看得出選反了（例如前期 t3、後期 t2）：就算有人「流失」，算到的也是
  # 較晚那一波有、較早那一波沒有的人（中途沒來又回來的人），不是流失。停下來（不給下載）
  # 名稱是使用者打錯的也有可能：一併說可以到「檔案上傳」改波次名稱
  if (attrition_reversed_sure(order_reversed)) {
    swap <- if (length(pair_shown) == 2 && !anyNA(pair_shown) && all(nzchar(pair_shown))) {
      paste0(
        # 原文：請把前期、後期對調（前期選 | 、後期選 
        "\u8acb\u628a\u524d\u671f\u3001\u5f8c\u671f\u5c0d\u8abf\uff08\u524d\u671f\u9078 ", pair_shown[2], "\u3001\u5f8c\u671f\u9078 ", pair_shown[1],
        # 原文：）再執行，或到「檔案上傳」改波次名稱。
        "\uff09\u518d\u57f7\u884c\uff0c\u6216\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u6539\u6ce2\u6b21\u540d\u7a31\u3002"
      )
    } else {
      # 原文：請把前期、後期對調再執行，或到「檔案上傳」改波次名稱。
      "\u8acb\u628a\u524d\u671f\u3001\u5f8c\u671f\u5c0d\u8abf\u518d\u57f7\u884c\uff0c\u6216\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u6539\u6ce2\u6b21\u540d\u7a31\u3002"
    }
    kit_abort(
      reversed_text,
      # 原文：照這樣標記，「流失」的其實是較晚那一波有、較早那一波沒有的人（例如中途沒來又回來的人），不是流失。
      "\u7167\u9019\u6a23\u6a19\u8a18\uff0c\u300c\u6d41\u5931\u300d\u7684\u5176\u5be6\u662f\u8f03\u665a\u90a3\u4e00\u6ce2\u6709\u3001\u8f03\u65e9\u90a3\u4e00\u6ce2\u6c92\u6709\u7684\u4eba\uff08\u4f8b\u5982\u4e2d\u9014\u6c92\u4f86\u53c8\u56de\u4f86\u7684\u4eba\uff09\uff0c\u4e0d\u662f\u6d41\u5931\u3002",
      swap
    )
  }

  # ID 多選了直欄（id＋sex）：流失的人裡，只用第一欄（id）其實配得上的人數
  n_lost_id_only <- if (!is.null(extra)) {
    lost <- !is.na(flag) & flag == 1L
    base_first <- key_strings(match_dfs[[1]], extra$first)[lost]
    follow_first <- key_strings(match_dfs[[2]], extra$first)
    sum(!is.na(base_first) & base_first %in% follow_first[!is.na(follow_first)])
  } else {
    0L
  }
  n_na <- sum(is.na(flag))
  n_follow_dup <- sum(duplicated(follow_keys))
  summary_tbl <- tibble::tibble(
    # 原文：項目
    "\u9805\u76ee" = c(
      # 原文：前期樣本橫列數
      "\u524d\u671f\u6a23\u672c\u6a6b\u5217\u6578",
      attrition_follow_unique_label(multi_id),
      # 原文：留存（ |  = 0）
      paste0("\u7559\u5b58\uff08", flag_col, " = 0\uff09"),
      # 原文：流失（ |  = 1）
      paste0("\u6d41\u5931\uff08", flag_col, " = 1\uff09"),
      # 原文：流失中只用  |  就配得上（可能不是真的流失）
      if (n_lost_id_only > 0) paste0("\u6d41\u5931\u4e2d\u53ea\u7528 ", extra$first, " \u5c31\u914d\u5f97\u4e0a\uff08\u53ef\u80fd\u4e0d\u662f\u771f\u7684\u6d41\u5931\uff09"),
      # 原文：ID 空白無法比對（ |  空白）
      paste0("ID \u7a7a\u767d\u7121\u6cd5\u6bd4\u5c0d\uff08", flag_col, " \u7a7a\u767d\uff09"),
      # 原文：輸出直欄數（前期全部直欄 +  | ）
      paste0("\u8f38\u51fa\u76f4\u6b04\u6578\uff08\u524d\u671f\u5168\u90e8\u76f4\u6b04 + ", flag_col, "\uff09")
    ),
    # 原文：數值
    "\u6578\u503c" = c(
      nrow(baseline_df),
      length(unique(follow_keys)),
      sum(flag == 0L, na.rm = TRUE),
      sum(flag == 1L, na.rm = TRUE),
      if (n_lost_id_only > 0) n_lost_id_only,
      n_na,
      ncol(result)
    )
  )

  list(
    result = result,
    flag_col = flag_col,
    summary = summary_tbl,
    n_lost_id_only = n_lost_id_only,
    # 一次標好幾個後期時（build_attrition_waves()）合成一張表用的數字
    counts = list(
      n_base = nrow(baseline_df), n_follow = n_follow_unique,
      n_keep = sum(flag == 0L, na.rm = TRUE), n_lost = n_lost,
      n_id_only = n_lost_id_only, n_na = n_na
    ),
    id_only_text = if (n_lost_id_only > 0) attrition_id_only_text(n_lost_id_only, extra$first),
    warnings = c(
      zeros_text,
      if (!is.null(extra)) extra_key_warning_text(extra),
      if (n_base_dup > 0) {
        paste0(
          # 原文：前期有  |  個 ID 出現不只一次（例：
          "\u524d\u671f\u6709 ", kit_num(n_base_dup), " \u500b ID \u51fa\u73fe\u4e0d\u53ea\u4e00\u6b21\uff08\u4f8b\uff1a",
          # 原文：； | ），
          paste(dup_key_examples(baseline_df, id_vars), collapse = "\uff1b"), "\uff09\uff0c",
          # 原文：所以「人數」其實是橫列數。請確認檔案是否重複匯出，或改選能唯一辨識每個人的直欄。
          "\u6240\u4ee5\u300c\u4eba\u6578\u300d\u5176\u5be6\u662f\u6a6b\u5217\u6578\u3002\u8acb\u78ba\u8a8d\u6a94\u6848\u662f\u5426\u91cd\u8907\u532f\u51fa\uff0c\u6216\u6539\u9078\u80fd\u552f\u4e00\u8fa8\u8b58\u6bcf\u500b\u4eba\u7684\u76f4\u6b04\u3002"
        )
      },
      if (length(follow_keys) > 0 &&
            length(unique(follow_keys)) / length(follow_keys) < KIT_ID_MIN_UNIQUE) {
        paste0(
          # 原文：後期的  |  有  |  橫列，卻只有 
          "\u5f8c\u671f\u7684 ", id_text, " \u6709 ", kit_num(length(follow_keys)), " \u6a6b\u5217\uff0c\u537b\u53ea\u6709 ",
          # 原文： 種值，可能選錯了直欄。
          kit_num(length(unique(follow_keys))), " \u7a2e\u503c\uff0c\u53ef\u80fd\u9078\u932f\u4e86\u76f4\u6b04\u3002"
        )
      },
      if (n_follow_na > 0) {
        paste0(
          # 和串接頁同一句（blank_id_text()）
          # 原文：後期
          blank_id_text(n_follow_na, "\u5f8c\u671f"),
          # 原文：如果前期也有這些人，他們會被算成流失。
          "\u5982\u679c\u524d\u671f\u4e5f\u6709\u9019\u4e9b\u4eba\uff0c\u4ed6\u5011\u6703\u88ab\u7b97\u6210\u6d41\u5931\u3002"
        )
      },
      # 只差在前導零或大小寫時，上面那一句已經說了怎麼辦
      if (length(base_ok) > 0 && sum(flag == 0L, na.rm = TRUE) == 0 && is.null(zeros_text)) {
        paste0(
          # 原文：前期和後期沒有任何相同的 ID，所以每個人都被標成流失。
          "\u524d\u671f\u548c\u5f8c\u671f\u6c92\u6709\u4efb\u4f55\u76f8\u540c\u7684 ID\uff0c\u6240\u4ee5\u6bcf\u500b\u4eba\u90fd\u88ab\u6a19\u6210\u6d41\u5931\u3002",
          # 原文：請確認兩個檔案的 ID 直欄是同一套編號（格式也相同，例如都有或都沒有前導 0）。
          "\u8acb\u78ba\u8a8d\u5169\u500b\u6a94\u6848\u7684 ID \u76f4\u6b04\u662f\u540c\u4e00\u5957\u7de8\u865f\uff08\u683c\u5f0f\u4e5f\u76f8\u540c\uff0c\u4f8b\u5982\u90fd\u6709\u6216\u90fd\u6c92\u6709\u524d\u5c0e 0\uff09\u3002"
        )
      },
      if (n_na > 0) {
        # 原文：前期有  |  橫列的 ID 是空白，無法判斷是否流失， |  直欄留空。
        paste0("\u524d\u671f\u6709 ", kit_num(n_na), " \u6a6b\u5217\u7684 ID \u662f\u7a7a\u767d\uff0c\u7121\u6cd5\u5224\u65b7\u662f\u5426\u6d41\u5931\uff0c", flag_col, " \u76f4\u6b04\u7559\u7a7a\u3002")
      },
      reversed_text,
      if (flag_col != flag_name) {
        # 原文：前期檔案已經有  |  直欄，為了不覆蓋原資料，結果放在新的  |  直欄。
        paste0("\u524d\u671f\u6a94\u6848\u5df2\u7d93\u6709 ", flag_name, " \u76f4\u6b04\uff0c\u70ba\u4e86\u4e0d\u8986\u84cb\u539f\u8cc7\u6599\uff0c\u7d50\u679c\u653e\u5728\u65b0\u7684 ", flag_col, " \u76f4\u6b04\u3002")
      }
    ),
    notes = c(
      notes,
      if (n_follow_dup > 0) {
        # 原文：後期有  |  筆重複的 ID，比對時只看「有沒有出現」，不影響結果。
        paste0("\u5f8c\u671f\u6709 ", kit_num(n_follow_dup), " \u7b46\u91cd\u8907\u7684 ID\uff0c\u6bd4\u5c0d\u6642\u53ea\u770b\u300c\u6709\u6c92\u6709\u51fa\u73fe\u300d\uff0c\u4e0d\u5f71\u97ff\u7d50\u679c\u3002")
      }
    )
  )
}

#' 一次標好幾個後期時的流失欄名稱：每個後期一個（attrition_t2、attrition_t3）
#'
#' 名稱撞在一起時（例如波次名稱都看不出編號，都叫 attrition）改用上傳順序的編號
#' （attrition_2、attrition_3），還是撞的話再加 _2、_3。
#' @param follow_labels 各後期的波次名稱
#' @param follow_pos 各後期在上傳順序裡是第幾個
#' @noRd
attrition_flag_names <- function(follow_labels, follow_pos = seq_along(follow_labels)) {
  follow_labels <- as.character(follow_labels %||% character(0))
  out <- vapply(follow_labels, attrition_flag_name, character(1), USE.NAMES = FALSE)
  clash <- out %in% out[duplicated(out)]
  out[clash] <- paste0("attrition_", follow_pos[clash])
  make.unique(out, sep = "_")
}

#' 一次標好幾個後期（三波時前期 t1、後期 t2 和 t3）：每個後期在前期加一個流失直欄
#'
#' 依序呼叫 build_attrition()，前期的資料一路加上 attrition_t2、attrition_t3。只有一個後期時
#' 和 build_attrition() 完全一樣（多一個 flag_cols）。
#' @param followup_dfs 各後期的資料框（list）
#' @param follow_id_vars 後期的 ID 直欄（每個後期都用同一組）
#' @param flag_names 各後期的流失欄名稱（attrition_flag_names()）
#' @param wave_labels 前期、各後期的波次名稱（c("t1", "t2", "t3")）；可不給
#' @param follow_shown 各後期給使用者看的稱呼（「t3（emo_w3.sav）」）；可不給
#' @param base_shown 前期給使用者看的稱呼；可不給（選反停下來時說要怎麼對調）
#' @param order_reversed 各後期的 attrition_reversed_reason()（list；NULL 表示順序沒問題）
#' @return build_attrition() 的結果，加上 flag_cols；好幾個後期時 summary 是每個後期一個直欄的表，
#'   waves 是每個後期的人數（狀態框用）
#' @noRd
build_attrition_waves <- function(baseline_df, followup_dfs, id_vars,
                                  follow_id_vars = id_vars, flag_names = NULL,
                                  wave_labels = NULL, follow_shown = NULL,
                                  order_reversed = NULL, id_normalize = character(0),
                                  base_shown = NULL) {
  k <- length(followup_dfs)
  # 原文：請選擇後期樣本。
  if (k == 0) kit_abort("\u8acb\u9078\u64c7\u5f8c\u671f\u6a23\u672c\u3002")
  flag_names <- flag_names %||% attrition_flag_names(rep("", k), seq_len(k) + 1L)
  labels_of <- function(i) if (length(wave_labels) == k + 1) wave_labels[c(1, i + 1)]
  pair_of <- function(i) if (length(base_shown) == 1 && length(follow_shown) == k) c(base_shown, follow_shown[i])
  if (k == 1) {
    out <- build_attrition(
      baseline_df, followup_dfs[[1]], id_vars, follow_id_vars = follow_id_vars,
      flag_name = flag_names[1], wave_labels = labels_of(1),
      order_reversed = order_reversed[[1]] %||% FALSE, id_normalize = id_normalize,
      pair_shown = pair_of(1)
    )
    out$flag_cols <- out$flag_col
    return(out)
  }
  shown <- follow_shown %||% flag_names
  # 後期的 ID 直欄名稱不一樣（w2_id、w3id）：這裡一次只能用同一組，先說怎麼辦
  for (i in seq_len(k)) {
    lacking <- setdiff(follow_id_vars, names(followup_dfs[[i]]))
    if (length(lacking) > 0) {
      kit_abort(
        # 原文：後期  |  沒有  | 、 |  直欄。
        "\u5f8c\u671f ", shown[i], " \u6c92\u6709 ", paste(lacking, collapse = "\u3001"), " \u76f4\u6b04\u3002",
        attrition_split_runs_text()
      )
    }
  }
  current <- baseline_df
  runs <- vector("list", k)
  for (i in seq_len(k)) {
    runs[[i]] <- build_attrition(
      current, followup_dfs[[i]], id_vars, follow_id_vars = follow_id_vars,
      flag_name = flag_names[i], wave_labels = labels_of(i),
      order_reversed = order_reversed[[i]] %||% FALSE, id_normalize = id_normalize,
      pair_shown = pair_of(i),
      # 停下來時說是哪個後期（執行前的 ID 檢查也這樣寫）
      # 原文：後期  | ：
      who = paste0("\u5f8c\u671f ", shown[i], "\uff1a")
    )
    current <- runs[[i]]$result
  }
  flag_cols <- vapply(runs, function(r) r$flag_col, character(1))
  # 每次都一樣的提醒（前期的 ID 重複、ID 多選了直欄…）只說一次；只有某個後期才有的，前面寫出是哪個後期
  merge_msgs <- function(field) {
    all <- lapply(runs, function(r) r[[field]] %||% character(0))
    common <- Reduce(intersect, all)
    c(common, unlist(lapply(seq_len(k), function(i) {
      own <- setdiff(all[[i]], common)
      # 原文：後期  | ：
      if (length(own) > 0) paste0("\u5f8c\u671f ", shown[i], "\uff1a", own)
    })))
  }
  cnt <- lapply(runs, `[[`, "counts")
  num <- function(field) vapply(cnt, function(x) as.numeric(x[[field]]), numeric(1))
  any_id_only <- any(num("n_id_only") > 0)
  id_first <- if (any_id_only) extra_key_info(list(baseline_df, followup_dfs[[1]]), id_vars)$first
  rows <- list(
    # 原文：前期樣本橫列數
    "\u524d\u671f\u6a23\u672c\u6a6b\u5217\u6578" = num("n_base"),
    # 原文：留存（= 0）
    "\u7559\u5b58\uff08= 0\uff09" = num("n_keep"),
    # 原文：流失（= 1）
    "\u6d41\u5931\uff08= 1\uff09" = num("n_lost")
  )
  rows <- append(rows, stats::setNames(list(num("n_follow")), attrition_follow_unique_label(length(id_vars) > 1)), after = 1)
  if (any_id_only) {
    # 原文：流失中只用  | 第一個 ID 直欄 |  就配得上（可能不是真的流失）
    rows[[paste0("\u6d41\u5931\u4e2d\u53ea\u7528 ", id_first %||% "\u7b2c\u4e00\u500b ID \u76f4\u6b04", " \u5c31\u914d\u5f97\u4e0a\uff08\u53ef\u80fd\u4e0d\u662f\u771f\u7684\u6d41\u5931\uff09")]] <- num("n_id_only")
  }
  # 原文：ID 空白無法比對（流失直欄空白）
  rows[["ID \u7a7a\u767d\u7121\u6cd5\u6bd4\u5c0d\uff08\u6d41\u5931\u76f4\u6b04\u7a7a\u767d\uff09"]] <- num("n_na")
  # 原文：項目
  summary_tbl <- tibble::tibble("\u9805\u76ee" = names(rows))
  for (i in seq_len(k)) {
    summary_tbl[[flag_cols[i]]] <- vapply(rows, function(v) v[i], numeric(1), USE.NAMES = FALSE)
  }
  id_only <- unlist(lapply(seq_len(k), function(i) {
    # 原文：後期  | ：
    if (length(runs[[i]]$id_only_text) > 0) paste0("\u5f8c\u671f ", shown[i], "\uff1a", runs[[i]]$id_only_text)
  }))
  list(
    result = current,
    flag_col = flag_cols[1],
    flag_cols = flag_cols,
    summary = summary_tbl,
    n_lost_id_only = sum(num("n_id_only")),
    id_only_text = if (length(id_only) > 0) paste(id_only, collapse = ""),
    waves = tibble::tibble(
      shown = shown, flag_col = flag_cols,
      n_keep = num("n_keep"), n_lost = num("n_lost")
    ),
    warnings = merge_msgs("warnings"),
    notes = c(
      merge_msgs("notes"),
      # 原文：輸出直欄數：前期全部直欄，加上  | 、 | ，共  |  個。
      paste0("\u8f38\u51fa\u76f4\u6b04\u6578\uff1a\u524d\u671f\u5168\u90e8\u76f4\u6b04\uff0c\u52a0\u4e0a ", paste(flag_cols, collapse = "\u3001"), "\uff0c\u5171 ", kit_num(ncol(current)), " \u500b\u3002")
    )
  )
}

#' 各後期的 ID 直欄名稱不一樣時怎麼辦（執行前的提醒、停下來的句子共用）
#' @noRd
attrition_split_runs_text <- function() {
  # 原文：各後期的 ID 直欄名稱不一樣時，請一次選一個後期樣本，分開執行；第二次執行的結果會取代第一次的，請先下載第一次的結果。
  "\u5404\u5f8c\u671f\u7684 ID \u76f4\u6b04\u540d\u7a31\u4e0d\u4e00\u6a23\u6642\uff0c\u8acb\u4e00\u6b21\u9078\u4e00\u500b\u5f8c\u671f\u6a23\u672c\uff0c\u5206\u958b\u57f7\u884c\uff1b\u7b2c\u4e8c\u6b21\u57f7\u884c\u7684\u7d50\u679c\u6703\u53d6\u4ee3\u7b2c\u4e00\u6b21\u7684\uff0c\u8acb\u5148\u4e0b\u8f09\u7b2c\u4e00\u6b21\u7684\u7d50\u679c\u3002"
}

#' 好幾個後期、各後期的 ID 直欄名稱不一樣時，執行前的提醒（一次只能用同一個後期 ID 直欄）
#'
#' 選了的後期 ID 直欄有後期沒有：說出是哪幾個後期；還沒選、而且各後期沒有共同的像 ID 的直欄
#' （v_w2 是 id、v_w3 是 編號）：說出各後期的 ID 直欄。沒有這個問題時 NULL。
#' @param followups 各後期的資料框（list）
#' @param shown 各後期給使用者看的稱呼
#' @param chosen 目前選的後期 ID 直欄
#' @noRd
attrition_follow_id_hint <- function(followups, shown, chosen = character(0)) {
  k <- length(followups)
  if (k < 2 || length(shown) != k) return(NULL)
  chosen <- as.character(chosen %||% character(0))
  if (length(chosen) > 0) {
    lacking <- !vapply(followups, function(df) all(chosen %in% names(df)), logical(1))
    if (!any(lacking)) return(NULL)
    return(paste0(
      # 原文：後期  | 、 | 沒有  | ＋ |  直欄，
      "\u5f8c\u671f ", paste(shown[lacking], collapse = "\u3001"), " \u6c92\u6709 ", paste(chosen, collapse = "\uff0b"), " \u76f4\u6b04\uff0c",
      attrition_split_runs_text()
    ))
  }
  common <- Reduce(intersect, lapply(followups, names))
  if (length(guess_id_cols(common)) > 0) return(NULL)
  own <- vapply(followups, function(df) utils::head(c(guess_id_cols(names(df)), NA_character_), 1), character(1))
  if (anyNA(own)) return(NULL)
  paste0(
    # 原文：各後期的 ID 直欄名稱不一樣（
    "\u5404\u5f8c\u671f\u7684 ID \u76f4\u6b04\u540d\u7a31\u4e0d\u4e00\u6a23\uff08",
    # 原文：： | ；
    paste0(shown, "\uff1a", own, collapse = "\uff1b"),
    # 原文：），一次只能用同一個名稱。
    "\uff09\uff0c\u4e00\u6b21\u53ea\u80fd\u7528\u540c\u4e00\u500b\u540d\u7a31\u3002",
    attrition_split_runs_text()
  )
}

#' 人數表「後期樣本不重複 ID 數」：好幾個 ID 直欄時是「ID 組合數」
#' @noRd
attrition_follow_unique_label <- function(multi_id = FALSE) {
  # 原文：後期樣本不重複 ID 組合數 | 後期樣本不重複 ID 數
  if (isTRUE(multi_id)) "\u5f8c\u671f\u6a23\u672c\u4e0d\u91cd\u8907 ID \u7d44\u5408\u6578" else "\u5f8c\u671f\u6a23\u672c\u4e0d\u91cd\u8907 ID \u6578"
}

#' 好幾個後期時依波次先後排（attrition_t2 在 attrition_t3 前面），不照點選的順序
#'
#' 先看波次名稱（t2、t3），再看檔名裡的編號（emo_w3.sav → 3），都看不出時照上傳順序。
#' @param pos 各後期在上傳順序裡是第幾個（點選的順序）
#' @param labels 全部檔案的波次名稱；file_names 全部檔案的檔名
#' @return 排好的 pos
#' @noRd
attrition_follow_order <- function(pos, labels, file_names = NULL) {
  if (length(pos) < 2 || anyNA(pos)) return(pos)
  labels <- as.character(labels %||% character(0))
  nums <- if (length(labels) >= max(pos)) wave_label_numbers(labels)
  key <- if (!is.null(nums)) {
    nums[pos]
  } else if (length(labels) >= max(pos) && !is.null(wave_label_numbers(labels[pos]))) {
    wave_label_numbers(labels[pos])
  } else {
    files <- as.character(file_names %||% character(0))
    fnums <- if (length(files) >= max(pos)) wave_number_from_name(files[pos])
    if (length(fnums) == length(pos) && !anyNA(fnums) && !anyDuplicated(fnums)) fnums else pos
  }
  pos[order(key, pos)]
}

#' 流失欄的變項標籤：「t1 到 t2 是否流失」；沒有波次名稱時「前期到後期是否流失」
#' @noRd
attrition_var_label <- function(wave_labels) {
  w <- trimws(as.character(wave_labels %||% character(0)))
  if (length(w) == 2 && !anyNA(w) && all(nzchar(w))) {
    # 原文： 到  |  是否流失
    return(paste0(w[1], " \u5230 ", w[2], " \u662f\u5426\u6d41\u5931"))
  }
  # 原文：前期到後期是否流失
  "\u524d\u671f\u5230\u5f8c\u671f\u662f\u5426\u6d41\u5931"
}

#' 流失欄的名稱：attrition_ 加上後期的波次名稱（例如 attrition_t3）
#'
#' 中文數字先改成阿拉伯數字（第三波 → attrition_3），再只留英文字母、數字與底線；
#' 沒有波次名稱或留下來是空的時用 attrition。
#' @noRd
attrition_flag_name <- function(follow_label) {
  label <- follow_label %||% ""
  if (length(label) == 1 && !is.na(label)) label <- chinese_numerals_to_digits(as.character(label))
  label <- gsub("[^A-Za-z0-9_]", "", label)
  if (length(label) != 1 || is.na(label) || !nzchar(label)) return("attrition")
  paste0("attrition_", label)
}

#' 「前期和後期是不是選反了？」整句：理由（attrition_reversed_reason()）、人數的線索，再說怎麼選
#' @param example 例子裡的波次名稱 c(較早, 較晚)（例如 c("w1", "w3")）；沒有或是空白時用 t1、t2
#' @noRd
attrition_reversed_text <- function(reason = NULL, evidence = NULL, example = NULL) {
  ex <- trimws(as.character(example %||% character(0)))
  if (length(ex) != 2 || anyNA(ex) || !all(nzchar(ex)) || ex[1] == ex[2]) ex <- c("t1", "t2")
  # 波次名稱是照上傳順序自動給的（attrition_reversed_reason(auto =)）：看不出哪一波較早，不舉例
  if (isTRUE(attr(reason, "auto", exact = TRUE))) {
    return(paste0(
      # 原文：前期和後期是不是選反了？
      "\u524d\u671f\u548c\u5f8c\u671f\u662f\u4e0d\u662f\u9078\u53cd\u4e86\uff1f",
      reason, evidence,
      # 原文：流失是看前期的人在後期還在不在：前期請選較早的那一波，後期選較晚的那一波。
      "\u6d41\u5931\u662f\u770b\u524d\u671f\u7684\u4eba\u5728\u5f8c\u671f\u9084\u5728\u4e0d\u5728\uff1a\u524d\u671f\u8acb\u9078\u8f03\u65e9\u7684\u90a3\u4e00\u6ce2\uff0c\u5f8c\u671f\u9078\u8f03\u665a\u7684\u90a3\u4e00\u6ce2\u3002"
    ))
  }
  paste0(
    # 原文：前期和後期是不是選反了？
    "\u524d\u671f\u548c\u5f8c\u671f\u662f\u4e0d\u662f\u9078\u53cd\u4e86\uff1f",
    reason, evidence,
    # 原文：流失是看前期的人在後期還在不在：前期請選較早的那一波（例如 
    "\u6d41\u5931\u662f\u770b\u524d\u671f\u7684\u4eba\u5728\u5f8c\u671f\u9084\u5728\u4e0d\u5728\uff1a\u524d\u671f\u8acb\u9078\u8f03\u65e9\u7684\u90a3\u4e00\u6ce2\uff08\u4f8b\u5982 ", ex[1],
    # 原文：），後期選較晚的那一波（例如  | ）。
    "\uff09\uff0c\u5f8c\u671f\u9078\u8f03\u665a\u7684\u90a3\u4e00\u6ce2\uff08\u4f8b\u5982 ", ex[2], "\uff09\u3002"
  )
}

#' 選反時例子用的波次 c(較早, 較晚)：名稱看得出先後時照名稱排，不然把前期、後期對調
#' @param labels 目前選的前期、後期的波次名稱
#' @noRd
attrition_reversed_example <- function(labels) {
  labels <- as.character(labels %||% character(0))
  if (length(labels) != 2) return(NULL)
  nums <- wave_label_numbers(labels)
  if (!is.null(nums)) labels[order(nums)] else rev(labels)
}

#' 流失裡有人只用 ID 第一欄就配得上：狀態框的一句話
#' @noRd
attrition_id_only_text <- function(n, first) {
  paste0(
    # 原文：其中  |  人只用  |  配得上，可能不是真的流失。
    "\u5176\u4e2d ", kit_num(n), " \u4eba\u53ea\u7528 ", first, " \u914d\u5f97\u4e0a\uff0c\u53ef\u80fd\u4e0d\u662f\u771f\u7684\u6d41\u5931\u3002",
    # 原文：建議 ID 只選  |  再執行一次。
    "\u5efa\u8b70 ID \u53ea\u9078 ", first, " \u518d\u57f7\u884c\u4e00\u6b21\u3002"
  )
}

#' 波次名稱看得出先後時的編號：t1、t2、t3 → 1、2、3；w1、w2；2019、2020；
#' 第一波、第二波（中文數字先轉成阿拉伯數字）
#'
#' 每個名稱都要是「同樣的前後文字 + 一個數字」，而且數字不重複；看不出先後時 NULL。
#' @noRd
wave_label_numbers <- function(labels) {
  labels <- trimws(as.character(labels %||% character(0)))
  if (length(labels) < 2 || anyNA(labels)) return(NULL)
  labels <- chinese_numerals_to_digits(labels)
  pattern <- "^([^0-9]*?)([0-9]+(?:\\.[0-9]+)?)([^0-9]*)$"
  if (!all(grepl(pattern, labels, perl = TRUE))) return(NULL)
  prefix <- tolower(sub(pattern, "\\1", labels, perl = TRUE))
  suffix <- tolower(sub(pattern, "\\3", labels, perl = TRUE))
  nums <- as.numeric(sub(pattern, "\\2", labels, perl = TRUE))
  if (length(unique(prefix)) != 1 || length(unique(suffix)) != 1 || anyDuplicated(nums)) return(NULL)
  nums
}

#' 名稱裡的中文數字改成阿拉伯數字：第一波 → 第1波、十二 → 12、二〇一九 → 2019
#' @noRd
chinese_numerals_to_digits <- function(x) {
  # 原文：〇 | 零 | 一 | 二 | 三 | 四
  digits <- c("\u3007" = 0, "\u96f6" = 0, "\u4e00" = 1, "\u4e8c" = 2, "\u4e09" = 3, "\u56db" = 4,
              # 原文：五 | 六 | 七 | 八 | 九
              "\u4e94" = 5, "\u516d" = 6, "\u4e03" = 7, "\u516b" = 8, "\u4e5d" = 9)
  # 原文：十
  ten <- "\u5341"
  to_number <- function(run) {
    chars <- strsplit(run, "", fixed = TRUE)[[1]]
    if (ten %in% chars) {
      # 只處理「十」「十二」「二十」「二十三」這種兩位數
      at <- which(chars == ten)
      if (length(at) != 1 || at > 2 || length(chars) - at > 1) return(run)
      tens <- if (at == 1) 1 else digits[[chars[1]]]
      ones <- if (at == length(chars)) 0 else digits[[chars[at + 1]]]
      return(as.character(tens * 10 + ones))
    }
    paste(digits[chars], collapse = "")
  }
  # 原文：[〇零一二三四五六七八九十]+
  pattern <- "[\u3007\u96f6\u4e00\u4e8c\u4e09\u56db\u4e94\u516d\u4e03\u516b\u4e5d\u5341]+"
  m <- gregexpr(pattern, x, perl = TRUE)
  regmatches(x, m) <- lapply(regmatches(x, m), function(runs) vapply(runs, to_number, character(1), USE.NAMES = FALSE))
  x
}

#' 前期、後期是不是選反了：波次名稱看得出先後（t1 < t2）時看名稱，再看檔名裡的編號
#' （emo_w3.sav → 3），都看不出時看上傳順序
#'
#' 前期、後期的波次名稱（或檔名的編號）一樣時（例如同一個檔上傳兩次）不算選反。
#' @param labels 全部檔案的波次名稱（上傳順序）
#' @param pos 前期、後期在上傳順序裡是第幾個
#' @param file_names 全部檔案的檔名（上傳順序）；可不給
#' @param auto 全部檔案的波次名稱是不是照上傳順序自動給的（files$labels_auto()，邏輯向量）；
#'   可不給。前期、後期的名稱都是自動給的時，名稱的先後就是上傳順序，看不出真正的先後：
#'   不看名稱，只當成上傳順序的提醒（source = "order"，不停下來）
#' @return 一句理由，屬性 "source" 是 "label"（名稱）、"file"（檔名）或 "order"（上傳順序）；
#'   順序沒問題（或選到同一個檔、同一波）時 NULL。名稱或檔名看得出選反時 build_attrition() 會停下來
#' @noRd
attrition_reversed_reason <- function(labels, pos, file_names = NULL, auto = NULL) {
  if (length(pos) != 2 || anyNA(pos) || pos[1] == pos[2]) return(NULL)
  labels <- trimws(as.character(labels %||% character(0)))
  pair <- if (length(labels) >= max(pos)) labels[pos] else c(NA_character_, NA_character_)
  # 同一波（名稱一樣，例如同一個檔上傳兩次）：不算選反
  if (!anyNA(pair) && all(nzchar(pair)) && tolower(pair[1]) == tolower(pair[2])) return(NULL)
  auto <- as.logical(auto %||% logical(0))
  auto_pair <- length(auto) >= max(pos) && isTRUE(all(auto[pos]))
  nums <- NULL
  if (!auto_pair) {
    nums <- wave_label_numbers(labels)
    nums <- if (!is.null(nums)) nums[pos] else if (!anyNA(pair)) wave_label_numbers(pair)
  }
  if (!is.null(nums)) {
    if (nums[2] > nums[1]) return(NULL)
    return(structure(paste0(
      # 原文：後期樣本（ | ）的波次排在前期樣本（ | ）前面。
      "\u5f8c\u671f\u6a23\u672c\uff08", pair[2], "\uff09\u7684\u6ce2\u6b21\u6392\u5728\u524d\u671f\u6a23\u672c\uff08", pair[1], "\uff09\u524d\u9762\u3002"
    ), source = "label"))
  }
  files <- as.character(file_names %||% character(0))
  if (length(files) >= max(pos)) {
    fpair <- basename(files[pos])
    # 同一個檔名（同一個檔上傳兩次）：不算選反
    if (!anyNA(fpair) && fpair[1] == fpair[2]) return(NULL)
    fnums <- wave_number_from_name(fpair)
    if (!anyNA(fnums)) {
      if (fnums[2] >= fnums[1]) return(NULL)
      return(structure(paste0(
        # 原文：後期樣本的檔名（ | ）編號比前期樣本（ | ）小。
        "\u5f8c\u671f\u6a23\u672c\u7684\u6a94\u540d\uff08", fpair[2], "\uff09\u7de8\u865f\u6bd4\u524d\u671f\u6a23\u672c\uff08", fpair[1], "\uff09\u5c0f\u3002"
      ), source = "file"))
    }
  }
  if (pos[2] > pos[1]) return(NULL)
  if (auto_pair) {
    # 名稱是自動給的（檔名看不出波次，例如 a.sav、b.sav）：說出是哪兩個檔，也說怎麼不理它
    shown <- if (length(files) >= max(pos)) file_display_name(pair, basename(files[pos])) else pair
    return(structure(paste0(
      # 原文：波次名稱是照上傳順序自動給的：後期樣本（
      "\u6ce2\u6b21\u540d\u7a31\u662f\u7167\u4e0a\u50b3\u9806\u5e8f\u81ea\u52d5\u7d66\u7684\uff1a\u5f8c\u671f\u6a23\u672c\uff08", shown[2],
      # 原文：）在上傳順序裡排在前期樣本（
      "\uff09\u5728\u4e0a\u50b3\u9806\u5e8f\u88e1\u6392\u5728\u524d\u671f\u6a23\u672c\uff08", shown[1],
      # 原文：）前面。如果前期樣本其實是較早的一波，可以不用管這個提醒，或到「檔案上傳」改波次名稱。
      "\uff09\u524d\u9762\u3002\u5982\u679c\u524d\u671f\u6a23\u672c\u5176\u5be6\u662f\u8f03\u65e9\u7684\u4e00\u6ce2\uff0c\u53ef\u4ee5\u4e0d\u7528\u7ba1\u9019\u500b\u63d0\u9192\uff0c\u6216\u5230\u300c\u6a94\u6848\u4e0a\u50b3\u300d\u6539\u6ce2\u6b21\u540d\u7a31\u3002"
    ), source = "order", auto = TRUE))
  }
  structure(
    # 原文：後期樣本的檔案在上傳順序裡排在前期樣本前面。
    "\u5f8c\u671f\u6a23\u672c\u7684\u6a94\u6848\u5728\u4e0a\u50b3\u9806\u5e8f\u88e1\u6392\u5728\u524d\u671f\u6a23\u672c\u524d\u9762\u3002",
    source = "order"
  )
}

#' 選反的理由是看名稱或檔名得出的（不只是上傳順序）：這時結果幾乎一定不對，要停下來
#' @noRd
attrition_reversed_sure <- function(reason) {
  src <- if (is.character(reason)) attr(reason, "source", exact = TRUE)
  identical(src, "label") || identical(src, "file")
}
