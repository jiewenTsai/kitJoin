# 長/寬格式轉換：tidyr::pivot_wider() / pivot_longer() 的檢查與執行
#
# 設定一律用 tidyr 的參數名稱存成 list，介面、檢查、教學程式碼共用同一份。

# kitsUI 分數表（一列 = 一次施測 × 一個領域）一定有的欄位
KITSUI_SCORE_REQUIRED <- c("visit_id", "domain", "d_score", "scale", "bank")

# kitsUI 分數表預設的 id_cols（依序；只取資料中有的）
KITSUI_SCORE_ID_COLS <- c(
  "visit_id", "subj_id", "cohort", "wave_m", "age_m", "sex", "round"
)

#' pivot_wider 的設定（預設值同 tidyr）
#'
#' @param id_cols id 欄；NULL = tidyr 預設（其餘全部欄位）
#' @param names_from 新欄名來自哪一欄（一欄）
#' @param values_from 要攤開的值（可多欄）
#' @param names_prefix,names_sep,names_glue,names_vary 同 tidyr
#' @param names_sort 新欄照欄名來源的值排序（tidyr 的預設 FALSE：照資料裡第一次出現的順序）
#' @param values_fill 缺的格子填什麼：使用者輸入的文字；"" 或 NULL = 不填（NA）
#' @noRd
wider_args <- function(id_cols = NULL, names_from = character(0),
                       values_from = character(0), names_prefix = "",
                       names_sep = "_", names_glue = NULL,
                       names_vary = "fastest", values_fill = NULL, names_sort = FALSE) {
  blank <- function(x) is.null(x) || length(x) == 0 || !nzchar(x[1])
  list(
    id_cols = if (length(id_cols) == 0) NULL else id_cols,
    names_from = names_from %||% character(0),
    values_from = values_from %||% character(0),
    names_prefix = if (blank(names_prefix)) "" else names_prefix,
    names_sep = if (is.null(names_sep)) "_" else names_sep,
    names_glue = if (blank(names_glue)) NULL else names_glue,
    names_vary = if (blank(names_vary)) "fastest" else names_vary,
    names_sort = isTRUE(names_sort),
    values_fill = if (blank(values_fill)) NULL else values_fill
  )
}

#' pivot_longer 的設定（預設值同 tidyr）
#'
#' @param cols 要收起來的欄（cols_exclude = TRUE 時是不轉的欄）
#' @param cols_exclude TRUE = cols 以外的全部欄都轉（程式碼寫成 !c(...)）
#' @param names_to 欄名放到哪一欄（可多個，搭配 names_pattern）
#' @param values_to 值放到哪一欄
#' @param names_prefix,names_pattern 同 tidyr；"" = 不用
#' @param values_drop_na 是否丟掉值是 NA 的列
#' @noRd
longer_args <- function(cols = character(0), names_to = "name",
                        values_to = "value", names_prefix = NULL,
                        names_pattern = NULL, values_drop_na = FALSE,
                        cols_exclude = FALSE) {
  blank <- function(x) is.null(x) || length(x) == 0 || !nzchar(x[1])
  names_to <- if (blank(names_to)) "name" else names_to
  list(
    cols = cols %||% character(0),
    cols_exclude = isTRUE(cols_exclude),
    names_to = names_to[nzchar(names_to)],
    values_to = if (blank(values_to)) "value" else values_to,
    names_prefix = if (blank(names_prefix)) NULL else names_prefix,
    names_pattern = if (blank(names_pattern)) NULL else names_pattern,
    values_drop_na = isTRUE(values_drop_na)
  )
}

#' 實際用到的 id 欄：id_cols 為 NULL 時同 tidyr，取其餘全部欄位
#' @noRd
wider_id_cols <- function(data, args) {
  args$id_cols %||% setdiff(names(data), c(args$names_from, args$values_from))
}

#' 檢查 id 欄時用哪一欄代表「同一筆」：visit_id → 像 ID 的欄 → 第一欄
#' @noRd
pick_check_id <- function(id_cols) {
  if ("visit_id" %in% id_cols) return("visit_id")
  guessed <- guess_id_cols(id_cols)
  if (length(guessed) > 0) guessed[1] else utils::head(id_cols, 1)
}


# ── 檢查 ─────────────────────────────────────────────────────────────────────

#' id × names_from 是否唯一（pivot_wider 不彙總，重複就不能轉）
#'
#' @param data 資料框
#' @param keys id_cols 加上 names_from
#' @return list(ok, n_keys = 重複的組合數, rows = 重複的列；第一欄「列次」為原檔列次)
#' @noRd
check_key_unique <- function(data, keys) {
  # 沒有重複（最常見）：用 0 橫列的表走同一條路，回傳的形狀一樣，但不用在上千直欄上分組
  if (!vctrs::vec_duplicate_any(data[keys])) data <- data[0, , drop = FALSE]
  counted <- data |>
    # 原文：列次
    dplyr::mutate("\u5217\u6b21" = dplyr::row_number(), .before = 1) |>
    dplyr::add_count(dplyr::across(dplyr::all_of(keys)), name = ".kit_n")
  rows <- counted[counted$.kit_n > 1, , drop = FALSE] |>
    # 原文：列次
    dplyr::arrange(dplyr::across(dplyr::all_of(c(keys, "\u5217\u6b21")))) |>
    # 原文：列次 | 重複次數
    dplyr::select("\u5217\u6b21", dplyr::all_of(keys), "\u91cd\u8907\u6b21\u6578" = ".kit_n")
  n_keys <- nrow(dplyr::distinct(rows, dplyr::across(dplyr::all_of(keys))))
  list(ok = nrow(rows) == 0, n_keys = n_keys, rows = rows)
}

#' id_cols 中的其他欄，在同一個 id 內是否只有一個值
#'
#' 不一致時 pivot_wider 會把同一個 id 拆成好幾列（例如疊了兩個 round 的分數表，
#' round 放在 id_cols 會讓同一次施測變成兩列）。
#'
#' @param data 資料框
#' @param id 代表「同一筆」的欄（例如 visit_id）
#' @param cols id_cols 中要檢查的其他欄
#' @return list(ok, cols = 不一致的欄, n_ids = 受影響的 id 數, rows = 受影響的列)
#' @noRd
check_id_constant <- function(data, id, cols) {
  cols <- setdiff(intersect(cols, names(data)), id)
  empty <- list(ok = TRUE, cols = character(0), n_ids = 0L, rows = data[0, ])
  if (length(id) == 0 || length(cols) == 0) return(empty)
  # 每一欄：(id, 值) 的組合比 id 多，就是同一個 id 裡有不只一個值（vctrs 算，不用 group_by）
  gid <- vctrs::vec_group_id(data[id])
  n_ids <- attr(gid, "n")
  attr(gid, "n") <- NULL
  bad_groups <- logical(n_ids)
  bad_cols <- character(0)
  for (col in cols) {
    pairs <- vctrs::vec_unique_loc(data.frame(g = gid, x = vctrs::vec_proxy_equal(data[[col]])))
    if (length(pairs) == n_ids) next
    bad_cols <- c(bad_cols, col)
    g <- gid[pairs]
    bad_groups[g[duplicated(g)]] <- TRUE
  }
  if (length(bad_cols) == 0) return(empty)
  hit <- which(bad_groups[gid])
  rows <- data[hit, , drop = FALSE]
  # 原文：列次
  rows[["\u5217\u6b21"]] <- hit
  rows <- rows |>
    # 原文：列次
    dplyr::arrange(dplyr::across(dplyr::all_of(c(id, "\u5217\u6b21")))) |>
    # 原文：列次
    dplyr::select("\u5217\u6b21", dplyr::all_of(c(id, bad_cols)), dplyr::everything())
  list(ok = FALSE, cols = bad_cols, n_ids = sum(bad_groups), rows = rows)
}

#' 轉換後的新欄名：與 id 欄撞名、彼此重複、不符合 SPSS 規則
#'
#' @return list(names = 新欄名, collide = 與 id 欄同名者, dup = 重複者,
#'   sav = SAV 會改名的新欄名，具名向量：原名 → 新名)
#' @noRd
check_wider_names <- function(data, args) {
  spec <- tidyr::build_wider_spec(
    data,
    names_from = dplyr::all_of(args$names_from),
    values_from = dplyr::all_of(args$values_from),
    names_prefix = args$names_prefix,
    names_sep = args$names_sep,
    names_glue = args$names_glue,
    names_vary = args$names_vary,
    names_sort = isTRUE(args$names_sort)
  )
  new <- spec$.name
  id_cols <- wider_id_cols(data, args)
  renamed <- sav_renamed_cols(c(id_cols, new))
  list(
    names = new,
    collide = intersect(new, id_cols),
    dup = unique(new[duplicated(new)]),
    sav = renamed[names(renamed) %in% new]
  )
}

#' 使用者輸入的 values_fill 轉成 tidyr 的值
#'
#' 數字只填進數值欄、文字只填進文字欄（型別不合 tidyr 會報錯）；
#' 全部欄位都適用時回傳單一值，否則回傳具名 list。
#'
#' @return NULL（不填）、單一值或具名 list
#' @noRd
parse_values_fill <- function(text, data, values_from) {
  if (is.null(text) || !nzchar(trimws(text))) return(NULL)
  text <- trimws(text)
  num <- suppressWarnings(as.numeric(text))
  is_num <- !is.na(num)
  fits <- vapply(values_from, function(col) {
    x <- data[[col]]
    if (is_num) is.numeric(x) else is.character(x)
  }, logical(1))
  value <- if (is_num) num else text
  if (!any(fits)) return(NULL)
  if (all(fits)) return(value)
  stats::setNames(rep(list(value), sum(fits)), values_from[fits])
}

#' 每個 names_from 的值：空白格是「沒有這一列」還是「有列但值空白」
#'
#' 轉成寬格式後，兩種情況都是 NA；這張表讓使用者分得出來
#' （例如 kitsUI 分數表：沒有測這個領域 vs 有測但還沒放上 D 量尺）。
#'
#' @return tibble：names_from 的值、轉換後列數、沒有這一列、
#'   各 values_from 欄「有列但空白」的列數
#' @noRd
empty_cells_by_name <- function(data, id_cols, names_from, values_from) {
  # 只用到 id、names_from、values_from；id 先變成一個組號，每個值不再各複製一份資料
  gid <- vctrs::vec_group_id(data[id_cols])
  n_out <- attr(gid, "n")
  attr(gid, "n") <- NULL
  key <- data[[names_from]]
  lvl_id <- vctrs::vec_match(key, vctrs::vec_unique(key))
  levels <- vctrs::vec_unique(key)
  n_lvl <- length(levels)
  pairs <- vctrs::vec_unique(data.frame(l = lvl_id, g = gid))
  present <- tabulate(pairs$l, nbins = n_lvl)
  out <- tibble::as_tibble(c(
    stats::setNames(list(kits_id_text(levels)), names_from),
    # 原文：轉換後橫列數 | 沒有這一個橫列
    list("\u8f49\u63db\u5f8c\u6a6b\u5217\u6578" = rep(n_out, n_lvl), "\u6c92\u6709\u9019\u4e00\u500b\u6a6b\u5217" = n_out - present)
  ))
  for (v in values_from) {
    # 原文：有橫列但空白：
    out[[paste0("\u6709\u6a6b\u5217\u4f46\u7a7a\u767d\uff1a", v)]] <- tabulate(lvl_id[is.na(data[[v]])], nbins = n_lvl)
  }
  out
}


# ── 執行 ─────────────────────────────────────────────────────────────────────

#' 長轉寬（含檢查與白話摘要）
#'
#' 不做 values_fn：id × names_from 重複時直接停下，不默默彙總、不產生 list 欄。
#'
#' @param data 資料框
#' @param args wider_args() 的結果
#' @param check_id 檢查 id 欄時代表「同一筆」的欄；NULL = pick_check_id()
#' @return list(result, id_cols, summary, warnings, id_check, empty, names)
#' @noRd
reshape_wider <- function(data, args, check_id = NULL) {
  if (length(args$names_from) != 1) {
    # 原文：請選「哪一個直欄的值變成新的直欄名稱」，例如 wave。
    kit_abort("\u8acb\u9078\u300c\u54ea\u4e00\u500b\u76f4\u6b04\u7684\u503c\u8b8a\u6210\u65b0\u7684\u76f4\u6b04\u540d\u7a31\u300d\uff0c\u4f8b\u5982 wave\u3002")
  }
  if (length(args$values_from) == 0) {
    # 原文：請至少選一個直欄「要填進新直欄的值」，例如 score。
    kit_abort("\u8acb\u81f3\u5c11\u9078\u4e00\u500b\u76f4\u6b04\u300c\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c\u300d\uff0c\u4f8b\u5982 score\u3002")
  }
  if (args$names_from %in% args$values_from) {
    # 原文： 不能同時是「變成新直欄名稱的直欄」和「要填進新直欄的值」。
    kit_abort(args$names_from, " \u4e0d\u80fd\u540c\u6642\u662f\u300c\u8b8a\u6210\u65b0\u76f4\u6b04\u540d\u7a31\u7684\u76f4\u6b04\u300d\u548c\u300c\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c\u300d\u3002")
  }
  id_cols <- wider_id_cols(data, args)
  overlap <- intersect(id_cols, c(args$names_from, args$values_from))
  if (length(overlap) > 0) {
    kit_abort(
      # 原文：、 |  同時是「辨認每一橫列的直欄」和「新直欄名稱／要填的值」，
      paste(overlap, collapse = "\u3001"), " \u540c\u6642\u662f\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u300d\u548c\u300c\u65b0\u76f4\u6b04\u540d\u7a31\uff0f\u8981\u586b\u7684\u503c\u300d\uff0c",
      # 原文：請從「辨認每一橫列的直欄」拿掉。
      "\u8acb\u5f9e\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u300d\u62ff\u6389\u3002"
    )
  }
  dup <- check_key_unique(data, c(id_cols, args$names_from))
  if (!dup$ok) {
    kit_abort(
      # 原文：有  |  組「辨認每一橫列的直欄 ×  | 」出現不只一次，
      "\u6709 ", kit_num(dup$n_keys), " \u7d44\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04 \u00d7 ", args$names_from, "\u300d\u51fa\u73fe\u4e0d\u53ea\u4e00\u6b21\uff0c",
      # 原文：同一格會有好幾個值，所以停下來沒有轉換（本工具不自動彙總）。
      "\u540c\u4e00\u683c\u6703\u6709\u597d\u5e7e\u500b\u503c\uff0c\u6240\u4ee5\u505c\u4e0b\u4f86\u6c92\u6709\u8f49\u63db\uff08\u672c\u5de5\u5177\u4e0d\u81ea\u52d5\u5f59\u7e3d\uff09\u3002",
      # 原文：請看下方列出的重複橫列：把能區分它們的直欄加進「辨認每一橫列的直欄」，或先回原檔處理重複。
      "\u8acb\u770b\u4e0b\u65b9\u5217\u51fa\u7684\u91cd\u8907\u6a6b\u5217\uff1a\u628a\u80fd\u5340\u5206\u5b83\u5011\u7684\u76f4\u6b04\u52a0\u9032\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u300d\uff0c\u6216\u5148\u56de\u539f\u6a94\u8655\u7406\u91cd\u8907\u3002"
    )
  }
  nm <- check_wider_names(data, args)
  if (length(nm$collide) > 0) {
    kit_abort(
      # 原文：轉換後的新直欄名稱和 id 直欄同名： | 、 | 。
      "\u8f49\u63db\u5f8c\u7684\u65b0\u76f4\u6b04\u540d\u7a31\u548c id \u76f4\u6b04\u540c\u540d\uff1a", paste(nm$collide, collapse = "\u3001"), "\u3002",
      # 原文：請在進階設定改「直欄名稱格式」或「直欄名稱前綴」，讓新直欄名稱不一樣。
      "\u8acb\u5728\u9032\u968e\u8a2d\u5b9a\u6539\u300c\u76f4\u6b04\u540d\u7a31\u683c\u5f0f\u300d\u6216\u300c\u76f4\u6b04\u540d\u7a31\u524d\u7db4\u300d\uff0c\u8b93\u65b0\u76f4\u6b04\u540d\u7a31\u4e0d\u4e00\u6a23\u3002"
    )
  }
  if (length(nm$dup) > 0) {
    kit_abort(
      # 原文：轉換後有重複的新直欄名稱： | 、 | 。
      "\u8f49\u63db\u5f8c\u6709\u91cd\u8907\u7684\u65b0\u76f4\u6b04\u540d\u7a31\uff1a", paste(utils::head(nm$dup, 5), collapse = "\u3001"), "\u3002",
      # 原文：請在進階設定的「直欄名稱格式」放進 {.value}，讓每個值直欄的名字不同。
      "\u8acb\u5728\u9032\u968e\u8a2d\u5b9a\u7684\u300c\u76f4\u6b04\u540d\u7a31\u683c\u5f0f\u300d\u653e\u9032 {.value}\uff0c\u8b93\u6bcf\u500b\u503c\u76f4\u6b04\u7684\u540d\u5b57\u4e0d\u540c\u3002"
    )
  }

  fill <- parse_values_fill(args$values_fill, data, args$values_from)
  result <- tidyr::pivot_wider(
    data,
    id_cols = dplyr::all_of(id_cols),
    names_from = dplyr::all_of(args$names_from),
    values_from = dplyr::all_of(args$values_from),
    names_prefix = args$names_prefix,
    names_sep = args$names_sep,
    names_glue = args$names_glue,
    names_vary = args$names_vary,
    names_sort = isTRUE(args$names_sort),
    values_fill = fill
  )

  check_id <- check_id %||% pick_check_id(id_cols)
  id_check <- check_id_constant(data, check_id, id_cols)
  empty <- empty_cells_by_name(data, id_cols, args$names_from, args$values_from)
  list(
    result = result,
    id_cols = id_cols,
    summary = wider_summary(data, result, args, nm$names),
    warnings = wider_warnings(data, args, fill, id_check, check_id, nm),
    id_check = id_check,
    empty = empty,
    names = nm$names
  )
}

#' 長轉寬的白話摘要
#' @noRd
wider_summary <- function(data, result, args, new_names) {
  levels <- unique(data[[args$names_from]])
  c(
    paste0(
      # 原文：轉換前  | ；
      "\u8f49\u63db\u524d ", kit_dims(nrow(data), ncol(data)), "\uff1b",
      # 原文：轉換後  | 。
      "\u8f49\u63db\u5f8c ", kit_dims(nrow(result), ncol(result)), "\u3002"
    ),
    paste0(
      # 原文： 有  |  個值（
      args$names_from, " \u6709 ", kit_num(length(levels)), " \u500b\u503c\uff08",
      # 原文：、
      paste(utils::head(levels, 6), collapse = "\u3001"),
      # 原文：…
      if (length(levels) > 6) "\u2026" else "",
      # 原文：），新增  |  直欄，例如 
      "\uff09\uff0c\u65b0\u589e ", kit_num(length(new_names)), " \u76f4\u6b04\uff0c\u4f8b\u5982 ",
      # 原文：、 | 。
      paste(utils::head(new_names, 3), collapse = "\u3001"), "\u3002"
    )
  )
}

#' 長轉寬選的直欄看起來選錯了：值是編號或文字、新直欄名稱來自人的特徵（例如性別）
#'
#' 只提醒、不擋。值的直欄：欄名像 ID，或每個橫列都不一樣（像編號）；或是文字直欄。
#' 新直欄名稱的直欄：只有 3 個以下的值、不像波次或題號，而且同一個人（ID）每一橫列都一樣；
#' 或值很多（4 個以上）、不像波次或題號，而且每個人只有一個值（例如 age_m）；
#' 或值很多（20 個以上），每個人只有其中一小部分（長檔每人三波的 age_m）。
#' @noRd
wider_choice_warnings <- function(data, args) {
  # 原文：、
  shown <- function(x) paste(utils::head(x, 3), collapse = "\u3001")
  n <- nrow(data)
  out <- character(0)
  out_names <- character(0)
  # 像 ID 的欄名只算一次（要填的值有上千直欄時，每一直欄各算一次很慢）
  id_like <- guess_id_cols(names(data))
  all_text <- all(vapply(data[args$values_from], is.character, logical(1)))
  for (v in args$values_from) {
    raw <- data[[v]]
    x <- if (is.factor(raw)) as.character(raw) else as.vector(unclass(raw))
    # 每個橫列都不一樣、而且是整數或文字（連續的分數也可能都不一樣，不算）
    whole <- is.character(x) || is.numeric(x) && all(x == round(x))
    all_diff <- n >= 10 && !anyNA(x) && whole && vctrs::vec_unique_count(x) == n
    if (v %in% id_like || all_diff) {
      out <- c(out, paste0(
        # 原文：要填進新直欄的值選了  | ，它看起來是編號（每個橫列都不一樣）。
        "\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c\u9078\u4e86 ", v, "\uff0c\u5b83\u770b\u8d77\u4f86\u662f\u7de8\u865f\uff08\u6bcf\u500b\u6a6b\u5217\u90fd\u4e0d\u4e00\u6a23\uff09\u3002",
        # 原文：這樣新直欄裡放的是編號、不是分數，通常不是你要的。
        "\u9019\u6a23\u65b0\u76f4\u6b04\u88e1\u653e\u7684\u662f\u7de8\u865f\u3001\u4e0d\u662f\u5206\u6578\uff0c\u901a\u5e38\u4e0d\u662f\u4f60\u8981\u7684\u3002",
        # 原文：「要填進新直欄的值」通常選分數這類直欄； |  留在「辨認每一橫列的直欄」。
        "\u300c\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c\u300d\u901a\u5e38\u9078\u5206\u6578\u9019\u985e\u76f4\u6b04\uff1b", v, " \u7559\u5728\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u300d\u3002"
      ))
    } else if (is.character(x) && all_text) {
      # 只在要攤開的值全部是文字時提醒（kitsUI 分數表的 scale 這種文字直欄和分數一起攤開是正常的）
      out <- c(out, paste0(
        # 原文：要填進新直欄的值  |  是文字直欄。這裡通常選分數這類數字；本來就要攤開文字的話，可以不理。
        "\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c ", v, " \u662f\u6587\u5b57\u76f4\u6b04\u3002\u9019\u88e1\u901a\u5e38\u9078\u5206\u6578\u9019\u985e\u6578\u5b57\uff1b\u672c\u4f86\u5c31\u8981\u6524\u958b\u6587\u5b57\u7684\u8a71\uff0c\u53ef\u4ee5\u4e0d\u7406\u3002"
      ))
    }
  }
  nf <- args$names_from
  lev <- unique(stats::na.omit(kits_id_text(data[[nf]])))
  time_like <- tolower(nf) %in% RESHAPE_NAMES_FROM_HINTS ||
    # 原文：wave|time|visit|round|occasion|item|波|次|題
    grepl("wave|time|visit|round|occasion|item|\u6ce2|\u6b21|\u984c", nf, ignore.case = TRUE)
  if (length(lev) >= 1 && length(lev) <= 3 && !time_like) {
    # 人的特徵：同一個 ID 的每一橫列都一樣。ID 都只有一個橫列時（資料其實是寬的）一定「一樣」，
    # 這時再看欄名像不像性別、組別這類特徵
    ids <- setdiff(guess_id_cols(names(data)), nf)
    n_id <- if (length(ids) > 0) vctrs::vec_unique_count(data[ids[1]]) else n
    same <- length(ids) == 0 || vctrs::vec_unique_count(data[c(ids[1], nf)]) == n_id
    # 原文：^(sex|gender|group|grp|school|class|city|area|cohort)$|性別|組別|班級|學校|縣市
    person_name <- grepl("^(sex|gender|group|grp|school|class|city|area|cohort)$|\u6027\u5225|\u7d44\u5225|\u73ed\u7d1a|\u5b78\u6821|\u7e23\u5e02",
                         nf, ignore.case = TRUE)
    if (same && (n_id < n || person_name)) {
      out_names <- paste0(
        # 原文：新直欄名稱來自  | ，它只有  |  個值（ | ），
        "\u65b0\u76f4\u6b04\u540d\u7a31\u4f86\u81ea ", nf, "\uff0c\u5b83\u53ea\u6709 ", length(lev), " \u500b\u503c\uff08", shown(lev), "\uff09\uff0c",
        # 原文：而且同一個人每一橫列都一樣，看起來是人的特徵（例如性別），不是波次或題號。
        "\u800c\u4e14\u540c\u4e00\u500b\u4eba\u6bcf\u4e00\u6a6b\u5217\u90fd\u4e00\u6a23\uff0c\u770b\u8d77\u4f86\u662f\u4eba\u7684\u7279\u5fb5\uff08\u4f8b\u5982\u6027\u5225\uff09\uff0c\u4e0d\u662f\u6ce2\u6b21\u6216\u984c\u865f\u3002",
        # 原文：這樣轉出來的新直欄就叫  | ，通常不是你要的。
        "\u9019\u6a23\u8f49\u51fa\u4f86\u7684\u65b0\u76f4\u6b04\u5c31\u53eb ", shown(lev), "\uff0c\u901a\u5e38\u4e0d\u662f\u4f60\u8981\u7684\u3002",
        # 原文：「哪一個直欄的值變成新的直欄名稱」通常選波次（例如 wave）或題號（例如 item_id）。
        "\u300c\u54ea\u4e00\u500b\u76f4\u6b04\u7684\u503c\u8b8a\u6210\u65b0\u7684\u76f4\u6b04\u540d\u7a31\u300d\u901a\u5e38\u9078\u6ce2\u6b21\uff08\u4f8b\u5982 wave\uff09\u6216\u984c\u865f\uff08\u4f8b\u5982 item_id\uff09\u3002"
      )
    }
  }
  # 值很多、而且每個人只有一個值（例如 age_m）：像人的特徵，不是波次或題號。
  # 轉出來每個人只有一欄有值，其他都是空的
  ids <- setdiff(guess_id_cols(names(data)), nf)
  if (length(out_names) == 0 && length(lev) > 3 && !time_like && length(ids) > 0) {
    has <- !is.na(data[[nf]])
    n_pairs <- vctrs::vec_unique_count(data[has, c(ids[1], nf)])
    n_ids <- vctrs::vec_unique_count(data[has, ids[1]])
    one_each <- n_pairs == n_ids
    # 長檔：每個人有好幾個值，但只是全部值裡的一小部分（例如每人三波的實際月齡）
    per_id <- n_pairs / max(n_ids, 1)
    sparse <- !one_each && length(lev) > 20 && per_id <= length(lev) / 4
    if (sparse) {
      out_names <- paste0(
        # 原文：新直欄名稱來自  | ，它有  |  個值，每個人只有其中幾個（平均 
        "\u65b0\u76f4\u6b04\u540d\u7a31\u4f86\u81ea ", nf, "\uff0c\u5b83\u6709 ", kit_num(length(lev)), " \u500b\u503c\uff0c\u6bcf\u500b\u4eba\u53ea\u6709\u5176\u4e2d\u5e7e\u500b\uff08\u5e73\u5747 ",
        # 原文： 個），像每個人自己的特徵（例如實際月齡），不是波次或題號。
        format(round(per_id, 1), nsmall = 0, trim = TRUE), " \u500b\uff09\uff0c\u50cf\u6bcf\u500b\u4eba\u81ea\u5df1\u7684\u7279\u5fb5\uff08\u4f8b\u5982\u5be6\u969b\u6708\u9f61\uff09\uff0c\u4e0d\u662f\u6ce2\u6b21\u6216\u984c\u865f\u3002",
        # 原文：這樣會轉出  |  個新直欄，大部分是空的，轉換也會很慢，通常不是你要的。
        "\u9019\u6a23\u6703\u8f49\u51fa ", kit_num(length(lev)), " \u500b\u65b0\u76f4\u6b04\uff0c\u5927\u90e8\u5206\u662f\u7a7a\u7684\uff0c\u8f49\u63db\u4e5f\u6703\u5f88\u6162\uff0c\u901a\u5e38\u4e0d\u662f\u4f60\u8981\u7684\u3002",
        # 原文：「哪一個直欄的值變成新的直欄名稱」通常選波次（例如 wave）或題號（例如 item_id）。
        "\u300c\u54ea\u4e00\u500b\u76f4\u6b04\u7684\u503c\u8b8a\u6210\u65b0\u7684\u76f4\u6b04\u540d\u7a31\u300d\u901a\u5e38\u9078\u6ce2\u6b21\uff08\u4f8b\u5982 wave\uff09\u6216\u984c\u865f\uff08\u4f8b\u5982 item_id\uff09\u3002"
      )
    }
    if (one_each) {
      out_names <- paste0(
        # 原文：新直欄名稱來自  | ，它每個人不一樣，像人的特徵，不是波次或題號。
        "\u65b0\u76f4\u6b04\u540d\u7a31\u4f86\u81ea ", nf, "\uff0c\u5b83\u6bcf\u500b\u4eba\u4e0d\u4e00\u6a23\uff0c\u50cf\u4eba\u7684\u7279\u5fb5\uff0c\u4e0d\u662f\u6ce2\u6b21\u6216\u984c\u865f\u3002",
        # 原文：這樣會轉出  |  個新直欄，每個人只有一欄有值，其他都是空的，通常不是你要的。
        "\u9019\u6a23\u6703\u8f49\u51fa ", kit_num(length(lev)), " \u500b\u65b0\u76f4\u6b04\uff0c\u6bcf\u500b\u4eba\u53ea\u6709\u4e00\u6b04\u6709\u503c\uff0c\u5176\u4ed6\u90fd\u662f\u7a7a\u7684\uff0c\u901a\u5e38\u4e0d\u662f\u4f60\u8981\u7684\u3002",
        # 原文：「哪一個直欄的值變成新的直欄名稱」通常選波次（例如 wave）或題號（例如 item_id）。
        "\u300c\u54ea\u4e00\u500b\u76f4\u6b04\u7684\u503c\u8b8a\u6210\u65b0\u7684\u76f4\u6b04\u540d\u7a31\u300d\u901a\u5e38\u9078\u6ce2\u6b21\uff08\u4f8b\u5982 wave\uff09\u6216\u984c\u865f\uff08\u4f8b\u5982 item_id\uff09\u3002"
      )
    }
  }
  # 新直欄名稱來自人的特徵最直接，先講
  c(out_names, out)
}

#' 長轉寬的提醒：id 欄不一致、names_from 有空白、values_fill 沒用上、SAV 改名
#' @noRd
wider_warnings <- function(data, args, fill, id_check, check_id, nm) {
  n_na_name <- sum(is.na(data[[args$names_from]]))
  # 最直接的先講：選的直欄本身看起來選錯了（新直欄名稱、要填的值），再講方向可能選錯了；
  # 畫面只先列前兩點
  few <- function(x) paste0(paste(utils::head(x, 4), collapse = "\u3001"), if (length(x) > 4) "\u2026")
  fmt <- if (!id_check$ok) reshape_guess_format(data)
  c(
    wider_choice_warnings(data, args),
    if (!id_check$ok && identical(fmt$format, "long")) {
      # 資料本來就是長的（同一個 ID 有好幾橫列）：方向沒錯，是辨認每一橫列的直欄放了會變的直欄
      id <- fmt$id_col
      paste0(
        # 原文：辨認每一橫列的直欄太多，通常只要  | ：
        "\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u592a\u591a\uff0c\u901a\u5e38\u53ea\u8981 ", id, "\uff1a",
        # 原文： 在  |  相同的橫列裡不只一個值，所以 
        few(id_check$cols), " \u5728 ", check_id, " \u76f8\u540c\u7684\u6a6b\u5217\u88e1\u4e0d\u53ea\u4e00\u500b\u503c\uff0c\u6240\u4ee5 ",
        # 原文： 個  |  值各被拆成好幾橫列（例子在下方「被拆開的橫列」）。
        kit_num(id_check$n_ids), " \u500b ", check_id, " \u503c\u5404\u88ab\u62c6\u6210\u597d\u5e7e\u6a6b\u5217\uff08\u4f8b\u5b50\u5728\u4e0b\u65b9\u300c\u88ab\u62c6\u958b\u7684\u6a6b\u5217\u300d\uff09\u3002",
        if (is.null(args$id_cols)) {
          paste0(
            # 原文：請取消「其餘的直欄都用來辨認每一橫列」，「辨認每一橫列的直欄」只選 
            "\u8acb\u53d6\u6d88\u300c\u5176\u9918\u7684\u76f4\u6b04\u90fd\u7528\u4f86\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u300d\uff0c\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u300d\u53ea\u9078 ", id,
            # 原文：；要變成新直欄的放進「要填進新直欄的值」。
            "\uff1b\u8981\u8b8a\u6210\u65b0\u76f4\u6b04\u7684\u653e\u9032\u300c\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c\u300d\u3002"
          )
        } else {
          paste0(
            # 原文：請從「辨認每一橫列的直欄」拿掉 
            "\u8acb\u5f9e\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u300d\u62ff\u6389 ", few(id_check$cols),
            # 原文：，或把它們移到「要填進新直欄的值」。
            "\uff0c\u6216\u628a\u5b83\u5011\u79fb\u5230\u300c\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c\u300d\u3002"
          )
        }
      )
    } else if (!id_check$ok) {
      paste0(
        # 先講白話：這個組合不像長資料，方向可能選錯了
        # 原文：選的組合看起來不像長資料： |  相同的資料被拆成好幾個橫列，方向可能選錯了（這個檔案也許要「寬轉長」）。
        "\u9078\u7684\u7d44\u5408\u770b\u8d77\u4f86\u4e0d\u50cf\u9577\u8cc7\u6599\uff1a", check_id, " \u76f8\u540c\u7684\u8cc7\u6599\u88ab\u62c6\u6210\u597d\u5e7e\u500b\u6a6b\u5217\uff0c\u65b9\u5411\u53ef\u80fd\u9078\u932f\u4e86\uff08\u9019\u500b\u6a94\u6848\u4e5f\u8a31\u8981\u300c\u5bec\u8f49\u9577\u300d\uff09\u3002",
        # 原文：原因： |  在 |  相同的橫列裡不只一個值，所以 
        "\u539f\u56e0\uff1a", few(id_check$cols), " \u5728 ", check_id, " \u76f8\u540c\u7684\u6a6b\u5217\u88e1\u4e0d\u53ea\u4e00\u500b\u503c\uff0c\u6240\u4ee5 ",
        # 原文： 個  |  值各被拆成好幾橫列（例子在下方「被拆開的橫列」）。
        kit_num(id_check$n_ids), " \u500b ", check_id, " \u503c\u5404\u88ab\u62c6\u6210\u597d\u5e7e\u6a6b\u5217\uff08\u4f8b\u5b50\u5728\u4e0b\u65b9\u300c\u88ab\u62c6\u958b\u7684\u6a6b\u5217\u300d\uff09\u3002",
        # 原文：可以把 
        "\u53ef\u4ee5\u628a ", few(id_check$cols),
        # 原文： 移到「要填進新直欄的值」，或從「辨認每一橫列的直欄」拿掉。
        " \u79fb\u5230\u300c\u8981\u586b\u9032\u65b0\u76f4\u6b04\u7684\u503c\u300d\uff0c\u6216\u5f9e\u300c\u8fa8\u8a8d\u6bcf\u4e00\u6a6b\u5217\u7684\u76f4\u6b04\u300d\u62ff\u6389\u3002"
      )
    },
    if (n_na_name > 0) {
      paste0(
        # 原文： 有  |  橫列是空白，
        args$names_from, " \u6709 ", kit_num(n_na_name), " \u6a6b\u5217\u662f\u7a7a\u767d\uff0c",
        # 原文：轉換後會變成名稱含 NA 的直欄。
        "\u8f49\u63db\u5f8c\u6703\u8b8a\u6210\u540d\u7a31\u542b NA \u7684\u76f4\u6b04\u3002"
      )
    },
    if (!is.null(args$values_fill) && is.null(fill)) {
      paste0(
        # 原文：進階設定的「缺的格子填什麼」填的是「 | 」，
        "\u9032\u968e\u8a2d\u5b9a\u7684\u300c\u7f3a\u7684\u683c\u5b50\u586b\u4ec0\u9ebc\u300d\u586b\u7684\u662f\u300c", args$values_fill, "\u300d\uff0c",
        # 原文：但要攤開的值沒有同型別的直欄（數字只填數值直欄、文字只填文字直欄），所以沒有填。
        "\u4f46\u8981\u6524\u958b\u7684\u503c\u6c92\u6709\u540c\u578b\u5225\u7684\u76f4\u6b04\uff08\u6578\u5b57\u53ea\u586b\u6578\u503c\u76f4\u6b04\u3001\u6587\u5b57\u53ea\u586b\u6587\u5b57\u76f4\u6b04\uff09\uff0c\u6240\u4ee5\u6c92\u6709\u586b\u3002"
      )
    },
    if (length(nm$sav) > 0) {
      paste0(
        # 原文：有  |  個新直欄名稱不符合 SPSS 規則，下載 SAV 時會自動改名，例如 
        "\u6709 ", kit_num(length(nm$sav)), " \u500b\u65b0\u76f4\u6b04\u540d\u7a31\u4e0d\u7b26\u5408 SPSS \u898f\u5247\uff0c\u4e0b\u8f09 SAV \u6642\u6703\u81ea\u52d5\u6539\u540d\uff0c\u4f8b\u5982 ",
        # 原文：→ | 、 | 。
        paste(utils::head(paste(names(nm$sav), "\u2192", nm$sav), 3), collapse = "\u3001"), "\u3002"
      )
    }
  )
}

#' 寬轉長（含檢查與白話摘要）
#'
#' 轉換本身和 ⑥ 共用 pivot_longer_run()（同一套檢查與中文錯誤訊息）。
#' @param data 資料框
#' @param args mod_pivot_longer_server() 或 longer_args() 的參數 list
#' @return list(result, summary, note, warnings, labels)；note 在狀態框裡一定看得到
#' @noRd
reshape_longer <- function(data, args) {
  args <- utils::modifyList(PIVOT_LONGER_DEFAULTS, args)
  cols <- pivot_longer_cols(data, args)
  sig <- purrr::map_chr(data[cols], col_bind_signature)
  kinds <- unique(stats::na.omit(sig))
  if (length(kinds) > 1) {
    # 原文：數字 | 文字 | 日期 | 是非
    kind_name <- c(numeric = "\u6578\u5b57", character = "\u6587\u5b57", Date = "\u65e5\u671f", logical = "\u662f\u975e")
    each <- vapply(kinds, function(k) {
      hit <- cols[!is.na(sig) & sig == k]
      # 原文：： | 、 |  等  |  直欄
      paste0(kind_name[[k]], "\uff1a", paste(utils::head(hit, 4), collapse = "\u3001"),
             if (length(hit) > 4) paste0(" \u7b49 ", kit_num(length(hit)), " \u76f4\u6b04"))
    }, character(1))
    kit_abort(
      # 原文：要轉成長格式的直欄型別不同，不能放進同一個直欄：
      "\u8981\u8f49\u6210\u9577\u683c\u5f0f\u7684\u76f4\u6b04\u578b\u5225\u4e0d\u540c\uff0c\u4e0d\u80fd\u653e\u9032\u540c\u4e00\u500b\u76f4\u6b04\uff1a",
      # 原文：； | 。
      paste(each, collapse = "\uff1b"), "\u3002",
      # 原文：請只選同一種型別的直欄（例如題目的分數都是數字）。
      "\u8acb\u53ea\u9078\u540c\u4e00\u7a2e\u578b\u5225\u7684\u76f4\u6b04\uff08\u4f8b\u5982\u984c\u76ee\u7684\u5206\u6578\u90fd\u662f\u6578\u5b57\uff09\u3002"
    )
  }
  labels <- pivot_longer_labels(data, cols)
  result <- pivot_longer_run(data, args)
  tidyr_warn <- attr(result, "kit_warnings")
  attr(result, "kit_warnings") <- NULL
  list(
    result = result,
    summary = c(
      paste0(
        # 原文：轉換前  | ；
        "\u8f49\u63db\u524d ", kit_dims(nrow(data), ncol(data)), "\uff1b",
        # 原文：轉換後  | 。
        "\u8f49\u63db\u5f8c ", kit_dims(nrow(result), ncol(result)), "\u3002"
      ),
      paste0(
        # 原文：轉換  |  直欄
        "\u8f49\u63db ", kit_num(length(cols)), " \u76f4\u6b04",
        if (isTRUE(args$values_drop_na)) {
          # 原文：，並去掉空白的值。
          "\uff0c\u4e26\u53bb\u6389\u7a7a\u767d\u7684\u503c\u3002"
        } else {
          # 原文：；原本每一個橫列變成  |  橫列。
          paste0("\uff1b\u539f\u672c\u6bcf\u4e00\u500b\u6a6b\u5217\u8b8a\u6210 ", kit_num(nrow(result) %/% max(nrow(data), 1L)), " \u6a6b\u5217\u3002")
        }
      ),
      # 原文：要轉的直欄變項標籤不一樣，值直欄不放變項標籤。
      if (labels$zap_var) "\u8981\u8f49\u7684\u76f4\u6b04\u8b8a\u9805\u6a19\u7c64\u4e0d\u4e00\u6a23\uff0c\u503c\u76f4\u6b04\u4e0d\u653e\u8b8a\u9805\u6a19\u7c64\u3002"
    ),
    # 狀態框裡一定看得到的一句（不收進「還有 n 點」）
    # 原文：如果手上是好幾個波次的檔案，要變成每人每波一個橫列，請用「直向波次疊加」。
    note = "\u5982\u679c\u624b\u4e0a\u662f\u597d\u5e7e\u500b\u6ce2\u6b21\u7684\u6a94\u6848\uff0c\u8981\u8b8a\u6210\u6bcf\u4eba\u6bcf\u6ce2\u4e00\u500b\u6a6b\u5217\uff0c\u8acb\u7528\u300c\u76f4\u5411\u6ce2\u6b21\u758a\u52a0\u300d\u3002",
    warnings = c(
      labels$warning,
      reshape_kept_wave_note(setdiff(names(data), cols)),
      if (length(tidyr_warn) > 0) {
        # 原文：R（tidyr）的提醒： | ；
        paste0("R\uff08tidyr\uff09\u7684\u63d0\u9192\uff1a", paste(utils::head(tidyr_warn, 3), collapse = "\uff1b"))
      }
    ),
    labels = labels[c("conflict", "zap_var", "cols")]
  )
}


#' 寬轉長後，留下來的直欄裡還有各波一個直欄的（sex_w1、sex_w2…）：提醒一句
#'
#' 同一個開頭、結尾是 _w1、_t2、.wave3 這類、至少兩個波次的直欄才算。
#' @param kept 留下來（不轉）的直欄名稱
#' @return 一句提醒；沒有時 NULL
#' @noRd
reshape_kept_wave_note <- function(kept) {
  pattern <- "^(.+)[_.]((w|t|wave|time)[0-9]{1,3})$"
  hit <- kept[grepl(pattern, kept, ignore.case = TRUE)]
  if (length(hit) < 2) return(NULL)
  stems <- sub(pattern, "\\1", hit, ignore.case = TRUE)
  n_waves <- tapply(hit, stems, length)
  wide <- hit[stems %in% names(n_waves)[n_waves >= 2]]
  if (length(wide) == 0) return(NULL)
  paste0(
    # 原文：留下來的直欄裡有  |  直欄還是各波一個直欄（ | 、 | …），轉換後每一個橫列都帶著它們。
    "\u7559\u4e0b\u4f86\u7684\u76f4\u6b04\u88e1\u6709 ", kit_num(length(wide)), " \u76f4\u6b04\u9084\u662f\u5404\u6ce2\u4e00\u500b\u76f4\u6b04\uff08", paste(utils::head(wide, 4), collapse = "\u3001"),
    if (length(wide) > 4) "\u2026", "\uff09\uff0c\u8f49\u63db\u5f8c\u6bcf\u4e00\u500b\u6a6b\u5217\u90fd\u5e36\u8457\u5b83\u5011\u3002",
    # 原文：要每人每波一個橫列，請把它們也一起轉，或改用「直向波次疊加」。
    "\u8981\u6bcf\u4eba\u6bcf\u6ce2\u4e00\u500b\u6a6b\u5217\uff0c\u8acb\u628a\u5b83\u5011\u4e5f\u4e00\u8d77\u8f49\uff0c\u6216\u6539\u7528\u300c\u76f4\u5411\u6ce2\u6b21\u758a\u52a0\u300d\u3002"
  )
}


# ── kitsUI 分數表預設 ────────────────────────────────────────────────────────

#' 是否像 kitsUI 的分數表（一列 = 一次施測 × 一個領域）
#' @noRd
is_kitsui_score_table <- function(cols) {
  all(KITSUI_SCORE_REQUIRED %in% cols)
}

#' kitsUI 分數表的 pivot_wider 預設（只用來填控制項，不自動執行）
#'
#' values_from 多放 scale：d_score 空白時分得出「沒有這個領域的列」
#' 和「有列但還沒放上 D 量尺」（例如 scale = "motor M36"）。
#'
#' @return wider_args()；不像 kitsUI 分數表時回傳 NULL
#' @noRd
kitsui_score_preset <- function(cols) {
  if (!is_kitsui_score_table(cols)) return(NULL)
  wider_args(
    id_cols = intersect(KITSUI_SCORE_ID_COLS, cols),
    names_from = "domain",
    values_from = intersect(c("d_score", "d_score_se", "scale"), cols),
    names_glue = "{.value}_{domain}",
    names_vary = "slowest"
  )
}


# ── 轉換前：看起來是長格式還是寬格式 ─────────────────────────────────────────

# 長格式裡常見、同一個 ID 內會變的欄（可能就是 names_from）
RESHAPE_NAMES_FROM_HINTS <- c(
  "item_id", "item", "name", "domain", "wave", "wave_m", "time", "visit",
  "visit_id", "occasion", "variable", "key", "scale"
)

#' 猜哪一欄是 ID：subj_id、id、child_id → 其他 *_id → 欄名有 id 的欄；item_id 不算
#' @return 欄名；找不到時 NULL
#' @noRd
reshape_guess_id <- function(cols) {
  low <- tolower(cols)
  exact <- match(c("subj_id", "id", "child_id"), low)
  if (any(!is.na(exact))) return(cols[exact[!is.na(exact)][1]])
  other <- cols[grepl("_id$", low) & !low %in% c("item_id", "visit_id")]
  if (length(other) > 0) return(other[1])
  hit <- setdiff(guess_id_cols(cols), cols[low == "item_id"])
  if (length(hit) > 0) hit[1] else NULL
}

#' 轉換前掃一下：資料看起來是長格式還是寬格式（只是提示，不會自動換方向）
#'
#' 同一個 ID 有好幾列 → 長格式；每個 ID 一列、又有成組的欄名（lan01…、score_…）→ 寬格式；
#' 其他 → 看不出來。只用 vctrs 數不重複的值，幾千萬列也很快。
#' @param df 資料框
#' @param id_col NULL（自動猜）或使用者選的 ID 欄
#' @return list(format = "long"/"wide"/"unknown", suggest = "wider"/"longer"/NULL,
#'   id_col, n_rows, n_ids, reps, groups, varying, reason)
#' @noRd
reshape_guess_format <- function(df, id_col = NULL) {
  cols <- names(df)
  if (is.null(id_col) || !id_col %in% cols) id_col <- reshape_guess_id(cols)
  out <- list(
    format = "unknown", suggest = NULL, id_col = id_col, n_rows = nrow(df),
    n_ids = NA_integer_, reps = NA_real_, groups = pivot_name_groups(character(0)),
    varying = character(0), reason = NULL
  )
  if (is.null(id_col)) {
    # 原文：找不到像 ID 的直欄（例如 subj_id、id）
    out$reason <- "\u627e\u4e0d\u5230\u50cf ID \u7684\u76f4\u6b04\uff08\u4f8b\u5982 subj_id\u3001id\uff09"
    return(out)
  }
  ids <- df[[id_col]]
  if (nrow(df) == 0 || all(is.na(ids))) {
    # 原文： 沒有值
    out$reason <- paste0(id_col, " \u6c92\u6709\u503c")
    return(out)
  }
  out$n_ids <- vctrs::vec_unique_count(ids)
  out$reps <- nrow(df) / out$n_ids
  if (out$n_ids < nrow(df)) {
    out$format <- "long"
    out$suggest <- "wider"
    out$varying <- reshape_varying_cols(df, id_col, out$n_ids)
    return(out)
  }
  out$groups <- pivot_name_groups(setdiff(cols, id_col))
  out$groups$item_key <- reshape_groups_item_key(df, out$groups)
  if (nrow(out$groups) > 0) {
    out$format <- "wide"
    out$suggest <- "longer"
  } else {
    # 原文：每個 ID 只有一個橫列，但沒有成組的直欄名稱（例如 lan01、lan02…）
    out$reason <- "\u6bcf\u500b ID \u53ea\u6709\u4e00\u500b\u6a6b\u5217\uff0c\u4f46\u6c92\u6709\u6210\u7d44\u7684\u76f4\u6b04\u540d\u7a31\uff08\u4f8b\u5982 lan01\u3001lan02\u2026\uff09"
  }
  out
}

#' 每一組直欄像不像題目：像的話是「型別｜數值標籤」的字串，不像是 NA
#'
#' 像題目：每一直欄都是數字（不是日期、時間）、數值標籤都一樣，而且開頭不像 ID 或人的特徵
#' （sex、age、date、time、bday…）。寬轉長只先選像題目的組，免得把性別、年齡和分數放進同一個值直欄。
#' @param groups pivot_name_groups() 的結果
#' @noRd
reshape_groups_item_key <- function(df, groups) {
  if (nrow(groups) == 0) return(character(0))
  stem <- sub("[_. ]+$", "", tolower(groups$prefix))
  person <- grepl("^(id|subj|sex|gender|age|bday|birth|birthday|dob|date|time|ts|cohort|group|school|class|grade)([_.]|$)",
                  stem, perl = TRUE) |
    # 原文：性別|年齡|月齡|日期|時間|生日|出生|編號
    grepl("\u6027\u5225|\u5e74\u9f61|\u6708\u9f61|\u65e5\u671f|\u6642\u9593|\u751f\u65e5|\u51fa\u751f|\u7de8\u865f", stem, perl = TRUE)
  purrr::map2_chr(groups$cols, person, function(cols, is_person) {
    if (is_person || length(guess_id_cols(cols)) > 0) return(NA_character_)
    x <- df[intersect(cols, names(df))]
    if (length(x) == 0) return(NA_character_)
    num <- vapply(x, function(v) is.numeric(v) && !inherits(v, c("Date", "POSIXt", "difftime")), logical(1))
    if (!all(num)) return(NA_character_)
    labs <- lapply(x, function(v) attr(v, "labels", exact = TRUE))
    if (!all(vapply(labs, identical, logical(1), labs[[1]]))) return(NA_character_)
    paste0("numeric|", paste(deparse(unclass(labs[[1]])), collapse = ""))
  })
}

#' 寬轉長時先幫忙選好的直欄（看起來是寬格式時）
#'
#' 只選像題目的組（reshape_groups_item_key()）。有分波次的組（emo1_w1…）：全部分波次的組一起選
#' （成長模型通常要每一波的變項都轉）；沒有分波次的組：選直欄最多的那一組（一樣多時不猜）。
#' 一起選的組型別、數值標籤要和第一組一樣（才放得進同一個值直欄）。沒有像題目的組時不先選。
#' @param g reshape_guess_format() 的結果（可以是 NULL）
#' @return 直欄名稱；猜不到時 character(0)
#' @noRd
reshape_longer_preselect <- function(g) {
  pick <- reshape_longer_preselect_groups(g)
  if (length(pick) == 0) return(character(0))
  unique(unlist(g$groups$cols[pick]))
}

#' 寬轉長先選好的是哪幾組（g$groups 的列號）；猜不到時 integer(0)
#' @noRd
reshape_longer_preselect_groups <- function(g) {
  if (is.null(g) || !identical(g$suggest, "longer") || nrow(g$groups) == 0) return(integer(0))
  gr <- g$groups
  key <- gr$item_key %||% rep("", nrow(gr))
  item <- which(!is.na(key))
  if (length(item) == 0) return(integer(0))
  wave <- reshape_groups_wave_like(gr)
  pick <- if (any(wave[item])) item[wave[item]] else {
    if (length(item) == 1 || gr$n[item[1]] > gr$n[item[2]]) item[1] else integer(0)
  }
  pick[key[pick] == key[pick[1]]]
}

#' 分波次、但不像題目而沒有先選的組（說明用）
#' @noRd
reshape_longer_skipped_groups <- function(g) {
  if (is.null(g) || !identical(g$suggest, "longer") || nrow(g$groups) == 0) return(integer(0))
  setdiff(which(reshape_groups_wave_like(g$groups)), reshape_longer_preselect_groups(g))
}

#' 先選好了哪些直欄的一句說明（給畫面用）；沒有先選時 NULL
#' @param g reshape_guess_format() 的結果
#' @noRd
reshape_longer_preselect_note <- function(g) {
  pick <- reshape_longer_preselect_groups(g)
  if (length(pick) == 0) return(NULL)
  cols <- reshape_longer_preselect(g)
  # 開頭是波次的組（w1a2、w2b16_1…）：和猜測那一句一樣說「開頭是波次」，不說「w 開頭」
  split <- reshape_groups_wave_prefixed(g$groups)
  by_wave <- split$drop | split$one
  # 原文： 開頭  |  直欄
  shown <- paste0(g$groups$prefix[pick], " \u958b\u982d ", kit_num(g$groups$n[pick]), " \u76f4\u6b04")
  # 原文：開頭是波次的  |  直欄
  shown[by_wave[pick]] <- paste0("\u958b\u982d\u662f\u6ce2\u6b21\u7684 ", kit_num(split$lead_n[pick][by_wave[pick]]), " \u76f4\u6b04")
  skipped <- reshape_longer_skipped_groups(g)
  skip_wave <- skipped[by_wave[skipped]]
  skipped <- skipped[!by_wave[skipped]]
  paste0(
    # 原文：寬轉長已先選好要轉的直欄：
    "\u5bec\u8f49\u9577\u5df2\u5148\u9078\u597d\u8981\u8f49\u7684\u76f4\u6b04\uff1a",
    # 原文：、
    paste(shown, collapse = "\u3001"),
    # 原文：（共  |  直欄）
    if (length(pick) > 1) paste0("\uff08\u5171 ", kit_num(length(cols)), " \u76f4\u6b04\uff09"),
    # 原文：。
    "\u3002",
    if (length(skipped) > 0) paste0(
      # 原文：、 |  開頭的沒有先選（像性別、年齡、日期，或型別、數值標籤和題目不同）。
      paste(g$groups$prefix[skipped], collapse = "\u3001"), " \u958b\u982d\u7684\u6c92\u6709\u5148\u9078\uff08\u50cf\u6027\u5225\u3001\u5e74\u9f61\u3001\u65e5\u671f\uff0c\u6216\u578b\u5225\u3001\u6578\u503c\u6a19\u7c64\u548c\u984c\u76ee\u4e0d\u540c\uff09\u3002"
    ),
    # 原文：開頭是波次的直欄沒有先選。
    if (length(skip_wave) > 0) "\u958b\u982d\u662f\u6ce2\u6b21\u7684\u76f4\u6b04\u6c92\u6709\u5148\u9078\u3002",
    # 原文：不對的話在下面改。
    "\u4e0d\u5c0d\u7684\u8a71\u5728\u4e0b\u9762\u6539\u3002"
  )
}

# 同一個 ID 內會變的欄（只看常見的欄名，最多 3 欄）
reshape_varying_cols <- function(df, id_col, n_ids) {
  low <- tolower(names(df))
  cand <- names(df)[low %in% RESHAPE_NAMES_FROM_HINTS & names(df) != id_col]
  cand <- cand[order(match(tolower(cand), RESHAPE_NAMES_FROM_HINTS))]
  varies <- purrr::map_lgl(utils::head(cand, 6), function(col) {
    vctrs::vec_unique_count(df[c(id_col, col)]) > n_ids
  })
  utils::head(utils::head(cand, 6)[varies], 3)
}

#' 猜測結果的白話說明
#' @noRd
reshape_guess_text <- function(g) {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  if (identical(g$format, "long")) {
    reps <- format(round(g$reps, 1), nsmall = 0, trim = TRUE)
    return(paste0(
      # 原文：目前看起來是長格式：同一個  |  有好幾橫列（ |  橫列、
      "\u76ee\u524d\u770b\u8d77\u4f86\u662f\u9577\u683c\u5f0f\uff1a\u540c\u4e00\u500b ", g$id_col, " \u6709\u597d\u5e7e\u6a6b\u5217\uff08", big(g$n_rows), " \u6a6b\u5217\u3001",
      # 原文： 個  | ，平均每個  |  橫列）
      big(g$n_ids), " \u500b ", g$id_col, "\uff0c\u5e73\u5747\u6bcf\u500b ", reps, " \u6a6b\u5217\uff09",
      if (length(g$varying) > 0) {
        paste0(
          # 原文：；同一個  |  內會變的直欄： | 、
          "\uff1b\u540c\u4e00\u500b ", g$id_col, " \u5167\u6703\u8b8a\u7684\u76f4\u6b04\uff1a", paste(g$varying, collapse = "\u3001"),
          # 原文：（可能就是「哪一個直欄的值變成新的直欄名稱」）
          "\uff08\u53ef\u80fd\u5c31\u662f\u300c\u54ea\u4e00\u500b\u76f4\u6b04\u7684\u503c\u8b8a\u6210\u65b0\u7684\u76f4\u6b04\u540d\u7a31\u300d\uff09"
        )
      },
      # 原文：。通常要選「長轉寬」。
      "\u3002\u901a\u5e38\u8981\u9078\u300c\u9577\u8f49\u5bec\u300d\u3002"
    ))
  }
  if (identical(g$format, "wide")) {
    # 開頭是各波記號、後面是不同題目的一組（w1a2_t1、w2b16_1_t2…）不是同一組：不算進「幾組」，另外說
    split <- reshape_groups_wave_prefixed(g$groups)
    gr <- g$groups[!split$drop & !split$one, ]
    groups_txt <- if (nrow(gr) > 0) {
      # 原文： 開頭  |  直欄
      shown <- paste0(utils::head(gr$prefix, 3), " \u958b\u982d ", big(utils::head(gr$n, 3)), " \u76f4\u6b04")
      # 欄名結尾像波次（w1、t2、wave3…）才說「分波次」；emo1…emo8 這種是題號，只說「同一開頭」
      wave <- reshape_groups_wave_like(gr)
      # 原文：組分波次的直欄 | 組同一開頭的直欄
      kind <- if (all(wave)) "\u7d44\u5206\u6ce2\u6b21\u7684\u76f4\u6b04" else "\u7d44\u540c\u4e00\u958b\u982d\u7684\u76f4\u6b04"
      # 原文：；其中  |  組像分波次
      part <- if (any(wave) && !all(wave)) paste0("\uff1b\u5176\u4e2d ", sum(wave), " \u7d44\u50cf\u5206\u6ce2\u6b21")
      paste0(
        # 原文：有  | （
        "\u6709 ", nrow(gr), " ", kind, "\uff08", paste(shown, collapse = "\u3001"),
        # 原文：… | ）
        if (nrow(gr) > 3) "\u2026", part, "\uff09"
      )
    }
    lead_txt <- if (any(split$drop)) paste0(
      # 原文：；另有  | 有
      if (nrow(gr) > 0) "\uff1b\u53e6\u6709 " else "\u6709 ",
      # 原文： 直欄的開頭是波次（
      big(split$n), " \u76f4\u6b04\u7684\u958b\u982d\u662f\u6ce2\u6b21\uff08",
      # 原文：… | 、
      paste0(utils::head(split$leads, 3), "\u2026", collapse = "\u3001"),
      # 原文：、… | ）
      if (length(split$leads) > 3) "\u3001\u2026", "\uff09"
    )
    # 單一波的原檔（w1a2、w1b14_1…，開頭都是 w1）：說開頭是同一個波次；只有這種直欄時不說「要選寬轉長」
    one_txt <- if (any(split$one)) paste0(
      # 原文：；另有 | 有 
      if (nrow(gr) > 0 || any(split$drop)) "\uff1b\u53e6\u6709 " else "\u6709 ",
      # 原文： 直欄的開頭是同一個波次（
      big(split$one_n), " \u76f4\u6b04\u7684\u958b\u982d\u662f\u540c\u4e00\u500b\u6ce2\u6b21\uff08",
      # 原文：… | 、
      paste0(utils::head(split$one_leads, 3), "\u2026", collapse = "\u3001"),
      # 原文：、… | ）
      if (length(split$one_leads) > 3) "\u3001\u2026", "\uff09"
    )
    only_one <- any(split$one) && nrow(gr) == 0 && !any(split$drop)
    return(paste0(
      # 原文：目前看起來是寬格式：每個  |  一個橫列（ |  個），
      "\u76ee\u524d\u770b\u8d77\u4f86\u662f\u5bec\u683c\u5f0f\uff1a\u6bcf\u500b ", g$id_col, " \u4e00\u500b\u6a6b\u5217\uff08", big(g$n_ids), " \u500b\uff09\uff0c",
      groups_txt, lead_txt, one_txt,
      if (only_one) {
        # 原文：。一個檔案只有一波時，通常不用做長/寬轉換。
        "\u3002\u4e00\u500b\u6a94\u6848\u53ea\u6709\u4e00\u6ce2\u6642\uff0c\u901a\u5e38\u4e0d\u7528\u505a\u9577/\u5bec\u8f49\u63db\u3002"
      } else {
        # 原文：。通常要選「寬轉長」。
        "\u3002\u901a\u5e38\u8981\u9078\u300c\u5bec\u8f49\u9577\u300d\u3002"
      }
    ))
  }
  # 原文：看不出是長格式還是寬格式： | 。可以換一個直欄當 ID 再看看。
  paste0("\u770b\u4e0d\u51fa\u662f\u9577\u683c\u5f0f\u9084\u662f\u5bec\u683c\u5f0f\uff1a", g$reason, "\u3002\u53ef\u4ee5\u63db\u4e00\u500b\u76f4\u6b04\u7576 ID \u518d\u770b\u770b\u3002")
}

#' 開頭是各波記號、後面接不同題目的一組（w1a2_t1、w1b14_1_t1、w2b16_1_t2…）
#'
#' pivot_name_groups() 會把這種直欄算成一組（w 開頭），其實是各波各題，不是同一組題。
#' 算這種：開頭是 w、t、wave、time（可接 _），後面先接 1–3 位數字（波次），
#' 至少有兩個不同的波次，而且去掉波次之後的名稱不只一種。
#' T1_emo、T2_emo（去掉波次後都是 _emo）是同一組，不算。
#' @param groups pivot_name_groups() 的結果
#' @return list(drop = 每一組 TRUE/FALSE, leads = 這些組的波次開頭（例如 c("w1", "w2")），
#'   n = 這些組裡開頭接波次的直欄數）
#' @noRd
reshape_groups_wave_prefixed <- function(groups) {
  leads <- character(0)
  n <- 0L
  # 只有一個波次的（單一波的原檔 w1a2、w1b14_1…）：drop 不變，另外記下來，只給猜測那一句用
  one <- rep(FALSE, nrow(groups))
  one_leads <- character(0)
  one_n <- 0L
  # 每一組裡開頭接波次的直欄數（W_t1 這種同組、不接數字的不算）；不是這種組時 0
  lead_n <- integer(nrow(groups))
  drop <- purrr::map_lgl(seq_len(nrow(groups)), function(i) {
    p <- groups$prefix[i]
    if (!grepl("^(w|t|wave|time)_?$", p, ignore.case = TRUE)) return(FALSE)
    tails <- substring(groups$cols[[i]], nchar(p) + 1)
    # 開頭後面直接接數字的直欄（W_t1 這種不接數字的，另有自己的一組）
    lead <- grepl("^[0-9]{1,3}", tails)
    if (sum(lead) < 2 || sum(!lead) >= sum(lead)) return(FALSE)
    num <- as.integer(sub("^([0-9]{1,3}).*$", "\\1", tails[lead]))
    rest <- sub("^[0-9]{1,3}", "", tails[lead])
    if (length(unique(rest)) < 2) return(FALSE)
    lead_n[i] <<- sum(lead)
    if (length(unique(num)) < 2) {
      one[i] <<- TRUE
      one_leads <<- c(one_leads, paste0(p, unique(num)))
      one_n <<- one_n + sum(lead)
      return(FALSE)
    }
    leads <<- c(leads, paste0(p, sort(unique(num))))
    n <<- n + sum(lead)
    TRUE
  })
  list(drop = drop, leads = unique(leads), n = n, one = one, one_leads = unique(one_leads), one_n = one_n,
       lead_n = lead_n)
}

#' 每一組直欄的欄名看起來是不是分波次（不是題號）
#'
#' 算分波次：欄名有 w1、t2、wave3、time1、m12 這種波次記號（在結尾，或在開頭後面接 _）；
#' 或欄名結尾是「數字_數字」（emo1_1、emo1_2：題號_波次）；
#' 或開頭後面只接 _1、_2…（2 到 6 欄），而且至少兩組的結尾一樣（emo_1…3、anx_1…3：同幾波量了好幾份量表）。
#' emo1…emo8 這種開頭後面直接接數字的，當成題號。
#' @param groups pivot_name_groups() 的結果
#' @return 每一組一個 TRUE/FALSE
#' @noRd
reshape_groups_wave_like <- function(groups) {
  if (nrow(groups) == 0) return(logical(0))
  mark <- "(?i)((^|[_.]|[0-9])(w|t|wave|time|m)[0-9]{1,3}$|^(w|t|wave|time)_?[0-9]{1,3}[_.])"
  tails <- purrr::map2(groups$cols, groups$prefix, function(cols, p) substring(cols, nchar(p) + 1))
  sep_num <- purrr::map2_lgl(tails, groups$prefix, function(t, p) {
    (endsWith(p, "_") && all(grepl("^[0-9]{1,2}$", t)) || all(grepl("^_[0-9]{1,2}$", t))) &&
      length(t) >= 2 && length(t) <= 6
  })
  key <- vapply(tails, function(t) paste(sort(sub("^_", "", t)), collapse = ","), character(1))
  shared <- sep_num & key %in% key[sep_num][duplicated(key[sep_num])]
  purrr::map_lgl(seq_len(nrow(groups)), function(i) {
    cols <- groups$cols[[i]]
    all(grepl(mark, cols, perl = TRUE)) || all(grepl("[0-9][_.][0-9]{1,2}$", cols)) || shared[i]
  })
}
