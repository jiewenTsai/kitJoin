# Frequency distribution (1-way table & 2-way crosstab) for mod_summary

#' Format a vector's SPSS value labels map (character value -> label)
#' @noRd
freq_label_map <- function(x) {
  if (!haven::is.labelled(x)) return(character(0))
  labs <- attr(x, "labels", exact = TRUE)
  if (is.null(labs) || length(labs) == 0L) return(character(0))
  stats::setNames(names(labs), as.character(unname(labs)))
}

#' 1-way frequency distribution table (like table(..., useNA = "ifany"))
#' @noRd
freq_table_one <- function(df, var, max_levels = 50L, top_n = 20L) {
  if (!(var %in% names(df))) {
    kit_abort(paste0("\u627e\u4e0d\u5230\u76f4\u6b04\uff1a", var))
  }
  x <- df[[var]]
  n_total <- length(x)
  lab_map <- freq_label_map(x)

  is_na <- is.na(x)
  n_na <- sum(is_na)
  x_valid <- x[!is_na]
  n_valid <- length(x_valid)

  if (n_valid == 0L) {
    out <- tibble::tibble(
      value = "(\u907a\u6f0f / NA)",
      label = "",
      n = as.integer(n_na),
      pct_all = if (n_total > 0L) round(100 * n_na / n_total, 1) else 0,
      pct_valid = NA_real_
    )
    attr(out, "truncated") <- FALSE
    attr(out, "n_unique") <- 0L
    attr(out, "n_total") <- as.integer(n_total)
    attr(out, "n_valid") <- 0L
    return(out)
  }

  xv_chr <- as.character(haven::zap_labels(x_valid))
  tb <- table(xv_chr, useNA = "no")
  n_unique <- length(tb)
  truncated <- n_unique > max_levels

  if (truncated) {
    tb <- sort(tb, decreasing = TRUE)
    top_tb <- utils::head(tb, top_n)
    rest_cnt <- sum(tb) - sum(top_tb)
    rest_k <- n_unique - length(top_tb)
    vals <- c(names(top_tb), sprintf("(\u5176\u9918 %d \u7a2e\u6578\u503c)", rest_k))
    cnts <- c(as.integer(top_tb), as.integer(rest_cnt))
  } else {
    # Sort numerically when all observed values parse as finite numbers
    num_try <- suppressWarnings(as.numeric(names(tb)))
    if (all(is.finite(num_try))) {
      ord <- order(num_try)
      tb <- tb[ord]
    }
    vals <- names(tb)
    cnts <- as.integer(tb)
  }

  lbls <- vapply(vals, function(v) {
    if (v %in% names(lab_map)) lab_map[[v]] else ""
  }, character(1L), USE.NAMES = FALSE)

  pct_all <- round(100 * cnts / n_total, 1)
  pct_valid <- round(100 * cnts / n_valid, 1)

  if (n_na > 0L) {
    vals <- c(vals, "(\u907a\u6f0f / NA)")
    lbls <- c(lbls, "")
    cnts <- c(cnts, as.integer(n_na))
    pct_all <- c(pct_all, round(100 * n_na / n_total, 1))
    pct_valid <- c(pct_valid, NA_real_)
  }

  out <- tibble::tibble(
    value = vals,
    label = lbls,
    n = cnts,
    pct_all = pct_all,
    pct_valid = pct_valid
  )
  attr(out, "truncated") <- truncated
  attr(out, "n_unique") <- as.integer(n_unique)
  attr(out, "n_total") <- as.integer(n_total)
  attr(out, "n_valid") <- as.integer(n_valid)
  out
}

#' Format vector into labeled character values with optional top-k lumping
#' @noRd
freq_lump_vec <- function(x, max_k) {
  lab_map <- freq_label_map(x)
  raw_chr <- ifelse(is.na(x), "(NA)", as.character(haven::zap_labels(x)))
  fmt_one <- function(v) {
    if (identical(v, "(NA)")) return("(NA)")
    if (v %in% names(lab_map)) paste0(v, " (", lab_map[[v]], ")") else v
  }
  tb <- table(raw_chr, useNA = "no")
  truncated <- FALSE
  if (length(tb) > max_k) {
    truncated <- TRUE
    keep_vals <- names(utils::head(sort(tb, decreasing = TRUE), max_k))
    raw_chr <- ifelse(raw_chr %in% keep_vals, raw_chr, "(\u5176\u4ed6)")
  }
  # Sort levels cleanly
  u <- unique(raw_chr)
  non_spec <- setdiff(u, c("(\u5176\u4ed6)", "(NA)"))
  num_try <- suppressWarnings(as.numeric(non_spec))
  if (length(non_spec) > 0L && all(is.finite(num_try))) {
    non_spec <- non_spec[order(num_try)]
  } else {
    non_spec <- sort(non_spec)
  }
  lvls_raw <- c(non_spec, intersect(c("(\u5176\u4ed6)", "(NA)"), u))
  lvls_disp <- vapply(lvls_raw, fmt_one, character(1L), USE.NAMES = FALSE)
  f <- factor(raw_chr, levels = lvls_raw, labels = lvls_disp)
  list(factor = f, truncated = truncated)
}

#' 2-way crosstab table (like table(x, y, useNA = "ifany"))
#' @noRd
freq_table_two <- function(df, var_row, var_col,
                           pct_mode = c("count", "row", "col"),
                           max_rows = 20L, max_cols = 15L) {
  pct_mode <- match.arg(pct_mode)
  if (!(var_row %in% names(df))) kit_abort(paste0("\u627e\u4e0d\u5230\u76f4\u6b04\uff1a", var_row))
  if (!(var_col %in% names(df))) kit_abort(paste0("\u627e\u4e0d\u5230\u76f4\u6b04\uff1a", var_col))

  r_obj <- freq_lump_vec(df[[var_row]], max_rows)
  c_obj <- freq_lump_vec(df[[var_col]], max_cols)
  mat <- as.matrix(table(r_obj$factor, c_obj$factor, useNA = "no"))

  if (pct_mode == "count") {
    r_tot <- rowSums(mat)
    mat_disp <- cbind(mat, "\u5408\u8a08" = r_tot)
    out <- tibble::as_tibble(as.data.frame.matrix(mat_disp), .name_repair = "minimal")
    out <- dplyr::mutate(out, dplyr::across(dplyr::everything(), as.integer))
  } else if (pct_mode == "row") {
    rs <- rowSums(mat)
    pm <- sweep(mat, 1L, ifelse(rs > 0, rs, 1), "/") * 100
    pm <- round(pm, 1)
    out <- tibble::as_tibble(as.data.frame.matrix(pm), .name_repair = "minimal")
    out[["\u5217\u5408\u8a08 (n)"]] <- as.integer(rs)
  } else {
    cs <- colSums(mat)
    pm <- sweep(mat, 2L, ifelse(cs > 0, cs, 1), "/") * 100
    pm <- round(pm, 1)
    out <- tibble::as_tibble(as.data.frame.matrix(pm), .name_repair = "minimal")
  }

  out <- tibble::add_column(out, !!var_row := rownames(mat), .before = 1L)
  attr(out, "truncated") <- isTRUE(r_obj$truncated) || isTRUE(c_obj$truncated)
  attr(out, "pct_mode") <- pct_mode
  out
}

#' Generate reproducible R snippet for frequency / crosstab
#' @noRd
code_freq <- function(obj, var, by_var = NULL, pct_mode = "count", name = NULL) {
  bt <- function(v) paste0("`", gsub("`", "", v, fixed = TRUE), "`")
  hdr <- if (!is.null(name) && nzchar(name)) {
    paste0("# ", name, " \u2014 \u6b21\u6578\u5206\u914d\uff08table\uff09")
  } else {
    "# \u6b21\u6578\u5206\u914d\uff08table\uff09"
  }
  v1 <- paste0(obj, "[[", deparse(var), "]]")
  if (is.null(by_var) || !nzchar(by_var)) {
    base_lines <- c(
      hdr,
      paste0('tbl <- table(', v1, ', useNA = "ifany")'),
      "cbind(n = tbl, pct = round(100 * prop.table(tbl), 1))"
    )
    tidy_lines <- c(
      hdr,
      paste0(obj, " |>"),
      paste0("  dplyr::count(", bt(var), ") |>"),
      "  dplyr::mutate(pct = round(100 * n / sum(n), 1))"
    )
  } else {
    v2 <- paste0(obj, "[[", deparse(by_var), "]]")
    pct_line <- if (pct_mode == "row") {
      "round(100 * prop.table(tbl, margin = 1), 1)"
    } else if (pct_mode == "col") {
      "round(100 * prop.table(tbl, margin = 2), 1)"
    } else {
      "addmargins(tbl)"
    }
    base_lines <- c(
      hdr,
      paste0('tbl <- table(', v1, ", ", v2, ', useNA = "ifany")'),
      pct_line
    )
    tidy_lines <- c(
      hdr,
      paste0(obj, " |> dplyr::count(", bt(var), ", ", bt(by_var), ")")
    )
  }
  list(base = base_lines, tidy = tidy_lines)
}
