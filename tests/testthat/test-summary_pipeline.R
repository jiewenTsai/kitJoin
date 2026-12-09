test_that("freq_table_one handles labelled SPSS variables, NA rows, and percentages", {
  sex <- haven::labelled(c(1, 1, 2, 2, 2, NA), labels = c("\u7537" = 1, "\u5973" = 2))
  df <- tibble::tibble(sex = sex)
  tbl <- freq_table_one(df, "sex")
  expect_equal(nrow(tbl), 3L)
  expect_equal(tbl$value, c("1", "2", "(\u907a\u6f0f / NA)"))
  expect_equal(tbl$label, c("\u7537", "\u5973", ""))
  expect_equal(tbl$n, c(2L, 3L, 1L))
  expect_equal(tbl$pct_valid, c(40, 60, NA_real_))
  expect_false(isTRUE(attr(tbl, "truncated")))
})

test_that("freq_table_one truncates high-cardinality variables (> 50 unique values)", {
  df <- tibble::tibble(id = seq_len(120))
  tbl <- freq_table_one(df, "id")
  expect_true(isTRUE(attr(tbl, "truncated")))
  expect_equal(attr(tbl, "n_unique"), 120L)
  expect_equal(nrow(tbl), 21L)
  expect_equal(sum(tbl$n), 120L)
})

test_that("freq_table_two computes count, row, and col crosstabs cleanly", {
  df <- tibble::tibble(
    sex = haven::labelled(c(1, 1, 1, 2, 2, 2), labels = c("M" = 1, "F" = 2)),
    item = c(1, 2, 2, 1, 1, NA)
  )
  t_cnt <- freq_table_two(df, "sex", "item", pct_mode = "count")
  expect_true("\u5408\u8a08" %in% names(t_cnt))
  expect_equal(t_cnt[["\u5408\u8a08"]], c(3L, 3L))

  t_row <- freq_table_two(df, "sex", "item", pct_mode = "row")
  expect_true("\u5217\u5408\u8a08 (n)" %in% names(t_row))
  expect_equal(t_row[["\u5217\u5408\u8a08 (n)"]], c(3L, 3L))

  t_col <- freq_table_two(df, "sex", "item", pct_mode = "col")
  expect_equal(nrow(t_col), 2L)
})

test_that("code_freq generates valid 1-way and 2-way R snippets", {
  c1 <- code_freq("data_t1", "lanC01")
  expect_true(any(grepl("table(", c1$base, fixed = TRUE)))
  expect_true(any(grepl("dplyr::count", c1$tidy, fixed = TRUE)))

  c2 <- code_freq("data_t1", "lanC01", by_var = "sex", pct_mode = "row")
  expect_true(any(grepl("prop.table", c2$base, fixed = TRUE)))
})

test_that("mod_summary_server works end-to-end inside kit_server after uploading a file", {
  dir <- withr::local_tempdir()
  w1 <- file.path(dir, "w1.csv")
  readr::write_csv(data.frame(id = 1:5, score = c(1, 2, 2, 3, 9999)), w1)
  up <- data.frame(name = "w1.csv", size = file.size(w1), type = "", datapath = w1, stringsAsFactors = FALSE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up)
    session$setInputs(tabs = "summary")
    session$setInputs(`summary-mode` = "freq", `summary-freq_var` = "score", `summary-freq_by` = "", `summary-run` = 1)
    expect_equal(summary_tab$state(), "success")
    expect_match(output[["summary-res_table"]], "9999")
  })
})
