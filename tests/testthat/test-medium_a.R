# 大學生測試（三波 SAV，8888 不適用、9999 未填答只寫在數值標籤）：上傳、遺漏值處理、篩選與摘要

ma_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

ma_write_waves <- function(dir) {
  labs <- c("從不" = 1, "很少" = 2, "有時" = 3, "常常" = 4, "總是" = 5, "不適用" = 8888, "未填答" = 9999)
  ids <- sprintf("K%03d", 1:12)
  keep <- list(1:12, 1:10, c(1:8, 11))
  vapply(1:3, function(w) {
    k <- keep[[w]]
    df <- tibble::tibble(
      id = ids[k],
      sex = haven::labelled(rep(1:2, 6)[k], c("男" = 1, "女" = 2)),
      age_m = c(120, 130, 125, 140, 135, 128, 122, 131, 126, 138, 129, 133)[k],
      emo1 = haven::labelled(c(1, 2, 3, 9999, 5, 8888, 1, 2, 3, 4, 5, 1)[seq_along(k)], labs)
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

test_that("1. 篩選與摘要有下一步：到橫向資料串接，沒篩選時說這一步是選用的", {
  dir <- withr::local_tempdir()
  paths <- ma_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = ma_up_df(paths))
    html <- output[["filter-next_step"]]$html
    expect_match(html, "並排：橫向資料串接")
    expect_match(html, "選用")
  })
  expect_match(as.character(mod_filter_ui("f")), "f-next_step")
})

test_that("2. 上傳頁：遺漏值處理做完就不再建議先去；只列兩項，其他收在「其他用途」", {
  dir <- withr::local_tempdir()
  paths <- ma_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = ma_up_df(paths))
    html <- output[["upload-next_step"]]$html
    expect_match(html, "建議先到")
    expect_match(html, "下一步：遺漏值處理")
    expect_match(html, "<details")
    expect_match(html, "其他用途")
    # 收起來之前只有三項：遺漏值處理，加上並排、疊起來兩條路（第三輪）
    shown <- sub("<details.*", "", html)
    expect_equal(lengths(regmatches(shown, gregexpr("<li>", shown))), 3L)
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    html <- output[["upload-next_step"]]$html
    expect_no_match(html, "建議先到")
    expect_match(html, "處理好")
    expect_match(html, "並排：橫向資料串接")
  })
})

test_that("3. 摘要：統計量全部沒勾時只算 n；選到文字直欄時略過並說明", {
  df <- tibble::tibble(id = c("a", "b", "c"), sex = c(1, 2, 1), score = c(1, 2, 3))
  only_n <- summary_table(df, "sex", "score", character(0))
  expect_named(only_n, c("sex", "variable", "n"))
  expect_equal(only_n$n, c(2L, 1L))
  mixed <- summary_table(df, character(0), c("id", "score"), "mean")
  expect_equal(mixed$variable, "score")
  expect_equal(attr(mixed, "skipped"), "id")
  expect_error(summary_table(df, character(0), "id", "mean"), "不是數字")

  dir <- withr::local_tempdir()
  paths <- ma_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = ma_up_df(paths))
    session$setInputs(`filter-sum_vars` = c("id", "age_m"), `filter-sum_stats` = character(0))
    session$setInputs(`filter-sum_run` = 1)
    html <- output[["filter-sum_result"]]$html
    expect_no_match(html, "kit_v1")
    expect_match(html, "不是數字，沒有算：id")
    csv <- readr::read_csv(kit_test_download_file(session, "filter-sum_csv"), show_col_types = FALSE)
    expect_named(csv, c("variable", "n"))
    expect_equal(csv$n, 12)
  })
})

test_that("4. 篩選的【停下來】在設定改了以後就清掉", {
  dfs <- list(tibble::tibble(id = 1:4, age_m = c(120, 130, 140, 150)))
  files <- list(
    keys = shiny::reactive("f1"), names = shiny::reactive("w1.csv"),
    labels = shiny::reactive("t1"), data = shiny::reactive(dfs),
    encodings = shiny::reactive("UTF-8")
  )
  working <- list(data = files$data, source = shiny::reactive("raw"),
                  code_cells = shiny::reactive(0L))
  shiny::testServer(mod_filter_server, args = list(files = files, working = working), {
    session$setInputs(add_cond = 1)
    session$setInputs(c1_col = "age_m", c1_op = "gt")
    session$setInputs(run = 1)
    expect_match(output$status$html, "還沒填數字")
    session$setInputs(c1_num = 125)
    expect_no_match(output$status$html %||% "", "還沒填數字")
    session$setInputs(run = 2)
    expect_match(output$status$html, "共保留 3 橫列")
  })
})

test_that("5. 沒勾「後面的分頁使用處理後的資料」：每一處的說法都跟著勾選", {
  expect_match(as.character(mod_missing_ui("m")), "篩選與摘要、串接")
  dir <- withr::local_tempdir()
  paths <- ma_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = ma_up_df(paths))
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-use_downstream` = FALSE)
    session$setInputs(`missing-run` = 1)
    expect_match(output[["missing-status"]]$html, "已處理，但沒有勾選")
    nxt <- output[["missing-next_step"]]$html
    expect_match(nxt, "已處理，但沒有勾選")
    expect_no_match(nxt, "會用這一頁的結果")
    note <- output[["filter-source_note"]]$html
    expect_match(note, "已處理，但沒有勾選")
    expect_no_match(note, "請先")
    sum_note <- output[["filter-sum_source"]]$html
    expect_match(sum_note, "已處理，但沒有勾選")
    expect_no_match(sum_note, "還沒處理")
    # 勾回來（不重新執行）：② 的狀態框也改口
    session$setInputs(`missing-use_downstream` = TRUE)
    st <- output[["missing-status"]]$html
    expect_match(st, "後面的分頁會使用處理後的資料")
    expect_no_match(st, "原始資料")
    expect_match(output[["missing-next_step"]]$html, "會用這一頁的結果")
    expect_match(output[["filter-source_note"]]$html, "處理後的資料")
  })
})

test_that("6. 個別直欄的代碼少了冒號：格式不對，不會當成「不處理」", {
  p <- parse_na_codes_by_col("emo1 9999\nage: 999", c("emo1", "age"))
  expect_equal(p$invalid, "emo1 9999")
  expect_named(p$map, "age")
  dir <- withr::local_tempdir()
  paths <- ma_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = ma_up_df(paths))
    session$setInputs(`missing-na_mode` = "codes", `missing-codes_by_col` = "emo1 9999")
    html <- output[["missing-by_col_parsed"]]$html
    expect_match(html, "格式不對")
    expect_match(html, "中間要有冒號")
    expect_no_match(html, "不處理")
    session$setInputs(`missing-run` = 1)
    expect_match(output[["missing-status"]]$html, "格式不對")
  })
})

test_that("7. 只填 9999：8888 不適用還留著時是黃色提醒，說還有幾格", {
  dir <- withr::local_tempdir()
  paths <- ma_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = ma_up_df(paths))
    session$setInputs(`missing-na_mode` = "codes", `missing-codes` = "9999",
                      `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    html <- output[["missing-status"]]$html
    expect_match(html, "alert-warning")
    expect_match(html, "還有 3 格看起來是遺漏值代碼")
    expect_match(html, "8888 不適用")
    # 代碼都填了：綠色完成
    session$setInputs(`missing-codes` = "8888, 9999")
    session$setInputs(`missing-run` = 2)
    html <- output[["missing-status"]]$html
    expect_match(html, "alert-success")
    expect_no_match(html, "還有")
  })
})

test_that("8. 提醒裡列出資料裡真的有的代碼（8888 不適用、9999 未填答）", {
  dir <- withr::local_tempdir()
  paths <- ma_write_waves(dir)
  dfs <- purrr::map(paths, haven::read_sav)
  expect_equal(na_codes_found_text(dfs), "8888 不適用、9999 未填答")
  expect_equal(na_codes_found_text(list(data.frame(id = 9999, x = 1))), "")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = ma_up_df(paths))
    expect_match(output[["upload-next_step"]]$html, "8888 不適用、9999 未填答")
    expect_match(output[["filter-sum_source"]]$html, "8888 不適用、9999 未填答")
  })
})
