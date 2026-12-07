# 大學生對抗測試第四輪 A：上傳順序和檔名的波次對不上、篩選的狀態框跟著勾選、
# 套用到所有檔案時說誰的設定被取代、各波各自篩選的提醒、數值標籤、分組直欄不再摘要、
# 遺漏值的「常用代碼」、停下來以後下載區的說明

r4a_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：sex 有數值標籤；age_m 每波大 12 個月（t1 有人 36 個月以下，t2、t3 沒有）
r4a_write_waves <- function(dir, prefix = "emo_w") {
  ids <- sprintf("K%03d", 1:8)
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = ids,
      sex = haven::labelled(rep(1:2, 4), c("男" = 1, "女" = 2)),
      age_m = 30 + 0:7 + (w - 1) * 12,
      emo1 = c(1, 2, 3, 4, 5, 1, 2, 3)
    )
    path <- file.path(dir, sprintf("%s%d.sav", prefix, w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

test_that("檔名的波次編號：w1、t3、wave2、_2、第2波；年份和沒有編號的不算", {
  expect_equal(
    wave_number_from_name(c("emo_w1.sav", "kid_T3.csv", "wave2.xlsx", "data_2.csv",
                            "第2波.sav", "survey2023.csv", "parent.sav", "emo.csv.gz")),
    c(1L, 3L, 2L, 2L, 2L, NA, NA, NA)
  )
  expect_length(wave_order_problems(c("a.csv", "b.csv"), c("t1", "t2")), 0)
  expect_length(wave_order_problems(c("w1.csv", "w2.csv"), c("t1", "t2")), 0)
  expect_match(wave_order_problems(c("w2.csv", "w1.csv"), c("t2", "t1")), "順序不一樣")
  expect_match(wave_order_problems(c("w1.csv", "w2.csv"), c("t2", "t1")), "w1.csv 的波次名稱是 t2", all = FALSE)
})

test_that("1. 依序加入 w3、w2、w1：名稱照檔名，黃色提醒，按「照檔名排順序」排好", {
  dir <- withr::local_tempdir()
  paths <- r4a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4a_up_df(rev(paths)))
    expect_equal(files$names(), c("emo_w3.sav", "emo_w2.sav", "emo_w1.sav"))
    # 名稱照檔名的編號，不照上傳順序
    expect_equal(files$labels(), c("t3", "t2", "t1"))
    html <- output[["upload-status"]]$html
    expect_match(html, "alert-warning")
    expect_match(html, "順序不一樣")
    expect_match(html, "upload-sort_by_name")
    expect_equal(files$state(), "warning")
    session$setInputs(`upload-sort_by_name` = 1)
    expect_equal(files$names(), c("emo_w1.sav", "emo_w2.sav", "emo_w3.sav"))
    expect_equal(files$labels(), c("t1", "t2", "t3"))
    html <- output[["upload-status"]]$html
    expect_no_match(html, "順序不一樣")
    expect_no_match(html, "sort_by_name")
    expect_equal(files$state(), "success")
  })
})

test_that("1. 名稱和檔名對不上（w1 打成 t9）也提醒；自己打的名稱按鈕不改，也不出按鈕", {
  dir <- withr::local_tempdir()
  paths <- r4a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4a_up_df(paths))
    expect_equal(files$labels(), c("t1", "t2", "t3"))
    expect_no_match(output[["upload-status"]]$html, "照檔名排順序")
    keys <- files$keys()
    do.call(session$setInputs, stats::setNames(list("t9"), paste0("upload-label_", keys[1])))
    html <- output[["upload-status"]]$html
    expect_match(html, "emo_w1.sav 的波次名稱是 t9")
    expect_match(html, "是特意的就不用改", fixed = TRUE)
    expect_no_match(html, "upload-sort_by_name")
    session$setInputs(`upload-sort_by_name` = 1)
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(files$labels(), c("t9", "t2", "t3"))
  })
})

test_that("1. 檔名沒有編號時照舊：照上傳順序 t1、t2，不提醒", {
  dir <- withr::local_tempdir()
  paths <- r4a_write_waves(dir, prefix = "emo_")
  new <- file.path(dir, c("first.sav", "second.sav"))
  file.copy(paths[1:2], new)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4a_up_df(rev(new)))
    expect_equal(files$labels(), c("t1", "t2"))
    expect_no_match(output[["upload-status"]]$html, "照檔名排順序")
    expect_equal(files$state(), "success")
  })
})

test_that("2、3、4. 篩選：勾選跟著狀態框；說誰的設定被取代；各波各自檢查", {
  dir <- withr::local_tempdir()
  paths <- r4a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4a_up_df(paths))
    keys <- files$keys()
    # t2 先有自己的設定
    session$setInputs(`filter-file` = keys[2])
    do.call(session$setInputs, stats::setNames(list("id"), paste0("filter-sort_cols_", keys[2])))
    # t1：age_m 大於 36
    session$setInputs(`filter-file` = keys[1])
    session$setInputs(`filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "age_m", `filter-c1_op` = "gt", `filter-c1_num` = 36)
    expect_match(output[["filter-apply_all_ui"]]$html, "原來的設定會被取代")
    session$setInputs(`filter-apply_all` = 1)
    msg <- output[["filter-apply_all_ui"]]$html
    expect_match(msg, "t2（emo_w2.sav）原來的設定已被取代")
    expect_no_match(msg, "t3（emo_w3.sav）原來的設定")
    expect_match(msg, "每個檔案各自檢查")
    session$setInputs(`filter-run` = 1)
    html <- output[["filter-status"]]$html
    # t1 排除了 2 人，t2、t3 一個都沒排除
    expect_match(html, "t2（emo_w2.sav）、t3（emo_w3.sav）：條件沒有排除任何橫列")
    expect_match(html, "後面的分頁會使用篩選後的資料")
    # 取消勾選：狀態框最後一句跟著改，和下一步說的一樣
    session$setInputs(`filter-use_downstream` = FALSE)
    html <- output[["filter-status"]]$html
    expect_match(html, "後面的分頁仍使用篩選前的資料")
    expect_no_match(html, "後面的分頁會使用篩選後的資料")
    expect_match(output[["filter-next_step"]]$html, "仍用篩選前的資料")
    session$setInputs(`filter-use_downstream` = TRUE)
    expect_match(output[["filter-status"]]$html, "後面的分頁會使用篩選後的資料")
  })
})

test_that("5、9. 停下來以後：下載區說停下來了；套用後狀態框說要再按執行篩選", {
  dir <- withr::local_tempdir()
  paths <- r4a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4a_up_df(paths))
    keys <- files$keys()
    session$setInputs(`filter-file` = keys[1])
    expect_match(output[["filter-downloads"]]$html, "先按上方「執行篩選」")
    session$setInputs(`filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "sex", `filter-c1_op` = "eq")
    session$setInputs(`filter-run` = 1)
    expect_match(output[["filter-status"]]$html, "停下來")
    dl <- output[["filter-downloads"]]$html
    expect_match(dl, "上次執行停下來了")
    expect_no_match(dl, "先按上方")
    # 補上數字再套用：狀態框不留白
    session$setInputs(`filter-c1_num` = 1)
    session$setInputs(`filter-apply_all` = 1)
    html <- output[["filter-status"]]$html
    expect_match(html, "設定改了，請再按「執行篩選」")
    expect_match(output[["filter-downloads"]]$html, "先按上方")
  })
})

test_that("6. 條件「等於」：數字框旁邊列出數值標籤（1 男、2 女）", {
  dir <- withr::local_tempdir()
  paths <- r4a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4a_up_df(paths[1]))
    session$setInputs(`filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "sex", `filter-c1_op` = "eq")
    html <- output[["filter-c1_value_ui"]]$html
    expect_match(html, "filter-c1_num")
    expect_match(html, "1 男、2 女")
    # 沒有數值標籤的直欄：只有數字框
    session$setInputs(`filter-c1_col` = "age_m", `filter-c1_op` = "gt")
    expect_no_match(output[["filter-c1_value_ui"]]$html, "男")
  })
  expect_null(filter_value_labels_text(1:3))
})

test_that("7. 分組直欄又選成變項：說分組直欄不會再摘要", {
  dir <- withr::local_tempdir()
  paths <- r4a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4a_up_df(paths[1]))
    session$setInputs(`filter-sum_groups` = "sex", `filter-sum_vars` = c("sex", "emo1"),
                      `filter-sum_stats` = "mean")
    session$setInputs(`filter-sum_run` = 1)
    expect_match(output[["filter-sum_result"]]$html, "sex：分組直欄不會再摘要")
    session$setInputs(`filter-sum_vars` = "emo1")
    session$setInputs(`filter-sum_run` = 2)
    expect_no_match(output[["filter-sum_result"]]$html, "分組直欄不會再摘要")
  })
})

test_that("8. 遺漏值處理的預設代碼叫「常用代碼」，不寫 KIT 資料庫", {
  html <- as.character(mod_missing_ui("missing"))
  expect_match(html, "常用代碼（7777、8888、9995、9996、9999")
  expect_no_match(html, "KIT 資料庫")
})
