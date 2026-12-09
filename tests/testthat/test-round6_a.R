# 大學生對抗測試第六輪 A：重複加入同一個檔案、遺漏值一格都沒換時列出檔案裡的代碼、
# 來源說明與下載提醒用檔案裡的代碼、上傳橫列數不是人數、篩選摘要寫出是哪個檔案、
# 沒有檔案時按「照檔名排順序」、串接方式的例子說「排在第一個的檔案」

r6a_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：emo1 有 8888（不適用）、9999（未填答）兩個數值標籤
r6a_write_waves <- function(dir, prefix = "emo_w") {
  ids <- sprintf("K%03d", 1:8)
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = ids,
      sex = haven::labelled(rep(1:2, 4), c("男" = 1, "女" = 2)),
      age_m = 30 + 0:7 + (w - 1) * 12,
      emo1 = haven::labelled(c(1, 2, 3, 8888, 5, 9999, 2, 3),
                             c("從不" = 1, "總是" = 5, "不適用" = 8888, "未填答" = 9999))
    )
    path <- file.path(dir, sprintf("%s%d.sav", prefix, w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

test_that("1. 同一個檔案加兩次：問要不要移除一個，不放「照檔名排順序」", {
  dir <- withr::local_tempdir()
  paths <- r6a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6a_up_df(paths[1]))
    session$setInputs(`upload-files` = r6a_up_df(paths[1]))
    html <- output[["upload-status"]]$html
    expect_match(html, "這兩個檔案一樣（第 1 個 emo_w1.sav 和第 2 個 emo_w1.sav：內容完全相同），要移除一個嗎？")
    expect_no_match(html, "sort_by_name")
    expect_no_match(html, "波次名稱可能填錯了")
    expect_equal(files$state(), "warning")
    # 移除一個以後提醒就不見了
    do.call(session$setInputs, stats::setNames(list(1), paste0("upload-remove_", files$keys()[2])))
    expect_no_match(output[["upload-status"]]$html, "這兩個檔案一樣")
  })
  # 檔名不同、內容完全相同
  copy <- file.path(dir, "copy.sav")
  file.copy(paths[1], copy)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6a_up_df(c(paths[1], copy)))
    expect_match(output[["upload-status"]]$html, "emo_w1.sav 和第 2 個 copy.sav：內容完全相同")
  })
  # 不同的檔案不提醒
  expect_length(duplicate_file_problems(list(
    list(name = "a.sav", data = data.frame(x = 1)), list(name = "b.sav", data = data.frame(x = 2))
  )), 0)
})

test_that("2. 遺漏值代碼填錯、一格都沒換：列出檔案裡的代碼", {
  dir <- withr::local_tempdir()
  paths <- r6a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6a_up_df(paths))
    session$setInputs(`missing-codes` = "999", `missing-run` = 1)
    html <- output[["missing-status"]]$html
    expect_match(html, "共替換 0 格為 NA")
    expect_match(html, "你的檔案裡出現的代碼：8888 不適用、9999 未填答，請把要換成 NA 的代碼填進上面的清單")
  })
})

test_that("3、4. 來源說明與下載提醒用檔案裡的代碼；下載提醒不再用雙重否定", {
  dir <- withr::local_tempdir()
  paths <- r6a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6a_up_df(paths))
    note <- output[["join-source_note"]]$html
    expect_match(note, "（例如 8888 不適用、9999 未填答）")
    expect_no_match(note, "7777")
    session$setInputs(`stack-run` = 1)
    dl <- output[["stack-downloads"]]$html
    expect_match(dl, "CSV 裡會是 8888、9999 這些數字（還沒換成空白）")
    expect_match(dl, "像遺漏值代碼（8888 不適用、9999 未填答）")
    expect_no_match(dl, "不會是空白")
  })
  # 沒有登記（模組單獨測試）時用一般的說法
  expect_equal(kit_found_codes(session = NULL), "")
  expect_equal(na_codes_found_text(list(data.frame(x = c(1, 9999))), labels = FALSE), "9999")
})

test_that("5. 上傳的橫列數說明是各檔相加，不是人數", {
  dir <- withr::local_tempdir()
  paths <- r6a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6a_up_df(paths))
    expect_match(output[["upload-status"]]$html, "共 24 橫列（各檔相加，不是人數）")
  })
})

test_that("6. 篩選摘要寫出是哪個檔案", {
  dir <- withr::local_tempdir()
  paths <- r6a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6a_up_df(paths))
    html <- output[["filter-sum_source"]]$html
    expect_match(html, "摘要用的是：t1（emo_w1.sav） 篩選前的資料")
  })
})

test_that("7. 沒有檔案時按「照檔名排順序」不出錯；只有排好的檔案時順序不變", {
  dir <- withr::local_tempdir()
  paths <- r6a_write_waves(dir)
  shiny::testServer(kit_server, {
    expect_no_error(session$setInputs(`upload-sort_by_name` = 1))
    expect_length(files$keys(), 0)
    session$setInputs(`upload-files` = r6a_up_df(paths))
    session$setInputs(`upload-sort_by_name` = 2)
    expect_equal(files$names(), basename(paths))
  })
})

test_that("8. 串接方式的例子說「排在第一個的檔案」，不說「第 1 波」", {
  html <- as.character(join_method_example())
  expect_match(html, "排在第一個的檔案 t1 有 1、2 號")
  expect_match(html, "全樣本（預設）")
  expect_match(html, "排在第一個的檔案有的人")
  expect_no_match(html, "第 1 波")
})
