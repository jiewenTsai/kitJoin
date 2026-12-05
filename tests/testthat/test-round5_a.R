# 大學生對抗測試第五輪 A：下載區的 CSV 說明不再互相矛盾、遺漏值頁列出檔案裡的代碼、
# 只調整順序時的說法、篩選的合計與各檔結果的順序、多檔設定摘要、檔案稱呼一致、
# 上傳順序提醒更醒目、中文波次名稱、沒有檔案時下載區的說法

r5a_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：emo1 有 8888（不適用）、9999（未填答）兩個數值標籤；age_m 每波大 12 個月
r5a_write_waves <- function(dir, prefix = "emo_w") {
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

test_that("1. 沒處理遺漏值時，下載區的 CSV 說明不再說「遺漏值為空白儲存格」", {
  dir <- withr::local_tempdir()
  paths <- r5a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5a_up_df(paths))
    session$setInputs(`missing-use_downstream` = TRUE)
    session$setInputs(`stack-run` = 1)
    dl <- output[["stack-downloads"]]$html
    expect_match(dl, "還沒換成空白")
    expect_match(dl, "代碼會照原樣留在格子裡")
    expect_no_match(dl, "CSV 的遺漏值為空白儲存格")
    # 處理過以後：照舊說遺漏值是空白
    session$setInputs(`missing-codes` = "8888, 9999", `missing-run` = 1)
    session$setInputs(`stack-run` = 2)
    dl <- output[["stack-downloads"]]$html
    expect_no_match(dl, "還沒換成空白")
    expect_match(dl, "CSV 的遺漏值為空白儲存格")
  })
})

test_that("2. 遺漏值頁列出檔案裡真的出現的代碼與標籤", {
  dir <- withr::local_tempdir()
  paths <- r5a_write_waves(dir)
  shiny::testServer(kit_server, {
    expect_null(output[["missing-codes_found"]]$html)
    session$setInputs(`upload-files` = r5a_up_df(paths))
    html <- output[["missing-codes_found"]]$html
    expect_match(html, "你的檔案裡出現的代碼：8888 不適用、9999 未填答")
    expect_no_match(html, "7777")
  })
  # 沒有代碼的檔案：說沒有找到
  csv <- file.path(withr::local_tempdir(), "w1.csv")
  utils::write.csv(data.frame(id = 1:3, score = 1:3), csv, row.names = FALSE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5a_up_df(csv))
    expect_match(output[["missing-codes_found"]]$html, "沒有找到常用的遺漏值代碼")
  })
})

test_that("3、7. 只調整順序：說「順序改了，轉換結果不變」；結果表用「t1（檔名）」", {
  dir <- withr::local_tempdir()
  paths <- r5a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5a_up_df(rev(paths)))
    session$setInputs(`missing-codes` = "8888, 9999", `missing-run` = 1)
    tbl <- output[["missing-summary"]]
    expect_match(tbl, "t3（emo_w3.sav）")
    expect_no_match(tbl, ">emo_w3.sav<")
    session$setInputs(`upload-sort_by_name` = 1)
    expect_equal(files$names(), c("emo_w1.sav", "emo_w2.sav", "emo_w3.sav"))
    html <- output[["missing-status"]]$html
    expect_match(html, "順序改了，轉換結果不變")
    expect_no_match(html, "已移除")
    tbl <- output[["missing-summary"]]
    expect_true(regexpr("t1（emo_w1.sav）", tbl) < regexpr("t3（emo_w3.sav）", tbl))
    # 移除檔案：照舊說保留其他檔案的結果
    keys <- files$keys()
    do.call(session$setInputs, stats::setNames(list(1), paste0("upload-remove_", keys[3])))
    expect_match(output[["missing-status"]]$html, "其他 2 個檔案的轉換結果保留")
  })
})

test_that("4、5、6. 篩選：合計寫「N 個檔案合計」；各檔結果在提醒前面；設定摘要寫出條件", {
  dir <- withr::local_tempdir()
  paths <- r5a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5a_up_df(paths))
    keys <- files$keys()
    session$setInputs(`filter-file` = keys[1])
    session$setInputs(`filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "age_m", `filter-c1_op` = "gt", `filter-c1_num` = 36)
    # 一個檔案：寫出條件
    expect_match(output[["filter-settings_line"]]$html, "age_m 大於 36")
    session$setInputs(`filter-apply_all` = 1)
    line <- output[["filter-settings_line"]]$html
    expect_match(line, "age_m 大於 36（三檔相同）")
    session$setInputs(`filter-run` = 1)
    html <- output[["filter-status"]]$html
    expect_match(html, "t1、t2、t3 有設定，合計保留 17 橫列")
    expect_no_match(html, "共保留")
    # 各檔結果（t1：8 橫列 → 保留 1 橫列）在「沒有排除任何橫列」的提醒前面
    first <- regexpr("t1（emo_w1.sav）：8 橫列", html)
    warn <- regexpr("條件沒有排除任何橫列", html)
    expect_true(first > 0 && warn > 0 && first < warn)
    # 提醒沒有被收進「還有 N 點」
    expect_no_match(html, "還有 \\d+ 點")
  })
  # 各檔設定不同：每個檔案各寫各的
  specs <- list(
    a = list(conds = list(list(col = "age_m", op = "gt", value = 36)), combine = "and",
             keep_cols = NULL, sort_cols = character(0)),
    b = list(conds = list(), combine = "and", keep_cols = c("id", "sex"), sort_cols = character(0))
  )
  txt <- filter_specs_summary(specs, list(c("id", "sex", "age_m"), c("id", "sex", "age_m")),
                              c("t1（a.sav）", "t2（b.sav）"))
  expect_equal(txt, "t1（a.sav）：age_m 大於 36；t2（b.sav）：保留 2／3 直欄")
})

test_that("8. 上傳順序對不上：第一行先用粗體說「順序可能錯了」", {
  dir <- withr::local_tempdir()
  paths <- r5a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5a_up_df(rev(paths)))
    html <- output[["upload-status"]]$html
    expect_match(html, "<strong class=\"kit-order-alert\">順序可能錯了")
    expect_match(html, "upload-sort_by_name")
    expect_equal(files$state(), "warning")
    session$setInputs(`upload-sort_by_name` = 1)
    expect_no_match(output[["upload-status"]]$html, "順序可能錯了")
  })
})

test_that("9. 波次名稱寫中文（第三波）也和檔名對照", {
  expect_equal(wave_number_from_label(c("t2", "第三波", "第 2 波", "第十二次", "前測", "", "w1")),
               c(2L, 3L, 2L, 12L, NA, NA, NA))
  expect_match(wave_order_problems(c("emo_w1.sav", "emo_w2.sav"), c("第三波", "第二波")),
               "emo_w1.sav 的波次名稱是 第三波，但檔名是第 1 波")
  expect_length(wave_order_problems(c("emo_w1.sav", "emo_w2.sav"), c("第一波", "第二波")), 0)
  dir <- withr::local_tempdir()
  paths <- r5a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5a_up_df(paths))
    keys <- files$keys()
    do.call(session$setInputs, stats::setNames(list("第三波"), paste0("upload-label_", keys[1])))
    html <- output[["upload-status"]]$html
    expect_match(html, "emo_w1.sav 的波次名稱是 第三波")
    expect_match(html, "波次名稱可能填錯了")
  })
})

test_that("10. 沒有檔案就按執行：下載區說「還沒有檔案」，不說停下來了", {
  shiny::testServer(kit_server, {
    session$setInputs(`filter-run` = 1)
    dl <- output[["filter-downloads"]]$html
    expect_match(dl, "還沒有檔案")
    expect_no_match(dl, "停下來了")
    session$setInputs(`join-run` = 1)
    expect_match(output[["join-downloads"]]$html, "還沒有檔案")
  })
})
