# 第十輪 A：下載區的改名提醒是一個字串；followup_1、followup_2 不看結尾數字；
# 依數值標籤換掉 1–9 的代碼時列出直欄；日期「包含文字」0 列時說日期格式；
# 依數值標籤不算沒有標籤的值；「例如 9999」改用資料裡的代碼；SPSS 自訂遺漏值讀進來時已變成空白

r10a_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r10a_text <- function(x) {
  if (is.list(x)) x <- x$html
  gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x)))
}

r10a_write_sav <- function(dir, name, seed = 1) {
  set.seed(seed)
  path <- file.path(dir, name)
  haven::write_sav(data.frame(id = 1:5, score = sample(1:5)), path)
  path
}

test_that("1. SAV、DTA 改名不一樣時，提醒是一個字串（兩句接起來）", {
  cols <- c("id", "1. 我覺得很難過", "2. 我覺得很生氣", "my.var")
  sav <- sav_renamed_cols(cols)
  dta <- dta_renamed_cols(cols)
  expect_false(identical(sav, dta))
  note <- kit_export_rename_note(sav, dta)
  expect_length(note, 1)
  expect_match(note, "匯出 SAV 時", fixed = TRUE)
  expect_match(note, "匯出 DTA 時", fixed = TRUE)
  # 放進 tags$small 不會出錯
  expect_no_error(htmltools::renderTags(shiny::tags$small(note)))
})

test_that("1. Google 表單式欄名：遺漏值、篩選、疊加頁的下載區都畫得出來", {
  dir <- withr::local_tempdir()
  p1 <- file.path(dir, "gform_w1.csv")
  p2 <- file.path(dir, "gform_w2.csv")
  writeLines(c("id,1. 我覺得很難過,2. 我覺得很生氣,my.var", "1,3,2,1", "2,4,9999,2", "3,1,1,1"), p1)
  writeLines(c("id,1. 我覺得很難過,2. 我覺得很生氣,my.var", "1,2,2,1", "2,3,3,2", "4,1,1,1"), p2)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(c(p1, p2)))
    # 遺漏值
    session$setInputs(tabs = "missing", `missing-na_mode` = "codes", `missing-codes` = "9999",
                      `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    session$setInputs(`missing-view_file` = "1")
    txt <- r10a_text(output[["missing-downloads"]])
    expect_match(txt, "下載 CSV", fixed = TRUE)
    expect_match(txt, "匯出 SAV 時", fixed = TRUE)
    expect_match(txt, "匯出 DTA 時", fixed = TRUE)
    # 篩選
    session$setInputs(tabs = "filter", `filter-file` = "f1", `filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "id", `filter-c1_op` = "ge", `filter-c1_num` = 1)
    session$setInputs(`filter-run` = 1)
    txt <- r10a_text(output[["filter-downloads"]])
    expect_match(txt, "下載 CSV", fixed = TRUE)
    expect_match(txt, "匯出 DTA 時", fixed = TRUE)
    # 疊加（B 的分頁，用同一個 kit_download_server()）
    session$setInputs(tabs = "stack", `stack-run` = 1)
    txt <- r10a_text(output[["stack-downloads"]])
    expect_match(txt, "下載 CSV", fixed = TRUE)
    expect_match(txt, "匯出 DTA 時", fixed = TRUE)
  })
})

test_that("2. emo_followup_1、emo_followup_2 都是第 3 波；有前後測的字時不看結尾數字", {
  expect_equal(
    wave_number_from_name(c("emo_pre.sav", "emo_post.sav", "emo_followup_1.sav", "emo_followup_2.sav",
                            "情緒追蹤_2.sav", "emo_post_w3.sav", "pre_t2.csv", "data_2.csv")),
    c(1L, 2L, 3L, 3L, 3L, 3L, 2L, 2L)
  )
  # 編號一樣不算順序錯；名稱 t3、t4 也不算填錯
  expect_length(wave_order_problems(
    c("emo_pre.sav", "emo_post.sav", "emo_followup_1.sav", "emo_followup_2.sav"),
    c("t1", "t2", "t3", "t4")
  ), 0)
})

test_that("2. 照正確順序加入 pre、post、followup_1、followup_2：不提醒；照字母順序加入可以排回來", {
  dir <- withr::local_tempdir()
  names <- c("emo_pre.sav", "emo_post.sav", "emo_followup_1.sav", "emo_followup_2.sav")
  paths <- vapply(seq_along(names), function(i) r10a_write_sav(dir, names[i], i), character(1))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(paths))
    expect_equal(files$names(), names)
    expect_equal(files$labels(), c("t1", "t2", "t3", "t4"))
    txt <- r10a_text(output[["upload-status"]])
    expect_false(grepl("順序可能錯了", txt))
    expect_false(grepl("名稱可能填錯了", txt))
    # 已經排好：按了順序不變
    session$setInputs(`upload-sort_by_name` = 1)
    expect_equal(files$names(), names)
  })
  # 字母順序：followup_1、followup_2、post、pre
  abc <- sort(names)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(file.path(dir, abc)))
    expect_match(r10a_text(output[["upload-status"]]), "順序可能錯了")
    session$setInputs(`upload-sort_by_name` = 1)
    # 編號一樣的兩個檔照加入的順序
    expect_equal(files$names(), names)
    txt <- r10a_text(output[["upload-status"]])
    expect_false(grepl("順序可能錯了", txt))
    expect_false(grepl("名稱可能填錯了", txt))
  })
})

r10a_write_skip_sav <- function(dir) {
  set.seed(3)
  n <- 30
  # 7「沒有上網過_跳答」是真的答案加跳答指示；97、98 是遺漏值代碼
  web <- c("每天" = 1, "每週" = 2, "很少" = 3, "沒有上網過_跳答" = 7, "跳答" = 97, "遺漏值" = 98)
  mood <- c("從不" = 1, "很少" = 2, "常常" = 3, "總是" = 4, "跳答" = 97, "遺漏值" = 98)
  df <- tibble::tibble(
    id = 1:n,
    w4a49 = haven::labelled(sample(c(1, 2, 3, 7, 97, 98), n, TRUE), web),
    w4mood = haven::labelled(sample(c(1:4, 97, 98), n, TRUE), mood),
    # 金額題：沒有數值標籤，9999 可能是真的金額
    w4money = c(rep(9999, 5), sample(100:5000, n - 5))
  )
  path <- file.path(dir, "w4_skip.sav")
  haven::write_sav(df, path)
  path
}

test_that("3. 依數值標籤換掉 1–9 的代碼時，狀態框第一行列出直欄和代碼", {
  dir <- withr::local_tempdir()
  p <- r10a_write_skip_sav(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r10a_text(output[["missing-status"]])
    expect_match(txt, "這些直欄有 1–9 之間的代碼被換成空白", fixed = TRUE)
    expect_match(txt, "w4a49（7）", fixed = TRUE)
    expect_false(grepl("w4mood（", txt, fixed = TRUE))
    expect_match(txt, "不要處理的直欄", fixed = TRUE)
    # 預設照樣換掉（不改哪些代碼要換）
    expect_false(any(working$data()[[1]]$w4a49 %in% c(7, 97, 98)))
    # 5. 依數值標籤：沒有標籤的 9999（金額題）不算「看起來是遺漏值代碼」
    expect_false(grepl("看起來是遺漏值代碼", txt))
    # 加到「不要處理的直欄」後不再列出
    session$setInputs(`missing-exclude_cols` = c("id", "w4a49"))
    session$setInputs(`missing-run` = 2)
    expect_false(grepl("1–9 之間", r10a_text(output[["missing-status"]])))
  })
})

test_that("3. 列太多直欄時只列前 30 個，加「等 N 個直欄」（第十一輪：原本是 5 個）", {
  small <- stats::setNames(as.character(rep(1:7, 5)), paste0("q", 1:35))
  txt <- na_small_codes_text(small)
  expect_length(txt, 1)
  expect_match(txt, "q30（2）等 35 個直欄", fixed = TRUE)
  expect_false(grepl("q31", txt))
  expect_null(na_small_codes_text(character(0)))
})

test_that("3. emo 這種一般資料（8888、9999 在標籤裡）不會出現 1–9 的提醒", {
  dir <- withr::local_tempdir()
  labs <- c("從不" = 1, "很少" = 2, "有時" = 3, "常常" = 4, "總是" = 5, "不適用" = 8888, "未填答" = 9999)
  p <- file.path(dir, "emo_w1.sav")
  haven::write_sav(tibble::tibble(id = 1:6, emo1 = haven::labelled(c(1, 2, 3, 9999, 5, 8888), labs)), p)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r10a_text(output[["missing-status"]])
    expect_match(txt, "共替換 2 格", fixed = TRUE)
    expect_false(grepl("1–9", txt, fixed = TRUE))
    expect_false(grepl("讀進來時已變成空白", txt, fixed = TRUE))
  })
})

test_that("4. 日期欄「包含文字」篩到 0 列：說日期格式，不說數字", {
  dir <- withr::local_tempdir()
  p <- file.path(dir, "dates.sav")
  haven::write_sav(data.frame(id = 1:5, bday = as.Date("2017-04-11") + 0:4), p)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(p))
    session$setInputs(tabs = "filter", `filter-file` = "f1", `filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "bday", `filter-c1_op` = "contains")
    session$setInputs(`filter-c1_text` = "2017/4")
    session$setInputs(`filter-run` = 1)
    txt <- r10a_text(output[["filter-status"]])
    expect_match(txt, "日期是不是照 2017-04-15 的格式", fixed = TRUE)
    expect_false(grepl("數字是不是填錯", txt))
  })
})

test_that("5. 依數值標籤：還剩的代碼只算有數值標籤的值", {
  x_lab <- haven::labelled(c(1, 2, 9999, 9999), c("從不" = 1, "總是" = 5, "查無資料" = 9999))
  money <- c(9999, 100, 9999, 200)
  df <- tibble::tibble(id = 1:4, q = x_lab, money = money)
  expect_equal(na_left_over(list(df))$n, 4L)
  left <- na_left_over(list(df), labelled_only = TRUE)
  expect_equal(left$n, 2L)
})

test_that("6. 「例如 9999」：資料裡有代碼時用資料的代碼，沒有時用 9999", {
  # 標籤標成遺漏值的 97、98
  x <- haven::labelled(c(1, 2, 97, 98, 98, 3), c("是" = 1, "否" = 2, "其他" = 3, "跳答" = 97, "遺漏值" = 98))
  df <- tibble::tibble(id = 1:6, q = x)
  expect_equal(kit_example_missing_codes(df), c("97", "98"))
  # 沒有標籤的 99（1–5 分以外）也算；0–100 分裡的 98 不算
  df2 <- tibble::tibble(id = 1:6, a = c(1, 2, 3, 99, 99, 5), score = c(10, 98, 100, 50, 60, 70))
  expect_equal(kit_example_missing_codes(df2), "99")
  # 好幾個檔
  expect_equal(kit_example_missing_codes(list(df, df2), n = 3), c("97", "98", "99"))
  # 沒有候選
  expect_equal(kit_example_missing_codes(tibble::tibble(id = 1:3, a = 1:3)), "9999")
  expect_equal(kit_example_missing_codes(tibble::tibble(id = 1:3, a = 1:3), fallback = character(0)), character(0))
  # 選項的例子跟著資料
  expect_match(names(na_mode_choices(c("97", "98")))[1], "例如 97、98", fixed = TRUE)
  expect_match(names(na_mode_choices())[1], "例如 9999", fixed = TRUE)
})

test_that("6. 遺漏值頁：代碼清空時的錯誤訊息用資料裡的代碼", {
  dir <- withr::local_tempdir()
  p <- r10a_write_skip_sav(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "codes", `missing-codes` = "")
    session$setInputs(`missing-run` = 1)
    expect_match(r10a_text(output[["missing-status"]]), "例如 97、98", fixed = TRUE)
  })
})

r10a_write_user_na_sav <- function(dir) {
  x <- haven::labelled_spss(c(1, 2, 99, 3, 99), c("是" = 1, "否" = 2, "拒答" = 99), na_values = 99)
  y <- haven::labelled_spss(c(1, 2, 2, 1, 1), c("是" = 1, "否" = 2, "拒答" = 99), na_values = 99)
  path <- file.path(dir, "w5_um.sav")
  haven::write_sav(tibble::tibble(id = 1:5, q1 = x, q2 = y), path)
  path
}

test_that("7. SPSS 自訂遺漏值：讀進來時已變成空白，上傳頁和遺漏值頁都說", {
  dir <- withr::local_tempdir()
  p <- r10a_write_user_na_sav(dir)
  plain <- r10a_write_sav(dir, "plain.sav")
  r <- read_data_file(p, "w5_um.sav")
  expect_equal(r$user_na_cols, 1L)
  # 和直接用 user_na = FALSE 讀的一樣
  expect_identical(r$data$q1, sav_attach_measures(haven::read_sav(p, user_na = FALSE), p)$q1)
  expect_true(is.na(r$data$q1[3]))
  expect_equal(read_data_file(p, "w5_um.sav", user_na = TRUE)$user_na_cols, 0L)
  expect_equal(read_data_file(plain, "plain.sav")$user_na_cols, 0L)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(c(p, plain)))
    txt <- r10a_text(output[["upload-file_list"]])
    expect_match(txt, "1 個直欄的 SPSS 自訂遺漏值，讀進來時已變成空白。", fixed = TRUE)
    expect_equal(length(gregexpr("讀進來時已變成空白", txt)[[1]]), 1L)
    session$setInputs(tabs = "missing", `missing-na_mode` = "codes", `missing-codes` = "9999",
                      `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r10a_text(output[["missing-status"]])
    expect_match(txt, "w5_um.sav） 有 1 個直欄的 SPSS 自訂遺漏值，讀進來時已變成空白", fixed = TRUE)
    expect_false(grepl("plain.sav） 有", txt, fixed = TRUE))
  })
})

test_that("3、7. TDCYP：1–9 的代碼列出直欄；w5 的自訂遺漏值有說；emo 不會", {
  paths <- kg_tdcyp(c("w4_jsq.sav", "w5_jsq.sav"))
  skip_if_not(all(file.exists(paths)), "TDCYP data not available")
  r5 <- read_data_file(paths[2], "w5_jsq.sav")
  expect_gt(r5$user_na_cols, 0)
  expect_equal(read_data_file(paths[1], "w4_jsq.sav")$user_na_cols, 0L)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r10a_up_df(paths))
    expect_match(r10a_text(output[["upload-file_list"]]), "個直欄的 SPSS 自訂遺漏值，讀進來時已變成空白", fixed = TRUE)
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r10a_text(output[["missing-status"]])
    expect_match(txt, "這些直欄有 1–9 之間的代碼被換成空白", fixed = TRUE)
    expect_match(txt, "w4a49（7）", fixed = TRUE)
    expect_match(txt, "w5_jsq.sav） 有", fixed = TRUE)
    # 依數值標籤：沒有標籤的金額不算
    expect_false(grepl("看起來是遺漏值代碼", txt))
    expect_false(identical(kit_example_missing_codes(files$data()), "9999"))
  })
})
