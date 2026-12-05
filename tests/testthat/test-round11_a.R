# 第十一輪 A：遺漏值代碼都設成 SPSS 自訂遺漏值時不說「請把代碼填進清單」；1–9 提醒不列「9 拒答」、
# 建議改用「依代碼清單」只填大的代碼（照做一次）；1–9 提醒列出全部直欄；例子先用 1–9 以外的代碼；
# followup_2、followup_1 照檔名排順序

r11a_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r11a_text <- function(x) {
  if (is.list(x)) x <- x$html
  paste(gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x))), collapse = " ")
}

r11a_emo_labels <- c("從不" = 1, "很少" = 2, "有時" = 3, "常常" = 4, "總是" = 5, "不適用" = 8888, "未填答" = 9999)

# 遺漏值代碼 8888、9999 都設成 SPSS 自訂遺漏值（um_all.sav 的樣子）
r11a_write_um_all <- function(dir) {
  set.seed(11)
  n <- 40
  df <- tibble::tibble(id = 1:n)
  for (v in paste0("emo", 1:4)) {
    df[[v]] <- haven::labelled_spss(sample(c(1:5, 8888, 9999), n, TRUE), r11a_emo_labels, na_values = c(8888, 9999))
  }
  path <- file.path(dir, "um_all.sav")
  haven::write_sav(df, path)
  path
}

test_that("1. 代碼都設成自訂遺漏值：「出現的代碼」只算資料裡真的有的值", {
  dir <- withr::local_tempdir()
  p <- r11a_write_um_all(dir)
  r <- read_data_file(p, "um_all.sav")
  expect_equal(r$user_na_cols, 4L)
  # 標籤有 8888、9999，但值已經是空白：不列
  expect_identical(na_codes_found_text(list(r$data)), "")
  expect_identical(kit_example_missing_codes(r$data), "9999")
  expect_identical(kit_example_missing_codes(r$data, fallback = character(0)), character(0))
  # 一般的資料照樣列出
  plain <- tibble::tibble(id = 1:3, emo1 = haven::labelled(c(1, 8888, 9999), r11a_emo_labels))
  expect_match(na_codes_found_text(list(plain)), "8888 不適用、9999 未填答", fixed = TRUE)
})

test_that("1. 代碼都設成自訂遺漏值：執行前就說已變成空白；執行後不說「請把代碼填進清單」", {
  dir <- withr::local_tempdir()
  p <- r11a_write_um_all(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "codes", `missing-codes` = "8888, 9999",
                      `missing-use_downstream` = TRUE)
    # 執行前：頁面上的說明
    note <- r11a_text(output[["missing-mode_note"]])
    expect_match(note, "um_all.sav） 有 4 個直欄的 SPSS 自訂遺漏值，讀進來時已變成空白。", fixed = TRUE)
    found <- r11a_text(output[["missing-codes_found"]])
    expect_false(grepl("8888", found, fixed = TRUE))
    expect_false(grepl("數值標籤寫著", found, fixed = TRUE))
    # 依代碼清單
    session$setInputs(`missing-run` = 1)
    txt <- r11a_text(output[["missing-status"]])
    expect_equal(working$state(), "success")
    expect_false(grepl("沒有任何格子換成 NA", txt, fixed = TRUE))
    expect_false(grepl("請把要換成 NA 的代碼填進", txt, fixed = TRUE))
    expect_match(txt, "讀進來時已變成空白", fixed = TRUE)
    # 依數值標籤
    session$setInputs(`missing-na_mode` = "labels")
    expect_match(r11a_text(output[["missing-mode_note"]]), "讀進來時已變成空白", fixed = TRUE)
    session$setInputs(`missing-run` = 2)
    txt <- r11a_text(output[["missing-status"]])
    expect_equal(working$state(), "success")
    expect_false(grepl("沒有標籤含上面關鍵字", txt, fixed = TRUE))
    expect_match(txt, "讀進來時已變成空白", fixed = TRUE)
  })
})

test_that("1. 一般資料不出現「讀進來時已變成空白」；沒有自訂遺漏值、代碼不對時照樣提醒", {
  dir <- withr::local_tempdir()
  p <- file.path(dir, "emo_w1.sav")
  haven::write_sav(tibble::tibble(id = 1:6, emo1 = haven::labelled(c(1, 2, 3, 9999, 5, 8888), r11a_emo_labels)), p)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "codes", `missing-codes` = "7777",
                      `missing-use_downstream` = TRUE)
    expect_false(grepl("讀進來時已變成空白", r11a_text(output[["missing-mode_note"]]), fixed = TRUE))
    expect_match(r11a_text(output[["missing-codes_found"]]), "8888 不適用、9999 未填答", fixed = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r11a_text(output[["missing-status"]])
    expect_equal(working$state(), "warning")
    expect_match(txt, "沒有任何格子換成 NA", fixed = TRUE)
    expect_match(txt, "8888 不適用、9999 未填答", fixed = TRUE)
  })
})

test_that("2. 1–9 提醒只列「真的答案＋跳答說明」的代碼，不列「9 拒答」", {
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  net <- haven::labelled(c(1, 7, 9999), c("每天" = 1, "更少" = 6, "沒有上網過_跳答" = 7, "未填答" = 9999))
  sat <- haven::labelled(c(1, 5, 9), c("非常不滿意" = 1, "非常滿意" = 5, "拒答" = 9))
  stu <- haven::labelled(c(1, 6, 99), c("貼補家用" = 1, "增加社會經驗" = 5, "不適用_目前身份非學生" = 6, "遺漏值" = 99))
  tdcyp <- haven::labelled(c(1, 7, 99), c("家裡" = 1, "其他_請說明" = 6, "沒有上網過_請跳答B1題" = 7, "遺漏值" = 99))
  fill <- haven::labelled(c(1, 9), c("是" = 1, "否" = 2, "未填答" = 9))
  expect_equal(unname(na_small_answer_codes(net, kw)), 7)
  expect_length(na_small_answer_codes(sat, kw), 0)
  expect_equal(unname(na_small_answer_codes(stu, kw)), 6)
  expect_equal(unname(na_small_answer_codes(tdcyp, kw)), 7)
  expect_length(na_small_answer_codes(fill, kw), 0)
})

test_that("3. 1–9 提醒列出全部直欄；超過 30 個才寫「等 N 個直欄」", {
  small <- stats::setNames(as.character(1:7), paste0("q", 1:7))
  txt <- na_small_codes_text(small)
  expect_length(txt, 1)
  expect_match(txt, "q7（7）", fixed = TRUE)
  expect_false(grepl("等 7 個直欄", txt, fixed = TRUE))
  many <- stats::setNames(rep("7", 35), paste0("q", 1:35))
  txt <- na_small_codes_text(many, big = c("98", "99"))
  expect_match(txt, "q30（7）等 35 個直欄", fixed = TRUE)
  expect_false(grepl("q31（", txt, fixed = TRUE))
  # 第十三輪：不再建議「改用依代碼清單、只填這些代碼」；big 是加到「不要處理的直欄」後也會留著的代碼
  expect_match(txt, "（98、99 也會留著）", fixed = TRUE)
  expect_false(grepl("只填", txt, fixed = TRUE))
})

# net_use：7 沒有上網過_跳答 是答案；net_hr：8 沒有上網過_跳答；sat：9 拒答 是遺漏值；emo1：8888、9999
r11a_write_net <- function(dir, sat = TRUE) {
  set.seed(5)
  n <- 60
  df <- tibble::tibble(
    id = sprintf("S%03d", 1:n),
    net_use = haven::labelled(
      sample(c(1:7, 9999), n, TRUE),
      c("每天" = 1, "每週數次" = 2, "每週一次" = 3, "每月數次" = 4, "每月一次" = 5, "更少" = 6,
        "沒有上網過_跳答" = 7, "未填答" = 9999)
    ),
    net_hr = haven::labelled(sample(c(0:5, 8), n, TRUE), c("沒有上網過_跳答" = 8)),
    emo1 = haven::labelled(sample(c(1:5, 8888, 9999), n, TRUE), r11a_emo_labels)
  )
  if (sat) {
    df$sat <- haven::labelled(sample(c(1:5, 9), n, TRUE),
                              c("非常不滿意" = 1, "不滿意" = 2, "普通" = 3, "滿意" = 4, "非常滿意" = 5, "拒答" = 9))
  }
  path <- file.path(dir, if (sat) "net.sav" else "net2.sav")
  haven::write_sav(df, path)
  path
}

test_that("2. 1–9 提醒：不列 sat（9 拒答）；照建議加到「不要處理的直欄」，1–9 的答案留著（第十三輪改）", {
  dir <- withr::local_tempdir()
  p <- r11a_write_net(dir, sat = FALSE)
  p_sat <- r11a_write_net(dir, sat = TRUE)
  # sat 的 9 拒答照樣換掉，但不列在 1–9 提醒裡
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(p_sat))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r11a_text(output[["missing-status"]])
    expect_match(txt, "net_use（7）、net_hr（8）", fixed = TRUE)
    expect_false(grepl("sat（", txt, fixed = TRUE))
    expect_false(any(working$data()[[1]]$sat %in% 9))
  })
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r11a_text(output[["missing-status"]])
    expect_match(txt, "net_use（7）、net_hr（8）", fixed = TRUE)
    # 第十三輪：照字面做：把列出的直欄加到「不要處理的直欄」，再按一次「執行轉換」
    expect_match(txt, "把這些直欄加到「不要處理的直欄」", fixed = TRUE)
    expect_match(txt, "（9999 也會留著）", fixed = TRUE)
    session$setInputs(`missing-exclude_cols` = c("id", "net_use", "net_hr"))
    session$setInputs(`missing-run` = 2)
    txt2 <- r11a_text(output[["missing-status"]])
    expect_equal(working$state(), "success")
    expect_false(grepl("1–9", txt2, fixed = TRUE))
    expect_false(grepl("看起來是遺漏值代碼", txt2, fixed = TRUE))
    out <- working$data()[[1]]
    raw <- files$data()[[1]]
    # 1–9 的答案留著，遺漏值代碼換掉
    expect_equal(sum(out$net_use %in% 7), sum(raw$net_use %in% 7))
    expect_gt(sum(out$net_use %in% 7), 0)
    expect_equal(sum(out$net_hr %in% 8), sum(raw$net_hr %in% 8))
    # 提醒說的：這些直欄的 9999 也留著；其他直欄照依標籤換
    expect_equal(sum(out$net_use %in% 9999), sum(raw$net_use %in% 9999))
    expect_false(any(out$emo1 %in% c(8888, 9999)))
  })
})

test_that("2. 另一條路照樣可以：加到「不要處理的直欄」後重跑，狀態是完成", {
  dir <- withr::local_tempdir()
  p <- r11a_write_net(dir, sat = FALSE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(p))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    session$setInputs(`missing-exclude_cols` = c("id", "net_use", "net_hr"))
    session$setInputs(`missing-run` = 2)
    expect_equal(working$state(), "success")
    expect_true(any(working$data()[[1]]$net_use %in% 7))
  })
})

test_that("4. 例子先用 1–9 以外的代碼；只有 1–9 時才用", {
  lab <- c("是" = 1, "否" = 2, "沒有上網過_跳答" = 7, "遺漏值" = 99)
  # 7 的格數比 99 多，還是用 99
  df <- tibble::tibble(id = 1:8, q = haven::labelled(c(7, 7, 7, 7, 7, 1, 99, 2), lab))
  expect_equal(kit_example_missing_codes(df), "99")
  expect_identical(na_codes_found_text(list(df)), "99 遺漏值…")
  # 只有 1–9 的代碼
  df2 <- tibble::tibble(id = 1:4, q = haven::labelled(c(7, 1, 7, 2), lab))
  expect_equal(kit_example_missing_codes(df2), "7")
  expect_match(na_codes_found_text(list(df2)), "^7 ")
  # 遺漏值頁的選項和上傳頁的例子
  dir <- withr::local_tempdir()
  p <- file.path(dir, "w1.sav")
  haven::write_sav(df, p)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(p))
    expect_equal(session$userData$kit_found_codes()$numbers, "99…")
    session$setInputs(tabs = "missing")
    # 第十五輪：② 代碼框下面那一行也列每個直欄都標成遺漏的 1–9 代碼（照著填才會換掉）；上傳頁的例子照舊
    expect_match(r11a_text(output[["missing-codes_found"]]), "出現的代碼：7 沒有上網過_跳答、99 遺漏值", fixed = TRUE)
  })
})

test_that("5. 加入 followup_2、followup_1、pre、post：照檔名排順序後 followup_1 在 followup_2 前面", {
  expect_equal(wave_sub_number_from_name(c("emo_followup_2.sav", "emo_followup_1.sav", "emo_pre.sav", "x_3.csv.gz")),
               c(2L, 1L, 0L, 3L))
  dir <- withr::local_tempdir()
  names <- c("emo_followup_2.sav", "emo_followup_1.sav", "emo_pre.sav", "emo_post.sav")
  paths <- vapply(seq_along(names), function(i) {
    path <- file.path(dir, names[i])
    haven::write_sav(data.frame(id = 1:5, score = i), path)
    path
  }, character(1))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(paths))
    session$setInputs(`upload-sort_by_name` = 1)
    expect_equal(files$names(), c("emo_pre.sav", "emo_post.sav", "emo_followup_1.sav", "emo_followup_2.sav"))
    # 波次編號不變、不加提醒
    expect_equal(wave_number_from_name(files$names()), c(1L, 2L, 3L, 3L))
    txt <- r11a_text(output[["upload-status"]])
    expect_false(grepl("順序可能錯了", txt))
  })
})

test_that("2、4. TDCYP：1–9 提醒照建議加到「不要處理的直欄」，w4a54_5 的 6 留著（第十三輪改）", {
  paths <- kg_tdcyp("w4_jsq.sav")
  skip_if_not(all(file.exists(paths)), "TDCYP data not available")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r11a_up_df(paths))
    # 例子不是 1–9 的代碼
    ex <- as.numeric(kit_example_missing_codes(files$data()))
    expect_false(any(ex >= 1 & ex <= 9))
    session$setInputs(tabs = "missing", `missing-na_mode` = "labels", `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    txt <- r11a_text(output[["missing-status"]])
    expect_match(txt, "w4a49（7）", fixed = TRUE)
    expect_match(txt, "w4a54_5（6）", fixed = TRUE)
    expect_match(txt, "不要處理的直欄", fixed = TRUE)
    ex0 <- input$`missing-exclude_cols`
    session$setInputs(`missing-exclude_cols` = union(ex0, c("w4a49", "w4a54_5", "w4c22")))
    session$setInputs(`missing-run` = 2)
    out <- working$data()[[1]]
    raw <- files$data()[[1]]
    expect_equal(sum(out$w4a54_5 %in% 6), sum(raw$w4a54_5 %in% 6))
    expect_equal(sum(out$w4a49 %in% 7), sum(raw$w4a49 %in% 7))
    # 這些直欄整欄不處理（提醒說的）
    expect_equal(sum(out$w4a54_5 %in% 99), sum(raw$w4a54_5 %in% 99))
    expect_false(grepl("1–9", r11a_text(output[["missing-status"]]), fixed = TRUE))
  })
})
