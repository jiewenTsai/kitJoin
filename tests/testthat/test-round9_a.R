# 第九輪 A：檔名的前測、後測、追蹤；波次名稱是不是自動取的（labels_auto）；逗號 CSV 裡的 "4,5"；
# 下載區列出 SAV、DTA 各自的改名；篩選日期欄自己輸入 2017/4/15；打字時其他分頁等停下來才更新

r9a_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r9a_text <- function(x) {
  if (is.list(x)) x <- x$html
  gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x)))
}

r9a_write_sav <- function(dir, name, seed = 1) {
  set.seed(seed)
  path <- file.path(dir, name)
  haven::write_sav(data.frame(id = 1:5, score = sample(1:5)), path)
  path
}

test_that("1. 檔名的前測、後測、追蹤：pre → 1、post → 2、follow → 3；要是獨立的字", {
  expect_equal(
    wave_number_from_name(c(
      "emo_pre.sav", "pre_emo.csv", "emo-pretest.sav", "emo_post.sav", "emo.posttest.csv",
      "emo-followup.sav", "emo_follow_up.sav", "emo follow-up.sav", "emo_follow.sav",
      "情緒前測.sav", "情緒後測.sav", "情緒追蹤.sav"
    )),
    c(1L, 1L, 1L, 2L, 2L, 3L, 3L, 3L, 3L, 1L, 2L, 3L)
  )
  # 在別的字裡面不算；兩種字都有時看不出來
  expect_equal(
    wave_number_from_name(c("prepare.sav", "posture.csv", "followers.sav", "emo_prepost.sav",
                            "pre_post.csv", "parent.sav", NA)),
    rep(NA_integer_, 7)
  )
  # 有編號時編號優先
  expect_equal(wave_number_from_name(c("emo_post_w3.sav", "pre_t2.csv")), c(3L, 2L))
  # 原來的規則不變
  expect_equal(
    wave_number_from_name(c("emo_w1.sav", "kid_T3.csv", "wave2.xlsx", "data_2.csv", "survey2023.csv")),
    c(1L, 3L, 2L, 2L, NA)
  )
  # 系統編碼的中文檔名（Windows）：先轉 UTF-8
  native <- enc2native("情緒後測.sav")
  expect_equal(wave_number_from_name(native), 2L)
  # 流失樣本：檔名看得出選反
  expect_identical(attr(attrition_reversed_reason(c("x", "y"), c(1, 2), c("emo_post.sav", "emo_pre.sav")), "source"), "file")
  expect_null(attrition_reversed_reason(c("x", "y"), c(1, 2), c("emo_pre.sav", "emo_post.sav")))
})

test_that("1. 依字母順序加入 followup、post、pre：名稱 t3、t2、t1，提醒順序，照檔名排好", {
  dir <- withr::local_tempdir()
  paths <- c(r9a_write_sav(dir, "emo_followup.sav", 1), r9a_write_sav(dir, "emo_post.sav", 2),
             r9a_write_sav(dir, "emo_pre.sav", 3))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9a_up_df(paths))
    expect_equal(files$labels(), c("t3", "t2", "t1"))
    # 原文：順序可能錯了
    expect_match(r9a_text(output[["upload-status"]]), "順序可能錯了")
    expect_match(r9a_text(output[["upload-status"]]), "照檔名排順序")
    session$setInputs(`upload-sort_by_name` = 1)
    expect_equal(files$names(), c("emo_pre.sav", "emo_post.sav", "emo_followup.sav"))
    expect_equal(files$labels(), c("t1", "t2", "t3"))
    expect_false(grepl("順序可能錯了", r9a_text(output[["upload-status"]])))
  })
})

test_that("2. labels_auto：照上傳順序取的 TRUE；照檔名取的、改過的 FALSE；排序、移除、再加入都對得上", {
  dir <- withr::local_tempdir()
  a <- r9a_write_sav(dir, "a.sav", 1)
  b <- r9a_write_sav(dir, "b.sav", 2)
  w3 <- r9a_write_sav(dir, "emo_w3.sav", 3)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9a_up_df(c(a, w3, b)))
    expect_equal(files$labels(), c("t1", "t3", "t4"))
    expect_equal(files$labels_auto(), c(TRUE, FALSE, TRUE))
    # 上移、下移：跟著檔案走
    session$setInputs(`upload-up_f2` = 1)
    expect_equal(files$names(), c("emo_w3.sav", "a.sav", "b.sav"))
    expect_equal(files$labels_auto(), c(FALSE, TRUE, TRUE))
    # 使用者改了名稱：FALSE
    session$setInputs(`upload-label_f3` = "w2")
    expect_equal(files$labels_auto(), c(FALSE, TRUE, FALSE))
    # 移除
    session$setInputs(`upload-remove_f1` = 1)
    expect_equal(files$names(), c("emo_w3.sav", "b.sav"))
    expect_equal(files$labels_auto(), c(FALSE, FALSE))
    # 同一個檔案再加一次：t3_2 是自動取的
    session$setInputs(`upload-files` = r9a_up_df(w3))
    expect_equal(files$labels_auto(), c(FALSE, FALSE, TRUE))
    session$setInputs(`upload-remove_f4` = 1)
    # 再加入 a.sav：自動取的
    session$setInputs(`upload-files` = r9a_up_df(a))
    expect_equal(files$names(), c("emo_w3.sav", "b.sav", "a.sav"))
    expect_equal(files$labels_auto(), c(FALSE, FALSE, TRUE))
  })
})

test_that("2. labels_auto：照檔名排順序改好的名稱算照檔名取的", {
  dir <- withr::local_tempdir()
  x <- r9a_write_sav(dir, "x.sav", 5)
  w1 <- r9a_write_sav(dir, "emo_w1.sav", 1)
  w3 <- r9a_write_sav(dir, "emo_w3.sav", 3)
  shiny::testServer(kit_server, {
    # x.sav 先拿了 t1：emo_w1 只好照順序取 t2
    session$setInputs(`upload-files` = r9a_up_df(x))
    session$setInputs(`upload-files` = r9a_up_df(c(w1, w3)))
    expect_equal(files$labels(), c("t1", "t2", "t3"))
    expect_equal(files$labels_auto(), c(TRUE, TRUE, FALSE))
    session$setInputs(`upload-remove_f1` = 1)
    session$setInputs(`upload-sort_by_name` = 1)
    expect_equal(files$labels(), c("t1", "t3"))
    expect_equal(files$labels_auto(), c(FALSE, FALSE))
  })
})

test_that("3. 逗號分隔的 CSV 裡有 \"4,5\"：檔案清單說讀成了 45；千分位不算", {
  dir <- withr::local_tempdir()
  p <- file.path(dir, "comma_q.csv")
  writeLines(c("id,score,money,name", "1,\"4,5\",\"1,234\",a", "2,3.5,\"2,000\",\"b,c\"", "3,\"-3,25\",5,d"), p)
  out <- read_data_file(p, "comma_q.csv")
  expect_equal(out$data$score[1], 45)
  expect_equal(out$comma_decimals, c(score = "4,5"))
  # 一般的 CSV 沒有
  q <- file.path(dir, "plain.csv")
  writeLines(c("id,score", "1,4.5", "2,\"1,234\""), q)
  expect_length(read_data_file(q, "plain.csv")$comma_decimals, 0)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9a_up_df(p))
    txt <- r9a_text(output[["upload-file_list"]])
    # 原文：score 有像 "4,5" 這樣用逗號當小數點的值，讀成了 45。如果它是 4.5，
    expect_match(txt, "score 有像 \"4,5\" 這樣用逗號當小數點的值，讀成了 45", fixed = TRUE)
    expect_match(txt, "如果它是 4.5", fixed = TRUE)
  })
})

test_that("4. 下載區：SAV、DTA 的改名不一樣時各說一句", {
  sav <- sav_renamed_cols(c("id", "my.var_t1", "...4"))
  dta <- dta_renamed_cols(c("id", "my.var_t1", "...4"))
  expect_equal(unname(dta), c("my_var_t1", "___4"))
  note <- kit_export_rename_note(sav, dta)
  # 第十輪：兩句接成一個字串（長度 2 會讓 renderUI 出錯）
  expect_length(note, 1)
  expect_match(note, "匯出 SAV 時", fixed = TRUE)
  expect_match(note, "匯出 DTA 時", fixed = TRUE)
  expect_match(note, "my.var_t1 → my_var_t1", fixed = TRUE)
  expect_match(note, "...4 → ___4", fixed = TRUE)
  # 一樣時說一句；都不用改時沒有
  same <- c("a b" = "a_b")
  expect_match(kit_export_rename_note(same, same), "匯出 SAV、DTA 時", fixed = TRUE)
  expect_length(kit_export_rename_note(character(0), character(0)), 0)

  dir <- withr::local_tempdir()
  p <- file.path(dir, "odd.csv")
  writeLines(c("id,my.var,x", "1,2,3", "2,9999,4"), p)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9a_up_df(p))
    session$setInputs(tabs = "missing")
    session$setInputs(`missing-na_mode` = "codes", `missing-codes` = "9999")
    session$setInputs(`missing-run` = 1)
    session$setInputs(`missing-view_file` = "1")
    txt <- r9a_text(output[["missing-downloads"]])
    expect_match(txt, "DTA 時", fixed = TRUE)
    expect_match(txt, "my.var → my_var", fixed = TRUE)
  })
})

test_that("5. 篩選日期欄自己輸入：2017/4/15、2017-4-15、2017.4.15 都是同一天；看不懂時說日期的格式", {
  expect_equal(filter_date_text(c("2017/4/15", "2017-4-15", "2017.4.15", " 2017-04-15 ", "2017/2/30", "abc")),
               c("2017-04-15", "2017-04-15", "2017-04-15", "2017-04-15", "2017/2/30", "abc"))
  dir <- withr::local_tempdir()
  set.seed(1)
  n <- 400
  df <- data.frame(id = 1:n, bday = as.Date("2015-01-01") + sample(0:900, n, TRUE))
  p <- file.path(dir, "dates400.sav")
  haven::write_sav(df, p)
  d0 <- df$bday[1]
  typed <- format(d0, "%Y/%m/%d")
  typed <- gsub("/0", "/", typed)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9a_up_df(p))
    session$setInputs(tabs = "filter", `filter-file` = "f1", `filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "bday")
    session$setInputs(`filter-c1_op` = "in")
    ui <- as.character(output[["filter-c1_value_ui"]]$html)
    # 原文：格式：2017-04-15
    expect_match(ui, "格式：2017-04-15", fixed = TRUE)
    session$setInputs(`filter-c1_text` = typed)
    session$setInputs(`filter-run` = 1)
    k <- sum(df$bday == d0)
    expect_gt(k, 0)
    # 原文：保留  |  橫列
    expect_match(r9a_text(output[["filter-status"]]), paste0("\u4fdd\u7559 ", k, " \u6a6b\u5217\uff08"))
    session$setInputs(`filter-c1_text` = "15/4/2017")
    session$setInputs(`filter-run` = 2)
    txt <- r9a_text(output[["filter-status"]])
    # 原文：日期是不是照 2017-04-15 的格式
    expect_match(txt, "日期是不是照 2017-04-15 的格式", fixed = TRUE)
    expect_false(grepl("數字是不是填錯", txt))
  })
})

test_that("6. 打字時其他分頁等停下來才拿到新名稱；上傳頁的狀態馬上更新", {
  dir <- withr::local_tempdir()
  a <- r9a_write_sav(dir, "a.sav", 1)
  b <- r9a_write_sav(dir, "b.sav", 2)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9a_up_df(c(a, b)))
    expect_equal(files$labels(), c("t1", "t2"))
    session$setInputs(`upload-label_f2` = "t1")
    expect_equal(files$labels(), c("t1", "t2"))
    # 上傳頁的檢查不用等：名稱重複馬上說
    expect_match(r9a_text(output[["upload-status"]]), "波次名稱要修改")
    session$setInputs(`upload-label_f2` = "t2b")
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(files$labels(), c("t1", "t2b"))
    # 移除、排序不用等
    session$setInputs(`upload-remove_f1` = 1)
    expect_equal(files$labels(), "t2b")
  })
})
