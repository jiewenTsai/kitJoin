# 大學生對抗測試第三輪 A：上傳頁的「已處理，但沒有勾選」、並排／疊起來兩條路、
# 篩選套用到所有檔案、摘要的說明只講表裡有的直欄、有數值標籤的直欄提醒、codebook 在哪裡下載

r3a_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：遺漏值代碼只寫在數值標籤（8888 不適用、9999 未填答）
r3a_write_waves <- function(dir) {
  labs <- c("從不" = 1, "很少" = 2, "有時" = 3, "常常" = 4, "總是" = 5, "不適用" = 8888, "未填答" = 9999)
  ids <- sprintf("K%03d", 1:12)
  keep <- list(1:12, 1:10, c(1:8, 11))
  vapply(1:3, function(w) {
    k <- keep[[w]]
    df <- tibble::tibble(
      id = ids[k],
      sex = haven::labelled(rep(1:2, 6)[k], c("男" = 1, "女" = 2)),
      age_m = (100 + seq_along(k)) + w * 6,
      emo1 = haven::labelled(c(1, 2, 3, 9999, 5, 8888, 1, 2, 3, 4, 5, 1)[seq_along(k)], labs)
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

test_that("1. 上傳頁：遺漏值處理已處理但沒勾選時，說「已處理，但沒有勾選」，有連結回去勾選", {
  dir <- withr::local_tempdir()
  paths <- r3a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3a_up_df(paths))
    expect_match(output[["upload-next_step"]]$html, "建議先到")
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-use_downstream` = FALSE)
    session$setInputs(`missing-run` = 1)
    html <- output[["upload-next_step"]]$html
    expect_match(html, "已處理，但沒有勾選")
    expect_match(html, "upload-goto_missing")
    expect_match(html, "不用重新執行")
    expect_no_match(html, "建議先到")
    expect_no_match(html, "下一步：遺漏值處理")
    # 主要按鈕是並排、疊起來
    expect_match(html, "upload-go_join")
    expect_match(html, "upload-go_stack")
    # 勾回來：說處理好了
    session$setInputs(`missing-use_downstream` = TRUE)
    html <- output[["upload-next_step"]]$html
    expect_match(html, "處理好")
    expect_no_match(html, "沒有勾選")
  })
})

test_that("2、6. 上傳、遺漏值處理、篩選：並排與疊起來一樣列出來，也說 codebook 在那一頁下載", {
  dir <- withr::local_tempdir()
  paths <- r3a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3a_up_df(paths))
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    for (page in c("upload", "missing", "filter")) {
      html <- output[[paste0(page, "-next_step")]]$html
      expect_match(html, "並排（每人一橫列", info = page)
      expect_match(html, "疊起來（每人每波一橫列", info = page)
      expect_match(html, "並排：橫向資料串接", info = page)
      expect_match(html, "疊起來：直向波次疊加", info = page)
      expect_match(html, "codebook", info = page)
      # 疊加不再只收在「其他用途」裡
      shown <- sub("<details.*", "", html)
      expect_match(shown, "直向波次疊加", info = page)
    }
  })
  # goto() 收到的分頁
  got <- character(0)
  files <- list(
    keys = shiny::reactive(c("f1", "f2")), names = shiny::reactive(c("a.csv", "b.csv")),
    labels = shiny::reactive(c("t1", "t2")),
    data = shiny::reactive(list(tibble::tibble(id = 1:2), tibble::tibble(id = 1:2))),
    encodings = shiny::reactive(c("UTF-8", "UTF-8"))
  )
  working <- list(data = files$data, source = shiny::reactive("raw"), code_cells = shiny::reactive(0L))
  shiny::testServer(mod_filter_server,
                    args = list(files = files, working = working, goto = function(t) got <<- c(got, t)), {
    session$setInputs(go_stack = 1)
    session$setInputs(go_join = 1)
    session$setInputs(goto_stack = 1)
  })
  expect_identical(got, c("stack", "join", "stack"))
})

test_that("3. 篩選：同一組條件套用到所有檔案；執行按鈕上面說哪些檔案沒有篩選", {
  dfs <- list(
    tibble::tibble(id = 1:4, age_m = c(120, 130, 140, 150), sex = c(1, 2, 1, 2)),
    tibble::tibble(id = 1:3, age_m = c(110, 135, 160), sex = c(1, 1, 2)),
    tibble::tibble(id = 1:2, sex = c(1, 2))
  )
  files <- list(
    keys = shiny::reactive(c("f1", "f2", "f3")), names = shiny::reactive(c("w1.csv", "w2.csv", "w3.csv")),
    labels = shiny::reactive(c("t1", "t2", "t3")), data = shiny::reactive(dfs),
    encodings = shiny::reactive(rep("UTF-8", 3))
  )
  working <- list(data = files$data, source = shiny::reactive("raw"), code_cells = shiny::reactive(0L))
  shiny::testServer(mod_filter_server, args = list(files = files, working = working), {
    session$setInputs(file = "f1")
    expect_match(output$apply_all_ui$html, "同一組條件套用到所有檔案")
    # 還沒有設定就按：說先設定
    session$setInputs(apply_all = 1)
    expect_match(output$apply_all_ui$html, "先設定再套用")
    session$setInputs(add_cond = 1)
    session$setInputs(c1_col = "age_m", c1_op = "gt", c1_num = 125)
    session$setInputs(`sort_cols_f1` = "sex")
    # 只有 t1 有設定：執行按鈕上面說 t2、t3 沒有篩選
    expect_match(output$settings_line$html, "沒有篩選、原樣往後傳：t2（w2.csv）、t3（w3.csv）")
    session$setInputs(apply_all = 2)
    msg <- output$apply_all_ui$html
    expect_match(msg, "已套用到：t2（w2.csv）、t3（w3.csv）")
    expect_match(msg, "t3（w3.csv）：沒有直欄 age_m")
    expect_no_match(output$settings_line$html %||% "", "沒有篩選")
    session$setInputs(run = 1)
    res <- session$returned$data()
    expect_equal(nrow(res[[1]]), 3L)
    expect_equal(res[[2]]$age_m, c(135, 160))
    # t3 沒有 age_m：條件沒套用，只排序
    expect_equal(nrow(res[[3]]), 2L)
    # 換到 t2：條件跟著套用的值走；改了以後照新的值
    session$setInputs(file = "f2")
    session$setInputs(c2_num = 100)
    session$setInputs(run = 2)
    expect_equal(nrow(session$returned$data()[[2]]), 3L)
  })
})

test_that("4、5. 摘要：只說明表裡有的直欄；有數值標籤的直欄提醒平均數不一定有意義", {
  dir <- withr::local_tempdir()
  paths <- r3a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3a_up_df(paths))
    session$setInputs(`filter-sum_vars` = c("age_m"), `filter-sum_stats` = "mean")
    session$setInputs(`filter-sum_run` = 1)
    html <- output[["filter-sum_result"]]$html
    expect_match(html, "n 是這一組的橫列數")
    expect_no_match(html, "n_valid 是")
    expect_no_match(html, "n_missing 是")
    expect_no_match(html, "有數值標籤的直欄")
    session$setInputs(`filter-sum_vars` = c("sex", "age_m"), `filter-sum_stats` = c("n_valid", "mean"))
    session$setInputs(`filter-sum_run` = 2)
    html <- output[["filter-sum_result"]]$html
    expect_match(html, "n_valid 是有效值個數")
    expect_no_match(html, "n_missing 是")
    expect_match(html, "有數值標籤的直欄：sex")
    expect_match(html, "平均數不一定有意義")
    # 沒算平均數、標準差：不提醒
    session$setInputs(`filter-sum_stats` = "n_valid")
    session$setInputs(`filter-sum_run` = 3)
    expect_no_match(output[["filter-sum_result"]]$html, "有數值標籤的直欄")
  })
})

test_that("有數值標籤的提醒只列類別（sex），不列 1–5 量表題（emo1，帶 8888、9999 代碼標籤）", {
  dir <- withr::local_tempdir()
  paths <- r3a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3a_up_df(paths))
    session$setInputs(`filter-sum_vars` = c("sex", "emo1"), `filter-sum_stats` = c("n_valid", "mean"))
    session$setInputs(`filter-sum_run` = 1)
    html <- output[["filter-sum_result"]]$html
    expect_match(html, "有數值標籤的直欄：sex")
    expect_no_match(html, "sex、emo1")
  })
})
