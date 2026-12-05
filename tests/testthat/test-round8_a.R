# 第八輪 A：檔名相同、內容不同不算重複；篩選完成照檔案說；標籤模式只填「不適用」；
# 分號 CSV 的小數逗號；重複、空白欄名；DTA 中文欄名；篩選日期欄；摘要「資料改過了」；codebook 一次組表

r8a_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r8a_set <- function(session, name, value) {
  do.call(session$setInputs, stats::setNames(list(value), name))
}

# 三波 SAV：emo1 有 8888（不適用）、9999（未填答）兩個數值標籤
r8a_write_waves <- function(dir, prefix = "emo_w") {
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

test_that("1. 檔名相同、內容不同：不算重複，提醒改檔名，下一步照常；內容相同才是重複", {
  dir <- withr::local_tempdir()
  waves <- r8a_write_waves(dir)
  dir.create(file.path(dir, "w1"))
  dir.create(file.path(dir, "w2"))
  a <- file.path(dir, "w1", "emo.sav")
  b <- file.path(dir, "w2", "emo.sav")
  file.copy(waves[1], a)
  file.copy(waves[2], b)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8a_up_df(a))
    session$setInputs(`upload-files` = r8a_up_df(b))
    expect_equal(files$duplicates(), character(0))
    expect_equal(files$labels(), c("t1", "t2"))
    html <- output[["upload-status"]]$html
    expect_match(html, "emo.sav（第 1、2 個）：檔名相同但內容不同，已當成不同波次；建議改檔名以免搞混")
    expect_no_match(html, "這兩個檔案一樣")
    nxt <- output[["upload-next_step"]]$html
    expect_no_match(nxt, "先移除重複的檔案")
    expect_match(nxt, "下一步：遺漏值處理")
    # 同一個檔案（內容相同）再加一次：才是重複，名稱是 t1_2
    session$setInputs(`upload-files` = r8a_up_df(a))
    expect_equal(files$labels(), c("t1", "t2", "t1_2"))
    expect_length(files$duplicates(), 1)
    expect_match(output[["upload-status"]]$html, "emo.sav：內容完全相同），要移除一個嗎？")
  })
  expect_length(duplicate_file_problems(list(
    list(name = "a.sav", data = data.frame(x = 1)), list(name = "a.sav", data = data.frame(x = 2))
  )), 0)
  expect_length(same_name_notes(list(
    list(name = "a.sav", data = data.frame(x = 1)), list(name = "a.sav", data = data.frame(x = 1))
  )), 0)
})

test_that("2. 篩選完成照檔案說：t1 有設定、t2 t3 沒有設定", {
  dir <- withr::local_tempdir()
  paths <- r8a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8a_up_df(paths))
    keys <- files$keys()
    session$setInputs(`filter-file` = keys[1])
    session$setInputs(`filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "age_m", `filter-c1_op` = "gt", `filter-c1_num` = 1000)
    session$setInputs(`filter-run` = 1)
    html <- output[["filter-status"]]$html
    expect_match(html, "篩選完成：t1 有設定，保留 0 橫列；t2、t3 沒有設定，原樣保留。")
    expect_no_match(html, "1 個檔案有設定")
  })
  res <- list(
    active = c(TRUE, TRUE, FALSE),
    counts = list(list(rows_out = 3L), list(rows_out = 4L), list(rows_out = 8L)),
    names = c("t1（a.sav）", "t2（b.sav）", "t3（c.sav）"), labels = c("t1", "t2", "t3"),
    points = character(0), warnings = character(0)
  )
  st <- filter_done_status(res)
  expect_equal(st$message, "篩選完成：t1、t2 有設定，合計保留 7 橫列（每個檔案各自算，不是人數）；t3 沒有設定，原樣保留。")
})

test_that("3. 標籤模式只填「不適用」：8888 算代碼；落在選項範圍內的不換，畫面說原因", {
  x <- haven::labelled(c(1, 3, 8888, 9999), c("從不" = 1, "總是" = 5, "不適用" = 8888, "未填答" = 9999))
  expect_equal(unname(label_na_codes_of(x, "不適用")), 8888)
  expect_equal(unname(label_na_codes_of(x, "未填答")), 9999)
  # 真的答案（量表中間的選項）還是不換
  y <- haven::labelled(c(1, 3, 5), c("非常不同意" = 1, "不適用" = 3, "非常同意" = 5))
  expect_null(label_na_codes_of(y, "不適用"))
  expect_equal(label_na_in_range(list(tibble::tibble(q = y)), "不適用"),
               "3 不適用")
  dir <- withr::local_tempdir()
  paths <- r8a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8a_up_df(paths))
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = "不適用",
                      `missing-exclude_cols` = "id")
    expect_no_match(output[["missing-label_found"]]$html, "沒有找到")
    session$setInputs(`missing-run` = 1)
    html <- output[["missing-status"]]$html
    expect_match(html, "共替換 3 格為 NA")
    expect_no_match(html, "沒有標籤含上面關鍵字的值")
  })
  # 只有範圍內的標籤：說找到了、為什麼不換
  sav <- file.path(dir, "mid.sav")
  haven::write_sav(tibble::tibble(id = 1:3, q = y), sav)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8a_up_df(sav))
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = "不適用",
                      `missing-exclude_cols` = "id")
    expect_match(output[["missing-label_found"]]$html, "數值標籤含這些字的值（3 不適用）在其他選項的範圍內")
    session$setInputs(`missing-run` = 1)
    expect_match(output[["missing-status"]]$html, "標籤含上面關鍵字的值（3 不適用）在其他選項的範圍內，照範圍規則當成答案")
  })
})

test_that("4. 分號 CSV：逗號小數照小數讀；逗號分隔、點小數的檔不變", {
  dir <- withr::local_tempdir()
  semi <- file.path(dir, "semi.csv")
  writeLines(c("id;q1;score", "1;2;4,5", "2;3;5,25", "3;1;2,0"), semi)
  r <- read_data_file(semi, "semi.csv")
  expect_equal(r$data$score, c(4.5, 5.25, 2))
  expect_equal(r$data$q1, c(2, 3, 1))
  expect_equal(r$decimal, ",")
  semi_dot <- file.path(dir, "semi_dot.csv")
  writeLines(c("id;score", "1;4.5", "2;5.25"), semi_dot)
  r <- read_data_file(semi_dot, "semi_dot.csv")
  expect_equal(r$data$score, c(4.5, 5.25))
  expect_equal(r$decimal, ".")
  comma <- file.path(dir, "comma.csv")
  writeLines(c("id,score,note", "1,4.5,\"a,b\"", "2,5.25,c"), comma)
  r <- read_data_file(comma, "comma.csv")
  expect_equal(r$data$score, c(4.5, 5.25))
  expect_equal(r$data$note, c("a,b", "c"))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8a_up_df(semi))
    expect_match(output[["upload-file_list"]]$html, "小數點是逗號（4,5 是 4.5），也照這樣讀取。")
  })
})

test_that("5. 重複、空白欄名：沒名稱的空欄拿掉，其他的列出改了什麼", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "dupcols.csv")
  writeLines(c("id,q1,q1,,score,", "1,2,3,x,4,", "2,3,4,y,5,", "3,1,1,z,2,"), path)
  r <- read_data_file(path, "dupcols.csv")
  expect_equal(names(r$data), c("id", "q1...2", "q1...3", "...4", "score"))
  expect_equal(r$dropped_cols, 1L)
  expect_equal(unname(r$renamed), c("q1...2", "q1...3", "...4"))
  expect_equal(names(r$renamed), c("q1", "q1", ""))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8a_up_df(path))
    html <- output[["upload-file_list"]]$html
    expect_match(html, "直欄名稱重複或空白，已改名：q1 → q1...2、q1 → q1...3、（空白） → ...4", fixed = TRUE)
    expect_match(html, "已拿掉 1 個沒有名稱、也沒有任何資料的直欄")
  })
  # 名稱都正常的檔：不說
  ok <- file.path(dir, "ok.csv")
  writeLines(c("id,q1", "1,2"), ok)
  r <- read_data_file(ok, "ok.csv")
  expect_length(r$renamed, 0)
  expect_equal(r$dropped_cols, 0L)
  # Excel 也一樣
  skip_if_not_installed("writexl")
  xl <- file.path(dir, "dup.xlsx")
  writexl::write_xlsx(data.frame(id = 1:2, a = 3:4, a2 = 5:6), xl)
  expect_equal(names(read_data_file(xl, "dup.xlsx")$data), c("id", "a", "a2"))
})

test_that("6. DTA：中文欄名照原樣寫出、讀回來一樣", {
  expect_equal(dta_safe_names(c("年齡", "情緒_t1", "a b", "1x", "ok", "分數（總）")),
               c("年齡", "情緒_t1", "a_b", "v_1x", "ok", "分數_總_"))
  expect_equal(nchar(dta_safe_names(strrep("中", 40))), 32)
  df <- tibble::tibble(`編號` = 1:3, `年齡` = c(10, 11, 12), `情緒_t1` = c(1, 2, 3))
  file <- withr::local_tempfile(fileext = ".dta")
  write_kit_dta(df, file)
  back <- haven::read_dta(file)
  expect_equal(names(back), names(df))
  expect_equal(as.vector(back[["年齡"]]), df[["年齡"]])
})

test_that("7. 篩選日期欄：選項是日期，選了以後留下那幾列", {
  df <- tibble::tibble(id = 1:4, bday = as.Date(c("2015-03-04", "2016-01-02", "2015-03-04", NA)))
  ch <- filter_value_choices(df$bday)
  expect_equal(unname(ch), c("2015-03-04", "2016-01-02"))
  expect_equal(names(ch), c("2015-03-04", "2016-01-02"))
  spec <- filter_spec_clean(list(conds = list(list(col = "bday", op = "in", values = "2015-03-04"))), df)
  out <- filter_apply(df, spec)
  expect_equal(out$data$id, c(1L, 3L))
  # 時間（POSIXct）也一樣
  dt <- tibble::tibble(t = as.POSIXct(c("2015-03-04 10:00:00", "2015-03-05 11:30:00"), tz = "UTC"))
  ch <- filter_value_choices(dt$t)
  spec <- filter_spec_clean(list(conds = list(list(col = "t", op = "in", values = ch[[2]]))), dt)
  expect_equal(nrow(filter_apply(dt, spec)$data), 1L)
  expect_no_match(paste(ch, collapse = " "), "^1[0-9]{4}")
})

test_that("8. 摘要算過以後資料改了（重新處理遺漏值）：說資料改過了", {
  dir <- withr::local_tempdir()
  paths <- r8a_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8a_up_df(paths))
    keys <- files$keys()
    session$setInputs(`filter-file` = keys[1])
    session$setInputs(`filter-sum_vars` = "emo1", `filter-sum_run` = 1)
    expect_match(output[["filter-sum_result"]]$html, "共 1 橫列")
    session$setInputs(`missing-codes` = "8888, 9999", `missing-use_downstream` = TRUE, `missing-run` = 1)
    html <- output[["filter-sum_result"]]$html
    expect_match(html, "資料改過了，請再按「計算摘要」")
    expect_no_match(html, "選好變項後")
  })
})

test_that("8. codebook 一次組表：欄、型別、筆數、最小最大值和以前一樣", {
  df <- tibble::tibble(
    id = c("a", "b", "c"),
    sex = haven::labelled(c(1, 2, NA), c("男" = 1, "女" = 2), label = "性別"),
    d = as.Date(c("2015-01-01", NA, "2016-01-01")),
    ok = c(TRUE, FALSE, NA),
    emo = c(1, 9999, 3)
  )
  cb <- codebook_table(df)
  expect_equal(cb[["欄位"]], names(df))
  expect_equal(cb[["變項標籤"]], c("", "性別", "", "", ""))
  expect_equal(cb[["型別"]], c("文字", "數字", "日期", "是非", "數字"))
  expect_equal(cb[["數值標籤"]][2], "1 = 男；2 = 女")
  expect_equal(cb[["有效筆數"]], c(3L, 2L, 2L, 2L, 3L))
  expect_equal(cb[["遺漏筆數"]], c(0L, 1L, 1L, 1L, 0L))
  expect_equal(cb[["不同的值"]], c(3L, 2L, 2L, 2L, 3L))
  expect_equal(cb[["最小值"]], c("", "1", "", "", "1"))
  expect_equal(cb[["最大值"]], c("", "2", "", "", "9999"))
  expect_match(cb[["疑似遺漏值代碼"]][5], "9999（1 格）")
  # 串接的結果：沒來、沒填拆開
  attr(df, "kit_absent_n") <- c(sex = 1, emo = 0)
  cb <- codebook_table(df)
  expect_equal(cb[["其中這一波沒來"]], c(NA, 1L, NA, NA, 0L))
  expect_equal(cb[["有來但填遺漏值代碼（目前算成有效值）"]], c(NA, 0L, NA, NA, 1L))
})
