# 第八輪（記憶體）：各頁的結果存成這個連線的暫存檔，記憶體只留把手；
# 下載時才讀檔，內容和以前一樣；結果清掉時說「結果已經清除」；連線結束時刪掉資料夾

r8m_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：數值標籤、變項標籤、自訂遺漏值、SPSS 格式
r8m_write_waves <- function(dir) {
  vapply(1:3, function(w) {
    ids <- sprintf("K%03d", setdiff(1:30, if (w > 1) seq(w, 30, by = 7)))
    n <- length(ids)
    df <- tibble::tibble(
      id = ids,
      sex = haven::labelled(rep_len(1:2, n), c(boy = 1, girl = 2), label = "sex of child"),
      age_m = 30 + seq_len(n) + (w - 1) * 12,
      emo1 = haven::labelled_spss(rep_len(c(1, 2, 3, 9, 5), n), c(never = 1, always = 5, refused = 9),
                                  na_values = 9, label = "emotion 1"),
      note = rep_len(c("a", "b", NA), n)
    )
    attr(df$age_m, "format.spss") <- "F8.2"
    path <- file.path(dir, sprintf("w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

# 下載時結果已經清掉：回應 500，訊息是 KIT_DOWNLOAD_CLEARED（和以前一樣）
r8m_expect_cleared <- function(session, id) {
  expect_message(res <- kit_test_download(session, id), KIT_DOWNLOAD_CLEARED, fixed = TRUE)
  expect_equal(res$status, 500)
}

# 把手裡沒有整份資料：只有前幾橫列（head）和幾個小值
r8m_expect_handle <- function(h, nrow) {
  expect_s3_class(h, "kit_result")
  expect_true(file.exists(h$path))
  expect_equal(h$nrow, nrow)
  expect_lte(nrow(h$head), KIT_STORE_HEAD_ROWS)
  expect_false(any(vapply(h, is.data.frame, logical(1)) & names(h) != "head"))
}

test_that("1. 存檔、讀回：標籤與屬性都留著；同一個 key 覆寫；檔案不見時是 NULL", {
  df <- tibble::tibble(
    id = 1:30,
    x = haven::labelled_spss(rep_len(c(1, 2, 9), 30), c(low = 1, high = 2, miss = 9), na_values = 9,
                             label = "x label"),
    d = haven::labelled(rep_len(c(1, 2), 30), c(a = 1, b = 2)),
    s = rep_len(c("u", NA), 30)
  )
  attr(df$id, "format.spss") <- "F8.0"
  attr(df$x, "label") <- "x label"
  attr(df, "kit_na_processed") <- TRUE
  shiny::testServer(function(input, output, session) NULL, {
    h <- kit_store_result(session, "page", df)
    expect_true(startsWith(normalizePath(h$path), normalizePath(tempdir())))
    r8m_expect_handle(h, 30L)
    expect_equal(h$ncol, 4L)
    expect_equal(h$names, names(df))
    back <- kit_read_result(h)
    expect_identical(back, df)
    expect_identical(attr(back, "kit_na_processed"), TRUE)
    expect_identical(attributes(back$x), attributes(df$x))
    # 畫面預覽和用整份資料一樣
    expect_identical(kit_preview_table(kit_result_head(h)), kit_preview_table(df))
    expect_identical(kit_preview_table(kit_result_head(h), n = KIT_RESHAPE_PREVIEW_ROWS),
                     kit_preview_table(df, n = KIT_RESHAPE_PREVIEW_ROWS))
    # view：讀回、預覽、直欄名稱都套用
    v <- kit_result_view(h, function(d) reorder_key_first(d, "s"))
    expect_equal(kit_result_names(v), c("s", "id", "x", "d"))
    expect_identical(kit_read_result(v), reorder_key_first(df, "s"))
    expect_equal(kit_result_dims(v), c(30L, 4L))
    # 同一個 key 再存一次：同一個檔，內容換新
    h2 <- kit_store_result(session, "page", df[1:5, ])
    expect_equal(h2$path, h$path)
    expect_equal(nrow(kit_read_result(h)), 5L)
    expect_length(list.files(dirname(h$path)), 1L)
    # 不是把手：原樣傳回
    expect_null(kit_read_result(NULL))
    expect_identical(kit_read_result(df), df)
    expect_equal(kit_result_dims(df), c(30L, 4L))
    # 暫存檔刪掉：NULL（下載時說「結果已經清除」）
    unlink(h$path)
    expect_null(kit_read_result(h))
    dir <- dirname(h$path)
    expect_true(dir.exists(dir))
    assign("r8m_dir", dir, envir = globalenv())
  })
  # 連線結束：整個資料夾刪掉
  expect_false(dir.exists(get("r8m_dir", envir = globalenv())))
  rm("r8m_dir", envir = globalenv())
})

test_that("1b. 重複很多的文字直欄壓成編號再存：讀回來完全一樣（屬性、編碼、精簡的列名）", {
  n <- KIT_STORE_PACK_MIN * 2L
  df <- tibble::tibble(
    id = rep(seq_len(n / 4), each = 4),
    # 原文：情緒1 | 情緒2
    name = rep(c("emo1_t1", "emo1_t2", "\u60c5\u7dd21", "\u60c5\u7dd22"), n / 4),
    value = stats::runif(n),
    lab = haven::labelled(rep(c("a", "b", NA), length.out = n), c(A = "a"), label = "char label"),
    key = sprintf("K%07d", seq_len(n))
  )
  attr(df$name, "label") <- "item"
  attr(df, "kit_na_processed") <- TRUE
  p <- kit_pack_df(df)
  expect_s3_class(p, "kit_store_packed")
  # 每格都不一樣的文字（key）不壓
  expect_setequal(names(p$dict), c("2", "4"))
  back <- kit_unpack_df(p)
  expect_identical(back, df)
  expect_identical(Encoding(back$name[3]), "UTF-8")
  expect_lt(.row_names_info(back), 0)
  # 一般 data.frame、自訂列名也一樣
  d2 <- data.frame(x = rep(c("u", "v"), n / 2), y = 1, row.names = paste0("r", seq_len(n)))
  expect_identical(kit_unpack_df(kit_pack_df(d2)), d2)
  # 小資料不壓
  expect_identical(kit_pack_df(df[1:10, ]), df[1:10, ])
  shiny::testServer(function(input, output, session) NULL, {
    h <- kit_store_result(session, "packed", df)
    expect_identical(kit_read_result(h), df)
    expect_identical(kit_result_head(h), df[seq_len(KIT_STORE_HEAD_ROWS), ])
  })
})

test_that("2. 串接、疊加、流失：記憶體只留把手；下載的 CSV、codebook 和直接用資料寫的一樣，SAV、DTA 讀回來一樣", {
  dir <- withr::local_tempdir()
  paths <- r8m_write_waves(dir)
  dl_csv <- function(session, id) file_bytes(kit_test_download_file(session, id))
  expect_same_downloads <- function(session, page, expected) {
    expect_identical(dl_csv(session, paste0(page, "-download_csv")),
                     { f <- tempfile(fileext = ".csv"); write_kit_csv(expected, f); file_bytes(f) })
    expect_identical(dl_csv(session, paste0(page, "-download_codebook")),
                     { f <- tempfile(fileext = ".csv"); write_kit_csv(codebook_table(expected), f); file_bytes(f) })
    sav <- kit_test_download_file(session, paste0(page, "-download_sav"))
    f <- tempfile(fileext = ".sav")
    write_kit_sav(expected, f)
    expect_identical(sav_bytes(sav), sav_bytes(f))
    dta <- kit_test_download_file(session, paste0(page, "-download_dta"))
    f <- tempfile(fileext = ".dta")
    write_kit_dta(expected, f)
    expect_identical(haven::read_dta(dta), haven::read_dta(f))
  }
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8m_up_df(paths))
    dfs <- working$data()

    session$setInputs(tabs = "join", `join-by_vars` = "id", `join-method` = "full_join", `join-run` = 1)
    h <- join$result()$result
    r8m_expect_handle(h, 30L)
    expected <- join_waves(dfs, files$names(), files$labels(), "id", method = "full_join")$result
    attr(expected, "kit_na_processed") <- FALSE
    expect_identical(kit_read_result(h), expected)
    expect_same_downloads(session, "join", reorder_key_first(expected, "id"))
    expect_match(output[["join-preview_meta"]], "30")

    session$setInputs(tabs = "stack", `stack-run` = 1)
    h <- stack$result()$result
    expected <- stack_waves(dfs, files$names(), files$labels())$result
    r8m_expect_handle(h, nrow(expected))
    expect_identical(kit_read_result(h), expected)
    res <- stack$result()
    cols <- unique(c(res$id_vars, guess_id_cols(names(expected)), res$wave_col))
    expect_same_downloads(session, "stack", reorder_key_first(expected, cols))

    session$setInputs(tabs = "attrition", `attrition-baseline` = files$keys()[1],
                      `attrition-followup` = files$keys()[2], `attrition-id_vars` = "id", `attrition-run` = 1)
    h <- attrition$result()$result
    r8m_expect_handle(h, 30L)
    full <- kit_read_result(h)
    flag <- full[[attrition$result()$flag_col]]
    # 狀態框的留存、流失人數是存檔前數的，和讀回來的資料一樣
    expect_equal(unname(attrition$result()$flag_n), c(sum(flag == 0L, na.rm = TRUE), sum(flag == 1L, na.rm = TRUE)))
    expect_match(output[["attrition-status"]]$html, kit_num(sum(flag == 1L, na.rm = TRUE)))
    expect_same_downloads(session, "attrition", reorder_key_first(full, "id"))

    # 流程紀錄的列數、欄數照舊
    expect_equal(result_dims(join$result()), c(30L, join$result()$result$ncol))
  })
})

test_that("3. 結果清掉（設定改了）：暫存檔刪掉，下載說「結果已經清除」", {
  dir <- withr::local_tempdir()
  paths <- r8m_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8m_up_df(paths))
    session$setInputs(tabs = "join", `join-by_vars` = "id", `join-method` = "full_join", `join-run` = 1)
    path <- join$result()$result$path
    expect_true(file.exists(path))
    session$setInputs(`join-method` = "inner_join")
    expect_null(join$result())
    expect_false(file.exists(path))
    r8m_expect_cleared(session, "join-download_csv")
    r8m_expect_cleared(session, "join-download_codebook")
    # 再執行一次：同一個檔名又有了
    session$setInputs(`join-run` = 2)
    expect_equal(join$result()$result$path, path)
    expect_true(file.exists(path))
    expect_gt(file.size(kit_test_download_file(session, "join-download_csv")), 0)
  })
})

test_that("4. 長/寬轉換與 kits 作答檔：結果存檔；kits 用 ④ 疊加的結果時從檔案讀", {
  dir <- withr::local_tempdir()
  paths <- r8m_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8m_up_df(paths))
    session$setInputs(tabs = "reshape", `reshape-file` = files$keys()[1], `reshape-direction` = "longer",
                      `reshape-longer-cols_mode` = "include", `reshape-longer-cols` = c("age_m", "emo1"),
                      `reshape-run` = 1)
    h <- reshape$result()$result
    r8m_expect_handle(h, 60L)
    f <- tempfile(fileext = ".csv")
    write_kit_csv(kit_read_result(h), f)
    expect_identical(file_bytes(kit_test_download_file(session, "reshape-download_csv")), file_bytes(f))
    expect_match(output[["reshape-preview_meta"]], "60")
  })

  # kits：prep 存檔；用 ④ 疊加的結果（暫存檔讀回來）也能轉換、下載
  readr::write_csv(tibble::tibble(id = 1:2, q1 = c(0, 1)), file.path(dir, "k1.csv"))
  readr::write_csv(tibble::tibble(id = 1:2, q1 = c(1, 2)), file.path(dir, "k2.csv"))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = kd_upload(file.path(dir, c("k1.csv", "k2.csv"))))
    session$setInputs(`stack-run` = 1)
    expect_s3_class(stack$result()$result, "kit_result")
    session$setInputs(`kitsdata-source` = "stack")
    session$setInputs(`kitsdata-tf` = list(key = "stack", kind = "wave_num"))
    ids <- function(field) paste0("kitsdata-cell_", field, "_stack__wave_num")
    do.call(session$setInputs, stats::setNames(list("A", "id"), ids(c("cohort", "subj_id"))))
    kd_click(session, "ok1")
    kd_pick(session, "q", "x")
    kd_click(session, "ok2")
    kd_click(session, "run")
    expect_s3_class(kitsdata$result()$prep, "kit_result")
    expect_null(kitsdata$result()$prep$head)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = "ccccddcic")
    expect_setequal(long$wave_m, c(1, 2))
    expect_equal(nrow(long), 4L)
    # 結果清掉：kits 的暫存檔也刪掉，下載說「結果已經清除」
    path <- kitsdata$result()$prep$path
    session$setInputs(`upload-label_f1` = "t1x")
    # 打字停下來才交給其他分頁（KIT_LABEL_DEBOUNCE_MS）
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_null(kitsdata$result())
    expect_false(file.exists(path))
    r8m_expect_cleared(session, "kitsdata-download_gz")
  })
})
