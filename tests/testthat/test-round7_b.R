# 大學生對抗測試第七輪（B）：流失一次標好幾個後期、codebook 的「有來但沒填」和遺漏值代碼、
# 同一個檔上傳兩次時停下來、「沒有納入」拆成沒來和 ID 組合對不上、中文波次名稱的流失直欄名稱、
# 向後追蹤樣本順序反了時停下來、「ID 組合」的單位

r7_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：w1 20 人、w2 15 人（16～20 沒來）、w3 1～12 和 16～20（13～15 沒來、16～20 回來）
r7_write_waves <- function(dir, order = 1:3) {
  people <- list(1:20, 1:15, c(1:12, 16:20))
  paths <- vapply(1:3, function(w) {
    k <- people[[w]]
    emo <- rep(1:5, length.out = length(k))
    emo[1] <- NA
    df <- tibble::tibble(id = k, emo1 = emo)
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
  paths[order]
}

# 模組單獨測試用的 files、working（duplicates 可以不給：上傳那邊還沒加的時候）
r7_args <- function(dfs, dups = NULL, labels = sprintf("t%d", seq_along(dfs)),
                    names = sprintf("emo_w%d.sav", seq_along(dfs)), source = "raw") {
  f <- list(
    keys = shiny::reactive(sprintf("f%d", seq_along(dfs))),
    names = shiny::reactive(names),
    labels = shiny::reactive(labels),
    data = shiny::reactive(dfs),
    encodings = shiny::reactive(rep("UTF-8", length(dfs)))
  )
  if (!is.null(dups)) f$duplicates <- shiny::reactive(dups)
  list(files = f, goto = function(tab) NULL, working = list(
    data = f$data, source = shiny::reactive(source), code_cells = shiny::reactive(0L)
  ))
}

r7_three <- function() {
  list(
    tibble::tibble(id = 1:20, emo1 = 1:20),
    tibble::tibble(id = 1:15, emo1 = 1:15),
    tibble::tibble(id = c(1:12, 16:20), emo1 = 1:17)
  )
}

test_that("1 流失：後期一次選 t2、t3，前期加上 attrition_t2、attrition_t3，人數分開列", {
  dfs <- r7_three()
  out <- build_attrition_waves(
    dfs[[1]], dfs[2:3], "id",
    flag_names = attrition_flag_names(c("t2", "t3"), 2:3),
    wave_labels = c("t1", "t2", "t3"), follow_shown = c("t2（a）", "t3（b）")
  )
  expect_identical(out$flag_cols, c("attrition_t2", "attrition_t3"))
  expect_equal(nrow(out$result), 20)
  expect_equal(sum(out$result$attrition_t2 == 1), 5)
  expect_equal(sum(out$result$attrition_t3 == 1), 3)
  expect_equal(attr(out$result$attrition_t3, "label"), "t1 到 t3 是否流失")
  expect_named(out$summary, c("項目", "attrition_t2", "attrition_t3"))
  expect_equal(out$summary$attrition_t3[out$summary$項目 == "流失（= 1）"], 3)
  expect_equal(out$waves$n_lost, c(5, 3))
  # 只有一個後期：和 build_attrition() 一樣
  one <- build_attrition_waves(dfs[[1]], dfs[2], "id", flag_names = "attrition_t2")
  expect_identical(one$flag_cols, "attrition_t2")
  expect_identical(one$summary, build_attrition(dfs[[1]], dfs[[2]], "id", flag_name = "attrition_t2")$summary)
  # 後期的 ID 直欄名稱不一樣、卻只給一組：說是哪個後期沒有（第十輪起每個後期可以各選自己的 ID）
  odd <- list(dfs[[2]], dplyr::rename(dfs[[3]], w3id = id))
  err <- tryCatch(build_attrition_waves(dfs[[1]], odd, "id", follow_shown = c("t2", "t3")),
                  error = function(e) conditionMessage(e))
  expect_match(err, "後期 t3 沒有 id 直欄")
  expect_match(err, "請重新選 ID 直欄")
})

test_that("1 流失頁：選 t2、t3 一次執行，狀態框、下載、程式碼都有兩個流失直欄", {
  dir <- withr::local_tempdir()
  paths <- r7_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7_up_df(paths))
    session$setInputs(`attrition-baseline` = "f1", `attrition-followup` = c("f2", "f3"),
                      `attrition-id_vars` = "id")
    expect_match(output[["attrition-id_check"]]$html, "後期 t3")
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    expect_match(html, "attrition_t2：留存 15 人、流失 5 人；attrition_t3：留存 17 人、流失 3 人")
    expect_no_match(html, "alert-danger")
    expect_match(output[["attrition-summary"]], "attrition_t3")
    csv <- readr::read_csv(kit_test_download_file(session, "attrition-download_csv"),
                           show_col_types = FALSE)
    expect_true(all(c("attrition_t2", "attrition_t3") %in% names(csv)))
    expect_equal(nrow(csv), 20)
    code <- output[["attrition-code"]]$html
    expect_match(code, "attrition_df &lt;- attrition_df")
    expect_match(code, "attrition_t3")
    # 只選一個後期：和以前一樣
    session$setInputs(`attrition-followup` = "f3")
    session$setInputs(`attrition-run` = 2)
    expect_match(output[["attrition-status"]]$html, "留存 17 人、流失 3 人")
  })
})

test_that("1 流失頁說明：三波一次選 t2、t3，不要把流失檔再上傳去串接", {
  html <- as.character(mod_attrition_ui("attrition"))
  expect_match(html, "後期一次選 t2、t3")
  expect_match(html, "不要把下載的流失檔再上傳去串接")
  expect_no_match(html, "再跑一次")
  expect_no_match(html, "用 ID 接起來")
  expect_match(html, "可多選")
})

test_that("1 流失程式碼：好幾個後期一段一段加直欄", {
  f <- code_files(c("w1.sav", "w2.sav", "w3.sav"), c("t1", "t2", "t3"),
                  list("id", "id", "id"))
  code <- code_attrition(f, 1L, 2:3, "id", flag_name = c("attrition_t2", "attrition_t3"))
  tidy <- paste(code$tidy, collapse = "\n")
  expect_match(tidy, "attrition_df <- data_1 |>", fixed = TRUE)
  expect_match(tidy, "attrition_df <- attrition_df |>", fixed = TRUE)
  expect_match(tidy, "count(attrition_df, attrition_t3)", fixed = TRUE)
  base <- paste(code$base, collapse = "\n")
  expect_equal(lengths(regmatches(base, gregexpr("attrition_df <- data_1", base, fixed = TRUE))), 1)
  expect_match(base, "attrition_df[[\"attrition_t3\"]] <- flag", fixed = TRUE)
  # 一個後期：和以前一樣
  single <- code_attrition(f, 1L, 2L, "id", flag_name = "attrition_t2")
  expect_no_match(paste(single$tidy, collapse = "\n"), "attrition_df <- attrition_df")
})

test_that("2 codebook：原始資料把遺漏值代碼另外數，處理後說明代碼算在「沒填」", {
  w1 <- tibble::tibble(id = 1:5, emo = haven::labelled(c(1, 9999, NA, 8888, 5),
                                                      c("從不" = 1, "不適用" = 8888, "未填答" = 9999)))
  w2 <- tibble::tibble(id = 1:3, emo = haven::labelled(c(9999, 2, NA), c("從不" = 1, "未填答" = 9999)))
  out <- join_waves(list(w1, w2), c("w1.sav", "w2.sav"), c("t1", "t2"), "id", method = "left_join")
  codes <- c(8888, 9999)
  kw <- c("不適用", "未填答")
  cb <- codebook_table(out$result, codes = codes, keywords = kw)
  expect_true("其中有來但沒填（不含代碼）" %in% names(cb))
  expect_false("其中有來但沒填" %in% names(cb))
  row1 <- cb[cb$欄位 == "emo_t1", ]
  expect_equal(row1[["其中有來但沒填（不含代碼）"]], 1L)
  expect_equal(row1[["有來但填遺漏值代碼（目前算成有效值）"]], 2L)
  expect_match(row1[["疑似遺漏值代碼"]], "目前算成有效值")
  row2 <- cb[cb$欄位 == "emo_t2", ]
  expect_equal(row2[["其中這一波沒來"]], 2L)
  expect_equal(row2[["有來但填遺漏值代碼（目前算成有效值）"]], 1L)
  expect_true(is.na(cb[cb$欄位 == "id", ][["有來但填遺漏值代碼（目前算成有效值）"]]))
  # 遺漏值處理過（代碼已換成空白）：欄名說明代碼（含不適用）算在這裡，沒有代碼那一欄
  done <- out$result
  done$emo_t1 <- haven::zap_labels(done$emo_t1)
  done$emo_t1[done$emo_t1 > 100] <- NA
  done$emo_t2 <- haven::zap_labels(done$emo_t2)
  done$emo_t2[done$emo_t2 > 100] <- NA
  attr(done, "kit_na_processed") <- TRUE
  cb2 <- codebook_table(done, codes = codes, keywords = kw)
  col <- "其中有來但沒填（含換成空白的代碼，例如不適用）"
  expect_true(col %in% names(cb2))
  expect_equal(cb2[cb2$欄位 == "emo_t1", ][[col]], 3L)
  expect_false(any(grepl("有來但填遺漏值代碼", names(cb2))))
  # 沒有代碼、也沒標處理過：照舊
  plain <- join_waves(list(tibble::tibble(id = 1:3, x = c(1, NA, 3)), tibble::tibble(id = 1:2, x = 1:2)),
                      c("a", "b"), c("t1", "t2"), "id")
  expect_true("其中有來但沒填" %in% names(codebook_table(plain$result, codes = codes, keywords = kw)))
})

test_that("2 串接頁：用遺漏值處理後的資料時，結果標上 kit_na_processed", {
  dfs <- r7_three()[1:2]
  shiny::testServer(mod_join_server, args = r7_args(dfs, source = "na"), {
    session$setInputs(id_per_file = FALSE, by_vars = "id", method = "full_join")
    session$setInputs(run = 1)
    expect_true(isTRUE(attr(kit_read_result(tab$result()$result), "kit_na_processed")))
  })
})

test_that("3 同一個檔上傳兩次：串接、疊加、流失都停下來，附到「檔案上傳」的連結", {
  dfs <- r7_three()[c(1, 1, 2)]
  dups <- "emo_w1.sav 上傳了兩次（第 1 個和第 2 個）。"
  shiny::testServer(mod_join_server, args = r7_args(dfs, dups = dups), {
    expect_match(output$order_note$html, "內容完全相同")
    expect_match(output$order_note$html, "goto_upload_dup")
    session$setInputs(id_per_file = FALSE, by_vars = "id", method = "full_join")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_match(html, "alert-danger")
    expect_match(html, "第 1 個 emo_w1.sav 和第 2 個 emo_w2.sav")
    expect_no_match(html, "。）")
    expect_match(html, "goto_upload_status")
    expect_null(tab$result())
  })
  shiny::testServer(mod_stack_server, args = r7_args(dfs, dups = dups), {
    expect_match(output$order_note$html, "內容完全相同")
    session$setInputs(run = 1)
    expect_match(output$status$html, "alert-danger")
    expect_match(output$status$html, "移除重複")
  })
  shiny::testServer(mod_attrition_server, args = r7_args(dfs, dups = dups), {
    expect_match(output$order_check$html, "內容完全相同")
    session$setInputs(baseline = "f1", followup = "f2", id_vars = "id")
    session$setInputs(run = 1)
    expect_match(output$status$html, "alert-danger")
    expect_match(output$status$html, "goto_upload_status")
  })
  # 沒有重複、或 files 還沒有 duplicates：照常執行
  shiny::testServer(mod_stack_server, args = r7_args(r7_three()[1:2], dups = character(0)), {
    session$setInputs(run = 1)
    expect_match(output$status$html, "疊加完成")
  })
  shiny::testServer(mod_stack_server, args = r7_args(r7_three()[1:2]), {
    session$setInputs(run = 1)
    expect_match(output$status$html, "疊加完成")
  })
  expect_identical(upload_duplicates(list()), character(0))
})

test_that("3 同一個檔上傳兩次（整個 app）：有 files$duplicates 時串接停下來", {
  dir <- withr::local_tempdir()
  paths <- r7_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7_up_df(paths[c(1, 1, 2)]))
    note <- output[["join-order_note"]]$html
    skip_if_not(grepl("內容完全相同", note), "檔案上傳還沒有 files$duplicates")
    session$setInputs(`join-by_vars` = "id", `join-method` = "full_join")
    session$setInputs(`join-run` = 1)
    expect_match(output[["join-status"]]$html, "alert-danger")
  })
})

test_that("4 ID 組合對不上：「沒有納入」拆成其他波沒來和 ID 組合對不上", {
  a <- tibble::tibble(id = 1:20, sex = rep(1:2, 10))
  b <- a[1:15, ]
  b$sex[1:3] <- 3 - b$sex[1:3]
  inner <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"),
                      method = "inner_join")
  p <- inner$people
  # 好幾個 ID 直欄：單位是 ID 組合（第八輪）
  expect_named(p, c("檔案", "ID 組合數", "結果中有資料", "結果中這一波空白",
                    "沒有納入：其他波沒來", "沒有納入：ID 組合對不上"))
  # t1：16～20 沒來 5 人，1～3 sex 不一樣 3 人
  expect_equal(p[["沒有納入：其他波沒來"]], c(5L, 0L))
  expect_equal(p[["沒有納入：ID 組合對不上"]], c(3L, 3L))
  left <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"), method = "left_join")
  expect_equal(left$people[["沒有納入：ID 組合對不上"]], c(0L, 3L))
  expect_equal(left$people[["沒有納入：其他波沒來"]], c(0L, 0L))
  # 只選 id：照舊一欄
  expect_true("沒有納入" %in% names(join_waves(list(a, b), c("a", "b"), c("t1", "t2"), "id")$people))
})

test_that("5 中文波次名稱：流失直欄用波次的數字（attrition_3），不會都叫 attrition", {
  expect_identical(attrition_flag_name("第三波"), "attrition_3")
  expect_identical(attrition_flag_name("第十二波"), "attrition_12")
  expect_identical(attrition_flag_name("t3"), "attrition_t3")
  expect_identical(attrition_flag_names(c("第二波", "第三波"), 2:3), c("attrition_2", "attrition_3"))
  # 看不出編號：用上傳順序
  expect_identical(attrition_flag_names(c("後測", "追蹤"), 2:3), c("attrition_2", "attrition_3"))
  base <- tibble::tibble(id = 1:4)
  out <- build_attrition(base, tibble::tibble(id = 1:3), "id",
                         flag_name = attrition_flag_name("第三波"),
                         wave_labels = c("第一波", "第三波"))
  expect_identical(out$flag_col, "attrition_3")
})

test_that("6 向後追蹤樣本、上傳順序反了（看名稱或檔名）：停下來；全勤、全樣本照樣黃色", {
  dfs <- list(tibble::tibble(id = 1:3, x = 1:3), tibble::tibble(id = 1:5, x = 1:5))
  err <- tryCatch(join_waves(dfs, c("w2.sav", "w1.sav"), c("t2", "t1"), "id", method = "left_join"), error = identity)
  expect_s3_class(err, "kit_wave_order")
  expect_match(conditionMessage(err), "不是最早的一波")
  expect_match(conditionMessage(err), "或改選「全樣本」")
  # 波次名稱看不出、看檔名
  err2 <- tryCatch(join_waves(dfs, c("emo_w2.sav", "emo_w1.sav"), c("a", "b"), "id", method = "left_join"), error = identity)
  expect_s3_class(err2, "kit_wave_order")
  expect_match(join_waves(dfs, c("w2.sav", "w1.sav"), c("t2", "t1"), "id", method = "inner_join")$order_warning,
               "不是最早的一波")
  dir <- withr::local_tempdir()
  paths <- r7_write_waves(dir, order = 3:1)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7_up_df(paths))
    session$setInputs(`join-by_vars` = "id", `join-method` = "left_join")
    expect_match(output[["join-order_note"]]$html, "執行會停下來")
    session$setInputs(`join-run` = 1)
    html <- output[["join-status"]]$html
    expect_match(html, "alert-danger")
    expect_match(html, "join-goto_upload_order_2")
    session$setInputs(`join-method` = "full_join")
    expect_no_match(output[["join-order_note"]]$html, "執行會停下來")
    session$setInputs(`join-run` = 2)
    expect_match(output[["join-status"]]$html, "alert-warning")
  })
})

test_that("7 ID 多選：提醒和摘要都用「ID 組合」", {
  a <- tibble::tibble(id = 1:20, sex = rep(1:2, 10))
  b <- a[1:15, ]
  b$sex[1:3] <- 3 - b$sex[1:3]
  out <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"),
                    method = "inner_join")
  w <- out$warnings[grepl("只用 id 時有", out$warnings)]
  expect_match(w, "加上 sex 後只剩 12 個 ID 組合")
  expect_no_match(w, "只剩 12 人")
  expect_match(out$summary[1], "共有 12 個 ID 組合")
})
