# 大學生對抗測試第五輪（B）：檔案順序倒過來（w3、w2、w1）時串接與疊加的提醒、
# codebook 標出疑似遺漏值代碼、流失選反又沒人流失時停下來、向後追蹤樣本的說明、
# ID 組合對不上的說法

r5_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：w1 20 人、w2 18 人、w3 15 人＋新來的 5 人；emo1 有 8888、9999
r5_write_waves <- function(dir) {
  people <- list(1:20, 1:18, c(1:15, 21:25))
  vapply(1:3, function(w) {
    k <- people[[w]]
    emo <- rep(1:5, length.out = length(k))
    emo[1:2] <- c(8888, 9999)
    df <- tibble::tibble(
      id = sprintf("K%04d", k),
      emo1 = haven::labelled(emo, c("從不" = 1, "總是" = 5, "不適用" = 8888, "未填答" = 9999),
                             label = "情緒題1")
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

test_that("1 順序判斷：看波次名稱，看不出先後時看檔名", {
  expect_null(wave_order_info(c("t1", "t2", "t3"), c("a.sav", "b.sav", "c.sav")))
  info <- wave_order_info(c("t3", "t2", "t1"), c("emo_w3.sav", "emo_w2.sav", "emo_w1.sav"))
  expect_equal(info$first, "t3（emo_w3.sav）")
  expect_equal(info$earliest, "t1（emo_w1.sav）")
  # 名稱看不出先後：看檔名
  info2 <- wave_order_info(c("pre", "post"), c("emo_w2.sav", "emo_w1.sav"))
  expect_equal(info2$earliest, "post（emo_w1.sav）")
  expect_null(wave_order_info(c("pre", "post"), c("a.sav", "b.sav")))
  expect_null(wave_order_info("t1", "a.sav"))
  txt <- wave_order_text(info, "left_join")
  expect_match(txt, "排在第一個的檔案是 t3（emo_w3.sav），不是最早的一波（最早是 t1（emo_w1.sav））")
  expect_match(txt, "只保留 t3（emo_w3.sav） 有的人")
  expect_match(txt, "「檔案上傳」")
  expect_match(wave_order_text(info, "stack"), "先放 t3（emo_w3.sav） 的橫列")
  expect_null(wave_order_text(NULL))
})

test_that("1 串接、疊加：第一個檔案不是最早的一波時，結果的提醒放最前面", {
  dfs <- list(tibble::tibble(id = 1:3, x = 1:3), tibble::tibble(id = 1:5, x = 1:5))
  # 第七輪起向後追蹤樣本會停下來（test-round7_b.R）；全樣本照樣黃色提醒
  out <- join_waves(dfs, c("w2.sav", "w1.sav"), c("t2", "t1"), "id", method = "full_join")
  expect_match(out$order_warning, "不是最早的一波")
  expect_identical(out$warnings[1], out$order_warning)
  ok <- join_waves(rev(dfs), c("w1.sav", "w2.sav"), c("t1", "t2"), "id")
  expect_null(ok$order_warning)
  expect_false(any(grepl("不是最早的一波", ok$warnings)))
  st <- stack_waves(dfs, c("w2.sav", "w1.sav"), c("t2", "t1"))
  expect_match(st$order_warning, "先放 t2")
  expect_null(stack_waves(rev(dfs), c("w1.sav", "w2.sav"), c("t1", "t2"))$order_warning)
})

test_that("1、4 依序加入 w3、w2、w1：串接頁執行前就黃色提醒，完成後也提醒並附連結", {
  dir <- withr::local_tempdir()
  paths <- r5_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5_up_df(rev(paths)))
    note <- output[["join-order_note"]]$html
    expect_match(note, "不是最早的一波")
    expect_match(note, "join-goto_upload_order")
    # 向後追蹤樣本第七輪起停下來（test-round7_b.R）；全樣本照樣黃色
    session$setInputs(`join-by_vars` = "id", `join-method` = "full_join")
    session$setInputs(`join-run` = 1)
    html <- output[["join-status"]]$html
    expect_match(html, "alert-warning")
    expect_match(html, "不是最早的一波")
    expect_match(html, "join-goto_upload_order_2")
    # 疊加也一樣
    expect_match(output[["stack-order_note"]]$html, "先放 t3")
    session$setInputs(`stack-run` = 1)
    st <- output[["stack-status"]]$html
    expect_match(st, "alert-warning")
    expect_match(st, "stack-goto_upload_order_2")
  })
})

test_that("4 向後追蹤樣本的說明：說排在第一個的檔案，有檔案時寫出是哪一個", {
  plain <- kit_join_method_plain()
  expect_false(any(grepl("第一波次", plain)))
  # 預設改成全樣本（v1.0.4）後，向後追蹤樣本不一定排第一個：照值找
  i <- match("left_join", KIT_JOIN_METHODS)
  expect_match(plain[i], "只保留排在第一個的檔案有出席的人")
  named <- kit_join_method_plain("t3：emo_w3.sav")
  expect_match(named[i], "排在第一個的檔案（目前是 t3：emo_w3.sav）有出席的人", fixed = TRUE)
  expect_equal(named[-i], plain[-i])
})

test_that("5 ID 組合對不上：說「有 3 個 id 在結果中各出現不只一個橫列」", {
  base <- tibble::tibble(id = sprintf("K%03d", 1:20), sex = rep(1:2, 10))
  follow <- tibble::tibble(id = sprintf("K%03d", 1:16), sex = rep(1:2, 8))
  follow$sex[1:3] <- 3L - follow$sex[1:3]
  out <- join_waves(list(base, follow), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"),
                    method = "full_join")
  expect_true(any(grepl("有 3 人（id 相同）在結果中各出現不只一個橫列", out$warnings)))
  expect_false(any(grepl("同一個 id", out$warnings)))
})

test_that("3 流失：選反、後期比較多人、又沒有人流失時停下來", {
  base <- tibble::tibble(id = 1:10)
  follow <- tibble::tibble(id = 1:20)
  reason <- attrition_reversed_reason(c("t1", "t2", "t3"), c(3L, 1L))
  expect_error(
    build_attrition(base, follow, "id", wave_labels = c("t3", "t1"), order_reversed = reason),
    "對調"
  )
  err <- tryCatch(build_attrition(base, follow, "id", wave_labels = c("t3", "t1"), order_reversed = reason),
                  error = function(e) conditionMessage(e))
  expect_match(err, "是不是選反了")
  expect_match(err, "例如 t1")
  # 只有人數的線索（順序看起來沒反）：照舊只提醒
  out <- build_attrition(base, follow, "id")
  expect_true(any(grepl("選反", out$warnings)))
  # 順序反了但有人流失：第六輪起也停下來（看名稱得出的選反，算到的不是流失）
  expect_error(build_attrition(base, tibble::tibble(id = 2:30), "id", order_reversed = reason), "對調")
})

test_that("3 流失頁：t3 → t1（後期多、沒人流失）時狀態是停下來，不能下載", {
  dir <- withr::local_tempdir()
  paths <- r5_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r5_up_df(paths))
    # w1 20 人當後期、w3 20 人：人數一樣不算「後期比較多」；改用 w2（18 人）當前期、w1 當後期
    session$setInputs(`attrition-baseline` = "f2", `attrition-followup` = "f1",
                      `attrition-id_vars` = "id")
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    expect_match(html, "alert-danger")
    expect_match(html, "對調")
  })
})

test_that("2 codebook：沒做遺漏值處理時，標出 8888、9999 這類疑似遺漏值代碼", {
  df <- tibble::tibble(
    id = c(1, 2, 9999),
    emo1 = haven::labelled(c(1, 9999, 9999), c("從不" = 1, "未填答" = 9999)),
    emo2 = c(1, 8888, 3),
    emo3 = haven::labelled(c(1, 98, 2), c("從不" = 1, "跳答" = 98)),
    ok = c(1, 2, 3),
    txt = c("a", "b", "c")
  )
  cb <- codebook_table(df)
  col <- cb[["疑似遺漏值代碼"]]
  names(col) <- cb[["欄位"]]
  expect_equal(unname(col["id"]), "")
  expect_equal(unname(col["emo1"]), "9999 未填答（2 格）：目前算成有效值")
  expect_equal(unname(col["emo2"]), "8888（1 格）：目前算成有效值")
  expect_match(col["emo3"], "98 跳答（1 格）")
  expect_equal(unname(col["ok"]), "")
  expect_equal(unname(col["txt"]), "")
  # SPSS 使用者自訂遺漏值已經不算有效：不標
  spss <- tibble::tibble(x = haven::labelled_spss(c(1, 9999), c("未填答" = 9999), na_values = 9999))
  expect_equal(codebook_table(spss)[["疑似遺漏值代碼"]], "")
})
