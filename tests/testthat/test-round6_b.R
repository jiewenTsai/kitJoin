# 大學生對抗測試第六輪（B）：流失選反（前期 t3、後期 t2）一律停下來、全勤樣本的單位、
# codebook 把遺漏拆成「這一波沒來」和「有來但沒填」、三波怎麼標兩次流失

r6_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：w1 20 人、w2 15 人（16～20 沒來）、w3 1～12 和 16～20（13～15 沒來、16～20 回來）
r6_write_waves <- function(dir, order = 1:3) {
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

test_that("1 選反：名稱看得出（t3 → t2）就算有人「流失」也停下來", {
  reason <- attrition_reversed_reason(c("t3", "t2", "t1"), c(1L, 2L))
  expect_true(attrition_reversed_sure(reason))
  base <- tibble::tibble(id = c(1:12, 16:20))
  follow <- tibble::tibble(id = 1:15)
  err <- tryCatch(build_attrition(base, follow, "id", wave_labels = c("t3", "t2"), order_reversed = reason),
                  error = function(e) conditionMessage(e))
  expect_match(err, "是不是選反了")
  expect_match(err, "不是流失")
  expect_match(err, "對調")
  # 上傳順序的線索不夠：照舊只提醒
  order_only <- attrition_reversed_reason(c("pre", "post"), c(2L, 1L))
  expect_false(attrition_reversed_sure(order_only))
  out <- build_attrition(base, follow, "id", order_reversed = order_only)
  expect_true(any(grepl("選反", out$warnings)))
  expect_false(attrition_reversed_sure(TRUE))
})

test_that("1 選反：名稱看不出時看檔名；同一波、同一個檔不算選反", {
  r <- attrition_reversed_reason(c("pre", "post"), c(1L, 2L), c("emo_w3.sav", "emo_w2.sav"))
  expect_true(attrition_reversed_sure(r))
  expect_match(r, "emo_w2.sav")
  expect_null(attrition_reversed_reason(c("pre", "post"), c(1L, 2L), c("emo_w1.sav", "emo_w2.sav")))
  # 同一個檔上傳兩次：名稱一樣、檔名一樣
  expect_null(attrition_reversed_reason(c("t1", "t1"), c(2L, 1L)))
  expect_null(attrition_reversed_reason(c("t1", "T1", "t2"), c(2L, 1L)))
  expect_null(attrition_reversed_reason(c("", ""), c(2L, 1L), c("emo_w1.sav", "emo_w1.sav")))
  # 檔名編號一樣
  expect_null(attrition_reversed_reason(c("", ""), c(2L, 1L), c("a_w2.sav", "b_w2.sav")))
  # 名稱有重複、但這一對看得出先後
  r2 <- attrition_reversed_reason(c("t3", "t3", "t2"), c(1L, 3L))
  expect_true(attrition_reversed_sure(r2))
})

test_that("1 流失頁：上傳 w3、w2、w1，前期 t3、後期 t2 時停下來，不能下載", {
  dir <- withr::local_tempdir()
  paths <- r6_write_waves(dir, order = 3:1)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r6_up_df(paths))
    session$setInputs(`attrition-baseline` = "f1", `attrition-followup` = "f2",
                      `attrition-id_vars` = "id")
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    expect_match(html, "alert-danger")
    expect_match(html, "不是流失")
  })
})

test_that("2 全勤樣本：ID 選好幾個直欄時整句都用「ID 組合」", {
  a <- tibble::tibble(id = 1:10, sex = rep(1:2, 5), x = 1:10)
  b <- tibble::tibble(id = 1:8, sex = c(rep(1:2, 3), 2, 2), y = 1:8)
  out <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"),
                    method = "inner_join")
  s <- out$summary[1]
  expect_match(s, "共有 7 個 ID 組合在每個檔案都有資料")
  expect_match(s, "其他 4 個 ID 組合")
  expect_false(grepl("人在每個檔案", s))
  # 一個 ID 直欄：用「人」
  one <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), "id", method = "inner_join")
  expect_match(one$summary[1], "共有 8 人在每個檔案都有資料.*其他 2 人")
  # 向後追蹤樣本與全樣本也一樣
  left <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"),
                     method = "left_join")
  expect_match(left$summary[1], "10 個 ID 組合為準，其中 7 個 ID 組合每個檔案都有資料")
  full <- join_waves(list(a, b), c("a.sav", "b.sav"), c("t1", "t2"), c("id", "sex"),
                     method = "full_join")
  expect_match(full$summary[1], "11 個 ID 組合，全部保留；其中 7 個 ID 組合")
})

test_that("3 codebook：串接的結果把遺漏拆成「這一波沒來」和「有來但沒填」", {
  w1 <- tibble::tibble(id = 1:5, emo = c(1, 2, NA, 4, 5))
  w3 <- tibble::tibble(id = 1:3, emo = c(NA, 2, 3))
  out <- join_waves(list(w1, w3), c("w1.sav", "w3.sav"), c("t1", "t3"), "id", method = "left_join")
  cb <- codebook_table(out$result)
  row <- cb[cb[["欄位"]] == "emo_t3", ]
  expect_equal(row[["遺漏筆數"]], 3L)
  expect_equal(row[["其中這一波沒來"]], 2L)
  expect_equal(row[["其中有來但沒填"]], 1L)
  row1 <- cb[cb[["欄位"]] == "emo_t1", ]
  expect_equal(row1[["其中這一波沒來"]], 0L)
  expect_equal(row1[["其中有來但沒填"]], 1L)
  expect_true(is.na(cb[cb[["欄位"]] == "id", ][["其中這一波沒來"]]))
  # 下載前會把 ID 移到最前面：拆分照樣在
  cb2 <- codebook_table(reorder_key_first(out$result, "id"))
  expect_equal(cb2[cb2[["欄位"]] == "emo_t3", ][["其中這一波沒來"]], 2L)
  # 不是串接的結果、或沒有人缺席：沒有這兩欄
  expect_false("其中這一波沒來" %in% names(codebook_table(w1)))
  same <- join_waves(list(w1, w1), c("a.sav", "b.sav"), c("t1", "t2"), "id", method = "left_join")
  expect_false("其中這一波沒來" %in% names(codebook_table(same$result)))
})

test_that("4 流失頁說明：三波怎麼跑兩次再接起來", {
  html <- as.character(mod_attrition_ui("attrition"))
  expect_match(html, "attrition_t2、attrition_t3")
  expect_match(html, "橫向資料串接")
  expect_match(html, "全樣本")
})
