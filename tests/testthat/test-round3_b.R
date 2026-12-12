# 大學生對抗測試第三輪（B）：ID 多選時的說法與停下來、流失選反的事前提醒、
# 流失的 ID 檢查、不像 ID 的事前說法、不分波次直欄的提醒、測量水準、串接方法的選項

r3_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：t1 20 人、t2 16 人、t3 14 人。flip = 第 2、3 波 sex 登錄成相反的人數
r3_write_waves <- function(dir, flip = 0L, labels = c("t1", "t2", "t3")) {
  keep <- list(1:20, 1:16, 1:14)
  vapply(1:3, function(w) {
    k <- keep[[w]]
    sex <- rep(1:2, 10)[k]
    if (w > 1 && flip > 0) sex[seq_len(flip)] <- 3L - sex[seq_len(flip)]
    df <- tibble::tibble(
      id = sprintf("K%03d", k),
      sex = haven::labelled(sex, c("男" = 1, "女" = 2), label = "性別"),
      age_m = rep(c(30, 31), length.out = length(k)),
      emo1 = haven::labelled(((k + w) %% 5) + 1, c("從不" = 1, "總是" = 5), label = "情緒題1")
    )
    path <- file.path(dir, sprintf("emo_%s.sav", labels[w]))
    haven::write_sav(df, path)
    path
  }, character(1))
}

r3_dfs <- function(flip) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  lapply(r3_write_waves(dir, flip), haven::read_sav)
}

test_that("1 ID 選 id＋sex、少數人 sex 不同：說「ID 組合對不上」，不說「不在 t1」", {
  dfs <- r3_dfs(flip = 3)
  out <- join_waves(dfs, paste0(c("a", "b", "c"), ".sav"), c("t1", "t2", "t3"), c("id", "sex"),
                   method = "left_join")
  text <- paste(out$summary, collapse = "")
  expect_match(text, "ID 組合和 t1（a.sav） 對不上")
  expect_no_match(text, "人不在 t1")
  expect_true("沒有納入：ID 組合對不上" %in% names(out$people))
  expect_true(any(grepl("只用 id 時有 14 人", out$warnings)))
  inner <- join_waves(dfs, c("a", "b", "c"), c("t1", "t2", "t3"), c("id", "sex"), method = "inner_join")
  expect_match(paste(inner$summary, collapse = ""), "ID 組合對不上")
  # 只選 id：照原本的說法
  plain <- join_waves(dfs, c("a", "b", "c"), c("t1", "t2", "t3"), "id")
  expect_true("沒有納入" %in% names(plain$people))
})

test_that("2 ID 多選的欄讓配得起來的人少了一半以上：串接與流失都停下來", {
  dfs <- r3_dfs(flip = 10)
  err <- tryCatch(
    join_waves(dfs, c("a", "b", "c"), c("t1", "t2", "t3"), c("id", "sex")),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "不到一半")
  expect_match(err, "請只選 id 當 ID")
  err2 <- tryCatch(build_attrition(dfs[[1]], dfs[[2]], c("id", "sex")), error = function(e) conditionMessage(e))
  expect_match(err2, "不到一半")
  # 少一些（不到一半）只是黃色提醒
  ok <- build_attrition(dfs[[1]], r3_dfs(flip = 3)[[2]], c("id", "sex"))
  expect_true(any(grepl("只用 id 時有", ok$warnings)))
})

test_that("2 畫面上：id＋sex 大量對不上時是【停下來】，下載不能按", {
  dir <- withr::local_tempdir()
  paths <- r3_write_waves(dir, flip = 10)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3_up_df(paths))
    session$setInputs(`join-by_vars` = c("id", "sex"), `join-method` = "left_join",
                      `join-keys_as_text` = TRUE)
    expect_match(output[["join-id_check"]]$html, "執行時會停下來")
    session$setInputs(`join-run` = 1)
    html <- output[["join-status"]]$html
    expect_match(html, "停下來")
    expect_match(html, "不到一半")
    expect_match(output[["join-downloads"]]$html, "disabled")
    session$setInputs(`attrition-baseline` = "f1", `attrition-followup` = "f2",
                      `attrition-id_vars` = c("id", "sex"))
    session$setInputs(`attrition-run` = 1)
    expect_match(output[["attrition-status"]]$html, "不到一半")
  })
})

test_that("3 流失選反：選的時候就提醒，波次名稱看得出先後時看名稱", {
  expect_null(attrition_reversed_reason(c("t1", "t2", "t3"), c(1L, 3L)))
  expect_match(attrition_reversed_reason(c("t1", "t2", "t3"), c(3L, 1L)), "後期樣本（t1）的波次排在前期樣本（t3）前面")
  # 上傳順序和名稱不一樣時看名稱
  expect_null(attrition_reversed_reason(c("w3", "w1"), c(2L, 1L)))
  expect_match(attrition_reversed_reason(c("w3", "w1"), c(1L, 2L)), "w1")
  expect_null(attrition_reversed_reason(c("2019", "2020"), c(1L, 2L)))
  # 看不出先後時看上傳順序
  expect_identical(wave_label_numbers(c("pre", "post")), NULL)
  expect_match(attrition_reversed_reason(c("pre", "post"), c(2L, 1L)), "上傳順序")
  expect_null(attrition_reversed_reason(c("pre", "post"), c(1L, 2L)))

  dir <- withr::local_tempdir()
  paths <- r3_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3_up_df(paths))
    session$setInputs(`attrition-baseline` = "f3", `attrition-followup` = "f1")
    html <- output[["attrition-order_check"]]$html
    expect_match(html, "是不是選反了")
    expect_match(html, "波次排在前期樣本")
    session$setInputs(`attrition-baseline` = "f1", `attrition-followup` = "f3")
    expect_true(is.null(output[["attrition-order_check"]]) ||
                  !grepl("選反", output[["attrition-order_check"]]$html))
  })
})

test_that("4 流失樣本執行前也有 ID 檢查表；5 選到月齡時事前就說「不像 ID」", {
  dir <- withr::local_tempdir()
  paths <- r3_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3_up_df(paths))
    session$setInputs(`attrition-baseline` = "f1", `attrition-followup` = "f2",
                      `attrition-id_vars` = "id")
    html <- output[["attrition-id_check"]]$html
    expect_match(html, "各檔的 ID 都不重複")
    expect_match(html, "不重複ID數")
    session$setInputs(`attrition-id_vars` = "age_m")
    html <- output[["attrition-id_check"]]$html
    expect_match(html, "看起來不像 ID")
    expect_match(html, "前期的 age_m 有 20 橫列，卻只有 2 種值")
    session$setInputs(`join-by_vars` = "age_m", `join-method` = "left_join")
    html <- output[["join-id_check"]]$html
    expect_match(html, "看起來不像 ID")
    expect_no_match(html, "有檔案的 ID 重複")
    session$setInputs(`join-run` = 1)
    expect_match(output[["join-status"]]$html, "看起來不是用來辨識每個人的 ID")
  })
})

test_that("6 不分波次的直欄各波不一樣時，列出沒留下的直欄並建議取消勾選", {
  dfs <- r3_dfs(flip = 0)
  out <- join_waves(dfs, c("a", "b", "c"), c("t1", "t2", "t3"), "id", constant_cols = "emo1")
  w <- paste(out$warnings, collapse = "")
  expect_match(w, "emo1_t2、emo1_t3 和最早那一波不一樣的值沒有留在結果裡")
  expect_match(w, "取消勾選")
})

test_that("7 測量水準：二分的數值標籤代碼是名義，流失直欄名義，波次次序", {
  x <- haven::labelled(c(1, 2, 1), c("男" = 1, "女" = 2))
  attr(x, "measure") <- "scale"
  expect_identical(col_measure_out(x), "nominal")
  likert <- haven::labelled(c(1, 2, 3, 4, 5), c("從不" = 1, "總是" = 5))
  attr(likert, "measure") <- "scale"
  expect_identical(col_measure_out(likert), "scale")
  expect_true(is.na(col_measure_out(c(1.5, 2))))

  dfs <- r3_dfs(flip = 0)
  a <- build_attrition(dfs[[1]], dfs[[2]], "id", flag_name = "attrition_t2")
  cb <- codebook_table(a$result)
  measure <- stats::setNames(cb[["測量水準"]], cb[["欄位"]])
  expect_identical(measure[["sex"]], "名義")
  expect_identical(measure[["attrition_t2"]], "名義")
  s <- stack_waves(dfs, c("a", "b", "c"), c("t1", "t2", "t3"))
  cb2 <- codebook_table(s$result)
  expect_identical(cb2[["測量水準"]][cb2[["欄位"]] == "wave"], "次序")

  sav <- withr::local_tempfile(fileext = ".sav")
  write_kit_sav(a$result, sav)
  m <- sav_read_measures(sav)
  expect_identical(m[["sex"]], "nominal")
  expect_identical(m[["attrition_t2"]], "nominal")
  sav2 <- withr::local_tempfile(fileext = ".sav")
  write_kit_sav(s$result, sav2)
  expect_identical(sav_read_measures(sav2)[["wave"]], "ordinal")
})

test_that("8 「要保留哪些人」的選項只寫白話；技術名稱在程式碼註解", {
  ui <- as.character(mod_join_ui("join"))
  expect_match(ui, "向後追蹤樣本")
  # 選項只寫白話。頁首圖解（v1.1.6）刻意標出 full/left/inner join，所以只看選項本身
  choices <- kit_join_method_plain()
  expect_length(choices, 3)
  expect_false(any(grepl("join", choices, fixed = TRUE)))
  for (ch in choices) expect_match(ui, ch, fixed = TRUE)
  expect_identical(kit_join_method_short("inner_join"), "全勤樣本")
  f <- code_files(c("a.sav", "b.sav"), c("t1", "t2"))
  code <- code_join(f, "id", "full_join")$tidy
  expect_match(code, "「全樣本」就是 full_join()", fixed = TRUE)
})
