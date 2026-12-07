# 第十六輪：流失樣本的預設前期、後期照目前的檔案順序；照檔名排順序改了名稱時跳出提醒

r16_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r16_waves <- function(dir, names) {
  vapply(seq_along(names), function(i) {
    p <- file.path(dir, names[i])
    haven::write_sav(data.frame(id = 1:5, s = i), p)
    p
  }, character(1))
}

test_that("流失樣本：還是預設值時，排順序後前期、後期跟著目前的順序；自己選過的保留", {
  dir <- withr::local_tempdir()
  paths <- r16_waves(dir, c("emo_w3.sav", "emo_w1.sav", "emo_w2.sav"))
  picked <- list()
  local_mocked_bindings(
    updateSelectInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL) {
      if (identical(inputId, "baseline")) picked$base <<- selected
    },
    updateSelectizeInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) {
      if (identical(inputId, "followup")) picked$follow <<- selected
    },
    .package = "shiny"
  )
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r16_up_df(paths))
    keys <- files$keys()
    nm <- stats::setNames(files$names(), keys)
    # 上傳順序 w3、w1、w2：預設前期是第一個（w3）、後期是下一個（w1）
    expect_equal(unname(nm[picked$base]), "emo_w3.sav")
    expect_equal(unname(nm[picked$follow]), "emo_w1.sav")
    # 瀏覽器會把預設值傳回來
    session$setInputs(`attrition-baseline` = picked$base, `attrition-followup` = picked$follow)
    session$setInputs(`upload-sort_by_name` = 1)
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(files$names(), c("emo_w1.sav", "emo_w2.sav", "emo_w3.sav"))
    expect_equal(unname(nm[picked$base]), "emo_w1.sav")
    expect_equal(unname(nm[picked$follow]), "emo_w2.sav")
    # 使用者自己選 w2 → w3：再排一次也不動
    session$setInputs(`attrition-baseline` = keys[nm == "emo_w2.sav"], `attrition-followup` = keys[nm == "emo_w3.sav"])
    do.call(session$setInputs, stats::setNames(list(1), paste0("upload-down_", keys[nm == "emo_w1.sav"])))
    expect_equal(unname(nm[picked$base]), "emo_w2.sav")
    expect_equal(unname(nm[picked$follow]), "emo_w3.sav")
  })
})

test_that("照檔名排順序：自己打的名稱（t9、前測）一律不改；自動取的照檔名排", {
  dir <- withr::local_tempdir()
  paths <- r16_waves(dir, c("emo_w2.sav", "emo_w1.sav", "emo_w3.sav"))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r16_up_df(paths))
    keys <- files$keys()
    expect_equal(unname(files$labels()), c("t2", "t1", "t3"))
    # emo_w3 打成 t9：是使用者打的
    do.call(session$setInputs, stats::setNames(list("t9"), paste0("upload-label_", keys[3])))
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    html <- output[["upload-status"]]$html
    expect_match(html, "emo_w3.sav 的波次名稱是 t9，但檔名是第 3 波。是特意的就不用改", fixed = TRUE)
    # 順序不對，所以有按鈕；按了只排順序，t9 不改
    expect_match(html, "upload-sort_by_name")
    session$setInputs(`upload-sort_by_name` = 1)
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(files$names(), c("emo_w1.sav", "emo_w2.sav", "emo_w3.sav"))
    expect_equal(unname(files$labels()), c("t1", "t2", "t9"))
    # 只剩自己打的名稱對不上：不再出按鈕
    expect_no_match(output[["upload-status"]]$html, "upload-sort_by_name")
    do.call(session$setInputs, stats::setNames(list("前測"), paste0("upload-label_", keys[2])))
    session$setInputs(`upload-sort_by_name` = 2)
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(unname(files$labels()), c("前測", "t2", "t9"))
  })
})

test_that("wave_order_problems：自己打的名稱對不上只提醒，不算要按按鈕", {
  p <- wave_order_problems(c("w1.csv", "w2.csv"), c("t9", "t2"), c(TRUE, FALSE))
  expect_match(p, "是特意的就不用改", fixed = TRUE)
  expect_false(isTRUE(attr(p, "sort")))
  expect_true(isTRUE(attr(wave_order_problems(c("w1.csv", "w2.csv"), c("t9", "t2")), "sort")))
  expect_true(isTRUE(attr(wave_order_problems(c("w2.csv", "w1.csv"), c("t2", "t1"), c(TRUE, TRUE)), "sort")))
})
