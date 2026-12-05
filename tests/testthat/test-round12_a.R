# 第十二輪：兩個追蹤檔倒著加入，照檔名排順序後波次名稱照新的順序編（t3、t4 不對調）；
# 一個一個加入時按鈕有作用；kits 領域衝突只給走得通的改法；1–9 建議列出全部大代碼

r12a_up_df <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

r12a_text <- function(x) {
  if (is.list(x)) x <- x$html
  paste(gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x))), collapse = " ")
}

r12a_fu_paths <- function(dir) {
  names <- c("emo_followup_2.sav", "emo_followup_1.sav", "emo_pre.sav", "emo_post.sav")
  vapply(seq_along(names), function(i) {
    path <- file.path(dir, names[i])
    haven::write_sav(data.frame(id = 1:5, score = i), path)
    path
  }, character(1))
}

test_that("sorted_wave_targets：同一個編號照順序往後編", {
  expect_equal(sorted_wave_targets(c(1L, 2L, 3L, 3L)), c(1, 2, 3, 4))
  expect_equal(sorted_wave_targets(c(1L, 3L, 3L)), c(1, 3, 4))
  expect_equal(sorted_wave_targets(c(1L, 2L, 3L)), c(1, 2, 3))
  expect_equal(sorted_wave_targets(c(1L, NA, 2L)), c(1, NA, 2))
  expect_equal(sorted_wave_targets(integer(0)), integer(0))
})

test_that("followup_2、followup_1、pre、post 一次加入：排好後名稱是 t1–t4，followup_1 是 t3", {
  dir <- withr::local_tempdir()
  paths <- r12a_fu_paths(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r12a_up_df(paths))
    session$setInputs(`upload-sort_by_name` = 1)
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(files$names(), c("emo_pre.sav", "emo_post.sav", "emo_followup_1.sav", "emo_followup_2.sav"))
    expect_equal(unname(files$labels()), c("t1", "t2", "t3", "t4"))
    expect_false(grepl("順序可能錯了", r12a_text(output[["upload-status"]])))
  })
})

test_that("一個一個加入 followup_2、followup_1、pre、post：按一次排順序，名稱照新的順序", {
  dir <- withr::local_tempdir()
  paths <- r12a_fu_paths(dir)
  shiny::testServer(kit_server, {
    for (p in paths) session$setInputs(`upload-files` = r12a_up_df(p))
    session$setInputs(`upload-sort_by_name` = 1)
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(files$names(), c("emo_pre.sav", "emo_post.sav", "emo_followup_1.sav", "emo_followup_2.sav"))
    expect_equal(unname(files$labels()), c("t1", "t2", "t3", "t4"))
    txt <- r12a_text(output[["upload-status"]])
    expect_false(grepl("的波次名稱是", txt, fixed = TRUE))
    # 疊加的 wave 欄照新的名稱
    session$setInputs(tabs = "stack")
    session$setInputs(`stack-run` = 1)
    out <- readr::read_csv(kit_test_download_file(session, "stack-download_csv"), show_col_types = FALSE)
    wave_col <- names(out)[vapply(out, function(x) all(as.character(x) %in% c("t1", "t2", "t3", "t4")), logical(1))][1]
    expect_false(is.na(wave_col))
    expect_equal(out$score[out[[wave_col]] == "t3"][1], 2)
    expect_equal(out$score[out[[wave_col]] == "t4"][1], 1)
  })
})

test_that("一般的 emo_w3、w1、w2 排順序照舊", {
  dir <- withr::local_tempdir()
  names <- c("emo_w3.sav", "emo_w1.sav", "emo_w2.sav")
  paths <- vapply(names, function(n) {
    p <- file.path(dir, n)
    haven::write_sav(data.frame(id = 1:3, s = 1), p)
    p
  }, character(1))
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r12a_up_df(unname(paths)))
    session$setInputs(`upload-sort_by_name` = 1)
    session$elapse(KIT_LABEL_DEBOUNCE_MS)
    expect_equal(files$names(), c("emo_w1.sav", "emo_w2.sav", "emo_w3.sav"))
    expect_equal(unname(files$labels()), c("t1", "t2", "t3"))
  })
})

test_that("kits 領域衝突的訊息只給第 3 步一起設領域這條路", {
  src <- c(deparse(body(kits_step3_checks)), deparse(body(kits_rename_problems)))
  txt <- paste(src, collapse = "\n")
  expect_false(grepl("\\u6e05\\u7a7a", txt, fixed = TRUE))
  expect_false(grepl("清空", txt, fixed = TRUE))
})
