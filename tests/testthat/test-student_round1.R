# 大學生對抗測試第一輪（0.11.4）：遺漏值代碼、ID 多選、流失欄名、舊錯誤訊息

up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：遺漏值代碼只寫在數值標籤（8888 不適用、9999 未填答），沒有設成 SPSS 自訂遺漏值
write_emo_waves <- function(dir, sex_changes = FALSE) {
  labs <- c("從不" = 1, "很少" = 2, "有時" = 3, "常常" = 4, "總是" = 5, "不適用" = 8888, "未填答" = 9999)
  ids <- sprintf("K%03d", 1:12)
  keep <- list(1:12, 1:10, c(1:8, 11))
  vapply(1:3, function(w) {
    k <- keep[[w]]
    sex <- rep(1:2, 6)[k]
    if (sex_changes && w == 2) sex[1:3] <- 3L - sex[1:3]
    df <- tibble::tibble(
      id = ids[k],
      sex = haven::labelled(sex, c("男" = 1, "女" = 2)),
      emo1 = haven::labelled(c(1, 2, 3, 9999, 5, 8888, 1, 2, 3, 4, 5, 1)[seq_along(k)], labs)
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

test_that("預設關鍵字找得到「未填答」，8888 不適用也一起找到", {
  kw <- parse_na_keywords(kit_na_label_keywords_default())
  x <- haven::labelled(c(1, 2, 9999, 8888), c("從不" = 1, "總是" = 5, "不適用" = 8888, "未填答" = 9999))
  expect_setequal(unname(label_na_codes_of(x, kw)), c(8888, 9999))
})

test_that("遺漏值處理一格都沒換時是黃色提醒，不是綠色完成", {
  dir <- withr::local_tempdir()
  paths <- write_emo_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up_df(paths))
    session$setInputs(`missing-na_mode` = "labels", `missing-keywords` = "找不到的字",
                      `missing-use_downstream` = TRUE)
    # 第七輪 A：列出檔案裡遺漏值代碼的標籤字
    expect_match(output[["missing-label_found"]]$html, "加進上面的關鍵字")
    expect_no_match(output[["missing-label_found"]]$html, "CSV 檔都沒有")
    session$setInputs(`missing-run` = 1)
    html <- output[["missing-status"]]$html
    expect_match(html, "沒有任何格子換成 NA")
    expect_no_match(html, "alert-success")
    expect_match(html, "alert-warning")
  })
})

test_that("沒有檔案時按執行的【停下來】，上傳檔案後就清掉", {
  dir <- withr::local_tempdir()
  paths <- write_emo_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`missing-run` = 1)
    expect_match(output[["missing-status"]]$html, "檔案上傳")
    session$setInputs(`upload-files` = up_df(paths))
    expect_false(grepl("請先到", output[["missing-status"]]$html %||% ""))
  })
})

test_that("沒處理遺漏值代碼就串接：下載區提醒，處理過就不提醒", {
  dir <- withr::local_tempdir()
  paths <- write_emo_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up_df(paths))
    session$setInputs(`join-by_vars` = "id", `join-method` = "left_join", `join-keys_as_text` = TRUE)
    session$setInputs(`join-run` = 1)
    expect_match(output[["join-downloads"]]$html, "格像遺漏值代碼")
    session$setInputs(`missing-na_mode` = "labels",
                      `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-use_downstream` = TRUE)
    session$setInputs(`missing-run` = 1)
    session$setInputs(`join-run` = 2)
    expect_no_match(output[["join-downloads"]]$html, "格像遺漏值代碼")
  })
})

test_that("上傳頁有遺漏值代碼時，不再說遺漏值處理是「選用」", {
  dir <- withr::local_tempdir()
  paths <- write_emo_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up_df(paths))
    html <- output[["upload-next_step"]]$html
    expect_match(html, "不處理的話它們會被當成一般數字")
    expect_no_match(html, "（選用）")
  })
})

test_that("ID 多選、第一欄自己就能分辨每個人而多加的欄讓人配不起來時提醒", {
  dfs <- list(
    tibble::tibble(id = c("a", "b", "c"), sex = c(1, 2, 1)),
    tibble::tibble(id = c("a", "b", "c"), sex = c(2, 2, 1))
  )
  w <- extra_key_warning(dfs, c("id", "sex"))
  expect_match(w, "只用 id 時有 3 人")
  expect_match(w, "只剩 2 個 ID 組合")
  dfs[[2]]$sex[1] <- 1
  expect_null(extra_key_warning(dfs, c("id", "sex")))
  expect_null(extra_key_warning(dfs, "id"))
  # 第一欄自己不唯一（真的要兩欄才分得出人）：不提醒
  dup <- list(tibble::tibble(id = c("a", "a"), w = 1:2), tibble::tibble(id = c("a", "a"), w = c(1L, 3L)))
  expect_null(extra_key_warning(dup, c("id", "w")))
})

test_that("串接與流失樣本：ID 選 id＋sex 而 sex 各波不一樣時是黃色提醒", {
  dir <- withr::local_tempdir()
  paths <- write_emo_waves(dir, sex_changes = TRUE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up_df(paths))
    session$setInputs(`join-by_vars` = c("id", "sex"), `join-method` = "left_join",
                      `join-keys_as_text` = TRUE)
    session$setInputs(`join-run` = 1)
    expect_match(output[["join-status"]]$html, "只用 id 時有")
  })
  base <- haven::read_sav(paths[1])
  follow <- haven::read_sav(paths[2])
  out <- build_attrition(base, follow, c("id", "sex"))
  expect_true(any(grepl("只用 id 時有", out$warnings)))
})

test_that("流失欄帶上後期的波次名稱", {
  expect_identical(attrition_flag_name("t3"), "attrition_t3")
  expect_identical(attrition_flag_name("第 2 波"), "attrition_2")
  expect_identical(attrition_flag_name(""), "attrition")
  expect_identical(attrition_flag_name(NULL), "attrition")
  out <- build_attrition(tibble::tibble(id = 1:3), tibble::tibble(id = 1:2), "id",
                         flag_name = "attrition_t2")
  expect_identical(out$flag_col, "attrition_t2")
  expect_equal(as.vector(unclass(out$result$attrition_t2)), c(0L, 0L, 1L))
  clash <- build_attrition(tibble::tibble(id = 1:3, attrition_t2 = 0), tibble::tibble(id = 1:2), "id",
                           flag_name = "attrition_t2")
  expect_identical(clash$flag_col, "kit_attrition_t2")
})

test_that("檔案格式轉換：SAV 裡的遺漏值代碼照原樣留著，但會提醒", {
  dir <- withr::local_tempdir()
  paths <- write_emo_waves(dir)
  out_dir <- withr::local_tempdir()
  res <- convert_file(paths[1], basename(paths[1]), "csv", out_dir)
  expect_gt(res$code_cells, 0)
  csv <- utils::read.csv(res$out_path)
  expect_true(9999 %in% csv$emo1)
})

test_that("ID 多選的提醒不看點選順序；流失欄沒有撞名時不說「已經有這一欄」", {
  dfs <- list(
    tibble::tibble(id = c("a", "b", "c"), sex = c(1, 2, 1)),
    tibble::tibble(id = c("a", "b", "c"), sex = c(2, 2, 1))
  )
  expect_match(extra_key_warning(dfs, c("sex", "id")), "只用 id 時有 3 人")
  out <- build_attrition(tibble::tibble(id = 1:3), tibble::tibble(id = 1:2), "id",
                         flag_name = "attrition_t2")
  expect_false(any(grepl("已經有", out$warnings)))
  clash <- build_attrition(tibble::tibble(id = 1:3, attrition_t2 = 0), tibble::tibble(id = 1:2), "id",
                           flag_name = "attrition_t2")
  expect_true(any(grepl("已經有 attrition_t2", clash$warnings)))
})

test_that("處理過遺漏值但沒勾往後傳：串接、疊加、流失、轉換都說「沒有勾選」，不說「請先處理」", {
  dir <- withr::local_tempdir()
  paths <- write_emo_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = up_df(paths))
    session$setInputs(`missing-na_mode` = "labels",
                      `missing-keywords` = kit_na_label_keywords_default(),
                      `missing-use_downstream` = FALSE)
    session$setInputs(`missing-run` = 1)
    for (page in c("join", "stack", "attrition", "reshape", "filter")) {
      html <- output[[paste0(page, "-source_note")]]$html
      expect_match(html, "沒有勾選", info = page)
      expect_no_match(html, "請先", info = page)
    }
  })
})
