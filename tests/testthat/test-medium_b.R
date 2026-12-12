# 心理系學生三波 SAV 的易用性測試（中等難度 B）：流失選反、按鈕名稱、用法說明、
# 寬／長格式用途、標籤、ID 選錯、不分波次直欄的例子、ID 多選的事前提醒

mb_up_df <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：t1 12 人、t2 10 人、t3 9 人＋新來的 6 人（後期比前期多）；age_m 只有少數幾種值
mb_write_waves <- function(dir, sex_changes = FALSE) {
  people <- list(1:12, 1:10, c(1:9, 13:18))
  vapply(1:3, function(w) {
    k <- people[[w]]
    sex <- rep(1:2, 9)[k]
    if (sex_changes && w == 2) sex[1:3] <- 3L - sex[1:3]
    df <- tibble::tibble(
      id = sprintf("K%04d", k),
      sex = haven::labelled(sex, c("男" = 1, "女" = 2), label = "性別"),
      age_m = rep(c(30, 31), length.out = length(k)),
      emo1 = haven::labelled(rep(1:5, length.out = length(k)), c("從不" = 1, "總是" = 5), label = "情緒題1")
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

test_that("1 流失：前期、後期選反（t3 → t1）時黃色提醒「是不是選反了」", {
  dir <- withr::local_tempdir()
  paths <- mb_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mb_up_df(paths))
    session$setInputs(`attrition-baseline` = "f3", `attrition-followup` = "f1",
                      `attrition-id_vars` = "id")
    session$setInputs(`attrition-run` = 1)
    html <- output[["attrition-status"]]$html
    expect_match(html, "前期和後期是不是選反了？")
    # 波次名稱 t1、t3 看得出先後：理由改用波次名稱（第三輪 B 的第 3 點），不再說上傳順序
    expect_match(html, "後期樣本（t1）的波次排在前期樣本（t3）前面")
    # 第六輪起看名稱得出的選反一律停下來（紅色），不再只是黃色提醒
    expect_match(html, "alert-danger")
    # 順序正確（t1 → t2）時不提醒
    session$setInputs(`attrition-baseline` = "f1", `attrition-followup` = "f2")
    session$setInputs(`attrition-run` = 2)
    expect_no_match(output[["attrition-status"]]$html, "選反")
  })
})

test_that("1 流失：後期明顯比前期多人、卻沒有人流失時也提醒（不看上傳順序）", {
  base <- tibble::tibble(id = 1:10)
  follow <- tibble::tibble(id = 1:20)
  out <- build_attrition(base, follow, "id")
  expect_true(any(grepl("選反", out$warnings)))
  expect_true(any(grepl("20 個不重複 ID，比前期的 10 個多", out$warnings)))
  # 有人流失、或後期沒有比較多時不提醒
  expect_false(any(grepl("選反", build_attrition(base, tibble::tibble(id = 2:30), "id")$warnings)))
  expect_false(any(grepl("選反", build_attrition(base, base, "id")$warnings)))
  expect_true(any(grepl("選反", build_attrition(base, base, "id", order_reversed = TRUE)$warnings)))
})

test_that("2 按鈕改名「標記流失（加上流失直欄）」，下載提示也用新名稱", {
  ui <- as.character(mod_attrition_ui("attrition"))
  expect_match(ui, "標記流失（加上流失直欄）", fixed = TRUE)
  expect_no_match(ui, "建立流失樣本")
  dir <- withr::local_tempdir()
  paths <- mb_write_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mb_up_df(paths))
    session$setInputs(`attrition-baseline` = "f1", `attrition-followup` = "f2",
                      `attrition-id_vars` = "id")
    expect_match(output[["attrition-downloads"]]$html, "標記流失（加上流失直欄）", fixed = TRUE)
    session$setInputs(`attrition-run` = 1)
    expect_match(output[["attrition-status"]]$html, "流失直欄加好了")
    expect_match(output[["attrition-status"]]$html, "留存 10 人、流失 2 人")
  })
})

test_that("3 流失頁說明怎麼用流失直欄（t 檢定、卡方、流失率；中途缺席又回來算留存）", {
  ui <- as.character(mod_attrition_ui("attrition"))
  expect_match(ui, "卡方檢定")
  expect_match(ui, "流失率")
  expect_match(ui, "t3 又回來的人")
})

test_that("4 串接、疊加頁說明寬／長格式適合哪種分析", {
  join_ui <- as.character(mod_join_ui("join"))
  expect_match(join_ui, "重複量數變異數分析")
  expect_match(join_ui, "成對 t 檢定")
  stack_ui <- as.character(mod_stack_ui("stack"))
  expect_match(stack_ui, "成長模型")
  expect_match(stack_ui, "HLM")
})

test_that("5 流失直欄有變項標籤與數值標籤，codebook 與 SAV 都看得到", {
  out <- build_attrition(tibble::tibble(id = 1:3), tibble::tibble(id = 1:2), "id",
                         flag_name = "attrition_t2", wave_labels = c("t1", "t2"))
  flag <- out$result$attrition_t2
  expect_identical(attr(flag, "label"), "t1 到 t2 是否流失")
  expect_equal(attr(flag, "labels"), c("留存" = 0, "流失" = 1))
  expect_equal(as.vector(unclass(flag)), c(0L, 0L, 1L))
  expect_identical(attr(build_attrition(tibble::tibble(id = 1), tibble::tibble(id = 1), "id")$result$attrition,
                        "label"), "前期到後期是否流失")
  cb <- codebook_table(out$result)
  row <- cb[cb[["欄位"]] == "attrition_t2", ]
  expect_equal(row[["變項標籤"]], "t1 到 t2 是否流失")
  expect_equal(row[["數值標籤"]], "0 = 留存；1 = 流失")
  # CSV 裡是沒有引號的 0、1（不是文字）
  csv <- withr::local_tempfile(fileext = ".csv")
  write_kit_csv(out$result, csv)
  expect_equal(readLines(csv, encoding = "UTF-8")[-1], c("1,0", "2,0", "3,1"))
  f <- withr::local_tempfile(fileext = ".sav")
  write_kit_sav(out$result, f)
  back <- haven::read_sav(f)
  expect_equal(attr(back$attrition_t2, "label"), "t1 到 t2 是否流失")
  expect_equal(unname(attr(back$attrition_t2, "labels")), c(0, 1))
  expect_equal(names(attr(back$attrition_t2, "labels")), c("留存", "流失"))
})

test_that("5 疊加的 wave 直欄有變項標籤；串接後各波的變項標籤加上波次", {
  dir <- withr::local_tempdir()
  paths <- mb_write_waves(dir)
  dfs <- lapply(paths, haven::read_sav)
  st <- stack_waves(dfs, basename(paths), c("t1", "t2", "t3"))
  expect_equal(attr(st$result[[st$wave_col]], "label"), "波次")
  expect_equal(codebook_table(st$result)[["變項標籤"]][1], "波次")

  jn <- join_waves(dfs, basename(paths), c("t1", "t2", "t3"), "id", constant_cols = "sex")
  expect_equal(attr(jn$result$emo1_t1, "label"), "情緒題1（t1）")
  expect_equal(attr(jn$result$emo1_t2, "label"), "情緒題1（t2）")
  expect_equal(attr(jn$result$emo1_t3, "label"), "情緒題1（t3）")
  # ID 和不分波次的直欄不加波次
  expect_equal(attr(jn$result$sex, "label"), "性別")
  expect_null(attr(jn$result$id, "label"))
  f <- withr::local_tempfile(fileext = ".sav")
  write_kit_sav(jn$result, f)
  back <- haven::read_sav(f)
  expect_equal(attr(back$emo1_t2, "label"), "情緒題1（t2）")
})

test_that("6 串接選到 age_m 這種重複很多的 ID 時停下，和流失一樣", {
  dir <- withr::local_tempdir()
  paths <- mb_write_waves(dir)
  dfs <- lapply(paths, haven::read_sav)
  expect_error(
    join_waves(dfs, basename(paths), c("t1", "t2", "t3"), "age_m"),
    "只有 2 種值，看起來不是用來辨識每個人的 ID",
    class = "kit_user_error"
  )
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mb_up_df(paths))
    session$setInputs(`join-by_vars` = "age_m", `join-method` = "left_join", `join-keys_as_text` = TRUE)
    session$setInputs(`join-run` = 1)
    html <- output[["join-status"]]$html
    expect_match(html, "不是用來辨識每個人的 ID")
    expect_no_match(html, "串接完成")
  })
})

test_that("6 第 1 個檔案 ID 有重複時，摘要寫「不重複 ID」而不是「人」", {
  a <- tibble::tibble(id = c(1, 1, 2, 3), x = 1:4)
  b <- tibble::tibble(id = 1:3, y = 1:3)
  out <- join_waves(list(a, b), c("a", "b"), c("t1", "t2"), "id", method = "left_join")
  expect_match(out$summary[1], "3 個不重複 ID 為準", fixed = TRUE)
  ok <- join_waves(list(b, b), c("a", "b"), c("t1", "t2"), "id", method = "left_join")
  expect_match(ok$summary[1], "3 人為準", fixed = TRUE)
})

test_that("7 不分波次的直欄各波不一樣時，列出最多 5 個 ID 例子", {
  dir <- withr::local_tempdir()
  paths <- mb_write_waves(dir, sex_changes = TRUE)
  dfs <- lapply(paths, haven::read_sav)
  out <- join_waves(dfs, basename(paths), c("t1", "t2", "t3"), "id", constant_cols = "sex")
  w <- grep("^sex：", out$warnings, value = TRUE)
  expect_length(w, 1)
  expect_match(w, "有 3 人各波的值不一樣（例如 K0001、K0002、K0003），結果取最早有值的那一波", fixed = TRUE)
  # 超過 5 人時只列 5 個，加上「…」
  a <- tibble::tibble(id = 1:8, g = 1)
  b <- tibble::tibble(id = 1:8, g = 2)
  w2 <- join_waves(list(a, b), c("a", "b"), c("t1", "t2"), "id", constant_cols = "g")$warnings
  expect_match(w2, "（例如 1、2、3、4、5…）", fixed = TRUE)
})

test_that("8 ID 選 id＋sex、sex 各波不一樣時，執行前的 ID 檢查就提醒", {
  dir <- withr::local_tempdir()
  paths <- mb_write_waves(dir, sex_changes = TRUE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = mb_up_df(paths))
    session$setInputs(`join-by_vars` = c("id", "sex"), `join-method` = "left_join")
    html <- output[["join-id_check"]]$html
    expect_no_match(html, "各檔的 ID 都不重複")
    expect_match(html, "有人會配不起來")
    expect_match(html, "請只選 id")
    # 只選 id 時不提醒
    session$setInputs(`join-by_vars` = "id")
    expect_match(output[["join-id_check"]]$html, "各檔的 ID 都不重複")
  })
})
