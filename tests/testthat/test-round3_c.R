# 大學生對抗測試第三輪（C）：kits 作答檔、長/寬、格式轉換

r3c_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：同一批孩子（K001…K006），每波 id、sex、emo1、emo2
r3c_waves <- function(dir) {
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = sprintf("K%03d", 1:6),
      sex = haven::labelled(rep(1:2, 3), c("男" = 1, "女" = 2)),
      emo1 = c(1, 2, 3, 4, 5, 1), emo2 = c(2, 3, 4, 5, 1, 2)
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

r3c_cells <- function(cohort) {
  list(cohort = cohort, wave_m = c("1", "2", "3"), subj_id = c("id", "id", "id"))
}

r3c_dfs <- function() {
  replicate(3, tibble::tibble(id = sprintf("K%03d", 1:6), emo1 = 1:6), simplify = FALSE)
}

# 1 ---------------------------------------------------------------------------
test_that("1 同一個孩子在不同檔案的世代不一樣：提醒（不擋）", {
  files <- paste0("emo_w", 1:3, ".sav")
  s <- kits_step1_spec(r3c_dfs(), files, r3c_cells(c("S1", "S2", "S1")))
  expect_length(s$problems, 0)
  expect_length(s$notes, 1)
  expect_match(s$notes, "同一個孩子在不同檔案的世代不一樣：K001 在 emo_w1.sav 是 S1、在 emo_w2.sav 是 S2", fixed = TRUE)
  expect_match(s$notes, "共 6 個孩子", fixed = TRUE)
  same <- kits_step1_spec(r3c_dfs(), files, r3c_cells(c("S1", "S1", "S1")))
  expect_length(same$notes, 0)
  # 不同的孩子、不同的世代：不提醒
  other <- r3c_dfs()
  other[[2]]$id <- sprintf("B%03d", 1:6)
  expect_length(kits_step1_spec(other, files, r3c_cells(c("S1", "S2", "S1")))$notes, 0)
})

test_that("1 畫面：世代填 S1、S2、S1 時第 1 步有黃色提醒，按「對，下一步」照樣過", {
  dir <- withr::local_tempdir()
  paths <- r3c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S2", "S1"))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    expect_match(kd_out(output, "step1_problems"), "同一個孩子在不同檔案的世代不一樣")
    kd_click(session, "ok1")
    expect_equal(kd_head_state(output, 1), "done")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    expect_no_match(kd_out(output, "step1_problems"), "世代不一樣")
  })
})

# 2 ---------------------------------------------------------------------------
test_that("2 作答檔的格式：例子和步驟和頁面一致，沒有 KIT、M03、boy", {
  txt <- kd_text(as.character(kitsdata_spec_ui()))
  expect_no_match(txt, "KIT")
  expect_no_match(txt, "M03")
  expect_no_match(txt, "boy")
  expect_match(txt, "世代，例如 S1（第 1 步）", fixed = TRUE)
  expect_match(txt, "（第 3 步的題目表）", fixed = TRUE)
  expect_match(txt, "1、2（SPSS 的代碼）", fixed = TRUE)
  expect_false(any(grepl("KIT", names(KITS_WAVE_UNITS))))
})

# 4 ---------------------------------------------------------------------------
test_that("4 步驟標頭不會出現「第 0 步」；第 1 步沒確認時按第 2 步的下一步回到第 1 步", {
  dir <- withr::local_tempdir()
  paths <- r3c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3c_up(paths), tabs = "kitsdata")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    for (k in 1:3) expect_no_match(kd_out(output, paste0("head", k)), "第 0 步")
    expect_equal(kd_head_state(output, 1), "current")
    expect_match(kd_out(output, "head3"), "先完成第 1 步")
  })
})

# 5、3 ------------------------------------------------------------------------
test_that("5 寬格式的猜測不把性別、年齡叫做題目", {
  wide <- tibble::tibble(id = 1:4, emo1_w1 = 1, emo1_w2 = 2, sex_w1 = 1, sex_w2 = 1,
                         age_w1 = 7, age_w2 = 8)
  txt <- reshape_guess_text(reshape_guess_format(wide))
  expect_no_match(txt, "題目")
  expect_match(txt, "分波次的直欄")
})

test_that("3 長轉寬：值選了 id、名稱來自性別時，說可能選錯了", {
  d <- tibble::tibble(id = sprintf("K%03d", 1:20), sex = rep(1:2, 10), age = 7, emo1 = 1:20)
  out <- reshape_wider(d, wider_args(names_from = "sex", values_from = "id"))
  w <- paste(out$warnings, collapse = "\n")
  expect_match(w, "要填進新直欄的值選了 id，它看起來是編號")
  expect_match(w, "新直欄名稱來自 sex，它只有 2 個值（1、2）")
  expect_match(w, "看起來是人的特徵")
  # 正常的長轉寬：沒有這兩個提醒
  long <- tibble::tibble(id = rep(1:10, each = 2), wave = rep(1:2, 10), score = rep(c(3, 4), 10))
  ok <- reshape_wider(long, wider_args(names_from = "wave", values_from = "score"))
  expect_false(any(grepl("看起來是編號|人的特徵", ok$warnings)))
  # 文字直欄當值
  txt <- tibble::tibble(id = rep(1:3, each = 2), wave = rep(1:2, 3), note = c("a", "b", "a", "a", "b", "b"))
  tw <- reshape_wider(txt, wider_args(names_from = "wave", values_from = "note"))
  expect_match(paste(tw$warnings, collapse = ""), "note 是文字直欄")
})

# 6 ---------------------------------------------------------------------------
test_that("6 波次單位的說明不提 age50、借題庫參數，細節收起來", {
  dir <- withr::local_tempdir()
  paths <- r3c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r3c_up(paths), tabs = "kitsdata")
    kd_set(session, wave_unit = "index")
    html <- as.character(output[["kitsdata-wave_unit_note"]]$html)
    txt <- kd_out(output, "wave_unit_note")
    expect_no_match(txt, "age50")
    expect_no_match(txt, "借題庫")
    expect_match(txt, "選哪個單位，作答檔都一樣", fixed = TRUE)
    expect_match(html, "<details")
  })
})

# 7、9 ------------------------------------------------------------------------
test_that("7 只有一行字的 CSV：轉得出來，但提醒不像資料檔", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "junk.csv")
  writeLines("hello", csv)
  res <- convert_file(csv, "junk.csv", "sav", withr::local_tempdir())
  expect_match(res$warnings, "只有 1 個直欄、沒有資料橫列")
  expect_match(res$warnings, "不像資料檔")
  ok <- file.path(dir, "ok.csv")
  readr::write_csv(tibble::tibble(id = 1:2, x = 3:4), ok)
  expect_length(convert_file(ok, "ok.csv", "sav", withr::local_tempdir())$warnings, 0)
  shiny::testServer(mod_convert_server, {
    session$setInputs(file = r3c_up(csv), target = "sav")
    session$setInputs(run = 1)
    html <- output$status$html
    expect_match(html, "不像資料檔")
    expect_match(html, "alert-warning")
  })
})

test_that("9 SAV 轉 CSV 的完成訊息短，generate_dictionary 收進細節", {
  dir <- withr::local_tempdir()
  paths <- r3c_waves(dir)
  shiny::testServer(mod_convert_server, {
    session$setInputs(file = r3c_up(paths[1]), target = "csv")
    session$setInputs(run = 1)
    status <- as.character(output$status$html)
    expect_no_match(status, "generate_dictionary")
    expect_match(status, "標籤存在變項檔 emo_w1_variables.csv")
    result <- as.character(output$result$html)
    details <- regmatches(result, regexpr("(?s)<details.*</details>", result, perl = TRUE))
    expect_match(details, "generate_dictionary", fixed = TRUE)
  })
})

# 8、10 -----------------------------------------------------------------------
test_that("8 變項檔和 codebook 的關係說一次；10 技術說明有 visit_id 的例子", {
  txt <- kd_text(as.character(mod_convert_ui("convert")))
  expect_no_match(txt, "不做 codebook")
  expect_match(txt, "精簡的 codebook")
  kd <- kd_text(as.character(mod_kitsdata_ui("kitsdata")))
  expect_match(kd, "S1_K001_1", fixed = TRUE)
})
