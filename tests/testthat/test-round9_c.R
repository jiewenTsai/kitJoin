# 第九輪補測（C）：kits 列次編號例子跟著去掉前導零、SAV 轉 DTA 的說法、
# 用欄名挑題目對到日期直欄

r9c_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 1 ---------------------------------------------------------------------------
test_that("1 kits 第 1 步：按了去掉前導零，列次編號的例子也去掉前導零", {
  dir <- withr::local_tempdir()
  paths <- file.path(dir, c("z_w1.sav", "z_w2.sav"))
  haven::write_sav(tibble::tibble(id = sprintf("%03d", 1:10), q1 = rep(1:2, 5)), paths[1])
  haven::write_sav(tibble::tibble(id = as.numeric(1:10), q1 = rep(2:1, 5)), paths[2])
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2"))
    kd_cells(session, "subj_id", c("id", "id"))
    expect_match(kd_out(output, "visit_note"), "S1_001_1", fixed = TRUE)
    kd_click(session, "id_norm_on")
    note <- kd_out(output, "visit_note")
    expect_match(note, "S1_1_1", fixed = TRUE)
    expect_no_match(note, "S1_001_1", fixed = TRUE)
    kd_click(session, "id_norm_off")
    expect_match(kd_out(output, "visit_note"), "S1_001_1", fixed = TRUE)
  })
})

# 2、3 ------------------------------------------------------------------------
test_that("2 SAV 轉 DTA：文字直欄的數值標籤沒留下時說「其餘的」、黃色；3 沒有自訂遺漏值就不說", {
  dir <- withr::local_tempdir()
  # 有文字直欄的數值標籤，沒有自訂遺漏值
  sav <- file.path(dir, "s.sav")
  haven::write_sav(tibble::tibble(id = 1:3, grade = haven::labelled(c("a", "b", "a"), c("甲" = "a")),
                                  sex = haven::labelled(c(1, 2, 1), c("男" = 1))), sav)
  res <- convert_file(sav, "s.sav", "dta", withr::local_tempdir())
  expect_true(any(grepl("文字直欄的數值標籤 Stata 不支援，沒有留下（grade）", res$warnings, fixed = TRUE)))
  expect_true(any(grepl("其餘的變項標籤與數值標籤都留在 DTA 裡", res$notes, fixed = TRUE)))
  expect_false(any(grepl("SPSS 自訂遺漏值", c(res$notes, res$warnings), fixed = TRUE)))
  expect_equal(res$user_na_cols, 0)

  # 數字直欄的數值標籤都留下、兩個直欄有自訂遺漏值落在資料裡、一個只設了沒有用到
  sav2 <- file.path(dir, "n.sav")
  haven::write_sav(tibble::tibble(
    id = 1:3,
    a = haven::labelled_spss(c(1, 99, 2), c("是" = 1, "否" = 2), na_values = 99),
    b = haven::labelled_spss(c(1, 2, 98), c("是" = 1), na_range = c(90, 99)),
    c = haven::labelled_spss(c(1, 2, 1), c("是" = 1), na_values = 99)
  ), sav2)
  res2 <- convert_file(sav2, "n.sav", "dta", withr::local_tempdir())
  expect_length(res2$warnings, 0)
  expect_true(any(grepl("^變項標籤與數值標籤都留在 DTA 裡。2 個直欄的 SPSS 自訂遺漏值已變成空白。$", res2$notes)))
  expect_equal(res2$user_na_cols, 2)

  shiny::testServer(kit_server, {
    session$setInputs(tabs = "convert", `convert-file` = r9c_up(sav), `convert-target` = "dta")
    session$setInputs(`convert-run` = 1)
    st <- kd_text(output[["convert-status"]])
    expect_match(st, "完成，但請注意", fixed = TRUE)
    expect_match(st, "其餘的變項標籤與數值標籤都留在 DTA 裡", fixed = TRUE)
    expect_no_match(st, "SPSS 自訂遺漏值", fixed = TRUE)
  })
  # SAV 轉 CSV：沒有自訂遺漏值時，變項檔的細節不說「SPSS 自訂遺漏值已變成空白」
  shiny::testServer(kit_server, {
    session$setInputs(tabs = "convert", `convert-file` = r9c_up(sav), `convert-target` = "csv")
    session$setInputs(`convert-run` = 1)
    expect_no_match(kd_text(output[["convert-result"]]), "SPSS 自訂遺漏值已變成空白", fixed = TRUE)
  })
  shiny::testServer(kit_server, {
    session$setInputs(tabs = "convert", `convert-file` = r9c_up(sav2), `convert-target` = "csv")
    session$setInputs(`convert-run` = 1)
    expect_match(kd_text(output[["convert-result"]]), "SPSS 自訂遺漏值已變成空白", fixed = TRUE)
  })
})

# 4 ---------------------------------------------------------------------------
test_that("4 kits 第 2 步：用欄名挑題目只對到日期直欄時說是日期的直欄", {
  expect_equal(kits_pick_not_item_note("bday", TRUE), "bday 是日期的直欄，不能當題目。")
  expect_equal(kits_pick_not_item_note(c("bday", "name"), c(TRUE, FALSE)),
               "bday 是日期的直欄，不能當題目。name 是文字的直欄，不能當題目。")

  dir <- withr::local_tempdir()
  sav <- file.path(dir, "d.sav")
  haven::write_sav(tibble::tibble(id = 1:5, bday = as.Date("2020-01-01") + 0:4, grade = letters[1:5],
                                  q1 = c(1, 2, 3, 1, 2)), sav)
  notes <- character(0)
  local_mocked_bindings(showNotification = function(ui, ...) {
    notes <<- c(notes, paste(as.character(ui), collapse = ""))
    invisible(NULL)
  }, .package = "shiny")
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r9c_up(sav), tabs = "kitsdata")
    kd_pick(session, "bday")
    kd_pick(session, "zzz")
  })
  expect_true(any(grepl("bday 是日期的直欄，不能當題目。", notes, fixed = TRUE)))
  expect_false(any(grepl("請填直欄名稱的開頭", notes[grepl("bday", notes)], fixed = TRUE)))
  # 什麼都沒對到：還是請填開頭
  expect_true(any(grepl("沒有符合的直欄：請填直欄名稱的開頭", notes, fixed = TRUE)))
})
