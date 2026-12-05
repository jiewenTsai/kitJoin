# 大學生對抗測試第七輪（C）：代碼和減分的說法要和作答檔一樣、時間點的說明與按鈕、
# 寬轉長先選好直欄、長轉寬的新直欄名稱、格式轉換的 codebook、變項檔與 DTA

r7c_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：同一批 30 個孩子，分數 1–3；code = TRUE 時 emo1 前兩格是 9999、8888
r7c_waves <- function(dir, n = 30, code = FALSE) {
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = sprintf("K%03d", seq_len(n)),
      sex = haven::labelled(rep(1:2, length.out = n), c("男" = 1, "女" = 2)),
      age_m = 30 + 12 * (w - 1) + seq_len(n) %% 11,
      emo1 = seq_len(n) %% 3 + 1, emo2 = (seq_len(n) + 1) %% 3 + 1
    )
    if (code) df$emo1[1:2] <- c(9999, 8888)
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

# 1 ---------------------------------------------------------------------------
test_that("1 代碼當成分數、又全部減 1：說代碼不會減，作答檔裡真的還是 8888、9999", {
  expect_null(kits_codes_shift_note(c(8888, 9999), 0))
  expect_null(kits_codes_shift_note(c(8888, 9999), NULL))
  note <- kits_codes_shift_note(c(8888, 9999), 1)
  expect_match(note, "代碼不會減，作答檔裡還是 8888、9999", fixed = TRUE)
  expect_no_match(note, "8887")
  dir <- withr::local_tempdir()
  paths <- r7c_waves(dir, code = TRUE)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    kd_domain(session, "emo", "distress")
    kd_click(session, "ack_codes")
    kd_click(session, "do_shift")
    checks <- kd_out(output, "checks")
    expect_match(checks, "代碼不會減，作答檔裡還是 8888、9999", fixed = TRUE)
    expect_no_match(checks, "跟著減")
    kd_click(session, "run")
    status <- kd_out(output, "status")
    expect_match(status, "完成")
    expect_match(status, "代碼不會減，作答檔裡還是 8888、9999", fixed = TRUE)
    expect_no_match(status, "跟著減")
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            show_col_types = FALSE)
    # 代碼照原樣（每一波各一格 9999、一格 8888），分數減了 1（0–2）
    expect_equal(sum(long$item_score == 9999, na.rm = TRUE), 3L)
    expect_equal(sum(long$item_score == 8888, na.rm = TRUE), 3L)
    expect_false(any(c(9998, 8887) %in% long$item_score))
    expect_setequal(setdiff(unique(long$item_score), c(8888, 9999)), 0:2)
  })
})

# 2、7 ------------------------------------------------------------------------
test_that("2 單位選「月」時也說月齡是每個檔案一個值；7 確認按鈕的字不只講月齡", {
  dir <- withr::local_tempdir()
  paths <- r7c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("age_m", "age_m", "age_m"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_set(session, wave_unit = "month")
    expect_match(kd_out(output, "wave_unit_note"), "不是每個孩子自己的月齡", fixed = TRUE)
    p <- kd_out(output, "step1_problems")
    expect_match(p, "我確定時間點這一欄沒選錯", fixed = TRUE)
    expect_no_match(p, "我確定時間點是每個孩子的月齡", fixed = TRUE)
    kd_click(session, "ack_wave")
    expect_match(kd_out(output, "step1_problems"), "已確認時間點這一欄沒選錯", fixed = TRUE)
    # 波次序號：同一個按鈕，字一樣說得通
    kd_click(session, "unack_wave")
    kd_set(session, wave_unit = "index")
    expect_match(kd_out(output, "step1_problems"), "我確定時間點這一欄沒選錯", fixed = TRUE)
    expect_match(kd_out(output, "wave_unit_note"), "不是每個孩子自己的月齡", fixed = TRUE)
  })
})

# 3 ---------------------------------------------------------------------------
test_that("3 寬轉長：好幾組分波次的直欄時，全部先選好，並說選了哪幾組", {
  d <- tibble::tibble(id = sprintf("K%03d", 1:20))
  for (w in 1:3) {
    d[[paste0("sex_w", w)]] <- rep(1:2, 10)
    d[[paste0("age_m_w", w)]] <- 30 + w
    for (k in 1:8) d[[paste0("emo", k, "_w", w)]] <- (1:20 + k) %% 5
  }
  g <- reshape_guess_format(d)
  expect_gt(nrow(g$groups), 1)
  # 第八輪：只先選像題目的組；sex_、age_ 不選（不然性別、年齡和分數會放進同一個值直欄）
  pre <- reshape_longer_preselect(g)
  expect_length(pre, 24)
  expect_setequal(pre, grep("^emo", names(d), value = TRUE))
  note <- reshape_longer_preselect_note(g)
  expect_match(note, "已先選好", fixed = TRUE)
  expect_match(note, "emo 開頭 24 直欄", fixed = TRUE)
  expect_match(note, "sex_、age_ 開頭的沒有先選", fixed = TRUE)
  # 沒有分波次：選直欄最多的那一組
  items <- tibble::tibble(id = 1:4, emo1 = 1, emo2 = 1, emo3 = 1, lan1 = 1, lan2 = 1)
  expect_equal((reshape_longer_preselect(reshape_guess_format(items))), paste0("emo", 1:3))
  # 一樣多：不猜
  tie <- tibble::tibble(id = 1:4, emo1 = 1, emo2 = 1, emo3 = 1, lan1 = 1, lan2 = 1, lan3 = 1)
  expect_length(reshape_longer_preselect(reshape_guess_format(tie)), 0)
  expect_null(reshape_longer_preselect_note(reshape_guess_format(tie)))
  # 畫面：選寬轉長時，提示框說先選好了哪幾組
  dir <- withr::local_tempdir()
  sav <- file.path(dir, "emo_wide.sav")
  haven::write_sav(d, sav)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r7c_up(sav), tabs = "reshape")
    session$setInputs(`reshape-file` = "f1", `reshape-direction` = "longer")
    expect_match(as.character(output[["reshape-guess"]]$html), "寬轉長已先選好要轉的直欄", fixed = TRUE)
  })
})

# 6 ---------------------------------------------------------------------------
test_that("6 長轉寬：新直欄名稱來自每個人不一樣的 age_m，先說選錯了", {
  d <- tibble::tibble(id = sprintf("K%03d", 1:200), sex = rep(1:2, 100),
                      age_m = 30 + (1:200) %% 11, emo1 = (1:200) %% 4)
  out <- reshape_wider(d, wider_args(names_from = "age_m", values_from = "emo1"))
  expect_match(out$warnings[1], "新直欄名稱來自 age_m，它每個人不一樣，像人的特徵，不是波次或題號", fixed = TRUE)
  expect_match(out$warnings[1], "11 個新直欄", fixed = TRUE)
  # 狀態框先看到這一句
  st <- reshape_done_status(out)
  expect_match(st$warnings[1], "像人的特徵", fixed = TRUE)
  # 真的長資料（每個人好幾波）用 wave 當新直欄名稱：不提醒
  long <- tibble::tibble(id = rep(sprintf("K%03d", 1:20), each = 5), visit_no = rep(1:5, 20),
                         score = 1:100)
  out2 <- reshape_wider(long, wider_args(names_from = "visit_no", values_from = "score"))
  expect_false(any(grepl("像人的特徵", out2$warnings, fixed = TRUE)))
})

# 4、8 ------------------------------------------------------------------------
test_that("4 格式轉換：選好 SAV 就能下載 codebook，不用轉換；8 可以上傳 DTA", {
  dir <- withr::local_tempdir()
  sav <- r7c_waves(dir)[1]
  shiny::testServer(mod_convert_server, {
    session$setInputs(file = r7c_up(sav))
    expect_match(as.character(output$codebook_ui$html), "下載 codebook", fixed = TRUE)
    path <- kit_test_download_file(session, "download_upload_codebook")
    cb <- readr::read_csv(path, show_col_types = FALSE)
    expect_equal(cb[["欄位"]], c("id", "sex", "age_m", "emo1", "emo2"))
    expect_match(cb[["數值標籤"]][2], "1 = 男", fixed = TRUE)
  })
  # DTA：能上傳、能轉成 CSV（帶變項檔）與 SAV（標籤留著）
  expect_equal(convert_kind("a.dta"), "dta")
  expect_false("dta" %in% convert_targets("dta"))
  dta <- file.path(dir, "w1.dta")
  haven::write_dta(haven::read_sav(sav), dta)
  out_dir <- file.path(dir, "out")
  dir.create(out_dir)
  res <- convert_file(dta, "w1.dta", "csv", out_dir)
  expect_equal(res$nrow, 30)
  expect_equal(res$dict_name, "w1_variables.csv")
  res2 <- convert_file(dta, "w1.dta", "sav", out_dir)
  back <- haven::read_sav(res2$out_path)
  expect_equal(attr(back$sex, "labels")[["男"]], 1)
  expect_false(is.null(code_convert("w1.dta", "csv")))
  expect_false(is.null(code_convert("w1.dta", "sav")))
  ui <- as.character(mod_convert_ui("convert"))
  expect_match(ui, "Stata（.dta）。單檔上限", fixed = TRUE)
  expect_match(ui, ".dta", fixed = TRUE)
})

# 5 ---------------------------------------------------------------------------
test_that("5 變項檔放了 SAV：說是變項檔放錯了，變項檔要是 CSV", {
  dir <- withr::local_tempdir()
  sav <- r7c_waves(dir)[1]
  err <- tryCatch(read_variables_file(sav, "emo_w1.sav"), error = function(e) conditionMessage(e))
  expect_match(err, "變項檔 emo_w1.sav 不是 CSV", fixed = TRUE)
  expect_match(err, "_variables.csv", fixed = TRUE)
  expect_no_match(err, "另存", fixed = TRUE)
  csv <- file.path(dir, "a.csv")
  utils::write.csv(data.frame(id = 1:3, x = 1:3), csv, row.names = FALSE)
  out_dir <- file.path(dir, "out")
  dir.create(out_dir)
  err2 <- tryCatch(convert_file(csv, "a.csv", "sav", out_dir, dict = list(path = sav, name = "emo_w1.sav")),
                   error = function(e) conditionMessage(e))
  expect_match(err2, "不是 CSV", fixed = TRUE)
})

# 9 ---------------------------------------------------------------------------
test_that("9 變項檔的測量水準和 codebook 一樣（1 男 2 女是名義）", {
  dir <- withr::local_tempdir()
  sav <- r7c_waves(dir)[1]
  out_dir <- file.path(dir, "out")
  dir.create(out_dir)
  res <- convert_file(sav, basename(sav), "csv", out_dir)
  vars <- readr::read_csv(res$dict_path, show_col_types = FALSE)
  f <- file.path(dir, "cb.csv")
  convert_write_codebook(res, f)
  cb <- readr::read_csv(f, show_col_types = FALSE)
  expect_equal(vars$measure[vars$variable == "sex"], "nominal")
  expect_equal(cb[["測量水準"]][cb[["欄位"]] == "sex"], "名義")
})
