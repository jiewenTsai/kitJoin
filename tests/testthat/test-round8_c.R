# 第八輪補測（C）：kits 孩子編號的前導零、0 橫列的檔案、寬轉長預選、長轉寬的說法與速度、
# 變項檔的速度、空檔與 DTA 的說法、kits 頁不跟著波次名稱重算

r8c_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 兩波 SAV：第 1 波 id 是文字 001…，第 2 波是數字 1…
r8c_zero_waves <- function(dir, n = 30) {
  w1 <- tibble::tibble(id = sprintf("%03d", seq_len(n)), q1 = seq_len(n) %% 3 + 1)
  w2 <- tibble::tibble(id = as.numeric(seq_len(n)), q1 = (seq_len(n) + 1) %% 3 + 1)
  paths <- file.path(dir, c("z_w1.sav", "z_w2.sav"))
  haven::write_sav(w1, paths[1])
  haven::write_sav(w2, paths[2])
  paths
}

# 1 ---------------------------------------------------------------------------
test_that("1 kits：孩子編號只差在前導零或大小寫時提醒，按一下當成同一個孩子", {
  map <- list(subj_id = "id")
  a <- list(tibble::tibble(id = c("001", "002", "010")), tibble::tibble(id = c(1, 2, 10)))
  chk <- kits_id_format_check(a, c("a.sav", "b.sav"), map, list())
  expect_equal(chk$n, 3)
  expect_equal(chk$how, "zeros")
  note <- kits_id_format_note(chk)
  expect_match(note, "有 3 個孩子編號在不同檔案只差在前導零或大小寫", fixed = TRUE)
  expect_match(note, "a.sav 的 001 和 b.sav 的 1", fixed = TRUE)
  expect_match(note, "孩子編號比對時去掉前導零", fixed = TRUE)
  case <- list(tibble::tibble(id = c("a01", "a02")), tibble::tibble(id = c("A01", "a02")))
  expect_equal(kits_id_format_check(case, c("a", "b"), map, list())$how, "case")
  same <- list(tibble::tibble(id = c("1", "2")), tibble::tibble(id = c(1, 2)))
  expect_equal(kits_id_format_check(same, c("a", "b"), map, list())$n, 0)
  expect_null(kits_id_format_note(kits_id_format_check(same, c("a", "b"), map, list())))

  dir <- withr::local_tempdir()
  paths <- r8c_zero_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2"))
    kd_cells(session, "subj_id", c("id", "id"))
    expect_match(kd_out(output, "step1_problems"), "只差在前導零或大小寫", fixed = TRUE)
    kd_click(session, "ok1")
    kd_pick(session, "q")
    kd_click(session, "ok2")
    for (b in c("ack_codes", "ack_dom", "do_shift", "ack_common", "ack_shift")) try(kd_click(session, b), silent = TRUE)
    kd_click(session, "run")
    # 不是綠色：完成但請注意，說了前導零
    st <- kd_out(output, "status")
    expect_match(st, "完成，但請注意", fixed = TRUE)
    expect_match(st, "只差在前導零或大小寫", fixed = TRUE)
    # 按「孩子編號比對時去掉前導零」：同一個孩子，作答檔的 subj_id 是 1
    kd_click(session, "id_norm_on")
    expect_match(kd_out(output, "step1_problems"), "孩子編號比對時已去掉前導零", fixed = TRUE)
    kd_click(session, "run")
    st <- kd_out(output, "status")
    expect_no_match(st, "只差在前導零", fixed = TRUE)
    long <- readr::read_csv(kit_test_download_file(session, "kitsdata-download_csv"),
                            col_types = readr::cols(.default = "c"))
    expect_setequal(unique(long$subj_id), as.character(1:30))
    expect_true("S1_1_1" %in% long$visit_id)
    # 「用 R 怎麼做」也去掉前導零
    expect_match(kd_out(output, "code"), "sub(\"^0+(?=[0-9A-Za-z])\"", fixed = TRUE)
    # 改回來
    kd_click(session, "id_norm_off")
    expect_match(kd_out(output, "step1_problems"), "只差在前導零或大小寫", fixed = TRUE)
  })
})

# 2 ---------------------------------------------------------------------------
test_that("2 kits：0 橫列的檔案不會露出 R 的錯誤", {
  full <- tibble::tibble(id = 1:5, q1 = c(1, 2, 3, 1, 2))
  empty <- full[0, ]
  cells <- list(cohort = c("S1", "S1"), wave_m = c("1", "2"), subj_id = c("id", "id"))
  s <- kits_step1_spec(list(full, empty), c("a.sav", "b.sav"), cells)
  expect_length(s$problems, 0)
  expect_true(any(grepl("b.sav 沒有任何橫列（0 橫列）", s$notes, fixed = TRUE)))
  # 第 1 步的提醒（世代不一樣）也不出錯
  expect_silent(kits_cohort_split_note(list(full, empty), c("a", "b"),
                                       list(list(type = "text", value = "S1"), list(type = "text", value = "S2")),
                                       list(subj_id = "id"), list()))
  one <- kits_step1_spec(list(empty), "b.sav", list(cohort = "S1", wave_m = "1", subj_id = "id"))
  expect_true(any(grepl("沒有資料可以轉換", one$problems, fixed = TRUE)))
  # 轉換本身也不出錯
  expect_no_error(kits_step1_spec(list(empty, empty), c("a", "b"), cells))
  # 畫面：第 1 波篩到 0 橫列，再到 kits 作答檔轉換
  dir <- withr::local_tempdir()
  paths <- file.path(dir, c("w1.sav", "w2.sav"))
  for (k in 1:2) haven::write_sav(tibble::tibble(id = 1:20, bday = as.Date("2020-01-01") + 1:20,
                                                 q1 = (1:20 + k) %% 3 + 1), paths[k])
  shiny::testServer(kit_server, {
    session$setInputs(tabs = "upload", `upload-files` = r8c_up(paths))
    session$setInputs(tabs = "filter", `filter-file` = "f1")
    session$setInputs(`filter-add_cond` = 1)
    session$setInputs(`filter-c1_col` = "id", `filter-c1_op` = "gt")
    session$setInputs(`filter-c1_num` = 999)
    session$setInputs(`filter-run` = 1)
    session$setInputs(tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2"))
    kd_cells(session, "subj_id", c("id", "id"))
    p1 <- kd_out(output, "step1_problems")
    expect_no_match(p1, "Caused by error", fixed = TRUE)
    expect_match(p1, "w1.sav 沒有任何橫列（0 橫列）", fixed = TRUE)
    kd_click(session, "ok1")
    kd_pick(session, "q")
    # 0 橫列的檔案不會讓 bday 看起來像分數
    expect_match(kd_out(output, "text_cols"), "日期的直欄不能當題目（1 直欄）：bday", fixed = TRUE)
    kd_click(session, "ok2")
    for (b in c("ack_codes", "ack_dom", "do_shift", "ack_common", "ack_shift")) try(kd_click(session, b), silent = TRUE)
    kd_click(session, "run")
    st <- kd_out(output, "status")
    expect_match(st, "完成，但請注意", fixed = TRUE)
    expect_match(st, "w1.sav 沒有任何橫列", fixed = TRUE)
  })
})

# 3 ---------------------------------------------------------------------------
test_that("3 寬轉長：只先選像題目的組；型別不同時說哪些直欄是哪一種", {
  d <- tibble::tibble(id = sprintf("K%03d", 1:20))
  lab <- c("從不" = 1, "總是" = 5)
  for (w in 1:3) {
    d[[paste0("sex_w", w)]] <- haven::labelled(rep(1:2, 10), c("男" = 1, "女" = 2))
    d[[paste0("age_m_w", w)]] <- 30 + w + (1:20) / 10
    d[[paste0("date_w", w)]] <- as.Date("2024-01-01") + w * 30 + 1:20
    for (k in 1:4) d[[paste0("emo", k, "_w", w)]] <- haven::labelled((1:20 + k) %% 5 + 1, lab)
  }
  g <- reshape_guess_format(d)
  pre <- reshape_longer_preselect(g)
  expect_setequal(pre, grep("^emo", names(d), value = TRUE))
  expect_match(reshape_longer_preselect_note(g), "開頭的沒有先選", fixed = TRUE)
  # 像題目的組沒有：不先選
  demo <- d[c("id", grep("^(sex|age|date)", names(d), value = TRUE))]
  expect_length(reshape_longer_preselect(reshape_guess_format(demo)), 0)
  # 數值標籤不一樣的組不一起選
  d2 <- d[c("id", grep("^emo", names(d), value = TRUE))]
  for (w in 1:3) d2[[paste0("anx", 1, "_w", w)]] <- haven::labelled(1:20 %% 3, c("無" = 0))
  for (w in 1:3) d2[[paste0("anx", 2, "_w", w)]] <- haven::labelled(1:20 %% 3, c("無" = 0))
  pre2 <- reshape_longer_preselect(reshape_guess_format(d2))
  expect_true(all(grepl("^emo", pre2)) || all(grepl("^anx", pre2)))
  # 型別不同：說數字、日期各是哪些直欄
  err <- tryCatch(reshape_longer(d, list(cols = c("emo1_w1", "date_w1", "date_w2"))), error = function(e) conditionMessage(e))
  expect_match(err, "數字：emo1_w1", fixed = TRUE)
  expect_match(err, "日期：date_w1、date_w2", fixed = TRUE)
})

# 4、5 ------------------------------------------------------------------------
r8c_long <- function(n_id = 40) {
  tibble::tibble(
    id = rep(sprintf("K%03d", seq_len(n_id)), each = 3), wave = rep(1:3, n_id),
    sex = rep(rep(1:2, length.out = n_id), each = 3),
    age_m = round(30 + rep(0:2, n_id) * 12 + rep(seq_len(n_id), each = 3) / 7, 2),
    emo1 = seq_len(3 * n_id) %% 4, emo2 = (seq_len(3 * n_id) + 1) %% 4
  )
}

test_that("4 長轉寬：其餘直欄都用來辨認、資料是長的時，說辨認的直欄太多，不叫人換方向", {
  long <- r8c_long()
  out <- reshape_wider(long, wider_args(names_from = "wave", values_from = "emo1"))
  w <- out$warnings[grepl("不只一個值", out$warnings)]
  expect_length(w, 1)
  expect_match(w, "辨認每一橫列的直欄太多，通常只要 id", fixed = TRUE)
  expect_match(w, "其餘的直欄都用來辨認每一橫列", fixed = TRUE)
  expect_no_match(w, "方向可能選錯了", fixed = TRUE)
  # 自己選了辨認的直欄：說拿掉哪幾個
  out2 <- reshape_wider(long, wider_args(id_cols = c("id", "emo2"), names_from = "wave", values_from = "emo1"))
  w2 <- out2$warnings[grepl("不只一個值", out2$warnings)]
  expect_match(w2, "請從「辨認每一橫列的直欄」拿掉 emo2", fixed = TRUE)
})

test_that("5 長轉寬：檢查改成 vctrs 後結果不變；age_m 這種值很多的直欄執行前就提醒", {
  long <- r8c_long()
  # check_id_constant：wave 以外的 emo2 在 id 內會變
  chk <- check_id_constant(long, "id", c("sex", "emo2"))
  expect_false(chk$ok)
  expect_equal(chk$cols, "emo2")
  expect_equal(chk$n_ids, 40)
  expect_equal(names(chk$rows)[1:3], c("列次", "id", "emo2"))
  expect_equal(chk$rows$列次[1:3], 1:3)
  expect_true(check_id_constant(long, "id", "sex")$ok)
  # empty_cells_by_name：和逐個值算的結果一樣
  part <- long[-c(2, 5), ]
  part$emo1[1] <- NA
  e <- empty_cells_by_name(part, "id", "wave", c("emo1", "emo2"))
  expect_equal(e$wave, c("1", "3", "2"))
  expect_equal(e$轉換後橫列數, rep(40, 3))
  expect_equal(e$沒有這一個橫列, c(0, 0, 2))
  expect_equal(e$`有橫列但空白：emo1`, c(1, 0, 0))
  # names_from = age_m：每個人有 3 個值、全部有 120 個值
  w <- wider_choice_warnings(long, wider_args(names_from = "age_m", values_from = "emo1"))
  expect_match(w[1], "新直欄名稱來自 age_m，它有 120 個值，每個人只有其中幾個（平均 3 個）", fixed = TRUE)
  # 真的波次（wave）不提醒
  expect_length(wider_choice_warnings(long, wider_args(names_from = "wave", values_from = "emo1")), 0)
  dir <- withr::local_tempdir()
  sav <- file.path(dir, "long.sav")
  haven::write_sav(long, sav)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8c_up(sav), tabs = "reshape")
    session$setInputs(`reshape-file` = "f1", `reshape-direction` = "wider", `reshape-id_auto` = TRUE,
                      `reshape-names_from` = "age_m", `reshape-values_from` = "emo1")
    expect_match(paste(as.character(output[["reshape-id_note"]]$html), collapse = ""),
                 "每個人只有其中幾個", fixed = TRUE)
  })
})

# 6 ---------------------------------------------------------------------------
test_that("6 變項檔：和 labelled::generate_dictionary(details = \"full\") 完全一樣", {
  full_dict <- function(df) {
    dict <- labelled::convert_list_columns_to_character(labelled::generate_dictionary(df, details = "full"))
    dict <- tibble::as_tibble(lapply(dict, unname))
    dict$measure <- unname(purrr::map_chr(df[dict$variable], col_measure_out))
    dict
  }
  df <- tibble::tibble(
    id = 1:6,
    sex = haven::labelled_spss(c(1, 2, 1, 2, 9, NA), c("男" = 1, "女" = 2, "拒答" = 9), na_values = 9,
                               label = "性別"),
    score = haven::labelled_spss(c(1, 2, 3, 97, 98, 4), c("不知道" = 97), na_range = c(97, 99)),
    grade = haven::labelled(c("a", "b", "a", "c", NA, "b"), c("甲" = "a")),
    bday = as.Date("2020-01-01") + 0:5,
    ts = as.POSIXct("2024-01-01 10:00:00", tz = "UTC") + 0:5,
    allna = NA_real_,
    txt = c("x", "y", NA, "z", "x", "y")
  )
  dir <- withr::local_tempdir()
  sav <- file.path(dir, "d.sav")
  haven::write_sav(df, sav)
  d <- haven::read_sav(sav, user_na = TRUE)
  expect_identical(sav_dictionary(d), full_dict(d))
  expect_identical(sav_dictionary(d[0, ]), full_dict(d[0, ]))
  expect_identical(sav_dictionary(df), full_dict(df))
})

# 7 ---------------------------------------------------------------------------
test_that("7 kits：在「檔案上傳」打波次名稱時，不重新整理資料（轉成一個橫列一個波次）", {
  d <- tibble::tibble(id = sprintf("K%02d", 1:10))
  for (w in 1:2) for (k in 1:3) d[[paste0("emo", k, "_w", w)]] <- (1:10 + k) %% 4 + 1
  dir <- withr::local_tempdir()
  sav <- file.path(dir, "wide.sav")
  haven::write_sav(d, sav)
  n <- 0
  real <- kits_source_apply
  local_mocked_bindings(kits_source_apply = function(...) {
    n <<- n + 1
    real(...)
  })
  shiny::testServer(kit_server, {
    session$setInputs(tabs = "upload", `upload-files` = r8c_up(sav))
    session$setInputs(tabs = "kitsdata")
    session$setInputs(`kitsdata-tf` = list(key = "f1", kind = "pivot"))
    expect_gt(n, 0)
    before <- n
    session$setInputs(`upload-label_f1` = "t1x")
    session$setInputs(tabs = "upload")
    session$setInputs(`upload-label_f1` = "t1xy")
    session$setInputs(tabs = "kitsdata")
    # 標頭、第 1 步的表只用到資料：都沒有重新轉換（shape_ui 的說明另外算一次也算進來，最多一次）
    expect_lte(n - before, 1)
  })
})

# 8、9 ------------------------------------------------------------------------
test_that("8 空的 CSV 轉 SAV 說檔案是空的；DTA 不說 SPSS 自訂遺漏值；9 SAV 轉 DTA 說文字直欄的數值標籤沒留下", {
  dir <- withr::local_tempdir()
  empty <- file.path(dir, "empty.csv")
  file.create(empty)
  err <- tryCatch(convert_file(empty, "empty.csv", "sav", withr::local_tempdir()), error = function(e) conditionMessage(e))
  expect_match(err, "檔案是空的", fixed = TRUE)
  expect_no_match(err, "無法讀回", fixed = TRUE)

  sav <- file.path(dir, "s.sav")
  haven::write_sav(tibble::tibble(id = 1:3, grade = haven::labelled(c("a", "b", "a"), c("甲" = "a")),
                                  sex = haven::labelled(c(1, 2, 1), c("男" = 1))), sav)
  res <- convert_file(sav, "s.sav", "dta", withr::local_tempdir())
  expect_true(any(grepl("文字直欄的數值標籤 Stata 不支援，沒有留下（grade）", res$warnings, fixed = TRUE)))

  dta <- file.path(dir, "s.dta")
  haven::write_dta(tibble::tibble(id = 1:3, sex = haven::labelled(c(1, 2, 1), c("男" = 1))), dta)
  shiny::testServer(kit_server, {
    session$setInputs(tabs = "convert", `convert-file` = r8c_up(dta))
    html <- paste(as.character(output[["convert-target_ui"]]$html), collapse = "")
    expect_match(html, "Stata 的特殊遺漏值", fixed = TRUE)
    expect_no_match(html, "SPSS 自訂遺漏值", fixed = TRUE)
  })
})

test_that("9 kits 第 2 步：日期的直欄說「日期」，不說「文字」", {
  dir <- withr::local_tempdir()
  sav <- file.path(dir, "d.sav")
  haven::write_sav(tibble::tibble(id = 1:5, bday = as.Date("2020-01-01") + 0:4, grade = letters[1:5],
                                  q1 = c(1, 2, 3, 1, 2)), sav)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r8c_up(sav), tabs = "kitsdata")
    txt <- kd_out(output, "text_cols")
    expect_match(txt, "文字的直欄不能當題目（1 直欄）：grade", fixed = TRUE)
    expect_match(txt, "日期的直欄不能當題目（1 直欄）：bday", fixed = TRUE)
  })
})
