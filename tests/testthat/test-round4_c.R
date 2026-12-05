# 大學生對抗測試第四輪（C）：kits 第 1 步的孩子編號、波次與單位；長/寬的說法；格式轉換

r4c_up <- function(paths) {
  data.frame(name = basename(paths), size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)
}

# 三波 SAV：同一批 30 個孩子，每波 id、sex、age_m、emo1、emo2（分數 0–2）
r4c_waves <- function(dir, n = 30) {
  vapply(1:3, function(w) {
    df <- tibble::tibble(
      id = sprintf("K%03d", seq_len(n)),
      sex = haven::labelled(rep(1:2, length.out = n), c("男" = 1, "女" = 2)),
      age_m = 30 + 12 * (w - 1) + seq_len(n) %% 5,
      emo1 = seq_len(n) %% 3, emo2 = (seq_len(n) + 1) %% 3
    )
    path <- file.path(dir, sprintf("emo_w%d.sav", w))
    haven::write_sav(df, path)
    path
  }, character(1))
}

r4c_dfs <- function(n = 30) {
  replicate(3, tibble::tibble(id = sprintf("K%03d", seq_len(n)), sex = rep(1:2, length.out = n),
                              age_m = 30 + seq_len(n), emo1 = seq_len(n) %% 3),
            simplify = FALSE)
}
r4c_files <- paste0("emo_w", 1:3, ".sav")
r4c_cells <- function(wave = c("1", "2", "3"), id = "id", cohort = "S1") {
  list(cohort = rep(cohort, 3), wave_m = wave, subj_id = rep(id, 3))
}

# 1 ---------------------------------------------------------------------------
test_that("1 孩子編號選到性別：第 1 步就擋下來，說只有 2 種值", {
  s <- kits_step1_spec(r4c_dfs(), r4c_files, r4c_cells(id = "sex"))
  expect_length(s$problems, 1)
  expect_match(s$problems, "sex 這一欄只有 2 種值，像性別或分組，不像孩子編號", fixed = TRUE)
  expect_match(s$problems, "emo_w1.sav", fixed = TRUE)
  # 正常的 id 不擋
  expect_length(kits_step1_spec(r4c_dfs(), r4c_files, r4c_cells())$problems, 0)
  # 長格式（一個檔案好幾波、波次是直欄）：一個孩子好幾橫列不算
  long <- tibble::tibble(id = rep(c("A", "B", "C"), each = 3), wave = rep(1:3, 3), emo1 = 1)
  s2 <- kits_step1_spec(list(long), "long.csv",
                        list(cohort = "S1", wave_m = "wave", subj_id = "id"))
  expect_length(s2$problems, 0)
  expect_length(s2$notes, 0)
})

test_that("1 同一個檔案、同一個波次有重複的孩子：提醒", {
  d <- r4c_dfs()
  d[[1]]$id[2] <- d[[1]]$id[1]
  s <- kits_step1_spec(d, r4c_files, r4c_cells())
  expect_length(s$problems, 0)
  expect_match(paste(s$notes, collapse = "\n"), "emo_w1.sav 有 1 個孩子編號出現不只一次（例如 K001）", fixed = TRUE)
})

test_that("1 最後轉換的錯誤叫人回第 1 步檢查孩子編號和波次", {
  dfs <- r4c_dfs()
  dfs[[1]] <- dplyr::bind_rows(dfs[[1]], dfs[[1]][1, ])
  s1 <- kits_step1_spec(dfs, r4c_files, r4c_cells())
  st <- kits_domain_defaults(kits_item_settings(dfs, "emo1"))
  spec <- kits_spec(s1$cohort, s1$map, kits_settings_items(st), kits_settings_undecided(st),
                    s1$typed, per_file = s1$per_file)
  out <- kits_build(dfs, r4c_files, spec)
  expect_true(any(grepl("請回第 1 步檢查孩子編號和波次", out$problems, fixed = TRUE)))
  expect_false(any(grepl("原檔可能有重複的孩子", out$problems, fixed = TRUE)))
})

test_that("1 畫面：孩子編號改成 sex，第 1 步的打勾拿掉，按下一步時列出問題", {
  dir <- withr::local_tempdir()
  paths <- r4c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_click(session, "ok1")
    expect_equal(kd_head_state(output, 1), "done")
    kd_cells(session, "subj_id", c("sex", "sex", "sex"))
    expect_equal(kd_head_state(output, 1), "current")
    kd_click(session, "ok1")
    expect_match(kd_out(output, "step1_problems"), "只有 2 種值，像性別或分組，不像孩子編號")
    expect_equal(kd_head_state(output, 1), "current")
  })
})

# 2 ---------------------------------------------------------------------------
test_that("2 三個檔案都填波次 1、孩子一樣：第 1 步提醒（不擋）", {
  s <- kits_step1_spec(r4c_dfs(), r4c_files, r4c_cells(wave = c("1", "1", "1")))
  expect_length(s$problems, 0)
  w <- paste(s$notes, collapse = "\n")
  expect_match(w, "emo_w1.sav、emo_w2.sav、emo_w3.sav 的世代和波次都一樣（世代 S1、波次 1），又有同樣的孩子（共 30 個", fixed = TRUE)
  expect_match(w, "波次要填不一樣的")
  # 不同的孩子：不提醒
  d <- r4c_dfs()
  d[[2]]$id <- sprintf("B%03d", 1:30)
  d[[3]]$id <- sprintf("C%03d", 1:30)
  expect_length(kits_step1_spec(d, r4c_files, r4c_cells(wave = c("1", "1", "1")))$notes, 0)
  # 不同世代：不提醒
  cells <- r4c_cells(wave = c("1", "1", "1"))
  cells$cohort <- c("S1", "S2", "S3")
  expect_false(any(grepl("波次都一樣", kits_step1_spec(r4c_dfs(), r4c_files, cells)$notes)))
})

# 3 ---------------------------------------------------------------------------
test_that("3 單位是波次序號、時間點的值像月齡：問要不要改成月", {
  s <- kits_step1_spec(r4c_dfs(), r4c_files, r4c_cells(wave = rep("age_m", 3)))
  note <- kits_step1_unit_note(r4c_dfs(), s, "index")
  expect_match(note, "這些值像每個孩子的實際月齡（見上面）", fixed = TRUE)
  expect_length(kits_step1_unit_note(r4c_dfs(), s, "month"), 0)
  s2 <- kits_step1_spec(r4c_dfs(), r4c_files, r4c_cells())
  expect_length(kits_step1_unit_note(r4c_dfs(), s2, "index"), 0)
  # 自己填的值很大也一樣
  s3 <- kits_step1_spec(r4c_dfs(), r4c_files, r4c_cells(wave = c("36", "48", "60")))
  expect_match(kits_step1_unit_note(r4c_dfs(), s3, "index"), "像月齡")
})

test_that("3 畫面：波次選 age_m、單位是波次序號時，第 1 步有提醒", {
  dir <- withr::local_tempdir()
  paths <- r4c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S1", "S1"))
    kd_cells(session, "wave_m", c("age_m", "age_m", "age_m"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    kd_set(session, wave_unit = "index")
    expect_match(kd_out(output, "step1_problems"), "單位選的是「波次序號」")
    kd_set(session, wave_unit = "month")
    expect_no_match(kd_out(output, "step1_problems"), "單位選的是「波次序號」")
  })
})

# 4、9 ------------------------------------------------------------------------
test_that("4 世代不一樣的提醒在完成時再說一次；9 通過年齡有白話說明", {
  dir <- withr::local_tempdir()
  paths <- r4c_waves(dir)
  shiny::testServer(kit_server, {
    session$setInputs(`upload-files` = r4c_up(paths), tabs = "kitsdata")
    kd_cells(session, "cohort", c("S1", "S2", "S1"))
    kd_cells(session, "wave_m", c("1", "2", "3"))
    kd_cells(session, "subj_id", c("id", "id", "id"))
    expect_match(kd_out(output, "more_table"), "一半孩子會通過這一題的年齡")
    kd_click(session, "ok1")
    kd_pick(session, "emo")
    kd_click(session, "ok2")
    kd_domain(session, "emo", "distress")
    kd_click(session, "run")
    status <- kd_out(output, "status")
    expect_match(status, "完成")
    expect_equal(lengths(regmatches(status, gregexpr("世代不一樣", status))), 1L)
  })
  expect_match(KITS_COLUMNS$meaning[KITS_COLUMNS$column == "age_m"], "一半孩子會通過這一題的年齡")
})

# 5 ---------------------------------------------------------------------------
test_that("5 emo1…emo8 是題號：說「同一開頭的直欄」，不說分波次", {
  one <- tibble::tibble(id = 1:5, sex = 1, age_m = 30)
  for (k in 1:8) one[[paste0("emo", k)]] <- 1
  txt <- reshape_guess_text(reshape_guess_format(one))
  expect_match(txt, "1 組同一開頭的直欄（emo 開頭 8 直欄）", fixed = TRUE)
  expect_no_match(txt, "分波次")
  # w1、t2、_1（幾份量表同幾波）算分波次
  w <- tibble::tibble(id = 1:5, emo_w1 = 1, emo_w2 = 1, emo_w3 = 1)
  expect_match(reshape_guess_text(reshape_guess_format(w)), "組分波次的直欄")
  t <- tibble::tibble(id = 1:5, T1_emo = 1, T2_emo = 1)
  expect_match(reshape_guess_text(reshape_guess_format(t)), "組分波次的直欄")
  s <- tibble::tibble(id = 1:5, emo_1 = 1, emo_2 = 1, anx_1 = 1, anx_2 = 1)
  expect_match(reshape_guess_text(reshape_guess_format(s)), "2 組分波次的直欄")
  # 只有一組 _1…_8：當成題號
  i <- tibble::tibble(id = 1:5, emo_1 = 1, emo_2 = 1, emo_3 = 1)
  expect_match(reshape_guess_text(reshape_guess_format(i)), "同一開頭的直欄")
  # 混在一起：說其中幾組像分波次
  m <- tibble::tibble(id = 1:5, emo_w1 = 1, emo_w2 = 1, lan1 = 1, lan2 = 1, lan3 = 1)
  expect_match(reshape_guess_text(reshape_guess_format(m)), "其中 1 組像分波次")
})

# 6 ---------------------------------------------------------------------------
test_that("6 長轉寬選錯：方向的提醒在最前面、白話；畫面最多先列兩點", {
  d <- tibble::tibble(id = sprintf("K%03d", 1:20), sex = rep(1:2, 10), age_m = rep(30:33, 5))
  for (k in 1:8) d[[paste0("emo", k)]] <- (seq_len(20) + k) %% 5
  args <- wider_args(names_from = "sex", values_from = "id")
  out <- reshape_wider(d, args, check_id = "age_m")
  expect_gte(length(out$warnings), 3)
  # 第六輪：選的直欄本身選錯（新直欄名稱來自 sex）最直接，排第一；方向的提醒接在選直欄的提醒後面
  expect_match(out$warnings[1], "^新直欄名稱來自 sex")
  w <- out$warnings[grepl("^選的組合看起來不像長資料：", out$warnings)]
  expect_length(w, 1)
  expect_no_match(w, "辨認同一個橫列的直欄不一致")
  expect_match(w, "emo1、emo2、emo3、emo4…", fixed = TRUE)
  expect_match(w, "被拆開的橫列", fixed = TRUE)
})

test_that("6 畫面：長轉寬選錯時狀態框只列兩點，其他收進「還有 n 點」", {
  d <- tibble::tibble(id = sprintf("K%03d", 1:20), sex = rep(1:2, 10), age_m = rep(30:33, 5))
  for (k in 1:8) d[[paste0("emo", k)]] <- (seq_len(20) + k) %% 5
  files <- list(
    keys = shiny::reactive("f1"), names = shiny::reactive("d.csv"), labels = shiny::reactive("t1"),
    data = shiny::reactive(list(d)), encodings = shiny::reactive("UTF-8")
  )
  working <- list(data = files$data, source = shiny::reactive("raw"), code_cells = shiny::reactive(0L))
  shiny::testServer(mod_reshape_server, args = list(files = files, working = working, goto = function(tab) NULL), {
    session$setInputs(file = "f1", direction = "wider", names_from = "sex", values_from = "id",
                      id_auto = TRUE)
    session$setInputs(run = 1)
    st <- as.character(output$status$html)
    expect_match(st, "還有 [0-9]+ 點")
    expect_match(st, "不像長資料")
    expect_match(output$result_details$html, "被拆開的橫列")
  })
})

# 7、8 ------------------------------------------------------------------------
test_that("8 CSV 轉 SAV、沒有變項檔：說 SAV 沒有標籤；有變項檔時不說", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "a.csv")
  utils::write.csv(data.frame(id = 1:3, sex = c(1, 2, 1)), csv, row.names = FALSE)
  res <- convert_file(csv, "a.csv", "sav", withr::local_tempdir())
  expect_true(any(grepl("這個 SAV 沒有標籤", res$notes, fixed = TRUE)))
  gz <- convert_file(csv, "a.csv", "csv.gz", withr::local_tempdir())
  expect_false(any(grepl("沒有標籤", gz$notes, fixed = TRUE)))
  dict <- file.path(dir, "a_variables.csv")
  write_kit_csv(variables_template(c("id", "sex")), dict)
  res2 <- convert_file(csv, "a.csv", "sav", withr::local_tempdir(),
                       dict = list(path = dict, name = "a_variables.csv"))
  expect_false(any(grepl("這個 SAV 沒有標籤", res2$notes, fixed = TRUE)))
})

test_that("7 畫面：選轉成 SAV 時，按鈕旁說 codebook 在哪裡下載", {
  dir <- withr::local_tempdir()
  csv <- file.path(dir, "a.csv")
  utils::write.csv(data.frame(id = 1:3, sex = c(1, 2, 1)), csv, row.names = FALSE)
  shiny::testServer(mod_convert_server, {
    session$setInputs(file = data.frame(name = "a.csv", size = file.size(csv), type = "",
                                        datapath = csv, stringsAsFactors = FALSE))
    session$setInputs(target = "sav")
    expect_match(output$dict_ui$html, "完整的 codebook 選好檔案就可以按「下載 codebook」", fixed = TRUE)
    session$setInputs(target = "csv.gz")
    expect_null(output$dict_ui)
  })
})
